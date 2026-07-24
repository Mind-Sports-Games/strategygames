# Backgammon multipoint: match transition via a roll-off "Transition" phase

_Design doc for the setup-transition rework under **PLA-1591** (turn a backgammon match into a
single `strategygames.Game`)._

## Status & context

Progress on PLA-1591 so far:

- **Steps 1–3 (done):** FEN gains match fields + a `pointState`/`isFirstRollOfPoint` flag;
  `pointValue` refactor; `maybeTransitionMatch` (award points, Crawford, reset), `winner`,
  `pointWinner`.
- **Step 4 (done):** `Game.applyLift`/`applyCubeAction` call `maybeTransitionMatch` and maintain
  `plies`/`turnCount`/`actionStrs`/clock across a point boundary.
- **Step 4b (in progress — superseded by this doc):** replay support via an
  `endgame:<outcome>:<p1|p2>` token + `Uci.EndGame` + a `forcedStartPlayer` threaded through
  `Game`/`Replay`.
- **Step 5 (pending):** status cleanup.

**This doc supersedes the Step 4b token approach and revises the tail of Step 4.**

## The problem

Who starts the next point is a random choice made inside `maybeTransitionMatch`. A single lift
can't express "board reset **and** a starter was chosen", so Step 4 recorded the starter as an
`endgame` **token** in `actionStrs` — a non-action marker that every replay path has to
special-case. It works for _play_, but **replay is where it falls down**: a game can't be
faithfully reconstructed from its actions when the random starter lives outside them. And it's a
shortcut on top of a shortcut:

PLA-775 (commit `b455132`) fixed the _single_-point starter by randomising at game creation and
baking `w`/`b` into the initial FEN — "decide the starter during setup, before any roll". A match
has no per-point FEN, so the token exists only to prop that shortcut up for points 2+.

Real backgammon is the opposite: you **set the board up (deterministic), then roll off** — each
player rolls one die, higher starts and plays both. The roll-off _is_ the entropy, and it's
already an action we record. So the starter should fall out of a real recorded roll, not a
side-channel token.

## Core idea

Split the "big jump" (final lift → ready to play the next point) into two ordinary steps, each of
which — as the engine has always assumed — produces the next state from a single action:

1. **The point-ending lift/cube** does the _fully deterministic_ transition: award points, reset
   the board, cube/Crawford, and enter a new **`Transition`** phase. It chooses **no** starter.
   Being deterministic, nothing needs recording.
2. **The opening roll** is a normal `DiceRoll` action taken in `Transition`. It derives the
   starter from its dice, sets the active player, and moves to `Playing`.

Replay then has nothing special to do — it replays the roll like any other action. The `endgame`
token, `Uci.EndGame`, `forcedStartPlayer`, and all replay lookahead are **deleted**.

This is also a reusable "setup phase whose randomness is a recorded event" primitive we might want
for other games (e.g. a possible future Azul: drawing tiles onto the factories at the start of a
round ≈ the roll-off).

## Design decisions (agreed)

### Phase

- `Situation` exposes `phase: Playing | Transition` — the single "first roll of the point not yet
  made" state. The FEN serialises it via the **player field** (`-` ⇒ `Transition`; `w`/`b` ⇒
  `Playing`), so the initial position (player `-`) is `Transition` and point 1 / match start unifies
  with every later point (see #9).
- The tracked bit **moves onto `Situation` as `phase`**; `History.isFirstRollOfPoint` is removed.
  It's a real change to `Situation`'s signature but mostly inert (almost always `Playing`).
  **`Phase` is a wrapper-level type** (`strategygames`), exposed on the wrapper `Situation` and
  **defaulted to `Playing` for every non-backgammon game logic**. FEN round-trip is preserved
  because **Forsyth serialises `phase` into the FEN and reads it back** — the bit doesn't need to
  live in `Board` for the round-trip, it needs Forsyth to bridge it (see Refinements #3/#9). We do
  **not** derive it from the piece layout — the fragile `isInitialPosition` check deleted in Step 3.
- We deliberately do **not** add an `Ended` phase — `Situation.status` already owns "has it
  ended"; two sources would drift.
- `player: Player` is **unchanged** (no `Option[Player]` across all of SG). During `Transition`
  it's a placeholder — whatever the prior action left; after a point-ending lift that's the loser
  (`playerAfter = !lifter`). `phase == Transition` is the signal that `player` is not meaningful.

### The roll-off (the opening `DiceRoll`)

- **"Roll-off" is descriptive, not a code entity — there is no new action type.** It's the existing
  `DiceRoll` taken in `Transition`, differing only in: (a) doubles are excluded (already the rule —
  you can't tie the roll-off), and (b) it sets the active player from the higher die.
- The only valid action in `Transition` is this roll (`validDiceRolls` already generates it and
  forbids doubles there).
- **Convention (restores pre-PLA-775 semantics):** the two dice are P1's then P2's; the **higher
  die's owner starts and plays both dice**. The starter is a pure function of the recorded dice ⇒
  replayable with no extra recorded data.
- Action layer: `DiceRoll` — when `situationBefore` is `Transition`, set
  `playerAfter = derivedStarter` and `phase = Playing`. This mirrors how `Lift.playerAfter` already
  keys off `endTurn`, so it's another case of an existing pattern, not a new mechanism.

### Start-player anchor (`startedAtTurn`)

- There is no explicit `startPlayer` on `Game`; PLA-775 encodes it as
  `startedAtPly`/`startedAtTurn = startPlayer.fold(0, 1)` (even ⇒ P1, odd ⇒ P2).
- New games start pre-PLA-775 style (anchor = P1, `startedAt* = 0`) in `Transition`.
- `Game.applyDiceRoll`, in the **first point's** roll-off (it can see
  `situation.phase == Transition`), reads the resolved starter off `newSituation.player` and
  updates `startedAtPly`/`startedAtTurn` (later points leave the anchor alone — see Resolved
  decision 1). This
  lives exactly where `turnCount`/`plies` are already written, so there is **no**
  "`Situation` can't reach `Game`" problem — the action produces the `Situation` transition, the
  `Game.applyX` method does the `Game`-level bookkeeping, as today.

### Point 1 unified

- Retire the `w`/`b` `initialFens` and lila's random FEN pick. The single canonical initial
  position is the pre-roll `Transition` state, and point 1's opening roll decides its starter
  exactly like every later point.

## What changes / reuses / deletes

**Reused as-is (Steps 1–3):** FEN match fields, `pointState`/`isFirstRollOfPoint`, `pointValue`,
`pointWinner`, `winner`.

**Revised:**

- `maybeTransitionMatch`: still awards points / handles Crawford / resets, but **stops choosing a
  starter and stops emitting a token** — it just resets into `Transition`. Its signature loses the
  token and `forcedStartPlayer`.
- `Game.applyLift`/`applyCubeAction`: the transition tail no longer threads a start player or
  token; the reset simply lands in `Transition`. The `plies`/`turnCount`/`actionStrs` bookkeeping
  across the boundary is re-derived under the new flow (see _Open questions_).
- `DiceRoll` + `Game.applyDiceRoll`: gain the roll-off behaviour above.

**Kept, simplified:** the `endgame:<outcome>` token stays in `actionStrs` (records the point
outcome — single/gammon/backgammon/cubedrop — for the record/display), but **loses its
`:p1|p2` start-player suffix** (the roll-off now carries the starter).

**Deleted:** `forcedStartPlayer` everywhere and the replay **lookahead** that forced the start
player — replay now just skips the token as a no-op marker (`Uci.EndGame`, if kept, becomes an
outcome-only marker). Concretely, the local (unpushed) Step 4b work — commit `2c204bf9` plus the
current uncommitted working-tree changes — is reverted/discarded first, then rebuilt.

## Resolved decisions on the fiddly bits

1. **Turn counting through the roll-off.** A `Game` always starts with `startedAtTurn = 0`. If the
   **first point's** roll-off resolves P2 as the starter, `applyDiceRoll` updates
   `startedAtTurn = 1`; later points do **not** touch `startedAtTurn`. The opening roll-off itself
   adds no phantom vector (nothing precedes it). We keep
   `turnCount - startedAtTurn == actionStrs.size` and
   `plies - startedAtPly == actionStrs.flatten.size` holding between turns — verified by trace
   during implementation.
2. **Phantom empty vector at point boundaries — kept.** The nested `actionStrs` makes
   index → player total only if turns strictly alternate, so when a point's roll-off resolves a
   starter equal to the previous point's last player (the winner), we insert a phantom "skipped
   opponent" turn to preserve alternation (otherwise it alternates naturally — no phantom). This is
   Step 4's Case-B logic moved from the lift to `applyDiceRoll` (the starter is now known only at
   the roll-off). Keeping it also lets the single match-level `startedAtTurn` anchor stay correct
   throughout, instead of needing per-point fixups.
3. **Clock pauses during `Transition`.** At the lift the finisher is charged and the clock pauses;
   the roll-off un-pauses onto the resolved starter. Correction to an earlier draft: `pause`/`start`
   are `Clock.scala` primitives but **nothing in strategygames currently drives them** (Go's
   dead-stone pause is driven by lila), so this **adds new pause-driving to backgammon's
   `applyClock`** — not the reuse of an existing SG mechanism. Not a clock re-architecture, but it
   is new clock-driving code. (See Refinements #2.)
4. **Only the roll-off is valid in `Transition`** (cube actions etc. are gated until `Playing`).
   The `Transition`/first-roll bit is stored once as `Situation.phase` (see _Phase_ above),
   replacing `History.isFirstRollOfPoint`, and round-tripped by the FEN's `pointState`.

## Deliberately out of scope (follow-ups)

- **Counter refactor** — deriving `plies`/`turnCount` from `actionStrs`. This design knowingly
  keeps a little of PLA-775's anchor arithmetic alive (item 1 above); that refactor would delete
  it outright. Its own ticket, with its own implications for every game.
- **DB migration** — existing single-point games have a baked starter in the FEN and
  `actionStrs` recorded without a roll-off. Migrating them is a big, separate task handled after
  this lands. We are intentionally designing the target architecture and **not** compromising it
  to fit old rows.
- **Step 5 status cleanup** — still part of PLA-1591, after this.

## Suggested sequencing within PLA-1591

- Replace Step 4b (token/replay) with this roll-off work.
- Fold the small revision of Step 4's transition tail into it.
- Then Step 5 (status), then migration + the counter refactor as separate follow-up tickets.

## Refinements from review

### 1. plies / turnCount / actionStrs delta table

The two-step flow's boundary totals match Step 4's verified table — the old token ply becomes the
roll-off ply, and the phantom / turn-switch moves from the lift to the roll-off:

| Step | plies | turnCount | actionStrs |
|------|------:|----------:|------------|
| (a) point-ending lift → `Transition` | +2 (lift + `endgame:<outcome>` token) | +1 (winner→loser; ends winner's turn) | lift + token appended to winner's final turn; no new outer, no phantom |
| (b) roll-off, starter = **loser** (alternates) | +1 | +0 (loser→loser) | new outer `[rolloff]` — loser's opening turn |
| (c) roll-off, starter = **winner** (repeats) | +1 | +1 | phantom `[]` (skipped loser turn) **+** new outer `[rolloff]` |

- Step (a) is **unchanged from Step 4** (lift + token = +2 plies). The roll-off adds **one further
  ply** — the entropy is now an explicit action, so totals are Step 4's **+1**: loser-starts =
  (a)+(b) = **+3 plies, +1 turnCount**; winner-starts = (a)+(c) = **+3 plies, +2 turnCount,
  +phantom** (same turnCount/phantom shape as Step 4 Case A/B).
- Point 1 (match start) has no preceding lift: just the roll-off (`actionStrs` empty ⇒ new outer).
  Starter = P1 leaves the anchor at 0; starter = P2 sets `startedAtTurn = 1` (see #5) instead of a
  phantom.

### 2. Clock at the boundary
- **At the lift:** the finisher is charged and their turn ends normally on the clock (`step` with
  switch), **then** the clock is paused for `Transition` — the analogue of Step 4's
  `step(true).switch(true)`.
- **At the roll-off:** un-pause onto the resolved starter.
- `pause`/`start` are `Clock.scala` primitives **not currently driven anywhere in SG** (Go's
  dead-stone pause lives in lila). So we add new pause-driving to backgammon's `applyClock`
  (recommended SG-side, so counting/replay stay consistent), rather than reusing an SG mechanism.

### 3. `phase` storage
`phase` is a real field on `Situation` (and the wrapper `Situation`, defaulted to `Playing` for
non-backgammon logics — `Phase` is a wrapper-level type); `History.isFirstRollOfPoint` is removed.
FEN round-trip is preserved by **Forsyth serialising `phase` and reading it back** (see #9) — the
bit doesn't need to sit in `Board`, it needs Forsyth to bridge it. (The review's "must stay in
History" assumed the persisted `Board` was the only home; `Situation` + Forsyth is the agreed
alternative.)

### 4. Gate `EndTurn` out of `Transition`
`validEndTurn` returns `Some` when `lastTurn`/`currentTurn` are empty — true on a freshly reset
point-2+ board — and `Situation.actions` builds from `validEndTurn` directly (not `canEndTurn`). Gate
valid actions on `phase == Playing` so only the roll-off is offered in `Transition`. **Add a test.**

### 5. First-point anchor discriminator
`applyDiceRoll` updates `startedAtTurn`/`startedAtPly` from the resolved starter **only** on the very
first roll-off of the game — discriminated by `actionStrs.isEmpty` (nothing recorded yet), **not** by
`phase == Transition` (true at every point's roll-off). Later points leave the anchor alone.

### 6. Match-ending point must not enter `Transition`
`maybeTransitionMatch`'s match-over branch returns the points-updated situation with no reset ⇒ stays
`Playing`, `status = VariantEnd`, no roll-off expected.

### 7. SG-side ripple of retiring the `w`/`b` `initialFens`
Beyond lila's random FEN pick, inside strategygames this touches `Game.makeGame(variant, startPlayer)`
+ overloads, `Situation.apply(variant)`'s `Random.shuffle(Player.all)`, and the
`startedAt* = startPlayer.fold(0, 1)` arithmetic — all become vestigial/wrong once a new game starts
anchored to P1 in `Transition`. Enumerate and remove as part of the work.

### 8. Dice-order invariant
The `[P1die, P2die]`, higher-starts convention makes the **order** of the two roll-off dice
significant (today it's cosmetic). `diceCombinations(2)` already emits both permutations (uniform over
30 ordered non-tie pairs), so generation is fine — but **nothing between record and replay** (FEN
emission, UCI, any sort/normalise of the dice list) may reorder the roll-off dice, or the derived
starter silently flips.

### 9. FEN and initial position
- Every backgammon variant's `initialFen` changes: the active-player field becomes **`-`** (no one
  to move yet), so a **fresh `Game` starts in `Transition`** and the opening roll picks the starter
  — point 1 unified with every later point.
- This makes the FEN's **player field the phase serialisation** (`-` ⇒ `Transition`, `w`/`b` ⇒
  `Playing`). So the pointState field no longer needs `F`/`f` — it carries only Crawford (`-`|`C`)
  and is **renamed back to `isCrawford`** (its Step 1 name; it was only `pointState` while it also
  doubled as the first-roll flag). `-` player + `C` = the first roll of the Crawford point. This
  avoids encoding "it's the roll-off" twice.
- Forsyth: emit `-` for the player when `phase == Transition`; on parse, `-` ⇒ `phase = Transition`
  with a placeholder in-memory `player` (not serialised).

### 10. `lastTurn` cleared on transition
The reset (into `Transition`) clears `History.lastTurn` — we can't attribute it across the point
boundary and it isn't needed (no display use). Reset history keeps only the persistent bits
(`multiPointState`, `halfMoveClock`).

### Minor
- **Naming:** keep **`Transition`** — it's a wrapper-level `Phase` other game logics may reuse, so
  a backgammon-specific name (`RollOff`) would be wrong, and `Setup` clashes with lila. The overlap
  with `maybeTransitionMatch` is acceptable.
- The roll-off is **auto-triggered as a forced dice roll** (`canOnlyRollDice` in `Transition`;
  server/lila rolls it) — same path as point 1's opening roll today; no new "who rolls" mechanism.
- The placeholder `player` (the loser) during `Transition` may leak into lila's "to move" UI —
  cross-repo, flagged.
