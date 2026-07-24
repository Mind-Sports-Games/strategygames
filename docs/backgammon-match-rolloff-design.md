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

- `Situation` exposes `phase: Playing | Transition`, **derived, not stored**:
  `phase = if isFirstRollOfPoint then Transition else Playing`.
- No new FEN field and no new stored state — `isFirstRollOfPoint` already lives in the FEN's
  `pointState` and is already set `true` by the reset (Step 3) and by the initial position
  (Step 1). Point 1 / match start is therefore `Transition` for free.
- We deliberately do **not** add an `Ended` phase — `Situation.status` already owns "has it
  ended"; two sources would drift.
- `player: Player` is **unchanged** (no `Option[Player]` across all of SG). During `Transition`
  it's a placeholder — whatever the prior action left; after a point-ending lift that's the loser
  (`playerAfter = !lifter`). `phase == Transition` is the signal that `player` is not meaningful.

### The roll-off (the opening `DiceRoll`)

- The only valid action in `Transition` is the opening roll. `validDiceRolls` already generates
  it and already forbids doubles — "you can't tie the roll-off".
- **Convention (restores pre-PLA-775 semantics):** the two dice are P1's then P2's; the **higher
  die's owner starts and plays both dice**. The starter is a pure function of the recorded dice ⇒
  replayable with no extra recorded data.
- Action layer: `DiceRoll` — when `situationBefore` is `Transition`, set
  `playerAfter = derivedStarter` and clear `isFirstRollOfPoint` (→ `Playing`). This mirrors how
  `Lift.playerAfter` already keys off `endTurn`, so it's another case of an existing pattern, not
  a new mechanism.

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

**Deleted (from Step 4b):** the `endgame` token, `Uci.EndGame`, `forcedStartPlayer` everywhere,
and the one-token-lookahead in `Replay`. Concretely, the local (unpushed) Step 4b work — commit
`2c204bf9` plus the current uncommitted working-tree changes — is reverted/discarded as the first
step of this rework.

## Resolved decisions on the fiddly bits

1. **Turn counting through the roll-off.** A `Game` always starts with `startedAtTurn = 0`. If the
   **first point's** roll-off resolves P2 as the starter, `applyDiceRoll` updates
   `startedAtTurn = 1`; later points do **not** touch `startedAtTurn`. `actionStrs` gets **no**
   empty vector in either case. We still need `turnCount - startedAtTurn == actionStrs.size` and
   `plies - startedAtPly == actionStrs.flatten.size` to hold between turns — to be verified by
   trace during implementation.
2. **No phantom empty vector between points.** The Step 4 phantom vector (Case B) is dropped — the
   starter of each point is now explicit in that point's first action (the roll-off), so we don't
   need an empty vector to preserve parity. _Risk:_ this leans on the natural turn grouping holding
   across the point boundary for points 2+, and may trip an assumption elsewhere — so it's the item
   most likely to need iteration during implementation (flagged, not blocking; we try without and
   revisit if needed).
3. **Clock pauses during `Transition`.** Reuse the existing `paused` concept (already used by Go /
   dead-stone selection): the clock is paused for the whole `Transition` phase and un-paused onto
   the resolved starter the moment the roll-off is applied. This replaces Step 4's
   same-player-restart `step(true).switch(true)` trick. No clock re-architecture — only a change to
   how backgammon drives the clock.
4. **Only the roll-off is valid in `Transition`** (cube actions etc. are gated until `Playing`).
   Representation note: there is really **one** bit here — "first roll of the point not yet made"
   == `Transition`. It still has to persist (the FEN round-trips it via `pointState`), so we keep a
   single stored flag and expose `phase` as its derived view. We can rename `isFirstRollOfPoint` to
   a phase-oriented name, but we must not store the same bit twice.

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
