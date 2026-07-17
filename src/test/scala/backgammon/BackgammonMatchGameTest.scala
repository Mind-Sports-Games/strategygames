package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ Centis, Clock, MultiPointState, Player, Score, Timestamp, Timestamper }
import strategygames.Clock.SimpleDelayConfig
import strategygames.backgammon.format.FEN
import strategygames.backgammon.variant.Backgammon

class BackgammonMatchGameTest extends BackgammonTest with ValidatedMatchers {

  // A game mid-way through P1's turn: P1 has rolled 1/2 and has a single checker on the
  // 1-point (index 0), 14 already borne off; lifting it wins the point. P2 has borne off 5.
  // startedAt* == the counters and actionStrs holds just the roll, so the plies/turnCount
  // invariants hold at this (mid-turn) starting point.
  private def nearWinGame(mps: MultiPointState): Game = {
    val fen = FEN("6,5s,5s,4/11,1S[] 1/2 - w 14 5 - 5 0 0 - 99")
    Game(
      Situation(
        Board(
          fen.pieces,
          History(score = Score(14, 5), multiPointState = Some(mps)),
          Backgammon,
          fen.pocketData,
          fen.unusedDice,
          fen.cubeData
        ),
        Player.P1
      ),
      actionStrs = Vector(Vector("1/2")),
      plies = 1,
      turnCount = 0,
      startedAtPly = 0,
      startedAtTurn = 0
    )
  }

  private def winningLift(g: Game): Game = g.applyLift(g.situation.lifts.head)

  "a point-ending lift that continues the match" should {
    val lifted = winningLift(nearWinGame(MultiPointState(5)))

    "add two plies (the lift and the endgame token)" in { lifted.plies === 3 }
    "record the roll, lift and endgame token in the winning turn" in {
      lifted.actionStrs.head(0) === "1/2"
      lifted.actionStrs.head.last === "endgame:single"
      lifted.actionStrs.head.size === 3
    }
    "keep the plies / actionStrs.flatten invariant" in {
      lifted.plies - lifted.startedAtPly === lifted.actionStrs.flatten.size
    }
    "keep the turnCount / actionStrs.size invariant (between turns)" in {
      lifted.turnCount - lifted.startedAtTurn === lifted.actionStrs.size
    }
    "shape follows the random start player (Case A: P2 starts / Case B: P1 starts)" in {
      if (lifted.situation.player == Player.P1) {
        // Case B — P1 also starts next; a phantom (empty) P2 turn is appended
        lifted.turnCount === 2
        lifted.actionStrs.size === 2
        lifted.actionStrs.last === Vector()
      } else {
        // Case A — P2 starts next
        lifted.turnCount === 1
        lifted.actionStrs.size === 1
      }
    }
  }

  "the next dice roll after a continued match" should {
    "open a fresh turn entry for the point's start player" in {
      val lifted = winningLift(nearWinGame(MultiPointState(5)))
      val rolled = lifted.diceRoll(List(3, 4)).toOption.map(_._1)
      rolled must beSome.like { case g =>
        g.actionStrs.last === Vector("3/4")
        g.actionStrs.size === (if (lifted.situation.player == Player.P1) 3 else 2)
      }
    }
  }

  "the clock across a same-player point restart" should {
    "credit the actor's increment and leave the skipped opponent's clock untouched" in {
      // Fischer 10+5, P1 to move (matches the near-win game's active player)
      val clock  = Clock(600, 5).start
      val lifted = winningLift(nearWinGame(MultiPointState(5)).copy(clock = Some(clock)))
      lifted.clock must beSome.like { case c =>
        if (lifted.situation.player == Player.P1) {
          // Case B — P1 wins the point and also starts the next one
          c.player === Player.P1
          // the skipped opponent's clock is byte-for-byte unchanged (no stray increment)
          c.remainingTime(Player.P2) === clock.remainingTime(Player.P2)
          // and the actor was credited their increment, so they now have more time than P2
          (c.remainingTime(Player.P1).centis > c.remainingTime(Player.P2).centis) === true
        } else {
          // Case A — normal handoff to P2 (now the active player). Just confirm the switch;
          // P2's remaining now nets a tiny pending elapsed, so it isn't byte-comparable.
          c.player === Player.P2
        }
      }
    }
  }

  "a simple-delay (US delay) clock across a same-player point restart" should {
    "credit the finisher's delay for time used and leave the skipped opponent untouched" in {
      // 10min d/3, P1 to move; simulate P1 using 5s on the point-winning turn via a fixed
      // timestamper. The finisher is credited regardless of who starts next, so the stored
      // remainings are deterministic in both the Case A and Case B branches.
      val started = Clock(SimpleDelayConfig(600, 3))
        .copy(timestamper = new Timestamper { val now = Timestamp(0) })
        .start
      val used5s  = started.withTimestamper(new Timestamper { val now = started.timestamper.now + Centis(500) })
      val lifted  = winningLift(nearWinGame(MultiPointState(5)).copy(clock = Some(used5s)))
      lifted.clock must beSome.like { case c =>
        // finisher P1 used 5s and gets back min(5s, 3s) = 3s of delay → 600s - 5s + 3s
        c.clockPlayer(Player.P1).remaining === Centis(60100)
        // the skipped opponent's clock is completely untouched (no free delay period)
        c.clockPlayer(Player.P2).remaining === Centis(60300)
      }
    }
  }

  "the lift that wins the whole match" should {
    val lifted = winningLift(nearWinGame(MultiPointState(target = 5, p1Points = 4)))

    "add only the lift, with no reset and no token" in {
      lifted.plies === 2
      lifted.turnCount === 1
      lifted.actionStrs.flatten.contains("endgame:single") === false
    }
    "leave the game over with P1 as the match winner" in {
      Backgammon.winner(lifted.situation) === Some(Player.P1)
      lifted.situation.status.nonEmpty === true
    }
    "keep both counting invariants" in {
      lifted.plies - lifted.startedAtPly === lifted.actionStrs.flatten.size
      lifted.turnCount - lifted.startedAtTurn === lifted.actionStrs.size
    }
  }

}
