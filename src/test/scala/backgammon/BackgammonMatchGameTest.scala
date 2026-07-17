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

  // forcedStartPlayer makes the otherwise-random next start player deterministic.
  private def winningLift(g: Game, forcedStartPlayer: Option[Player] = None): Game =
    g.applyLift(g.situation.lifts.head, forcedStartPlayer)

  "a point-ending lift, Case B (winner P1 also starts the next point)" should {
    val lifted = winningLift(nearWinGame(MultiPointState(5)), Some(Player.P1))

    "add two plies (the lift and the endgame token)" in { lifted.plies === 3 }
    "record the roll, lift and self-describing endgame token in the winning turn" in {
      lifted.actionStrs.head(0) === "1/2"
      lifted.actionStrs.head.last === "endgame:single:p1"
      lifted.actionStrs.head.size === 3
    }
    "append a phantom (empty) P2 turn, bumping turnCount to 2" in {
      lifted.situation.player === Player.P1
      lifted.turnCount === 2
      lifted.actionStrs.size === 2
      lifted.actionStrs.last === Vector()
    }
    "keep both counting invariants" in {
      lifted.plies - lifted.startedAtPly === lifted.actionStrs.flatten.size
      lifted.turnCount - lifted.startedAtTurn === lifted.actionStrs.size
    }
    "have P1's next dice roll fill a fresh turn entry" in {
      lifted.diceRoll(List(3, 4)).toOption.map(_._1) must beSome.like { case g =>
        g.actionStrs.last === Vector("3/4")
        g.actionStrs.size === 3
      }
    }
  }

  "a point-ending lift, Case A (loser P2 starts the next point)" should {
    val lifted = winningLift(nearWinGame(MultiPointState(5)), Some(Player.P2))

    "add two plies and emit the endgame token with p2 as the start player" in {
      lifted.plies === 3
      lifted.actionStrs.head.last === "endgame:single:p2"
    }
    "start P2 next with turnCount 1 and no phantom turn" in {
      lifted.situation.player === Player.P2
      lifted.turnCount === 1
      lifted.actionStrs.size === 1
    }
    "keep both counting invariants" in {
      lifted.plies - lifted.startedAtPly === lifted.actionStrs.flatten.size
      lifted.turnCount - lifted.startedAtTurn === lifted.actionStrs.size
    }
    "have P2's next dice roll open a fresh turn entry" in {
      lifted.diceRoll(List(3, 4)).toOption.map(_._1) must beSome.like { case g =>
        g.actionStrs.last === Vector("3/4")
        g.actionStrs.size === 2
      }
    }
  }

  "the clock across a same-player (Case B) point restart — Fischer 10+5" should {
    "credit the actor's increment and leave the skipped opponent's clock untouched" in {
      val clock  = Clock(600, 5).start
      val lifted = winningLift(nearWinGame(MultiPointState(5)).copy(clock = Some(clock)), Some(Player.P1))
      lifted.clock must beSome.like { case c =>
        c.player === Player.P1
        // the skipped opponent's clock is byte-for-byte unchanged (no stray increment)
        c.remainingTime(Player.P2) === clock.remainingTime(Player.P2)
        // and the actor was credited their increment, so they now have more time than P2
        (c.remainingTime(Player.P1).centis > c.remainingTime(Player.P2).centis) === true
      }
    }
  }

  "a simple-delay (US delay) clock across a Case B point restart" should {
    "credit the finisher's delay for time used and leave the skipped opponent untouched" in {
      // 10min d/3, P1 to move; simulate P1 using 5s on the point-winning turn via a fixed timestamper
      val started = Clock(SimpleDelayConfig(600, 3))
        .copy(timestamper = new Timestamper { val now = Timestamp(0) })
        .start
      val used5s  = started.withTimestamper(new Timestamper { val now = started.timestamper.now + Centis(500) })
      val lifted  = winningLift(nearWinGame(MultiPointState(5)).copy(clock = Some(used5s)), Some(Player.P1))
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
      // just the roll and the lift — no endgame token would be a third entry
      lifted.actionStrs.flatten.size === 2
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
