package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ MultiPointState, Phase, Player, Score, Status }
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

  // The mirror of nearWinGame: P2 mid-way through their turn after rolling 1/2, with a single
  // checker on their 1-point (index 23) and 14 borne off; lifting it wins the point. The game
  // started with P2 (startedAtTurn 1), so P2's turn is the first recorded turn.
  private def nearWinGameP2(mps: MultiPointState): Game = {
    val fen = FEN("11,1s/6,5S,5S,4[] 1/2 - b 5 14 - 5 0 0 - 99")
    Game(
      Situation(
        Board(
          fen.pieces,
          History(score = Score(5, 14), multiPointState = Some(mps)),
          Backgammon,
          fen.pocketData,
          fen.unusedDice,
          fen.cubeData
        ),
        Player.P2
      ),
      actionStrs = Vector(Vector("1/2")),
      plies = 1,
      turnCount = 1,
      startedAtPly = 0,
      startedAtTurn = 1
    )
  }

  private def winningLift(g: Game): Game = g.applyLift(g.situation.lifts.head)

  private def play(g: Game, actions: String*): Game = forceValidGameToGame(
    playActionStrs(actions.toList, Some(g))
  )

  // the roll-off dice are P2's then P1's; the higher die starts
  private def rollOff(g: Game, p2Die: Int, p1Die: Int): Game = g.diceRoll(List(p2Die, p1Die)).toOption.get._1

  // A new 5-point match, before point 1's roll-off.
  private def newMatch: Game = Game(Some(Backgammon), Some(Backgammon.fenFromSetupConfig(5)))

  // A point ended by a cube drop, in a match that started with the given point-1 roll-off.
  // P1 starts (1/5): after P1's turn P2 offers and P1 drops, so P2 wins. P2 starts (5/1): after
  // P2's turn P1 offers and P2 drops, so P1 wins.
  private def droppedBy(loser: Player): Game =
    loser.fold(
      play(newMatch, "1/5", "l2k2", "e1j1", "endturn", "cubeo", "cuben"),
      play(newMatch, "5/1", "l1k1", "e2j2", "endturn", "cubeo", "cuben")
    )

  private def pointState(g: Game): String = format.Forsyth.>>(g).value.split(' ')(10)

  // the counters during a turn, after its first action
  private def midTurnInvariants(g: Game) = {
    g.plies - g.startedAtPly === g.actionStrs.flatten.size
    g.actionStrs.size === g.turnCount - g.startedAtTurn + 1
    // the last turn belongs to the player to move
    Player.fromTurnCount(g.actionStrs.size - 1 + g.startedAtTurn) === g.situation.player
  }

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
    "enter Transition with the loser as the placeholder player, and choose no starter" in {
      lifted.situation.phase === Phase.Transition
      lifted.situation.player === Player.P2
      lifted.turnCount === 1
      lifted.actionStrs.size === 1
    }
  }

  // ── the #1 table: a point boundary is the point-ending action and the roll-off ──

  "a point won by P1's lift (placeholder P2, the loser)" should {
    val lifted = winningLift(nearWinGame(MultiPointState(5)))

    "when P2 (the loser) starts: the roll-off opens P2's turn, with no phantom" in {
      val g = rollOff(lifted, 4, 3)
      g.situation.player === Player.P2
      g.situation.phase === Phase.Playing
      g.plies === lifted.plies + 1
      g.turnCount === lifted.turnCount
      g.actionStrs === lifted.actionStrs :+ Vector("4/3")
      midTurnInvariants(g)
    }
    "when P1 (the winner) starts: an empty turn for P2, then P1's roll" in {
      val g = rollOff(lifted, 3, 4)
      g.situation.player === Player.P1
      g.plies === lifted.plies + 1
      g.turnCount === lifted.turnCount + 1
      g.actionStrs === lifted.actionStrs :+ Vector() :+ Vector("3/4")
      midTurnInvariants(g)
    }
    "add +3 plies across the boundary, and +1 / +2 turns" in {
      val before = nearWinGame(MultiPointState(5))
      rollOff(lifted, 4, 3).plies === before.plies + 3
      rollOff(lifted, 3, 4).plies === before.plies + 3
      rollOff(lifted, 4, 3).turnCount === before.turnCount + 1
      rollOff(lifted, 3, 4).turnCount === before.turnCount + 2
    }
    "leave the anchor alone (it isn't the game's first roll-off)" in {
      rollOff(lifted, 3, 4).startedAtTurn === lifted.startedAtTurn
      rollOff(lifted, 4, 3).startedAtTurn === lifted.startedAtTurn
      rollOff(lifted, 3, 4).startedAtPly === lifted.startedAtPly
    }
    "add the starter's next action to the roll-off's turn" in {
      val g = play(rollOff(lifted, 3, 4), "l2i2")
      g.actionStrs.last === Vector("3/4", "l2i2")
      g.actionStrs.size === rollOff(lifted, 3, 4).actionStrs.size
    }
  }

  "a point won by P2's lift (placeholder P1, the loser)" should {
    val lifted = winningLift(nearWinGameP2(MultiPointState(5)))

    "record the token in P2's turn and pass to P1 as placeholder" in {
      lifted.actionStrs === Vector(Vector("1/2", "^l2", "endgame:single"))
      lifted.situation.player === Player.P1
      lifted.situation.phase === Phase.Transition
      lifted.turnCount === 2
    }
    "when P1 (the loser) starts: no phantom" in {
      val g = rollOff(lifted, 3, 4)
      g.situation.player === Player.P1
      g.turnCount === lifted.turnCount
      g.actionStrs === lifted.actionStrs :+ Vector("3/4")
      midTurnInvariants(g)
    }
    "when P2 (the winner) starts: an empty turn for P1, then P2's roll" in {
      val g = rollOff(lifted, 4, 3)
      g.situation.player === Player.P2
      g.turnCount === lifted.turnCount + 1
      g.actionStrs === lifted.actionStrs :+ Vector() :+ Vector("4/3")
      midTurnInvariants(g)
    }
  }

  "a point won by a cube drop (placeholder = the winner)" should {
    val p1Won = droppedBy(Player.P2)
    val p2Won = droppedBy(Player.P1)

    "record the reject and the token together in the loser's turn" in {
      p1Won.actionStrs === Vector(
        Vector("5/1", "l1k1", "e2j2", "endturn"),
        Vector("cubeo"),
        Vector("cuben", "endgame:cubedrop")
      )
      p2Won.actionStrs === Vector(
        Vector("1/5", "l2k2", "e1j1", "endturn"),
        Vector("cubeo"),
        Vector("cuben", "endgame:cubedrop")
      )
    }
    "enter Transition with the winner as the placeholder" in {
      p1Won.situation.phase === Phase.Transition
      p1Won.situation.player === Player.P1
      p2Won.situation.phase === Phase.Transition
      p2Won.situation.player === Player.P2
      p1Won.situation.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((1, 0))
      p2Won.situation.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((0, 1))
    }
    "keep the counting invariants (between turns)" in {
      p1Won.plies - p1Won.startedAtPly === p1Won.actionStrs.flatten.size
      p1Won.turnCount - p1Won.startedAtTurn === p1Won.actionStrs.size
      p2Won.plies - p2Won.startedAtPly === p2Won.actionStrs.flatten.size
      p2Won.turnCount - p2Won.startedAtTurn === p2Won.actionStrs.size
    }
    "when the winner starts: no phantom" in {
      val g1 = rollOff(p1Won, 2, 6)
      g1.situation.player === Player.P1
      g1.turnCount === p1Won.turnCount
      g1.actionStrs === p1Won.actionStrs :+ Vector("2/6")
      midTurnInvariants(g1)
      val g2 = rollOff(p2Won, 6, 2)
      g2.situation.player === Player.P2
      g2.turnCount === p2Won.turnCount
      g2.actionStrs === p2Won.actionStrs :+ Vector("6/2")
      midTurnInvariants(g2)
    }
    "when the loser starts: an empty turn for the winner, then the loser's roll" in {
      val g1 = rollOff(p1Won, 6, 2)
      g1.situation.player === Player.P2
      g1.turnCount === p1Won.turnCount + 1
      g1.actionStrs === p1Won.actionStrs :+ Vector() :+ Vector("6/2")
      midTurnInvariants(g1)
      val g2 = rollOff(p2Won, 2, 6)
      g2.situation.player === Player.P1
      g2.turnCount === p2Won.turnCount + 1
      g2.actionStrs === p2Won.actionStrs :+ Vector() :+ Vector("2/6")
      midTurnInvariants(g2)
    }
  }

  "a point won into the Crawford point" should {
    // P1 reaches 4 of 5, so the next point is the Crawford point
    val lifted = winningLift(nearWinGame(MultiPointState(target = 5, p1Points = 3)))

    "reset into Transition with no cube, written as 'f'" in {
      lifted.situation.phase === Phase.Transition
      lifted.situation.board.cubeData === None
      lifted.situation.board.history.multiPointState.map(_.isCrawford) === Some(true)
      pointState(lifted) === "f"
    }
    "have the same roll-off shapes as any other point" in {
      rollOff(lifted, 4, 3).actionStrs === lifted.actionStrs :+ Vector("4/3")
      rollOff(lifted, 3, 4).actionStrs === lifted.actionStrs :+ Vector() :+ Vector("3/4")
      midTurnInvariants(rollOff(lifted, 4, 3))
      midTurnInvariants(rollOff(lifted, 3, 4))
    }
    "be written as 'C' once the roll-off has been made" in {
      pointState(rollOff(lifted, 3, 4)) === "C"
      rollOff(lifted, 3, 4).situation.board.cubeData === None
    }
  }

  // ── point 1: the game's first roll-off sets the anchor ──

  "point 1's roll-off" should {
    "when P1 starts: the first turn, with the anchor left at 0" in {
      val g = rollOff(newMatch, 1, 5)
      g.situation.player === Player.P1
      g.actionStrs === Vector(Vector("1/5"))
      (g.plies, g.turnCount, g.startedAtPly, g.startedAtTurn) === ((1, 0, 0, 0))
      midTurnInvariants(g)
    }
    "when P2 starts: no phantom, and the anchor moves to turn 1 (startedAtPly stays 0)" in {
      val g = rollOff(newMatch, 5, 1)
      g.situation.player === Player.P2
      g.actionStrs === Vector(Vector("5/1"))
      (g.plies, g.turnCount, g.startedAtPly, g.startedAtTurn) === ((1, 1, 0, 1))
      midTurnInvariants(g)
    }
    "in a game started from a Transition FEN with placeholder P2, keep the starter's parity" in {
      val fen = FEN(Backgammon.initialFen.value.replace(" w ", " b "))
      val p1  = rollOff(Game(Some(Backgammon), Some(fen)), 1, 5)
      p1.situation.player === Player.P1
      p1.actionStrs === Vector(Vector("1/5"))
      p1.startedAtTurn === p1.turnCount
      midTurnInvariants(p1)
      val p2  = rollOff(Game(Some(Backgammon), Some(fen)), 5, 1)
      p2.situation.player === Player.P2
      p2.startedAtTurn === p2.turnCount
      midTurnInvariants(p2)
    }
  }

  // ── halfMoveClock: the roll-off adds the boundary +1 when it passes play to P1 ──

  "the roll-off's halfMoveClock" should {
    "add one when it passes play from a P2 placeholder to P1" in {
      val lifted = winningLift(nearWinGame(MultiPointState(5)))
      rollOff(lifted, 3, 4).halfMoveClock === lifted.halfMoveClock + 1
    }
    "add nothing when P2 starts after a P2 placeholder" in {
      val lifted = winningLift(nearWinGame(MultiPointState(5)))
      rollOff(lifted, 4, 3).halfMoveClock === lifted.halfMoveClock
    }
    "add nothing after a P1 placeholder, whoever starts" in {
      val lifted = winningLift(nearWinGameP2(MultiPointState(5)))
      rollOff(lifted, 3, 4).halfMoveClock === lifted.halfMoveClock
      rollOff(lifted, 4, 3).halfMoveClock === lifted.halfMoveClock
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
      lifted.situation.status === Some(Status.VariantEnd)
    }
    "keep both counting invariants" in {
      lifted.plies - lifted.startedAtPly === lifted.actionStrs.flatten.size
      lifted.turnCount - lifted.startedAtTurn === lifted.actionStrs.size
    }
  }

}
