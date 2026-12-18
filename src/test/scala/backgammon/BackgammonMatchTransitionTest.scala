package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ MultiPointState, Phase, Player, Score, Status }
import strategygames.backgammon.format.FEN
import strategygames.backgammon.variant.{ Backgammon, Hyper, Variant }

class BackgammonMatchTransitionTest extends BackgammonTest with ValidatedMatchers {

  // A situation at the end of a point. The player is whoever the final action nominally
  // passed play to: after a game-ending Lift that is the loser (playerAfter = !lifter),
  // but after a cube drop it is the winner (the loser rejects, so playerAfter = winner).
  // Defaults to P2, the loser of the usual P1-lift-win fixtures.
  private def endSituation(
      fenStr: String,
      p1Score: Int,
      p2Score: Int,
      mps: MultiPointState,
      player: Player = Player.P2,
      variant: Variant = Backgammon,
      halfMoveClock: Int = 0
  ): Situation = {
    val fen = FEN(fenStr)
    Situation(
      Board(
        fen.pieces,
        History(score = Score(p1Score, p2Score), multiPointState = Some(mps), halfMoveClock = halfMoveClock),
        variant,
        fen.pocketData,
        List.empty,
        fen.cubeData
      ),
      player
    )
  }

  private val single     = "6,5s,5s,4/12[] - - w 15 5 - 1 0 0 - 99"       // P1 wins, P2 borne off 5
  private val singleP2   = "12/10,5S,5S[] - - w 5 15 - 1 0 0 - 99"        // P2 wins, P1 borne off 5
  private val gammon     = "6,5s,5s,5s,3/12[] - - w 15 0 - 1 0 0 - 99"    // P1 wins, P2 borne off 0
  private val backgammon = "6,5s,5s,4s,3/11,1s[] - - w 15 0 - 1 0 0 - 99" // P2 checker in P1 home
  private val cubeDrop   =
    "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 1wx 1 0 0 - 99" // P1's cube (value 2) dropped by P2
  private val cubeDropP2 =
    "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 1bx 1 0 0 - 99" // P2's cube (value 2) dropped by P1

  // ── no transition ─────────────────────────────────────────────────────────

  "maybeTransitionMatch on a single game (no multiPointState)" should {
    val fen          = FEN(gammon)
    val sit          = Situation(
      Board(fen.pieces, History(score = Score(15, 0)), Backgammon, fen.pocketData),
      Player.P2
    )
    val (out, token) = Backgammon.maybeTransitionMatch(sit)
    "returns the situation unchanged, no token" in {
      token === None
      out === sit
    }
  }

  "maybeTransitionMatch on an unfinished point" should {
    val sit          = endSituation(
      "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 1 0 0 - 99",
      0,
      0,
      MultiPointState(target = 5)
    )
    val (out, token) = Backgammon.maybeTransitionMatch(sit)
    "returns the situation unchanged, no token" in {
      token === None
      out === sit
    }
  }

  // ── point wins mid-match (match continues) ────────────────────────────────

  "a single-point win mid-match" should {
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5)))
    "awards 1 point and emits endgame:single" in { token === Some("endgame:single") }
    "resets the board with P1 on 1 point" in {
      out.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((1, 0))
      out.board.history.score === Score(0, 0)
      out.phase === Phase.Transition
      out.board.cubeData === Some(CubeData.init)
    }
    "leaves the match without a status" in { out.status === None }
  }

  // A loser on the bar is still "in contact", but has borne a checker off so can't lose a backgammon
  "a single-point win mid-match with the loser on the bar" should {
    val onBar        = "6,5s,4s,5/12[1s] - - w 15 5 - 1 0 0 - 99"
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(onBar, 15, 5, MultiPointState(5)))
    "awards 1 point and emits endgame:single" in {
      token === Some("endgame:single")
      out.board.history.multiPointState.map(_.p1Points) === Some(1)
    }
  }

  "a Hyper win mid-match with the loser on the bar" should {
    def result(cube: String) =
      Hyper.maybeTransitionMatch(
        endSituation(
          s"6,1s,1s,4/12[1s] - - w 3 0 $cube 1 0 0 - 99",
          3,
          0,
          MultiPointState(9),
          variant = Hyper
        )
      )
    "awards 1 point if the cube was never doubled" in {
      val (out, token) = result("-")
      token === Some("endgame:single")
      out.board.history.multiPointState.map(_.p1Points) === Some(1)
    }
    "awards a backgammon once the cube has been doubled" in {
      val (out, token) = result("1W")
      token === Some("endgame:backgammon")
      out.board.history.multiPointState.map(_.p1Points) === Some(6)
    }
  }

  "a gammon win mid-match" should {
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(gammon, 15, 0, MultiPointState(5)))
    "awards 2 points and emits endgame:gammon" in {
      token === Some("endgame:gammon")
      out.board.history.multiPointState.map(_.p1Points) === Some(2)
    }
  }

  "a backgammon win mid-match" should {
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(backgammon, 15, 0, MultiPointState(9)))
    "awards 3 points and emits endgame:backgammon" in {
      token === Some("endgame:backgammon")
      out.board.history.multiPointState.map(_.p1Points) === Some(3)
    }
  }

  "a dropped-cube win mid-match" should {
    // P2 rejected P1's cube, so play was nominally passed to the winner P1
    val (out, token) =
      Backgammon.maybeTransitionMatch(endSituation(cubeDrop, 0, 0, MultiPointState(5), player = Player.P1))
    "awards the cube value (2) and emits endgame:cubedrop" in {
      token === Some("endgame:cubedrop")
      out.board.history.multiPointState.map(_.p1Points) === Some(2)
    }
  }

  // ── match ends (target reached) ───────────────────────────────────────────

  "the point that reaches the match target" should {
    val start        = MultiPointState(target = 5, p1Points = 4, p2Points = 0)
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, start))
    "does not reset, emits no token" in {
      token === None
      out.board.history.score === Score(15, 5) // final point board is left in place
    }
    "records the winning points and winner returns P1" in {
      out.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((5, 0))
      Backgammon.winner(out) === Some(Player.P1)
    }
    "ends the match as VariantEnd, whatever the point was" in {
      out.status === Some(Status.VariantEnd)
      val gammonEnd = Backgammon.maybeTransitionMatch(endSituation(gammon, 15, 0, start))._1
      val dropEnd   =
        Backgammon.maybeTransitionMatch(endSituation(cubeDrop, 0, 0, start, player = Player.P1))._1
      gammonEnd.status === Some(Status.VariantEnd)
      dropEnd.status === Some(Status.VariantEnd)
    }
  }

  "winner while the match is ongoing" should {
    "returns None" in {
      Backgammon.winner(endSituation(single, 0, 0, MultiPointState(5, 2, 3))) === None
    }
  }

  // ── Crawford ──────────────────────────────────────────────────────────────

  "reaching match point (target - 1) for the first time" should {
    val start        = MultiPointState(target = 5, p1Points = 3, p2Points = 0)
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, start))
    "triggers Crawford: isCrawford true and no cube on the reset board" in {
      token === Some("endgame:single")
      out.board.history.multiPointState.map(_.p1Points) === Some(4)
      out.board.history.multiPointState.map(_.isCrawford) === Some(true)
      out.board.cubeData === None
    }
  }

  "the point after the Crawford game" should {
    // currently the Crawford game (isCrawford = true); P1 wins a single but stays below target
    val start        = MultiPointState(target = 5, p1Points = 2, p2Points = 4, isCrawford = true)
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, start))
    "clears Crawford and restores the cube" in {
      token === Some("endgame:single")
      out.board.history.multiPointState.map(_.isCrawford) === Some(false)
      out.board.cubeData === Some(CubeData.init)
    }
  }

  "a point played while a player is already at match point (post-Crawford)" should {
    // P1 already at target - 1 before this point; P2 wins a single, so the match continues
    // and Crawford must not re-trigger.
    val start        = MultiPointState(target = 5, p1Points = 4, p2Points = 2)
    val (out, token) =
      Backgammon.maybeTransitionMatch(endSituation(singleP2, 5, 15, start, player = Player.P1))
    "does not re-trigger Crawford" in {
      token === Some("endgame:single")
      out.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((4, 3))
      out.board.history.multiPointState.map(_.isCrawford) === Some(false)
      out.board.cubeData === Some(CubeData.init)
    }
  }

  // ── halfMoveClock persistence across points ───────────────────────────────

  "the reset board's halfMoveClock" should {
    // The reset doesn't know who starts the next point, so it carries the clock unchanged; the
    // roll-off adds the boundary +1 when it passes play to P1 (BackgammonMatchGameTest).
    "persist unchanged after P1's final lift" in {
      val (out, _) =
        Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5), halfMoveClock = 7))
      out.board.history.halfMoveClock === 7
    }
    "persist unchanged after P2's final lift" in {
      val (out, _) =
        Backgammon.maybeTransitionMatch(
          endSituation(singleP2, 5, 15, MultiPointState(5), player = Player.P1, halfMoveClock = 7)
        )
      out.board.history.halfMoveClock === 7
    }
    "persist unchanged on a cube drop won by P1" in {
      val (out, _) =
        Backgammon.maybeTransitionMatch(
          endSituation(cubeDrop, 0, 0, MultiPointState(5), player = Player.P1, halfMoveClock = 7)
        )
      out.board.history.halfMoveClock === 7
    }
    "persist unchanged on a cube drop won by P2" in {
      val (out, _) =
        Backgammon.maybeTransitionMatch(
          endSituation(cubeDropP2, 0, 0, MultiPointState(5), player = Player.P2, halfMoveClock = 7)
        )
      out.board.history.halfMoveClock === 7
    }
  }

  "the reset board's placeholder player" should {
    "be the loser after a lift, and the winner after a cube drop" in {
      Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5)))._1.player === Player.P2
      Backgammon
        .maybeTransitionMatch(endSituation(singleP2, 5, 15, MultiPointState(5), player = Player.P1))
        ._1
        .player === Player.P1
      Backgammon
        .maybeTransitionMatch(endSituation(cubeDrop, 0, 0, MultiPointState(5), player = Player.P1))
        ._1
        .player === Player.P1
      Backgammon
        .maybeTransitionMatch(endSituation(cubeDropP2, 0, 0, MultiPointState(5), player = Player.P2))
        ._1
        .player === Player.P2
    }
    "clear lastTurn" in {
      val sit          = endSituation(single, 15, 5, MultiPointState(5))
      val withLastTurn =
        sit.withHistory(sit.board.history.copy(lastTurn = List(format.Uci.DiceRoll(List(3, 4)))))
      Backgammon.maybeTransitionMatch(withLastTurn)._1.board.history.lastTurn === Nil
    }
  }

  // ── only the roll-off is valid in Transition ──────────────────────────────

  "the reset board at the start of a new point" should {
    "forbid doubles in Transition, and allow them once Playing" in {
      val (reset, _) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5)))
      reset.phase === Phase.Transition
      Backgammon.validDiceRolls(reset).forall(_.dice.toSet.size == 2) === true
      Backgammon.validDiceRolls(reset.copy(phase = Phase.Playing)).exists(_.dice.toSet.size == 1) === true
    }
  }

  "a situation in Transition" should {
    // a reset non-Crawford board has a centred cube, and empty lastTurn/currentTurn: once
    // Playing, both a cube offer and an EndTurn would be valid on it
    val (reset, _) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5)))
    val playing    = reset.copy(phase = Phase.Playing)

    "offer only the roll-off (dice rolls, no doubles)" in {
      reset.actions.nonEmpty === true
      reset.actions.forall {
        case dr: DiceRoll => dr.dice.toSet.size == 2
        case _            => false
      } === true
      reset.canOnlyRollDice === true
    }
    "offer no EndTurn" in {
      Backgammon.validEndTurn(reset) === None
      reset.endTurns === Nil
      Backgammon.validEndTurn(playing) must beSome
    }
    "offer no cube action" in {
      reset.board.cubeData === Some(CubeData.init)
      reset.cubeActions === Nil
      playing.cubeActions.nonEmpty === true
    }
    "on the Crawford point too (no cube, no EndTurn, no doubles)" in {
      val start         = MultiPointState(target = 5, p1Points = 3, p2Points = 0)
      val (crawford, _) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, start))
      crawford.phase === Phase.Transition
      crawford.board.cubeData === None
      crawford.endTurns === Nil
      crawford.cubeActions === Nil
      crawford.diceRolls.forall(_.dice.toSet.size == 2) === true
    }
    "leave Transition after the roll-off" in {
      reset.diceRolls.head.situationAfter.phase === Phase.Playing
    }
  }

  "the reset board after a cube drop" should {
    "be in Transition" in {
      val (out, _) =
        Backgammon.maybeTransitionMatch(endSituation(cubeDrop, 0, 0, MultiPointState(5), player = Player.P1))
      out.phase === Phase.Transition
    }
  }

}
