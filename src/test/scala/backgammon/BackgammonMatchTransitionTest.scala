package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ MultiPointState, Player, Score }
import strategygames.backgammon.format.FEN
import strategygames.backgammon.variant.{ Backgammon, Variant }

class BackgammonMatchTransitionTest extends BackgammonTest with ValidatedMatchers {

  // A situation at the end of a point: P1 has usually just borne off (score.p1 == 15) and
  // P2 is the loser, so we set the player to the loser (as the game-ending Lift would).
  private def endSituation(
      fenStr: String,
      p1Score: Int,
      p2Score: Int,
      mps: MultiPointState,
      loser: Player = Player.P2,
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
      loser
    )
  }

  private val single     = "6,5s,5s,4/12[] - - w 15 5 - 1 0 0 - 99"      // P1 wins, P2 borne off 5
  private val singleP2   = "12/10,5S,5S[] - - w 5 15 - 1 0 0 - 99"        // P2 wins, P1 borne off 5
  private val gammon     = "6,5s,5s,5s,3/12[] - - w 15 0 - 1 0 0 - 99"    // P1 wins, P2 borne off 0
  private val backgammon = "6,5s,5s,4s,3/11,1s[] - - w 15 0 - 1 0 0 - 99" // P2 checker in P1 home
  private val cubeDrop    =
    "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 1wx 1 0 0 - 99"      // cube (value 2, P1) dropped

  // ── no transition ─────────────────────────────────────────────────────────

  "maybeTransitionMatch on a single game (no multiPointState)" should {
    val fen = FEN(gammon)
    val sit = Situation(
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
      out.board.history.isFirstRollOfPoint === true
      out.board.cubeData === Some(CubeData.init)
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
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(cubeDrop, 0, 0, MultiPointState(5)))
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
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(singleP2, 5, 15, start, loser = Player.P1))
    "does not re-trigger Crawford" in {
      token === Some("endgame:single")
      out.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((4, 3))
      out.board.history.multiPointState.map(_.isCrawford) === Some(false)
      out.board.cubeData === Some(CubeData.init)
    }
  }

  // ── halfMoveClock persistence across points ───────────────────────────────

  "the reset board's halfMoveClock" should {
    "persist and add one only when P1 made the final lift and P1 starts next" in {
      // P1 wins the point (final lift by P1): +1 iff the (random) next start player is P1
      val (out, _) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5), halfMoveClock = 7))
      out.board.history.halfMoveClock === 7 + (if (out.player == Player.P1) 1 else 0)
    }
    "persist unchanged when P2 made the final lift" in {
      val (out, _) =
        Backgammon.maybeTransitionMatch(endSituation(singleP2, 5, 15, MultiPointState(5), loser = Player.P1, halfMoveClock = 7))
      out.board.history.halfMoveClock === 7
    }
    "advance on a cube drop won by P1 when P1 starts next (same rule as a lift)" in {
      // cubeDrop's cube is owned by P1, so P1 wins the point
      val (out, _) = Backgammon.maybeTransitionMatch(endSituation(cubeDrop, 0, 0, MultiPointState(5), halfMoveClock = 7))
      out.board.history.halfMoveClock === 7 + (if (out.player == Player.P1) 1 else 0)
    }
  }

  // ── first-roll / no-doubles rule at the start of a point ──────────────────

  "the reset board at the start of a new point" should {
    "forbids doubles until the first roll, then allows them" in {
      val fresh = Situation(Board.init(Backgammon), Player.P1)
      Backgammon.validDiceRolls(fresh).forall(_.dice.toSet.size == 2) === true

      val rolled =
        Situation(Board.init(Backgammon).copy(history = History(isFirstRollOfPoint = false)), Player.P1)
      Backgammon.validDiceRolls(rolled).exists(_.dice.toSet.size == 1) === true
    }
  }

}
