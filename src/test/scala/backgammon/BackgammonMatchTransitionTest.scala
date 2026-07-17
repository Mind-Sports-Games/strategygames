package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ MultiPointState, Player, Score }
import strategygames.backgammon.format.FEN
import strategygames.backgammon.variant.{ Backgammon, Variant }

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
    val (out, token) =
      Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, MultiPointState(5)), Some(Player.P1))
    "awards 1 point and emits endgame:single with the start player" in {
      token === Some("endgame:single:p1")
    }
    "resets the board with P1 on 1 point" in {
      out.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((1, 0))
      out.board.history.score === Score(0, 0)
      out.board.history.isFirstRollOfPoint === true
      out.board.cubeData === Some(CubeData.init)
    }
  }

  "a gammon win mid-match" should {
    val (out, token) =
      Backgammon.maybeTransitionMatch(endSituation(gammon, 15, 0, MultiPointState(5)), Some(Player.P2))
    "awards 2 points and emits endgame:gammon with the start player" in {
      token === Some("endgame:gammon:p2")
      out.board.history.multiPointState.map(_.p1Points) === Some(2)
    }
  }

  "a backgammon win mid-match" should {
    val (out, token) =
      Backgammon.maybeTransitionMatch(endSituation(backgammon, 15, 0, MultiPointState(9)), Some(Player.P1))
    "awards 3 points and emits endgame:backgammon with the start player" in {
      token === Some("endgame:backgammon:p1")
      out.board.history.multiPointState.map(_.p1Points) === Some(3)
    }
  }

  "a dropped-cube win mid-match" should {
    // P2 rejected P1's cube, so play was nominally passed to the winner P1
    val (out, token) =
      Backgammon.maybeTransitionMatch(
        endSituation(cubeDrop, 0, 0, MultiPointState(5), player = Player.P1),
        Some(Player.P1)
      )
    "awards the cube value (2) and emits endgame:cubedrop with the start player" in {
      token === Some("endgame:cubedrop:p1")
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
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, start), Some(Player.P1))
    "triggers Crawford: isCrawford true and no cube on the reset board" in {
      token === Some("endgame:single:p1")
      out.board.history.multiPointState.map(_.p1Points) === Some(4)
      out.board.history.multiPointState.map(_.isCrawford) === Some(true)
      out.board.cubeData === None
    }
  }

  "the point after the Crawford game" should {
    // currently the Crawford game (isCrawford = true); P1 wins a single but stays below target
    val start        = MultiPointState(target = 5, p1Points = 2, p2Points = 4, isCrawford = true)
    val (out, token) = Backgammon.maybeTransitionMatch(endSituation(single, 15, 5, start), Some(Player.P1))
    "clears Crawford and restores the cube" in {
      token === Some("endgame:single:p1")
      out.board.history.multiPointState.map(_.isCrawford) === Some(false)
      out.board.cubeData === Some(CubeData.init)
    }
  }

  "a point played while a player is already at match point (post-Crawford)" should {
    // P1 already at target - 1 before this point; P2 wins a single, so the match continues
    // and Crawford must not re-trigger.
    val start        = MultiPointState(target = 5, p1Points = 4, p2Points = 2)
    val (out, token) =
      Backgammon.maybeTransitionMatch(endSituation(singleP2, 5, 15, start, player = Player.P1), Some(Player.P2))
    "does not re-trigger Crawford" in {
      token === Some("endgame:single:p2")
      out.board.history.multiPointState.map(m => (m.p1Points, m.p2Points)) === Some((4, 3))
      out.board.history.multiPointState.map(_.isCrawford) === Some(false)
      out.board.cubeData === Some(CubeData.init)
    }
  }

  // ── halfMoveClock persistence across points ───────────────────────────────

  // forcedStartPlayer makes the (otherwise random) next start player deterministic here.
  "the reset board's halfMoveClock" should {
    "advance by one when P1's final lift is followed by P1 starting the next point" in {
      // P1's lift passes play to P2 (+0 from the lift): the P2→P1 handoff is only real when P1 starts
      val (out, _) = Backgammon.maybeTransitionMatch(
        endSituation(single, 15, 5, MultiPointState(5), halfMoveClock = 7),
        Some(Player.P1)
      )
      out.board.history.halfMoveClock === 8
    }
    "stay unchanged when P1's final lift is followed by P2 starting the next point" in {
      val (out, _) = Backgammon.maybeTransitionMatch(
        endSituation(single, 15, 5, MultiPointState(5), halfMoveClock = 7),
        Some(Player.P2)
      )
      out.board.history.halfMoveClock === 7
    }
    "stay unchanged when P2 made the final lift (the pass to P1 was already counted)" in {
      val (out, _) = Backgammon.maybeTransitionMatch(
        endSituation(singleP2, 5, 15, MultiPointState(5), player = Player.P1, halfMoveClock = 7),
        Some(Player.P1)
      )
      out.board.history.halfMoveClock === 7
    }
    "stay unchanged on a cube drop won by P1 (P2's reject already counted the pass)" in {
      val (out, _) = Backgammon.maybeTransitionMatch(
        endSituation(cubeDrop, 0, 0, MultiPointState(5), player = Player.P1, halfMoveClock = 7),
        Some(Player.P1)
      )
      out.board.history.halfMoveClock === 7
    }
    "advance by one on a cube drop won by P2 when P1 starts next" in {
      val (out, _) = Backgammon.maybeTransitionMatch(
        endSituation(cubeDropP2, 0, 0, MultiPointState(5), player = Player.P2, halfMoveClock = 7),
        Some(Player.P1)
      )
      out.board.history.halfMoveClock === 8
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
