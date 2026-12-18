package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ Player, Score }
import strategygames.backgammon.format.FEN
import strategygames.backgammon.variant.{ Backgammon, Hyper, Variant }

class BackgammonPointValueTest extends BackgammonTest with ValidatedMatchers {

  // Build a board where P1 has won the point (borne off every checker) and P2 is the loser.
  // pointValue is scored from the loser's perspective, so all tests query
  // Situation(_, P2).pointValue. Once the point is complete it depends only on the loser's
  // own state: whether they have borne any checker off (single), and if not, whether a
  // checker is stuck on the bar or in the opponent's home (backgammon) rather than safely
  // home (gammon).
  private def board(fenStr: String, p1Score: Int, p2Score: Int, variant: Variant): Board = {
    val fen = FEN(fenStr)
    Board(
      fen.pieces,
      History(score = Score(p1Score, p2Score)),
      variant,
      fen.pocketData,
      List.empty,
      fen.cubeData
    )
  }

  private def loserPointValue(b: Board): Int = Situation(b, Player.P2).pointValue

  // ── Backgammon: single / gammon / backgammon (no cube) ────────────────────

  "single win (loser has borne off at least one piece)" should {
    // P2 has borne off 5, 10 remain in P2's home: race, score != 0 → single
    val b = board("6,5s,5s,4/12[] - - w 15 5 - 1 0 0 - 99", 15, 5, Backgammon)
    "pointValue is the cube value (x1)" in { loserPointValue(b) === 1 }
  }

  "gammon (loser has borne off nothing, no piece stuck in opponent's home)" should {
    val b = board("6,5s,5s,5s,3/12[] - - w 15 0 - 1 0 0 - 99", 15, 0, Backgammon)
    "pointValue is cube value x2" in { loserPointValue(b) === 2 }
  }

  "backgammon via a piece in the opponent's home (still a race)" should {
    // one loser checker sits in P1's home (index 0); winner is off, so no contact
    val b = board("6,5s,5s,4s,3/11,1s[] - - w 15 0 - 1 0 0 - 99", 15, 0, Backgammon)
    "pointValue is cube value x3" in { loserPointValue(b) === 3 }
  }

  "backgammon via a checker on the bar (not a race — contact remains)" should {
    val b = board("6,5s,5s,4s,3/12[1s] - - w 15 0 - 1 0 0 - 99", 15, 0, Backgammon)
    "pointValue is cube value x3" in { loserPointValue(b) === 3 }
  }

  // ── Still in contact: a backgammon unless the loser has borne a checker off ──

  "a point still in contact" should {
    val contact = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 1 0 0 - 99"
    "be worth cube value x3 if the loser has borne nothing off" in {
      loserPointValue(board(contact, 0, 0, Backgammon)) === 3
    }
    "be worth the cube value (x1) once the loser has borne a checker off" in {
      loserPointValue(board(contact, 0, 1, Backgammon)) === 1
    }
  }

  "a Hyper point still in contact" should {
    def contact(cube: String) = s"9,1S,1S,1S/9,1s,1s,1s[] - - w 0 0 $cube 1 0 0 - 99"
    "be worth 1 if the cube was never doubled" in {
      loserPointValue(board(contact("-"), 0, 0, Hyper)) === 1
    }
    "be worth cube value x3 = 6 once the cube has been doubled" in {
      loserPointValue(board(contact("1W"), 0, 0, Hyper)) === 6
    }
    "be worth the cube value (2) once the loser has borne a checker off" in {
      loserPointValue(board(contact("1W"), 0, 1, Hyper)) === 2
    }
  }

  // ── Cube value scaling ────────────────────────────────────────────────────

  "gammon with the cube at 4" should {
    val b = board("6,5s,5s,5s,3/12[] - - w 15 0 2W 1 0 0 - 99", 15, 0, Backgammon)
    "pointValue is 4 x 2 = 8" in { loserPointValue(b) === 8 }
  }

  // ── Cube drop (rejected) — value is the cube value regardless of position ──

  "a dropped (rejected) cube in a gammon position" should {
    // cube offered to 2 then dropped; even though it is a gammon position, only the
    // cube value is awarded
    val b = board("6,5s,5s,5s,3/12[] - - w 15 0 1Wx 1 0 0 - 99", 15, 0, Backgammon)
    "pointValue is the cube value (2), not the gammon value" in { loserPointValue(b) === 2 }
  }

  // ── Hyper: Jacoby rule (gammons/backgammons only count once cube is doubled) ─

  "Hyper gammon position with the cube never doubled (Jacoby)" should {
    val b = board("6,1s,1s,1s,3/12[] - - w 3 0 - 1 0 0 - 99", 3, 0, Hyper)
    "pointValue is 1 (no gammon without a double)" in { loserPointValue(b) === 1 }
  }

  "Hyper gammon position after the cube has been doubled" should {
    val b = board("6,1s,1s,1s,3/12[] - - w 3 0 1W 1 0 0 - 99", 3, 0, Hyper)
    "pointValue is cube value x2 = 4" in { loserPointValue(b) === 4 }
  }

  // ── Wrapper delegation ────────────────────────────────────────────────────

  "the wrapper Situation.pointValue" should {
    val bgGammon =
      board("6,5s,5s,5s,3/12[] - - w 15 0 - 1 0 0 - 99", 15, 0, Backgammon)
    val wrapped  = strategygames.Situation.Backgammon(Situation(bgGammon, Player.P2))
    "with no player, return the ended point's value (situation.player as loser)" in {
      wrapped.pointValue(None) === Some(2)
    }
    "with a player, return the value if that player lost" in {
      wrapped.pointValue(Some(Player.P2)) === Some(2)
      wrapped.pointValue(Some(Player.P1)) === Some(1)
    }
    "return None for a non-backgammon game" in {
      strategygames.Situation
        .wrap(strategygames.chess.Situation.apply(strategygames.chess.variant.Standard))
        .pointValue(Some(Player.P1)) === None
    }
  }

}
