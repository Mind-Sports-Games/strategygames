package strategygames.togyzkumalak

import org.specs2.matcher.ValidatedMatchers

import strategygames.Player
import strategygames.togyzkumalak.format.{ FEN, Uci }
import strategygames.togyzkumalak.variant.Mangala

// Real games replayed action by action, checking the board, both scores and the player to move
// after every action against MangalaFixtures.
class MangalaReplayTest extends MangalaTest with ValidatedMatchers {

  def playerOf(fen: String): Player = if (fen.split(' ')(3) == "S") Player.P1 else Player.P2

  // a turn ends whenever the player to move changes: after a Move, or the action ending the game
  def turns(fixture: List[(String, String)]): Vector[Vector[String]] =
    fixture
      .foldLeft((Vector.empty[Vector[String]], Vector.empty[String], Player.P1: Player)) {
        case ((done, current, player), (uci, fen)) =>
          if (playerOf(fen) == player) (done, current :+ uci, player)
          else (done :+ (current :+ uci), Vector.empty, playerOf(fen))
      } match {
      case (done, current, _) => if (current.isEmpty) done else done :+ current
    }

  // every action, and the position after it, as played through Game
  def playThrough(fixture: List[(String, String)]): List[(Game, Game)] =
    fixture
      .foldLeft((mangalaFromFen(Mangala.initialFen.value), List.empty[(Game, Game)])) {
        case ((game, acc), (uci, _)) =>
          val next = mangalaPlay(game, List(uci)).fold(e => sys.error(s"$uci refused: $e"), identity)
          (next, (game, next) :: acc)
      }
      ._2
      .reverse

  def replayed(fixture: List[(String, String)]): (Game, List[(Game, Uci.WithSan)], Option[String]) =
    Replay.gameWithUciWhileValid(
      turns(fixture),
      Player.P1,
      playerOf(fixture.last._2),
      Mangala.initialFen,
      Mangala
    )

  def checkFixture(name: String, fixture: List[(String, String)]) = {

    s"$name played action by action" should {
      val played = playThrough(fixture)

      "reach the expected position after every action" in {
        played.map { case (_, g) => fenWithoutFullMove(g) } === fixture.map(_._2)
      }
      "keep all 48 stones accounted for" in {
        played.forall { case (_, g) => g.situation.board.valid(true) } must beTrue
      }
      "offer each of the mover's non-empty pits as exactly one Move or one Lift" in {
        played.forall { case (before, _) =>
          val s     = before.situation
          val pits  = s.board.pieces.collect {
            case (pos, (piece, _)) if piece.player == s.player => pos
          }.toSet
          val moves = s.moves.keySet
          val lifts = s.lifts.keySet
          (moves intersect lifts).isEmpty && (moves union lifts) == pits
        } must beTrue
      }
      "only end on the last action" in {
        played.init.forall { case (_, g) => !g.situation.end } must beTrue
      }
      "group the actions into turns" in {
        played.last._2.actionStrs === turns(fixture)
      }
    }

    s"$name replayed from its record" should {
      "reach the same game as playing it" in {
        val (_, games, error) = replayed(fixture)
        val played            = playThrough(fixture).last._2
        error must beNone
        games.size === fixture.size
        games.map { case (g, _) => fenWithoutFullMove(g) } === fixture.map(_._2)
        games.last._1.actionStrs === played.actionStrs
        games.last._1.plies === played.plies
        games.last._1.turnCount === played.turnCount
        games.map { case (_, uci) => uci.uci.uci } === fixture.map(_._1)
      }
    }
  }

  checkFixture("X4BBEiZr", MangalaFixtures.zkX4BBEiZr)
  checkFixture("FJenk3KK", MangalaFixtures.zkFJenk3KK)
  checkFixture("eM8lOsme", MangalaFixtures.zkeM8lOsme)
  checkFixture("1S7pQDpB", MangalaFixtures.zk1S7pQDpB)
  checkFixture("VEXz5FSW", MangalaFixtures.zkVEXz5FSW)
  checkFixture("Nhy8xPQ4", MangalaFixtures.zkNhy8xPQ4)
  checkFixture("the PlayOK record", MangalaFixtures.playOkLap)

  def finalGame(fixture: List[(String, String)]): Game = playThrough(fixture).last._2

  "X4BBEiZr" should {
    "start with a Lift and P1 moving again" in {
      MangalaFixtures.zkX4BBEiZr.take(2).map(_._1) === List("^d1", "f1d2")
      turns(MangalaFixtures.zkX4BBEiZr).head === Vector("^d1", "f1d2")
    }
    "end on a Lift to 24 that empties P2's side, so P2 sweeps P1's last stone to win 25-23" in {
      val g = finalGame(MangalaFixtures.zkX4BBEiZr)
      MangalaFixtures.zkX4BBEiZr.last._1 === "^a2"
      g.situation.end must beTrue
      g.situation.board.history.score === strategygames.Score(23, 25)
      g.situation.winner === Some(Player.P2)
    }
  }

  "FJenk3KK" should {
    "end in a 24-24 draw after a sweep to the opponent" in {
      val g = finalGame(MangalaFixtures.zkFJenk3KK)
      g.situation.end must beTrue
      g.situation.board.history.score === strategygames.Score(24, 24)
      g.situation.winner must beNone
    }
  }

  "eM8lOsme" should {
    "stop at 25 with stones still on the board" in {
      val g = finalGame(MangalaFixtures.zkeM8lOsme)
      MangalaFixtures.zkeM8lOsme.size === 11
      g.situation.end must beTrue
      g.situation.board.history.score === strategygames.Score(8, 25)
      g.situation.board.stoneCount must be_>(0)
      g.situation.winner === Some(Player.P2)
    }
  }

  "Nhy8xPQ4" should {
    "have P2 lap past P1's store, and capture a stone sown opposite on the same lap" in {
      val (before, after) = playThrough(MangalaFixtures.zkNhy8xPQ4)(19)
      MangalaFixtures.zkNhy8xPQ4(19)._1 === "b2f2"
      before.situation.board.pieces(Pos.B2)._2 === 10
      before.situation.board.pieces.get(Pos.F2) must beNone
      before.situation.board.pieces.get(Pos.F1) must beNone
      before.situation.board.history.score === strategygames.Score(10, 11)
      // one stone sown into P2's store, then f2 and f1 captured
      after.situation.board.history.score === strategygames.Score(10, 14)
    }
  }

  "the PlayOK record" should {
    "end with 14 stones from e1 lapping the board back to e1, a Move rather than a Lift" in {
      val (before, after) = playThrough(MangalaFixtures.playOkLap).last
      before.situation.board.pieces(Pos.E1)._2 === 14
      before.situation.moves.get(Pos.E1).map(_.map(_.dest)) === Some(List(Pos.E1))
      before.situation.lifts.keySet must not(contain(Pos.E1))
      after.player === Player.P2
      after.situation.end must beFalse
      after.situation.board.history.score === strategygames.Score(4, 3)
    }
  }

  "the fullmove number" should {
    "count completed turns, so it ends at 1 + turns / 2" in {
      val g = finalGame(MangalaFixtures.zkX4BBEiZr)
      FEN(format.Forsyth.>>(g).value).fullMove === Some(1 + turns(MangalaFixtures.zkX4BBEiZr).size / 2)
    }
  }
}
