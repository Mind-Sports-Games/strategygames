package strategygames.togyzkumalak

import scala.util.Random

import strategygames.{ Player, Status }
import strategygames.togyzkumalak.format.Forsyth
import strategygames.togyzkumalak.variant.Mangala

// Whole games of Mangala played with random legal actions, to find the positions no
// hand-built test thought of: a side with only Lifts, a long chain of Lifts, a sweep, a lap.
class MangalaRandomGameTest extends MangalaTest {

  // one action chosen from every Move and Lift the situation allows
  private def act(rng: Random, g: Game): Game = {
    val s                   = g.situation
    // specs2's seqToValueChecks hijacks flatten, so flatMap the lists out by hand
    val moves: Vector[Move] = s.moves.values.toVector.flatMap(ms => ms)
    val lifts: Vector[Lift] = s.lifts.values.toVector
    if (moves.isEmpty && lifts.isEmpty) sys.error(s"no legal action in ${Forsyth.>>(g)}")
    val i                   = rng.nextInt(moves.size + lifts.size)
    // specs2 puts its own apply on Seq, so index by dropping rather than by apply
    if (i < moves.size) g.apply(moves.drop(i).head)
    else g.apply(lifts.drop(i - moves.size).head)
  }

  // every game in the sequence, from the start to the end
  private def playRandom(seed: Int, limit: Int = 1000): List[Game] = {
    val rng   = new Random(seed)
    val games = Iterator
      .iterate(mangalaFromFen(Mangala.initialFen.value))(g => if (g.situation.end) g else act(rng, g))
      .take(limit)
      .toList
    games.take(games.indexWhere(_.situation.end) + 1)
  }

  private def played(seed: Int): List[Game] = {
    val games = playRandom(seed)
    if (games.isEmpty || !games.last.situation.end) sys.error(s"the random game on seed ${seed} never ended")
    games
  }

  private def isLift(actionStr: String) = actionStr.startsWith("^")

  "many random games of Mangala" should {
    val games = (1 to 200).map(played)

    "all end on the variant end" in {
      games.forall(_.last.situation.status == Some(Status.VariantEnd)) must beTrue
    }
    "keep all 48 stones accounted for after every action" in {
      games.forall(_.forall(_.situation.board.valid(true))) must beTrue
    }
    "always offer an action until the game ends" in {
      games.forall(_.init.forall(g => g.situation.moves.nonEmpty || g.situation.lifts.nonEmpty)) must beTrue
    }
    "end with a store over 24, or an empty board" in {
      games.forall { gs =>
        val b = gs.last.situation.board
        b.history.score.p1 > 24 || b.history.score.p2 > 24 || b.stoneCount == 0
      } must beTrue
    }
    "decide the winner on the score" in {
      games.forall { gs =>
        val score = gs.last.situation.board.history.score
        gs.last.situation.winner == (
          if (score.p1 > score.p2) Some(Player.P1)
          else if (score.p2 > score.p1) Some(Player.P2)
          else None
        )
      } must beTrue
    }
    "only continue a turn after a Lift, and end every turn but the last with a Move" in {
      games.forall { gs =>
        val turns = gs.last.actionStrs
        turns.forall(_.init.forall(isLift)) &&
        turns.init.forall(t => !isLift(t.last))
      } must beTrue
    }
    "include Lifts, chains of Lifts and game-ending Lifts" in {
      val turns = games.flatMap(_.last.actionStrs)
      turns.exists(_.exists(isLift)) must beTrue
      turns.exists(_.filter(isLift).size >= 2) must beTrue
      games.exists(gs => isLift(gs.last.actionStrs.last.last)) must beTrue
    }
    "replay each record back to the same position" in {
      games.forall { gs =>
        val g          = gs.last
        val (_, rs, e) = Replay.gameWithUciWhileValid(
          g.actionStrs,
          Player.P1,
          g.player,
          Mangala.initialFen,
          Mangala
        )
        e.isEmpty && rs.lastOption.map(r => Forsyth.>>(r._1)) == Some(Forsyth.>>(g))
      } must beTrue
    }
  }
}
