package strategygames.togyzkumalak

import strategygames.{ ActionStrs, GameLogic }
import strategygames.format.pgn.{ Reader, Tag, Tags }
import strategygames.togyzkumalak.format.Forsyth
import strategygames.togyzkumalak.variant.Mangala

// lila takes back by trimming the record and replaying it through Reader (Rewind.scala), rather
// than through the Replay methods the other Mangala tests use. Each takeback has to land on the
// position the fixture was in before.
class MangalaTakebackTest extends MangalaTest {

  // the two trims lila makes. An empty last turn says that the turn before it was completed.
  def dropTurn(actionStrs: ActionStrs): ActionStrs = actionStrs.dropRight(1) :+ Vector()

  def dropAction(actionStrs: ActionStrs): ActionStrs =
    if (actionStrs.last.size <= 1) dropTurn(actionStrs)
    else actionStrs.dropRight(1) :+ actionStrs.last.dropRight(1)

  def takeback(game: Game, trim: ActionStrs => ActionStrs): Game =
    Reader
      .replayResultFromActionStrs(
        GameLogic.Togyzkumalak(),
        game.actionStrs,
        trim,
        Tags(List(Tag(_.Variant, Mangala.name), Tag(_.FEN, Mangala.initialFen.value)))
      )
      .andThen(_.valid)
      .fold(e => sys.error(s"takeback from ${game.actionStrs} refused: $e"), _.state.toTogyzkumalak)

  // the start, then the game after each action
  def positions(fixture: List[(String, String)]): List[Game] =
    fixture.scanLeft(mangalaFromFen(Mangala.initialFen.value)) { case (game, (uci, _)) =>
      mangalaPlay(game, List(uci)).fold(e => sys.error(s"$uci refused: $e"), identity)
    }

  // what has to be restored; fullmove is part of the FEN here
  def state(game: Game) = (Forsyth.>>(game).value, game.plies, game.turnCount, game.actionStrs)

  "a takeback" should {
    "undo a single action, whether a Move, a Lift mid-turn or one that ended the game" in {
      foreach(MangalaFixtures.all) { fixture =>
        val games = positions(fixture)
        games.tail.map(g => state(takeback(g, dropAction))) === games.init.map(state)
      }
    }
    "undo a whole turn, Lifts included" in {
      foreach(MangalaFixtures.all) { fixture =>
        val games = positions(fixture)
        games.tail.map(g => state(takeback(g, dropTurn))) ===
          games.tail.map(g => state(games(g.plies - games.head.plies - g.actionStrs.last.size)))
      }
    }
  }
}
