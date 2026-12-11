package strategygames.togyzkumalak

import cats.data.Validated

import strategygames.togyzkumalak.format.{ FEN, Forsyth, Uci }
import strategygames.togyzkumalak.variant.Mangala

class MangalaTest extends TogyzkumalakTest {

  def mangalaFromFen(fen: String): Game = Game(Some(Mangala), Some(FEN(fen)))

  // the FEN without its fullmove field, which is what MangalaFixtures records
  def fenWithoutFullMove(game: Game): String =
    Forsyth.>>(game).value.split(' ').take(FEN.fullMoveIndex).mkString(" ")

  // unlike playActionStrs, an action string that doesn't parse fails rather than being dropped
  def mangalaPlay(game: Game, actionStrs: Seq[String]): Validated[String, Game] =
    Uci.readList(actionStrs.mkString(" ")) match {
      case Some(ucis) => playUciList(game, ucis)
      case None       => Validated.invalid(s"Invalid action strs: ${actionStrs.mkString(" ")}")
    }

  def mangalaPlay(fen: String, actionStrs: String*): Validated[String, Game] =
    mangalaPlay(mangalaFromFen(fen), actionStrs)

}
