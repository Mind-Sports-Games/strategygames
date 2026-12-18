package strategygames.backgammon
package variant

import strategygames.backgammon._
import strategygames.{ GameFamily, Player }

case object Hyper
    extends Variant(
      id = 4,
      key = "hyper",
      name = "Hyper",
      standardInitialPosition = false,
      boardSize = Board.Dim12x2
    ) {

  def gameFamily: GameFamily = GameFamily.Backgammon()

  override def numStartingPiecesPerPlayer: Int = 3

  // gammon and backgammon only count when the cube has been doubled in Hyper (Jacoby Rule)
  override def gammonsCount(board: Board): Boolean = board.hasDoubledCube

  override def gammonWin(situation: Situation) =
    if (gammonsCount(situation.board)) super.gammonWin(situation)
    else false

  override def gammonPosition(situation: Situation, player: Player) =
    if (gammonsCount(situation.board)) super.gammonPosition(situation, player)
    else false

  override def backgammonWin(situation: Situation) =
    if (gammonsCount(situation.board)) super.backgammonWin(situation)
    else false

  override def backgammonPosition(situation: Situation, player: Player) =
    if (gammonsCount(situation.board)) super.backgammonPosition(situation, player)
    else false

  override def initialFen =
    format.FEN("9,1S,1S,1S/9,1s,1s,1s[] - - w 0 0 - 1 0 0 F 1")

}
