package strategygames.backgammon

import strategygames.backgammon.format.Uci

case class Undo(
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def player = situationBefore.player

  def situationAfter =
    Situation(finalizeAfter, player)

  def finalizeAfter: Board = after updateHistory { h =>
    h.copy(
      currentTurn = h.currentTurn.dropRight(1),
      forcedTurn = false,
      justUsedUndo = true
    )
  }

  lazy val lazySituationAfter = situationAfter

  def toUci: Uci.Undo = Uci.Undo()

  override def toString = toUci.uci

}
