package strategygames.backgammon

import strategygames.backgammon.format.Uci

case class Drop(
    piece: Piece,
    pos: Pos,
    situationBefore: Situation,
    after: Board,
    capture: Option[Pos] = None
) extends Action(situationBefore, after) {

  def player = situationBefore.player

  def situationAfter =
    Situation(finalizeAfter, player)

  def finalizeAfter: Board = after updateHistory { h =>
    h.copy(
      currentTurn = h.currentTurn :+ toUci,
      forcedTurn = h.forcedTurnPersists(situationBefore, this),
      justUsedUndo = false
    )
  }

  lazy val lazySituationAfter =
    Situation(lazyFinalizeAfter, situationBefore.player)

  def lazyFinalizeAfter: Board = after updateHistory { h =>
    h.copy(
      currentTurn = h.currentTurn :+ toUci
    )
  }

  def captureList = capture.map(List(_))

  def diceUsed = (Pos.barIndex(player) - pos.index).abs

  def toUci: Uci.Drop = Uci.Drop(piece.role, pos, captureList)

  override def toString = toUci.uci

}
