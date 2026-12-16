package strategygames.yonkoma

import strategygames.yonkoma.format.Uci

case class Move(
    piece: Piece,
    orig: Pos,
    dest: Pos,
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def situationAfter = Situation(finalizeAfter, !player)

  def finalizeAfter: Board = after updateHistory { h =>
    h.copy(
      lastTurn = h.currentTurn :+ toUci,
      currentTurn = List(),
      halfMoveClock = h.halfMoveClock + 1
    )
  }

  def toUci: Uci.Move = Uci.Move(orig, dest)

  override def toString = s"$piece ${toUci.uci}"
}
