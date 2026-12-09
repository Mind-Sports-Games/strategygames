package strategygames.yonkoma

import strategygames.yonkoma.format.Uci

// a skipped turn: the only action of a player who has no legal move
case class Pass(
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

  def toUci: Uci.Pass = Uci.Pass()

  override def toString = toUci.uci

}
