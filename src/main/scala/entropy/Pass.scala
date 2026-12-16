package strategygames.entropy

import strategygames.entropy.format.Uci

case class Pass(
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def player = situationBefore.player

  def situationAfter = Situation(finalizeAfter, !player)

  def finalizeAfter: Board = after.afterTurnBy(player) updateHistory { h =>
    h.copy(
      lastTurn = h.currentTurn :+ toUci,
      currentTurn = List(),
      halfMoveClock = h.halfMoveClock + 1
    )
  }

  lazy val lazySituationAfter = situationAfter

  def toUci: Uci.Pass = Uci.Pass()

  override def toString = toUci.uci

}
