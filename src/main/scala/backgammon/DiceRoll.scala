package strategygames.backgammon

import strategygames.backgammon.format.Uci

case class DiceRoll(
    dice: List[Int], // each entry gives a value for a dice
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def player = situationBefore.player

  def situationAfter = Situation(finalizeAfter, player)

  def finalizeAfter: Board = after updateHistory { h =>
    h.copy(
      currentTurn = h.currentTurn :+ toUci,
      // the first roll of a point has happened, so the start-of-point constraint lifts
      isFirstRollOfPoint = false
    )
  }

  lazy val lazySituationAfter = situationAfter

  def withHistory(h: History) = copy(after = after withHistory h)

  def toUci: Uci.DiceRoll = Uci.DiceRoll(dice)

  override def toString = toUci.uci

}
