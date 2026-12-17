package strategygames.backgammon

import strategygames.Player
import strategygames.backgammon.format.Uci

case class DiceRoll(
    dice: List[Int], // each entry gives a value for a dice
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def player = situationBefore.player

  // A roll in Transition is the roll-off: the dice are P2's then P1's (the 2024 opening-roll
  // order), and the higher die's owner starts and plays both. A tie can't happen: doubles
  // aren't valid in Transition. Any other roll leaves the player to move unchanged.
  lazy val starter: Player =
    if (situationBefore.phase.transition) (if (dice(0) > dice(1)) P2 else P1)
    else player

  // The roll leaves Situation's default phase, Playing.
  def situationAfter = Situation(finalizeAfter, starter)

  // halfMoveClock (the full-move counter) gains +1 when play passes to P1, as for every other
  // action. Only the roll-off can do that: it passes play from a P2 placeholder to a P1 starter.
  def finalizeAfter: Board = after updateHistory { h =>
    h.copy(
      currentTurn = h.currentTurn :+ toUci,
      halfMoveClock = h.halfMoveClock + (if (player == P2 && starter == P1) 1 else 0)
    )
  }

  lazy val lazySituationAfter = situationAfter

  def withHistory(h: History) = copy(after = after withHistory h)

  def toUci: Uci.DiceRoll = Uci.DiceRoll(dice)

  override def toString = toUci.uci

}
