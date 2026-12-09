package strategygames.draughts
import strategygames.draughts.format.Uci
import strategygames.Player

abstract class Action(situationBefore: Situation) {
  def before = situationBefore.board

  def situationAfter: Situation
  def situationAfter(finalSquare: Boolean): Situation

  def player: Player

  def finalizeAfter(finalSquare: Boolean = false): Board

  def toUci: Uci
}
