package strategygames.go
import strategygames.go.format.Uci
import strategygames.Player

abstract class Action(situationBefore: Situation) {
  def before = situationBefore.board

  def situationAfter: Situation
  def finalizeAfter: Board

  def player: Player

  def applyVariantEffect: Action

  def toUci: Uci

}
