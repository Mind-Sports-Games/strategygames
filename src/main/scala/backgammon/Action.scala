package strategygames.backgammon
import strategygames.backgammon.format.Uci
import strategygames.Player

import scala.annotation.nowarn

abstract class Action(
    situationBefore: Situation,
    @nowarn after: Board
) {

  def forced = situationBefore.forcedAction.nonEmpty

  def before = situationBefore.board

  def situationAfter: Situation
  def lazySituationAfter: Situation
  def finalizeAfter: Board

  def player: Player

  def toUci: Uci

}
