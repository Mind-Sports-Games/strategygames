package strategygames.dameo
import strategygames.dameo.format.Uci
import strategygames.Player

import scala.annotation.nowarn

abstract class Action(
    situationBefore: Situation,
    @nowarn after: Board
) {

  def before = situationBefore.board

  def situationAfter: Situation
  def finalizeAfter: Board

  def player: Player

  def toUci: Uci

}
