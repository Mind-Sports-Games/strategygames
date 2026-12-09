package strategygames.yonkoma
import strategygames.yonkoma.format.Uci
import strategygames.Player

import scala.annotation.nowarn

abstract class Action(
    situationBefore: Situation,
    @nowarn after: Board
) {

  def situationAfter: Situation
  def finalizeAfter: Board

  def player: Player = situationBefore.player

  def toUci: Uci

}
