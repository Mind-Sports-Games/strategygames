package strategygames.fiveinarow

import strategygames.fiveinarow.format.Uci

case class Offer10(
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def toUci: Uci.Offer10 = Uci.Offer10()

}
