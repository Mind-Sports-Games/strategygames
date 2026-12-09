package strategygames.fiveinarow

import strategygames.fiveinarow.format.Uci

case class Swap(
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def toUci: Uci.Swap = Uci.Swap()

}
