package strategygames.fiveinarow

import strategygames.fiveinarow.format.Uci

case class Swap2(
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def toUci: Uci.Swap2 = Uci.Swap2()

}
