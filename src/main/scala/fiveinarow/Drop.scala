package strategygames.fiveinarow

import strategygames.fiveinarow.format.Uci

case class Drop(
    piece: Piece,
    pos: Pos,
    situationBefore: Situation,
    after: Board
) extends Action(situationBefore, after) {

  def toUci: Uci.Drop = Uci.Drop(piece.role, pos)

}
