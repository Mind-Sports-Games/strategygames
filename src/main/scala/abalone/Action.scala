package strategygames.abalone

import strategygames.abalone.format.Uci

abstract class Action(
    situationBefore: Situation,
    after: Board
) {
  def before: Board = situationBefore.board

  def situationAfter: Situation

  def finalizeAfter: Board = after

  def toUci: Uci
}
