package strategygames.togyzkumalak
import strategygames.MoveMetrics

import strategygames.togyzkumalak.format.Uci

// A sowing that ends in the player's own store, which gives them another action.
// Only Mangala has these.
case class Lift(
    pos: Pos,
    situationBefore: Situation,
    after: Board,
    metrics: MoveMetrics = MoveMetrics()
) extends Action(situationBefore) {

  def player = situationBefore.player

  // If we end the game we end the turn
  lazy val autoEndTurn: Boolean = after.variant.specialEnd(after situationOf player)

  def situationAfter = Situation(finalizeAfter, if (autoEndTurn) !player else player)

  def finalizeAfter: Board = after updateHistory { h =>
    h.copy(
      lastTurn = if (autoEndTurn) h.currentTurn :+ toUci else h.lastTurn,
      currentTurn = if (autoEndTurn) List() else h.currentTurn :+ toUci,
      // this is the full move number, which counts turns, so a Lift only adds to it by ending one
      halfMoveClock = if (autoEndTurn) h.halfMoveClock + player.fold(0, 1) else h.halfMoveClock
    )
  }

  def withMetrics(m: MoveMetrics): Lift = copy(metrics = m)

  def toUci: Uci.Lift = Uci.Lift(pos)

  override def toString = toUci.uci
}
