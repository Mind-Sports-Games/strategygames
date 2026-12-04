package strategygames.togyzkumalak
import strategygames.{ ClockBase, MoveMetrics, Player, VActionStrs }

import cats.data.Validated
import scalalib.extensions.*

import strategygames.togyzkumalak.format.{ FEN, Uci }

case class Game(
    situation: Situation,
    actionStrs: VActionStrs = Vector(),
    clock: Option[ClockBase] = None,
    plies: Int = 0,
    turnCount: Int = 0,
    startedAtPly: Int = 0,
    startedAtTurn: Int = 0
) {
  def apply(
      orig: Pos,
      dest: Pos,
      promotion: Option[PromotableRole] = None,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Move)] =
    situation.move(orig, dest, promotion).map(_ withMetrics metrics) map { move =>
      apply(move) -> move
    }

  def lift(pos: Pos, metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Lift)] =
    situation.lift(pos).map(_ withMetrics metrics) map { lift =>
      apply(lift) -> lift
    }

  def apply(move: Move): Game = applyAction(move, move.metrics)

  def apply(lift: Lift): Game = applyAction(lift, lift.metrics)

  private def applyAction(action: Action, metrics: MoveMetrics): Game = {
    val newSituation = action.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(action.toUci.uci),
      clock = applyClock(metrics, newSituation.status.isEmpty, switchPlayer)
    )
  }

  def apply(uci: Uci.Move): Validated[String, (Game, Move)] =
    apply(uci.orig, uci.dest, uci.promotion)

  def apply(uci: Uci.Lift): Validated[String, (Game, Lift)] = lift(uci.pos)

  private def applyClock(metrics: MoveMetrics, gameActive: Boolean, switchClock: Boolean) =
    clock.map { c =>
      {
        val newC = c.step(metrics, gameActive, switchClock)
        if (turnCount - startedAtTurn == 1 && switchClock) newC.start else newC
      }
    }

  private def applyActionStr(actionStr: String): VActionStrs =
    if (hasJustSwitchedTurns || actionStrs.size == 0)
      actionStrs :+ Vector(actionStr)
    else
      actionStrs.updated(actionStrs.size - 1, actionStrs(actionStrs.size - 1) :+ actionStr)

  def hasJustSwitchedTurns: Boolean =
    player == Player.fromTurnCount(actionStrs.size + startedAtTurn)

  def player = situation.player

  def board = situation.board

  def halfMoveClock: Int = board.history.halfMoveClock

  // Aka Fullmove number (in Forsyth-Edwards Notation):
  // The number of the completed turns by each player ('full move')
  // It starts at 1, and is incremented after P2's move (turn)
  def fullTurnCount: Int = 1 + turnCount / 2

  def withTurnsAndPlies(p: Int, t: Int) = copy(plies = p, turnCount = t)
}

object Game {
  def apply(variant: strategygames.togyzkumalak.variant.Variant): Game =
    new Game(Situation(Board init variant, P1))

  def apply(variantOption: Option[strategygames.togyzkumalak.variant.Variant], fen: Option[FEN]): Game = {
    val variant = variantOption | strategygames.togyzkumalak.variant.Variant.default
    val g       = apply(variant)
    fen
      .flatMap {
        format.Forsyth.<<<@(variant, _)
      }
      .fold(g) { parsed =>
        g.copy(
          situation = Situation(
            board = parsed.situation.board withVariant g.board.variant,
            player = parsed.situation.player
          ),
          plies = parsed.plies,
          turnCount = parsed.turnCount
        )
      }
  }
}
