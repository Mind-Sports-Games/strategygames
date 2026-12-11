package strategygames.togyzkumalak

import strategygames.{ Player, Status }

import cats.data.Validated
import cats.implicits._

import strategygames.togyzkumalak.format.Uci

case class Situation(board: Board, player: Player) {

  lazy val moves: Map[Pos, List[Move]] = board.variant.validMoves(this)

  lazy val destinations: Map[Pos, List[Pos]] = moves.view.mapValues { _ map (_.dest) }.to(Map)

  lazy val lifts: Map[Pos, Lift] = board.variant.validLifts(this)

  def history = board.history

  // these dont exist in Togyzkumalak. Normal ending tracked in VariantEnd
  def checkMate: Boolean = false
  def staleMate: Boolean = false

  private def variantEnd = false || board.variant.specialEnd(this)

  def end: Boolean = checkMate || staleMate || variantEnd

  def winner: Option[Player] = board.variant.winner(this)

  def playable(strict: Boolean): Boolean =
    (board valid strict) && !end

  lazy val status: Option[Status] =
    if (checkMate) Status.Mate.some
    else if (variantEnd) Status.VariantEnd.some
    else if (staleMate) Status.Stalemate.some
    else none

  val oppTuzdik: Option[Pos] = board.pieces
    .filter {
      case (_, (p, _)) if p.role == Tuzdik && p.player != player => true
      case _                                                     => false
    }
    .map { case (pos, _) => pos }
    .headOption

  def opponentHasInsufficientMaterial: Boolean =
    board.history.score(player) == board.variant.targetScore

  def move(from: Pos, to: Pos, promotion: Option[PromotableRole]): Validated[String, Move] =
    board.variant.move(this, from, to, promotion)

  def move(uci: Uci.Move): Validated[String, Move] =
    board.variant.move(this, uci.orig, uci.dest, uci.promotion)

  def lift(pos: Pos): Validated[String, Lift] = board.variant.lift(this, pos)

  def withHistory(history: History) =
    copy(
      board = board withHistory history
    )

  def withVariant(variant: strategygames.togyzkumalak.variant.Variant) =
    copy(
      board = board withVariant variant
    )

  def unary_! = copy(player = !player)
}

object Situation {

  def apply(variant: strategygames.togyzkumalak.variant.Variant): Situation =
    Situation(Board init variant, variant.startPlayer)
}
