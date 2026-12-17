package strategygames.backgammon.format

import cats.data.Validated

import strategygames.{ ActionStrs, Player }
import strategygames.backgammon.Pos
import strategygames.backgammon.variant.Variant

object GameToUciStrings {

  private type PointMap = Map[Pos, (Player, Int)]

  def apply(
      actionStrs: ActionStrs,
      initialFen: Option[FEN],
      variant: Variant
  ): Validated[String, String] = {
    val startFen    = initialFen.getOrElse(variant.initialFen)
    val startPlayer = startFen.player.getOrElse(Player.P1)
    val startPieces = toPointMap(startFen)
    // the board every point after the first starts from (see Variant.maybeTransitionMatch)
    val resetPieces = toPointMap(variant.initialFen)
    Validated.valid(render(actionStrs, startPieces, startPlayer, startFen.phase.transition, resetPieces))
  }

  private def toPointMap(fen: FEN): PointMap =
    fen.pieces.map { case (pos, (piece, count)) => pos -> (piece.player, count) }

  // A match: the endgame:<outcome> token ends a point, and the next point starts from the
  // reset board in Transition. A turn that starts in Transition opens with the roll-off, whose
  // dice name that turn's player (P2's die first, the higher starts); turns then alternate, the
  // empty turn a roll-off records for a skipped player included.
  private def render(
      actionStrs: ActionStrs,
      startPieces: PointMap,
      startPlayer: Player,
      startsInTransition: Boolean,
      resetPieces: PointMap
  ): String =
    actionStrs
      .foldLeft((startPieces, startPlayer, startsInTransition, Vector.empty[String])) {
        case ((pieces, expected, transition, acc), turn) =>
          val player                             =
            if (transition) turn.headOption.flatMap(rollOffStarter).getOrElse(expected) else expected
          val (piecesAfter, endsPoint, rendered) =
            turn.foldLeft((pieces, false, Vector.empty[String])) { case ((current, ended, tokens), action) =>
              if (Uci.EndGame.fromStrings(action).isDefined) (resetPieces, true, tokens :+ action)
              else {
                val (next, token) = applyAction(current, player, action)
                (next, ended, tokens :+ token)
              }
            }
          // still in Transition after an empty (skipped) turn; left by a turn's first action
          val stillInTransition                  = endsPoint || (transition && turn.isEmpty)
          (piecesAfter, !player, stillInTransition, acc :+ rendered.mkString(","))
      }
      ._4
      .mkString(" ")

  private def rollOffStarter(action: String): Option[Player] =
    action match {
      case Uci.DiceRoll.diceRollR(dice) =>
        Uci.DiceRoll.fromStrings(dice).dice match {
          case List(p2Die, p1Die) => Some(if (p2Die > p1Die) Player.P2 else Player.P1)
          case _                  => None
        }
      case _                            => None
    }

  private def applyAction(pieces: PointMap, player: Player, action: String): (PointMap, String) =
    if (action.lift(1).contains('@')) drop(pieces, player, action)
    else if (action.contains('^')) (lift(pieces, action), action)
    else if (action.contains('/')) (pieces, action)
    else if (action == "endturn" || action == "roll" || action == "undo") (pieces, action)
    else if (action.startsWith("cube")) (pieces, action)
    else move(pieces, action)

  private def move(pieces: PointMap, action: String): (PointMap, String) = {
    val bare = stripCapture(action)
    (Pos.fromKey(bare.take(2)), Pos.fromKey(bare.slice(2, 4))) match {
      case (Some(orig), Some(dest)) =>
        pieces.get(orig).map(_._1) match {
          case Some(mover) =>
            val captured = pieces.get(dest).exists(_._1 != mover)
            (place(removeOne(pieces, orig), dest, mover), if (captured) s"${bare}x" else bare)
          case None        => (pieces, bare)
        }
      case _                        => (pieces, bare)
    }
  }

  private def drop(pieces: PointMap, player: Player, action: String): (PointMap, String) = {
    val bare = stripCapture(action)
    Pos.fromKey(keyAfter(bare, '@')) match {
      case Some(dest) =>
        val captured = pieces.get(dest).exists(_._1 != player)
        (place(pieces, dest, player), if (captured) s"${bare}x" else bare)
      case None       => (pieces, bare)
    }
  }

  private def lift(pieces: PointMap, action: String): PointMap =
    Pos.fromKey(keyAfter(action, '^')).map(removeOne(pieces, _)).getOrElse(pieces)

  private def place(pieces: PointMap, pos: Pos, player: Player): PointMap =
    pieces.get(pos) match {
      case Some((owner, count)) if owner == player => pieces.updated(pos, (player, count + 1))
      case _                                       => pieces.updated(pos, (player, 1))
    }

  private def removeOne(pieces: PointMap, pos: Pos): PointMap =
    pieces.get(pos) match {
      case Some((owner, count)) if count > 1 => pieces.updated(pos, (owner, count - 1))
      case Some(_)                           => pieces - pos
      case None                              => pieces
    }

  private def stripCapture(action: String): String =
    if (action.endsWith("x")) action.dropRight(1) else action

  private def keyAfter(action: String, sep: Char): String =
    action.substring(action.indexOf(sep) + 1)
}
