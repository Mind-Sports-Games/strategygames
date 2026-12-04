package strategygames.togyzkumalak
package variant

import scala.annotation.nowarn

import strategygames.{ GameFamily, Player }
import strategygames.togyzkumalak._

case object Mangala
    extends Variant(
      id = 4,
      key = "mangala",
      name = "Mangala",
      standardInitialPosition = false,
      boardSize = Board.Dim6x2
    ) {

  def perfIcon: Char = ''
  def perfId: Int    = 402

  override def gameFamily: GameFamily = GameFamily.Mangala()

  override def baseVariant: Boolean = true

  override def canOfferDraw = false

  override def initialFen =
    format.FEN("4S,4S,4S,4S,4S,4S/4S,4S,4S,4S,4S,4S 0 0 S 1")

  override def initialStoneCount = 48

  override def usesTuzdik = false

  // a1 to f1 then f2 to a2, the order stones are sown in
  private val pits: List[Pos] = Pos.allByWidth(boardSize.width)

  // Pos.opposite is only right on a board of 9 files
  private val oppositePit: Map[Pos, Pos] = pits.zip(pits.reverse).toMap

  // The places a player sows into, in order from their first pit. None is their own store. The
  // opponent's store is skipped, so it isn't here.
  private val sowingOrder: Map[Player, Vector[Option[Pos]]] = Player.all.map { player =>
    val (own, opponents) = pits.partition(_.player == player)
    player -> (own.map(Option(_)) ::: None :: opponents.map(Option(_))).toVector
  }.toMap

  // Where each stone from orig lands. The first goes back into orig, unless it's the only one.
  private def sow(situation: Situation, orig: Pos): Vector[Option[Pos]] = {
    val order  = sowingOrder(situation.player)
    val stones = situation.board.pieces(orig)._2
    val start  = order.indexOf(Some(orig)) + (if (stones == 1) 1 else 0)
    Vector.tabulate(stones)(i => order((start + i) % order.size))
  }

  private def boardAfterSowing(situation: Situation, orig: Pos): Board = {
    val player   = situation.player
    val sown     = sow(situation, orig)
    val before   = pits.map(pit => pit -> situation.board.pieces.get(pit).fold(0)(_._2)).toMap
    val afterSow = sown.flatten.foldLeft(before.updated(orig, 0)) { (stones, pit) =>
      stones.updated(pit, stones(pit) + 1)
    }

    val captured: List[Pos] = sown.last match {
      case Some(pit) if pit.player != player && afterSow(pit) % 2 == 0 => List(pit)
      case Some(pit) if pit.player == player && afterSow(pit) == 1 && afterSow(oppositePit(pit)) > 0 =>
        List(pit, oppositePit(pit))
      case _                                                                                         => Nil
    }
    val afterCapture        = afterSow ++ captured.map(_ -> 0)
    val score               = situation.history.score.add(player, sown.count(_.isEmpty) + captured.map(afterSow).sum)

    // When a side is empty its owner takes everything left on the other side, whoever moved
    def stonesOn(side: Player) = pits.filter(_.player == side).map(afterCapture).sum
    val (stones, finalScore)   = Player.all.find(stonesOn(_) == 0) match {
      case Some(owner) => (Map.empty[Pos, Int], score.add(owner, stonesOn(!owner)))
      case None        => (afterCapture, score)
    }

    situation.board
      .copy(pieces = stones.collect {
        case (pit, count) if count > 0 => pit -> (Piece(pit.player, Stone), count)
      })
      .withHistory(situation.history.copy(score = finalScore))
  }

  // a Move always ends the turn, so P2's adds to the full move number
  override def boardAfter(situation: Situation, orig: Pos, @nowarn dest: Pos): Board =
    boardAfterSowing(situation, orig).updateHistory { h =>
      h.copy(halfMoveClock = h.halfMoveClock + situation.player.fold(0, 1))
    }

  override def boardAfterLift(situation: Situation, pos: Pos): Board = boardAfterSowing(situation, pos)

  private def playerPits(situation: Situation): Map[Pos, Piece] =
    situation.board.pieces.collect {
      case (pos, (piece, _)) if piece.player == situation.player => pos -> piece
    }

  override def validMoves(situation: Situation): Map[Pos, List[Move]] =
    playerPits(situation).flatMap { case (pos, piece) =>
      sow(situation, pos).last.map { dest =>
        pos -> List(
          Move(
            piece = piece,
            orig = pos,
            dest = dest,
            situationBefore = situation,
            after = boardAfter(situation, pos, dest),
            autoEndTurn = true
          )
        )
      }
    }

  override def validLifts(situation: Situation): Map[Pos, Lift] =
    playerPits(situation).collect {
      case (pos, _) if sow(situation, pos).last.isEmpty =>
        pos -> Lift(pos, situation, boardAfterLift(situation, pos))
    }

  // Having no Moves isn't the end, as there may be a Lift. A player always has one or the other,
  // because the sweep leaves either both sides with stones or neither.
  override def specialEnd(situation: Situation) =
    situation.board.history.score.p1 > targetScore ||
      situation.board.history.score.p2 > targetScore ||
      situation.board.stoneCount == 0

}
