package strategygames.backgammon.format

import strategygames.{ Phase, Player }
import strategygames.backgammon.{ CubeData, Piece, PieceMap, PocketData, Pos, Role }

import scala.math.pow

// Backgammon FEN — 12 space-separated fields:
//
//  Idx  Field            Values          Description
//  ───────────────────────────────────────────────────────────────────────────
//   0   board            5S,3,...[...]  Piece layout: two rows separated by '/'.
//                                        Each token is either a plain count (empty
//                                        points) or NS/Ns where N is stack size and
//                                        S/s is P1/P2. The [...] suffix lists bar
//                                        pieces in the same NS/Ns notation.
//                                        The board is two rows separated by '/'.
//                                        Tokens map to Pos indices as follows,
//                                        reading each row left → right:
//                                        - row BEFORE '/' → points 12 → 23 (ascending)
//                                        - row AFTER  '/' → points 11 →  0 (descending,
//                                          i.e. reversed)
//                                        So each row's RIGHT-hand end is a home board:
//                                        P1's home is points 0–5 (bottom-right, after
//                                        the '/'), P2's home is points 18–23 (top-right,
//                                        before the '/').
//                                        P1 moves high→low and bears off at point 0;
//                                        P2 moves low→high and bears off at point 23.
//   1   unusedDice       3/5 | -        Remaining dice for this turn; '-' if none
//   2   usedDice         1 | -          Dice already consumed this turn; '-' if none
//   3   activePlayer     w | b          w = P1 to move, b = P2 to move
//   4   p1GameScore      0..15          Pieces P1 has borne off in the current point
//   5   p2GameScore      0..15          Pieces P2 has borne off in the current point
//   6   cubeData         - | 0 | NP[x]  Doubling cube:
//                                          -   = no cube (single-game or Crawford)
//                                          0   = cube centred (either player may double)
//                                          NP  = cube at level 2^N, owned by P;
//                                                W or B (uppercase) = firm ownership;
//                                                w or b (lowercase) = under offer
//                                          NPx = cube rejected — game over by drop
//   7   matchTarget      1..            Points needed to win the match (1 = single game)
//   8   p1MatchPoints    0..            Match points P1 has accumulated
//   9   p2MatchPoints    0..            Match points P2 has accumulated
//  10   pointState       - | C | F | f  Phase and Crawford state of the point:
//                                          -  = Playing (no constraint)
//                                          C  = Playing, Crawford game; cube not allowed
//                                          F  = Transition: the opening roll (roll-off) of
//                                               a non-Crawford point; doubles not allowed
//                                          f  = Transition, Crawford point: no doubles,
//                                               no cube
//                                        In Transition, activePlayer is a placeholder,
//                                        not the player to move.
//  11   fullMove         1..            Full-turn counter; increments after each side
//                                        completes a turn
//
final case class FEN(value: String) extends AnyVal {

  override def toString = value

  def board: String = removePockets(value.takeWhile(_ != ' '))

  def player: Option[Player] =
    value.split(' ').lift(3) flatMap (_.headOption) flatMap Player.apply

  def player1Score: Int = intFromFen(4).getOrElse(0)

  def player2Score: Int = intFromFen(5).getOrElse(0)

  def matchTarget: Int = intFromFen(7).getOrElse(1)

  def p1MatchPoints: Int = intFromFen(8).getOrElse(0)

  def p2MatchPoints: Int = intFromFen(9).getOrElse(0)

  // pointState field (index 10): see format comment above
  def isCrawford: Boolean = value.split(' ').lift(10).exists(s => s == "C" || s == "f")
  // F/f: the opening roll of the point (the roll-off) hasn't happened
  def phase: Phase        =
    if (value.split(' ').lift(10).exists(s => s == "F" || s == "f")) Phase.Transition else Phase.Playing

  def fullMove: Option[Int] = intFromFen(FEN.fullMoveIndex)

  def ply: Option[Int] =
    fullMove map { fm =>
      fm * 2 - (if (player.exists(_.p1)) 2 else 1)
    }

  private def intFromFen(index: Int): Option[Int] =
    value.split(' ').lift(index).flatMap(_.toIntOption)

  def stoneArray: Array[String] =
    (board.split('/')(1).split(',').reverse ++ board.split('/')(0).split(','))
      .map(c =>
        c.toString() match {
          case x if 1 to 12 map (_.toString) contains x => Array.fill(x.toInt)("0")
          case x                                        => Array(x)
        }
      )
      .flatten
      .toArray

  def pieces: PieceMap = stoneArray.zipWithIndex
    .filterNot { case (s, _) => s == "0" }
    .map { case (pieceString, index) =>
      (Pos(index), (Role.defaultRole, pieceString))
    }
    .flatMap {
      case (Some(pos), (r, ps)) =>
        Some(
          (
            pos,
            (
              Piece(
                if (ps.takeRight(1) == "S") Player.P1 else Player.P2,
                r
              ),
              ps.dropRight(1).toInt
            )
          )
        )
      case _                    => None
    }
    .toMap

  private def diceFromFen(diceStr: String): List[Int] =
    if (diceStr == "-") List.empty
    else diceStr.split('/').flatMap(_.toIntOption).toList

  def unusedDice: List[Int] = diceFromFen(value.split(' ')(1))

  def usedDice: List[Int] = diceFromFen(value.split(' ')(2))

  def pocketData: Option[PocketData] = {
    val start = value.indexOf("[", 0)
    val end   = value.indexOf("]", start)
    if (start > 0 && end > 0) {
      value
        .substring(start + 1, end)
        .split(",")
        .filterNot(_ == "")
        .flatMap(p => p.takeRight(1) * p.dropRight(1).toInt)
        .map(p => Piece(if (p == 'S') Player.P1 else Player.P2, Role.defaultRole))
        .foldLeft[Option[PocketData]](Some(PocketData.init)) { (pockets, piece) =>
          pockets.map(_.store(piece))
        }
    } else None
  }

  def cubeData: Option[CubeData] =
    value.split(' ').lift(6) match {
      case Some("0")                            => Some(CubeData.init)
      case Some(FEN.cubeOwnedR(value, player))  =>
        Some(CubeData(pow(2, value.toInt).toInt, Player(player.toCharArray.head), false, false))
      case Some(FEN.cubeOfferR(value, player))  =>
        Some(CubeData(pow(2, value.toInt).toInt, Player(player.toCharArray.head), true, false))
      case Some(FEN.cubeRejectR(value, player)) =>
        Some(CubeData(pow(2, value.toInt).toInt, Player(player.toCharArray.head), true, true))
      case _                                    => None
    }

  private def removePockets(fen: String): String = {
    val start = fen.indexOf("[", 0)
    val end   = fen.indexOf("]", start)
    if (start > 0 && end > 0)
      fen.substring(0, start) + fen.substring(end + 1, fen.length)
    else fen
  }

  def initialiseCube(target: Int = 1): FEN = FEN(
    value.split(' ').updated(6, "0").updated(7, target.toString).mkString(" ")
  )

  def withoutCube: FEN = FEN(
    (value.split(' ').take(6) ++ value.split(' ').drop(7)).mkString(" ")
  )

  def initial = value == Forsyth.initial.value

}

object FEN {

  def clean(source: String): FEN = FEN(source.replace("_", " ").trim)

  def fullMoveIndex: Int = 11

  // val cubeDataR  = s"^([0-6])([WwBb])$$".r
  val cubeOwnedR  = s"^([0-6])([WB])$$".r
  val cubeOfferR  = s"^([0-6])([wb])$$".r
  val cubeRejectR = s"^([0-6])([wb])x$$".r

}
