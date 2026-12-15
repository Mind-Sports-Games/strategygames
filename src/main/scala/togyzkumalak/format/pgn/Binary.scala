package strategygames.togyzkumalak
package format.pgn

import scala.annotation.nowarn

import strategygames.{ ActionStrs, GameFamily }
import strategygames.togyzkumalak.format.Uci

import scala.util.Try

object Binary {

  // writeMove only used in tests for chess/draughts
  // would need to reconsider how we do this when we write gameFamily at the start of the game
  // def writeMove(gf: GameFamily, m: String)             = Try(Writer.ply(gf, m))
  def writeMoves(gf: GameFamily, ms: Iterable[String]) = Try(Writer.plies(gf, ms))

  def writeActionStrs(gf: GameFamily, ms: ActionStrs) = Try(Writer.actionStrs(gf, ms))

  def readActionStrs(bs: List[Byte])          = Try(Reader actionStrs bs)
  def readActionStrs(bs: List[Byte], nb: Int) = Try(Reader.actionStrs(bs, nb))

  // No MoveType implemented for Delimiter/Multimove
  // gamefamily doesnt need to be stored but we do
  private object MoveType {
    val Move = 0
    val Lift = 1
  }

  private object Reader {

    // If changing this, consider changing other gamelogics and also lila game maxPlies
    private val maxPlies = 1000

    def actionStrs(bs: List[Byte]): ActionStrs          = actionStrs(bs, maxPlies)
    def actionStrs(bs: List[Byte], nb: Int): ActionStrs = toActionStrs(intPlies(bs map toInt, nb, None))

    // Turns aren't stored, as only a Lift can be followed by another action in the same turn
    def toActionStrs(plies: List[String]): ActionStrs =
      plies.span(isLift) match {
        case (Nil, Nil)            => Nil
        case (lifts, Nil)          => List(lifts)
        case (lifts, move :: rest) => (lifts :+ move) +: toActionStrs(rest)
      }

    private def isLift(ply: String): Boolean = Uci.Lift.liftR.matches(ply)

    def intPlies(bs: List[Int], pliesToGo: Int, gf: Option[GameFamily]): List[String] =
      (bs, gf) match {
        case (_, _) if pliesToGo <= 0                                       => Nil
        case (Nil, _)                                                       => Nil
        case (b1 :: rest, None)                                             => intPlies(rest, pliesToGo, Some(GameFamily(b1)))
        case (b1 :: b2 :: rest, Some(gf)) if headerBit(b1) == MoveType.Move =>
          moveUci(b1, b2) :: intPlies(rest, pliesToGo - 1, Some(gf))
        case (b1 :: rest, Some(gf)) if headerBit(b1) == MoveType.Lift       =>
          liftUci(b1) :: intPlies(rest, pliesToGo - 1, Some(gf))
        case (x, _)                                                         => !!(x map showByte mkString ",")
      }

    // This is hugely inefficient for Togyzkumalak
    // Its what we put in place when we thought the GameLogic might include more than just Togyzkumalak
    // 1 movetype (move or lift)
    // 7 pos (from)
    // ----
    // 1 promotion (bool)
    // 7 pos (dest)
    def moveUci(b1: Int, b2: Int): String =
      s"${posFromInt(b1)}${posFromInt(b2)}${promotionFromInt(b2)}"

    // 1 movetype (move or lift)
    // 7 pos
    def liftUci(b: Int): String = s"^${posFromInt(b)}"

    def posFromInt(b: Int): String = Pos(right(b, 7)).get.toString()

    // not even possible in Togyzkumalak
    def promotionFromInt(b: Int): String = headerBit(b) match {
      case 1 => "+"
      case _ => ""
    }

    // not needed for togyzkumalak as no drops
    // def pieceFromInt(gf: GameFamily, b: Int): String =
    //  Role.allByBinaryInt(gf).get(right(b, 7)).get.forsyth.toString

    private def headerBit(i: Int) = i >> 7

    private def right(i: Int, x: Int): Int = i & lengthMasks(x)
    private val lengthMasks                =
      Map(1 -> 0x01, 2 -> 0x03, 3 -> 0x07, 4 -> 0x0f, 5 -> 0x1f, 6 -> 0x3f, 7 -> 0x7f, 8 -> 0xff)
    private def !!(msg: String)            = throw new Exception("Binary reader failed: " + msg)
  }

  private object Writer {

    def ply(@nowarn gf: GameFamily, str: String): List[Byte] =
      (str match {
        case Uci.Move.moveR(src, dst, promotion) => moveUci(src, dst, promotion)
        case Uci.Lift.liftR(pos)                 => liftUci(pos)
        case _                                   => sys.error(s"Invalid action to write: ${str}")
      }) map (_.toByte)

    def plies(gf: GameFamily, strs: Iterable[String]): Array[Byte] =
      (gf.id.toByte :: strs.toList.flatMap(ply(gf, _))).to(Array)

    // can flatten because the Reader can tell where each turn ends from its actions
    def actionStrs(gf: GameFamily, strs: ActionStrs): Array[Byte] = plies(gf, strs.flatten)

    def moveUci(src: String, dst: String, promotion: String) = List(
      (headerBit(MoveType.Move)) + Pos.fromKey(src).get.index,
      (headerBit(promotion.headOption match {
        case Some(_) => 1
        case None    => 0
      })) + Pos.fromKey(dst).get.index
    )

    def liftUci(pos: String) = List(headerBit(MoveType.Lift) + Pos.fromKey(pos).get.index)

    private def headerBit(i: Int) = i << 7

  }

  @inline private def toInt(b: Byte): Int = b & 0xff
  private def showByte(b: Int): String    = "%08d" format (b.toBinaryString.toInt)
}
