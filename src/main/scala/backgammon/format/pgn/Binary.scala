package strategygames.backgammon
package format.pgn

import strategygames.backgammon.format.Uci
import strategygames.ActionStrs

import scala.annotation.tailrec
import scala.util.Try

object Binary {

  // writeMove only used in tests
  def writeMove(m: String)             = Try(Writer.ply(m))
  def writeMoves(ms: Iterable[String]) = Try(Writer.plies(ms))

  def writeActionStrs(ms: ActionStrs) = Try(Writer.actionStrs(ms))

  def readActionStrs(bs: List[Byte])          = Try(Reader actionStrs bs)
  def readActionStrs(bs: List[Byte], nb: Int) = Try(Reader.actionStrs(bs, nb))

  private object ActionType {
    val DiceRoll = 0 // needs 6 bits, 3 for each dice
    val OnePos   = 1 // needs 5 bits, 1 for Drop/Lift, 1 for Player, 3 for pos offset
    val TwoPos   = 2 // needs 10 bits, handles Move, 5 for each Pos
    val Boolean  = 3 // needs 4 bits to determine type as it handles:
    //                  EndTurn, Double Offer, Double Accept, Double Reject,
    //                  the four point results (endgame:<outcome>) and a skipped turn
  }

  // Values of the Boolean action type. 0-3 are actions; 4-7 the point result recorded in a
  // match (Uci.EndGame, in Uci.EndGame.outcomes order); 8 a turn the roll-off skipped, which is
  // recorded as an empty turn and isn't a ply.
  private object BooleanValue {
    val EndTurn      = 0
    val OfferDouble  = 1
    val AcceptDouble = 2
    val RejectDouble = 3
    val EndGame      = 4
    val SkippedTurn  = 8
  }

  // A ply read back, or the marker for an empty turn.
  sealed private trait Read
  final private case class Ply(uci: String) extends Read
  private case object SkippedTurn           extends Read

  private def right(i: Int, x: Int): Int          = i & lengthMasks(x)
  // subset and bitAt have been added for backgammon be careful when using these
  // havent tested outside the cases used for
  private def subset(i: Int, a: Int, b: Int): Int = right(right(i, a) >> b, b)
  private def bitAt(i: Int, a: Int, b: Int): Int  = (i - a) >> b
  private val lengthMasks                         =
    Map(1 -> 0x01, 2 -> 0x03, 3 -> 0x07, 4 -> 0x0f, 5 -> 0x1f, 6 -> 0x3f, 7 -> 0x7f, 8 -> 0xff)

  private object Reader {

    // If changing this, consider changing other gamelogics and also lila game maxPlies.
    // Backgammon allows more than the other gamelogics: a whole match is one game.
    private val maxPlies = 20000

    def actionStrs(bs: List[Byte]): ActionStrs          = actionStrs(bs, maxPlies)
    def actionStrs(bs: List[Byte], nb: Int): ActionStrs = toActionStrs(intPlies(bs map toInt, nb))

    // Groups the plies back into turns. A turn ends after endturn, cubeo, cubey and a point
    // result; after cuben only if no point result follows (a dropped cube ends the point, so the
    // reject and its point result share the loser's turn). A skipped turn is an empty turn.
    private def toActionStrs(reads: List[Read]): ActionStrs = {
      @tailrec
      def go(rest: List[Read], turn: Vector[String], turns: Vector[List[String]]): Vector[List[String]] =
        rest match {
          case Nil                 => if (turn.isEmpty) turns else turns :+ turn.toList
          case SkippedTurn :: tail =>
            val closed = if (turn.isEmpty) turns else turns :+ turn.toList
            go(tail, Vector(), closed :+ List())
          case Ply(uci) :: tail    =>
            val nextIsEndGame = tail.headOption.exists {
              case Ply(next) => isEndGame(next)
              case _         => false
            }
            val endsTurn      = uci match {
              case Uci.EndTurn.endTurnR()          => true
              case Uci.CubeAction.cubeActionR("n") => !nextIsEndGame
              case Uci.CubeAction.cubeActionR(_)   => true
              case _ if isEndGame(uci)             => true
              case _                               => false
            }
            if (endsTurn) go(tail, Vector(), turns :+ (turn :+ uci).toList)
            else go(tail, turn :+ uci, turns)
        }
      go(reads, Vector(), Vector()).toList
    }

    private def isEndGame(uci: String) = Uci.EndGame.fromStrings(uci).isDefined

    // Reads at most pliesToGo plies; a skipped-turn marker isn't a ply, so it doesn't count.
    private def intPlies(bs: List[Int], pliesToGo: Int): List[Read] = {
      @tailrec
      def go(bs: List[Int], pliesToGo: Int, acc: List[Read]): List[Read] =
        bs match {
          case _ if pliesToGo <= 0                                      => acc.reverse
          case Nil                                                      => acc.reverse
          case (b1 :: rest) if headerBit(b1) == ActionType.DiceRoll     =>
            go(rest, pliesToGo - 1, Ply(rollDiceUci(b1)) :: acc)
          case (b1 :: rest) if headerBit(b1) == ActionType.OnePos       =>
            go(rest, pliesToGo - 1, Ply(onePosUci(b1)) :: acc)
          case (b1 :: b2 :: rest) if headerBit(b1) == ActionType.TwoPos =>
            go(rest, pliesToGo - 1, Ply(twoPosUci(b1, b2)) :: acc)
          case (b1 :: rest) if headerBit(b1) == ActionType.Boolean      =>
            booleanRead(b1) match {
              case SkippedTurn => go(rest, pliesToGo, SkippedTurn :: acc)
              case ply         => go(rest, pliesToGo - 1, ply :: acc)
            }
          case x                                                        =>
            !!(x map showByte mkString ",")
        }
      go(bs, pliesToGo, Nil)
    }

    // 2 action type
    // 3 first dice (1-6)
    // 3 second dice (1-6)
    def rollDiceUci(b1: Int): String = List(subset(b1, 6, 3), right(b1, 3)).mkString("/")

    // 2 action type
    // 1 drop (0) or lift (1)
    // 1 player (P1: 0, P2: 1)
    // 3 pos (1-6)
    // as drops can only be into the first 6 or last 6 squares (depending on player)
    // and also lifts can only come from the last 6 or first 6 squares (depending on player)
    // we only need to cater for 6 possible pos, which then get mapped to correct pos
    // depending on player and action
    def onePosUci(b1: Int): String =
      if (bitAt(b1, ActionType.OnePos << 6, 5) == 0) {
        // drop
        val player = bitAt(b1, ActionType.OnePos << 6, 4)
        val pos    = Pos(right(b1, 3) + (if (player == 0) 18 else 0)).get.toString()
        s"${Role.defaultRole.forsyth}@${pos}"
      } else {
        // lift
        val player = bitAt(b1, (ActionType.OnePos << 6) + (1 << 5), 4)
        val pos    = Pos(right(b1, 3) + (if (player == 0) 0 else 18)).get.toString()
        s"^${pos}"
      }

    // 2 action type
    // 6 from pos (needs 5)
    // ---------
    // 8 to pos (needs 5)
    def twoPosUci(b1: Int, b2: Int): String =
      s"${posFromInt(right(b1, 6))}${posFromInt(b2)}"

    // 2 action type
    // 6 boolean type: 0 EndTurn, 1 OfferDouble, 2 AcceptDouble, 3 RejectDouble,
    //                 4-7 the point results (single, gammon, backgammon, cubedrop),
    //                 8 a skipped turn
    def booleanRead(b1: Int): Read = right(b1, 6) match {
      case BooleanValue.EndTurn                                                                   => Ply("endturn")
      case BooleanValue.OfferDouble                                                               => Ply("cubeo")
      case BooleanValue.AcceptDouble                                                              => Ply("cubey")
      case BooleanValue.RejectDouble                                                              => Ply("cuben")
      case v if v >= BooleanValue.EndGame && v < BooleanValue.EndGame + Uci.EndGame.outcomes.size =>
        Ply(Uci.EndGame(Uci.EndGame.outcomes(v - BooleanValue.EndGame)).uci)
      case BooleanValue.SkippedTurn                                                               => SkippedTurn
      case _                                                                                      =>
        sys.error("uncoded boolean type")
    }

    def posFromInt(b1: Int): String = Pos(right(b1, 6)).get.toString()

    private def headerBit(i: Int) = i >> 6

    private def !!(msg: String) = throw new Exception("Binary reader failed: " + msg)
  }

  private object Writer {

    def ply(str: String): List[Byte] =
      (str match {
        case Uci.DiceRoll.diceRollR(dr)    => diceRollUci(dr)
        case Uci.Move.moveR(orig, dest, _) => moveUci(orig, dest)
        case Uci.Drop.dropR(_, dest, _)    => dropUci(dest)
        case Uci.Lift.liftR(_, orig)       => liftUci(orig)
        case Uci.EndTurn.endTurnR()        => endTurnUci()
        case Uci.CubeAction.cubeActionR(c) => cubeActionUci(c)
        case Uci.EndGame.endGameR(outcome) => endGameUci(outcome)
        case _                             => sys.error(s"Invalid action to write: ${str}")
      }) map (_.toByte)

    def plies(strs: Iterable[String]): Array[Byte] =
      strs.toList.flatMap(ply).to(Array)

    // Turns are written as their plies, since this GameLogic has a clear definition of the end
    // of a turn in the actions; an empty turn (one the roll-off skipped) is written as a
    // skipped-turn marker, so it isn't lost.
    def actionStrs(strs: ActionStrs): Array[Byte] =
      strs.toList
        .flatMap { turn =>
          if (turn.isEmpty) skippedTurnUci().map(_.toByte) else turn.toList.flatMap(ply)
        }
        .to(Array)

    // def passUci = List(headerBit(MoveType.Pass))

    def diceRollUci(dr: String) = {
      val dice = Uci.DiceRoll.fromStrings(dr).dice
      List(
        headerBit(ActionType.DiceRoll) + (dice(0) << 3) + dice(1)
      )
    }

    def moveUci(orig: String, dest: String) = List(
      (headerBit(ActionType.TwoPos)) + Pos.fromKey(orig).get.index,
      Pos.fromKey(dest).get.index
    )

    def dropUci(dest: String) = {
      val posIndex  = Pos.fromKey(dest).get.index
      val playerBit = if (posIndex < 18) 1 << 4 else 0
      val offset    = if (posIndex < 18) 0 else 18
      List(headerBit(ActionType.OnePos) + playerBit + posIndex - offset)
    }

    def liftUci(orig: String) = {
      val liftBit   = 1 << 5
      val posIndex  = Pos.fromKey(orig).get.index
      val playerBit = if (posIndex < 18) 0 else 1 << 4
      val offset    = if (posIndex < 18) 0 else 18
      List(headerBit(ActionType.OnePos) + liftBit + playerBit + posIndex - offset)
    }

    def endTurnUci() = List(headerBit(ActionType.Boolean) + BooleanValue.EndTurn)

    def cubeActionUci(c: String) = c match {
      case "o" => List(headerBit(ActionType.Boolean) + BooleanValue.OfferDouble)
      case "y" => List(headerBit(ActionType.Boolean) + BooleanValue.AcceptDouble)
      case "n" => List(headerBit(ActionType.Boolean) + BooleanValue.RejectDouble)
      case _   => sys.error(s"Invalid cube action to write: ${c}")
    }

    def endGameUci(outcome: String) = List(
      headerBit(ActionType.Boolean) + BooleanValue.EndGame + Uci.EndGame.outcomes.indexOf(outcome)
    )

    def skippedTurnUci() = List(headerBit(ActionType.Boolean) + BooleanValue.SkippedTurn)

    private def headerBit(i: Int) = i << 6

  }

  @inline private def toInt(b: Byte): Int = b & 0xff
  private def showByte(b: Int): String    = "%08d" format (b.toBinaryString.toInt)

}
