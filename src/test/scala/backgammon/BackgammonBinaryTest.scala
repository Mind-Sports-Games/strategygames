package strategygames.backgammon

import strategygames.backgammon.format.FEN
import strategygames.backgammon.format.pgn.Binary
import strategygames.backgammon.variant.Backgammon

class BackgammonBinaryTest extends BackgammonTest {

  private def write(actionStrs: Seq[Seq[String]]): List[Byte] =
    Binary.writeActionStrs(actionStrs).get.toList

  private def roundTrip(actionStrs: Seq[Seq[String]]): Seq[Seq[String]] =
    Binary.readActionStrs(write(actionStrs)).get

  private def asLists(actionStrs: Seq[Seq[String]]): List[List[String]] =
    actionStrs.map(_.toList).toList

  private val p1Turn = Vector("1/5", "l2k2", "e1j1", "endturn")
  private val p2Turn = Vector("5/1", "l1k1", "e2j2", "endturn")

  "a match record" should {
    "read back the token in the winner's turn after a lift, when the loser starts next" in {
      val record = Vector(Vector("1/2", "^l1", "endgame:single"), Vector("4/3", "e2h2"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read back the skipped turn after a lift, when the winner starts next" in {
      val record = Vector(Vector("1/2", "^l1", "endgame:gammon"), Vector(), Vector("3/4", "l2i2"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "keep the reject and the token in one turn after a cube drop, when the winner starts next" in {
      val record = Vector(p2Turn, Vector("cubeo"), Vector("cuben", "endgame:cubedrop"), Vector("2/6"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read back the skipped turn straight after the token, when the loser starts next" in {
      val record =
        Vector(p2Turn, Vector("cubeo"), Vector("cuben", "endgame:cubedrop"), Vector(), Vector("6/2", "a1f2"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read back every outcome" in {
      format.Uci.EndGame.outcomes.map { outcome =>
        val record = Vector(Vector("1/2", "^l1", s"endgame:$outcome"), Vector(), Vector("3/4"))
        asLists(roundTrip(record)) === asLists(record)
      }
    }
    "write the token as one byte and the skipped turn as one byte" in {
      write(Vector(Vector("1/2", "^l1", "endgame:single"), Vector(), Vector("3/4"))).size === 5
    }
    "not count the skipped turn as a ply" in {
      val record = Vector(Vector("1/2", "^l1", "endgame:single"), Vector(), Vector("3/4", "l2i2"))
      val plies  = record.flatten.size
      asLists(Binary.readActionStrs(write(record), plies).get) === asLists(record)
      // one ply fewer stops before the last ply, not before the skipped turn
      asLists(Binary.readActionStrs(write(record), plies - 1).get) ===
        asLists(Vector(Vector("1/2", "^l1", "endgame:single"), Vector(), Vector("3/4")))
    }
  }

  "a record played through the game" should {
    def startFrom(fen: FEN): Game = Game(Some(Backgammon), Some(fen))

    "read back a match with a P2 start, a cube drop and a skipped turn" in {
      val live = forceValidGameToGame(
        playActionStrs(
          List("5/1", "l1k1", "e2j2", "endturn", "cubeo", "cuben", "6/2", "a1f2"),
          Some(startFrom(Backgammon.fenFromSetupConfig(5)))
        )
      )
      live.actionStrs(3) === Vector()
      asLists(Binary.readActionStrs(write(live.actionStrs), live.plies - live.startedAtPly).get) ===
        asLists(live.actionStrs)
    }
    "read back a match across a lift where the winner starts next" in {
      val live = forceValidGameToGame(
        playActionStrs(
          List("1/2", "^l1", "3/4", "l2i2"),
          Some(startFrom(FEN("6,5s,5s,4/11,1S[] - - w 14 5 - 5 0 0 - 99")))
        )
      )
      live.actionStrs(1) === Vector()
      asLists(roundTrip(live.actionStrs)) === asLists(live.actionStrs)
    }
  }

  "a record with no point result" should {
    "read back a single game that ends on a drop" in {
      val record = Vector(p1Turn, Vector("cubeo"), Vector("cuben"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read back a match-ending point that ends on a drop, then nothing" in {
      val record = Vector(p1Turn, p2Turn, Vector("cubeo"), Vector("cuben"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read back an accepted cube as before" in {
      val record = Vector(p1Turn, Vector("cubeo"), Vector("cubey"), Vector("3/1", "e2h2"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read back an old P2 start that opens with endturn, unchanged" in {
      val record = Vector(Vector("endturn"), Vector("3/1", "e2h2", "g2h2", "endturn"), Vector("5/3"))
      asLists(roundTrip(record)) === asLists(record)
    }
    "read bytes written before the token and the marker existed, and still write them" in {
      // Written by the pre-4f writer (git HEAD before 4f), and read back by the pre-4f reader as
      // these turns. Covers every byte form an old record can hold: dice, a move, a drop and a
      // lift for each player, endturn and the three cube actions, and an old endturn P2 start.
      val oldBytes: List[Byte] = List(
        192, 25, 144, 19, 146, 19, 192, 34, 83, 103, 192, 53, 67, 113, 192, 193, 194, 22, 128, 6, 192, 193,
        195
      ).map(_.toByte)
      val turns                = List(
        List("endturn"),
        List("3/1", "e2h2", "g2h2", "endturn"),
        List("4/2", "s@i1", "^e1", "endturn"),
        List("6/5", "s@j2", "^h2", "endturn"),
        List("cubeo"),
        List("cubey"),
        List("2/6", "l1f1", "endturn"),
        List("cubeo"),
        List("cuben")
      )
      asLists(Binary.readActionStrs(oldBytes).get) === turns
      write(turns) === oldBytes
    }
  }

  "the ply cap" should {
    "read 20,000 plies, and no more" in {
      val record = Vector(Vector.fill(20001)("1/2"))
      roundTrip(record).flatten.size === 20000
    }
    "read a long record of whole turns" in {
      val record = Vector.fill(5000)(Vector("3/1", "endturn"))
      asLists(roundTrip(record)) === asLists(record)
    }
  }

}
