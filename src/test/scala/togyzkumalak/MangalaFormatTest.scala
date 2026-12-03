package strategygames.togyzkumalak

import org.specs2.matcher.ValidatedMatchers

import strategygames.GameFamily
import strategygames.togyzkumalak.format.{ FEN, Forsyth, Uci }
import strategygames.togyzkumalak.format.pgn.Binary
import strategygames.togyzkumalak.variant.Mangala

class MangalaFormatTest extends MangalaTest with ValidatedMatchers {

  val fixtures = List(
    MangalaFixtures.zkX4BBEiZr,
    MangalaFixtures.zkFJenk3KK,
    MangalaFixtures.zkeM8lOsme,
    MangalaFixtures.zk1S7pQDpB,
    MangalaFixtures.zkVEXz5FSW,
    MangalaFixtures.playOkLap
  )

  // the record of a fixture, grouped into turns as Game.actionStrs would group it
  def record(fixture: List[(String, String)]): Vector[Vector[String]] =
    mangalaPlay(mangalaFromFen(Mangala.initialFen.value), fixture.map(_._1)).toOption.get.actionStrs

  "a Lift's uci" should {
    "be written ^ and the pit" in {
      Uci.Lift(Pos.F1).uci === "^f1"
      Uci.Lift(Pos.A2).uci === "^a2"
    }
    "be read back" in {
      Uci("^f1") === Some(Uci.Lift(Pos.F1))
      Uci("^a2") === Some(Uci.Lift(Pos.A2))
    }
    "be read alongside Moves" in {
      Uci.readList("^d1 c1f1") === Some(List(Uci.Lift(Pos.D1), Uci.Move(Pos.C1, Pos.F1)))
      Uci.writeList(List(Uci.Lift(Pos.D1), Uci.Move(Pos.C1, Pos.F1))) === "^d1 c1f1"
    }
    "leave Moves as they were" in {
      Uci("c1f1") === Some(Uci.Move(Pos.C1, Pos.F1))
      Uci.Move(Pos.C1, Pos.F1).uci === "c1f1"
    }
    "be the uci of a played Lift" in {
      Situation(Mangala).lifts.get(Pos.D1).map(_.toUci) === Some(Uci.Lift(Pos.D1))
    }
  }

  "the binary format" should {
    val gf = GameFamily.Mangala()

    "write a Lift as one byte: header bit 1 and the pit" in {
      // family 15, then ^d1 (128 + d1's index 3), then c1f1 as a Move's two bytes
      Binary.writeActionStrs(gf, Vector(Vector("^d1", "c1f1"))).get.toList ===
        List(15, 128 + 3, 2, 5).map(_.toByte)
    }
    "round-trip every fixture, turns included" in {
      foreach(fixtures) { f =>
        val actionStrs = record(f)
        Binary.readActionStrs(Binary.writeActionStrs(gf, actionStrs).get.toList).get === actionStrs
      }
    }
    "still read an existing Togyzkumalak record as one action per turn" in {
      // family 7, f1e2 (5, 13), d2e1 (14, 4): bytes written before Mangala existed
      val bytes = List(7, 5, 13, 14, 4).map(_.toByte)
      Binary.readActionStrs(bytes).get === List(List("f1e2"), List("d2e1"))
      Binary.writeActionStrs(GameFamily.Togyzkumalak(), Vector(Vector("f1e2"), Vector("d2e1"))).get.toList ===
        bytes
    }
  }

  "the FEN" should {
    "give the starting stones" in {
      Mangala.initialFen.mancalaStoneArray === Array.fill(12)(4)
      Mangala.initialFen.player1Score === 0
      Mangala.initialFen.player2Score === 0
      Mangala.initialFen.player === Some(strategygames.Player.P1)
    }
    "round-trip every position in the fixtures, including mid-turn and empty boards" in {
      foreach(fixtures.flatMap(f => f.map(_._2))) { fen =>
        val full = s"$fen 7"
        Forsyth.>>(mangalaFromFen(full)).value === full
      }
    }
    "read back the player to move after a Lift" in {
      val afterLift = "4S,4S,4S,4S,4S,4S/4S,4S,4S,1S,5S,5S 1 0 S 1"
      Forsyth.<<@(Mangala, FEN(afterLift)).map(_.player) === Some(strategygames.Player.P1)
    }
  }
}
