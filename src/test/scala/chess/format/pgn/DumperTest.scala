package strategygames.chess
package format.pgn

import format.{ FEN, Forsyth }
import strategygames.chess.variant.ThreeCheck
import Pos._
import strategygames.format.pgn.{ Turn => PgnTurn }

class DumperTest extends ChessTest {

  "Check with pawn" should {
    "not be checkmate if pawn can be taken en passant" in {
      val game = Forsyth.<<<(FEN("8/3b4/6R1/1P2kp2/6pp/2N1P3/4KPPP/8 w - -")).get match {
        case Forsyth.SituationPlus(sit, fullTurnCount) =>
          Game(
            sit,
            // this feels incorrect, SituationPlus has fullTurnCount
            turnCount = fullTurnCount
          )
      }
      val move = game(Pos.F2, Pos.F4).toOption.get._2
      Dumper(move) === "f4+"
    }
  }

  val gioachineGreco: Game = makeGame
    .playMoves(
      D2 -> D4,
      D7 -> D5,
      C2 -> C4,
      D5 -> C4,
      E2 -> E3,
      B7 -> B5,
      A2 -> A4,
      C7 -> C6,
      A4 -> B5,
      C6 -> B5,
      D1 -> F3
    )
    .toOption
    .get

  val peruvianImmortal: Game = makeGame
    .playMoves(
      E2 -> E4,
      D7 -> D5,
      E4 -> D5,
      D8 -> D5,
      B1 -> C3,
      D5 -> A5,
      D2 -> D4,
      C7 -> C6,
      G1 -> F3,
      C8 -> G4,
      C1 -> F4,
      E7 -> E6,
      H2 -> H3,
      G4 -> F3,
      D1 -> F3,
      F8 -> B4,
      F1 -> E2,
      B8 -> D7,
      A2 -> A3,
      E8 -> C8,
      A3 -> B4,
      A5 -> A1,
      E1 -> D2,
      A1 -> H1,
      F3 -> C6,
      B7 -> C6,
      E2 -> A6
    )
    .toOption
    .get

  val threeCheck: Game = Game(Board init ThreeCheck)
    .playMoves(
      E2 -> E4,
      C7 -> C5,
      F1 -> C4,
      B8 -> C6,
      C4 -> F7,
      E8 -> F7,
      D1 -> H5,
      G7 -> G6,
      H5 -> G6
    )
    .toOption
    .get

  "standard game" should {
    "move list" in {
      "Gioachine Greco" in {
        val moveStrs: Vector[String] = gioachineGreco.actionStrs.flatten
        moveStrs must beEqualTo("d4 d5 c4 dxc4 e3 b5 a4 c6 axb5 cxb5 Qf3".split(' ').toList)
      }
      "Peruvian Immortal" in {
        val moveStrs: Vector[String] = peruvianImmortal.actionStrs.flatten
        moveStrs must beEqualTo(
          "e4 d5 exd5 Qxd5 Nc3 Qa5 d4 c6 Nf3 Bg4 Bf4 e6 h3 Bxf3 Qxf3 Bb4 Be2 Nd7 a3 O-O-O axb4 Qxa1+ Kd2 Qxh1 Qxc6+ bxc6 Ba6#"
            .split(' ')
            .toList
        )
      }
    }
  }

  "three check variant" should {
    "move list" in {
      val moveStrs: Vector[String] = threeCheck.actionStrs.flatten
      moveStrs must beEqualTo("e4 c5 Bc4 Nc6 Bxf7+ Kxf7 Qh5+ g6 Qxg6#".split(' ').toList)
    }
  }

  "dump a promotion move" should {
    "without check" in {
      val game: Game               = Game("""

P    k




PP   PPP
KNBQ BNR
""").playMoves(A7 -> A8).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("a8=Q"))
    }
    "with check" in {
      val game: Game               = Game("""
    k
P




PP   PPP
KNBQ BNR
""").playMoves(A7 -> A8).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("a8=Q+"))
    }
    "with checkmate" in {
      val game: Game               = Game("""
    k
P  ppp




PP   PPP
KNBQ BNR
""").playMoves(A7 -> A8).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("a8=Q#"))
    }
    "castle kingside" in {
      val game: Game               = Game("""
PP   PPP
R   K  R
""").playMoves(E1 -> G1).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("O-O"))
    }
    "castle queenside" in {
      val game: Game               = Game("""
PP   PPP
R   K  R
""").playMoves(E1 -> C1).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("O-O-O"))
    }
  }

  "ambiguous moves" should {
    "ambiguous file only" in {
      val game: Game               = Game("""
k





P   K  P
R      R
""").playMoves(H1 -> B1).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("Rhb1"))
    }
    "ambiguous rank only" in {
      val game: Game               = Game("""
k


 N


    K  P
 N
""").playMoves(B5 -> C3).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("N5c3"))
    }
    "ambiguous file and rank" in {
      val game: Game               = Game("""


  QQ
  Q


    K
k
""").playMoves(C6 -> D5).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("Qc6d5"))
    }
    "unambiguous file" in {
      val game: Game               = Game("""
k





P      P
R   K  R
""").playMoves(H1 -> F1).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("Rf1"))
    }
    "unambiguous rank" in {
      val game: Game               = Game("""
k

   KRq

    R



""").playMoves(E4 -> E5).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("Re5"))
    }
  }

  "chess960" should {
    "castle queenside as p1" in {
      val game: Game               = Game(
        makeBoard(
          """
PPPPPPPP
NRK RQBB
""",
          variant.Chess960
        )
      ).playMoves(C1 -> B1).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("O-O-O"))
    }
    "castle kingside as p1" in {
      val game: Game               = Game(
        makeBoard(
          """
PP PPPPP
NRK R  B
""",
          variant.Chess960
        )
      ).playMoves(C1 -> E1).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("O-O"))
    }
    "castle queenside as p2" in {
      val game: Game               = Game(
        makeBoard(
          """
nrk rqbb
pppppppp




PPPPPPPP
NRK RQBB
""",
          variant.Chess960
        )
      ).withPlayer(P2).playMoves(C8 -> B8).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("O-O-O"))
    }
    "castle kingside as p2" in {
      val game: Game               = Game(
        makeBoard(
          """
nrk r  b
pppppppp




PPPPPPPP
NRK RQBB
""",
          variant.Chess960
        )
      ).withPlayer(P2).playMoves(C8 -> E8).toOption.get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo(List("O-O"))
    }
    "opening with castles" in {
      val game: Game               = Game(
        makeBoard(
          """
nrknrqbb
pppppppp




PPPPPPPP
NRKNRQBB
""",
          variant.Chess960
        )
      ).playMoves(
        F2 -> F4,
        D8 -> C6,
        D1 -> C3,
        G7 -> G6,
        C3 -> B5,
        C8 -> B8,
        C1 -> B1
      ).toOption
        .get
      val moveStrs: Vector[String] = game.actionStrs.flatten
      moveStrs must beEqualTo("f4 Nc6 Nc3 g6 Nb5 O-O-O O-O-O".split(' ').toList)
    }
    "tricky rook disambiguation" in {
      val fen           = FEN("r5k1/1b5p/N3p1p1/Q4p2/4r3/2P1q3/1PK2RP1/5R2 w - - 1 38")
      val sit           = strategygames.chess.format.Forsyth.<<(fen).get
      val game1         = Game(sit.board, sit.player)
      val (game2, move) = game1(Pos.F2, Pos.F3).toOption.get
      Dumper(game1.situation, move, game2.situation) === "Rf3"
    }
  }
  "move comment" should {
    "simple" in {
      PgnTurn("e4", List("Some comment")).toString === "e4 { Some comment }"
    }
    "one line break" in {
      PgnTurn(
        "e4",
        List("""Some
comment""")
      ).toString === """e4 { Some
comment }"""
    }
    "two line breaks" in {
      PgnTurn(
        "e4",
        List("""Some

comment""")
      ).toString === """e4 { Some
comment }"""
    }
    "three line breaks" in {
      PgnTurn(
        "e4",
        List("""Some


comment""")
      ).toString === """e4 { Some
comment }"""
    }
  }
}
