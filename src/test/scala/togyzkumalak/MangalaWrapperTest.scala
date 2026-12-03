package strategygames.togyzkumalak

import org.specs2.mutable.Specification

import strategygames.{
  Action => StratAction,
  Game => StratGame,
  GameFamily,
  GameGroup,
  GameLogic,
  MoveMetrics,
  Player,
  Pos => StratPos,
  Replay => StratReplay
}
import strategygames.format.{ FEN => StratFEN, Uci => StratUci, UciCharPair => StratUciCharPair }
import strategygames.format.pgn.Binary
import strategygames.variant.{ Variant => StratVariant }
import strategygames.togyzkumalak.variant.Mangala

// Mangala reached through the wrapper API rather than its own package. A Lift in the
// togyzkumalak logic is new, and a missing wrapper case is a MatchError at runtime that no
// test inside the package would catch.
class MangalaWrapperTest extends Specification {

  val lib                        = GameLogic.Togyzkumalak()
  val gf                         = GameFamily.Mangala()
  val stratVariant: StratVariant = StratVariant.Togyzkumalak(Mangala)

  "the Mangala game family" should {
    "be family 17, in the togyzkumalak logic" in {
      gf.id === 17
      gf.key === "mangala"
      gf.name === "Mangala"
      gf.gameLogic === lib
      GameFamily(17) === gf
    }
    "name the players Beyaz and Siyah" in {
      gf.playerNames === Map(Player.P1 -> "Beyaz", Player.P2 -> "Siyah")
      gf.playerColors === Map(Player.P1 -> "white", Player.P2 -> "black")
      gf.playerFENChars === Map(Player.P1 -> 'S', Player.P2 -> 'N')
    }
    "hold just the Mangala variant" in {
      gf.variants === List(stratVariant)
      gf.defaultVariant === stratVariant
      stratVariant.gameFamily === gf
      GameFamily.Togyzkumalak().variants must not(contain(stratVariant))
    }
    "be in the Mancala group" in {
      GameGroup.Mancala().variants must contain(stratVariant)
    }
    "be found by key and id" in {
      StratVariant(lib, "mangala") === Some(stratVariant)
      StratVariant(lib, 4) === Some(stratVariant)
    }
  }

  "a game played through the wrapper" should {
    val start = StratGame.apply(lib, stratVariant)

    "offer d1 as a Lift" in {
      start.situation.lifts.map(_.pos) === List(StratPos.Togyzkumalak(Pos.D1))
      start.situation.lift(StratPos.Togyzkumalak(Pos.D1)).isValid must beTrue
    }
    "lift, keep the player, then move and pass the turn" in {
      val lifted            = start.lift(StratPos.Togyzkumalak(Pos.D1))
      lifted.toOption must beSome[(StratGame, strategygames.Lift)]
      val (afterLift, lift) = lifted.toOption.get
      lift.toUci.uci === "^d1"
      afterLift.player === Player.P1

      val moved     = afterLift.apply(StratPos.Togyzkumalak(Pos.C1), StratPos.Togyzkumalak(Pos.F1))
      moved.toOption must beSome
      val afterMove = moved.toOption.get._1
      afterMove.player === Player.P2
      afterMove.actionStrs === Vector(Vector("^d1", "c1f1"))
    }
    "parse and apply a Lift's uci" in {
      val uci     = StratUci.apply(lib, gf, "^d1")
      uci must beSome[StratUci]
      uci.get.uci === "^d1"
      val applied = start.applyUci(uci.get, MoveMetrics())
      applied.toOption must beSome[(StratGame, StratAction)]
      applied.toOption.get._1.player === Player.P1
      applied.toOption.get._2.toUci.uci === "^d1"
    }
  }

  "a Lift's uci through the wrapper" should {
    // how lila-ws reads the lift message a client sends
    "be built from the pit" in {
      StratUci.Lift.fromStrings(lib, gf, "d1").map(_.uci) === Some("^d1")
      StratUci.Lift.fromStrings(lib, gf, "z9") === None
    }
    // lila identifies each action in the game tree by its char pair, so no two can share one
    "have a char pair that no other action has" in {
      val pits  = Pos.allByWidth(6).map(_.key)
      val lifts = pits.map(pit => s"^$pit")
      val moves = pits.flatMap(orig => pits.map(dest => s"$orig$dest"))
      val pairs = (lifts ++ moves).flatMap(StratUci.apply(lib, gf, _)).map(StratUciCharPair(lib, _))
      pairs.size === 12 + 12 * 12
      pairs.distinct.size === pairs.size
    }
  }

  "the wrapper's binary format" should {
    "round-trip a turn with a Lift" in {
      val actions = Vector(Vector("^d1", "c1f1"), Vector("f2c2"))
      val bytes   = Binary.writeActionStrs(gf, actions)
      bytes.isSuccess must beTrue
      Binary.readActionStrs(lib, bytes.get.toList).get === actions
    }
  }

  "the wrapper's replay" should {
    "replay a turn with a Lift" in {
      val (_, games, error) = StratReplay.gameWithUciWhileValid(
        lib,
        Vector(Vector("^d1", "c1f1")),
        Player.P1,
        Player.P2,
        StratFEN.wrap(Mangala.initialFen),
        stratVariant
      )
      error must beNone
      games.map(_._2.uci.uci) === List("^d1", "c1f1")
      games.last._1.player === Player.P2
    }
  }
}
