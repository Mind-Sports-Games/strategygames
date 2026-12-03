package strategygames.togyzkumalak

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ Clock, ClockBase, GameFamily, Player, Status }

import strategygames.togyzkumalak.format.{ FEN, Forsyth, Uci }
import strategygames.togyzkumalak.variant.{ Bestemshe, Mangala, Togyzkumalak, Variant }

// The rules of Mangala, one case at a time. Expected positions were worked out with the rules
// model attached to PLA-1731 (check_mangala.py), which agrees with 156 zkplayarena games and a
// PlayOK record. The FEN lists rank 2 first, a2..f2, then rank 1, a1..f1. P1 sows a1..f1, its
// store, then f2..a2; P2 sows f2..a2, its store, then a1..f1. The pit opposite a1 is a2.
class MangalaVariantTest extends MangalaTest with ValidatedMatchers {

  val start = "4S,4S,4S,4S,4S,4S/4S,4S,4S,4S,4S,4S 0 0 S 1"

  // the one action played from fen, and the position after it (without fullmove)
  def after(fen: String, action: String): Option[Game] = mangalaPlay(fen, action).toOption

  def expectAfter(fen: String, action: String, expected: String) =
    after(fen, action) must beSome.like { case g =>
      fenWithoutFullMove(g) === expected
      g.situation.board.valid(true) must beTrue
    }

  "the Mangala variant" should {
    "be variant 4 of the togyzkumalak logic" in {
      Variant(4) === Some(Mangala)
      Variant("mangala") === Some(Mangala)
      Variant.all must contain(Mangala)
    }
    "have its own ids and settings" in {
      Mangala.key === "mangala"
      Mangala.name === "Mangala"
      Mangala.perfId === 402
      Mangala.boardSize === Board.Dim6x2
      Mangala.initialStoneCount === 48
      Mangala.targetScore === 24
      Mangala.usesTuzdik must beFalse
      Mangala.gameFamily === GameFamily.Mangala()
      Mangala.initialFen === FEN(start)
    }
    "not allow draw offers, since the game always finishes" in {
      Mangala.canOfferDraw must beFalse
    }
  }

  "the starting position" should {
    val situation = Situation(Mangala)

    "have P1 to move with 48 stones on the board" in {
      situation.player === Player.P1
      situation.board.stoneCount === 48
      situation.board.valid(true) must beTrue
      situation.end must beFalse
    }
    "offer d1 as a Lift and every other pit as a Move" in {
      situation.lifts.keySet === Set(Pos.D1)
      situation.moves.keySet === Set(Pos.A1, Pos.B1, Pos.C1, Pos.E1, Pos.F1)
    }
    "write the initial FEN" in {
      Forsyth.>>(mangalaFromFen(start)).value === start
      fenWithoutFullMove(Game(Mangala)) === start.split(' ').take(4).mkString(" ")
    }
  }

  "each opening action" should {
    "a1 sows to d1" in {
      expectAfter(start, "a1d1", "4S,4S,4S,4S,4S,4S/1S,5S,5S,5S,4S,4S 0 0 N")
    }
    "b1 sows to e1" in {
      expectAfter(start, "b1e1", "4S,4S,4S,4S,4S,4S/4S,1S,5S,5S,5S,4S 0 0 N")
    }
    "c1 sows to f1" in {
      expectAfter(start, "c1f1", "4S,4S,4S,4S,4S,4S/4S,4S,1S,5S,5S,5S 0 0 N")
    }
    "d1 sows into the store, a Lift, and P1 moves again" in {
      expectAfter(start, "^d1", "4S,4S,4S,4S,4S,4S/4S,4S,4S,1S,5S,5S 1 0 S")
    }
    "e1 sows through the store to f2, making it 5: odd, no capture" in {
      expectAfter(start, "e1f2", "4S,4S,4S,4S,4S,5S/4S,4S,4S,4S,1S,5S 1 0 N")
    }
    "f1 sows through the store to e2, making it 5: odd, no capture" in {
      expectAfter(start, "f1e2", "4S,4S,4S,4S,5S,5S/4S,4S,4S,4S,4S,1S 1 0 N")
    }
    "not accept d1 as a Move, or a1 as a Lift" in {
      mangalaPlay(start, "d1f2").toOption must beNone
      mangalaPlay(start, "^a1").toOption must beNone
    }
  }

  "a single stone" should {
    "move to the next pit" in {
      expectAfter(
        "4S,4S,4S,4S,4S,4S/1S,4S,4S,4S,4S,3S 2 2 S 1",
        "a1b1",
        "4S,4S,4S,4S,4S,4S/1,5S,4S,4S,4S,3S 2 2 N"
      )
    }
    "capture when it lands in an empty own pit opposite stones" in {
      // b1 and b2 (4) go to P1's store
      expectAfter(
        "4S,4S,4S,4S,4S,4S/1S,1,4S,4S,4S,4S 4 3 S 1",
        "a1b1",
        "4S,1,4S,4S,4S,4S/2,4S,4S,4S,4S 9 3 N"
      )
    }
    "go into the store from the last pit, a Lift" in {
      val g = mangalaFromFen("4S,4S,4S,4S,4S,4S/4S,4S,4S,4S,4S,1S 3 0 S 1")
      g.situation.lifts.keySet must contain(Pos.F1)
      g.situation.moves.keySet must not(contain(Pos.F1))
      expectAfter(
        "4S,4S,4S,4S,4S,4S/4S,4S,4S,4S,4S,1S 3 0 S 1",
        "^f1",
        "4S,4S,4S,4S,4S,4S/4S,4S,4S,4S,4S,1 4 0 S"
      )
    }
  }

  "sowing" should {
    "pass through the mover's store and skip the opponent's" in {
      // 9 stones from f1: f1, P1 store, f2..a2, then past P2's store to a1
      expectAfter(
        "2S,2S,2S,2S,2S,2S/4S,4S,4S,4S,4S,9S 4 3 S 1",
        "f1a1",
        "3S,3S,3S,3S,3S,3S/5S,4S,4S,4S,4S,1S 5 3 N"
      )
    }
    "capture an opponent pit made even" in {
      // f1 (3): f1, store, f2, making f2 2
      expectAfter(
        "4S,4S,4S,4S,4S,1S/4S,4S,4S,4S,4S,3S 2 2 S 1",
        "f1f2",
        "4S,4S,4S,4S,4S,1/4S,4S,4S,4S,4S,1S 5 2 N"
      )
    }
    "not capture an opponent pit made odd" in {
      expectAfter(
        "4S,4S,4S,4S,4S,2S/4S,4S,4S,4S,4S,3S 2 1 S 1",
        "f1f2",
        "4S,4S,4S,4S,4S,3S/4S,4S,4S,4S,4S,1S 3 1 N"
      )
    }
    "capture both pits when the last stone lands in an empty own pit opposite stones" in {
      // a1 (2): a1, b1; b1 (1) and b2 (3) go to P1's store
      expectAfter(
        "4S,3S,4S,4S,4S,4S/2S,1,4S,4S,4S,4S 4 3 S 1",
        "a1b1",
        "4S,1,4S,4S,4S,4S/1S,1,4S,4S,4S,4S 8 3 N"
      )
    }
    "capture nothing when the empty own pit is opposite an empty pit" in {
      expectAfter(
        "4S,1,4S,4S,4S,4S/2S,1,4S,4S,4S,4S 5 5 S 1",
        "a1b1",
        "4S,1,4S,4S,4S,4S/1S,1S,4S,4S,4S,4S 5 5 N"
      )
    }
  }

  "the end of the game" should {
    "not come while the only legal action is a Lift" in {
      val situation = mangalaFromFen("2S,2S,2S,2S,2S,2S/5,1S 20 15 S 1").situation
      situation.moves must beEmpty
      situation.lifts.keySet === Set(Pos.F1)
      situation.end must beFalse
    }
    "give the mover the other side when they empty their own side" in {
      // the Lift empties P1's side, so P1 takes P2's 12 stones
      after("2S,2S,2S,2S,2S,2S/5,1S 20 15 S 1", "^f1") must beSome.like { case g =>
        fenWithoutFullMove(g) === "6/6 33 15 N"
        g.situation.end must beTrue
        g.situation.status === Some(Status.VariantEnd)
        g.situation.winner === Some(Player.P1)
      }
    }
    "give the opponent the mover's side when the mover empties the opponent's side" in {
      // P1 captures P2's last stones, so P2 takes P1's 4 remaining stones and wins
      after("5,1S/3S,4,3S 20 21 S 1", "f1f2") must beSome.like { case g =>
        fenWithoutFullMove(g) === "6/6 23 25 N"
        g.situation.end must beTrue
        g.situation.winner === Some(Player.P2)
      }
    }
    "stop as soon as a store passes 24, mid-turn on a Lift, with stones left on the board" in {
      after("4S,4S,4S,4S,4S,1S/2S,4,1S 24 0 S 1", "^f1") must beSome.like { case g =>
        fenWithoutFullMove(g) === "4S,4S,4S,4S,4S,1S/2S,5 25 0 N"
        g.situation.end must beTrue
        g.situation.winner === Some(Player.P1)
        g.situation.board.stoneCount === 23
      }
    }
  }

  "a turn of several actions" should {
    "keep the same player after a Lift, and end with a Move" in {
      val afterLift = mangalaPlay(start, "^d1").toOption
      afterLift must beSome.like { case g =>
        g.player === Player.P1
        g.plies === 1
        g.turnCount === 0
        g.actionStrs === Vector(Vector("^d1"))
        g.situation.board.history.currentTurn === List(Uci.Lift(Pos.D1))
      }
      mangalaPlay(start, "^d1", "c1f1").toOption must beSome.like { case g =>
        fenWithoutFullMove(g) === "4S,4S,4S,4S,4S,4S/4S,4S,1S,2S,6S,6S 1 0 N"
        g.player === Player.P2
        g.plies === 2
        g.turnCount === 1
        g.actionStrs === Vector(Vector("^d1", "c1f1"))
        g.situation.board.history.currentTurn === List()
        g.situation.board.history.lastTurn === List(Uci.Lift(Pos.D1), Uci.Move(Pos.C1, Pos.F1))
      }
    }
    "not switch the clock on a Lift, and switch it on a Move" in {
      val clock: ClockBase = Clock(Clock.Config(60, 0))
      val game             = mangalaFromFen(start).copy(clock = Some(clock))
      mangalaPlay(game, List("^d1")).toOption.flatMap(_.clock).map(_.player) === Some(Player.P1)
      mangalaPlay(game, List("^d1", "c1f1")).toOption.flatMap(_.clock).map(_.player) === Some(Player.P2)
    }
    "end the turn on a Lift that ends the game" in {
      after("4S,4S,4S,4S,4S,1S/2S,4,1S 24 0 S 1", "^f1") must beSome.like { case g =>
        g.player === Player.P2
        g.turnCount === 1
        g.situation.board.history.currentTurn === List()
        g.situation.board.history.lastTurn === List(Uci.Lift(Pos.F1))
      }
    }
    "only increase the fullmove number when P2's turn ends, not on P2's Lifts" in {
      def fullMove(actions: String*) =
        mangalaPlay(start, actions*).toOption.map(g => Forsyth.>>(g).fullMove)
      fullMove("a1d1") === Some(Some(1))
      fullMove("a1d1", "^c2") === Some(Some(1))
      fullMove("a1d1", "^c2", "f2c2") === Some(Some(2))
      mangalaPlay(start, "a1d1", "^c2", "f2c2").toOption.map(fenWithoutFullMove) ===
        Some("5S,5S,2S,5S,5S,1S/1S,5S,5S,5S,4S,4S 0 1 S")
    }
  }

  "the other togyzkumalak variants" should {
    "still have no Lifts" in {
      Situation(Togyzkumalak).lifts must beEmpty
      Situation(Bestemshe).lifts must beEmpty
    }
  }

  // On timeout lila draws the game if the flagging player (the one to move) has exactly half
  // the stones, since they can no longer lose; otherwise it is a loss.
  "a timeout" should {
    def flagged(fen: String) = Forsyth.<<@(Mangala, FEN(fen)).get.opponentHasInsufficientMaterial
    "be a draw when the flagging player has 24" in {
      flagged("2S,2S,2S,2S,2S,2S/2S,2S,2S,2S,2S,2S 24 0 S 1") must beTrue
      flagged("2S,2S,2S,2S,2S,2S/2S,2S,2S,2S,2S,2S 0 24 N 1") must beTrue
    }
    "be a loss otherwise" in {
      flagged("2S,2S,2S,2S,2S,2S/2S,2S,2S,2S,2S,2S 23 1 S 1") must beFalse
      flagged("2S,2S,2S,2S,2S,2S/2S,2S,2S,2S,2S,2S 24 0 N 1") must beFalse
    }
  }
}
