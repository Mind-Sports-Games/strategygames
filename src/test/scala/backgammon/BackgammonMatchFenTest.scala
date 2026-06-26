package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.MultiPointState
import strategygames.backgammon.format.{ FEN, Forsyth }
import strategygames.backgammon.variant.{ Backgammon, Variant }

class BackgammonMatchFenTest extends BackgammonTest with ValidatedMatchers {

  "FEN round-trip preserves all match fields" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 0 7 3 2 - 1"
    val fen    = FEN(fenStr)
    "parse matchTarget" in { fen.matchTarget === 7 }
    "parse p1MatchPoints" in { fen.p1MatchPoints === 3 }
    "parse p2MatchPoints" in { fen.p2MatchPoints === 2 }
    "parse isCrawford false" in { fen.isCrawford === false }
    "round-trip via Forsyth" in {
      val sit = Forsyth.<<@(Variant.default, fen).get
      val emitted = Forsyth.>>(sit)
      emitted.matchTarget === 7
      emitted.p1MatchPoints === 3
      emitted.p2MatchPoints === 2
      emitted.isCrawford === false
    }
  }

  "FEN with Crawford flag round-trips" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 C 1"
    val fen    = FEN(fenStr)
    "parse isCrawford true" in { fen.isCrawford === true }
    "round-trip preserves Crawford" in {
      val sit     = Forsyth.<<@(Variant.default, fen).get
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === true
    }
  }

  "initialiseCube(7) sets cube and target fields" should {
    val base = Backgammon.initialFen
    val cubed = base.initialiseCube(7)
    "cube field is 0" in { cubed.cubeData === Some(CubeData.init) }
    "matchTarget is 7" in { cubed.matchTarget === 7 }
    "other match fields unchanged" in {
      cubed.p1MatchPoints === 0
      cubed.p2MatchPoints === 0
      cubed.isCrawford === false
    }
  }

  "initialiseCube(1) sets cube to 0 and target remains 1" should {
    val base  = Backgammon.initialFen
    val cubed = base.initialiseCube(1)
    "cube field is 0" in { cubed.cubeData === Some(CubeData.init) }
    "matchTarget is 1" in { cubed.matchTarget === 1 }
  }

  "fenFromSetupConfig(7) produces a cube FEN with target 7" should {
    val fen = Backgammon.fenFromSetupConfig(7)
    "has cube" in { fen.cubeData === Some(CubeData.init) }
    "matchTarget is 7" in { fen.matchTarget === 7 }
  }

  "fenFromSetupConfig(1) produces no-cube FEN with target 1" should {
    val fen = Backgammon.fenFromSetupConfig(1)
    "no cube" in { fen.cubeData === None }
    "matchTarget is 1" in { fen.matchTarget === 1 }
  }

  "Forsyth.<<@ populates multiPointState for target > 1" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 0 7 3 2 - 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "multiPointState is Some" in { sit.board.history.multiPointState must beSome }
    "target is 7" in {
      sit.board.history.multiPointState.map(_.target) === Some(7)
    }
    "p1Points is 3" in {
      sit.board.history.multiPointState.map(_.p1Points) === Some(3)
    }
    "p2Points is 2" in {
      sit.board.history.multiPointState.map(_.p2Points) === Some(2)
    }
    "isCrawford is false" in {
      sit.board.history.multiPointState.map(_.isCrawford) === Some(false)
    }
  }

  "Forsyth.<<@ leaves multiPointState None for target 1, no match points" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 1 0 0 - 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "multiPointState is None" in { sit.board.history.multiPointState === None }
  }

  "Forsyth.>> emits match fields from multiPointState" should {
    val mps  = MultiPointState(target = 5, p1Points = 2, p2Points = 1, isCrawford = false)
    val hist = History(multiPointState = Some(mps))
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    val emitted = Forsyth.>>(sit)
    "matchTarget is 5" in { emitted.matchTarget === 5 }
    "p1MatchPoints is 2" in { emitted.p1MatchPoints === 2 }
    "p2MatchPoints is 1" in { emitted.p2MatchPoints === 1 }
    "isCrawford is false" in { emitted.isCrawford === false }
  }

  "Forsyth.>> emits C for Crawford game" should {
    val mps  = MultiPointState(target = 7, p1Points = 6, p2Points = 4, isCrawford = true)
    val hist = History(multiPointState = Some(mps))
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    val emitted = Forsyth.>>(sit)
    "isCrawford is true" in { emitted.isCrawford === true }
  }

  "Forsyth.>> emits default match fields when multiPointState is None" should {
    val sit = Situation(Board.init(Variant.default), strategygames.Player.P1)
    val emitted = Forsyth.>>(sit)
    "matchTarget defaults to 1" in { emitted.matchTarget === 1 }
    "p1MatchPoints defaults to 0" in { emitted.p1MatchPoints === 0 }
    "p2MatchPoints defaults to 0" in { emitted.p2MatchPoints === 0 }
    "isCrawford defaults to false" in { emitted.isCrawford === false }
  }

}
