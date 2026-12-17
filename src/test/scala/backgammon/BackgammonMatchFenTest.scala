package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.MultiPointState
import strategygames.backgammon.format.{ FEN, Forsyth }
import strategygames.backgammon.variant.{ Backgammon, Variant }

class BackgammonMatchFenTest extends BackgammonTest with ValidatedMatchers {

  // ── pointState field parsing ──────────────────────────────────────────────

  "pointState '-' (normal play)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 1 0 0 - 1")
    "isCrawford is false" in { fen.isCrawford === false }
    "isFirstRollOfPoint is false" in { fen.isFirstRollOfPoint === false }
  }

  "pointState 'C' (Crawford, past first roll)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 C 1")
    "isCrawford is true" in { fen.isCrawford === true }
    "isFirstRollOfPoint is false" in { fen.isFirstRollOfPoint === false }
  }

  "pointState 'F' (first roll, non-Crawford)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 3 2 F 1")
    "isCrawford is false" in { fen.isCrawford === false }
    "isFirstRollOfPoint is true" in { fen.isFirstRollOfPoint === true }
  }

  "pointState 'f' (first roll of Crawford point)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 f 1")
    "isCrawford is true" in { fen.isCrawford === true }
    "isFirstRollOfPoint is true" in { fen.isFirstRollOfPoint === true }
  }

  // ── FEN round-trips for all four point states ─────────────────────────────

  "FEN round-trip with '-' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 0 7 3 2 - 1"
    "preserves all match fields" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.matchTarget === 7
      emitted.p1MatchPoints === 3
      emitted.p2MatchPoints === 2
      emitted.isCrawford === false
      emitted.isFirstRollOfPoint === false
    }
  }

  "FEN round-trip with 'C' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 C 1"
    "preserves Crawford flag" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.isCrawford === true
      emitted.isFirstRollOfPoint === false
    }
  }

  "FEN round-trip with 'F' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 3 2 F 1"
    "preserves first-roll flag" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.isCrawford === false
      emitted.isFirstRollOfPoint === true
    }
  }

  "FEN round-trip with 'f' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 f 1"
    "preserves both flags" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.isCrawford === true
      emitted.isFirstRollOfPoint === true
    }
  }

  // ── Forsyth.>> emits the correct pointState character ────────────────────

  "Forsyth.>> emits 'F' for a fresh board (first roll of the first point)" should {
    val sit = Situation(Board.init(Variant.default), strategygames.Player.P1)
    "isFirstRollOfPoint is true, isCrawford false" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === false
      emitted.isFirstRollOfPoint === true
    }
  }

  "Forsyth.>> emits '-' when no constraints (past the first roll)" should {
    val hist  = History(isFirstRollOfPoint = false)
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    "pointState is '-'" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === false
      emitted.isFirstRollOfPoint === false
    }
  }

  "the opening dice roll clears isFirstRollOfPoint" should {
    val sit = Situation(Board.init(Variant.default), strategygames.Player.P1)
    val dr  = Variant.default.validDiceRolls(sit).head
    "isFirstRollOfPoint is false after the roll" in {
      dr.situationAfter.board.history.isFirstRollOfPoint === false
    }
    "and the emitted FEN pointState is no longer 'F'" in {
      Forsyth.>>(dr.situationAfter).isFirstRollOfPoint === false
    }
  }

  "Forsyth.>> emits 'C' for Crawford game past first roll" should {
    val mps   = MultiPointState(target = 7, p1Points = 6, p2Points = 4, isCrawford = true)
    val hist  = History(multiPointState = Some(mps), isFirstRollOfPoint = false)
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    "isCrawford true, isFirstRollOfPoint false" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === true
      emitted.isFirstRollOfPoint === false
    }
  }

  "Forsyth.>> emits 'F' for first roll of non-Crawford point" should {
    val mps   = MultiPointState(target = 5, p1Points = 2, p2Points = 1, isCrawford = false)
    val hist  = History(multiPointState = Some(mps), isFirstRollOfPoint = true)
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    "isCrawford false, isFirstRollOfPoint true" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === false
      emitted.isFirstRollOfPoint === true
    }
  }

  "Forsyth.>> emits 'f' for first roll of Crawford point" should {
    val mps   = MultiPointState(target = 7, p1Points = 6, p2Points = 5, isCrawford = true)
    val hist  = History(multiPointState = Some(mps), isFirstRollOfPoint = true)
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    "isCrawford true, isFirstRollOfPoint true" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === true
      emitted.isFirstRollOfPoint === true
    }
  }

  // ── Forsyth.<<@ populates multiPointState and isFirstRollOfPoint ─────────

  "Forsyth.<<@ with target > 1 populates multiPointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 0 7 3 2 - 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "multiPointState is Some" in { sit.board.history.multiPointState must beSome }
    "target is 7" in { sit.board.history.multiPointState.map(_.target) === Some(7) }
    "p1Points is 3" in { sit.board.history.multiPointState.map(_.p1Points) === Some(3) }
    "p2Points is 2" in { sit.board.history.multiPointState.map(_.p2Points) === Some(2) }
    "isCrawford is false" in { sit.board.history.multiPointState.map(_.isCrawford) === Some(false) }
    "isFirstRollOfPoint is false" in { sit.board.history.isFirstRollOfPoint === false }
  }

  "Forsyth.<<@ with 'F' sets isFirstRollOfPoint" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 3 2 F 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "isFirstRollOfPoint is true" in { sit.board.history.isFirstRollOfPoint === true }
    "isCrawford is false in multiPointState" in {
      sit.board.history.multiPointState.map(_.isCrawford) === Some(false)
    }
  }

  "Forsyth.<<@ with 'f' sets both flags" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 f 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "isFirstRollOfPoint is true" in { sit.board.history.isFirstRollOfPoint === true }
    "isCrawford is true in multiPointState" in {
      sit.board.history.multiPointState.map(_.isCrawford) === Some(true)
    }
  }

  "Forsyth.<<@ leaves multiPointState None for target 1, no match points" should {
    val sit =
      Forsyth.<<@(Variant.default, FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 1 0 0 - 1")).get
    "multiPointState is None" in { sit.board.history.multiPointState === None }
  }

  // ── initialiseCube ────────────────────────────────────────────────────────

  "initialiseCube(7) sets cube and target fields" should {
    val cubed = Backgammon.initialFen.initialiseCube(7)
    "cube field is 0" in { cubed.cubeData === Some(CubeData.init) }
    "matchTarget is 7" in { cubed.matchTarget === 7 }
    "match points unchanged, first-roll flag preserved from initial FEN" in {
      cubed.p1MatchPoints === 0
      cubed.p2MatchPoints === 0
      cubed.isCrawford === false
      cubed.isFirstRollOfPoint === true
    }
  }

  "initialiseCube(1) sets cube to 0 and target remains 1" should {
    val cubed = Backgammon.initialFen.initialiseCube(1)
    "cube field is 0" in { cubed.cubeData === Some(CubeData.init) }
    "matchTarget is 1" in { cubed.matchTarget === 1 }
  }

  // ── fenFromSetupConfig ────────────────────────────────────────────────────

  "fenFromSetupConfig(7) produces a cube FEN with target 7" should {
    val fen = Backgammon.fenFromSetupConfig(7)
    "has cube" in { fen.cubeData === Some(CubeData.init) }
    "matchTarget is 7" in { fen.matchTarget === 7 }
  }

  "fenFromSetupConfig(1) produces a no-cube FEN with target 1" should {
    val fen = Backgammon.fenFromSetupConfig(1)
    "no cube" in { fen.cubeData === None }
    "matchTarget is 1" in { fen.matchTarget === 1 }
  }

}
