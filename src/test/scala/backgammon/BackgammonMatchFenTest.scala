package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ MultiPointState, Phase, Player }
import strategygames.backgammon.format.{ FEN, Forsyth }
import strategygames.backgammon.variant.{ Backgammon, Variant }

class BackgammonMatchFenTest extends BackgammonTest with ValidatedMatchers {

  // ── pointState field parsing ──────────────────────────────────────────────

  "pointState '-' (normal play)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 1 0 0 - 1")
    "isCrawford is false" in { fen.isCrawford === false }
    "phase is Playing" in { fen.phase === Phase.Playing }
  }

  "pointState 'C' (Crawford, past first roll)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 C 1")
    "isCrawford is true" in { fen.isCrawford === true }
    "phase is Playing" in { fen.phase === Phase.Playing }
  }

  "pointState 'F' (first roll, non-Crawford)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 3 2 F 1")
    "isCrawford is false" in { fen.isCrawford === false }
    "phase is Transition" in { fen.phase === Phase.Transition }
  }

  "pointState 'f' (first roll of Crawford point)" should {
    val fen = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 f 1")
    "isCrawford is true" in { fen.isCrawford === true }
    "phase is Transition" in { fen.phase === Phase.Transition }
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
      emitted.phase === Phase.Playing
    }
  }

  "FEN round-trip with 'C' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 C 1"
    "preserves Crawford flag" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.isCrawford === true
      emitted.phase === Phase.Playing
    }
  }

  "FEN round-trip with 'F' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 3 2 F 1"
    "preserves the Transition phase" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.isCrawford === false
      emitted.phase === Phase.Transition
    }
  }

  "FEN round-trip with 'f' pointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 f 1"
    "preserves both flags" in {
      val emitted = Forsyth.>>(Forsyth.<<@(Variant.default, FEN(fenStr)).get)
      emitted.isCrawford === true
      emitted.phase === Phase.Transition
    }
  }

  // ── Forsyth.>> emits the correct pointState character ────────────────────

  "Forsyth.>> emits 'F' for the initial position (Transition, before the first roll-off)" should {
    val sit = Situation(Variant.default)
    "phase is Transition, isCrawford false" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === false
      emitted.phase === Phase.Transition
    }
  }

  "Forsyth.>> emits '-' when no constraints (past the first roll)" should {
    val board = Board.init(Variant.default)
    val sit   = Situation(board, strategygames.Player.P1)
    "pointState is '-'" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === false
      emitted.phase === Phase.Playing
    }
  }

  "the opening dice roll (the roll-off) leaves Transition" should {
    val sit = Situation(Variant.default)
    val dr  = Variant.default.validDiceRolls(sit).head
    "phase is Playing after the roll" in {
      dr.situationAfter.phase === Phase.Playing
    }
    "and the emitted FEN pointState is no longer 'F'" in {
      Forsyth.>>(dr.situationAfter).phase === Phase.Playing
    }
  }

  "Forsyth.>> emits 'C' for Crawford game past first roll" should {
    val mps   = MultiPointState(target = 7, p1Points = 6, p2Points = 4, isCrawford = true)
    val hist  = History(multiPointState = Some(mps))
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1)
    "isCrawford true, phase Playing" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === true
      emitted.phase === Phase.Playing
    }
  }

  "Forsyth.>> emits 'F' for first roll of non-Crawford point" should {
    val mps   = MultiPointState(target = 5, p1Points = 2, p2Points = 1, isCrawford = false)
    val hist  = History(multiPointState = Some(mps))
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1, Phase.Transition)
    "isCrawford false, phase Transition" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === false
      emitted.phase === Phase.Transition
    }
  }

  "Forsyth.>> emits 'f' for first roll of Crawford point" should {
    val mps   = MultiPointState(target = 7, p1Points = 6, p2Points = 5, isCrawford = true)
    val hist  = History(multiPointState = Some(mps))
    val board = Board.init(Variant.default).copy(history = hist)
    val sit   = Situation(board, strategygames.Player.P1, Phase.Transition)
    "isCrawford true, phase Transition" in {
      val emitted = Forsyth.>>(sit)
      emitted.isCrawford === true
      emitted.phase === Phase.Transition
    }
  }

  // ── Forsyth.<<@ populates multiPointState and the phase ───────────────────

  "Forsyth.<<@ with target > 1 populates multiPointState" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 0 7 3 2 - 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "multiPointState is Some" in { sit.board.history.multiPointState must beSome }
    "target is 7" in { sit.board.history.multiPointState.map(_.target) === Some(7) }
    "p1Points is 3" in { sit.board.history.multiPointState.map(_.p1Points) === Some(3) }
    "p2Points is 2" in { sit.board.history.multiPointState.map(_.p2Points) === Some(2) }
    "isCrawford is false" in { sit.board.history.multiPointState.map(_.isCrawford) === Some(false) }
    "phase is Playing" in { sit.phase === Phase.Playing }
  }

  "Forsyth.<<@ with 'F' sets the Transition phase" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 3 2 F 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "phase is Transition" in { sit.phase === Phase.Transition }
    "isCrawford is false in multiPointState" in {
      sit.board.history.multiPointState.map(_.isCrawford) === Some(false)
    }
  }

  "Forsyth.<<@ with 'f' sets Transition and Crawford" should {
    val fenStr = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 7 6 5 f 1"
    val sit    = Forsyth.<<@(Variant.default, FEN(fenStr)).get
    "phase is Transition" in { sit.phase === Phase.Transition }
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
    "match points unchanged, Transition preserved from initial FEN" in {
      cubed.p1MatchPoints === 0
      cubed.p2MatchPoints === 0
      cubed.isCrawford === false
      cubed.phase === Phase.Transition
    }
  }

  "initialiseCube(1) sets cube to 0 and target remains 1" should {
    val cubed = Backgammon.initialFen.initialiseCube(1)
    "cube field is 0" in { cubed.cubeData === Some(CubeData.init) }
    "matchTarget is 1" in { cubed.matchTarget === 1 }
  }

  // ── the initial position of every variant is Transition ──────────────────

  Variant.all.foreach { v =>
    s"the ${v.name} initial position" should {
      "have one initial FEN: placeholder player w, pointState F" in {
        v.initialFens === List(v.initialFen)
        v.initialFen.player === Some(strategygames.Player.P1)
        v.initialFen.phase === Phase.Transition
      }
      "be in Transition from Situation(variant), Game(variant) and the initial FEN" in {
        Situation(v).phase === Phase.Transition
        Game(v).situation.phase === Phase.Transition
        Forsyth.<<@(v, v.initialFen).map(_.phase) === Some(Phase.Transition)
      }
      "start a new game anchored to P1 at zero" in {
        val g = Game(v)
        g.situation.player === strategygames.Player.P1
        (g.plies, g.turnCount, g.startedAtPly, g.startedAtTurn) === ((0, 0, 0, 0))
      }
      "start in Transition from fenFromSetupConfig, single game and match" in {
        v.fenFromSetupConfig(1) === v.initialFen
        v.fenFromSetupConfig(7).phase === Phase.Transition
        v.fenFromSetupConfig(7).player === Some(strategygames.Player.P1)
      }
      "start in Transition through Game.apply(fen), keeping the placeholder player" in {
        val bFen = FEN(v.initialFen.value.replace(" w ", " b "))
        Game(Some(v), Some(v.initialFen)).situation.phase === Phase.Transition
        Game(Some(v), Some(bFen)).situation.phase === Phase.Transition
        Game(Some(v), Some(bFen)).situation.player === strategygames.Player.P2
      }
    }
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

  // A game started from a Playing FEN ("from position" games, analysis) must stay Playing: its
  // first roll is an ordinary roll, not a roll-off. The dice below are chosen so that a
  // roll-off would pick the other player.
  "a game started from a Playing FEN" should {
    val playingP1 = FEN(Backgammon.initialFen.value.replace(" F ", " - "))
    val playingP2 = FEN(playingP1.value.replace(" w ", " b "))
    val crawford  = FEN("5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - b 0 0 - 5 4 0 C 1")

    "load as Playing through Game.apply(fen), for either player and for 'C'" in {
      playingP1.phase === Phase.Playing
      Game(Some(Backgammon), Some(playingP1)).situation.phase === Phase.Playing
      Game(Some(Backgammon), Some(playingP2)).situation.phase === Phase.Playing
      Game(Some(Backgammon), Some(crawford)).situation.phase === Phase.Playing
      Game(Some(Backgammon), Some(crawford)).situation.board.history.multiPointState.map(_.isCrawford) ===
        Some(true)
    }
    "allow doubles on the first roll" in {
      Game(Some(Backgammon), Some(playingP1)).situation.diceRolls.size === 36
      Game(Some(Backgammon), Some(playingP2)).situation.diceRolls.size === 36
    }
    "keep the player to move on the first roll, whatever the dice" in {
      val p1 = Game(Some(Backgammon), Some(playingP1)).diceRoll(List(5, 1)).toOption.map(_._1)
      p1.map(_.situation.player) === Some(Player.P1)
      p1.map(_.actionStrs) === Some(Vector(Vector("5/1")))
      p1.map(_.startedAtTurn) === Some(0)
      val p2 = Game(Some(Backgammon), Some(playingP2)).diceRoll(List(1, 5)).toOption.map(_._1)
      p2.map(_.situation.player) === Some(Player.P2)
      p2.map(_.startedAtTurn) === Some(1)
      val c  = Game(Some(Backgammon), Some(crawford)).diceRoll(List(1, 5)).toOption.map(_._1)
      c.map(_.situation.player) === Some(Player.P2)
    }
    "replay as Playing" in {
      Replay
        .gameFromUciStrings(List("5/1", "l2k2"), Some(playingP1), Backgammon)
        .toOption
        .map(g => (g.situation.player, g.situation.phase, g.actionStrs)) ===
        Some((Player.P1, Phase.Playing, Vector(Vector("5/1", "l2k2"))))
    }
  }
}
