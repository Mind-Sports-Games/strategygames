package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ MultiPointState, Player, Score, Status }
import strategygames.backgammon.format.{ FEN, Uci }
import strategygames.backgammon.variant.{ Backgammon, Hyper, Variant }

// The status a game ends with, and the rule of gin, in a match and in a single game.
class BackgammonMatchStatusTest extends BackgammonTest with ValidatedMatchers {

  private def situation(
      fenStr: String,
      score: Score,
      player: Player,
      mps: Option[MultiPointState] = None,
      cube: Int = 1,
      variant: Variant = Backgammon
  ): Situation = {
    val fen = FEN(fenStr)
    Situation(
      Board(
        fen.pieces,
        History(score = score, multiPointState = mps),
        variant,
        fen.pocketData,
        List.empty,
        Some(if (cube == 1) CubeData.init else CubeData(cube, Some(Player.P1), false, false))
      ),
      player
    )
  }

  private def resign(s: Situation)    = s.resignStatus(s.player)(Status)
  private def outOfTime(s: Situation) = s.outOfTimeStatus(Status)
  private def gin(s: Situation)       = s.insufficientMaterialStatus(Status)

  private val contact      = "5S,3,3s,1,5s,4,2S/5s,3,3S,1,5S,4,2s[] - - w 0 0 - 99"
  private val hyperContact = "9,1S,1S,1S/9,1s,1s,1s[] - - w 0 0 - 99"

  // P1 has two checkers left and bears them off next turn, so is certain to win the point
  private val ginSingle     = "4,3s,1,5s,5/5s,9,1S,1S[] - - w 13 2 - 99"
  private val ginGammon     = "4,3s,1,5s,5/7s,9,1S,1S[] - - w 13 0 - 99"
  private val ginBackgammon = "4,3s,1,5s,5/5s,8,2s,1S,1S[] - - w 13 0 - 99"
  // P1 may need two turns, which gives P2 time to bear one off and save the gammon
  private val ginUnsure     = "4,3s,1,12s,5/9,1S,1,1S[] - - w 13 0 - 99"
  private val ginHyper      = "6,1s,1s,1s,3/11,1S[] - - w 2 0 - 99"

  private def matchAt(p1Points: Int, p2Points: Int = 0) = Some(MultiPointState(7, p1Points, p2Points))

  // ── resigning and running out of time ─────────────────────────────────────

  "resigning or running out of time in a single game" should {
    "say a backgammon is lost in contact, if nothing has been borne off" in {
      val s = situation(contact, Score(0, 0), Player.P2)
      resign(s) === Status.ResignBackgammon
      outOfTime(s) === Status.OutoftimeBackgammon
    }
    "be plain in contact once a checker has been borne off" in {
      val s = situation(contact, Score(0, 1), Player.P2)
      resign(s) === Status.Resign
      outOfTime(s) === Status.Outoftime
    }
    "follow the position in a race" in {
      val single     = situation(ginSingle, Score(13, 2), Player.P2)
      val gammon     = situation(ginGammon, Score(13, 0), Player.P2)
      val backgammon = situation(ginBackgammon, Score(13, 0), Player.P2)
      List(single, gammon, backgammon).map(resign) ===
        List(Status.Resign, Status.ResignGammon, Status.ResignBackgammon)
      List(single, gammon, backgammon).map(outOfTime) ===
        List(Status.Outoftime, Status.OutoftimeGammon, Status.OutoftimeBackgammon)
    }
    "count a gammon or backgammon in Hyper only once the cube has been doubled" in {
      def hyper(fen: String, score: Score, cube: Int) =
        situation(fen, score, Player.P2, cube = cube, variant = Hyper)
      resign(hyper(hyperContact, Score(0, 0), 1)) === Status.Resign
      resign(hyper(hyperContact, Score(0, 0), 2)) === Status.ResignBackgammon
      resign(hyper(ginHyper, Score(2, 0), 1)) === Status.Resign
      resign(hyper(ginHyper, Score(2, 0), 2)) === Status.ResignGammon
      outOfTime(hyper(hyperContact, Score(0, 0), 1)) === Status.Outoftime
      outOfTime(hyper(hyperContact, Score(0, 0), 2)) === Status.OutoftimeBackgammon
      outOfTime(hyper(ginHyper, Score(2, 0), 1)) === Status.Outoftime
      outOfTime(hyper(ginHyper, Score(2, 0), 2)) === Status.OutoftimeGammon
    }
  }

  "resigning or running out of time in a match" should {
    "be plain whatever the point is worth" in {
      val situations = List(
        situation(contact, Score(0, 0), Player.P2, matchAt(0)),
        situation(ginGammon, Score(13, 0), Player.P2, matchAt(0)),
        situation(ginBackgammon, Score(13, 0), Player.P2, matchAt(0)),
        situation(hyperContact, Score(0, 0), Player.P2, matchAt(0), cube = 2, variant = Hyper),
        situation(ginHyper, Score(2, 0), Player.P2, matchAt(0), cube = 2, variant = Hyper)
      )
      situations.map(resign).distinct === List(Status.Resign)
      situations.map(outOfTime).distinct === List(Status.Outoftime)
    }
    "be a plain resignation through the wrapper's resignMatchStatus" in {
      val s = situation(contact, Score(0, 0), Player.P2, matchAt(0))
      strategygames.Situation.Backgammon(s).resignMatchStatus(Status) === Status.Resign
    }
  }

  // ── the rule of gin ───────────────────────────────────────────────────────

  "the rule of gin in a single game" should {
    "apply when the point is certain, and say what it is certain to be worth" in {
      val situations = List(
        situation(ginSingle, Score(13, 2), Player.P1),
        situation(ginUnsure, Score(13, 0), Player.P1),
        situation(ginGammon, Score(13, 0), Player.P1),
        situation(ginBackgammon, Score(13, 0), Player.P1)
      )
      situations.forall(_.opponentHasInsufficientMaterial) === true
      situations.map(gin) ===
        List(Status.RuleOfGin, Status.RuleOfGin, Status.GinGammon, Status.GinBackgammon)
    }
    "count a gammon in Hyper only once the cube has been doubled" in {
      gin(situation(ginHyper, Score(2, 0), Player.P1, variant = Hyper)) === Status.RuleOfGin
      gin(situation(ginHyper, Score(2, 0), Player.P1, cube = 2, variant = Hyper)) === Status.GinGammon
    }
  }

  "the rule of gin in a match" should {
    // The fewest points out of 7 from which P1 is certain to win the match
    def fewestPoints(fen: String, score: Score, cube: Int = 1, variant: Variant = Backgammon) =
      (0 to 6).find { points =>
        situation(fen, score, Player.P1, matchAt(points), cube, variant).opponentHasInsufficientMaterial
      }

    "apply only if the point takes the player to the target" in {
      fewestPoints(ginSingle, Score(13, 2)) === Some(6)
    }
    "count the cube" in {
      fewestPoints(ginSingle, Score(13, 2), cube = 2) === Some(5)
    }
    "count a gammon or backgammon that is guaranteed" in {
      fewestPoints(ginGammon, Score(13, 0)) === Some(5)
      fewestPoints(ginBackgammon, Score(13, 0)) === Some(4)
      fewestPoints(ginGammon, Score(13, 0), cube = 2) === Some(3)
    }
    "not count a gammon the opponent could still save" in {
      situation(ginUnsure, Score(13, 0), Player.P1).pointValue(Player.P2) === 2
      fewestPoints(ginUnsure, Score(13, 0)) === Some(6)
    }
    "count a gammon in Hyper only once the cube has been doubled" in {
      fewestPoints(ginHyper, Score(2, 0), variant = Hyper) === Some(6)
      fewestPoints(ginHyper, Score(2, 0), cube = 2, variant = Hyper) === Some(3)
    }
    "look at the points of the player on the clock, not the opponent's" in {
      situation(ginSingle, Score(13, 2), Player.P1, matchAt(0, 6)).opponentHasInsufficientMaterial === false
    }
    "apply to P2 as well" in {
      val p2Gin = "5S,9,1s,1s/4,3S,1,5S,5[] - - b 2 13 - 99"
      situation(p2Gin, Score(2, 13), Player.P2, matchAt(0, 6)).opponentHasInsufficientMaterial === true
      situation(p2Gin, Score(2, 13), Player.P2, matchAt(6, 5)).opponentHasInsufficientMaterial === false
    }
    "apply part way through a turn" in {
      // a 6/6 that moves P1 one turn from winning, with P2 not yet able to save the gammon
      val fen                  = FEN("5,4s,11s,5/5,2S,2S,5[] 6/6/6/6 - w 11 0 - 99")
      def midTurn(points: Int) = Situation(
        Board(
          fen.pieces,
          History(
            lastTurn = List(Uci.EndTurn()),
            currentTurn = List(Uci.DiceRoll(List(6, 6))),
            score = Score(11, 0),
            multiPointState = matchAt(points)
          ),
          Backgammon,
          fen.pocketData,
          List(6, 6, 6, 6)
        ),
        Player.P1
      )
      midTurn(5).opponentHasInsufficientMaterial === true
      midTurn(4).opponentHasInsufficientMaterial === false
    }
    "not apply when the point itself isn't certain" in {
      situation(contact, Score(0, 0), Player.P1, matchAt(6)).opponentHasInsufficientMaterial === false
    }
    "give a plain RuleOfGin" in {
      gin(situation(ginGammon, Score(13, 0), Player.P1, matchAt(6))) === Status.RuleOfGin
      gin(situation(ginBackgammon, Score(13, 0), Player.P1, matchAt(6))) === Status.RuleOfGin
    }
  }

}
