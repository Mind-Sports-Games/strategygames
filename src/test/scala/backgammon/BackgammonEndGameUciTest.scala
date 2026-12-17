package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.{ GameFamily, GameLogic }
import strategygames.backgammon.format.{ Uci, UciCharPair }
import strategygames.format.{ Uci => StratUci }

class BackgammonEndGameUciTest extends BackgammonTest with ValidatedMatchers {

  "the endgame:<outcome> token" should {
    "parse as Uci.EndGame through Uci.apply and Uci.piotr, for every outcome" in {
      Uci.EndGame.outcomes.foreach { outcome =>
        Uci(s"endgame:$outcome") === Some(Uci.EndGame(outcome))
        Uci.piotr(s"endgame:$outcome") === Some(Uci.EndGame(outcome))
        Uci.EndGame(outcome).uci === s"endgame:$outcome"
      }
      Uci.EndGame.outcomes === List("single", "gammon", "backgammon", "cubedrop")
    }
    "not parse an unknown outcome, or the old ':p1|p2' suffix" in {
      Uci("endgame:draw") === None
      Uci("endgame:single:p1") === None
    }
    "parse through the wrapper Uci" in {
      val lib = GameLogic.Backgammon()
      StratUci(lib, GameFamily.Backgammon(), "endgame:gammon").map(_.uci) === Some("endgame:gammon")
    }
    "have a distinct char pair for each outcome, unlike any other action's" in {
      val pairs  = Uci.EndGame.outcomes.map(o => UciCharPair(Uci.EndGame(o)))
      val others = List(Uci.EndTurn(), Uci.DoRoll(), Uci.Undo()).map(UciCharPair(_)) ++
        List(OfferDouble, AcceptDouble, RejectDouble).map(ci => UciCharPair(Uci.CubeAction(ci)))
      pairs.distinct.size === 4
      pairs.intersect(others) === Nil
    }
    "not be applied to a game" in {
      Game(variant.Backgammon).apply(Uci.EndGame("single")) must throwA[RuntimeException]
      strategygames.Game
        .wrap(Game(variant.Backgammon))
        .applyUci(StratUci.wrap(Uci.EndGame("single")))
        .isInvalid === true
    }
  }

}
