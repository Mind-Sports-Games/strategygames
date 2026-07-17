package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.Player
import strategygames.backgammon.format.{ FEN, Forsyth }
import strategygames.backgammon.variant.Backgammon

class BackgammonMatchReplayTest extends BackgammonTest with ValidatedMatchers {

  // 5-point match, P1 to roll with a single checker on the 1-point (14 borne off); rolling
  // 1/2 and lifting wins the point. P2 has borne off 5, so it is a single win.
  private val matchFen      = FEN("6,5s,5s,4/11,1S[] - - w 14 5 - 5 0 0 - 99")
  // same, but P1 already has 4 match points, so winning this point wins the whole match
  private val matchPointFen = FEN("6,5s,5s,4/11,1S[] - - w 14 5 - 5 4 0 - 99")

  private def startedGame(fen: FEN): Game = {
    val g = Game(Some(Backgammon), Some(fen))
    g.copy(startedAtPly = g.plies, startedAtTurn = g.turnCount)
  }

  // roll 1/2, then lift the last checker (winning the point) with the given forced start player
  private def livePointEnd(fen: FEN, forcedStart: Option[Player]): Game = {
    val rolled = startedGame(fen).diceRoll(List(1, 2)).toOption.get._1
    rolled.applyLift(rolled.situation.lifts.head, forcedStart)
  }

  private def replayed(fen: FEN, live: Game): Game =
    Replay.gameWithUciWhileValid(live.actionStrs, fen, Backgammon)._2.reverse.head._1

  private def assertRoundTrip(fen: FEN, live: Game) = {
    val r = replayed(fen, live)
    Forsyth.>>(r) === Forsyth.>>(live)
    r.plies === live.plies
    r.turnCount === live.turnCount
    r.actionStrs === live.actionStrs
    r.situation.board.history.multiPointState === live.situation.board.history.multiPointState
  }

  "replaying a mid-match point end (Case B, P1 restarts)" should {
    "reproduce the identical final game from the recorded start player" in {
      assertRoundTrip(matchFen, livePointEnd(matchFen, Some(Player.P1)))
    }
  }

  "replaying a mid-match point end (Case A, P2 starts)" should {
    "reproduce the identical final game from the recorded start player" in {
      assertRoundTrip(matchFen, livePointEnd(matchFen, Some(Player.P2)))
    }
  }

  "replaying the same recorded game twice" should {
    "give identical results" in {
      val live = livePointEnd(matchFen, Some(Player.P1))
      val a    = replayed(matchFen, live)
      val b    = replayed(matchFen, live)
      Forsyth.>>(a) === Forsyth.>>(b)
      a.actionStrs === b.actionStrs
    }
  }

  "replaying a match-winning point (no endgame token)" should {
    "reproduce the identical final game" in {
      assertRoundTrip(matchPointFen, livePointEnd(matchPointFen, None))
    }
  }

}
