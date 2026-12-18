package strategygames.backgammon

import org.specs2.matcher.ValidatedMatchers

import strategygames.backgammon.format.FEN
import strategygames.backgammon.variant.Backgammon

class BackgammonReplayTest extends BackgammonTest with ValidatedMatchers {

  "Backgammon replay" should {
    "match play through of game" in {
      // A legacy game: this record opens with "endturn", the pre-PLA-775 way of recording that P2
      // starts. EndTurn isn't allowed in Transition, so it starts from the legacy Playing P1-start
      // position, the one plan A.9 says old games will need. The new-style P2 start (P2 wins the
      // roll-off) is tested in "Backgammon match replay" below.
      val vectorActionStrs = Vector(
        Vector("endturn"),
        Vector("3/1", "e2h2", "g2h2", "endturn"),
        Vector("5/3", "e1j1", "l2i2", "endturn"),
        Vector("4/4", "e2i2", "e2i2", "a1d2", "a1d2", "endturn"),
        Vector("3/1", "s@j2", "g1h1", "endturn"),
        Vector("1/6", "g2h2", "l1f1", "endturn"),
        Vector("5/5", "g1l1", "j2e2", "a2e1", "a2e1", "endturn"),
        Vector("1/2", "s@l1", "l1j1", "endturn"),
        Vector("6/5", "endturn"),
        Vector("5/1", "f1a1", "j1i1", "endturn"),
        Vector("5/3", "s@j2", "endturn"),
        Vector("2/4", "a1b2", "b2f2", "endturn"),
        Vector("1/3", "s@j2", "e1f1", "endturn"),
        Vector("3/1", "i1f1", "d2e2", "endturn"),
        Vector("1/3", "s@j2", "s@l2", "endturn"),
        Vector("5/4", "f2k2", "g2k2", "endturn"),
        Vector("2/5", "l2j2", "e1j1", "endturn"),
        Vector("4/1", "e2i2", "d2e2", "endturn"),
        Vector("6/6", "j2d2", "j2d2", "j2d2", "d2c1", "endturn"),
        Vector("1/3", "f1c1", "c1b1", "endturn"),
        Vector("6/6", "endturn"),
        Vector("5/2", "a1e2", "a1b2", "endturn"),
        Vector("4/2", "endturn"),
        Vector("2/5", "h2j2", "e2j2", "endturn"),
        Vector("1/5", "s@l2", "endturn"),
        Vector("6/4", "b2h2", "b1c2", "endturn"),
        Vector("2/6", "endturn"),
        Vector("3/6", "a1c2", "e2k2", "endturn"),
        Vector("6/3", "endturn"),
        Vector("5/6", "c2h2", "c2i2", "endturn"),
        Vector("4/3", "endturn"),
        Vector("6/4", "^g2", "g2k2", "endturn"),
        Vector("3/5", "endturn"),
        Vector("3/1", "h2k2", "i2j2", "endturn"),
        Vector("4/5", "endturn"),
        Vector("1/4", "^i2", "h2i2", "endturn"),
        Vector("2/4", "endturn"),
        Vector("5/6", "^h2", "^h2", "endturn"),
        Vector("6/4", "s@g2", "l2h2", "endturn"),
        Vector("4/5", "^i2", "^i2", "endturn"),
        Vector("5/3", "e1j1", "l2i2", "endturn"),
        Vector("4/2", "s@i1", "j2l2", "endturn"),
        Vector("6/4", "e1i1", "h2b2", "endturn"),
        Vector("6/6", "endturn"),
        Vector("1/1", "g1h1", "h1i1", "a2a1", "a2a1", "endturn"),
        Vector("5/3", "s@h1", "h1e1", "endturn"),
        Vector("6/2", "s@g2", "d2b2", "endturn"),
        Vector("1/6", "e1d1", "d1c2", "endturn"),
        Vector("2/2", "g2e2", "e2c2", "a1c1", "a1c1", "endturn"),
        Vector("2/6", "s@k1", "k1e1", "endturn"),
        Vector("1/5", "a2e1", "g2f2", "endturn"),
        Vector("4/6", "endturn"),
        Vector("1/4", "b2a2", "b2c1", "endturn"),
        Vector("1/1", "s@l1", "k2l2", "l1k1", "k2l2", "endturn"),
        Vector("1/6", "e1k1", "c1d1", "endturn"),
        Vector("6/4", "endturn"),
        Vector("6/4", "a2f1", "f1j1", "endturn"),
        Vector("1/5", "s@h1", "k2l2", "endturn"),
        Vector("3/5", "c1h1", "h1k1", "endturn"),
        Vector("4/6", "endturn"),
        Vector("4/4", "c2b1", "d2a1", "f2b2", "b2c1", "endturn"),
        Vector("3/6", "endturn"),
        Vector("5/4", "c1h1", "d1h1", "endturn"),
        Vector("5/1", "s@l1", "endturn"),
        Vector("2/1", "a1c1", "i2h2", "endturn"),
        Vector("5/5", "endturn"),
        Vector("2/5", "h2f2", "b1g1", "endturn"),
        Vector("2/6", "l1f1", "f1d1", "endturn"),
        Vector("1/1", "c1d1", "c1d1", "f2e2", "e2d2", "endturn"),
        Vector("5/1", "s@l1", "endturn"),
        Vector("1/1", "d1e1", "d1e1", "e1f1", "e1f1", "endturn"),
        Vector("3/3", "endturn"),
        Vector("1/4", "d2c2", "c2b1", "endturn"),
        Vector("4/5", "endturn"),
        Vector("2/4", "b1d1", "d1h1", "endturn"),
        Vector("2/4", "j2l2", "endturn"),
        Vector("2/3", "f1h1", "f1i1", "endturn"),
        Vector("1/4", "j2k2", "endturn"),
        Vector("6/3", "^g1", "^j1", "endturn"),
        Vector("4/3", "endturn"),
        Vector("1/6", "g1h1", "^g1", "endturn"),
        Vector("3/4", "endturn"),
        Vector("6/3", "^h1", "i1l1", "endturn"),
        Vector("4/2", "endturn"),
        Vector("1/5", "^l1", "^h1", "endturn"),
        Vector("6/2", "s@g1", "g1e1", "endturn"),
        Vector("6/1", "^h1", "k1l1", "endturn"),
        Vector("2/3", "e1c1", "c1a2", "endturn"),
        Vector("1/4", "^l1", "^i1", "endturn"),
        Vector("1/5", "a2b2", "b2g2", "endturn"),
        Vector("5/6", "^h1", "^h1", "endturn"),
        Vector("3/6", "^g2", "^k2", "endturn"),
        Vector("1/4", "k1l1", "^i1", "endturn"),
        Vector("6/3", "^k2", "^k2", "endturn"),
        Vector("4/1", "^j1", "^l1", "endturn"),
        Vector("3/6", "^l2", "^l2", "endturn"),
        Vector("3/1", "^j1")
      )
      val legacyFen        = FEN(Backgammon.initialFen.value.replace(" F ", " - "))
      playActionStrs(
        vectorActionStrs.flatten[String].toList,
        Some(Game(Some(Backgammon), Some(legacyFen)))
      ).toOption must beSome.like { case g: Game =>
        val replay = Replay
          .gameWithUciWhileValid(
            vectorActionStrs,
            legacyFen,
            Backgammon
          )
          ._2
          .reverse
          .head
          ._1
        g.plies === replay.plies
        g.turnCount === replay.turnCount
        g.startedAtPly === replay.startedAtPly
        g.startedAtTurn === replay.startedAtTurn
        // replay actionStrs muddles up lift dice when it is irrelevant
        // g.actionStrs === replay.actionStrs
        g.situation.board.pieces === replay.situation.board.pieces
        // g.situation.board.history.lastTurn === replay.situation.board.history.lastTurn
        g.situation.board.history.currentTurn === replay.situation.board.history.currentTurn
        g.situation.board.history.score === replay.situation.board.history.score
        g.situation.board.variant === replay.situation.board.variant
        g.situation.board.pocketData === replay.situation.board.pocketData
        g.situation.board.unusedDice === replay.situation.board.unusedDice
      }
    }

  }

  // A match replayed from its record reproduces the live game: the endgame token isn't applied,
  // but keeps its place and its ply, and the empty turn a roll-off records is rebuilt.
  "Backgammon match replay" should {

    // Replay's convention for a game from a FEN: anchored at the FEN's counters.
    def startFrom(fen: FEN): Game = {
      val g = Game(Some(Backgammon), Some(fen))
      g.copy(startedAtPly = g.plies, startedAtTurn = g.turnCount)
    }

    def play(g: Game, actions: List[String]): Game = forceValidGameToGame(playActionStrs(actions, Some(g)))

    // the last replayed game (Replay.apply's state is the first one, so it isn't used here)
    def replayed(g: Game, fen: FEN): Game = {
      val (_, games, error) = Replay.gameWithUciWhileValid(g.actionStrs, fen, Backgammon)
      error === None
      games.last._1
    }

    def sameGame(live: Game, replay: Game) = {
      replay.actionStrs === live.actionStrs
      replay.plies === live.plies
      replay.turnCount === live.turnCount
      replay.startedAtPly === live.startedAtPly
      replay.startedAtTurn === live.startedAtTurn
      replay.situation.player === live.situation.player
      replay.situation.phase === live.situation.phase
      replay.situation.board.pieces === live.situation.board.pieces
      replay.situation.board.pocketData === live.situation.board.pocketData
      replay.situation.board.unusedDice === live.situation.board.unusedDice
      replay.situation.board.cubeData === live.situation.board.cubeData
      replay.situation.board.history.currentTurn === live.situation.board.history.currentTurn
      replay.situation.board.history.lastTurn === live.situation.board.history.lastTurn
      replay.situation.board.history.score === live.situation.board.history.score
      replay.situation.board.history.multiPointState === live.situation.board.history.multiPointState
      replay.situation.board.history.halfMoveClock === live.situation.board.history.halfMoveClock
      replay.situation.board.history.positionHashes.toList ===
        live.situation.board.history.positionHashes.toList
    }

    // A new 5-point match: P2 wins point 1's roll-off (a new-style P2 start), P1 offers the cube
    // and P2 drops it, then P2 also wins point 2's roll-off, so P1's turn is skipped.
    val matchFen = Backgammon.fenFromSetupConfig(5)
    val live     = play(
      startFrom(matchFen),
      List("5/1", "l1k1", "e2j2", "endturn", "cubeo", "cuben", "6/2", "a1f2")
    )

    "record a P2 start, a cube drop and a skipped turn" in {
      live.actionStrs === Vector(
        Vector("5/1", "l1k1", "e2j2", "endturn"),
        Vector("cubeo"),
        Vector("cuben", "endgame:cubedrop"),
        Vector(),
        Vector("6/2", "a1f2")
      )
      (live.plies, live.turnCount, live.startedAtPly, live.startedAtTurn) === ((9, 5, 0, 1))
    }
    "replay to the same game from the initial position" in {
      sameGame(live, replayed(live, matchFen))
    }

    // P1 bears off their last checker mid-match; P1 then wins the roll-off into the Crawford
    // point, so P2's turn is skipped.
    val nearWinFen = FEN("6,5s,5s,4/11,1S[] - - w 14 5 - 5 3 0 - 99")
    val liveLift   = play(startFrom(nearWinFen), List("1/2", "^l1", "3/4", "l2i2"))

    "record the lift's token and a skipped turn" in {
      liveLift.actionStrs === Vector(
        Vector("1/2", "^l1", "endgame:single"),
        Vector(),
        Vector("3/4", "l2i2")
      )
      liveLift.situation.board.history.multiPointState.map(_.isCrawford) === Some(true)
    }
    "replay to the same game from a mid-match position" in {
      sameGame(liveLift, replayed(liveLift, nearWinFen))
    }
    "replay through Uci, skipping the token" in {
      val strs: List[String]     = liveLift.actionStrs.flatten[String].toList
      val ucis: List[format.Uci] = strs.flatMap(s => format.Uci(s))
      ucis.size === strs.size
      Replay(ucis, Some(nearWinFen), Backgammon).toOption.map(_.state.actionStrs) === Some(
        liveLift.actionStrs
      )
      Replay
        .gameFromUciStrings(strs, Some(nearWinFen), Backgammon)
        .toOption
        .map(_.actionStrs) === Some(liveLift.actionStrs)
    }
    "replay a cube drop through Uci" in {
      val strs: List[String]     = live.actionStrs.flatten[String].toList
      val ucis: List[format.Uci] = strs.flatMap(s => format.Uci(s))
      ucis.size === strs.size
      val replay                 = Replay(ucis, Some(matchFen), Backgammon).toOption.map(_.state)
      replay.map(_.actionStrs) === Some(live.actionStrs)
      replay.map(_.situation.player) === Some(live.situation.player)
      replay.map(_.situation.board.history.multiPointState) === Some(
        live.situation.board.history.multiPointState
      )
    }
  }

  // The pending legacy record without its leading "endturn" is a new-style game: its first roll,
  // 3/1, is a roll-off P2 wins. It has drops and captures for both players.
  private val p2WinsRollOffRecord: List[String] = Vector(
    Vector("3/1", "e2h2", "g2h2", "endturn"),
    Vector("5/3", "e1j1", "l2i2", "endturn"),
    Vector("4/4", "e2i2", "e2i2", "a1d2", "a1d2", "endturn"),
    Vector("3/1", "s@j2", "g1h1", "endturn"),
    Vector("1/6", "g2h2", "l1f1", "endturn"),
    Vector("5/5", "g1l1", "j2e2", "a2e1", "a2e1", "endturn"),
    Vector("1/2", "s@l1", "l1j1", "endturn"),
    Vector("6/5", "endturn"),
    Vector("5/1", "f1a1", "j1i1", "endturn"),
    Vector("5/3", "s@j2", "endturn"),
    Vector("2/4", "a1b2", "b2f2", "endturn"),
    Vector("1/3", "s@j2", "e1f1", "endturn"),
    Vector("3/1", "i1f1", "d2e2", "endturn"),
    Vector("1/3", "s@j2", "s@l2", "endturn"),
    Vector("5/4", "f2k2", "g2k2", "endturn"),
    Vector("2/5", "l2j2", "e1j1", "endturn"),
    Vector("4/1", "e2i2", "d2e2", "endturn"),
    Vector("6/6", "j2d2", "j2d2", "j2d2", "d2c1", "endturn"),
    Vector("1/3", "f1c1", "c1b1", "endturn"),
    Vector("6/6", "endturn"),
    Vector("5/2", "a1e2", "a1b2", "endturn"),
    Vector("4/2", "endturn"),
    Vector("2/5", "h2j2", "e2j2", "endturn"),
    Vector("1/5", "s@l2", "endturn"),
    Vector("6/4", "b2h2", "b1c2", "endturn"),
    Vector("2/6", "endturn"),
    Vector("3/6", "a1c2", "e2k2", "endturn"),
    Vector("6/3", "endturn"),
    Vector("5/6", "c2h2", "c2i2", "endturn"),
    Vector("4/3", "endturn"),
    Vector("6/4", "^g2", "g2k2", "endturn"),
    Vector("3/5", "endturn"),
    Vector("3/1", "h2k2", "i2j2", "endturn"),
    Vector("4/5", "endturn"),
    Vector("1/4", "^i2", "h2i2", "endturn"),
    Vector("2/4", "endturn"),
    Vector("5/6", "^h2", "^h2", "endturn"),
    Vector("6/4", "s@g2", "l2h2", "endturn"),
    Vector("4/5", "^i2", "^i2", "endturn"),
    Vector("5/3", "e1j1", "l2i2", "endturn"),
    Vector("4/2", "s@i1", "j2l2", "endturn"),
    Vector("6/4", "e1i1", "h2b2", "endturn"),
    Vector("6/6", "endturn"),
    Vector("1/1", "g1h1", "h1i1", "a2a1", "a2a1", "endturn"),
    Vector("5/3", "s@h1", "h1e1", "endturn"),
    Vector("6/2", "s@g2", "d2b2", "endturn"),
    Vector("1/6", "e1d1", "d1c2", "endturn"),
    Vector("2/2", "g2e2", "e2c2", "a1c1", "a1c1", "endturn"),
    Vector("2/6", "s@k1", "k1e1", "endturn"),
    Vector("1/5", "a2e1", "g2f2", "endturn"),
    Vector("4/6", "endturn"),
    Vector("1/4", "b2a2", "b2c1", "endturn"),
    Vector("1/1", "s@l1", "k2l2", "l1k1", "k2l2", "endturn"),
    Vector("1/6", "e1k1", "c1d1", "endturn"),
    Vector("6/4", "endturn"),
    Vector("6/4", "a2f1", "f1j1", "endturn"),
    Vector("1/5", "s@h1", "k2l2", "endturn"),
    Vector("3/5", "c1h1", "h1k1", "endturn"),
    Vector("4/6", "endturn"),
    Vector("4/4", "c2b1", "d2a1", "f2b2", "b2c1", "endturn"),
    Vector("3/6", "endturn"),
    Vector("5/4", "c1h1", "d1h1", "endturn"),
    Vector("5/1", "s@l1", "endturn"),
    Vector("2/1", "a1c1", "i2h2", "endturn"),
    Vector("5/5", "endturn"),
    Vector("2/5", "h2f2", "b1g1", "endturn"),
    Vector("2/6", "l1f1", "f1d1", "endturn"),
    Vector("1/1", "c1d1", "c1d1", "f2e2", "e2d2", "endturn"),
    Vector("5/1", "s@l1", "endturn"),
    Vector("1/1", "d1e1", "d1e1", "e1f1", "e1f1", "endturn"),
    Vector("3/3", "endturn"),
    Vector("1/4", "d2c2", "c2b1", "endturn"),
    Vector("4/5", "endturn"),
    Vector("2/4", "b1d1", "d1h1", "endturn"),
    Vector("2/4", "j2l2", "endturn"),
    Vector("2/3", "f1h1", "f1i1", "endturn"),
    Vector("1/4", "j2k2", "endturn"),
    Vector("6/3", "^g1", "^j1", "endturn"),
    Vector("4/3", "endturn"),
    Vector("1/6", "g1h1", "^g1", "endturn"),
    Vector("3/4", "endturn"),
    Vector("6/3", "^h1", "i1l1", "endturn"),
    Vector("4/2", "endturn"),
    Vector("1/5", "^l1", "^h1", "endturn"),
    Vector("6/2", "s@g1", "g1e1", "endturn"),
    Vector("6/1", "^h1", "k1l1", "endturn"),
    Vector("2/3", "e1c1", "c1a2", "endturn"),
    Vector("1/4", "^l1", "^i1", "endturn"),
    Vector("1/5", "a2b2", "b2g2", "endturn"),
    Vector("5/6", "^h1", "^h1", "endturn"),
    Vector("3/6", "^g2", "^k2", "endturn"),
    Vector("1/4", "k1l1", "^i1", "endturn"),
    Vector("6/3", "^k2", "^k2", "endturn"),
    Vector("4/1", "^j1", "^l1", "endturn"),
    Vector("3/6", "^l2", "^l2", "endturn"),
    Vector("3/1", "^j1")
  ).flatten[String].toList

  private def startFrom(fen: FEN): Game = {
    val g = Game(Some(Backgammon), Some(fen))
    g.copy(startedAtPly = g.plies, startedAtTurn = g.turnCount)
  }

  private def playFrom(g: Game, actions: List[String]): Game = {
    // stop at the first action that isn't valid, e.g. once the point (and match) has ended
    actions.foldLeft(g) { (game, a) =>
      format.Uci(a).flatMap(u => game.apply(u).toOption.map(_._1)).getOrElse(game)
    }
  }

  // P1 lifts their last checker mid-match, so the point ends; P2 wins the roll-off and plays on.
  private val nearWinFen   = FEN("6,5s,5s,4/11,1S[] - - w 14 5 - 5 0 0 - 99")
  private val acrossAPoint = playFrom(startFrom(nearWinFen), List("1/2", "^l1") ++ p2WinsRollOffRecord)
  private val matchFen     = Backgammon.fenFromSetupConfig(5)
  private val fromPoint1   = playFrom(startFrom(matchFen), p2WinsRollOffRecord)

  "the test games" should {
    "cross a point boundary, then have drops and captures" in {
      acrossAPoint.actionStrs.head === Vector("1/2", "^l1", "endgame:single")
      acrossAPoint.actionStrs(1).head === "3/1"
      val after: Vector[String] = acrossAPoint.actionStrs.drop(1).flatten[String]
      after.exists(_.contains("@")) === true
      after.exists(a => a.endsWith("x") && !a.contains("@")) === true
      fromPoint1.actionStrs.head.head === "3/1"
      fromPoint1.startedAtTurn === 1
    }
  }

  "Reader.replayResultFromActionStrs (used for takebacks)" should {
    def readerState(g: Game, fen: FEN, op: strategygames.ActionStrs => strategygames.ActionStrs) =
      format.pgn.Reader
        .replayResultFromActionStrs(
          g.actionStrs,
          op,
          strategygames.format.pgn.Tags(List(strategygames.format.pgn.Tag(_.FEN, fen.value)))
        )
        .toOption
        .flatMap(_.valid.toOption)
        .map(_.state)

    "replay a match with a cube drop and a skipped turn" in {
      val live = forceValidGameToGame(
        playActionStrs(
          List("5/1", "l1k1", "e2j2", "endturn", "cubeo", "cuben", "6/2", "a1f2"),
          Some(startFrom(matchFen))
        )
      )
      readerState(live, matchFen, identity).map(_.actionStrs) === Some(live.actionStrs)
      readerState(live, matchFen, identity).map(_.situation.board.pieces) === Some(
        live.situation.board.pieces
      )
    }
    "replay a match across a lift" in {
      val replayed = readerState(acrossAPoint, nearWinFen, identity)
      replayed.map(_.actionStrs) === Some(acrossAPoint.actionStrs)
      replayed.map(_.plies) === Some(acrossAPoint.plies)
      replayed.map(_.situation.board.pieces) === Some(acrossAPoint.situation.board.pieces)
    }
    "take back the roll-off after a point boundary" in {
      val atRollOff = playFrom(startFrom(nearWinFen), List("1/2", "^l1", "3/1"))
      val replayed  = readerState(atRollOff, nearWinFen, a => a.dropRight(1) :+ Vector())
      replayed.map(_.situation.phase) === Some(strategygames.Phase.Transition)
      replayed.map(_.actionStrs) === Some(Vector(Vector("1/2", "^l1", "endgame:single")))
    }
  }

  "GameToUciStrings for a match" should {
    // the fast path re-derives the capture marks, so give it the record without them
    def withoutCaptureMarks(g: Game) =
      g.actionStrs.map(_.map(a => if (a.endsWith("x")) a.dropRight(1) else a))
    def joined(g: Game)              = g.actionStrs.map(_.mkString(",")).mkString(" ")

    "mark captures against the reset board after a point boundary" in {
      format.GameToUciStrings(withoutCaptureMarks(acrossAPoint), Some(nearWinFen), Backgammon).toOption ===
        Some(joined(acrossAPoint))
    }
    "follow point 1's roll-off when P2 wins it" in {
      format.GameToUciStrings(withoutCaptureMarks(fromPoint1), Some(matchFen), Backgammon).toOption ===
        Some(joined(fromPoint1))
    }
  }
}
