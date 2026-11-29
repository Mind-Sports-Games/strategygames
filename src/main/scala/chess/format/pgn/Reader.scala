package strategygames.chess
package format.pgn
import strategygames.{ ActionStrs, ByoyomiClock, Clock, Situation => StratSituation }

import strategygames.format.pgn.{ ParsedPgn, Sans, Tags }

import cats.data.Validated
import scalalib.extensions.*

object Reader {

  sealed trait Result {
    def valid: Validated[String, Replay]
  }

  object Result {
    case class Complete(replay: Replay)                    extends Result {
      def valid = Validated.valid(replay)
    }
    case class Incomplete(replay: Replay, failure: String) extends Result {
      def valid = Validated.invalid(failure)
    }
  }

  def full(pgn: String, tags: Tags = Tags.empty): Validated[String, Result] =
    fullWithSans(pgn, identity, tags)

  def replayResult(actionStrs: ActionStrs, tags: Tags): Validated[String, Result] =
    replayResultFromActionStrsUsingSan(actionStrs, identity, tags)

  def fullWithSans(pgn: String, op: Sans => Sans, tags: Tags = Tags.empty): Validated[String, Result] =
    foldWithSans(pgn, op, tags, ())(noStep) map (_._1)

  // as fullWithSans, folding step over each action read, with the game before and after it
  def foldWithSans[A](pgn: String, op: Sans => Sans, tags: Tags, zero: A)(
      step: (A, Game, Action, Game) => A
  ): Validated[String, (Result, A)] =
    Parser.full(cleanUserInput(pgn)) map { parsed =>
      foldReplay(makeGame(parsed.tags ++ tags), op(parsed.sans), zero)(step)
    }

  def fullWithSans(parsed: ParsedPgn, op: Sans => Sans): Result =
    makeReplay(makeGame(parsed.tags), op(parsed.sans))

  def replayResultFromActionStrsUsingSan(
      actionStrs: ActionStrs,
      op: Sans => Sans,
      tags: Tags
  ): Validated[String, Result] =
    // Its ok to flatten actionStrs as the game is built back up again from the Situation
    Parser.sans(actionStrs.flatten, tags.chessVariant | variant.Variant.default) map { sans =>
      makeReplay(makeGame(tags), op(sans))
    }

  // remove invisible byte order mark
  def cleanUserInput(str: String) = str.replace(s"\ufeff", "")

  private def makeReplay(game: Game, sans: Sans): Result =
    foldReplay(game, sans, ())(noStep)._1

  private val noStep: (Unit, Game, Action, Game) => Unit = (_, _, _, _) => ()

  private def foldReplay[A](game: Game, sans: Sans, zero: A)(
      step: (A, Game, Action, Game) => A
  ): (Result, A) =
    sans.value.foldLeft[(Result, A)]((Result.Complete(Replay(game)), zero)) {
      case ((Result.Complete(replay), acc), san) =>
        san(StratSituation.wrap(replay.state.situation))
          .map(_.toChess)
          .fold(
            err => (Result.Incomplete(replay, err), acc),
            action => {
              val next = replay addAction action
              (Result.Complete(next), step(acc, replay.state, action, next.state))
            }
          )
      case (incomplete, _)                       => incomplete
    }

  private def makeGame(tags: Tags) = {
    val g = Game(
      variantOption = tags.chessVariant,
      fen = tags.chessFen
    )
    g.copy(
      startedAtPly = g.plies,
      startedAtTurn = g.turnCount,
      clock = tags.clockConfig.flatMap {
        case fc: Clock.Config        => Some(Clock.apply(fc))
        case bc: ByoyomiClock.Config => Some(ByoyomiClock.apply(bc))
        case _                       => None
      }
    )
  }
}
