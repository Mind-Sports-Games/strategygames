package strategygames.togyzkumalak
package format.pgn
import strategygames.{ Action => StratAction, ActionStrs, ByoyomiClock, Clock, Situation => StratSituation }

import strategygames.format.pgn.{ ParsedPgn, Sans, Tags }

import strategygames.togyzkumalak.format.Uci

import cats.data.Validated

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

  def fullWithSans(pgn: String, op: Sans => Sans, tags: Tags = Tags.empty): Validated[String, Result] =
    Parser.full(cleanUserInput(pgn)) map { parsed =>
      makeReplay(makeGame(parsed.tags ++ tags), op(parsed.sans))
    }

  def fullWithSans(parsed: ParsedPgn, op: Sans => Sans): Result =
    makeReplay(makeGame(parsed.tags), op(parsed.sans))

  def replayResultFromActionStrs(
      actionStrs: ActionStrs,
      op: ActionStrs => ActionStrs,
      tags: Tags
  ): Validated[String, Result] =
    Validated.valid(makeReplayWithActionStrs(makeGame(tags), op(actionStrs)))

  // remove invisible byte order mark
  def cleanUserInput(str: String) = str.replace(s"\ufeff", "")

  private def makeReplay(game: Game, sans: Sans): Result =
    sans.value.foldLeft[Result](Result.Complete(Replay(game))) {
      case (Result.Complete(replay), san) =>
        san(StratSituation.wrap(replay.state.situation)).fold(
          err => Result.Incomplete(replay, err),
          action => Result.Complete(replay addAction StratAction.toTogyzkumalak(action))
        )
      case (r: Result.Incomplete, _)      => r
    }

  private def makeReplayWithActionStrs(game: Game, actionStrs: ActionStrs): Result =
    actionStrs.flatten.foldLeft[Result](Result.Complete(Replay(game))) {
      case (Result.Complete(replay), actionStr) =>
        actionStr match {
          case Uci.Move.moveR(orig, dest, _) => {
            (Pos.fromKey(orig), Pos.fromKey(dest)) match {
              case (Some(orig), Some(dest)) =>
                Result.Complete(
                  replay.addAction(
                    Replay.replayMove(
                      replay.state,
                      orig,
                      dest
                    )
                  )
                )
              case _                        =>
                Result.Incomplete(replay, s"Error making replay with move: ${actionStr}")
            }
          }
          case Uci.Lift.liftR(pos)           =>
            Pos.fromKey(pos) match {
              case Some(pos) => Result.Complete(replay.addAction(Replay.replayLift(replay.state, pos)))
              case _         => Result.Incomplete(replay, s"Error making replay with lift: ${actionStr}")
            }
          case _                             =>
            Result.Incomplete(replay, s"Error making replay with uci action: ${actionStr}")
        }
      case (r: Result.Incomplete, _)            => r
    }

  private def makeGame(tags: Tags) = {
    val g = Game(
      variantOption = tags.togyzkumalakVariant,
      fen = tags.togyzkumalakFen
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
