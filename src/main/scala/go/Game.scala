package strategygames.go
import strategygames.{ Player, VActionStrs }

import scala.annotation.nowarn
import cats.data.Validated
import scalalib.extensions.*

import strategygames.go.format.{ FEN, Uci }

case class Game(
    situation: Situation,
    actionStrs: VActionStrs = Vector(),
    plies: Int = 0,
    turnCount: Int = 0,
    startedAtPly: Int = 0,
    startedAtTurn: Int = 0
) {
  def apply(drop: Drop): Game = {
    val newSituation = drop.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(drop.toUci.uci)
    )
  }

  def apply(pass: Pass): Game = {
    val newSituation = pass.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(pass.toUci.uci)
    )
  }

  def apply(ss: SelectSquares): Game = {
    val newSituation = ss.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(ss.toUci.uci)
    )
  }

  def drop(
      role: Role,
      pos: Pos
  ): Validated[String, (Game, Drop)] =
    situation.drop(role, pos) map { drop =>
      applyDrop(drop) -> drop
    }

  def applyDrop(drop: Drop): Game = apply(drop)

  def pass(): Validated[String, (Game, Pass)] =
    situation.pass() map { pass =>
      applyPass(pass) -> pass
    }

  def applyPass(pass: Pass): Game = apply(pass)

  def selectSquares(
      squares: List[Pos]
  ): Validated[String, (Game, SelectSquares)] =
    situation.selectSquares(squares) map { ss =>
      applySelectSquares(ss) -> ss
    }

  def applySelectSquares(ss: SelectSquares): Game = apply(ss)

  def apply(uci: Uci.Drop): Validated[String, (Game, Drop)]                   = drop(uci.role, uci.pos)
  def apply(@nowarn uci: Uci.Pass): Validated[String, (Game, Pass)]           = pass()
  def apply(uci: Uci.SelectSquares): Validated[String, (Game, SelectSquares)] = selectSquares(uci.squares)
  def apply(uci: Uci): Validated[String, (Game, Action)]                      = (uci match {
    case u: Uci.Drop          => apply(u)
    case u: Uci.Pass          => apply(u)
    case u: Uci.SelectSquares => apply(u)
  }) map { case (g, a) => g -> a }

  private def applyActionStr(actionStr: String): VActionStrs = {
    if (hasJustSwitchedTurns || actionStrs.size == 0)
      actionStrs :+ Vector(actionStr)
    else
      actionStrs.updated(actionStrs.size - 1, actionStrs(actionStrs.size - 1) :+ actionStr)
  }

  def hasJustSwitchedTurns: Boolean =
    player == Player.fromTurnCount(actionStrs.size + startedAtTurn)

  def player = situation.player

  def board = situation.board

  def halfMoveClock: Int = board.history.halfMoveClock

  // Aka Fullmove number (in Forsyth-Edwards Notation):
  // The number of the completed turns by each player ('full move')
  // It starts at 1, and is incremented after P2's move (turn)
  def fullTurnCount: Int = 1 + turnCount / 2

  def withTurnsAndPlies(p: Int, t: Int) = copy(plies = p, turnCount = t)
}

object Game {
  def apply(variant: strategygames.go.variant.Variant): Game =
    new Game(Situation(Board init variant, P1))

  def apply(variantOption: Option[strategygames.go.variant.Variant], fen: Option[FEN]): Game = {
    val variant = variantOption | strategygames.go.variant.Variant.default
    val g       = apply(variant)
    fen
      .flatMap {
        format.Forsyth.<<<@(variant, _)
      }
      .fold(g) { parsed =>
        g.copy(
          situation = Situation(
            board = parsed.situation.board withVariant g.board.variant withPocketData {
              parsed.situation.board.pocketData orElse g.board.pocketData
            },
            player = parsed.situation.player
          ),
          plies = parsed.plies,
          turnCount = parsed.turnCount
        )
      }
  }
}
