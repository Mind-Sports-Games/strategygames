package strategygames.backgammon
import strategygames.{ ClockBase, MoveMetrics, Player, VActionStrs }

import cats.data.Validated

import scala.annotation.nowarn
import scala.util.Random
import scalalib.extensions.*

import strategygames.backgammon.format.{ FEN, Uci }
import strategygames.backgammon.variant.Variant

case class Game(
    situation: Situation,
    actionStrs: VActionStrs = Vector(),
    clock: Option[ClockBase] = None,
    plies: Int = 0,
    turnCount: Int = 0,
    startedAtPly: Int = 0,
    startedAtTurn: Int = 0
) {

  def apply(
      orig: Pos,
      dest: Pos,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Move)] =
    situation.move(orig, dest).map(_ withMetrics metrics) map { move =>
      apply(move) -> move
    }

  def apply(move: Move): Game = {
    val newSituation = move.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(move.toUci.uci),
      clock = applyClock(move.metrics, newSituation.status.isEmpty, switchPlayer)
    )
  }

  def drop(
      role: Role,
      pos: Pos,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Drop)] =
    situation.drop(role, pos).map(_ withMetrics metrics) map { drop =>
      applyDrop(drop) -> drop
    }

  def applyDrop(drop: Drop): Game = {
    val newSituation = drop.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(drop.toUci.uci),
      clock = applyClock(drop.metrics, newSituation.status.isEmpty, switchPlayer)
    )
  }

  def lift(
      pos: Pos,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Lift)] =
    situation.lift(pos).map(_ withMetrics metrics) map { lift =>
      applyLift(lift) -> lift
    }

  def applyLift(lift: Lift, forcedStartPlayer: Option[Player] = None): Game =
    applyPointEndingAction(lift.toUci.uci, lift.situationAfter, lift.metrics, forcedStartPlayer)

  def diceRoll(
      dice: List[Int],
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, DiceRoll)] =
    situation.diceRoll(dice).map(_ withMetrics metrics) map { dr =>
      applyDiceRoll(dr) -> dr
    }

  def applyDiceRoll(dr: DiceRoll): Game = {
    val newSituation = dr.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(dr.toUci.uci),
      clock = applyClock(dr.metrics, newSituation.status.isEmpty, switchPlayer)
    )
  }

  def undo(
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Undo)] =
    situation.undo.map(_ withMetrics metrics) map { undo =>
      applyUndo(undo) -> undo
    }

  def applyUndo(undo: Undo): Game = {
    val newSituation = undo.situationAfter

    copy(
      situation = newSituation,
      plies = plies - 1,
      actionStrs = actionStrs
        .updated(actionStrs.size - 1, actionStrs(actionStrs.size - 1).dropRight(1)),
      // TODO check this is correct way to handle the clock for undos - check how takeback does it
      clock = applyClock(undo.metrics, newSituation.status.isEmpty, false)
    )
  }

  def endTurn(
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, EndTurn)] =
    situation.endTurn.map(_ withMetrics metrics) map { endTurn =>
      applyEndTurn(endTurn) -> endTurn
    }

  def applyEndTurn(endTurn: EndTurn): Game = {
    val newSituation = endTurn.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(endTurn.toUci.uci),
      clock = applyClock(endTurn.metrics, newSituation.status.isEmpty, switchPlayer)
    )
  }

  def cubeAction(
      interaction: CubeInteraction,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, CubeAction)] =
    situation.cubeAction(interaction).map(_ withMetrics metrics) map { ca =>
      applyCubeAction(ca) -> ca
    }

  def applyCubeAction(ca: CubeAction, forcedStartPlayer: Option[Player] = None): Game =
    applyPointEndingAction(ca.toUci.uci, ca.situationAfter, ca.metrics, forcedStartPlayer)

  // Shared by the two actions that can end a point (Lift, cube drop). After the raw action
  // situation is computed, maybeTransitionMatch decides whether a point (and possibly the
  // match) has ended: it either leaves the situation as-is (no transition), leaves it with
  // updated match points (match over), or resets the board for the next point and returns an
  // "endgame:*" token. Non-point-ending versions of these actions (mid-turn lift, cube
  // offer/accept) get no token and reduce to the ordinary single-action bookkeeping.
  private def applyPointEndingAction(
      uci: String,
      rawSituation: Situation,
      metrics: MoveMetrics,
      forcedStartPlayer: Option[Player]
  ): Game = {
    val (finalSituation, matchToken) =
      situation.board.variant.maybeTransitionMatch(rawSituation, forcedStartPlayer)
    val actionSwitchPlayer           = situation.player != rawSituation.player
    val clockSwitchPlayer            = situation.player != finalSituation.player
    // A point ended (token) and the same player who just acted also starts the next point.
    val samePlayerStartsNext         = matchToken.isDefined && !clockSwitchPlayer

    val baseActionStrs  = applyActionStr(uci)
    // The endgame token joins the turn that just ended (the final action's outer entry).
    val withToken       = matchToken.fold(baseActionStrs) { token =>
      baseActionStrs.updated(baseActionStrs.size - 1, baseActionStrs(baseActionStrs.size - 1) :+ token)
    }
    // When the same player starts the next point, force a fresh (empty) turn entry — the next
    // dice roll would otherwise be appended to the just-ended turn since the player is unchanged.
    val finalActionStrs = if (samePlayerStartsNext) withToken :+ Vector() else withToken

    copy(
      situation = finalSituation,
      plies = plies + 1 + matchToken.fold(0)(_ => 1),
      turnCount = turnCount +
        (if (actionSwitchPlayer) 1 else 0) +
        (if (samePlayerStartsNext) 1 else 0),
      actionStrs = finalActionStrs,
      clock = applyClock(
        metrics,
        finalSituation.status.isEmpty,
        switchClock = clockSwitchPlayer || samePlayerStartsNext,
        restartSamePlayer = samePlayerStartsNext
      )
    )
  }

  def randomizeDiceRoll: Option[DiceRoll] =
    Random.shuffle(situation.board.variant.validDiceRolls(situation)).headOption

  def randomizeAndApplyDiceRoll(
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, DiceRoll)] =
    randomizeDiceRoll.map(_ withMetrics metrics).map(dr => (applyDiceRoll(dr), dr)) match {
      case Some(gdr) => Validated.valid(gdr)
      case None      => Validated.invalid(s"$situation cannot randomize a dice roll")
    }

  def apply(uci: Uci.Move): Validated[String, (Game, Move)]               = apply(uci.orig, uci.dest)
  def apply(uci: Uci.Drop): Validated[String, (Game, Drop)]               = drop(uci.role, uci.pos)
  def apply(uci: Uci.Lift): Validated[String, (Game, Lift)]               = lift(uci.pos)
  def apply(uci: Uci.DiceRoll): Validated[String, (Game, DiceRoll)]       = diceRoll(uci.dice)
  def apply(@nowarn uci: Uci.Undo): Validated[String, (Game, Undo)]       = undo()
  def apply(@nowarn uci: Uci.EndTurn): Validated[String, (Game, EndTurn)] = endTurn()
  def apply(uci: Uci.CubeAction): Validated[String, (Game, CubeAction)]   = cubeAction(uci.interaction)
  def apply(uci: Uci): Validated[String, (Game, Action)]                  = (uci match {
    case u: Uci.Move       => apply(u)
    case u: Uci.Drop       => apply(u)
    case u: Uci.Lift       => apply(u)
    case u: Uci.DiceRoll   => apply(u)
    case u: Uci.Undo       => apply(u)
    case u: Uci.EndTurn    => apply(u)
    case u: Uci.CubeAction => apply(u)
    case u                 => sys.error(s"Cannot apply uci $u")
  }) map { case (g, a) => g -> a }

  private def applyClock(
      metrics: MoveMetrics,
      gameActive: Boolean,
      switchClock: Boolean,
      restartSamePlayer: Boolean = false
  ) =
    clock.map { c =>
      {
        val stepped = c.step(metrics, gameActive, switchClock)
        // restartSamePlayer: a point ended and the SAME player starts the next point. The
        // step above ended their turn (crediting them their one turn-boundary grace) and
        // switched to the opponent; switch back so that player is on move for the new point,
        // WITHOUT crediting the skipped opponent (switch flips the player without grace).
        val newC    = if (restartSamePlayer) stepped.switch(true) else stepped
        if (turnCount - startedAtTurn == 1 && switchClock) newC.start else newC
      }
    }

  private def applyActionStr(actionStr: String): VActionStrs =
    if (hasJustSwitchedTurns || actionStrs.size == 0)
      actionStrs :+ Vector(actionStr)
    else
      actionStrs.updated(actionStrs.size - 1, actionStrs(actionStrs.size - 1) :+ actionStr)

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

  def makeGame(variant: Variant, startPlayer: Player): Game =
    new Game(
      situation = Situation(Board init variant, startPlayer),
      plies = startPlayer.fold(0, 1),
      turnCount = startPlayer.fold(0, 1),
      startedAtPly = startPlayer.fold(0, 1),
      startedAtTurn = startPlayer.fold(0, 1)
    )

  def makeGame(variant: Variant, startPlayer: Option[Player] = None): Game =
    makeGame(variant, startPlayer.getOrElse(scala.util.Random.shuffle(Player.all).head))

  def apply(variant: Variant) = makeGame(variant)

  def apply(variantOption: Option[Variant], fen: Option[FEN]): Game = {
    val variant = variantOption | Variant.default
    val g       = fen.fold(apply(variant)) { f => makeGame(variant, f.player) }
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
