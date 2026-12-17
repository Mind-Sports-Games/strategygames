package strategygames.backgammon
import strategygames.{ Player, VActionStrs }

import cats.data.Validated

import scala.annotation.nowarn
import scala.util.Random
import scalalib.extensions.*

import strategygames.backgammon.format.{ FEN, Uci }
import strategygames.backgammon.variant.Variant

case class Game(
    situation: Situation,
    actionStrs: VActionStrs = Vector(),
    plies: Int = 0,
    turnCount: Int = 0,
    startedAtPly: Int = 0,
    startedAtTurn: Int = 0
) {

  def apply(
      orig: Pos,
      dest: Pos
  ): Validated[String, (Game, Move)] =
    situation.move(orig, dest) map { move =>
      apply(move) -> move
    }

  def apply(move: Move): Game = {
    val newSituation = move.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(move.toUci.uci)
    )
  }

  def drop(
      role: Role,
      pos: Pos
  ): Validated[String, (Game, Drop)] =
    situation.drop(role, pos) map { drop =>
      applyDrop(drop) -> drop
    }

  def applyDrop(drop: Drop): Game = {
    val newSituation = drop.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(drop.toUci.uci)
    )
  }

  def lift(
      pos: Pos
  ): Validated[String, (Game, Lift)] =
    situation.lift(pos) map { lift =>
      applyLift(lift) -> lift
    }

  def applyLift(lift: Lift): Game = applyPointEndingAction(lift.toUci.uci, lift.situationAfter)

  def diceRoll(
      dice: List[Int]
  ): Validated[String, (Game, DiceRoll)] =
    situation.diceRoll(dice) map { dr =>
      applyDiceRoll(dr) -> dr
    }

  def applyDiceRoll(dr: DiceRoll): Game = {
    val newSituation = dr.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(dr.toUci.uci)
    )
  }

  def undo(): Validated[String, (Game, Undo)] =
    situation.undo map { undo =>
      applyUndo(undo) -> undo
    }

  def applyUndo(undo: Undo): Game = {
    val newSituation = undo.situationAfter

    copy(
      situation = newSituation,
      plies = plies - 1,
      actionStrs = actionStrs
        .updated(actionStrs.size - 1, actionStrs(actionStrs.size - 1).dropRight(1))
    )
  }

  def endTurn(): Validated[String, (Game, EndTurn)] =
    situation.endTurn map { endTurn =>
      applyEndTurn(endTurn) -> endTurn
    }

  def applyEndTurn(endTurn: EndTurn): Game = {
    val newSituation = endTurn.situationAfter
    val switchPlayer = situation.player != newSituation.player

    copy(
      situation = newSituation,
      plies = plies + 1,
      turnCount = turnCount + (if (switchPlayer) 1 else 0),
      actionStrs = applyActionStr(endTurn.toUci.uci)
    )
  }

  def cubeAction(
      interaction: CubeInteraction
  ): Validated[String, (Game, CubeAction)] =
    situation.cubeAction(interaction) map { ca =>
      applyCubeAction(ca) -> ca
    }

  def applyCubeAction(ca: CubeAction): Game =
    applyPointEndingAction(ca.toUci.uci, ca.situationAfter)

  // Shared by the two actions that can end a point (Lift, cube drop). After the raw action
  // situation is computed, maybeTransitionMatch decides whether a point (and possibly the
  // match) has ended: it either leaves the situation as-is (no transition), leaves it with
  // updated match points (match over), or resets the board for the next point and returns an
  // "endgame:*" token. Non-point-ending versions of these actions (mid-turn lift, cube
  // offer/accept) get no token and reduce to the ordinary single-action bookkeeping.
  private def applyPointEndingAction(uci: String, rawSituation: Situation): Game = {
    val (finalSituation, matchToken) = situation.board.variant.maybeTransitionMatch(rawSituation)
    val actionSwitchPlayer           = situation.player != rawSituation.player
    val finalSwitchPlayer            = situation.player != finalSituation.player
    // A point ended (token) and the same player who just acted also starts the next point.
    val samePlayerStartsNext         = matchToken.isDefined && !finalSwitchPlayer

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
      actionStrs = finalActionStrs
    )
  }

  def randomizeDiceRoll: Option[DiceRoll] =
    Random.shuffle(situation.board.variant.validDiceRolls(situation)).headOption

  def randomizeAndApplyDiceRoll(): Validated[String, (Game, DiceRoll)] =
    randomizeDiceRoll.map(dr => (applyDiceRoll(dr), dr)) match {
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

  // A new game starts in Transition, anchored to P1; the opening roll (the roll-off) decides
  // who starts.
  def apply(variant: Variant): Game =
    new Game(
      situation = Situation(variant),
      plies = 0,
      turnCount = 0,
      startedAtPly = 0,
      startedAtTurn = 0
    )

  // A game from a FEN takes its phase from the FEN. The anchor still follows the FEN player
  // (for a Transition FEN that is only the placeholder). Interim until 4e: the first roll-off
  // will then set startedAtTurn (turn-bookkeeping ADR); rewrite or remove this comment in 4e.
  // Making the anchor agree with Replay's convention is deferred (plan refinement #15).
  def apply(variantOption: Option[Variant], fen: Option[FEN]): Game = {
    val variant = variantOption | Variant.default
    val g       = fen.fold(apply(variant)) { f =>
      val startPlayer = f.player | variant.startPlayer
      apply(variant).copy(
        plies = startPlayer.fold(0, 1),
        turnCount = startPlayer.fold(0, 1),
        startedAtPly = startPlayer.fold(0, 1),
        startedAtTurn = startPlayer.fold(0, 1)
      )
    }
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
            player = parsed.situation.player,
            phase = parsed.situation.phase
          ),
          plies = parsed.plies,
          turnCount = parsed.turnCount
        )
      }
  }

}
