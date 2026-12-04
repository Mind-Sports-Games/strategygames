package strategygames

import cats.data.Validated
import cats.implicits._
import strategygames.format.{ FEN, Uci }
import strategygames.variant.Variant

abstract class Game(
    val situation: Situation,
    val actionStrs: VActionStrs = Vector(),
    val clock: Option[ClockBase] = None,
    // TODO We can look to remove 'plies' when draughts is converted to multiaction?
    // as plies will then be the same as actionStrs.flatten.size + startedAtPly
    val plies: Int = 0, // this was turns
    val turnCount: Int = 0,
    val startedAtPly: Int = 0,
    val startedAtTurn: Int = 0
) {

  def apply(action: Action): Game

  def apply(
      orig: Pos,
      dest: Pos,
      promotion: Option[PromotableRole] = None,
      metrics: MoveMetrics = MoveMetrics(),
      finalSquare: Boolean = false,
      captures: Option[List[Pos]] = None,
      partialCaptures: Boolean = false
  ): Validated[String, (Game, Move)]

  def applyUci(
      uci: Uci,
      metrics: MoveMetrics,
      finalSquare: Boolean = false,
      captures: Option[List[Pos]] = None,
      partialCaptures: Boolean = false
  ): Validated[String, (Game, Action)] =
    (uci match {
      case Uci.ChessMove(uci)                                      =>
        apply(
          Pos.Chess(uci.orig),
          Pos.Chess(uci.dest),
          uci.promotion.map(Role.ChessPromotableRole.apply),
          metrics
        )
      case Uci.DraughtsMove(uci)                                   =>
        apply(
          Pos.Draughts(uci.orig),
          Pos.Draughts(uci.dest),
          uci.promotion.map(Role.DraughtsPromotableRole.apply),
          metrics,
          finalSquare,
          captures,
          partialCaptures
        )
      case Uci.FairySFMove(uci)                                    =>
        apply(
          Pos.FairySF(uci.orig),
          Pos.FairySF(uci.dest),
          uci.promotion.map(Role.FairySFPromotableRole.apply),
          metrics
        )
      case Uci.SamuraiMove(uci)                                    =>
        apply(
          Pos.Samurai(uci.orig),
          Pos.Samurai(uci.dest),
          promotion = None,
          metrics
        )
      case Uci.TogyzkumalakMove(uci)                               =>
        apply(
          Pos.Togyzkumalak(uci.orig),
          Pos.Togyzkumalak(uci.dest),
          promotion = None,
          metrics
        )
      case Uci.BackgammonMove(uci)                                 =>
        apply(
          Pos.Backgammon(uci.orig),
          Pos.Backgammon(uci.dest),
          promotion = None,
          metrics
        )
      case Uci.AbaloneMove(uci)                                    =>
        apply(
          Pos.Abalone(uci.orig),
          Pos.Abalone(uci.dest),
          promotion = None,
          metrics
        )
      case Uci.DameoMove(uci)                                      =>
        apply(
          Pos.Dameo(uci.orig),
          Pos.Dameo(uci.dest),
          promotion = None,
          metrics
        )
      case Uci.ChessDrop(uci)                                      =>
        drop(
          Role.ChessRole(uci.role),
          Pos.Chess(uci.pos),
          metrics
        )
      case Uci.FairySFDrop(uci)                                    =>
        drop(
          Role.FairySFRole(uci.role),
          Pos.FairySF(uci.pos),
          metrics
        )
      case Uci.GoDrop(uci)                                         =>
        drop(
          Role.GoRole(uci.role),
          Pos.Go(uci.pos),
          metrics
        )
      case Uci.BackgammonDrop(uci)                                 =>
        drop(
          Role.BackgammonRole(uci.role),
          Pos.Backgammon(uci.pos),
          metrics
        )
      case Uci.TogyzkumalakLift(uci)                               =>
        lift(
          Pos.Togyzkumalak(uci.pos),
          metrics
        )
      case Uci.BackgammonLift(uci)                                 =>
        lift(
          Pos.Backgammon(uci.pos),
          metrics
        )
      case Uci.GoSelectSquares(uci)                                =>
        selectSquares(
          uci.squares.map(Pos.Go(_)),
          metrics
        )
      case Uci.ChessDiceRoll(uci)                                  =>
        diceRoll(
          uci.dice,
          metrics
        )
      case Uci.BackgammonDiceRoll(uci)                             =>
        diceRoll(
          uci.dice,
          metrics
        )
      case Uci.BackgammonCubeAction(uci)                           =>
        cubeAction(
          CubeInteraction.Backgammon(uci.interaction),
          metrics
        )
      case Uci.EntropyMove(uci)                                    =>
        apply(
          Pos.Entropy(uci.orig),
          Pos.Entropy(uci.dest),
          promotion = None,
          metrics
        )
      case Uci.EntropyDrop(uci)                                    =>
        drop(
          Role.EntropyRole(uci.role),
          Pos.Entropy(uci.pos),
          metrics
        )
      case Uci.EntropyDrawCounter(uci)                             =>
        drawCounter(
          Role.EntropyRole(uci.role),
          metrics
        )
      case Uci.EntropyDoDrawCounter(_)                             => randomizeAndApplyDrawCounter(metrics)
      case Uci.FiveInARowDrop(uci)                                 =>
        drop(
          Role.FiveInARowRole(uci.role),
          Pos.FiveInARow(uci.pos),
          metrics
        )
      case Uci.FiveInARowSwap(_)                                   => swap(metrics)
      case Uci.FiveInARowSwap2(_)                                  => swap2(metrics)
      case Uci.FiveInARowOffer10(_)                                => offer10(metrics)
      case Uci.GoPass(_) | Uci.EntropyPass(_) | Uci.YonkomaPass(_) => pass(metrics)
      case Uci.ChessDoRoll(_) | Uci.BackgammonDoRoll(_)            => randomizeAndApplyDiceRoll(metrics)
      case Uci.BackgammonUndo(_)                                   => undo(metrics)
      case Uci.BackgammonEndTurn(_)                                => endTurn(metrics)
      case Uci.YonkomaMove(uci)                                    =>
        apply(
          Pos.Yonkoma(uci.orig),
          Pos.Yonkoma(uci.dest),
          promotion = None,
          metrics
        )
    }).map { case (game, action) =>
      game -> action
    }

  def drop(
      role: Role,
      pos: Pos,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Drop)]

  def lift(
      pos: Pos,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, Lift)]

  def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)]

  def selectSquares(
      squares: List[Pos],
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, SelectSquares)]

  def diceRoll(
      dice: List[Int],
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, DiceRoll)]

  def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)]

  def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)]

  def cubeAction(
      interaction: CubeInteraction,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, CubeAction)]

  def randomizeDiceRoll: Option[DiceRoll]

  def randomizeAndApplyDiceRoll(metrics: MoveMetrics): Validated[String, (Game, DiceRoll)]

  def drawCounter(
      role: Role,
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, DrawCounter)] =
    sys.error("Can't draw a counter in this game logic")

  def randomizeAndApplyDrawCounter(
      metrics: MoveMetrics = MoveMetrics()
  ): Validated[String, (Game, DrawCounter)] =
    sys.error("Can't draw a counter in this game logic")

  def swap(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Swap)] =
    sys.error("Can't swap in this game logic")

  def swap2(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Swap2)] =
    sys.error("Can't swap2 in this game logic")

  def offer10(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Offer10)] =
    sys.error("Can't offer10 in this game logic")

  // Because I"m unsure how to properly write a single, generic copy
  // type signature, we're getting individual ones for how we use it.
  // TODO: figure out if we can properly make this generic
  def copy(clock: Option[ClockBase]): Game
  def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game
  def copy(clock: Option[ClockBase], plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game
  def copy(situation: Situation, plies: Int, turnCount: Int): Game
  def copy(situation: Situation): Game

  def hasJustSwitchedTurns: Boolean

  def drawOfferAllowed: Boolean = situation.board.variant.canOfferDraw

  def player = situation.player

  def board = situation.board

  // Aka Fullmove number (in Forsyth-Edwards Notation):
  // The number of the completed turns by each player ('full move')
  // It starts at 1, and is incremented after P2's move (turn)
  def fullTurnCount: Int = 1 + turnCount / 2

  // TODO: When draughts is converted to multiaction and we are happy that
  // `turnCount - startedAtTurn == actionStrs.size` then we could consider deprecating
  // `val turnCount` and having it calculated from actionStrs.size.
  // However we would need to check end of turn status
  // def playedTurns = actionStrs.size// turnCount - startedAtTurn
  // def playedPlies = actionStrs.map(_.size).sum

  def withTurnsAndPlies(p: Int, t: Int): Game

  // TODO: Again, unsafe until we figure out the better design.
  def toChess: chess.Game
  def toDraughts: draughts.DraughtsGame
  def toFairySF: fairysf.Game
  def toSamurai: samurai.Game
  def toTogyzkumalak: togyzkumalak.Game
  def toGo: go.Game
  def toBackgammon: backgammon.Game
  def toAbalone: abalone.Game
  def toDameo: dameo.Game
  def toEntropy: entropy.Game
  def toFiveInARow: fiveinarow.Game
  def toYonkoma: yonkoma.Game

}

object Game {

  final case class Chess(g: chess.Game)
      extends Game(
        Situation.Chess(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    private def toChessPromotion(p: Option[PromotableRole]): Option[chess.PromotableRole] =
      p.map(_ match {
        case Role.ChessPromotableRole(p) => p
        case _                           => sys.error("Non-chess promotable role paired with chess objects")
      })

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Chess(orig), Pos.Chess(dest)) =>
        g.apply(orig, dest, toChessPromotion(promotion), metrics)
          .toEither
          .map(t => (Chess(t._1), Move.Chess(t._2)))
          .toValidated
      case _                                  => sys.error("Not passed Chess objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Chess(move)) => Chess(g.apply(move))
        case (Drop.Chess(drop)) => Chess(g.applyDrop(drop))
        // case (DiceRoll.Chess(diceRoll)) => Chess(g.applyDiceRoll(diceRoll))
        case _                  => sys.error("Not passed Chess objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = (role, pos) match {
      case (Role.ChessRole(role), Pos.Chess(pos)) =>
        g.drop(role, pos, metrics)
          .toEither
          .map(t => (Chess(t._1), Drop.Chess(t._2)))
          .toValidated
      case _                                      => sys.error("Not passed Chess objects")
    }

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in chess")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in chess")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in chess")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in chess")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in chess")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in chess")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in chess")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in chess")

    def copy(clock: Option[ClockBase]): Game =
      Chess(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Chess(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Chess(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Chess(situation) =>
        Chess(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                          =>
        sys.error("Unable to copy chess game with non-chess arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Chess(situation) => Chess(g.copy(situation = situation))
      case _                          => sys.error("Unable to copy chess game with non-chess arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Chess(g.withTurnsAndPlies(p, t))

    def toChess: chess.Game               = g
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a chess game into a draughts game")
    def toFairySF: fairysf.Game           = sys.error("Can't turn a chess game into a fairysf game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a chess game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a chess game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a chess game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a chess game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a chess game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a chess game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a chess game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a chess game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a chess game into a yonkoma game")

  }

  final case class Draughts(g: draughts.DraughtsGame)
      extends Game(
        Situation.Draughts(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    private def draughtsCaptures(captures: Option[List[Pos]]): Option[List[draughts.Pos]] =
      captures match {
        case Some(captures) =>
          Some(
            captures.flatMap(c =>
              c match {
                case Pos.Draughts(c) => Some(c)
                case _               => None
              }
            )
          )
        case None           => None
      }

    private def toDraughtsPromotion(p: Option[PromotableRole]): Option[draughts.PromotableRole] =
      p.map(_ match {
        case Role.DraughtsPromotableRole(p) => p
        case _                              => sys.error("Non-draughts promotable role paired with draughts objects")
      })

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (
            Pos.Draughts(orig),
            Pos.Draughts(dest)
          ) =>
        g.apply(
          orig,
          dest,
          toDraughtsPromotion(promotion),
          metrics,
          finalSquare,
          draughtsCaptures(captures),
          partialCaptures
        ).toEither
          .map(t => (Draughts(t._1), Move.Draughts(t._2)))
          .toValidated
      case _ => sys.error("Not passed Draughts objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Draughts(move)) => Draughts(g.apply(move))
        case _                     => sys.error("Not passed Draughts objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = sys.error("Can't drop in draughts")

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in draughts")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in draughts")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in draughts")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in draughts")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in draughts")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in draughts")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in draughts")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in draughts")

    def copy(clock: Option[ClockBase]): Game =
      Draughts(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Draughts(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Draughts(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Draughts(situation) =>
        Draughts(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                             =>
        sys.error("Unable to copy draughts game with non-draughts arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Draughts(situation) => Draughts(g.copy(situation = situation))
      case _                             => sys.error("Unable to copy draughts game with non-draughts arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Draughts(g.withTurnsAndPlies(p, t))

    def toChess: chess.Game               = sys.error("Can't turn a draughts game into a chess game")
    def toDraughts: draughts.DraughtsGame = g
    def toFairySF: fairysf.Game           = sys.error("Can't turn a draughts game into a fairysf game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a draughts game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a draughts game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a draughts game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a draughts game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a draughts game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a draughts game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a draughts game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a draughts game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a draughts game into a yonkoma game")

  }

  final case class FairySF(g: fairysf.Game)
      extends Game(
        Situation.FairySF(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    private def toFairySFPromotion(p: Option[PromotableRole]): Option[fairysf.PromotableRole] =
      p.map(_ match {
        case Role.FairySFPromotableRole(p) => p
        case _                             => sys.error("Non-fairysf promotable role paired with fairysf objects")
      })

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.FairySF(orig), Pos.FairySF(dest)) =>
        g.apply(orig, dest, toFairySFPromotion(promotion), metrics)
          .toEither
          .map(t => (FairySF(t._1), Move.FairySF(t._2)))
          .toValidated
      case _                                      => sys.error("Not passed FairySF objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.FairySF(move)) => FairySF(g.apply(move))
        case (Drop.FairySF(drop)) => FairySF(g.applyDrop(drop))
        case _                    => sys.error("Not passed FairySF objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = (role, pos) match {
      case (Role.FairySFRole(role), Pos.FairySF(pos)) =>
        g.drop(role, pos, metrics)
          .toEither
          .map(t => (FairySF(t._1), Drop.FairySF(t._2)))
          .toValidated
      case _                                          => sys.error("Not passed FairySF objects")
    }

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in fairysf")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in fairysf")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in fairysf")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in fairysf")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in fairysf")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in fairysf")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in fairysf")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in fairysf")

    def copy(clock: Option[ClockBase]): Game =
      FairySF(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      FairySF(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      FairySF(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.FairySF(situation) =>
        FairySF(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                            =>
        sys.error("Unable to copy fairysf game with non-fairysf arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.FairySF(situation) => FairySF(g.copy(situation = situation))
      case _                            => sys.error("Unable to copy fairysf game with non-fairysf arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = FairySF(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = g
    def toChess: chess.Game               = sys.error("Can't turn a fairysf game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a fairysf game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a fairysf game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a fairysf game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a fairysf game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a fairysf game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a fairysf game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a fairysf game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a fairysf game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a fairysf game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a fairysf game into a yonkoma game")

  }

  final case class Samurai(g: samurai.Game)
      extends Game(
        Situation.Samurai(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Samurai(orig), Pos.Samurai(dest)) =>
        g.apply(orig, dest, None, metrics)
          .toEither
          .map(t => (Samurai(t._1), Move.Samurai(t._2)))
          .toValidated
      case _                                      => sys.error("Not passed Samurai objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Samurai(move)) => Samurai(g.apply(move))
        case _                    => sys.error("Not passed Samurai objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = sys.error("Can't drop in Samurai")

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in samurai")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in Samurai")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in Samurai")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in samurai")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in samurai")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in samurai")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in samurai")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in samurai")

    def copy(clock: Option[ClockBase]): Game =
      Samurai(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Samurai(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Samurai(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Samurai(situation) =>
        Samurai(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                            => sys.error("Unable to copy samurai game with non-samurai arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Samurai(situation) => Samurai(g.copy(situation = situation))
      case _                            => sys.error("Unable to copy samurai game with non-samurai arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Samurai(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a samurai game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a samurai game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a samurai game into a draughts game")
    def toSamurai: samurai.Game           = g
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a samurai game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a samurai game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a samurai game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a samurai game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a samurai game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a samurai game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a samurai game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a samurai game into a yonkoma game")

  }

  final case class Togyzkumalak(g: togyzkumalak.Game)
      extends Game(
        Situation.Togyzkumalak(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Togyzkumalak(orig), Pos.Togyzkumalak(dest)) =>
        g.apply(orig, dest, None, metrics)
          .toEither
          .map(t => (Togyzkumalak(t._1), Move.Togyzkumalak(t._2)))
          .toValidated
      case _                                                => sys.error("Not passed Togyzkumalak objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Togyzkumalak(move)) => Togyzkumalak(g.apply(move))
        case (Lift.Togyzkumalak(lift)) => Togyzkumalak(g.apply(lift))
        case _                         => sys.error("Not passed Togyzkumalak objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = sys.error("Can't drop in Togyzkumalak")

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] = pos match {
      case Pos.Togyzkumalak(pos) =>
        g.lift(pos, metrics)
          .toEither
          .map(t => (Togyzkumalak(t._1), Lift.Togyzkumalak(t._2)))
          .toValidated
      case _                     => sys.error("Not passed Togyzkumalak objects")
    }

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in Togyzkumalak")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in Togyzkumalak")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in togyzkumalak")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in togyzkumalak")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in togyzkumalak")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in togyzkumalak")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in togyzkumalak")

    def copy(clock: Option[ClockBase]): Game =
      Togyzkumalak(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Togyzkumalak(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Togyzkumalak(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Togyzkumalak(situation) =>
        Togyzkumalak(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                                 =>
        sys.error("Unable to copy togyzkumalak game with non-togyzkumalak arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Togyzkumalak(situation) => Togyzkumalak(g.copy(situation = situation))
      case _                                 => sys.error("Unable to copy togyzkumalak game with non-togyzkumalak arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Togyzkumalak(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a togyzkumalak game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a togyzkumalak game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a togyzkumalak game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a togyzkumalak game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = g
    def toGo: go.Game                     = sys.error("Can't turn a togyzkumalak game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a togyzkumalak game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a togyzkumalak game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a togyzkumalak game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a togyzkumalak game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a togyzkumalak game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a togyzkumalak game into a yonkoma game")

  }

  final case class Go(g: go.Game)
      extends Game(
        Situation.Go(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = sys.error("Can't move in Go")

    def apply(action: Action): Game =
      action match {
        case (Pass.Go(pass)) => Go(g.applyPass(pass))
        case (Drop.Go(drop)) => Go(g.applyDrop(drop))
        case _               => sys.error("Not passed Go objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = (role, pos) match {
      case (Role.GoRole(role), Pos.Go(pos)) =>
        g.drop(role, pos, metrics)
          .toEither
          .map(t => (Go(t._1), Drop.Go(t._2)))
          .toValidated
      case _                                => sys.error("Not passed Go objects")
    }

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in go")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      g.pass(metrics).toEither.map(t => (Go(t._1), Pass.Go(t._2))).toValidated

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      g.selectSquares(
        squares.map {
          case Pos.Go(pos) => pos
          case _           => sys.error("Not passed Go pos objects")
        },
        metrics
      ).toEither
        .map(t => (Go(t._1), SelectSquares.Go(t._2)))
        .toValidated

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in Go")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in go")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in go")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in go")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in go")

    def copy(clock: Option[ClockBase]): Game = Go(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Go(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Go(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Go(situation) =>
        Go(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                       =>
        sys.error("Unable to copy go game with non-go arguments")
    }

    def copy(situation: Situation): Game = situation match {
      case Situation.Go(situation) => Go(g.copy(situation = situation))
      case _                       => sys.error("Unable to copy go game with non-go arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Go(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a go game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a go game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a go game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a go game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a go game into a togyzkumalak game")
    def toGo: go.Game                     = g
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a go game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a go game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a go game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a go game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a go game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a go game into a yonkoma game")

  }

  final case class Backgammon(g: backgammon.Game)
      extends Game(
        Situation.Backgammon(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Backgammon(orig), Pos.Backgammon(dest)) =>
        g.apply(orig, dest, metrics)
          .toEither
          .map(t => (Backgammon(t._1), Move.Backgammon(t._2)))
          .toValidated
      case _                                            => sys.error("Not passed Backgammon objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Backgammon(move))         => Backgammon(g.apply(move))
        case (Drop.Backgammon(drop))         => Backgammon(g.applyDrop(drop))
        case (Lift.Backgammon(lift))         => Backgammon(g.applyLift(lift))
        case (DiceRoll.Backgammon(diceRoll)) => Backgammon(g.applyDiceRoll(diceRoll))
        case (EndTurn.Backgammon(endTurn))   => Backgammon(g.applyEndTurn(endTurn))
        case _                               => sys.error("Not passed Backgammon objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = (role, pos) match {
      case (Role.BackgammonRole(role), Pos.Backgammon(pos)) =>
        g.drop(role, pos, metrics)
          .toEither
          .map(t => (Backgammon(t._1), Drop.Backgammon(t._2)))
          .toValidated
      case _                                                => sys.error("Not passed Backgammon objects")
    }

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] = pos match {
      case Pos.Backgammon(pos) =>
        g.lift(pos, metrics)
          .toEither
          .map(t => (Backgammon(t._1), Lift.Backgammon(t._2)))
          .toValidated
      case _                   => sys.error("Not passed Backgammon objects")
    }

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in Backgammon")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in Backgammon")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      g.diceRoll(dice, metrics)
        .toEither
        .map(t => (Backgammon(t._1), DiceRoll.Backgammon(t._2)))
        .toValidated

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      g.undo(metrics).toEither.map(t => (Backgammon(t._1), Undo.Backgammon(t._2))).toValidated

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      g.endTurn(metrics).toEither.map(t => (Backgammon(t._1), EndTurn.Backgammon(t._2))).toValidated

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] = interaction match {
      case CubeInteraction.Backgammon(interaction) =>
        g.cubeAction(interaction, metrics)
          .toEither
          .map(t => (Backgammon(t._1), CubeAction.Backgammon(t._2)))
          .toValidated
    }

    def randomizeDiceRoll: Option[DiceRoll] = g.randomizeDiceRoll.map(DiceRoll.Backgammon.apply)

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      g.randomizeAndApplyDiceRoll(metrics)
        .toEither
        .map(t => (Backgammon(t._1), DiceRoll.Backgammon(t._2)))
        .toValidated

    def copy(clock: Option[ClockBase]): Game =
      Backgammon(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Backgammon(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Backgammon(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Backgammon(situation) =>
        Backgammon(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                               =>
        sys.error("Unable to copy backgammon game with non-backgammon arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Backgammon(situation) => Backgammon(g.copy(situation = situation))
      case _                               => sys.error("Unable to copy backgammon game with non-backgammon arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Backgammon(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a backgammon game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a backgammon game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a backgammon game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a backgammon game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a backgammon game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a backgammon game into a go game")
    def toBackgammon: backgammon.Game     = g
    def toAbalone: abalone.Game           = sys.error("Can't turn a backgammon game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a backgammon game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a backgammon game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a backgammon game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a backgammon game into a yonkoma game")

  }

  final case class Abalone(g: abalone.Game)
      extends Game(
        Situation.Abalone(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {
    override def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Abalone(orig), Pos.Abalone(dest)) =>
        g.apply(orig, dest, metrics)
          .toEither
          .map(t => (Abalone(t._1), Move.Abalone(t._2)))
          .toValidated
      case _                                      => sys.error("Not passed Abalone objects")
    }

    override def apply(action: Action): Game =
      action match {
        case (Move.Abalone(move)) => Abalone(g.apply(move))
        case _                    => sys.error("Not passed Abalone objects")
      }

    override def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = sys.error("Can't drop in Abalone")

    override def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in abalone")

    override def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in Abalone")

    override def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in Abalone")

    override def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in Abalone")

    override def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in abalone") // @TODO: might want to be able to undo, actually

    override def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in abalone")

    override def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in abalone")

    override def randomizeDiceRoll: Option[DiceRoll] = None

    override def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in abalone")

    override def copy(clock: Option[ClockBase]): Game =
      Abalone(g.copy(clock = clock))

    override def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Abalone(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    override def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Abalone(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    override def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Abalone(situation) =>
        Abalone(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                            =>
        sys.error("Unable to copy abalone game with non-abalone arguments")
    }
    override def copy(situation: Situation): Game                             = situation match {
      case Situation.Abalone(situation) => Abalone(g.copy(situation = situation))
      case _                            => sys.error("Unable to copy abalone game with non-abalone arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    override def withTurnsAndPlies(p: Int, t: Int): Game = Abalone(g.withTurnsAndPlies(p, t))

    override def toFairySF: fairysf.Game           = sys.error("Can't turn an abalone game into a fairysf game")
    override def toChess: chess.Game               = sys.error("Can't turn an abalone game into a chess game")
    override def toDraughts: draughts.DraughtsGame =
      sys.error("Can't turn an abalone game into a draughts game")
    override def toSamurai: samurai.Game           = sys.error("Can't turn an abalone game into a samurai game")
    override def toTogyzkumalak: togyzkumalak.Game =
      sys.error("Can't turn an abalone game into a togyzkumalak game")
    override def toGo: go.Game                     = sys.error("Can't turn an abalone game into a go game")
    override def toBackgammon: backgammon.Game     =
      sys.error("Can't turn an abalone game into a backgammon game")
    override def toAbalone: abalone.Game           = g
    override def toDameo: dameo.Game               = sys.error("Can't turn an abalone game into a dameo game")
    override def toEntropy: entropy.Game           = sys.error("Can't turn an abalone game into an entropy game")
    override def toFiveInARow: fiveinarow.Game     =
      sys.error("Can't turn an abalone game into a fiveinarow game")
    override def toYonkoma: yonkoma.Game           = sys.error("Can't turn an abalone game into a yonkoma game")
  }

  final case class Dameo(g: dameo.Game)
      extends Game(
        Situation.Dameo(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Dameo(orig), Pos.Dameo(dest)) =>
        g.apply(orig, dest, metrics)
          .toEither
          .map(t => (Dameo(t._1), Move.Dameo(t._2)))
          .toValidated
      case _                                  => sys.error("Not passed Dameo objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Dameo(move)) => Dameo(g.apply(move))
        case _                  => sys.error("Not passed Dameo objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = sys.error("Can't drop in Dameo")

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in dameo")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in Dameo")

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in Dameo")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in Dameo")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in dameo")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in dameo")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in dameo")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in dameo")

    def copy(clock: Option[ClockBase]): Game =
      Dameo(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Dameo(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Dameo(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Dameo(situation) =>
        Dameo(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                          =>
        sys.error("Unable to copy dameo game with non-dameo arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Dameo(situation) => Dameo(g.copy(situation = situation))
      case _                          => sys.error("Unable to copy dameo game with non-dameo arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Dameo(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a dameo game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a dameo game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a dameo game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a dameo game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a dameo game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a dameo game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a dameo game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a dameo game into an abalone game")
    def toDameo: dameo.Game               = g
    def toEntropy: entropy.Game           = sys.error("Can't turn a dameo game into an entropy game")
    def toFiveInARow: fiveinarow.Game     = sys.error("Can't turn a dameo game into a fiveinarow game")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a dameo game into a yonkoma game")

  }

  final case class Entropy(g: entropy.Game)
      extends Game(
        Situation.Entropy(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Entropy(orig), Pos.Entropy(dest)) =>
        g.apply(orig, dest, metrics)
          .toEither
          .map(t => (Entropy(t._1), Move.Entropy(t._2)))
          .toValidated
      case _                                      => sys.error("Not passed Entropy objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Entropy(move))      => Entropy(g.apply(move))
        case (Drop.Entropy(drop))      => Entropy(g.apply(drop))
        case (Pass.Entropy(pass))      => Entropy(g.apply(pass))
        case (DrawCounter.Entropy(dc)) => Entropy(g.apply(dc))
        case _                         => sys.error("Not passed Entropy objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = (role, pos) match {
      case (Role.EntropyRole(role), Pos.Entropy(pos)) =>
        g.situation
          .drop(role, pos)
          .map(_ withMetrics metrics)
          .toEither
          .map(d => (Entropy(g.apply(d)), Drop.Entropy(d)))
          .toValidated
      case _                                          => sys.error("Not passed Entropy objects")
    }

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in entropy")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      g.situation
        .pass()
        .map(_ withMetrics metrics)
        .toEither
        .map(p => (Entropy(g.apply(p)), Pass.Entropy(p)))
        .toValidated

    override def drawCounter(
        role: Role,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DrawCounter)] = role match {
      case Role.EntropyRole(role) =>
        g.situation
          .drawCounter(role)
          .map(_ withMetrics metrics)
          .toEither
          .map(dc => (Entropy(g.apply(dc)), DrawCounter.Entropy(dc)))
          .toValidated
      case _                      => sys.error("Not passed Entropy objects")
    }

    override def randomizeAndApplyDrawCounter(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DrawCounter)] =
      g.situation.board.variant
        .randomDraw(g.situation)
        .map(_ withMetrics metrics)
        .toEither
        .map(dc => (Entropy(g.apply(dc)), DrawCounter.Entropy(dc)))
        .toValidated

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in Entropy")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in Entropy")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in entropy")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in entropy")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in entropy")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in entropy")

    def copy(clock: Option[ClockBase]): Game =
      Entropy(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Entropy(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Entropy(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Entropy(situation) =>
        Entropy(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                            =>
        sys.error("Unable to copy entropy game with non-entropy arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Entropy(situation) => Entropy(g.copy(situation = situation))
      case _                            => sys.error("Unable to copy entropy game with non-entropy arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Entropy(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn an entropy game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn an entropy game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn an entropy game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn an entropy game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn an entropy game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn an entropy game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn an entropy game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn an entropy game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn an entropy game into a dameo game")
    def toEntropy: entropy.Game           = g
    def toFiveInARow                      = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma                         = sys.error("Can't turn an entropy game into a yonkoma game")

  }

  final case class FiveInARow(g: fiveinarow.Game)
      extends Game(
        Situation.FiveInARow(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = sys.error("Can't move a stone in fiveinarow")

    def apply(action: Action): Game =
      action match {
        case (Drop.FiveInARow(drop))   => FiveInARow(g.apply(drop))
        case (Swap.FiveInARow(swap))   => FiveInARow(g.apply(swap))
        case (Swap2.FiveInARow(swap2)) => FiveInARow(g.apply(swap2))
        case (Offer10.FiveInARow(o))   => FiveInARow(g.apply(o))
        case _                         => sys.error("Not passed FiveInARow objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] = (role, pos) match {
      case (Role.FiveInARowRole(role), Pos.FiveInARow(pos)) =>
        g.situation
          .drop(role, pos)
          .map(_ withMetrics metrics)
          .toEither
          .map(d => (FiveInARow(g.apply(d)), Drop.FiveInARow(d)))
          .toValidated
      case _                                                => sys.error("Not passed FiveInARow objects")
    }

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in fiveinarow")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      sys.error("Can't pass in fiveinarow")

    override def swap(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Swap)] =
      g.situation
        .swap()
        .map(_ withMetrics metrics)
        .toEither
        .map(s => (FiveInARow(g.apply(s)), Swap.FiveInARow(s)))
        .toValidated

    override def swap2(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Swap2)] =
      g.situation
        .swap2()
        .map(_ withMetrics metrics)
        .toEither
        .map(s => (FiveInARow(g.apply(s)), Swap2.FiveInARow(s)))
        .toValidated

    override def offer10(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Offer10)] =
      g.situation
        .offer10()
        .map(_ withMetrics metrics)
        .toEither
        .map(o => (FiveInARow(g.apply(o)), Offer10.FiveInARow(o)))
        .toValidated

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in fiveinarow")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in FiveInARow")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in fiveinarow")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in fiveinarow")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in fiveinarow")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in fiveinarow")

    def copy(clock: Option[ClockBase]): Game =
      FiveInARow(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      FiveInARow(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      FiveInARow(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.FiveInARow(situation) =>
        FiveInARow(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                               =>
        sys.error("Unable to copy fiveinarow game with non-fiveinarow arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.FiveInARow(situation) => FiveInARow(g.copy(situation = situation))
      case _                               => sys.error("Unable to copy fiveinarow game with non-fiveinarow arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    override def drawOfferAllowed: Boolean = g.drawOfferAllowed

    def withTurnsAndPlies(p: Int, t: Int): Game = FiveInARow(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a fiveinarow game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a fiveinarow game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a fiveinarow game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a fiveinarow game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a fiveinarow game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a fiveinarow game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a fiveinarow game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a fiveinarow game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a fiveinarow game into a dameo game")
    def toFiveInARow: fiveinarow.Game     = g
    def toEntropy                         = sys.error("Can't make an entropy object from a fiveinarow object")
    def toYonkoma: yonkoma.Game           = sys.error("Can't turn a fiveinarow game into a yonkoma game")

  }

  final case class Yonkoma(g: yonkoma.Game)
      extends Game(
        Situation.Yonkoma(g.situation),
        g.actionStrs,
        g.clock,
        g.plies,
        g.turnCount,
        g.startedAtPly,
        g.startedAtTurn
      ) {

    def apply(
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole] = None,
        metrics: MoveMetrics = MoveMetrics(),
        finalSquare: Boolean = false,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, (Game, Move)] = (orig, dest) match {
      case (Pos.Yonkoma(orig), Pos.Yonkoma(dest)) =>
        g.apply(orig, dest, metrics)
          .toEither
          .map(t => (Yonkoma(t._1), Move.Yonkoma(t._2)))
          .toValidated
      case _                                      => sys.error("Not passed Yonkoma objects")
    }

    def apply(action: Action): Game =
      action match {
        case (Move.Yonkoma(move)) => Yonkoma(g.apply(move))
        case (Pass.Yonkoma(pass)) => Yonkoma(g.apply(pass))
        case _                    => sys.error("Not passed Yonkoma objects")
      }

    def drop(
        role: Role,
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Drop)] =
      sys.error("Can't drop in yonkoma")

    def lift(
        pos: Pos,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, Lift)] =
      sys.error("Can't lift in yonkoma")

    def pass(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Pass)] =
      g.situation
        .pass()
        .map(_ withMetrics metrics)
        .toEither
        .map(p => (Yonkoma(g.apply(p)), Pass.Yonkoma(p)))
        .toValidated

    def selectSquares(
        squares: List[Pos],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, SelectSquares)] =
      sys.error("Can't selectSquares in yonkoma")

    def diceRoll(
        dice: List[Int],
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't diceroll in yonkoma")

    def undo(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, Undo)] =
      sys.error("Can't undo in yonkoma")

    def endTurn(metrics: MoveMetrics = MoveMetrics()): Validated[String, (Game, EndTurn)] =
      sys.error("Can't endTurn in yonkoma")

    def cubeAction(
        interaction: CubeInteraction,
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, CubeAction)] =
      sys.error("Can't cubeaction in yonkoma")

    def randomizeDiceRoll: Option[DiceRoll] = None

    def randomizeAndApplyDiceRoll(
        metrics: MoveMetrics = MoveMetrics()
    ): Validated[String, (Game, DiceRoll)] =
      sys.error("Can't apply diceroll in yonkoma")

    def copy(clock: Option[ClockBase]): Game =
      Yonkoma(g.copy(clock = clock))

    def copy(plies: Int, turnCount: Int, startedAtPly: Int, startedAtTurn: Int): Game =
      Yonkoma(
        g.copy(
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(
        clock: Option[ClockBase],
        plies: Int,
        turnCount: Int,
        startedAtPly: Int,
        startedAtTurn: Int
    ): Game =
      Yonkoma(
        g.copy(
          clock = clock,
          plies = plies,
          turnCount = turnCount,
          startedAtPly = startedAtPly,
          startedAtTurn = startedAtTurn
        )
      )

    def copy(situation: Situation, plies: Int, turnCount: Int): Game = situation match {
      case Situation.Yonkoma(situation) =>
        Yonkoma(g.copy(situation = situation, plies = plies, turnCount = turnCount))
      case _                            =>
        sys.error("Unable to copy yonkoma game with non-yonkoma arguments")
    }
    def copy(situation: Situation): Game                             = situation match {
      case Situation.Yonkoma(situation) => Yonkoma(g.copy(situation = situation))
      case _                            => sys.error("Unable to copy yonkoma game with non-yonkoma arguments")
    }

    def hasJustSwitchedTurns: Boolean = g.hasJustSwitchedTurns

    def withTurnsAndPlies(p: Int, t: Int): Game = Yonkoma(g.withTurnsAndPlies(p, t))

    def toFairySF: fairysf.Game           = sys.error("Can't turn a yonkoma game into a fairysf game")
    def toChess: chess.Game               = sys.error("Can't turn a yonkoma game into a chess game")
    def toDraughts: draughts.DraughtsGame = sys.error("Can't turn a yonkoma game into a draughts game")
    def toSamurai: samurai.Game           = sys.error("Can't turn a yonkoma game into a samurai game")
    def toTogyzkumalak: togyzkumalak.Game = sys.error("Can't turn a yonkoma game into a togyzkumalak game")
    def toGo: go.Game                     = sys.error("Can't turn a yonkoma game into a go game")
    def toBackgammon: backgammon.Game     = sys.error("Can't turn a yonkoma game into a backgammon game")
    def toAbalone: abalone.Game           = sys.error("Can't turn a yonkoma game into an abalone game")
    def toDameo: dameo.Game               = sys.error("Can't turn a yonkoma game into a dameo game")
    def toEntropy: entropy.Game           = sys.error("Can't turn a yonkoma game into an entropy game")
    def toYonkoma: yonkoma.Game           = g
    def toFiveInARow                      = sys.error("Can't turn a yonkoma game into a fiveinarow game")

  }

  def apply(
      lib: GameLogic,
      situation: Situation,
      actionStrs: VActionStrs = Vector(),
      clock: Option[ClockBase] = None,
      plies: Int = 0,
      turnCount: Int = 0,
      startedAtPly: Int = 0,
      startedAtTurn: Int = 0
  ): Game = (lib, situation) match {
    case (GameLogic.Draughts(), Situation.Draughts(situation))         =>
      Draughts(
        draughts.DraughtsGame(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn)
      )
    case (GameLogic.Chess(), Situation.Chess(situation))               =>
      Chess(chess.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.FairySF(), Situation.FairySF(situation))           =>
      FairySF(fairysf.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.Samurai(), Situation.Samurai(situation))           =>
      Samurai(samurai.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.Togyzkumalak(), Situation.Togyzkumalak(situation)) =>
      Togyzkumalak(
        togyzkumalak.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn)
      )
    case (GameLogic.Go(), Situation.Go(situation))                     =>
      Go(go.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.Backgammon(), Situation.Backgammon(situation))     =>
      Backgammon(backgammon.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.Abalone(), Situation.Abalone(situation))           =>
      Abalone(abalone.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.Dameo(), Situation.Dameo(situation))               =>
      Dameo(dameo.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn))
    case (GameLogic.Entropy(), Situation.Entropy(situation))           =>
      Entropy(
        entropy.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn)
      )
    case (GameLogic.FiveInARow(), Situation.FiveInARow(situation))     =>
      FiveInARow(
        fiveinarow.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn)
      )
    case (GameLogic.Yonkoma(), Situation.Yonkoma(situation))           =>
      Yonkoma(
        yonkoma.Game(situation, actionStrs, clock, plies, turnCount, startedAtPly, startedAtTurn)
      )
    case _                                                             => sys.error("Mismatched gamelogic types 32")
  }

  def apply(lib: GameLogic, variant: Variant): Game = (lib, variant) match {
    case (GameLogic.Draughts(), Variant.Draughts(variant))         =>
      Draughts(draughts.DraughtsGame.apply(variant))
    case (GameLogic.Chess(), Variant.Chess(variant))               =>
      Chess(chess.Game.apply(variant))
    case (GameLogic.FairySF(), Variant.FairySF(variant))           =>
      FairySF(fairysf.Game.apply(variant))
    case (GameLogic.Samurai(), Variant.Samurai(variant))           =>
      Samurai(samurai.Game.apply(variant))
    case (GameLogic.Togyzkumalak(), Variant.Togyzkumalak(variant)) =>
      Togyzkumalak(togyzkumalak.Game.apply(variant))
    case (GameLogic.Go(), Variant.Go(variant))                     =>
      Go(go.Game.apply(variant))
    case (GameLogic.Backgammon(), Variant.Backgammon(variant))     =>
      Backgammon(backgammon.Game.apply(variant))
    case (GameLogic.Abalone(), Variant.Abalone(variant))           =>
      Abalone(abalone.Game.apply(variant))
    case (GameLogic.Dameo(), Variant.Dameo(variant))               =>
      Dameo(dameo.Game.apply(variant))
    case (GameLogic.Entropy(), Variant.Entropy(variant))           =>
      Entropy(entropy.Game.apply(variant))
    case (GameLogic.FiveInARow(), Variant.FiveInARow(variant))     =>
      FiveInARow(fiveinarow.Game.apply(variant))
    case (GameLogic.Yonkoma(), Variant.Yonkoma(variant))           =>
      Yonkoma(yonkoma.Game.apply(variant))
    case _                                                         =>
      sys.error("Mismatched gamelogic types 33")
  }

  def apply(lib: GameLogic, variant: Option[Variant], fen: Option[FEN]): Game = lib match {
    case GameLogic.Draughts()     =>
      Draughts(draughts.DraughtsGame.apply(variant.map(_.toDraughts), fen.map(_.toDraughts)))
    case GameLogic.Chess()        =>
      Chess(chess.Game.apply(variant.map(_.toChess), fen.map(_.toChess)))
    case GameLogic.FairySF()      =>
      FairySF(fairysf.Game.apply(variant.map(_.toFairySF), fen.map(_.toFairySF)))
    case GameLogic.Samurai()      =>
      Samurai(samurai.Game.apply(variant.map(_.toSamurai), fen.map(_.toSamurai)))
    case GameLogic.Togyzkumalak() =>
      Togyzkumalak(togyzkumalak.Game.apply(variant.map(_.toTogyzkumalak), fen.map(_.toTogyzkumalak)))
    case GameLogic.Go()           =>
      Go(go.Game.apply(variant.map(_.toGo), fen.map(_.toGo)))
    case GameLogic.Backgammon()   =>
      Backgammon(backgammon.Game.apply(variant.map(_.toBackgammon), fen.map(_.toBackgammon)))
    case GameLogic.Abalone()      =>
      Abalone(abalone.Game.apply(variant.map(_.toAbalone), fen.map(_.toAbalone)))
    case GameLogic.Dameo()        =>
      Dameo(dameo.Game.apply(variant.map(_.toDameo), fen.map(_.toDameo)))
    case GameLogic.Entropy()      =>
      Entropy(entropy.Game.apply(variant.map(_.toEntropy), fen.map(_.toEntropy)))
    case GameLogic.FiveInARow()   =>
      FiveInARow(fiveinarow.Game.apply(variant.map(_.toFiveInARow), fen.map(_.toFiveInARow)))
    case GameLogic.Yonkoma()      =>
      Yonkoma(yonkoma.Game.apply(variant.map(_.toYonkoma), fen.map(_.toYonkoma)))
  }

  def wrap(g: chess.Game)            = Chess(g)
  def wrap(g: draughts.DraughtsGame) = Draughts(g)
  def wrap(g: fairysf.Game)          = FairySF(g)
  def wrap(g: samurai.Game)          = Samurai(g)
  def wrap(g: togyzkumalak.Game)     = Togyzkumalak(g)
  def wrap(g: go.Game)               = Go(g)
  def wrap(g: backgammon.Game)       = Backgammon(g)
  def wrap(g: abalone.Game)          = Abalone(g)
  def wrap(g: dameo.Game)            = Dameo(g)
  def wrap(g: yonkoma.Game)          = Yonkoma(g)

}
