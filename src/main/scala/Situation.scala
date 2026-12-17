package strategygames

import cats.data.Validated
import cats.implicits._
import strategygames.format.Uci
import strategygames.variant.Variant

sealed abstract class Situation(val board: Board, val player: Player) {
  lazy val moves: Map[Pos, List[Move]]

  lazy val destinations: Map[Pos, List[Pos]]

  def drops: Option[List[Pos]]

  def dropsByRole: Option[Map[Role, List[Pos]]]

  def dropsAsDrops: List[Drop]

  def lifts: List[Lift]

  def passes: List[Pass]

  def selectSquaresAction: List[SelectSquares]

  def diceRolls: List[DiceRoll]

  def drawCounters: List[DrawCounter] = List.empty

  def swaps: List[Swap] = List.empty

  def swap2s: List[Swap2] = List.empty

  def offer10s: List[Offer10] = List.empty

  // The single action a player whose clock has flagged is restricted to, in a game that
  // degrades play instead of ending on a flag. Distinct from forcedAction, which means the
  // action is inevitable and so may be played on the player's behalf.
  def flaggedAction: Option[Action] = None

  def undos: List[Undo]

  def endTurns: List[EndTurn]

  def cubeActions: List[CubeAction]

  def actions: List[Action] =
    moves.values.flatten.toList :::
      dropsAsDrops :::
      lifts :::
      passes :::
      selectSquaresAction :::
      diceRolls :::
      drawCounters :::
      swaps :::
      swap2s :::
      offer10s :::
      endTurns :::
      cubeActions :::
      // important to keep non progressive actions at the end
      undos

  protected def nextTurn(actions: List[Action]): List[List[Action]] =
    actions match {
      case Nil                  => Nil
      case h :: t if h.endsTurn => List(List(h)) ::: nextTurn(t)
      case h :: t               =>
        nextTurn(t) ::: nextTurn(h.situationAfter.actions).map(c => h :: c)
    }

  lazy val validTurns: List[List[Action]]

  def canDrop: Boolean

  def canOnlyDrop: Boolean

  def canLift: Boolean

  def canOnlyLift: Boolean

  def canRollDice: Boolean

  def canOnlyRollDice: Boolean

  def canUndo: Boolean

  def canEndTurn: Boolean

  def canOnlyEndTurn: Boolean

  def canCubeAction: Boolean

  def canOnlyCubeAction: Boolean

  def takebackable: Boolean

  def forcedAction: Option[Action]

  def forcedTurnAction: Option[Action]

  def history = board.history

  lazy val check: Boolean

  def checkSquare: Option[Pos]

  def checkMate: Boolean = board.variant checkmate this

  def opponentHasInsufficientMaterial: Boolean

  def insufficientMaterialStatus: Status.type => Status

  def outOfTimeStatus: Status.type => Status

  def threefoldRepetition: Boolean

  def isRepetition: Boolean

  // to display message on game screen for both players
  lazy val gameMessage: Option[GameMessage] = None

  def end: Boolean

  def winner: Option[Player]

  def playable(strict: Boolean): Boolean

  val status: Option[Status]

  def resignStatus(player: Player): Status.type => Status

  def resignMatchStatus: Status.type => Status = _.ResignMatch

  // Transition only in backgammon (between points, and before the opening roll of a game).
  def phase: Phase = Phase.Playing

  // Backgammon: Some(p) = the points at stake if p lost now (from p's position); None = the
  // value of a point that has just ended, with situation.player as the loser.
  def pointValue(player: Option[Player]): Option[Int]

  def move(
      from: Pos,
      to: Pos,
      promotion: Option[PromotableRole] = None,
      finalSquare: Boolean = false,
      forbiddenUci: Option[List[String]] = None,
      captures: Option[List[Pos]] = None,
      partialCaptures: Boolean = false
  ): Validated[String, Move]

  def move(uci: Uci.Move): Validated[String, Move]

  def drop(role: Role, pos: Pos): Validated[String, Drop]

  def lift(pos: Pos): Validated[String, Lift]

  def pass: Validated[String, Pass]

  def selectSquares(squares: List[Pos]): Validated[String, SelectSquares]

  def diceRoll(dice: List[Int]): Validated[String, DiceRoll]

  def drawCounter(role: Role): Validated[String, DrawCounter] =
    sys.error("Can't draw a counter in this game logic")

  def canSwap: Boolean = false

  def canSwap2: Boolean = false

  def swap: Validated[String, Swap] = sys.error("Can't swap in this game logic")

  def swap2: Validated[String, Swap2] = sys.error("Can't swap2 in this game logic")

  def canOffer10: Boolean = false

  def offer10: Validated[String, Offer10] = sys.error("Can't offer10 in this game logic")

  def undo: Validated[String, Undo]

  def endTurn: Validated[String, EndTurn]

  def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction]

  def withVariant(variant: Variant): Situation

  def gameLogic: GameLogic

  // TODO: There is probably a better way to a more generalized version of this function ...
  def copy(board: Board): Situation

  // TODO: yup, still not typesafe
  def toChess: chess.Situation
  def toDraughts: draughts.Situation
  def toFairySF: fairysf.Situation
  def toSamurai: samurai.Situation
  def toTogyzkumalak: togyzkumalak.Situation
  def toGo: go.Situation
  def toBackgammon: backgammon.Situation
  def toAbalone: abalone.Situation
  def toDameo: dameo.Situation
  def toEntropy: entropy.Situation
  def toFiveInARow: fiveinarow.Situation
  def toYonkoma: yonkoma.Situation

}

object Situation {

  final case class Chess(s: chess.Situation)
      extends Situation(
        Board.Chess(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (p: chess.Pos, l: List[chess.Move]) =>
      (Pos.Chess(p), l.map(Move.Chess.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = s.check

    def checkSquare = s.checkSquare.map(Pos.Chess.apply)

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = s.threefoldRepetition

    def isRepetition: Boolean = s.threefoldRepetition

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: chess.Pos, l: List[chess.Pos]) => (Pos.Chess(p), l.map(Pos.Chess.apply))
    }

    def drops: Option[List[Pos]] = s.drops.map(_.map(Pos.Chess.apply))

    def dropsByRole: Option[Map[Role, List[Pos]]] =
      s.dropsByRole.map(_.map { case (r: chess.Role, p: List[chess.Pos]) =>
        (Role.ChessRole(r), p.map(Pos.Chess.apply))
      })

    // this is really inefficient but harder to otherwise generate for chess
    def dropsAsDrops: List[Drop] =
      dropsByRole
        .getOrElse(Map())
        .flatMap { case (role, listPos) =>
          // This technically should valid the drops
          // but I'm going to assume they're correct at this point
          // because they came from our move generation.
          // So if they don't validate, we just filter them out here.
          listPos.flatMap(drop(role, _).toOption)
        }
        .toList

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = nextTurn(actions)

    def canDrop: Boolean = s.canDrop

    def canOnlyDrop: Boolean = s.canOnlyDrop

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = s.canRollDice

    def canOnlyRollDice: Boolean = s.canRollDice

    def canUndo = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Chess(from), Pos.Chess(to)) =>
        s.move(from, to, promotion.map(_.toChess)).toEither.map(m => Move.Chess(m)).toValidated
      case _                                => sys.error("Not passed Chess objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.ChessMove(uci) => s.move(uci).toEither.map(m => Move.Chess(m)).toValidated
      case _                  => sys.error("Not passed Chess objects")
    }

    def drop(role: Role, pos: Pos): Validated[String, Drop] = (role, pos) match {
      case (Role.ChessRole(role), Pos.Chess(pos)) =>
        s.drop(role, pos).toEither.map(d => Drop.Chess(d)).toValidated
      case _                                      => sys.error("Not passed Chess objects")
    }

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for chess")

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for chess")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for chess")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      s.diceRoll(dice).map(dr => DiceRoll.Chess(dr))

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for chess")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for chess")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for chess")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Chess(variant) => Chess(s.withVariant(variant))
      case _                      => sys.error("Not passed Chess objects")
    }

    def unary_! : Situation = Chess(s.unary_!)

    def copy(board: Board): Situation = Chess(board match {
      case Board.Chess(board) => s.copy(board)
      case _                  => sys.error("Can't copy a chess situation with a non-chess board")
    })

    def gameLogic: GameLogic = GameLogic.Chess()

    def toChess        = s
    def toDraughts     = sys.error("Can't make draughts situation from chess situation")
    def toFairySF      = sys.error("Can't make fairysf situation from chess situation")
    def toSamurai      = sys.error("Can't make samurai situation from chess situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from chess situation")
    def toGo           = sys.error("Can't make go situation from chess situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from chess situation")
    def toAbalone      = sys.error("Can't make abalone situation from chess situation")
    def toDameo        = sys.error("Can't make dameo situation from chess situation")
    def toEntropy      = sys.error("Can't make entropy situation from chess situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from chess situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from chess situation")
  }

  final case class Draughts(s: draughts.Situation)
      extends Situation(
        Board.Draughts(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.validMoves.map {
      case (p: draughts.Pos, l: List[draughts.Move]) => (Pos.Draughts(p), l.map(Move.Draughts.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = false

    def checkSquare = None

    // TODO: we should be able to implement this in the same way chess etc as
    // validMoves now combines validMoves and validMovesFrom as it does in lila
    lazy val destinations: Map[Pos, List[Pos]] = Map()

    def drops: Option[List[Pos]] = None

    def dropsByRole: Option[Map[Role, List[Pos]]] = None

    def dropsAsDrops: List[Drop] = List.empty

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = false

    def canOnlyDrop: Boolean = false

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    // possibly need to do something for this
    def opponentHasInsufficientMaterial: Boolean = false

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = s.threefoldRepetition

    def isRepetition: Boolean = s.threefoldRepetition

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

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

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Draughts(from), Pos.Draughts(to)) =>
        s.move(
          from,
          to,
          promotion.map(_.toDraughts),
          finalSquare,
          forbiddenUci,
          draughtsCaptures(captures),
          partialCaptures
        ).toEither
          .map(m => Move.Draughts(m))
          .toValidated
      case _                                      => sys.error("Not passed Draughts objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.DraughtsMove(uci) => s.move(uci).toEither.map(m => Move.Draughts(m)).toValidated
      case _                     => sys.error("Not passed Draughts objects")
    }

    // todo convert these to validated error message?
    def drop(role: Role, pos: Pos): Validated[String, Drop] =
      sys.error("Can't do a Drop for draughts")

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for draughts")

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for draughts")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for draughts")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for draughts")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for draughts")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for draughts")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for draughts")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Draughts(variant) => Draughts(s.withVariant(variant))
      case _                         => sys.error("Not passed Draughts objects")
    }

    def unary_! : Situation = Draughts(s.unary_!)

    def copy(board: Board): Situation = Draughts(board match {
      case Board.Draughts(board) => s.copy(board)
      case _                     => sys.error("Can't copy a draughts situation with a non-draughts board")
    })

    def gameLogic: GameLogic = GameLogic.Draughts()

    def toDraughts     = s
    def toChess        = sys.error("Can't make chess situation from draughts situation")
    def toFairySF      = sys.error("Can't make fairysf situation from draughts situation")
    def toSamurai      = sys.error("Can't make samurai situation from draughts situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from draughts situation")
    def toGo           = sys.error("Can't make go situation from draughts situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from draughts situation")
    def toAbalone      = sys.error("Can't make abalone situation from draughts situation")
    def toDameo        = sys.error("Can't make dameo situation from draughts situation")
    def toEntropy      = sys.error("Can't make entropy situation from draughts situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from draughts situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from draughts situation")

  }

  final case class FairySF(s: fairysf.Situation)
      extends Situation(
        Board.FairySF(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (p: fairysf.Pos, l: List[fairysf.Move]) =>
      (Pos.FairySF(p), l.map(Move.FairySF.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = s.check

    def checkSquare = s.checkSquare.map(Pos.FairySF.apply)

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = s.threefoldRepetition

    def isRepetition: Boolean = s.threefoldRepetition

    override lazy val gameMessage: Option[GameMessage] = s.gameMessage

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: fairysf.Pos, l: List[fairysf.Pos]) => (Pos.FairySF(p), l.map(Pos.FairySF.apply))
    }

    def drops: Option[List[Pos]] = s.drops.map(_.map(Pos.FairySF.apply))

    def dropsByRole: Option[Map[Role, List[Pos]]] = s.dropsByRole.map(_.map {
      case (r: fairysf.Role, p: List[fairysf.Pos]) => (Role.FairySFRole(r), p.map(Pos.FairySF.apply))
    })

    def dropsAsDrops: List[Drop] = s.dropsAsDrops.map(Drop.FairySF.apply)

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = nextTurn(actions)

    def canDrop: Boolean = s.canDrop

    def canOnlyDrop: Boolean = s.canOnlyDrop

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.FairySF(from), Pos.FairySF(to)) =>
        s.move(from, to, promotion.map(_.toFairySF)).toEither.map(m => Move.FairySF(m)).toValidated
      case _                                    => sys.error("Not passed FairySF objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.FairySFMove(uci) => s.move(uci).toEither.map(m => Move.FairySF(m)).toValidated
      case _                    => sys.error("Not passed FairySF objects")
    }

    def drop(role: Role, pos: Pos): Validated[String, Drop] = (role, pos) match {
      case (Role.FairySFRole(role), Pos.FairySF(pos)) =>
        s.drop(role, pos).toEither.map(d => Drop.FairySF(d)).toValidated
      case _                                          => sys.error("Not passed FairySF objects")
    }

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for fairysf")

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for fairysf")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for fairysf")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for fairysf")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for fairysf")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for fairysf")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for fairysf")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.FairySF(variant) => FairySF(s.withVariant(variant))
      case _                        => sys.error("Not passed FairySF objects")
    }

    def unary_! : Situation = FairySF(s.unary_!)

    def copy(board: Board): Situation = FairySF(board match {
      case Board.FairySF(board) => s.copy(board)
      case _                    => sys.error("Can't copy a fairysf situation with a non-fairysf board")
    })

    def gameLogic: GameLogic = GameLogic.FairySF()

    def toFairySF      = s
    def toChess        = sys.error("Can't make chess situation from fairysf situation")
    def toDraughts     = sys.error("Can't make draughts situation from fairysf situation")
    def toSamurai      = sys.error("Can't make samurai situation from fairysf situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from fairysf situation")
    def toGo           = sys.error("Can't make go situation from fairysf situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from fairysf situation")
    def toAbalone      = sys.error("Can't make abalone situation from fairysf situation")
    def toDameo        = sys.error("Can't make dameo situation from fairysf situation")
    def toEntropy      = sys.error("Can't make entropy situation from fairysf situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from fairysf situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from fairysf situation")
  }

  final case class Samurai(s: samurai.Situation)
      extends Situation(
        Board.Samurai(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (p: samurai.Pos, l: List[samurai.Move]) =>
      (Pos.Samurai(p), l.map(Move.Samurai.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = false

    def isRepetition: Boolean = s.isRepetition

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: samurai.Pos, l: List[samurai.Pos]) => (Pos.Samurai(p), l.map(Pos.Samurai.apply))
    }

    def drops: Option[List[Pos]] = None

    def dropsByRole: Option[Map[Role, List[Pos]]] = None

    def dropsAsDrops: List[Drop] = List.empty

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = false

    def canOnlyDrop: Boolean = false

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def drop(role: Role, pos: Pos): Validated[String, Drop] =
      sys.error("Can't do a Drop for samurai")

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for samurai")

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for samurai")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for samurai")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for samurai")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for samurai")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for samurai")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for samurai")

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Samurai(from), Pos.Samurai(to)) =>
        s.move(from, to, promotion.map(_.toSamurai)).toEither.map(m => Move.Samurai(m)).toValidated
      case _                                    => sys.error("Not passed Samurai objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.SamuraiMove(uci) => s.move(uci).toEither.map(m => Move.Samurai(m)).toValidated
      case _                    => sys.error("Not passed Samurai objects")
    }

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Samurai(variant) => Samurai(s.withVariant(variant))
      case _                        => sys.error("Not passed Samurai objects")
    }

    def unary_! : Situation = Samurai(s.unary_!)

    def copy(board: Board): Situation = Samurai(board match {
      case Board.Samurai(board) => s.copy(board)
      case _                    => sys.error("Can't copy a samurai situation with a non-samurai board")
    })

    def gameLogic: GameLogic = GameLogic.Samurai()

    def toFairySF      = sys.error("Can't make fairysf situation from samurai situation")
    def toChess        = sys.error("Can't make chess situation from samurai situation")
    def toDraughts     = sys.error("Can't make draughts situation from samurai situation")
    def toSamurai      = s
    def toTogyzkumalak = sys.error("Can't make draughts situation from samurai situation")
    def toGo           = sys.error("Can't make go situation from samurai situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from samurai situation")
    def toAbalone      = sys.error("Can't make abalone situation from samurai situation")
    def toDameo        = sys.error("Can't make dameo situation from samurai situation")
    def toEntropy      = sys.error("Can't make entropy situation from samurai situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from samurai situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from samurai situation")
  }

  final case class Togyzkumalak(s: togyzkumalak.Situation)
      extends Situation(
        Board.Togyzkumalak(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map {
      case (p: togyzkumalak.Pos, l: List[togyzkumalak.Move]) =>
        (Pos.Togyzkumalak(p), l.map(Move.Togyzkumalak.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = false
    def isRepetition: Boolean        = false

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: togyzkumalak.Pos, l: List[togyzkumalak.Pos]) =>
        (Pos.Togyzkumalak(p), l.map(Pos.Togyzkumalak.apply))
    }

    def drops: Option[List[Pos]] = None

    def dropsByRole: Option[Map[Role, List[Pos]]] = None

    def dropsAsDrops: List[Drop] = List.empty

    def lifts: List[Lift] = s.lifts.values.toList.map(Lift.Togyzkumalak.apply)

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = false

    def canOnlyDrop: Boolean = false

    def canLift: Boolean = s.lifts.nonEmpty

    def canOnlyLift: Boolean = canLift && s.moves.isEmpty

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def drop(role: Role, pos: Pos): Validated[String, Drop] =
      sys.error("Can't do a Drop for togyzkumalak")

    def lift(pos: Pos): Validated[String, Lift] = pos match {
      case Pos.Togyzkumalak(pos) => s.lift(pos).toEither.map(l => Lift.Togyzkumalak(l)).toValidated
      case _                     => sys.error("Not passed Togyzkumalak objects")
    }

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for togyzkumalak")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for togyzkumalak")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for togyzkumalak")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for togyzkumalak")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for togyzkumalak")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for togyzkumalak")

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Togyzkumalak(from), Pos.Togyzkumalak(to)) =>
        s.move(from, to, promotion.map(_.toTogyzkumalak)).toEither.map(m => Move.Togyzkumalak(m)).toValidated
      case _                                              => sys.error("Not passed Togyzkumalak objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.TogyzkumalakMove(uci) => s.move(uci).toEither.map(m => Move.Togyzkumalak(m)).toValidated
      case _                         => sys.error("Not passed Togyzkumalak objects")
    }

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Togyzkumalak(variant) => Togyzkumalak(s.withVariant(variant))
      case _                             => sys.error("Not passed Togyzkumalak objects")
    }

    def unary_! : Situation = Togyzkumalak(s.unary_!)

    def copy(board: Board): Situation = Togyzkumalak(board match {
      case Board.Togyzkumalak(board) => s.copy(board)
      case _                         => sys.error("Can't copy a togyzkumalak situation with a non-togyzkumalak board")
    })

    def gameLogic: GameLogic = GameLogic.Togyzkumalak()

    def toFairySF      = sys.error("Can't make fairysf situation from togyzkumalak situation")
    def toChess        = sys.error("Can't make chess situation from togyzkumalak situation")
    def toDraughts     = sys.error("Can't make draughts situation from togyzkumalak situation")
    def toSamurai      = sys.error("Can't make samurai situation from togyzkumalak situation")
    def toTogyzkumalak = s
    def toGo           = sys.error("Can't make go situation from togyzkumalak situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from togyzkumalak situation")
    def toAbalone      = sys.error("Can't make abalone situation from togyzkumalak situation")
    def toDameo        = sys.error("Can't make dameo situation from togyzkumalak situation")
    def toEntropy      = sys.error("Can't make entropy situation from togyzkumalak situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from togyzkumalak situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from togyzkumalak situation")
  }

  final case class Go(s: go.Situation)
      extends Situation(
        Board.Go(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = Map.empty[Pos, List[Move]]

    def takebackable = s.takebackable

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = false

    def isRepetition: Boolean = s.isRepetition

    override lazy val gameMessage: Option[GameMessage] = s.gameMessage

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = Map.empty[Pos, List[Pos]]

    def drops: Option[List[Pos]] = s.drops.map(_.map(Pos.Go.apply))

    def dropsByRole: Option[Map[Role, List[Pos]]] = s.dropsByRole.map(_.map {
      case (r: go.Role, p: List[go.Pos]) => (Role.GoRole(r), p.map(Pos.Go.apply))
    })

    def dropsAsDrops: List[Drop] = s.dropsAsDrops.map(Drop.Go.apply)

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = pass.fold[List[Pass]](_ => List.empty, p => List(p))

    def selectSquaresAction: List[SelectSquares] =
      selectSquares(List[Pos]().empty)
        .fold[List[SelectSquares]](_ => List.empty, ss => List(ss))

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = s.canDrop

    def canOnlyDrop: Boolean = s.canOnlyDrop

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = sys.error("Can't do a move dest for go")

    def move(uci: Uci.Move): Validated[String, Move] = sys.error("Can't do a move dest for go")

    def drop(role: Role, pos: Pos): Validated[String, Drop] = (role, pos) match {
      case (Role.GoRole(role), Pos.Go(pos)) =>
        s.drop(role, pos).toEither.map(d => Drop.Go(d)).toValidated
      case _                                => sys.error("Not passed Go objects")
    }

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for go")

    def pass: Validated[String, Pass] = s.pass().toEither.map(p => Pass.Go(p)).toValidated

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      s.selectSquares(
        squares.map(p =>
          p match {
            case Pos.Go(p) => p
            case _         => sys.error("Not passed go pos")
          }
        )
      ).toEither
        .map(ss => SelectSquares.Go(ss))
        .toValidated

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for go")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for go")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for go")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do a CubeAction for go")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Go(variant) => Go(s.withVariant(variant))
      case _                   => sys.error("Not passed Go objects")
    }

    def unary_! : Situation = Go(s.unary_!)

    def copy(board: Board): Situation = Go(board match {
      case Board.Go(board) => s.copy(board)
      case _               => sys.error("Can't copy a go situation with a non-go board")
    })

    def gameLogic: GameLogic = GameLogic.Go()

    def toFairySF      = sys.error("Can't make fairysf situation from go situation")
    def toChess        = sys.error("Can't make chess situation from go situation")
    def toDraughts     = sys.error("Can't make draughts situation from go situation")
    def toSamurai      = sys.error("Can't make samurai situation from go situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from go situation")
    def toGo           = s
    def toBackgammon   = sys.error("Can't make backgammon situation from go situation")
    def toAbalone      = sys.error("Can't make abalone situation from go situation")
    def toDameo        = sys.error("Can't make dameo situation from go situation")
    def toEntropy      = sys.error("Can't make entropy situation from go situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from go situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from go situation")
  }

  final case class Backgammon(s: backgammon.Situation)
      extends Situation(
        Board.Backgammon(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] =
      s.moves.map { case (p: backgammon.Pos, l: List[backgammon.Move]) =>
        (Pos.Backgammon(p), l.map(Move.Backgammon.apply))
      }

    def takebackable = false

    def forcedAction: Option[Action] = s.forcedAction.map(Action.wrap)

    def forcedTurnAction: Option[Action] = s.forcedTurnAction.map(Action.wrap)

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = s.insufficientMaterialStatus

    def outOfTimeStatus: Status.type => Status = s.outOfTimeStatus

    def threefoldRepetition: Boolean = false
    def isRepetition: Boolean        = false

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: backgammon.Pos, l: List[backgammon.Pos]) => (Pos.Backgammon(p), l.map(Pos.Backgammon.apply))
    }

    def drops: Option[List[Pos]] = s.drops.map(_.map(Pos.Backgammon.apply))

    def dropsByRole: Option[Map[Role, List[Pos]]] =
      s.dropsByRole.map(_.map { case (r: backgammon.Role, p: List[backgammon.Pos]) =>
        (Role.BackgammonRole(r), p.map(Pos.Backgammon.apply))
      })

    def dropsAsDrops: List[Drop] = s.dropsAsDrops.map(Drop.Backgammon.apply)

    def lifts: List[Lift] = s.lifts.map(Lift.Backgammon.apply)

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = s.diceRolls.map(DiceRoll.Backgammon.apply)

    def undos: List[Undo] = s.undos.map(Undo.Backgammon.apply)

    def endTurns: List[EndTurn] = s.endTurns.map(EndTurn.Backgammon.apply)

    def cubeActions: List[CubeAction] = s.cubeActions.map(CubeAction.Backgammon.apply)

    lazy val validTurns: List[List[Action]] = s.validTurns.map(_.map(Action.wrap))

    def canDrop: Boolean = s.canDrop

    def canOnlyDrop: Boolean = s.canOnlyDrop

    def canLift: Boolean = s.canLift

    def canOnlyLift: Boolean = s.canOnlyLift

    def canRollDice: Boolean = s.canRollDice

    def canOnlyRollDice: Boolean = s.canOnlyRollDice

    def canUndo: Boolean = s.canUndo

    def canEndTurn: Boolean = s.canEndTurn

    def canOnlyEndTurn: Boolean = s.canOnlyEndTurn

    def canCubeAction: Boolean = s.canCubeAction

    def canOnlyCubeAction: Boolean = s.canOnlyCubeAction

    def drop(role: Role, pos: Pos): Validated[String, Drop] = (role, pos) match {
      case (Role.BackgammonRole(role), Pos.Backgammon(pos)) =>
        s.drop(role, pos).toEither.map(d => Drop.Backgammon(d)).toValidated
      case _                                                => sys.error("Not passed Backgammon objects")
    }

    def lift(pos: Pos): Validated[String, Lift] = pos match {
      case Pos.Backgammon(pos) => s.lift(pos).toEither.map(l => Lift.Backgammon(l)).toValidated
      case _                   => sys.error("Not passed Backgammon objects")
    }

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for backgammon")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for togyzkumalak")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      s.diceRoll(dice).map(dr => DiceRoll.Backgammon(dr))

    def undo: Validated[String, Undo] =
      s.undo.toEither.map(u => Undo.Backgammon(u)).toValidated

    def endTurn: Validated[String, EndTurn] =
      s.endTurn.toEither.map(et => EndTurn.Backgammon(et)).toValidated

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      interaction match {
        case CubeInteraction.Backgammon(interaction) =>
          s.cubeAction(interaction).toEither.map(ca => CubeAction.Backgammon(ca)).toValidated
      }

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = s.resignStatus(player)

    def pointValue(player: Option[Player]): Option[Int] =
      Some(player.fold(s.pointValue)(p => s.pointValue(p)))

    override def phase: Phase = s.phase

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Backgammon(from), Pos.Backgammon(to)) =>
        s.move(from, to).toEither.map(m => Move.Backgammon(m)).toValidated
      case _                                          => sys.error("Not passed Backgammon objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.BackgammonMove(uci) => s.move(uci).toEither.map(m => Move.Backgammon(m)).toValidated
      case _                       => sys.error("Not passed Backgammon objects")
    }

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Backgammon(variant) => Backgammon(s.withVariant(variant))
      case _                           => sys.error("Not passed Backgammon objects")
    }

    def unary_! : Situation = Backgammon(s.unary_!)

    def copy(board: Board): Situation = Backgammon(board match {
      case Board.Backgammon(board) => s.copy(board)
      case _                       => sys.error("Can't copy a backgammon situation with a non-backgammon board")
    })

    def gameLogic: GameLogic = GameLogic.Backgammon()

    def toFairySF      = sys.error("Can't make fairysf situation from backgammon situation")
    def toChess        = sys.error("Can't make chess situation from backgammon situation")
    def toDraughts     = sys.error("Can't make draughts situation from backgammon situation")
    def toSamurai      = sys.error("Can't make samurai situation from backgammon situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from backgammon situation")
    def toGo           = sys.error("Can't make go situation from backgammon situation")
    def toBackgammon   = s
    def toAbalone      = sys.error("Can't make abalone situation from backgammon situation")
    def toDameo        = sys.error("Can't make dameo situation from backgammon situation")
    def toEntropy      = sys.error("Can't make entropy situation from backgammon situation")
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from backgammon situation")
    def toYonkoma      = sys.error("Can't make yonkoma situation from backgammon situation")
  }

  // why are all of these overrides?
  final case class Abalone(s: abalone.Situation)
      extends Situation(
        Board.Abalone(s.board),
        s.player
      ) {
    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (p: abalone.Pos, l: List[abalone.Move]) =>
      (Pos.Abalone(p), l.map(Move.Abalone.apply))
    }

    override def takebackable = true

    override def forcedAction: Option[Action] = None

    override def forcedTurnAction: Option[Action] = None

    override lazy val check: Boolean = false

    override def checkSquare = None

    override def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    override def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    override def outOfTimeStatus: Status.type => Status = _.Outoftime

    override def threefoldRepetition: Boolean = false
    override def isRepetition: Boolean        = false

    override def end: Boolean = s.end

    override def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: abalone.Pos, l: List[abalone.Pos]) => (Pos.Abalone(p), l.map(Pos.Abalone.apply))
    }

    override def drops: Option[List[Pos]] = None

    override def dropsByRole: Option[Map[Role, List[Pos]]] = None

    override def dropsAsDrops: List[Drop] = List.empty

    override def lifts: List[Lift] = List.empty

    override def passes: List[Pass] = List.empty

    override def selectSquaresAction: List[SelectSquares] = List.empty

    override def diceRolls: List[DiceRoll] = List.empty

    override def undos: List[Undo] = List.empty

    override def endTurns: List[EndTurn] = List.empty

    override def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = nextTurn(actions)

    override def canDrop: Boolean = false

    override def canOnlyDrop: Boolean = false

    override def canLift: Boolean = false

    override def canOnlyLift: Boolean = false

    override def canRollDice: Boolean = false

    override def canOnlyRollDice: Boolean = false

    override def canUndo: Boolean = false

    override def canEndTurn: Boolean = false

    override def canOnlyEndTurn: Boolean = false

    override def canCubeAction: Boolean = false

    override def canOnlyCubeAction: Boolean = false

    override def drop(role: Role, pos: Pos): Validated[String, Drop] =
      sys.error("Can't do a Drop for abalone")

    override def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for abalone")

    override def pass: Validated[String, Pass] = sys.error("Can't do a Pass for abalone")

    override def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for togyzkumalak")

    override def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for abalone")

    override def undo: Validated[String, Undo] = sys.error("Can't do Undo for abalone")

    override def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for abalone")

    override def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for abalone")

    override def playable(strict: Boolean): Boolean = s.playable(strict)

    override val status: Option[Status] = s.status

    override def resignStatus(player: Player): Status.type => Status = _.Resign

    override def pointValue(player: Option[Player]): Option[Int] = None

    override def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Abalone(from), Pos.Abalone(to)) =>
        s.move(from, to).toEither.map(m => Move.Abalone(m)).toValidated
      case _                                    => sys.error("Not passed Abalone objects")
    }

    override def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.AbaloneMove(uci) => s.move(uci).toEither.map(m => Move.Abalone(m)).toValidated
      case _                    => sys.error("Not passed Abalone objects")
    }

    override def withVariant(variant: Variant): Situation = variant match {
      case Variant.Abalone(variant) => Abalone(s.withVariant(variant))
      case _                        => sys.error("Not passed Abalone objects")
    }

    def unary_! : Situation = Abalone(s.unary_!)

    override def copy(board: Board): Situation = Abalone(board match {
      case Board.Abalone(board) => s.copy(board)
      case _                    => sys.error("Can't copy an abalone situation with a non-abalone board")
    })

    override def gameLogic: GameLogic = GameLogic.Abalone()

    override def toFairySF      = sys.error("Can't make fairysf situation from abalone situation")
    override def toChess        = sys.error("Can't make chess situation from abalone situation")
    override def toDraughts     = sys.error("Can't make draughts situation from abalone situation")
    override def toSamurai      = sys.error("Can't make samurai situation from abalone situation")
    override def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from abalone situation")
    override def toGo           = sys.error("Can't make go situation from abalone situation")
    override def toBackgammon   = sys.error("Can't make backgammon situation from abalone situation")
    override def toAbalone      = s
    override def toDameo        = sys.error("Can't make dameo situation from abalone situation")
    override def toEntropy      = sys.error("Can't make entropy situation from abalone situation")
    override def toFiveInARow   = sys.error("Can't make fiveinarow situation from abalone situation")
    override def toYonkoma      = sys.error("Can't make yonkoma situation from abalone situation")
  }

  final case class Dameo(s: dameo.Situation)
      extends Situation(
        Board.Dameo(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (p: dameo.Pos, l: List[dameo.Move]) =>
      (Pos.Dameo(p), l.map(Move.Dameo.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = s.opponentHasInsufficientMaterial

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = false
    def isRepetition: Boolean        = false

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map {
      case (p: dameo.Pos, l: List[dameo.Pos]) => (Pos.Dameo(p), l.map(Pos.Dameo.apply))
    }

    def drops: Option[List[Pos]] = None

    def dropsByRole: Option[Map[Role, List[Pos]]] = None

    def dropsAsDrops: List[Drop] = List.empty

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = nextTurn(actions)

    def canDrop: Boolean = false

    def canOnlyDrop: Boolean = false

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def drop(role: Role, pos: Pos): Validated[String, Drop] =
      sys.error("Can't do a Drop for dameo")

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for dameo")

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for dameo")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquare for togyzkumalak")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for dameo")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for dameo")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for dameo")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do CubeAction for dameo")

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Dameo(from), Pos.Dameo(to)) =>
        s.move(from, to).toEither.map(m => Move.Dameo(m)).toValidated
      case _                                => sys.error("Not passed Dameo objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.DameoMove(uci) => s.move(uci).toEither.map(m => Move.Dameo(m)).toValidated
      case _                  => sys.error("Not passed Dameo objects")
    }

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Dameo(variant) => Dameo(s.withVariant(variant))
      case _                      => sys.error("Not passed Dameo objects")
    }

    def unary_! : Situation = Dameo(s.unary_!)

    def copy(board: Board): Situation = Dameo(board match {
      case Board.Dameo(board) => s.copy(board)
      case _                  => sys.error("Can't copy a dameo situation with a non-dameo board")
    })

    def gameLogic: GameLogic = GameLogic.Dameo()

    def toFairySF      = sys.error("Can't make fairysf situation from dameo situation")
    def toChess        = sys.error("Can't make chess situation from dameo situation")
    def toDraughts     = sys.error("Can't make draughts situation from dameo situation")
    def toSamurai      = sys.error("Can't make samurai situation from dameo situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from dameo situation")
    def toGo           = sys.error("Can't make go situation from dameo situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from dameo situation")
    def toAbalone      = sys.error("Can't make abalone situation from dameo situation")
    def toDameo        = s
    def toEntropy      = sys.error("Can't make an entropy object from a dameo object")
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from a dameo object")
    def toYonkoma      = sys.error("Can't make yonkoma situation from dameo situation")
  }

  final case class Entropy(s: entropy.Situation)
      extends Situation(
        Board.Entropy(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (pos, moves) =>
      (Pos.Entropy(pos), moves.map(Move.Entropy.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    override def flaggedAction: Option[Action] = s.flaggedAction.map(Action.wrap)

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = false

    def insufficientMaterialStatus: Status.type => Status = _.VariantEnd

    // running out of time never ends a game of entropy; it only removes choice
    def outOfTimeStatus: Status.type => Status = _.VariantEnd

    def threefoldRepetition: Boolean = false

    def isRepetition: Boolean = false

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map { case (pos, dests) =>
      (Pos.Entropy(pos), dests.map(Pos.Entropy.apply))
    }

    def drops: Option[List[Pos]] = s.drops.map(_.map(Pos.Entropy.apply))

    def dropsByRole: Option[Map[Role, List[Pos]]] = Some(
      s.dropsAsDrops
        .groupBy(_.piece.role)
        .map { case (r, ds) => (Role.EntropyRole(r): Role, ds.map(d => Pos.Entropy(d.pos): Pos)) }
    )

    def dropsAsDrops: List[Drop] = s.dropsAsDrops.map(Drop.Entropy.apply)

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = pass.fold[List[Pass]](_ => List.empty, p => List(p))

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    override def drawCounters: List[DrawCounter] =
      if (s.canDraw)
        s.board.variant
          .randomDraw(s)
          .fold[List[DrawCounter]](
            _ => List.empty,
            dc => List(DrawCounter.Entropy(dc))
          )
      else List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = s.isChaos && !s.mustDraw && !s.end

    def canOnlyDrop: Boolean = canDrop

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] =
      player.map(p => s.score(p))

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Entropy(from), Pos.Entropy(to)) =>
        s.move(from, to).toEither.map(m => Move.Entropy(m)).toValidated
      case _                                    => sys.error("Not passed Entropy objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.EntropyMove(uci) => s.move(uci).toEither.map(m => Move.Entropy(m)).toValidated
      case _                    => sys.error("Not passed Entropy objects")
    }

    def drop(role: Role, pos: Pos): Validated[String, Drop] = (role, pos) match {
      case (Role.EntropyRole(role), Pos.Entropy(pos)) =>
        s.drop(role, pos).toEither.map(d => Drop.Entropy(d)).toValidated
      case _                                          => sys.error("Not passed Entropy objects")
    }

    override def drawCounter(role: Role): Validated[String, DrawCounter] = role match {
      case Role.EntropyRole(role) =>
        s.drawCounter(role).toEither.map(dc => DrawCounter.Entropy(dc)).toValidated
      case _                      => sys.error("Not passed Entropy objects")
    }

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for entropy")

    def pass: Validated[String, Pass] = s.pass().toEither.map(p => Pass.Entropy(p)).toValidated

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquares for entropy")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for entropy")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for entropy")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for entropy")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do a CubeAction for entropy")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Entropy(variant) => Entropy(s.withVariant(variant))
      case _                        => sys.error("Not passed Entropy objects")
    }

    def unary_! : Situation = Entropy(s.unary_!)

    def copy(board: Board): Situation = Entropy(board match {
      case Board.Entropy(board) => s.copy(board)
      case _                    => sys.error("Can't copy an entropy situation with a non-entropy board")
    })

    def gameLogic: GameLogic = GameLogic.Entropy()

    def toChess        = sys.error("Can't make chess situation from entropy situation")
    def toDraughts     = sys.error("Can't make draughts situation from entropy situation")
    def toFairySF      = sys.error("Can't make fairysf situation from entropy situation")
    def toSamurai      = sys.error("Can't make samurai situation from entropy situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from entropy situation")
    def toGo           = sys.error("Can't make go situation from entropy situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from entropy situation")
    def toAbalone      = sys.error("Can't make abalone situation from entropy situation")
    def toDameo        = sys.error("Can't make dameo situation from entropy situation")
    def toEntropy      = s
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma      = sys.error("Can't make yonkoma situation from entropy situation")
  }

  final case class FiveInARow(s: fiveinarow.Situation)
      extends Situation(
        Board.FiveInARow(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = Map.empty

    def takebackable = true

    def forcedAction: Option[Action] = None

    def forcedTurnAction: Option[Action] = None

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = false

    def insufficientMaterialStatus: Status.type => Status = _.Draw

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = false

    def isRepetition: Boolean = false

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = Map.empty

    def drops: Option[List[Pos]] = s.drops.map(_.map(Pos.FiveInARow.apply))

    def dropsByRole: Option[Map[Role, List[Pos]]] = Some(
      s.dropsAsDrops
        .groupBy(_.piece.role)
        .map { case (r, ds) => (Role.FiveInARowRole(r): Role, ds.map(d => Pos.FiveInARow(d.pos): Pos)) }
    )

    def dropsAsDrops: List[Drop] = s.dropsAsDrops.map(Drop.FiveInARow.apply)

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = List.empty

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    override def swaps: List[Swap] = swap.fold[List[Swap]](_ => List.empty, List(_))

    override def swap2s: List[Swap2] = swap2.fold[List[Swap2]](_ => List.empty, List(_))

    override def offer10s: List[Offer10] = offer10.fold[List[Offer10]](_ => List.empty, List(_))

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = s.drops.exists(_.nonEmpty)

    def canOnlyDrop: Boolean = canDrop && !s.canSwap && !s.canOffer10

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    override def canSwap: Boolean = s.canSwap

    override def canSwap2: Boolean = s.canSwap2

    override def canOffer10: Boolean = s.canOffer10

    override lazy val gameMessage: Option[GameMessage] = s.gameMessage

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = sys.error("Can't move a stone in fiveinarow")

    def move(uci: Uci.Move): Validated[String, Move] = sys.error("Can't move a stone in fiveinarow")

    def drop(role: Role, pos: Pos): Validated[String, Drop] = (role, pos) match {
      case (Role.FiveInARowRole(role), Pos.FiveInARow(pos)) =>
        s.drop(role, pos).toEither.map(d => Drop.FiveInARow(d)).toValidated
      case _                                                => sys.error("Not passed FiveInARow objects")
    }

    override def swap: Validated[String, Swap] =
      s.swap().toEither.map(sw => Swap.FiveInARow(sw)).toValidated

    override def swap2: Validated[String, Swap2] =
      s.swap2().toEither.map(sw => Swap2.FiveInARow(sw)).toValidated

    override def offer10: Validated[String, Offer10] =
      s.offer10().toEither.map(o => Offer10.FiveInARow(o)).toValidated

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for fiveinarow")

    def pass: Validated[String, Pass] = sys.error("Can't do a Pass for fiveinarow")

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquares for fiveinarow")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for fiveinarow")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for fiveinarow")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for fiveinarow")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do a CubeAction for fiveinarow")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.FiveInARow(variant) => FiveInARow(s.withVariant(variant))
      case _                           => sys.error("Not passed FiveInARow objects")
    }

    def unary_! : Situation = FiveInARow(s.unary_!)

    def copy(board: Board): Situation = FiveInARow(board match {
      case Board.FiveInARow(board) => s.copy(board)
      case _                       => sys.error("Can't copy a fiveinarow situation with a non-fiveinarow board")
    })

    def gameLogic: GameLogic = GameLogic.FiveInARow()

    def toChess        = sys.error("Can't make chess situation from fiveinarow situation")
    def toDraughts     = sys.error("Can't make draughts situation from fiveinarow situation")
    def toFairySF      = sys.error("Can't make fairysf situation from fiveinarow situation")
    def toSamurai      = sys.error("Can't make samurai situation from fiveinarow situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from fiveinarow situation")
    def toGo           = sys.error("Can't make go situation from fiveinarow situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from fiveinarow situation")
    def toAbalone      = sys.error("Can't make abalone situation from fiveinarow situation")
    def toDameo        = sys.error("Can't make dameo situation from fiveinarow situation")
    def toEntropy      = sys.error("Can't make entropy situation from fiveinarow situation")
    def toFiveInARow   = s
    def toYonkoma      = sys.error("Can't make yonkoma situation from fiveinarow situation")
  }

  final case class Yonkoma(s: yonkoma.Situation)
      extends Situation(
        Board.Yonkoma(s.board),
        s.player
      ) {

    lazy val moves: Map[Pos, List[Move]] = s.moves.map { case (pos, moves) =>
      (Pos.Yonkoma(pos), moves.map(Move.Yonkoma.apply))
    }

    def takebackable = true

    def forcedAction: Option[Action] = s.forcedAction.map(Action.wrap)

    def forcedTurnAction: Option[Action] = s.forcedTurnAction.map(Action.wrap)

    lazy val check: Boolean = false

    def checkSquare = None

    def opponentHasInsufficientMaterial: Boolean = false

    def insufficientMaterialStatus: Status.type => Status = _.Outoftime

    def outOfTimeStatus: Status.type => Status = _.Outoftime

    def threefoldRepetition: Boolean = false

    def isRepetition: Boolean = false

    def end: Boolean = s.end

    def winner: Option[Player] = s.winner

    lazy val destinations: Map[Pos, List[Pos]] = s.destinations.map { case (pos, dests) =>
      (Pos.Yonkoma(pos), dests.map(Pos.Yonkoma.apply))
    }

    def drops: Option[List[Pos]] = None

    def dropsByRole: Option[Map[Role, List[Pos]]] = None

    def dropsAsDrops: List[Drop] = List.empty

    def lifts: List[Lift] = List.empty

    def passes: List[Pass] = pass.fold[List[Pass]](_ => List.empty, p => List(p))

    def selectSquaresAction: List[SelectSquares] = List.empty

    def diceRolls: List[DiceRoll] = List.empty

    def undos: List[Undo] = List.empty

    def endTurns: List[EndTurn] = List.empty

    def cubeActions: List[CubeAction] = List.empty

    lazy val validTurns: List[List[Action]] = List(actions)

    def canDrop: Boolean = false

    def canOnlyDrop: Boolean = false

    def canLift: Boolean = false

    def canOnlyLift: Boolean = false

    def canRollDice: Boolean = false

    def canOnlyRollDice: Boolean = false

    def canUndo: Boolean = false

    def canEndTurn: Boolean = false

    def canOnlyEndTurn: Boolean = false

    def canCubeAction: Boolean = false

    def canOnlyCubeAction: Boolean = false

    def playable(strict: Boolean): Boolean = s.playable(strict)

    val status: Option[Status] = s.status

    def resignStatus(player: Player): Status.type => Status = _.Resign

    def pointValue(player: Option[Player]): Option[Int] = None

    def move(
        from: Pos,
        to: Pos,
        promotion: Option[PromotableRole] = None,
        finalSquare: Boolean = false,
        forbiddenUci: Option[List[String]] = None,
        captures: Option[List[Pos]] = None,
        partialCaptures: Boolean = false
    ): Validated[String, Move] = (from, to) match {
      case (Pos.Yonkoma(from), Pos.Yonkoma(to)) =>
        s.move(from, to).toEither.map(m => Move.Yonkoma(m)).toValidated
      case _                                    => sys.error("Not passed Yonkoma objects")
    }

    def move(uci: Uci.Move): Validated[String, Move] = uci match {
      case Uci.YonkomaMove(uci) => s.move(uci).toEither.map(m => Move.Yonkoma(m)).toValidated
      case _                    => sys.error("Not passed Yonkoma objects")
    }

    def drop(role: Role, pos: Pos): Validated[String, Drop] = sys.error("Can't do a Drop for yonkoma")

    def lift(pos: Pos): Validated[String, Lift] = sys.error("Can't do a Lift for yonkoma")

    def pass: Validated[String, Pass] = s.pass().toEither.map(p => Pass.Yonkoma(p)).toValidated

    def selectSquares(squares: List[Pos]): Validated[String, SelectSquares] =
      sys.error("Can't do a SelectSquares for yonkoma")

    def diceRoll(dice: List[Int]): Validated[String, DiceRoll] =
      sys.error("Can't do a DiceRoll for yonkoma")

    def undo: Validated[String, Undo] = sys.error("Can't do Undo for yonkoma")

    def endTurn: Validated[String, EndTurn] = sys.error("Can't do EndTurn for yonkoma")

    def cubeAction(interaction: CubeInteraction): Validated[String, CubeAction] =
      sys.error("Can't do a CubeAction for yonkoma")

    def withVariant(variant: Variant): Situation = variant match {
      case Variant.Yonkoma(variant) => Yonkoma(s.withVariant(variant))
      case _                        => sys.error("Not passed Yonkoma objects")
    }

    def unary_! : Situation = Yonkoma(s.unary_!)

    def copy(board: Board): Situation = Yonkoma(board match {
      case Board.Yonkoma(board) => s.copy(board)
      case _                    => sys.error("Can't copy a yonkoma situation with a non-yonkoma board")
    })

    def gameLogic: GameLogic = GameLogic.Yonkoma()

    def toChess        = sys.error("Can't make chess situation from yonkoma situation")
    def toDraughts     = sys.error("Can't make draughts situation from yonkoma situation")
    def toFairySF      = sys.error("Can't make fairysf situation from yonkoma situation")
    def toSamurai      = sys.error("Can't make samurai situation from yonkoma situation")
    def toTogyzkumalak = sys.error("Can't make togyzkumalak situation from yonkoma situation")
    def toGo           = sys.error("Can't make go situation from yonkoma situation")
    def toBackgammon   = sys.error("Can't make backgammon situation from yonkoma situation")
    def toAbalone      = sys.error("Can't make abalone situation from yonkoma situation")
    def toDameo        = sys.error("Can't make dameo situation from yonkoma situation")
    def toEntropy      = sys.error("Can't make entropy situation from yonkoma situation")
    def toYonkoma      = s
    def toFiveInARow   = sys.error("Can't make fiveinarow situation from yonkoma situation")
  }

  def apply(lib: GameLogic, board: Board, player: Player): Situation = (lib, board) match {
    case (GameLogic.Draughts(), Board.Draughts(board))         => Draughts(draughts.Situation(board, player))
    case (GameLogic.Chess(), Board.Chess(board))               => Chess(chess.Situation(board, player))
    case (GameLogic.FairySF(), Board.FairySF(board))           => FairySF(fairysf.Situation(board, player))
    case (GameLogic.Samurai(), Board.Samurai(board))           => Samurai(samurai.Situation(board, player))
    case (GameLogic.Togyzkumalak(), Board.Togyzkumalak(board)) =>
      Togyzkumalak(togyzkumalak.Situation(board, player))
    case (GameLogic.Go(), Board.Go(board))                     => Go(go.Situation(board, player))
    case (GameLogic.Backgammon(), Board.Backgammon(board))     => Backgammon(backgammon.Situation(board, player))
    case (GameLogic.Abalone(), Board.Abalone(board))           => Abalone(abalone.Situation(board, player))
    case (GameLogic.Dameo(), Board.Dameo(board))               => Dameo(dameo.Situation(board, player))
    case (GameLogic.Entropy(), Board.Entropy(board))           => Entropy(entropy.Situation(board, player))
    case (GameLogic.FiveInARow(), Board.FiveInARow(board))     => FiveInARow(fiveinarow.Situation(board, player))
    case (GameLogic.Yonkoma(), Board.Yonkoma(board))           => Yonkoma(yonkoma.Situation(board, player))
    case _                                                     => sys.error("Mismatched gamelogic types 3")
  }

  def apply(lib: GameLogic, variant: Variant): Situation = (lib, variant) match {
    case (GameLogic.Draughts(), Variant.Draughts(variant))         => Draughts(draughts.Situation.apply(variant))
    case (GameLogic.Chess(), Variant.Chess(variant))               => Chess(chess.Situation.apply(variant))
    case (GameLogic.FairySF(), Variant.FairySF(variant))           => FairySF(fairysf.Situation.apply(variant))
    case (GameLogic.Samurai(), Variant.Samurai(variant))           => Samurai(samurai.Situation.apply(variant))
    case (GameLogic.Togyzkumalak(), Variant.Togyzkumalak(variant)) =>
      Togyzkumalak(togyzkumalak.Situation.apply(variant))
    case (GameLogic.Go(), Variant.Go(variant))                     => Go(go.Situation.apply(variant))
    case (GameLogic.Backgammon(), Variant.Backgammon(variant))     =>
      Backgammon(backgammon.Situation.apply(variant))
    case (GameLogic.Abalone(), Variant.Abalone(variant))           =>
      Abalone(abalone.Situation.apply(variant))
    case (GameLogic.Dameo(), Variant.Dameo(variant))               =>
      Dameo(dameo.Situation.apply(variant))
    case (GameLogic.Entropy(), Variant.Entropy(variant))           =>
      Entropy(entropy.Situation.apply(variant))
    case (GameLogic.FiveInARow(), Variant.FiveInARow(variant))     =>
      FiveInARow(fiveinarow.Situation.apply(variant))
    case (GameLogic.Yonkoma(), Variant.Yonkoma(variant))           =>
      Yonkoma(yonkoma.Situation.apply(variant))
    case _                                                         => sys.error("Mismatched gamelogic types 4")
  }

  def wrap(s: chess.Situation)        = Chess(s)
  def wrap(s: draughts.Situation)     = Draughts(s)
  def wrap(s: fairysf.Situation)      = FairySF(s)
  def wrap(s: samurai.Situation)      = Samurai(s)
  def wrap(s: togyzkumalak.Situation) = Togyzkumalak(s)
  def wrap(s: go.Situation)           = Go(s)
  def wrap(s: backgammon.Situation)   = Backgammon(s)
  def wrap(s: abalone.Situation)      = Abalone(s)
  def wrap(s: dameo.Situation)        = Dameo(s)
  def wrap(s: yonkoma.Situation)      = Yonkoma(s)
}

sealed abstract class GameMessage(val translationString: String)
object GameMessage {
  case object PerpetualWarning       extends GameMessage("perpetualWarning")
  case object SubsequentPassWarning  extends GameMessage("subsequentPassWarning")
  case object ForbiddenActionWarning extends GameMessage("forbiddenActionWarning")
}
