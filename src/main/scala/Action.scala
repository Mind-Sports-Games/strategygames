package strategygames

import strategygames.format.Uci

abstract class Action(
    situationBefore: Situation
) {
  def situationAfter: Situation
  // def finalizeAfter: Board //this can be added once draughts has been refactored (removing the input finalSquare)
  def before   = situationBefore.board
  def endsTurn = situationBefore.player != situationAfter.player

  def player: Player
  def toUci: Uci

  def toChess: chess.Action
  def toDraughts: draughts.Action
  def toFairySF: fairysf.Action
  def toSamurai: samurai.Action
  def toTogyzkumalak: togyzkumalak.Action
  def toGo: go.Action
  def toBackgammon: backgammon.Action
  def toAbalone: abalone.Action
  def toDameo: dameo.Action
  def toEntropy: entropy.Action
  def toFiveInARow: fiveinarow.Action
  def toYonkoma: yonkoma.Action
}

object Action {
  def wrap(action: chess.Action): Action = action match {
    case m: chess.Move => Move.Chess(m)
    case d: chess.Drop => Drop.Chess(d)
  }

  def wrap(action: draughts.Action): Action = action match {
    case m: draughts.Move => Move.Draughts(m)
  }

  def wrap(action: fairysf.Action): Action = action match {
    case m: fairysf.Move => Move.FairySF(m)
    case d: fairysf.Drop => Drop.FairySF(d)
  }

  def wrap(action: samurai.Action): Action = action match {
    case m: samurai.Move => Move.Samurai(m)
  }

  def wrap(action: togyzkumalak.Action): Action = action match {
    case m: togyzkumalak.Move => Move.Togyzkumalak(m)
    case l: togyzkumalak.Lift => Lift.Togyzkumalak(l)
  }

  def wrap(action: go.Action): Action = action match {
    case d: go.Drop           => Drop.Go(d)
    case p: go.Pass           => Pass.Go(p)
    case ss: go.SelectSquares => SelectSquares.Go(ss)
  }

  def wrap(action: backgammon.Action): Action = action match {
    case m: backgammon.Move        => Move.Backgammon(m)
    case d: backgammon.Drop        => Drop.Backgammon(d)
    case l: backgammon.Lift        => Lift.Backgammon(l)
    case dr: backgammon.DiceRoll   => DiceRoll.Backgammon(dr)
    case et: backgammon.EndTurn    => EndTurn.Backgammon(et)
    case u: backgammon.Undo        => Undo.Backgammon(u)
    case ca: backgammon.CubeAction => CubeAction.Backgammon(ca)
  }

  def wrap(action: abalone.Action): Action = action match {
    case m: abalone.Move => Move.Abalone(m)
  }

  def wrap(action: dameo.Action): Action = action match {
    case m: dameo.Move => Move.Dameo(m)
  }

  def wrap(action: entropy.Action): Action = action match {
    case m: entropy.Move         => Move.Entropy(m)
    case d: entropy.Drop         => Drop.Entropy(d)
    case p: entropy.Pass         => Pass.Entropy(p)
    case dc: entropy.DrawCounter => DrawCounter.Entropy(dc)
  }

  def wrap(action: fiveinarow.Action): Action = action match {
    case d: fiveinarow.Drop    => Drop.FiveInARow(d)
    case s: fiveinarow.Swap    => Swap.FiveInARow(s)
    case s2: fiveinarow.Swap2  => Swap2.FiveInARow(s2)
    case o: fiveinarow.Offer10 => Offer10.FiveInARow(o)
  }

  def wrap(action: yonkoma.Action): Action = action match {
    case m: yonkoma.Move => Move.Yonkoma(m)
    case p: yonkoma.Pass => Pass.Yonkoma(p)
  }

  def toChess(action: Action): chess.Action = action match {
    case Move.Chess(m) => m
    case Drop.Chess(d) => d
    case _             => sys.error("Expecting a chess action e.g. move or drop")
  }

  def toDraughts(action: Action): draughts.Move = action match {
    case Move.Draughts(m) => m
    case _                => sys.error("Expecting a draughts action e.g. move")
  }

  def toFairySF(action: Action): fairysf.Action = action match {
    case Move.FairySF(m) => m
    case Drop.FairySF(d) => d
    case _               => sys.error("Expecting a fairysf action e.g. move or drop")
  }

  def toSamurai(action: Action): samurai.Move = action match {
    case Move.Samurai(m) => m
    case _               => sys.error("Expecting a samurai action e.g. move")
  }

  def toTogyzkumalak(action: Action): togyzkumalak.Action = action match {
    case Move.Togyzkumalak(m) => m
    case Lift.Togyzkumalak(l) => l
    case _                    => sys.error("Expecting a togyzkumalak action e.g. move or lift")
  }

  def toGo(action: Action): go.Action = action match {
    case Drop.Go(d)           => d
    case Pass.Go(p)           => p
    case SelectSquares.Go(ss) => ss
    case _                    => sys.error("Expecting a go action e.g. drop or pass or SelectSquares")
  }

  def toBackgammon(action: Action): backgammon.Action = action match {
    case Move.Backgammon(m)      => m
    case Drop.Backgammon(d)      => d
    case Lift.Backgammon(l)      => l
    case DiceRoll.Backgammon(dr) => dr
    case EndTurn.Backgammon(et)  => et
    case _                       => sys.error("Expecting a backgammon action e.g. move, drop, lift, diceroll or endTurn")
  }

  def toAbalone(action: Action): abalone.Move = action match {
    case Move.Abalone(m) => m
    case _               => sys.error("Expecting an abalone action e.g. move")
  }

  def toDameo(action: Action): dameo.Move = action match {
    case Move.Dameo(m) => m
    case _             => sys.error("Expecting a dameo action e.g. move")
  }

  def toEntropy(action: Action): entropy.Action = action match {
    case Move.Entropy(m)         => m
    case Drop.Entropy(d)         => d
    case Pass.Entropy(p)         => p
    case DrawCounter.Entropy(dc) => dc
    case _                       =>
      sys.error("Expecting an entropy action e.g. move, drop, pass or drawCounter")
  }

  def toFiveInARow(action: Action): fiveinarow.Action = action match {
    case Drop.FiveInARow(d)    => d
    case Swap.FiveInARow(s)    => s
    case Swap2.FiveInARow(s2)  => s2
    case Offer10.FiveInARow(o) => o
    case _                     => sys.error("Expecting a fiveinarow action e.g. drop, swap or swap2")
  }

  def toYonkoma(action: Action): yonkoma.Action = action match {
    case Move.Yonkoma(m) => m
    case Pass.Yonkoma(p) => p
    case _               => sys.error("Expecting a yonkoma action e.g. move or pass")
  }

}
