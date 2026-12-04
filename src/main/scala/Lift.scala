package strategygames

import strategygames.format.Uci

sealed abstract class Lift(
    val pos: Pos,
    val situationBefore: Situation,
    val after: Board,
    val autoEndTurn: Boolean,
    val metrics: MoveMetrics = MoveMetrics()
) extends Action(situationBefore) {

  def situationAfter: Situation

  def finalizeAfter: Board

  def player = situationBefore.player

  def toUci: Uci.Lift

  override def toString: String

  // TODO: Yup, still not type safe. :D
  def toTogyzkumalak: togyzkumalak.Lift
  def toBackgammon: backgammon.Lift
}

object Lift {

  final case class Togyzkumalak(l: togyzkumalak.Lift)
      extends Lift(
        Pos.Togyzkumalak(l.pos),
        Situation.Togyzkumalak(l.situationBefore),
        Board.Togyzkumalak(l.after),
        l.autoEndTurn,
        l.metrics
      ) {

    def situationAfter: Situation = Situation.Togyzkumalak(l.situationAfter)
    def finalizeAfter: Board      = l.finalizeAfter

    def toUci: Uci.Lift = Uci.TogyzkumalakLift((l.toUci: togyzkumalak.format.Uci.Lift))

    val unwrap         = l
    def toChess        = sys.error("Can't make a chess lift from a togy lift")
    def toFairySF      = sys.error("Can't make a fairysf lift from a togy lift")
    def toDraughts     = sys.error("Can't make a draughts lift from a togy lift")
    def toSamurai      = sys.error("Can't make a samurai lift from a togy lift")
    def toTogyzkumalak = l
    def toGo           = sys.error("Can't make a go lift from a togy lift")
    def toBackgammon   = sys.error("Can't make a backgammon lift from a togy lift")
    def toAbalone      = sys.error("Can't make an abalone lift from a togy lift")
    def toDameo        = sys.error("Can't make a dameo lift from a togy lift")
    def toEntropy      = sys.error("Can't make an entropy lift from a togy lift")
    def toFiveInARow   = sys.error("Can't make a fiveinarow lift from a togy lift")
    def toYonkoma      = sys.error("Can't make a yonkoma lift from a togy lift")

  }

  final case class Backgammon(l: backgammon.Lift)
      extends Lift(
        Pos.Backgammon(l.pos),
        Situation.Backgammon(l.situationBefore),
        Board.Backgammon(l.after),
        false,
        l.metrics
      ) {

    def situationAfter: Situation = Situation.Backgammon(l.situationAfter)
    def finalizeAfter: Board      = l.finalizeAfter

    def toUci: Uci.Lift = Uci.BackgammonLift((l.toUci: backgammon.format.Uci.Lift))

    val unwrap         = l
    def toChess        = sys.error("Can't make a chess lift from a backgammon lift")
    def toFairySF      = sys.error("Can't make a fairysf lift from a backgammon lift")
    def toDraughts     = sys.error("Can't make a draughts lift from a backgammon lift")
    def toSamurai      = sys.error("Can't make a samurai lift from a backgammon lift")
    def toTogyzkumalak = sys.error("Can't make a togy lift from a backgammon lift")
    def toGo           = sys.error("Can't make a go lift from a backgammon lift")
    def toBackgammon   = l
    def toAbalone      = sys.error("Can't make an abalone lift from a backgammon lift")
    def toDameo        = sys.error("Can't make a dameo lift from a backgammon lift")
    def toEntropy      = sys.error("Can't make an entropy lift from a backgammon lift")
    def toFiveInARow   = sys.error("Can't make a fiveinarow lift from a backgammon lift")
    def toYonkoma      = sys.error("Can't make a yonkoma lift from a backgammon lift")

  }

  def wrap(l: togyzkumalak.Lift): Lift = Lift.Togyzkumalak(l)
  def wrap(l: backgammon.Lift): Lift   = Lift.Backgammon(l)

}
