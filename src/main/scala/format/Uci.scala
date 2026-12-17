package strategygames.format

import scala.annotation.nowarn
import strategygames._
import strategygames.variant.Variant

import cats.implicits._

sealed trait Uci {

  def gameLogic: GameLogic

  def uci: String
  def shortUci: String
  def fishnetUci: String
  def piotr: String

  def origDest: Option[(Pos, Pos)]

  // TODO: Again, unsafe but we'll get back to it.
  def toChess: chess.format.Uci
  def toDraughts: draughts.format.Uci
  def toFairySF: fairysf.format.Uci
  def toSamurai: samurai.format.Uci
  def toTogyzkumalak: togyzkumalak.format.Uci
  def toGo: go.format.Uci
  def toBackgammon: backgammon.format.Uci
  def toAbalone: abalone.format.Uci
  def toDameo: dameo.format.Uci
  def toEntropy: entropy.format.Uci
  def toFiveInARow: fiveinarow.format.Uci
  def toYonkoma: yonkoma.format.Uci

}

object Uci {

  sealed trait Chess        {
    def unwrap: chess.format.Uci
  }
  sealed trait Draughts     {
    def unwrap: draughts.format.Uci
  }
  sealed trait FairySF      {
    def unwrap: fairysf.format.Uci
  }
  sealed trait Samurai      {
    def unwrap: samurai.format.Uci
  }
  sealed trait Togyzkumalak {
    def unwrap: togyzkumalak.format.Uci
  }
  sealed trait Go           {
    def unwrap: go.format.Uci
  }
  sealed trait Backgammon   {
    def unwrap: backgammon.format.Uci
  }
  sealed trait Abalone      {
    def unwrap: abalone.format.Uci
  }
  sealed trait Entropy      {
    def unwrap: entropy.format.Uci
  }
  sealed trait FiveInARow   {
    def unwrap: fiveinarow.format.Uci
  }
  sealed trait Yonkoma      {
    def unwrap: yonkoma.format.Uci
  }
  sealed trait Dameo        {
    def unwrap: dameo.format.Uci
  }

  sealed abstract class Move(
      val orig: Pos,
      val dest: Pos,
      val promotion: Option[PromotableRole] = None,
      val capture: Option[List[Pos]] = None
  ) extends Uci {

    def keys = orig.key + dest.key
    def uci: String
    def fishnetUci: String

    def keysPiotr = orig.piotrStr + dest.piotrStr
    def piotr     = keysPiotr + promotionString

    def promotionString = promotion.fold("")(_.forsyth.toString)

    def origDest = Some(orig -> dest)

  }

  final case class ChessMove(m: chess.format.Uci.Move)
      extends Move(
        Pos.Chess(m.orig),
        Pos.Chess(m.dest),
        m.promotion.map(Role.ChessPromotableRole.apply)
      )
      with Chess {
    def gameLogic      = GameLogic.Chess()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toChess        = m
    def toDraughts     = sys.error("Can't make a draughts UCI from a chess UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a chess UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a chess UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a chess UCI")
    def toGo           = sys.error("Can't make a go UCI from a chess UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a chess UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a chess UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a chess UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a chess UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a chess UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a chess UCI")
  }

  final case class DraughtsMove(m: draughts.format.Uci.Move)
      extends Move(
        Pos.Draughts(m.orig),
        Pos.Draughts(m.dest),
        m.promotion.map(Role.DraughtsPromotableRole.apply),
        m.capture match {
          case Some(capture) => Some(capture.map(Pos.Draughts.apply))
          case None          => None
        }
      )
      with Draughts {
    def gameLogic      = GameLogic.Draughts()
    def uci            = m.uci
    def shortUci       = m.shortUci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toDraughts     = m
    def toChess        = sys.error("Can't make a chess UCI from a draughts UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a draughts UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a draughts UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a draughts UCI")
    def toGo           = sys.error("Can't make a go UCI from a draughts UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a draughts UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a draughts UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a draughts UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a draughts UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a draughts UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a draughts UCI")
  }

  final case class FairySFMove(m: fairysf.format.Uci.Move)
      extends Move(
        Pos.FairySF(m.orig),
        Pos.FairySF(m.dest),
        m.promotion.map(Role.FairySFPromotableRole.apply)
      )
      with FairySF {
    def gameLogic      = GameLogic.FairySF()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.fishnetUci
    val unwrap         = m
    def toChess        = sys.error("Can't make a chess UCI from a fairysf UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a fairysf UCI")
    def toFairySF      = m
    def toSamurai      = sys.error("Can't make a samurai UCI from a fairy UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a fairy UCI")
    def toGo           = sys.error("Can't make a go UCI from a fairy UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a fairysf UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a fairysf UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a fairysf UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a fairysf UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a fairysf UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a fairysf UCI")
  }

  final case class SamuraiMove(m: samurai.format.Uci.Move)
      extends Move(
        Pos.Samurai(m.orig),
        Pos.Samurai(m.dest)
      )
      with Samurai {
    def gameLogic      = GameLogic.Samurai()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toChess        = sys.error("Can't make a chess UCI from a samurai UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a samurai UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a samurai UCI")
    def toSamurai      = m
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a samurai UCI")
    def toGo           = sys.error("Can't make a go UCI from a samurai UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a samurai UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a samurai UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a samurai UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a samurai UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a samurai UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a samurai UCI")
  }

  final case class TogyzkumalakMove(m: togyzkumalak.format.Uci.Move)
      extends Move(
        Pos.Togyzkumalak(m.orig),
        Pos.Togyzkumalak(m.dest)
      )
      with Togyzkumalak {
    def gameLogic      = GameLogic.Togyzkumalak()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toChess        = sys.error("Can't make a chess UCI from a togyzkumalak UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a togyzkumalak UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a togyzkumalak UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a togyzkumalak UCI")
    def toTogyzkumalak = m
    def toGo           = sys.error("Can't make a go UCI from a togyzkumalak UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a togyzkumalak UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a togyzkumalak UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a togyzkumalak UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a togyzkumalak UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a togyzkumalak UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a togyzkumalak UCI")
  }

  final case class BackgammonMove(m: backgammon.format.Uci.Move)
      extends Move(
        Pos.Backgammon(m.orig),
        Pos.Backgammon(m.dest),
        capture = m.capture match {
          case Some(capture) => Some(capture.map(Pos.Backgammon.apply))
          case None          => None
        }
      )
      with Backgammon {
    def gameLogic      = GameLogic.Backgammon()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = m
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  final case class AbaloneMove(m: abalone.format.Uci.Move)
      extends Move(
        Pos.Abalone(m.orig),
        Pos.Abalone(m.dest)
      )
      with Abalone {
    override def gameLogic      = GameLogic.Abalone()
    override def uci            = m.uci
    override def shortUci       = m.uci
    override def fishnetUci     = m.uci
    override val unwrap         = m
    override def toChess        = sys.error("Can't make a chess UCI from an abalone UCI")
    override def toDraughts     = sys.error("Can't make a draughts UCI from an abalone UCI")
    override def toFairySF      = sys.error("Can't make a fairysf UCI from an abalone UCI")
    override def toSamurai      = sys.error("Can't make a samurai UCI from an abalone UCI")
    override def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from an abalone UCI")
    override def toGo           = sys.error("Can't make a go UCI from an abalone UCI")
    override def toBackgammon   = sys.error("Can't make a backgammon UCI from an abalone UCI")
    override def toAbalone      = m
    override def toDameo        = sys.error("Can't make a dameo UCI from an abalone UCI")
    override def toEntropy      = sys.error("Can't make an entropy UCI from an abalone UCI")
    override def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from an abalone UCI")
    override def toYonkoma      = sys.error("Can't make a yonkoma UCI from an abalone UCI")
  }

  final case class DameoMove(m: dameo.format.Uci.Move)
      extends Move(
        Pos.Dameo(m.orig),
        Pos.Dameo(m.dest),
        m.promotion.map(Role.DameoPromotableRole.apply)
      )
      with Dameo {
    def gameLogic      = GameLogic.Dameo()
    def uci            = m.uci
    def shortUci       = m.shortUci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toDraughts     = sys.error("Can't make a draughts UCI from a dameo UCI")
    def toChess        = sys.error("Can't make a chess UCI from a dameo UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a dameo UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a dameo UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a dameo UCI")
    def toGo           = sys.error("Can't make a go UCI from a dameo UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a dameo UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a dameo UCI")
    def toDameo        = m
    def toEntropy      = sys.error("Can't make an entropy object from a dameo object")
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from a dameo object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a dameo UCI")
  }

  sealed abstract class Drop(
      val role: Role,
      val pos: Pos,
      val capture: Option[List[Pos]] = None
  ) extends Uci {
    def origDest = Some(pos -> pos)
  }

  final case class ChessDrop(d: chess.format.Uci.Drop)
      extends Drop(
        Role.ChessRole(d.role),
        Pos.Chess(d.pos)
      )
      with Chess {
    def gameLogic      = GameLogic.Chess()
    def uci            = d.uci
    def shortUci       = d.uci
    def fishnetUci     = d.uci
    def piotr          = d.piotr
    val unwrap         = d
    def toChess        = d
    def toDraughts     = sys.error("Can't make a draughts UCI from a chess UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a chess UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a chess UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a chess UCI")
    def toGo           = sys.error("Can't make a go UCI from a chess UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a chess UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a chess UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a chess UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a chess UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a chess UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a chess UCI")
  }

  final case class FairySFDrop(d: fairysf.format.Uci.Drop)
      extends Drop(
        Role.FairySFRole(d.role),
        Pos.FairySF(d.pos)
      )
      with FairySF {
    def gameLogic      = GameLogic.FairySF()
    def uci            = d.uci
    def shortUci       = d.uci
    def fishnetUci     = d.fishnetUci
    def piotr          = d.piotr
    val unwrap         = d
    def toChess        = sys.error("Can't make a chess UCI from a fairysf UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a fairysf UCI")
    def toFairySF      = d
    def toSamurai      = sys.error("Can't make a samurai UCI from a fairysf UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a fairysf UCI")
    def toGo           = sys.error("Can't make a go UCI from a fairysf UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a fairysf UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a fairysf UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a fairysf UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a fairysf UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a fairysf UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a fairysf UCI")
  }

  final case class GoDrop(d: go.format.Uci.Drop)
      extends Drop(
        Role.GoRole(d.role),
        Pos.Go(d.pos)
      )
      with Go {
    def gameLogic      = GameLogic.Go()
    def uci            = d.uci
    def shortUci       = d.uci
    def fishnetUci     = d.fishnetUci
    def piotr          = d.piotr
    val unwrap         = d
    def toChess        = sys.error("Can't make a chess UCI from a go UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a go UCI")
    def toFairySF      = sys.error("Can't make a fairy UCI from a go UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a go UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a go UCI")
    def toGo           = d
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a go UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a go UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a go UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a go UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a go UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a go UCI")
  }

  final case class BackgammonDrop(d: backgammon.format.Uci.Drop)
      extends Drop(
        Role.BackgammonRole(d.role),
        Pos.Backgammon(d.pos),
        d.capture match {
          case Some(capture) => Some(capture.map(Pos.Backgammon.apply))
          case None          => None
        }
      )
      with Backgammon {
    def gameLogic      = GameLogic.Backgammon()
    def uci            = d.uci
    def shortUci       = d.uci
    def fishnetUci     = d.fishnetUci
    def piotr          = d.piotr
    val unwrap         = d
    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairy UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = d
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  sealed abstract class Lift(
      val pos: Pos
  ) extends Uci {
    def origDest = Some(pos -> pos)
  }

  final case class TogyzkumalakLift(l: togyzkumalak.format.Uci.Lift)
      extends Lift(
        Pos.Togyzkumalak(l.pos)
      )
      with Togyzkumalak {
    def gameLogic      = GameLogic.Togyzkumalak()
    def uci            = l.uci
    def shortUci       = l.uci
    def fishnetUci     = l.uci
    def piotr          = l.piotr
    val unwrap         = l
    def toChess        = sys.error("Can't make a chess UCI from a togyzkumalak UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a togyzkumalak UCI")
    def toFairySF      = sys.error("Can't make a fairy UCI from a togyzkumalak UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a togyzkumalak UCI")
    def toTogyzkumalak = l
    def toGo           = sys.error("Can't make a go UCI from a togyzkumalak UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a togyzkumalak UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a togyzkumalak UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a togyzkumalak UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a togyzkumalak UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a togyzkumalak UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a togyzkumalak UCI")
  }

  final case class BackgammonLift(l: backgammon.format.Uci.Lift)
      extends Lift(
        Pos.Backgammon(l.pos)
      )
      with Backgammon {
    def gameLogic      = GameLogic.Backgammon()
    def uci            = l.uci
    def shortUci       = l.uci
    def fishnetUci     = l.fishnetUci
    def piotr          = l.piotr
    val unwrap         = l
    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairy UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = l
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  sealed abstract class Pass() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class GoPass(p: go.format.Uci.Pass) extends Pass() with Go {
    def gameLogic  = GameLogic.Go()
    def uci        = p.uci
    def shortUci   = p.uci
    def fishnetUci = p.uci
    def piotr      = p.piotr

    val unwrap = p

    def toChess        = sys.error("Can't make a chess UCI from a go UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a go UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a go UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a go UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a go UCI")
    def toGo           = p
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a go UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a go UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a go UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a go UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a go UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a go UCI")
  }

  sealed abstract class SelectSquares(
      val squares: List[Pos]
  ) extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class GoSelectSquares(ss: go.format.Uci.SelectSquares)
      extends SelectSquares(
        ss.squares.map(Pos.Go(_))
      )
      with Go {
    def gameLogic  = GameLogic.Go()
    def uci        = ss.uci
    def shortUci   = ss.uci
    def fishnetUci = ss.uci
    def piotr      = ss.piotr

    val unwrap = ss

    def toChess        = sys.error("Can't make a chess UCI from a go UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a go UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a go UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a go UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a go UCI")
    def toGo           = ss
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a go UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a go UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a go UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a go UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a go UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a go UCI")
  }

  sealed abstract class DiceRoll(
      val dice: List[Int]
  ) extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class ChessDiceRoll(dr: chess.format.Uci.DiceRoll)
      extends DiceRoll(
        dr.dice
      )
      with Chess {
    def gameLogic  = GameLogic.Chess()
    def uci        = dr.uci
    def shortUci   = dr.uci
    def fishnetUci = dr.uci
    def piotr      = dr.piotr

    val unwrap = dr

    def toChess        = dr
    def toDraughts     = sys.error("Can't make a draughts UCI from a chess UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a chess UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a chess UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a chess UCI")
    def toGo           = sys.error("Can't make a go UCI from a chess UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a chess UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a chess UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a chess UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a chess UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a chess UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a chess UCI")
  }

  final case class BackgammonDiceRoll(dr: backgammon.format.Uci.DiceRoll)
      extends DiceRoll(
        dr.dice
      )
      with Backgammon {
    def gameLogic  = GameLogic.Backgammon()
    def uci        = dr.uci
    def shortUci   = dr.uci
    def fishnetUci = dr.uci
    def piotr      = dr.piotr

    val unwrap = dr

    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = dr
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  sealed abstract class DoRoll() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class ChessDoRoll(dr: chess.format.Uci.DoRoll) extends DoRoll() with Chess {
    def gameLogic  = GameLogic.Chess()
    def uci        = dr.uci
    def shortUci   = dr.uci
    def fishnetUci = dr.uci
    def piotr      = dr.piotr

    val unwrap = dr

    def toChess        = dr
    def toDraughts     = sys.error("Can't make a draughts UCI from a chess UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a chess UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a chess UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a chess UCI")
    def toGo           = sys.error("Can't make a go UCI from a chess UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a chess UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a chess UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a chess UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a chess UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a chess UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a chess UCI")
  }

  final case class BackgammonDoRoll(dr: backgammon.format.Uci.DoRoll) extends DoRoll() with Backgammon {
    def gameLogic  = GameLogic.Backgammon()
    def uci        = dr.uci
    def shortUci   = dr.uci
    def fishnetUci = dr.uci
    def piotr      = dr.piotr

    val unwrap = dr

    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = dr
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  // The point result recorded in a backgammon match's actionStrs. Not an action: it can't be
  // applied, and replay skips it.
  final case class BackgammonEndGame(eg: backgammon.format.Uci.EndGame) extends Uci with Backgammon {
    def gameLogic  = GameLogic.Backgammon()
    def uci        = eg.uci
    def shortUci   = eg.uci
    def fishnetUci = eg.uci
    def piotr      = eg.piotr

    def origDest: Option[(Pos, Pos)] = None

    val unwrap = eg

    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = eg
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  sealed abstract class Undo() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class BackgammonUndo(u: backgammon.format.Uci.Undo) extends Undo() with Backgammon {
    def gameLogic  = GameLogic.Backgammon()
    def uci        = u.uci
    def shortUci   = u.uci
    def fishnetUci = u.uci
    def piotr      = u.piotr

    val unwrap = u

    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = u
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  sealed abstract class EndTurn() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class BackgammonEndTurn(et: backgammon.format.Uci.EndTurn) extends EndTurn() with Backgammon {
    def gameLogic  = GameLogic.Backgammon()
    def uci        = et.uci
    def shortUci   = et.uci
    def fishnetUci = et.uci
    def piotr      = et.piotr

    val unwrap = et

    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = et
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  sealed abstract class CubeAction(
      val interaction: CubeInteraction
  ) extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class BackgammonCubeAction(ca: backgammon.format.Uci.CubeAction)
      extends CubeAction(
        CubeInteraction.Backgammon(ca.interaction)
      )
      with Backgammon {
    def gameLogic  = GameLogic.Backgammon()
    def uci        = ca.uci
    def shortUci   = ca.uci
    def fishnetUci = ca.uci
    def piotr      = ca.piotr

    val unwrap = ca

    def toChess        = sys.error("Can't make a chess UCI from a backgammon UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a backgammon UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a backgammon UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a backgammon UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a backgammon UCI")
    def toGo           = sys.error("Can't make a go UCI from a backgammon UCI")
    def toBackgammon   = ca
    def toAbalone      = sys.error("Can't make an abalone UCI from a backgammon UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a backgammon UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a backgammon UCI")
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a backgammon UCI")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a backgammon UCI")
  }

  final case class EntropyMove(m: entropy.format.Uci.Move)
      extends Move(
        Pos.Entropy(m.orig),
        Pos.Entropy(m.dest),
        None
      )
      with Entropy {
    def gameLogic      = GameLogic.Entropy()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toChess        = sys.error("Can't make a chess UCI from an entropy UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from an entropy UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from an entropy UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from an entropy UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from an entropy UCI")
    def toGo           = sys.error("Can't make a go UCI from an entropy UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from an entropy UCI")
    def toAbalone      = sys.error("Can't make a abalone UCI from an entropy UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from an entropy UCI")
    def toEntropy      = m
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from an entropy UCI")
  }

  final case class YonkomaMove(m: yonkoma.format.Uci.Move)
      extends Move(
        Pos.Yonkoma(m.orig),
        Pos.Yonkoma(m.dest),
        None
      )
      with Yonkoma {
    def gameLogic      = GameLogic.Yonkoma()
    def uci            = m.uci
    def shortUci       = m.uci
    def fishnetUci     = m.uci
    val unwrap         = m
    def toChess        = sys.error("Can't make a chess UCI from a yonkoma UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a yonkoma UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a yonkoma UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a yonkoma UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a yonkoma UCI")
    def toGo           = sys.error("Can't make a go UCI from a yonkoma UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a yonkoma UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a yonkoma UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a yonkoma UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a yonkoma UCI")
    def toYonkoma      = m
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a yonkoma UCI")
  }

  final case class EntropyDrop(d: entropy.format.Uci.Drop)
      extends Drop(
        Role.EntropyRole(d.role),
        Pos.Entropy(d.pos)
      )
      with Entropy {
    def gameLogic      = GameLogic.Entropy()
    def uci            = d.uci
    def shortUci       = d.uci
    def fishnetUci     = d.fishnetUci
    def piotr          = d.piotr
    val unwrap         = d
    def toChess        = sys.error("Can't make a chess UCI from an entropy UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from an entropy UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from an entropy UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from an entropy UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from an entropy UCI")
    def toGo           = sys.error("Can't make a go UCI from an entropy UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from an entropy UCI")
    def toAbalone      = sys.error("Can't make a abalone UCI from an entropy UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from an entropy UCI")
    def toEntropy      = d
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from an entropy UCI")
  }

  final case class FiveInARowDrop(d: fiveinarow.format.Uci.Drop)
      extends Drop(
        Role.FiveInARowRole(d.role),
        Pos.FiveInARow(d.pos)
      )
      with FiveInARow {
    def gameLogic      = GameLogic.FiveInARow()
    def uci            = d.uci
    def shortUci       = d.uci
    def fishnetUci     = d.fishnetUci
    def piotr          = d.piotr
    val unwrap         = d
    def toChess        = sys.error("Can't make a chess UCI from a fiveinarow UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a fiveinarow UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a fiveinarow UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a fiveinarow UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a fiveinarow UCI")
    def toGo           = sys.error("Can't make a go UCI from a fiveinarow UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a fiveinarow UCI")
    def toAbalone      = sys.error("Can't make a abalone UCI from a fiveinarow UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a fiveinarow UCI")
    def toFiveInARow   = d
    def toEntropy      = sys.error("Can't make an entropy object from a fiveinarow object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a fiveinarow UCI")
  }

  final case class EntropyPass(p: entropy.format.Uci.Pass) extends Pass() with Entropy {
    def gameLogic  = GameLogic.Entropy()
    def uci        = p.uci
    def shortUci   = p.uci
    def fishnetUci = p.uci
    def piotr      = p.piotr

    val unwrap = p

    def toChess        = sys.error("Can't make a chess UCI from an entropy UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from an entropy UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from an entropy UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from an entropy UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from an entropy UCI")
    def toGo           = sys.error("Can't make a go UCI from an entropy UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from an entropy UCI")
    def toAbalone      = sys.error("Can't make a abalone UCI from an entropy UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from an entropy UCI")
    def toEntropy      = p
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from an entropy UCI")
  }

  final case class YonkomaPass(p: yonkoma.format.Uci.Pass) extends Pass() with Yonkoma {
    def gameLogic  = GameLogic.Yonkoma()
    def uci        = p.uci
    def shortUci   = p.uci
    def fishnetUci = p.uci
    def piotr      = p.piotr

    val unwrap = p

    def toChess        = sys.error("Can't make a chess UCI from a yonkoma UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a yonkoma UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a yonkoma UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a yonkoma UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a yonkoma UCI")
    def toGo           = sys.error("Can't make a go UCI from a yonkoma UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a yonkoma UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a yonkoma UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a yonkoma UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a yonkoma UCI")
    def toYonkoma      = p
    def toFiveInARow   = sys.error("Can't make a fiveinarow UCI from a yonkoma UCI")
  }

  // the counter drawn from the bag; the entropy analogue of a dice roll
  sealed abstract class DrawCounter() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class EntropyDrawCounter(dc: entropy.format.Uci.DrawCounter) extends DrawCounter() with Entropy {
    def gameLogic  = GameLogic.Entropy()
    def uci        = dc.uci
    def shortUci   = dc.uci
    def fishnetUci = dc.uci
    def piotr      = dc.piotr

    val unwrap = dc

    def toChess        = sys.error("Can't make a chess UCI from an entropy UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from an entropy UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from an entropy UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from an entropy UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from an entropy UCI")
    def toGo           = sys.error("Can't make a go UCI from an entropy UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from an entropy UCI")
    def toAbalone      = sys.error("Can't make a abalone UCI from an entropy UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from an entropy UCI")
    def toEntropy      = dc
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from an entropy UCI")
  }

  // "I must draw, but the bag has not been opened yet". The request, not the result -
  // the entropy analogue of DoRoll, and kept distinct from DrawCounter for the same reason.
  sealed abstract class DoDrawCounter() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class EntropyDoDrawCounter(dc: entropy.format.Uci.DoDrawCounter)
      extends DoDrawCounter()
      with Entropy {
    def gameLogic  = GameLogic.Entropy()
    def uci        = dc.uci
    def shortUci   = dc.uci
    def fishnetUci = dc.uci
    def piotr      = dc.piotr

    val unwrap = dc

    def toChess        = sys.error("Can't make a chess UCI from an entropy UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from an entropy UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from an entropy UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from an entropy UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from an entropy UCI")
    def toGo           = sys.error("Can't make a go UCI from an entropy UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from an entropy UCI")
    def toAbalone      = sys.error("Can't make a abalone UCI from an entropy UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from an entropy UCI")
    def toEntropy      = dc
    def toFiveInARow   = sys.error("Can't make a fiveinarow object from an entropy object")
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from an entropy UCI")
  }

  def wrap(uci: entropy.format.Uci): Uci = uci match {
    case m: entropy.format.Uci.Move           => EntropyMove(m)
    case d: entropy.format.Uci.Drop           => EntropyDrop(d)
    case p: entropy.format.Uci.Pass           => EntropyPass(p)
    case dc: entropy.format.Uci.DrawCounter   => EntropyDrawCounter(dc)
    case dc: entropy.format.Uci.DoDrawCounter => EntropyDoDrawCounter(dc)
  }

  sealed abstract class Swap() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class FiveInARowSwap(s: fiveinarow.format.Uci.Swap) extends Swap() with FiveInARow {
    def gameLogic  = GameLogic.FiveInARow()
    def uci        = s.uci
    def shortUci   = s.uci
    def fishnetUci = s.uci
    def piotr      = s.piotr

    val unwrap = s

    def toChess        = sys.error("Can't make a chess UCI from a fiveinarow UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a fiveinarow UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a fiveinarow UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a fiveinarow UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a fiveinarow UCI")
    def toGo           = sys.error("Can't make a go UCI from a fiveinarow UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a fiveinarow UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a fiveinarow UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a fiveinarow UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a fiveinarow UCI")
    def toFiveInARow   = s
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a fiveinarow UCI")
  }

  sealed abstract class Swap2() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class FiveInARowSwap2(s: fiveinarow.format.Uci.Swap2) extends Swap2() with FiveInARow {
    def gameLogic  = GameLogic.FiveInARow()
    def uci        = s.uci
    def shortUci   = s.uci
    def fishnetUci = s.uci
    def piotr      = s.piotr

    val unwrap = s

    def toChess        = sys.error("Can't make a chess UCI from a fiveinarow UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a fiveinarow UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a fiveinarow UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a fiveinarow UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a fiveinarow UCI")
    def toGo           = sys.error("Can't make a go UCI from a fiveinarow UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a fiveinarow UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a fiveinarow UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a fiveinarow UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a fiveinarow UCI")
    def toFiveInARow   = s
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a fiveinarow UCI")
  }

  sealed abstract class Offer10() extends Uci {
    def origDest: Option[(Pos, Pos)] = None
  }

  final case class FiveInARowOffer10(o: fiveinarow.format.Uci.Offer10) extends Offer10() with FiveInARow {
    def gameLogic  = GameLogic.FiveInARow()
    def uci        = o.uci
    def shortUci   = o.uci
    def fishnetUci = o.uci
    def piotr      = o.piotr

    val unwrap = o

    def toChess        = sys.error("Can't make a chess UCI from a fiveinarow UCI")
    def toDraughts     = sys.error("Can't make a draughts UCI from a fiveinarow UCI")
    def toFairySF      = sys.error("Can't make a fairysf UCI from a fiveinarow UCI")
    def toSamurai      = sys.error("Can't make a samurai UCI from a fiveinarow UCI")
    def toTogyzkumalak = sys.error("Can't make a togyzkumalak UCI from a fiveinarow UCI")
    def toGo           = sys.error("Can't make a go UCI from a fiveinarow UCI")
    def toBackgammon   = sys.error("Can't make a backgammon UCI from a fiveinarow UCI")
    def toAbalone      = sys.error("Can't make an abalone UCI from a fiveinarow UCI")
    def toDameo        = sys.error("Can't make a dameo UCI from a fiveinarow UCI")
    def toEntropy      = sys.error("Can't make an entropy UCI from a fiveinarow UCI")
    def toFiveInARow   = o
    def toYonkoma      = sys.error("Can't make a yonkoma UCI from a fiveinarow UCI")
  }

  def wrap(uci: fiveinarow.format.Uci): Uci = uci match {
    case d: fiveinarow.format.Uci.Drop    => FiveInARowDrop(d)
    case s: fiveinarow.format.Uci.Swap    => FiveInARowSwap(s)
    case s: fiveinarow.format.Uci.Swap2   => FiveInARowSwap2(s)
    case o: fiveinarow.format.Uci.Offer10 => FiveInARowOffer10(o)
  }

  def wrap(uci: yonkoma.format.Uci): Uci = uci match {
    case m: yonkoma.format.Uci.Move => YonkomaMove(m)
    case p: yonkoma.format.Uci.Pass => YonkomaPass(p)
  }

  def wrap(uci: chess.format.Uci): Uci = uci match {
    case m: chess.format.Uci.Move      => ChessMove(m)
    case d: chess.format.Uci.Drop      => ChessDrop(d)
    case dr: chess.format.Uci.DiceRoll => ChessDiceRoll(dr)
    case dr: chess.format.Uci.DoRoll   => ChessDoRoll(dr)
  }

  def wrap(uci: draughts.format.Uci): Uci = uci match {
    case m: draughts.format.Uci.Move => DraughtsMove(m)
  }

  def wrap(uci: fairysf.format.Uci): Uci = uci match {
    case m: fairysf.format.Uci.Move => FairySFMove(m)
    case d: fairysf.format.Uci.Drop => FairySFDrop(d)
  }

  def wrap(uci: samurai.format.Uci): Uci = uci match {
    case m: samurai.format.Uci.Move => SamuraiMove(m)
  }

  def wrap(uci: togyzkumalak.format.Uci): Uci = uci match {
    case m: togyzkumalak.format.Uci.Move => TogyzkumalakMove(m)
    case l: togyzkumalak.format.Uci.Lift => TogyzkumalakLift(l)
  }

  def wrap(uci: go.format.Uci): Uci = uci match {
    case d: go.format.Uci.Drop           => GoDrop(d)
    case p: go.format.Uci.Pass           => GoPass(p)
    case ss: go.format.Uci.SelectSquares => GoSelectSquares(ss)
  }

  def wrap(uci: backgammon.format.Uci): Uci = uci match {
    case m: backgammon.format.Uci.Move        => BackgammonMove(m)
    case d: backgammon.format.Uci.Drop        => BackgammonDrop(d)
    case l: backgammon.format.Uci.Lift        => BackgammonLift(l)
    case dr: backgammon.format.Uci.DiceRoll   => BackgammonDiceRoll(dr)
    case dr: backgammon.format.Uci.DoRoll     => BackgammonDoRoll(dr)
    case u: backgammon.format.Uci.Undo        => BackgammonUndo(u)
    case et: backgammon.format.Uci.EndTurn    => BackgammonEndTurn(et)
    case ca: backgammon.format.Uci.CubeAction => BackgammonCubeAction(ca)
    case eg: backgammon.format.Uci.EndGame    => BackgammonEndGame(eg)
  }

  def wrap(uci: abalone.format.Uci): Uci = uci match {
    case m: abalone.format.Uci.Move => AbaloneMove(m)
  }

  def wrap(uci: dameo.format.Uci): Uci = uci match {
    case m: dameo.format.Uci.Move => DameoMove(m)
  }

  object Move {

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

    private def backgammonCaptures(captures: Option[List[Pos]]): Option[List[backgammon.Pos]] =
      captures match {
        case Some(captures) =>
          Some(
            captures.flatMap(c =>
              c match {
                case Pos.Backgammon(c) => Some(c)
                case _                 => None
              }
            )
          )
        case None           => None
      }

    def apply(
        lib: GameLogic,
        orig: Pos,
        dest: Pos,
        promotion: Option[PromotableRole],
        capture: Option[List[Pos]] = None
    ): Move =
      (lib, orig, dest) match {
        case (GameLogic.Draughts(), Pos.Draughts(orig), Pos.Draughts(dest))             =>
          DraughtsMove(
            draughts.format.Uci.Move(
              orig,
              dest,
              promotion.map(_.toDraughts),
              draughtsCaptures(capture)
            )
          )
        case (GameLogic.Chess(), Pos.Chess(orig), Pos.Chess(dest))                      =>
          ChessMove(
            chess.format.Uci.Move(
              orig,
              dest,
              promotion.map(_.toChess)
            )
          )
        case (GameLogic.FairySF(), Pos.FairySF(orig), Pos.FairySF(dest))                =>
          FairySFMove(
            fairysf.format.Uci.Move(
              orig,
              dest,
              promotion.map(_.toFairySF)
            )
          )
        case (GameLogic.Samurai(), Pos.Samurai(orig), Pos.Samurai(dest))                =>
          SamuraiMove(
            samurai.format.Uci.Move.apply(
              orig,
              dest,
              promotion.map(_.toSamurai)
            )
          )
        case (GameLogic.Togyzkumalak(), Pos.Togyzkumalak(orig), Pos.Togyzkumalak(dest)) =>
          TogyzkumalakMove(
            togyzkumalak.format.Uci.Move.apply(
              orig,
              dest,
              promotion.map(_.toTogyzkumalak)
            )
          )
        case (GameLogic.Backgammon(), Pos.Backgammon(orig), Pos.Backgammon(dest))       =>
          BackgammonMove(
            backgammon.format.Uci.Move.apply(
              orig,
              dest,
              backgammonCaptures(capture)
            )
          )
        case (GameLogic.Abalone(), Pos.Abalone(orig), Pos.Abalone(dest))                =>
          AbaloneMove(
            abalone.format.Uci.Move.apply(
              orig,
              dest
            )
          )
        case (GameLogic.Dameo(), Pos.Dameo(orig), Pos.Dameo(dest))                      =>
          DameoMove(
            dameo.format.Uci.Move.apply(
              orig,
              dest,
              promotion.map(_.toDameo)
            )
          )
        case (GameLogic.Entropy(), Pos.Entropy(orig), Pos.Entropy(dest))                =>
          EntropyMove(entropy.format.Uci.Move(orig, dest))
        case (GameLogic.FiveInARow(), Pos.FiveInARow(_), Pos.FiveInARow(_))             =>
          sys.error("Stones are never moved in fiveinarow")
        case (GameLogic.Yonkoma(), Pos.Yonkoma(orig), Pos.Yonkoma(dest))                =>
          YonkomaMove(yonkoma.format.Uci.Move(orig, dest))
        case _                                                                          => sys.error("Mismatched gamelogic types 23")
      }

    def apply(lib: GameLogic, gf: GameFamily, move: String): Option[Move] = lib match {
      case GameLogic.Draughts()     => draughts.format.Uci.Move(move).map(DraughtsMove.apply)
      case GameLogic.Chess()        => chess.format.Uci.Move(move).map(ChessMove.apply)
      case GameLogic.FairySF()      => fairysf.format.Uci.Move(gf, move).map(FairySFMove.apply)
      case GameLogic.Samurai()      => samurai.format.Uci.Move(move).map(SamuraiMove.apply)
      case GameLogic.Togyzkumalak() => togyzkumalak.format.Uci.Move(move).map(TogyzkumalakMove.apply)
      case GameLogic.Backgammon()   => backgammon.format.Uci.Move(move).map(BackgammonMove.apply)
      case GameLogic.Abalone()      => abalone.format.Uci.Move(move).map(AbaloneMove.apply)
      case GameLogic.Dameo()        => dameo.format.Uci.Move(move).map(DameoMove.apply)
      case GameLogic.Entropy()      => entropy.format.Uci.Move(move).map(EntropyMove.apply)
      case GameLogic.FiveInARow()   => None
      case GameLogic.Yonkoma()      => yonkoma.format.Uci.Move(move).map(YonkomaMove.apply)
      case _                        => sys.error("Invalid lib gf and move combo for Uci")
    }

    def piotr(lib: GameLogic, gf: GameFamily, move: String): Option[Move] = lib match {
      case GameLogic.Draughts()     => draughts.format.Uci.Move.piotr(move).map(DraughtsMove.apply)
      case GameLogic.Chess()        => chess.format.Uci.Move.piotr(move).map(ChessMove.apply)
      case GameLogic.FairySF()      => fairysf.format.Uci.Move.piotr(gf, move).map(FairySFMove.apply)
      case GameLogic.Samurai()      => samurai.format.Uci.Move.piotr(move).map(SamuraiMove.apply)
      case GameLogic.Togyzkumalak() => togyzkumalak.format.Uci.Move.piotr(move).map(TogyzkumalakMove.apply)
      case GameLogic.Backgammon()   => backgammon.format.Uci.Move.piotr(move).map(BackgammonMove.apply)
      case GameLogic.Abalone()      => abalone.format.Uci.Move.piotr(move).map(AbaloneMove.apply)
      case GameLogic.Dameo()        => dameo.format.Uci.Move.piotr(move).map(DameoMove.apply)
      case GameLogic.Entropy()      => entropy.format.Uci.Move.piotr(move).map(EntropyMove.apply)
      case GameLogic.FiveInARow()   => None
      case GameLogic.Yonkoma()      => yonkoma.format.Uci.Move.piotr(move).map(YonkomaMove.apply)
      case _                        => sys.error("Invalid lib gf and move combo for piotr")
    }

    def fromStrings(
        lib: GameLogic,
        gf: GameFamily,
        origS: String,
        destS: String,
        promS: Option[String]
    ): Option[Move] = lib match {
      case GameLogic.Draughts()     =>
        draughts.format.Uci.Move.fromStrings(origS, destS, promS).map(DraughtsMove.apply)
      case GameLogic.Chess()        => chess.format.Uci.Move.fromStrings(origS, destS, promS).map(ChessMove.apply)
      case GameLogic.FairySF()      =>
        fairysf.format.Uci.Move.fromStrings(gf, origS, destS, promS).map(FairySFMove.apply)
      case GameLogic.Samurai()      =>
        samurai.format.Uci.Move.fromStrings(gf, origS, destS, promS).map(SamuraiMove.apply)
      case GameLogic.Togyzkumalak() =>
        togyzkumalak.format.Uci.Move.fromStrings(gf, origS, destS, promS).map(TogyzkumalakMove.apply)
      case GameLogic.Go()           => None
      case GameLogic.Backgammon()   =>
        backgammon.format.Uci.Move.fromStrings(origS, destS).map(BackgammonMove.apply)
      case GameLogic.Abalone()      => abalone.format.Uci.Move.fromStrings(origS, destS).map(AbaloneMove.apply)
      case GameLogic.Dameo()        => dameo.format.Uci.Move.fromStrings(origS, destS, promS).map(DameoMove.apply)
      case GameLogic.Entropy()      =>
        entropy.format.Uci.Move.fromStrings(origS, destS).map(EntropyMove.apply)
      case GameLogic.FiveInARow()   => None
      case GameLogic.Yonkoma()      =>
        yonkoma.format.Uci.Move.fromStrings(origS, destS).map(YonkomaMove.apply)
    }
  }

  object Drop {

    def fromStrings(lib: GameLogic, gf: GameFamily, roleS: String, posS: String): Option[Drop] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Chess()        =>
          chess.format.Uci.Drop.fromStrings(roleS, posS).map(ChessDrop.apply)
        case GameLogic.FairySF()      =>
          fairysf.format.Uci.Drop.fromStrings(gf, roleS, posS).map(FairySFDrop.apply)
        case GameLogic.Go()           =>
          go.format.Uci.Drop.fromStrings(roleS, posS).map(GoDrop.apply)
        case GameLogic.Backgammon()   =>
          backgammon.format.Uci.Drop.fromStrings(roleS, posS).map(BackgammonDrop.apply)
        case GameLogic.Entropy()      =>
          entropy.format.Uci.Drop.fromStrings(roleS, posS).map(EntropyDrop.apply)
        case GameLogic.FiveInARow()   =>
          fiveinarow.format.Uci.Drop.fromStrings(roleS, posS).map(FiveInARowDrop.apply)
        case GameLogic.Yonkoma()      => None
      }
  }

  object Lift {

    def fromStrings(
        lib: GameLogic,
        @nowarn gf: GameFamily,
        posS: String
    ): Option[Lift] =
      lib match {
        case GameLogic.Chess()        => None
        case GameLogic.Draughts()     => None
        case GameLogic.FairySF()      => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() =>
          togyzkumalak.format.Uci.Lift.fromStrings(posS).map(TogyzkumalakLift.apply)
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   =>
          backgammon.format.Uci.Lift.fromStrings(posS).map(BackgammonLift.apply)
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => None
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }
  }

  object Pass {

    def apply(lib: GameLogic, @nowarn gf: GameFamily): Option[Pass] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Backgammon()   => None
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Chess()        => None
        case GameLogic.FairySF()      => None
        case GameLogic.Go()           => GoPass(go.format.Uci.Pass()).some
        case GameLogic.Entropy()      => EntropyPass(entropy.format.Uci.Pass()).some
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => YonkomaPass(yonkoma.format.Uci.Pass()).some
      }

  }

  object SelectSquares {

    def fromSquares(lib: GameLogic, @nowarn gf: GameFamily, squares: List[Pos]): Option[SelectSquares] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Backgammon()   => None
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Chess()        => None
        case GameLogic.FairySF()      => None
        case GameLogic.Go()           =>
          GoSelectSquares(
            go.format.Uci.SelectSquares
              .fromSquares(
                squares.map(p =>
                  p match {
                    case Pos.Go(pos) => pos
                    case _           => sys.error("Not passed Go pos objects")
                  }
                )
              )
          ).some

        case GameLogic.Entropy()    => None
        case GameLogic.FiveInARow() => None
        case GameLogic.Yonkoma()    => None
      }

  }

  object DiceRoll {

    def fromStrings(lib: GameLogic, dice: String): Option[DiceRoll] =
      lib match {
        case GameLogic.Chess()        => None
        case GameLogic.Draughts()     => None
        case GameLogic.FairySF()      => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   =>
          BackgammonDiceRoll(backgammon.format.Uci.DiceRoll.fromStrings(dice)).some
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => None
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  object DoRoll {

    def apply(lib: GameLogic): Option[DoRoll] =
      lib match {
        case GameLogic.Chess()        => ChessDoRoll(chess.format.Uci.DoRoll()).some
        case GameLogic.Draughts()     => None
        case GameLogic.FairySF()      => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   => BackgammonDoRoll(backgammon.format.Uci.DoRoll()).some
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => None
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  object Undo {

    def apply(lib: GameLogic): Option[Undo] =
      lib match {
        case GameLogic.Chess()        => None
        case GameLogic.Draughts()     => None
        case GameLogic.FairySF()      => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   => BackgammonUndo(backgammon.format.Uci.Undo()).some
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => None
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  object EndTurn {

    def apply(lib: GameLogic, @nowarn gf: GameFamily): Option[EndTurn] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Chess()        => None
        case GameLogic.FairySF()      => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   => BackgammonEndTurn(backgammon.format.Uci.EndTurn()).some
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => None
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  object CubeAction {

    def fromStrings(lib: GameLogic, interaction: String): Option[CubeAction] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Chess()        => None
        case GameLogic.FairySF()      => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   =>
          backgammon.format.Uci.CubeAction.fromStrings(interaction).map(BackgammonCubeAction.apply)
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => None
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  object DrawCounter {

    def fromStrings(lib: GameLogic, counter: String): Option[DrawCounter] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Chess()        => None
        case GameLogic.FairySF()      => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   => None
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      =>
          entropy.format.Uci.DrawCounter.fromStrings(counter).map(EntropyDrawCounter.apply)
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  object DoDrawCounter {

    def apply(lib: GameLogic): Option[DoDrawCounter] =
      lib match {
        case GameLogic.Draughts()     => None
        case GameLogic.Samurai()      => None
        case GameLogic.Togyzkumalak() => None
        case GameLogic.Chess()        => None
        case GameLogic.FairySF()      => None
        case GameLogic.Go()           => None
        case GameLogic.Backgammon()   => None
        case GameLogic.Abalone()      => None
        case GameLogic.Dameo()        => None
        case GameLogic.Entropy()      => EntropyDoDrawCounter(entropy.format.Uci.DoDrawCounter()).some
        case GameLogic.FiveInARow()   => None
        case GameLogic.Yonkoma()      => None
      }

  }

  sealed abstract class WithSan(val uci: Uci, val san: String)

  final case class ChessWithSan(w: chess.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class DraughtsWithSan(w: draughts.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class FairySFWithSan(w: fairysf.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class SamuraiWithSan(w: samurai.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class TogyzkumalakWithSan(w: togyzkumalak.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class GoWithSan(w: go.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class BackgammonWithSan(w: backgammon.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class AbaloneWithSan(w: abalone.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class DameoWithSan(w: dameo.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class EntropyWithSan(w: entropy.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class FiveInARowWithSan(w: fiveinarow.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  final case class YonkomaWithSan(w: yonkoma.format.Uci.WithSan)
      extends WithSan(
        wrap(w.uci),
        w.san
      )

  object WithSan {

    def apply(lib: GameLogic, uci: Uci, san: String): WithSan = (lib, uci) match {
      case (GameLogic.Draughts(), Uci.DraughtsMove(uci))   =>
        Uci.DraughtsWithSan(draughts.format.Uci.WithSan(uci, san))
      case (GameLogic.Chess(), u: Uci.Chess)               => Uci.ChessWithSan(chess.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.FairySF(), u: Uci.FairySF)           =>
        Uci.FairySFWithSan(fairysf.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Samurai(), u: Uci.Samurai)           =>
        Uci.SamuraiWithSan(samurai.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Togyzkumalak(), u: Uci.Togyzkumalak) =>
        Uci.TogyzkumalakWithSan(togyzkumalak.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Go(), u: Uci.Go)                     =>
        Uci.GoWithSan(go.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Backgammon(), u: Uci.Backgammon)     =>
        Uci.BackgammonWithSan(backgammon.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Abalone(), u: Uci.Abalone)           =>
        Uci.AbaloneWithSan(abalone.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Dameo(), Uci.DameoMove(uci))         =>
        Uci.DameoWithSan(dameo.format.Uci.WithSan(uci, san))
      case (GameLogic.Entropy(), u: Uci.Entropy)           =>
        Uci.EntropyWithSan(entropy.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.FiveInARow(), u: Uci.FiveInARow)     =>
        Uci.FiveInARowWithSan(fiveinarow.format.Uci.WithSan(u.unwrap, san))
      case (GameLogic.Yonkoma(), u: Uci.Yonkoma)           =>
        Uci.YonkomaWithSan(yonkoma.format.Uci.WithSan(u.unwrap, san))
      case _                                               => sys.error("Mismatched gamelogic types 24")
    }

  }

  def apply(lib: GameLogic, move: strategygames.Move, withCaptures: Boolean = false): Uci.Move =
    (lib, move) match {
      case (GameLogic.Draughts(), strategygames.Move.Draughts(move))         =>
        DraughtsMove(draughts.format.Uci(move, withCaptures))
      case (GameLogic.Chess(), strategygames.Move.Chess(move))               => ChessMove(chess.format.Uci(move))
      case (GameLogic.FairySF(), strategygames.Move.FairySF(move))           =>
        FairySFMove(fairysf.format.Uci(move))
      case (GameLogic.Samurai(), strategygames.Move.Samurai(move))           =>
        SamuraiMove(samurai.format.Uci(move))
      case (GameLogic.Togyzkumalak(), strategygames.Move.Togyzkumalak(move)) =>
        TogyzkumalakMove(togyzkumalak.format.Uci(move))
      case (GameLogic.Go(), _)                                               => sys.error("Move not implemented for Go")
      case (GameLogic.Backgammon(), strategygames.Move.Backgammon(move))     =>
        BackgammonMove(backgammon.format.Uci(move))
      case (GameLogic.Abalone(), strategygames.Move.Abalone(move))           =>
        AbaloneMove(abalone.format.Uci(move))
      case (GameLogic.Dameo(), strategygames.Move.Dameo(move))               =>
        DameoMove(dameo.format.Uci(move))
      case (GameLogic.Entropy(), strategygames.Move.Entropy(move))           =>
        EntropyMove(entropy.format.Uci(move))
      case (GameLogic.Yonkoma(), strategygames.Move.Yonkoma(move))           =>
        YonkomaMove(yonkoma.format.Uci(move))
      case _                                                                 => sys.error("Mismatched gamelogic types 25")
    }

  def apply(lib: GameLogic, drop: strategygames.Drop) = (lib, drop) match {
    case (GameLogic.Draughts(), _)                                     => sys.error("Drop not implemented for Draughts")
    case (GameLogic.Chess(), strategygames.Drop.Chess(drop))           => ChessDrop(chess.format.Uci(drop))
    case (GameLogic.FairySF(), strategygames.Drop.FairySF(drop))       =>
      FairySFDrop(fairysf.format.Uci(drop))
    case (GameLogic.Samurai(), _)                                      => sys.error("Drop not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                 => sys.error("Drop not implemented for togyzkumalak")
    case (GameLogic.Go(), strategygames.Drop.Go(drop))                 => GoDrop(go.format.Uci(drop))
    case (GameLogic.Backgammon(), strategygames.Drop.Backgammon(drop)) =>
      BackgammonDrop(backgammon.format.Uci(drop))
    case (GameLogic.Abalone(), _)                                      => sys.error("Drop not implemented for abalone")
    case (GameLogic.Dameo(), _)                                        => sys.error("Drop not implemented for abalone")
    case (GameLogic.Entropy(), strategygames.Drop.Entropy(drop))       =>
      EntropyDrop(entropy.format.Uci(drop))
    case (GameLogic.FiveInARow(), strategygames.Drop.FiveInARow(drop)) =>
      FiveInARowDrop(fiveinarow.format.Uci(drop))
    case (GameLogic.Yonkoma(), _)                                      => sys.error("Drop not implemented for yonkoma")
    case _                                                             => sys.error(s"Drop not implemented for ${lib}")
  }

  def apply(lib: GameLogic, lift: strategygames.Lift) = (lib, lift) match {
    case (GameLogic.Draughts(), _)                                         => sys.error("Lift not implemented for Draughts")
    case (GameLogic.Chess(), _)                                            => sys.error("Lift not implemented for Chess")
    case (GameLogic.FairySF(), _)                                          => sys.error("Lift not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                          => sys.error("Lift not implemented for samurai")
    case (GameLogic.Togyzkumalak(), strategygames.Lift.Togyzkumalak(lift)) =>
      TogyzkumalakLift(togyzkumalak.format.Uci(lift))
    case (GameLogic.Go(), _)                                               => sys.error("Lift not implemented for Go")
    case (GameLogic.Backgammon(), strategygames.Lift.Backgammon(lift))     =>
      BackgammonLift(backgammon.format.Uci(lift))
    case (GameLogic.Abalone(), _)                                          => sys.error("Lift not implemented for abalone")
    case (GameLogic.Dameo(), _)                                            => sys.error("Lift not implemented for abalone")
    case (GameLogic.Entropy(), _)                                          => sys.error("Lift not implemented for entropy")
    case (GameLogic.FiveInARow(), _)                                       => sys.error("Lift not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), _)                                          => sys.error("Lift not implemented for yonkoma")
    case _                                                                 => sys.error(s"Lift not implemented for ${lib}")
  }

  def apply(lib: GameLogic, pass: strategygames.Pass) = (lib, pass) match {
    case (GameLogic.Draughts(), _)                               => sys.error("Pass not implemented for Draughts")
    case (GameLogic.Chess(), _)                                  => sys.error("Pass not implemented for Chess")
    case (GameLogic.FairySF(), _)                                => sys.error("Pass not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                => sys.error("Pass not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                           => sys.error("Pass not implemented for togyzkumalak")
    case (GameLogic.Go(), strategygames.Pass.Go(pass))           => GoPass(go.format.Uci(pass))
    case (GameLogic.Backgammon(), _)                             => sys.error("Pass not implemented for backgammon")
    case (GameLogic.Abalone(), _)                                => sys.error("Pass not implemented for abalone")
    case (GameLogic.Dameo(), _)                                  => sys.error("Pass not implemented for dameo")
    case (GameLogic.Entropy(), strategygames.Pass.Entropy(pass)) => EntropyPass(entropy.format.Uci(pass))
    case (GameLogic.FiveInARow(), _)                             => sys.error("Pass not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), strategygames.Pass.Yonkoma(pass)) => YonkomaPass(yonkoma.format.Uci(pass))
    case _                                                       => sys.error(s"Pass not implemented for ${lib}")
  }

  def apply(lib: GameLogic, selectSquares: strategygames.SelectSquares) = (lib, selectSquares) match {
    case (GameLogic.Draughts(), _)                                       => sys.error("SelectSquares not implemented for Draughts")
    case (GameLogic.Chess(), _)                                          => sys.error("SelectSquares not implemented for Chess")
    case (GameLogic.FairySF(), _)                                        => sys.error("SelectSquares not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                        => sys.error("SelectSquares not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                   => sys.error("SelectSquares not implemented for togyzkumalak")
    case (GameLogic.Go(), strategygames.SelectSquares.Go(selectSquares)) =>
      GoSelectSquares(go.format.Uci(selectSquares))
    case (GameLogic.Backgammon(), _)                                     => sys.error("SelectSquares not implemented for backgammon")
    case (GameLogic.Abalone(), _)                                        => sys.error("SelectSquares not implemented for abalone")
    case (GameLogic.Dameo(), _)                                          => sys.error("SelectSquares not implemented for dameo")
    case (GameLogic.Entropy(), _)                                        => sys.error("SelectSquares not implemented for entropy")
    case (GameLogic.FiveInARow(), _)                                     => sys.error("SelectSquares not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), _)                                        => sys.error("SelectSquares not implemented for yonkoma")
    case _                                                               => sys.error("Mismatched gamelogic types for SelectSquares")
  }

  def apply(lib: GameLogic, diceRoll: strategygames.DiceRoll) = (lib, diceRoll) match {
    case (GameLogic.Draughts(), _)                                             => sys.error("DiceRoll not implemented for Draughts")
    case (GameLogic.Chess(), strategygames.DiceRoll.Chess(diceRoll))           =>
      ChessDiceRoll(chess.format.Uci(diceRoll))
    case (GameLogic.FairySF(), _)                                              => sys.error("DiceRoll not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                              => sys.error("DiceRoll not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                         => sys.error("DiceRoll not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                                   => sys.error("DiceRoll not implemented for go")
    case (GameLogic.Backgammon(), strategygames.DiceRoll.Backgammon(diceRoll)) =>
      BackgammonDiceRoll(backgammon.format.Uci(diceRoll))
    case (GameLogic.Abalone(), _)                                              => sys.error("DiceRoll not implemented for abalone")
    case (GameLogic.Dameo(), _)                                                => sys.error("DiceRoll not implemented for dameo")
    case (GameLogic.Entropy(), _)                                              => sys.error("DiceRoll not implemented for entropy")
    case (GameLogic.FiveInARow(), _)                                           => sys.error("DiceRoll not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), _)                                              => sys.error("DiceRoll not implemented for yonkoma")
    case _                                                                     => sys.error(s"DiceRoll not implemented for ${lib}")
  }

  def apply(lib: GameLogic, drawCounter: strategygames.DrawCounter) = (lib, drawCounter) match {
    case (GameLogic.Draughts(), _)                                             =>
      sys.error("DrawCounter not implemented for Draughts")
    case (GameLogic.Chess(), _)                                                =>
      sys.error("DrawCounter not implemented for Chess")
    case (GameLogic.FairySF(), _)                                              =>
      sys.error("DrawCounter not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                              =>
      sys.error("DrawCounter not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                         =>
      sys.error("DrawCounter not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                                   =>
      sys.error("DrawCounter not implemented for go")
    case (GameLogic.Backgammon(), _)                                           =>
      sys.error("DrawCounter not implemented for backgammon")
    case (GameLogic.Abalone(), _)                                              =>
      sys.error("DrawCounter not implemented for abalone")
    case (GameLogic.Dameo(), _)                                                =>
      sys.error("DrawCounter not implemented for dameo")
    case (GameLogic.Entropy(), strategygames.DrawCounter.Entropy(drawCounter)) =>
      EntropyDrawCounter(entropy.format.Uci(drawCounter))
    case (GameLogic.FiveInARow(), _)                                           =>
      sys.error("DrawCounter not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), _)                                              =>
      sys.error("DrawCounter not implemented for yonkoma")
    case _                                                                     =>
      sys.error(s"DrawCounter not implemented for ${lib}")
  }

  def apply(lib: GameLogic, endTurn: strategygames.EndTurn) = (lib, endTurn) match {
    case (GameLogic.Draughts(), _)                                           => sys.error("EndTurn not implemented for Draughts")
    case (GameLogic.Chess(), _)                                              => sys.error("EndTurn not implemented for Chess")
    case (GameLogic.FairySF(), _)                                            => sys.error("EndTurn not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                            => sys.error("EndTurn not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                       => sys.error("EndTurn not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                                 => sys.error("EndTurn not implemented for go")
    case (GameLogic.Backgammon(), strategygames.EndTurn.Backgammon(endTurn)) =>
      BackgammonEndTurn(backgammon.format.Uci(endTurn))
    case (GameLogic.Abalone(), _)                                            => sys.error("EndTurn not implemented for abalone")
    case (GameLogic.Dameo(), _)                                              => sys.error("EndTurn not implemented for dameo")
    case (GameLogic.Entropy(), _)                                            => sys.error("EndTurn not implemented for entropy")
    case (GameLogic.FiveInARow(), _)                                         => sys.error("EndTurn not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), _)                                            => sys.error("EndTurn not implemented for yonkoma")
  }

  def apply(lib: GameLogic, cubeAction: strategygames.CubeAction) = (lib, cubeAction) match {
    case (GameLogic.Draughts(), _)                                                 => sys.error("CubeAction not implemented for Draughts")
    case (GameLogic.Chess(), _)                                                    => sys.error("CubeAction not implemented for Chess")
    case (GameLogic.FairySF(), _)                                                  => sys.error("CubeAction not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                                  => sys.error("CubeAction not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                             => sys.error("CubeAction not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                                       => sys.error("CubeAction not implemented for go")
    case (GameLogic.Backgammon(), strategygames.CubeAction.Backgammon(cubeAction)) =>
      BackgammonCubeAction(backgammon.format.Uci(cubeAction))
    case (GameLogic.Abalone(), _)                                                  => sys.error("CubeAction not implemented for abalone")
    case (GameLogic.Dameo(), _)                                                    => sys.error("CubeAction not implemented for dameo")
    case (GameLogic.Entropy(), _)                                                  => sys.error("CubeAction not implemented for entropy")
    case (GameLogic.FiveInARow(), _)                                               => sys.error("CubeAction not implemented for fiveinarow")
    case (GameLogic.Yonkoma(), _)                                                  => sys.error("CubeAction not implemented for yonkoma")
    case _                                                                         => sys.error(s"CubeAction not implemented for ${lib}")
  }

  def apply(lib: GameLogic, swap: strategygames.Swap) = (lib, swap) match {
    case (GameLogic.Draughts(), _)                                     => sys.error("Swap not implemented for Draughts")
    case (GameLogic.Chess(), _)                                        => sys.error("Swap not implemented for Chess")
    case (GameLogic.FairySF(), _)                                      => sys.error("Swap not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                      => sys.error("Swap not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                 => sys.error("Swap not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                           => sys.error("Swap not implemented for go")
    case (GameLogic.Backgammon(), _)                                   => sys.error("Swap not implemented for backgammon")
    case (GameLogic.Abalone(), _)                                      => sys.error("Swap not implemented for abalone")
    case (GameLogic.Dameo(), _)                                        => sys.error("Swap not implemented for dameo")
    case (GameLogic.Entropy(), _)                                      => sys.error("Swap not implemented for entropy")
    case (GameLogic.Yonkoma(), _)                                      => sys.error("Swap not implemented for yonkoma")
    case (GameLogic.FiveInARow(), strategygames.Swap.FiveInARow(swap)) =>
      FiveInARowSwap(fiveinarow.format.Uci(swap))
  }

  def apply(lib: GameLogic, swap2: strategygames.Swap2) = (lib, swap2) match {
    case (GameLogic.Draughts(), _)                                       => sys.error("Swap2 not implemented for Draughts")
    case (GameLogic.Chess(), _)                                          => sys.error("Swap2 not implemented for Chess")
    case (GameLogic.FairySF(), _)                                        => sys.error("Swap2 not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                        => sys.error("Swap2 not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                   => sys.error("Swap2 not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                             => sys.error("Swap2 not implemented for go")
    case (GameLogic.Backgammon(), _)                                     => sys.error("Swap2 not implemented for backgammon")
    case (GameLogic.Abalone(), _)                                        => sys.error("Swap2 not implemented for abalone")
    case (GameLogic.Dameo(), _)                                          => sys.error("Swap2 not implemented for dameo")
    case (GameLogic.Entropy(), _)                                        => sys.error("Swap2 not implemented for entropy")
    case (GameLogic.Yonkoma(), _)                                        => sys.error("Swap2 not implemented for yonkoma")
    case (GameLogic.FiveInARow(), strategygames.Swap2.FiveInARow(swap2)) =>
      FiveInARowSwap2(fiveinarow.format.Uci(swap2))
  }

  def apply(lib: GameLogic, offer10: strategygames.Offer10) = (lib, offer10) match {
    case (GameLogic.Draughts(), _)                                           => sys.error("Offer10 not implemented for Draughts")
    case (GameLogic.Chess(), _)                                              => sys.error("Offer10 not implemented for Chess")
    case (GameLogic.FairySF(), _)                                            => sys.error("Offer10 not implemented for fairysf")
    case (GameLogic.Samurai(), _)                                            => sys.error("Offer10 not implemented for samurai")
    case (GameLogic.Togyzkumalak(), _)                                       => sys.error("Offer10 not implemented for togyzkumalak")
    case (GameLogic.Go(), _)                                                 => sys.error("Offer10 not implemented for go")
    case (GameLogic.Backgammon(), _)                                         => sys.error("Offer10 not implemented for backgammon")
    case (GameLogic.Abalone(), _)                                            => sys.error("Offer10 not implemented for abalone")
    case (GameLogic.Dameo(), _)                                              => sys.error("Offer10 not implemented for dameo")
    case (GameLogic.Entropy(), _)                                            => sys.error("Offer10 not implemented for entropy")
    case (GameLogic.Yonkoma(), _)                                            => sys.error("Offer10 not implemented for yonkoma")
    case (GameLogic.FiveInARow(), strategygames.Offer10.FiveInARow(offer10)) =>
      FiveInARowOffer10(fiveinarow.format.Uci(offer10))
  }

  def apply(lib: GameLogic, gf: GameFamily, action: String): Option[Uci] = lib match {
    case GameLogic.Draughts()     => draughts.format.Uci(action).map(wrap)
    case GameLogic.Chess()        => chess.format.Uci(action).map(wrap)
    case GameLogic.FairySF()      => fairysf.format.Uci(gf, action).map(wrap)
    case GameLogic.Samurai()      => samurai.format.Uci(action).map(wrap)
    case GameLogic.Togyzkumalak() => togyzkumalak.format.Uci(action).map(wrap)
    case GameLogic.Go()           => go.format.Uci(action).map(wrap)
    case GameLogic.Backgammon()   => backgammon.format.Uci(action).map(wrap)
    case GameLogic.Abalone()      => abalone.format.Uci(action).map(wrap)
    case GameLogic.Dameo()        => dameo.format.Uci(action).map(wrap)
    case GameLogic.Entropy()      => entropy.format.Uci(action).map(wrap)
    case GameLogic.FiveInARow()   => fiveinarow.format.Uci(action).map(wrap)
    case GameLogic.Yonkoma()      => yonkoma.format.Uci(action).map(wrap)
  }

  def apply(v: Variant, action: String): Option[Uci] =
    apply(v.gameLogic, v.gameFamily, action)

  private def piotr(lib: GameLogic, gf: GameFamily, action: String): Option[Uci] = lib match {
    case GameLogic.Draughts()     => draughts.format.Uci.piotr(action).map(wrap)
    case GameLogic.Chess()        => chess.format.Uci.piotr(action).map(wrap)
    case GameLogic.FairySF()      => fairysf.format.Uci.piotr(gf, action).map(wrap)
    case GameLogic.Samurai()      => samurai.format.Uci.piotr(action).map(wrap)
    case GameLogic.Togyzkumalak() => togyzkumalak.format.Uci.piotr(action).map(wrap)
    case GameLogic.Go()           => go.format.Uci.piotr(action).map(wrap)
    case GameLogic.Backgammon()   => backgammon.format.Uci.piotr(action).map(wrap)
    case GameLogic.Abalone()      => abalone.format.Uci.piotr(action).map(wrap)
    case GameLogic.Dameo()        => dameo.format.Uci.piotr(action).map(wrap)
    case GameLogic.Entropy()      => entropy.format.Uci.piotr(action).map(wrap)
    case GameLogic.FiveInARow()   => fiveinarow.format.Uci.piotr(action).map(wrap)
    case GameLogic.Yonkoma()      => yonkoma.format.Uci.piotr(action).map(wrap)
  }

  def readList(lib: GameLogic, gf: GameFamily, actions: String): Option[List[Uci]] = lib match {
    case GameLogic.Draughts()     => draughts.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Chess()        => chess.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.FairySF()      => fairysf.format.Uci.readList(gf, actions).map(_.map(wrap))
    case GameLogic.Samurai()      => samurai.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Togyzkumalak() => togyzkumalak.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Go()           => go.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Backgammon()   => backgammon.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Abalone()      => abalone.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Dameo()        => dameo.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Entropy()      => entropy.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.FiveInARow()   => fiveinarow.format.Uci.readList(actions).map(_.map(wrap))
    case GameLogic.Yonkoma()      => yonkoma.format.Uci.readList(actions).map(_.map(wrap))
  }

  def writeList(actions: List[Uci]): String =
    actions.map(_.uci) mkString " "

  def readListPiotr(actions: String): Option[List[Uci]] =
    actions.split('_') match {
      case Array(lib, gf, actions) =>
        actions
          .split(' ')
          .toList
          .map(
            piotr(GameLogic(lib.toInt), GameFamily(gf.toInt), _)
          )
          .sequence
      case _                       => sys.error("No lib encoded into uci piotr")
    }

  def writeListPiotr(gf: GameFamily, actions: List[Uci]): String =
    (if (actions.length > 0)
       s"${gf.gameLogic.id}_${gf.id}_"
     else "") + (actions.map(_.piotr) mkString " ")

}
