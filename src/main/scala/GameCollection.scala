package strategygames

import variant.Variant

//GameLogic is for the package in the strategygames codebase
//Used for routing the wrapper layer
sealed abstract class GameLogic {
  def id: Int
  def name: String

  override def toString = s"Lib($name)"
}

object GameLogic {

  final case class Chess() extends GameLogic {
    def id   = 0
    def name = "Chess"
  }

  final case class Draughts() extends GameLogic {
    def id   = 1
    def name = "Draughts"
  }

  final case class FairySF() extends GameLogic {
    def id   = 2
    def name = "Fairy Stockfish"
  }

  final case class Samurai() extends GameLogic {
    def id   = 3
    def name = "Samurai"
  }

  final case class Togyzkumalak() extends GameLogic {
    def id   = 4
    def name = "Togyzkumalak"
  }

  final case class Go() extends GameLogic {
    def id   = 5
    def name = "Go"
  }

  final case class Backgammon() extends GameLogic {
    def id   = 6
    def name = "Backgammon"
  }

  final case class Abalone() extends GameLogic {
    def id   = 7
    def name = "Abalone"
  }

  final case class Dameo() extends GameLogic {
    def id   = 8
    def name = "Dameo"
  }

  final case class Entropy() extends GameLogic {
    def id   = 9
    def name = "Entropy"
  }

  final case class FiveInARow() extends GameLogic {
    def id   = 10
    def name = "Five in a Row"
  }

  final case class Yonkoma() extends GameLogic {
    def id   = 11
    def name = "Yonkoma"
  }

  def all: List[GameLogic] =
    List(
      Chess(),
      Draughts(),
      FairySF(),
      Samurai(),
      Togyzkumalak(),
      Go(),
      Backgammon(),
      Abalone(),
      Dameo(),
      Entropy(),
      FiveInARow(),
      Yonkoma()
    )

  // TODO: I'm sure there is a better scala way of doing this
  def apply(id: Int): GameLogic = id match {
    case 1  => Draughts()
    case 2  => FairySF()
    case 3  => Samurai()
    case 4  => Togyzkumalak()
    case 5  => Go()
    case 6  => Backgammon()
    case 7  => Abalone()
    case 8  => Dameo()
    case 9  => Entropy()
    case 10 => FiveInARow()
    case 11 => Yonkoma()
    case _  => Chess()
  }
}

//GameFamily is for related games in one GameLogic
sealed abstract class GameFamily {
  def id: Int
  def key: String
  def gameLogic: GameLogic
  def hasFishnet: Boolean
  def hasAnalysisBoard: Boolean
  def defaultVariant: Variant
  def variants: List[Variant]
  def playerColors: Map[Player, String]
  def playerFENChars: Map[Player, Char]
}

object GameFamily {

  final case class Chess() extends GameFamily {
    def id               = GameLogic.Chess().id
    def key              = GameLogic.Chess().name.toLowerCase()
    def gameLogic        = GameLogic.Chess()
    def hasFishnet       = true
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Chess(strategygames.chess.variant.Standard)
    def variants         = Variant.all(GameLogic.Chess()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Chess)"
  }

  final case class Draughts() extends GameFamily {
    def id               = GameLogic.Draughts().id
    def key              = GameLogic.Draughts().name.toLowerCase()
    def gameLogic        = GameLogic.Draughts()
    def hasFishnet       = false
    def hasAnalysisBoard = false
    def defaultVariant   = Variant.Draughts(strategygames.draughts.variant.Standard)
    def variants         = Variant.all(GameLogic.Draughts())
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Draughts)"
  }

  final case class LinesOfAction() extends GameFamily {
    def id               = 2
    def key              = "loa"
    def gameLogic        = GameLogic.Chess()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Chess(strategygames.chess.variant.LinesOfAction)
    def variants         = Variant.all(GameLogic.Chess()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "black", P2 -> "white")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Lines Of Action)"
  }

  final case class Shogi() extends GameFamily {
    def id               = 3
    def key              = "shogi"
    def gameLogic        = GameLogic.FairySF()
    def hasFishnet       = true
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.FairySF(strategygames.fairysf.variant.Shogi)
    def variants         = Variant.all(GameLogic.FairySF()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "black", P2 -> "white")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Shogi)"
  }

  final case class Xiangqi() extends GameFamily {
    def id               = 4
    def key              = "xiangqi"
    def gameLogic        = GameLogic.FairySF()
    def hasFishnet       = true
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.FairySF(strategygames.fairysf.variant.Xiangqi)
    def variants         = Variant.all(GameLogic.FairySF()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Xiangqi)"
  }

  final case class Flipello() extends GameFamily {
    def id               = 5
    def key              = "flipello"
    def gameLogic        = GameLogic.FairySF()
    def hasFishnet       = true
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.FairySF(strategygames.fairysf.variant.Flipello)
    def variants         = Variant.all(GameLogic.FairySF()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "black", P2 -> "white")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Flipello)"
  }

  final case class Amazons() extends GameFamily {
    def id               = 8
    def key              = "amazons"
    def gameLogic        = GameLogic.FairySF()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.FairySF(strategygames.fairysf.variant.Amazons)
    def variants         = Variant.all(GameLogic.FairySF()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Amazons)"
  }

  final case class Oware() extends GameFamily {
    def id               = 6
    def key              = "oware"
    def gameLogic        = GameLogic.Samurai()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Samurai(strategygames.samurai.variant.Oware)
    def variants         = Variant.all(GameLogic.Samurai()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'S', P2 -> 'N')

    override def toString = "GameFamily(Oware)"
  }

  final case class Togyzkumalak() extends GameFamily {
    def id               = 7
    def key              = "togyzkumalak"
    def gameLogic        = GameLogic.Togyzkumalak()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Togyzkumalak(strategygames.togyzkumalak.variant.Togyzkumalak)
    def variants         = Variant.all(GameLogic.Togyzkumalak()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'S', P2 -> 'N')

    override def toString = "GameFamily(Togyzkumalak)"
  }

  final case class Go() extends GameFamily {
    def id               = 9
    def key              = "go"
    def gameLogic        = GameLogic.Go()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Go(strategygames.go.variant.Go19x19)
    def variants         = Variant.all(GameLogic.Go()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "black", P2 -> "white")
    def playerFENChars   = Map(P1 -> 'b', P2 -> 'w')

    override def toString = "GameFamily(Go)"
  }

  final case class Backgammon() extends GameFamily {
    def id               = 10
    def key              = "backgammon"
    def gameLogic        = GameLogic.Backgammon()
    def hasFishnet       = false
    def hasAnalysisBoard = false
    def defaultVariant   = Variant.Backgammon(strategygames.backgammon.variant.Backgammon)
    def variants         = Variant.all(GameLogic.Backgammon()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Backgammon)"
  }

  final case class BreakthroughTroyka() extends GameFamily {
    def id               = 11
    def key              = "breakthroughtroyka"
    def gameLogic        = GameLogic.FairySF()
    def hasFishnet       = true
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.FairySF(strategygames.fairysf.variant.BreakthroughTroyka)
    def variants         = Variant.all(GameLogic.FairySF()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(BreakthroughTroyka)"
  }

  final case class Abalone() extends GameFamily {
    def id               = 12
    def key              = "abalone"
    def gameLogic        = GameLogic.Abalone()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Abalone(strategygames.abalone.variant.Abalone)
    def variants         = Variant.all(GameLogic.Abalone()).filter(_.gameFamily == this)
    def playerColors     = Map(P1 -> "black", P2 -> "white")
    def playerFENChars   = Map(P1 -> 'b', P2 -> 'w')

    override def toString = "GameFamily(Abalone)"
  }

  final case class Dameo() extends GameFamily {
    def id               = 13
    def key              = GameLogic.Dameo().name.toLowerCase()
    def gameLogic        = GameLogic.Dameo()
    def hasFishnet       = false
    def hasAnalysisBoard = false
    def defaultVariant   = Variant.Dameo(strategygames.dameo.variant.Dameo)
    def variants         = Variant.all(GameLogic.Dameo())
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Dameo)"
  }

  final case class Entropy() extends GameFamily {
    def id               = 14
    def key              = GameLogic.Entropy().name.toLowerCase()
    def gameLogic        = GameLogic.Entropy()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Entropy(strategygames.entropy.variant.Entropy)
    def variants         = Variant.all(GameLogic.Entropy())
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Entropy)"
  }

  final case class FiveInARow() extends GameFamily {
    def id               = 15
    def key              = "fiveinarow"
    def gameLogic        = GameLogic.FiveInARow()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.FiveInARow(strategygames.fiveinarow.variant.Gomoku)
    def variants         = Variant.all(GameLogic.FiveInARow())
    def playerColors     = Map(P1 -> "black", P2 -> "white")
    def playerFENChars   = Map(P1 -> 'b', P2 -> 'w')

    override def toString = "GameFamily(Five in a Row)"
  }

  final case class Yonkoma() extends GameFamily {
    def id               = 16
    def key              = GameLogic.Yonkoma().name.toLowerCase()
    def gameLogic        = GameLogic.Yonkoma()
    def hasFishnet       = false
    def hasAnalysisBoard = true
    def defaultVariant   = Variant.Yonkoma(strategygames.yonkoma.variant.Yonkoma10x10)
    def variants         = Variant.all(GameLogic.Yonkoma())
    def playerColors     = Map(P1 -> "white", P2 -> "black")
    def playerFENChars   = Map(P1 -> 'w', P2 -> 'b')

    override def toString = "GameFamily(Yonkoma)"
  }

  def all: List[GameFamily] = List(
    Chess(),
    Draughts(),
    LinesOfAction(),
    Shogi(),
    Xiangqi(),
    Flipello(),
    Amazons(),
    Oware(),
    Togyzkumalak(),
    Go(),
    Backgammon(),
    BreakthroughTroyka(),
    Abalone(),
    Dameo(),
    Entropy(),
    FiveInARow(),
    Yonkoma()
  )

  // TODO: I'm sure there is a better scala way of doing this
  def apply(id: Int): GameFamily = id match {
    case 1  => Draughts()
    case 2  => LinesOfAction()
    case 3  => Shogi()
    case 4  => Xiangqi()
    case 5  => Flipello()
    case 6  => Oware()
    case 7  => Togyzkumalak()
    case 8  => Amazons()
    case 9  => Go()
    case 10 => Backgammon()
    case 11 => BreakthroughTroyka()
    case 12 => Abalone()
    case 13 => Dameo()
    case 14 => Entropy()
    case 15 => FiveInARow()
    case 16 => Yonkoma()
    case _  => Chess()
  }

}
