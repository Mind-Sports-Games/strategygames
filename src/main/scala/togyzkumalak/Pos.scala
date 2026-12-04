package strategygames.togyzkumalak

import strategygames.{ Piotr, Player }

import scala.math.{ abs, max, min }

case class Pos private (index: Int) extends AnyVal {

  def down: Option[Pos]      = Pos.at(file.index, rank.index - 1)
  def left: Option[Pos]      = Pos.at(file.index - 1, rank.index)
  def downLeft: Option[Pos]  = Pos.at(file.index - 1, rank.index - 1)
  def downRight: Option[Pos] = Pos.at(file.index + 1, rank.index - 1)
  def up: Option[Pos]        = Pos.at(file.index, rank.index + 1)
  def right: Option[Pos]     = Pos.at(file.index + 1, rank.index)
  def upLeft: Option[Pos]    = Pos.at(file.index - 1, rank.index + 1)
  def upRight: Option[Pos]   = Pos.at(file.index + 1, rank.index + 1)

  def >|(stop: Pos => Boolean): List[Pos]                   = |<>|(stop, _.right)
  def |<(stop: Pos => Boolean): List[Pos]                   = |<>|(stop, _.left)
  def |<>|(stop: Pos => Boolean, dir: Direction): List[Pos] =
    dir(this) map { p =>
      p :: (if (stop(p)) Nil else p.|<>|(stop, dir))
    } getOrElse Nil

  def ?<(other: Pos): Boolean = file < other.file
  def ?>(other: Pos): Boolean = file > other.file
  def ?+(other: Pos): Boolean = rank < other.rank
  def ?^(other: Pos): Boolean = rank > other.rank
  def ?|(other: Pos): Boolean = file == other.file
  def ?-(other: Pos): Boolean = rank == other.rank

  def <->(other: Pos): Iterable[Pos] =
    min(file.index, other.file.index) to max(file.index, other.file.index) flatMap { Pos.at(_, rank.index) }

  def touches(other: Pos): Boolean = xDist(other) <= 1 && yDist(other) <= 1

  def onSameDiagonal(other: Pos): Boolean =
    file.index - rank.index == other.file.index - other.rank.index || file.index + rank.index == other.file.index + other.rank.index
  def onSameLine(other: Pos): Boolean     = ?-(other) || ?|(other)

  def xDist(other: Pos) = abs(file - other.file)
  def yDist(other: Pos) = abs(rank - other.rank)

  def isLight: Boolean = (file.index + rank.index) % 2 == 1

  @inline def file = File of this
  @inline def rank = Rank of this

  def piotr: Char = Pos.piotrs(index)
  def piotrStr    = piotr.toString

  def player: Player = if (index < File.allSize) Player.P1 else Player.P2

  def last(width: Int): Boolean =
    if (rank.index == 0) (index + 1) % width == 0
    else index == Pos.allSize - 1

  def indexByWidth(width: Int): Int =
    if (rank.index == 0) index
    else index - (File.allSize - width) * 2

  // The pit facing this one across the board, e.g. a1 and a2, whatever the width
  def oppositePit: Pos = new Pos(Pos.allSize - 1 - index)

  // The other player's pit with the same number, i.e. rotationally symmetric
  // e.g. a1 and i2 are both pit 1 on a board of width 9
  def sameNumberPit(width: Int): Pos = {
    val distance = Pos.allSize - width
    new Pos(if (rank.index == 0) index + distance else index - distance)
  }

  def key               = file.toString + rank.toString
  override def toString = key
}

object Pos {
  def apply(index: Int): Option[Pos] =
    if (0 <= index && index < File.allSize * Rank.allSize) Some(new Pos(index))
    else None

  def apply(file: File, rank: Rank): Pos =
    if (rank.index == 0) new Pos(file.index)
    else new Pos(File.allSize * (rank.index + 1) - 1 - file.index)

  def at(x: Int, y: Int): Option[Pos] =
    if (0 <= x && x < File.allSize && 0 <= y && y < Rank.allSize)
      Some(new Pos(x + (File.allSize - x) * y))
    else None

  def fromKey(key: String): Option[Pos] = allKeys get key

  def piotr(c: Char): Option[Pos] = allPiotrs get c

  def keyToPiotr(key: String)          = fromKey(key) map (_.piotr)
  def doubleKeyToPiotr(key: String)    =
    for {
      a <- keyToPiotr(key take 2)
      b <- keyToPiotr(key drop 2)
    } yield s"$a$b"
  def doublePiotrToKey(piotrs: String) =
    for {
      a <- piotr(piotrs.head)
      b <- piotr(piotrs(1))
    } yield s"${a.key}${b.key}"

  val A1 = new Pos(0)
  val B1 = new Pos(1)
  val C1 = new Pos(2)
  val D1 = new Pos(3)
  val E1 = new Pos(4)
  val F1 = new Pos(5)
  val G1 = new Pos(6)
  val H1 = new Pos(7)
  val I1 = new Pos(8)

  // backwards for 2nd rank
  val I2 = new Pos(9)
  val H2 = new Pos(10)
  val G2 = new Pos(11)
  val F2 = new Pos(12)
  val E2 = new Pos(13)
  val D2 = new Pos(14)
  val C2 = new Pos(15)
  val B2 = new Pos(16)
  val A2 = new Pos(17)

  // if adding new Pos check for use of Pos.all
  val all: List[Pos] = (0 to (File.allSize * Rank.allSize) - 1).map(new Pos(_)).toList

  private lazy val piotrs: Array[Char] = Piotr.table(all.map(_.key))
  val allSize: Int                     = all.size

  def allByWidth(width: Int): List[Pos] = all.filter(_.file.index < width)

  val allKeys: Map[String, Pos] = all
    .map { pos =>
      pos.key -> pos
    }
    .to(Map)

  val allPiotrs: Map[Char, Pos] = all
    .map { pos =>
      pos.piotr -> pos
    }
    .to(Map)

  // val posR  = "([a-i][1-9]|[a-i]10)"
  val posR = "([a-i][1-2])"

}
