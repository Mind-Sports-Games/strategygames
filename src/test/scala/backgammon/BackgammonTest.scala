package strategygames.backgammon

import cats.data.Validated
import org.specs2.matcher.ValidatedMatchers
import org.specs2.mutable.Specification

import strategygames.backgammon.format.{ FEN, Uci }
import strategygames.backgammon.variant.Variant

import strategygames.Player

// Helper object OUTSIDE of specs2 scope to avoid implicit conversion issues
object BackgammonTestUtils {
  def movesToUciSet(moves: Iterable[Move]): Set[String] =
    moves.toList.map(_.toUci.uci).toSet

  def liftsToUciSet(lifts: List[Lift]): Set[String] =
    lifts.map(_.toUci.uci).toSet

  def dropsToUciSet(drops: List[Drop]): Set[String] =
    drops.map(_.toUci.uci).toSet

  def dropsToUciList(drops: List[Drop]): List[String] =
    drops.map(_.toUci.uci)

  def actionsToUciList(actions: List[Action]): List[String] =
    actions.map(_.toUci.uci)
}

class BackgammonTest extends Specification with ValidatedMatchers {

  def playUciList(game: Game, ucis: List[Uci]): Validated[String, Game] =
    ucis.foldLeft(Validated.valid(game): Validated[String, Game]) { (vg, action) =>
      vg.andThen { g => g.apply(action).map(_._1) }
    }

  def playActionStrs(
      actionStrs: List[String],
      game: Option[Game] = None,
      variant: Option[Variant] = None,
      startPlayer: Player = Player.P1
  ): Validated[String, Game] =
    playUciList(
      game.getOrElse(newGame(variant.getOrElse(Variant.default), startPlayer)),
      Uci.readList(actionStrs.mkString(" ")).getOrElse(List())
    )

  // A new game in Transition with the given placeholder player. P1 is the initial FEN; P2
  // comes from the same FEN with player b (anchored like the old makeGame(variant, P2)). Either
  // way the first roll is the roll-off, so its dice decide who starts (P2's die first).
  def newGame(variant: Variant, startPlayer: Player = Player.P1): Game =
    startPlayer.fold(
      Game(variant),
      Game(Some(variant), Some(FEN(variant.initialFen.value.replace(" w ", " b "))))
    )

  def forceValidGameToGame(validGame: Validated[String, Game]): Game =
    validGame.toOption.head

  // Helper to convert moves to UCI strings - avoids specs2 implicit conversion issues
  def movesToUciSet(moves: Iterable[Move]): Set[String] =
    moves.toList.map(_.toUci.uci).toSet

  def liftsToUciSet(lifts: List[Lift]): Set[String] =
    lifts.map(_.toUci.uci).toSet

  def dropsToUciSet(drops: List[Drop]): Set[String] =
    drops.map(_.toUci.uci).toSet

  def dropsToUciList(drops: List[Drop]): List[String] =
    drops.map(_.toUci.uci)

  def actionsToUciList(actions: List[Action]): List[String] =
    actions.map(_.toUci.uci)

}
