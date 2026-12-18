package strategygames.backgammon.format

import strategygames.{ ActionStrs, Player }

object Sgf {

  private def turnToSGF(turnActions: Seq[String]): String =
    turnActions
      .flatMap(Uci.apply(_).flatMap {
        case uci: Uci.Drop       => Some("y" + uci.pos.sgf)
        case uci: Uci.Move       => Some(uci.orig.sgf + uci.dest.sgf)
        case uci: Uci.Lift       => Some(uci.pos.sgf + "z")
        case uci: Uci.DiceRoll   => Some(uci.dice.take(2).sorted.reverse.mkString(""))
        case uci: Uci.CubeAction => Some(uci.interaction.sgf)
        case _                   => None
      })
      .toList
      .mkString("")

  private def colour(player: Player): Char = player.fold('W', 'B')

  // The player of the first turn. A game that starts in Transition (pointState F/f) opens with
  // the roll-off, whose dice name the starter (P2's die first, the higher starts). Any other
  // start keeps the FEN's player, P1 when there is no FEN, as before the roll-off.
  private def firstPlayer(actionStrs: ActionStrs, initialFen: Option[FEN]): Player = {
    val fenPlayer = initialFen.flatMap(_.player).getOrElse(Player.P1)
    if (initialFen.exists(_.phase.transition))
      actionStrs.headOption.flatMap(_.headOption).flatMap(Uci.apply) match {
        case Some(Uci.DiceRoll(List(p2Die, p1Die))) => if (p2Die > p1Die) Player.P2 else Player.P1
        case _                                      => fenPlayer
      }
    else fenPlayer
  }

  // Turns alternate players. An empty turn (one the roll-off skipped) has no node, but its
  // player still takes its place in the alternation. d drops the record's first d turns.
  def actionStrsToOutput(actionStrs: ActionStrs, initialFen: Option[FEN], d: Int = 0) = {
    val first = firstPlayer(actionStrs, initialFen)
    actionStrs.zipWithIndex
      .collect {
        case (turn, index) if index >= d && turn.nonEmpty =>
          val player = if (index % 2 == 0) first else !first
          s";${colour(player)}[${turnToSGF(turn)}]"
      }
      .mkString("\n")
  }

}
