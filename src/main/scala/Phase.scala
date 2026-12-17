package strategygames

// The phase of play a situation is in. Most game logics are always Playing.
// Transition: the position is set up but nobody is to move until a set-up action is taken
// (backgammon: the board is reset for a point, and its opening roll — the roll-off — picks
// the starter). During Transition, Situation.player is a placeholder, not who is to move.
sealed abstract class Phase {

  def playing: Boolean    = this == Phase.Playing
  def transition: Boolean = this == Phase.Transition

}

object Phase {

  case object Playing    extends Phase
  case object Transition extends Phase

  val all: List[Phase] = List(Playing, Transition)

}
