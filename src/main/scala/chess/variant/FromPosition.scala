package strategygames.chess.variant

case object FromPosition
    extends Variant(
      id = 3,
      key = "fromPosition",
      name = "From Position",
      standardInitialPosition = false
    ) {

  def pieces = Standard.pieces

}
