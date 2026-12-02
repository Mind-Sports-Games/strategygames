package strategygames

import org.specs2.mutable.Specification

class PlayerSgfCharsTest extends Specification {

  "every game family's SGF letters" should {
    "be its playerColors, first letter uppercased" in {
      GameFamily.all.map(family => family.key -> family.playerSgfChars) === GameFamily.all.map(family =>
        family.key -> family.playerColors.view.mapValues(_.head.toUpper).toMap
      )
    }
  }
}
