package strategygames.togyzkumalak

// Real Mangala games, one action per entry: our uci (a Lift is ^<pit>) and the position after
// it, without the fullmove field. zkplayarena never increments fullmove, so it is left out.
//
// The zkplayarena games were converted from their own notation (a store landing is written
// d1d1+ there) and every step was checked against an independent model of the rules; the
// PlayOK record is converted the same way. The model is check_mangala.py, attached to PLA-1731.
//
// After the action that ends a game the player shown is the opponent: a game-ending Lift
// ends the turn, as Backgammon's does.
object MangalaFixtures {

  // https://zkplayarena.com/X4BBEiZr
  val zkX4BBEiZr: List[(String, String)] = List(
    ("^d1", "4S,4S,4S,4S,4S,4S/4S,4S,4S,1S,5S,5S 1 0 S"),
    ("f1d2", "4S,4S,4S,5S,5S,5S/4S,4S,4S,1S,5S,1S 2 0 N"),
    ("^c2", "5S,5S,1S,5S,5S,5S/4S,4S,4S,1S,5S,1S 2 1 N"),
    ("^d2", "6S,6S,2S,1S,5S,5S/4S,4S,4S,1S,5S,1S 2 2 N"),
    ("f2b2", "6S,7S,3S,2S,6S,1S/4S,4S,4S,1S,5S,1S 2 2 S"),
    ("^f1", "6S,7S,3S,2S,6S,1S/4S,4S,4S,1S,5S,1 3 2 S"),
    ("c1f1", "6S,7S,3S,2S,6S,1/4S,4S,1S,2S,6S,1 5 2 N"),
    ("a2d1", "1S,7S,3S,2S,6S,1/5S,5S,2S,3S,6S,1 5 3 S"),
    ("e1d2", "1S,7S,3S,3S,7S,1S/5S,5S,2S,3S,1S,1S 6 3 N"),
    ("^a2", "1,7S,3S,3S,7S,1S/5S,5S,2S,3S,1S,1S 6 4 N"),
    ("e2a1", "1S,8S,4S,4S,1S,1S/1,5S,2S,3S,1S,1S 6 11 S"),
    ("^f1", "1S,8S,4S,4S,1S,1S/1,5S,2S,3S,1S,1 7 11 S"),
    ("b1f1", "1S,8S,4S,4S,1S,1/1,1S,3S,4S,2S,1 9 11 N"),
    ("^c2", "2S,9S,1S,4S,1S,1/1,1S,3S,4S,2S,1 9 12 N"),
    ("^a2", "1S,9S,1S,4S,1S,1/1,1S,3S,4S,2S,1 9 13 N"),
    ("^a2", "1,9S,1S,4S,1S,1/1,1S,3S,4S,2S,1 9 14 N"),
    ("b2f1", "1S,1S,1S,4S,1S,1/1S,2S,4S,5S,3S,1S 9 15 S"),
    ("^f1", "1S,1S,1S,4S,1S,1/1S,2S,4S,5S,3S,1 10 15 S"),
    ("^e1", "1S,1S,1S,4S,1S,1/1S,2S,4S,5S,1S,1S 11 15 S"),
    ("^f1", "1S,1S,1S,4S,1S,1/1S,2S,4S,5S,1S,1 12 15 S"),
    ("d1f2", "1S,1S,1S,4S,1S,1S/1S,2S,4S,1S,2S,1S 13 15 N"),
    ("^a2", "1,1S,1S,4S,1S,1S/1S,2S,4S,1S,2S,1S 13 16 N"),
    ("e2d2", "1,1S,1S,5S,1,1S/1S,2S,4S,1S,2S,1S 13 16 S"),
    ("^f1", "1,1S,1S,5S,1,1S/1S,2S,4S,1S,2S,1 14 16 S"),
    ("c1f1", "1,1S,1S,5S,2/1S,2S,1S,2S,3S,1 16 16 N"),
    ("^d2", "1S,2S,2S,1S,2/1S,2S,1S,2S,3S,1 16 17 N"),
    ("^a2", "1,2S,2S,1S,2/1S,2S,1S,2S,3S,1 16 18 N"),
    ("c2b2", "1,3S,1S,1S,2/1S,2S,1S,2S,3S,1 16 18 S"),
    ("^e1", "1,3S,1S,1S,2/1S,2S,1S,2S,1S,1S 17 18 S"),
    ("^f1", "1,3S,1S,1S,2/1S,2S,1S,2S,1S,1 18 18 S"),
    ("b1c1", "1,3S,1S,1S,2/1S,1S,2S,2S,1S,1 18 18 N"),
    ("^b2", "1S,1S,1S,1S,2/1S,1S,2S,2S,1S,1 18 19 N"),
    ("^a2", "1,1S,1S,1S,2/1S,1S,2S,2S,1S,1 18 20 N"),
    ("b2a2", "2,1S,1S,2/1,1S,2S,2S,1S,1 18 22 S"),
    ("b1c1", "2,1S,1S,2/2,3S,2S,1S,1 18 22 N"),
    ("c2b2", "1,1S,1,1S,2/2,3S,2S,1S,1 18 22 S"),
    ("c1e1", "1,1S,1,1S,2/2,1S,3S,2S,1 18 22 N"),
    ("b2a2", "1S,2,1S,2/2,1S,3S,2S,1 18 22 S"),
    ("c1d1", "1S,2,1S,2/3,4S,2S,1 18 22 N"),
    ("^a2", "3,1S,2/3,4S,2S,1 18 23 N"),
    ("d2c2", "2,1S,3/3,4S,2S,1 18 23 S"),
    ("^d1", "2,1S,3/3,1S,3S,1S 19 23 S"),
    ("^f1", "2,1S,3/3,1S,3S,1 20 23 S"),
    ("^e1", "2,1S,3/3,1S,1S,1S 21 23 S"),
    ("^f1", "2,1S,3/3,1S,1S,1 22 23 S"),
    ("d1e1", "2,1S,3/4,2S,1 22 23 N"),
    ("c2b2", "1,1S,4/4,2S,1 22 23 S"),
    ("e1f1", "1,1S,4/4,1S,1S 22 23 N"),
    ("b2a2", "1S,5/4,1S,1S 22 23 S"),
    ("^f1", "1S,5/4,1S,1 23 23 S"),
    ("e1f1", "1S,5/5,1S 23 23 N"),
    ("^a2", "6/6 23 25 S")
  )

  // https://zkplayarena.com/FJenk3KK
  val zkFJenk3KK: List[(String, String)] = List(
    ("e1f2", "4S,4S,4S,4S,4S,5S/4S,4S,4S,4S,1S,5S 1 0 N"),
    ("^c2", "5S,5S,1S,4S,4S,5S/4S,4S,4S,4S,1S,5S 1 1 N"),
    ("a2c1", "1S,5S,1S,4S,4S,5S/5S,5S,5S,4S,1S,5S 1 2 S"),
    ("^c1", "1S,5S,1S,4S,4S,5S/5S,5S,1S,5S,2S,6S 2 2 S"),
    ("d1f2", "1S,5S,1S,4S,4S,1/5S,5S,1S,1S,3S,7S 9 2 N"),
    ("^a2", "1,5S,1S,4S,4S,1/5S,5S,1S,1S,3S,7S 9 3 N"),
    ("b2b1", "1S,1S,1S,4S,4S,1/6S,1,1S,1S,3S,7S 9 10 S"),
    ("^e1", "1S,1S,1S,4S,4S,1/6S,1,1S,1S,1S,8S 10 10 S"),
    ("f1a2", "1,2S,2S,5S,5S,1S/6S,1,1S,1S,1S,1S 13 10 N"),
    ("b2a2", "1,1S,2S,5S,5S,1S/2,1S,1S,1S,1S 13 17 S"),
    ("^f1", "1,1S,2S,5S,5S,1S/2,1S,1S,1S,1 14 17 S"),
    ("e1f1", "1,1S,2S,5S,5S,1/2,1S,1S,2 16 17 N"),
    ("e2a2", "1S,2S,3S,6S,1S,1/2,1S,1S,2 16 17 S"),
    ("d1e1", "1S,2S,3S,6S,2/2,1S,3 18 17 N"),
    ("^a2", "1,2S,3S,6S,2/2,1S,3 18 18 N"),
    ("d2a1", "1S,3S,4S,1S,2/1S,1,1S,3 18 19 S"),
    ("c1d1", "1S,3S,4S,3/1S,5 20 19 N"),
    ("^a2", "1,3S,4S,3/1S,5 20 20 N"),
    ("^b2", "1S,1S,4S,3/1S,5 20 21 N"),
    ("^a2", "1,1S,4S,3/1S,5 20 22 N"),
    ("b2a2", "6/6 24 24 S")
  )

  // https://zkplayarena.com/eM8lOsme
  val zkeM8lOsme: List[(String, String)] = List(
    ("b1e1", "4S,4S,4S,4S,4S,4S/4S,1S,5S,5S,5S,4S 0 0 N"),
    ("^c2", "5S,5S,1S,4S,4S,4S/4S,1S,5S,5S,5S,4S 0 1 N"),
    ("a2c1", "1S,5S,1S,4S,4S,4S/5S,2S,1,5S,5S,4S 0 8 S"),
    ("a1e1", "1S,5S,1S,4S,4S,4S/1S,3S,1S,6S,6S,4S 0 8 N"),
    ("^a2", "1,5S,1S,4S,4S,4S/1S,3S,1S,6S,6S,4S 0 9 N"),
    ("b2b1", "1S,1S,1S,4S,4S,4S/2S,1,1S,6S,6S,4S 0 14 S"),
    ("f1e2", "1S,1S,1S,4S,5S,5S/2S,1,1S,6S,6S,1S 1 14 N"),
    ("^a2", "1,1S,1S,4S,5S,5S/2S,1,1S,6S,6S,1S 1 15 N"),
    ("e2a2", "1,2S,2S,5S,1S,5S/2,1S,6S,6S,1S 1 18 S"),
    ("e1d2", "1,2S,2S,1,2S,6S/2,1S,6S,1S,2S 8 18 N"),
    ("e2d2", "1,2S,2S,1,1S,6S/2,1S,1,1S,2S 8 25 S")
  )

  // https://zkplayarena.com/1S7pQDpB
  val zk1S7pQDpB: List[(String, String)] = List(
    ("^d1", "4S,4S,4S,4S,4S,4S/4S,4S,4S,1S,5S,5S 1 0 S"),
    ("a1d1", "4S,4S,4S,4S,4S,4S/1S,5S,5S,2S,5S,5S 1 0 N"),
    ("^c2", "5S,5S,1S,4S,4S,4S/1S,5S,5S,2S,5S,5S 1 1 N"),
    ("a2c1", "1S,5S,1S,4S,4S,4S/2S,6S,1,2S,5S,5S 1 8 S"),
    ("^b1", "1S,5S,1S,4S,4S,4S/2S,1S,1S,3S,6S,6S 2 8 S"),
    ("f1c2", "1S,5S,1,5S,5S,5S/2S,1S,1S,3S,6S,1S 5 8 N"),
    ("^d2", "2S,6S,1S,1S,5S,5S/2S,1S,1S,3S,6S,1S 5 9 N"),
    ("^a2", "1S,6S,1S,1S,5S,5S/2S,1S,1S,3S,6S,1S 5 10 N"),
    ("^a2", "1,6S,1S,1S,5S,5S/2S,1S,1S,3S,6S,1S 5 11 N"),
    ("f2b2", "1,7S,2S,2S,6S,1S/2S,1S,1S,3S,6S,1S 5 11 S"),
    ("^f1", "1,7S,2S,2S,6S,1S/2S,1S,1S,3S,6S,1 6 11 S"),
    ("d1f1", "1,7S,2S,2S,6S,1/2S,1S,1S,1S,7S,1 8 11 N"),
    ("^e2", "1S,8S,3S,3S,1S,1/2S,1S,1S,1S,7S,1 8 12 N"),
    ("^a2", "1,8S,3S,3S,1S,1/2S,1S,1S,1S,7S,1 8 13 N"),
    ("b2e1", "1S,1S,3S,3S,1S,1/3S,2S,2S,2S,2 8 22 S"),
    ("d1e1", "1S,1S,3S,3S,2/3S,2S,2S,1S,2 10 22 N"),
    ("^a2", "1,1S,3S,3S,2/3S,2S,2S,1S,2 10 23 N"),
    ("b2a2", "2,3S,3S,2/1,2S,2S,1S,2 10 27 S")
  )

  // https://zkplayarena.com/VEXz5FSW
  val zkVEXz5FSW: List[(String, String)] = List(
    ("e1f2", "4S,4S,4S,4S,4S,5S/4S,4S,4S,4S,1S,5S 1 0 N"),
    ("^c2", "5S,5S,1S,4S,4S,5S/4S,4S,4S,4S,1S,5S 1 1 N"),
    ("c2b2", "5S,6S,1,4S,4S,5S/4S,4S,4S,4S,1S,5S 1 1 S"),
    ("^d1", "5S,6S,1,4S,4S,5S/4S,4S,4S,1S,2S,6S 2 1 S"),
    ("d1e1", "5S,6S,1,4S,4S,5S/4S,4S,4S,1,3S,6S 2 1 N"),
    ("b2c1", "6S,1S,1,4S,4S,5S/5S,5S,5S,1,3S,6S 2 2 S"),
    ("^c1", "6S,1S,1,4S,4S,5S/5S,5S,1S,1S,4S,7S 3 2 S"),
    ("e1f2", "6S,1S,1,4S,4S,1/5S,5S,1S,1S,1S,8S 10 2 N"),
    ("a2d1", "1S,1S,1,4S,4S,1/6S,6S,2S,1,1S,8S 10 5 S"),
    ("^b1", "1S,1S,1,4S,4S,1/6S,1S,3S,1S,2S,9S 11 5 S"),
    ("a1f1", "1S,1S,1,4S,4S,1/1S,2S,4S,2S,3S,10S 11 5 N"),
    ("^a2", "1,1S,1,4S,4S,1/1S,2S,4S,2S,3S,10S 11 6 N"),
    ("d2a2", "1,2S,1S,1S,4S,1/1,2S,4S,2S,3S,10S 11 8 S"),
    ("b1c1", "1,2S,1S,1S,4S,1/1,1S,5S,2S,3S,10S 11 8 N"),
    ("e2b2", "1,3S,2S,2S,1S,1/1,1S,5S,2S,3S,10S 11 8 S"),
    ("^e1", "1,3S,2S,2S,1S,1/1,1S,5S,2S,1S,11S 12 8 S"),
    ("^c1", "1,3S,2S,2S,1S,1/1,1S,1S,3S,2S,12S 13 8 S"),
    ("d1f1", "1,3S,2S,2S,1S,1/1,1S,1S,1S,3S,13S 13 8 N"),
    ("^b2", "1S,1S,2S,2S,1S,1/1,1S,1S,1S,3S,13S 13 9 N"),
    ("^a2", "1,1S,2S,2S,1S,1/1,1S,1S,1S,3S,13S 13 10 N"),
    ("e2d2", "1,1S,2S,3S,2/1,1S,1S,1S,3S,13S 13 10 S"),
    ("^e1", "1,1S,2S,3S,2/1,1S,1S,1S,1S,14S 14 10 S"),
    ("e1f1", "1,1S,2S,3S,2/1,1S,1S,1S,1,15S 14 10 N"),
    ("d2b2", "1,2S,3S,1S,2/1,1S,1S,1S,1,15S 14 10 S"),
    ("c1d1", "1,2S,3S,1S,2/1,1S,1,2S,1,15S 14 10 N"),
    ("d2c2", "1,2S,4S,3/1,1S,1,2S,1,15S 14 10 S"),
    ("b1c1", "1,2S,4/3,2S,1,15S 19 10 N"),
    ("b2a2", "1S,1S,4/3,2S,1,15S 19 10 S"),
    ("^f1", "2S,2S,1S,1S,1S,1S/1S,1S,1S,3S,1S,2S 21 10 S"),
    ("^f1", "2S,2S,1S,1S,1S,1S/1S,1S,1S,3S,1S,1S 22 10 S"),
    ("^f1", "2S,2S,1S,1S,1S,1S/1S,1S,1S,3S,1S,1 23 10 S"),
    ("d1f1", "2S,2S,1S,1S,1S,1/1S,1S,1S,1S,2S,1 25 10 N")
  )

  // https://zkplayarena.com/Nhy8xPQ4
  val zkNhy8xPQ4: List[(String, String)] = List(
    ("f1e2", "4S,4S,4S,4S,5S,5S/4S,4S,4S,4S,4S,1S 1 0 N"),
    ("^c2", "5S,5S,1S,4S,5S,5S/4S,4S,4S,4S,4S,1S 1 1 N"),
    ("f2b2", "5S,6S,2S,5S,6S,1S/4S,4S,4S,4S,4S,1S 1 1 S"),
    ("^f1", "5S,6S,2S,5S,6S,1S/4S,4S,4S,4S,4S,1 2 1 S"),
    ("e1f2", "5S,6S,2S,5S,6S,1/4S,4S,4S,4S,1S,1S 5 1 N"),
    ("^d2", "6S,7S,3S,1S,6S,1/4S,4S,4S,4S,1S,1S 5 2 N"),
    ("^e2", "7S,8S,4S,2S,1S,1/4S,4S,4S,4S,1S,1S 5 3 N"),
    ("^c2", "8S,9S,1S,2S,1S,1/4S,4S,4S,4S,1S,1S 5 4 N"),
    ("c2b2", "8S,10S,1,2S,1S,1/4S,4S,4S,4S,1S,1S 5 4 S"),
    ("^f1", "8S,10S,1,2S,1S,1/4S,4S,4S,4S,1S,1 6 4 S"),
    ("^d1", "8S,10S,1,2S,1S,1/4S,4S,4S,1S,2S,1S 7 4 S"),
    ("^f1", "8S,10S,1,2S,1S,1/4S,4S,4S,1S,2S,1 8 4 S"),
    ("d1e1", "8S,10S,1,2S,1S,1/4S,4S,4S,1,3S,1 8 4 N"),
    ("d2c2", "8S,10S,1,1S,1S,1/4S,4S,2,3S,1 8 9 S"),
    ("^e1", "8S,10S,1,1S,1S,1/4S,4S,2,1S,1S 9 9 S"),
    ("^f1", "8S,10S,1,1S,1S,1/4S,4S,2,1S,1 10 9 S"),
    ("b1e1", "8S,10S,1,1S,1S,1/4S,1S,1S,1S,2S,1 10 9 N"),
    ("d2c2", "8S,10S,2,1S,1/4S,1S,1,1S,2S,1 10 11 S"),
    ("d1e1", "8S,10S,2,1S,1/4S,1S,2,3S,1 10 11 N"),
    ("b2f2", "9S,1S,2,1S,1/5S,2S,1S,1S,4S,1 10 14 S"),
    ("e1f2", "9S,1S,2,1S,1S/5S,2S,1S,1S,1S,1S 11 14 N"),
    ("e2d2", "9S,1S,3,1S/5S,2S,1S,1,1S,1S 11 16 S"),
    ("^f1", "9S,1S,3,1S/5S,2S,1S,1,1S,1 12 16 S"),
    ("e1f1", "9S,1S,4/5S,2S,1S,3 14 16 N"),
    ("a2f2", "1S,1S,4/6S,3S,2S,1S,1S,1 14 19 S"),
    ("a1f1", "1S,1S,4/1S,4S,3S,2S,2S,1S 14 19 N"),
    ("^a2", "1,1S,4/1S,4S,3S,2S,2S,1S 14 20 N"),
    ("b2a2", "6/6 14 34 S")
  )

  // PlayOK, 14-stone lap that ends on its own pit (e1, the last action). The record, verbatim:
  // 1. 25 25 2. 41 41 3. 3M - 4. 15 3M 5. - 15 6. 46 46 7. 45 45 8. 23 23 9. 35 35 10. 45 45
  // 11. 65 65 12. 45 45 13. 55
  // Each move is the pit played then the pit the last stone landed in, numbered by the pit's
  // owner from 1 to 6; M is the store and - the slot skipped for an extra turn.
  val playOkLap: List[(String, String)] = List(
    ("b1e1", "4S,4S,4S,4S,4S,4S/4S,1S,5S,5S,5S,4S 0 0 N"),
    ("e2b2", "4S,5S,5S,5S,1S,4S/4S,1S,5S,5S,5S,4S 0 0 S"),
    ("d1f2", "4S,5S,5S,5S,1S,5S/4S,1S,5S,1S,6S,5S 1 0 N"),
    ("c2a1", "5S,6S,1S,5S,1S,5S/5S,1S,5S,1S,6S,5S 1 1 S"),
    ("^c1", "5S,6S,1S,5S,1S,5S/5S,1S,1S,2S,7S,6S 2 1 S"),
    ("a1e1", "5S,6S,1S,5S,1S,5S/1S,2S,2S,3S,8S,6S 2 1 N"),
    ("^d2", "6S,7S,2S,1S,1S,5S/1S,2S,2S,3S,8S,6S 2 2 N"),
    ("f2b2", "6S,8S,3S,2S,2S,1S/1S,2S,2S,3S,8S,6S 2 2 S"),
    ("d1f1", "6S,8S,3S,2S,2S,1S/1S,2S,2S,1S,9S,7S 2 2 N"),
    ("c2a2", "7S,9S,1S,2S,2S,1S/1S,2S,2S,1S,9S,7S 2 2 S"),
    ("d1e1", "7S,9S,1S,2S,2S,1S/1S,2S,2S,1,10S,7S 2 2 N"),
    ("c2b2", "7S,10S,1,2S,2S,1S/1S,2S,2S,1,10S,7S 2 2 S"),
    ("b1c1", "7S,10S,1,2S,2S,1S/1S,1S,3S,1,10S,7S 2 2 N"),
    ("e2d2", "7S,10S,1,3S,1S,1S/1S,1S,3S,1,10S,7S 2 2 S"),
    ("c1e1", "7S,10S,1,3S,1S,1S/1S,1S,1S,1S,11S,7S 2 2 N"),
    ("d2b2", "7S,11S,1S,1S,1S,1S/1S,1S,1S,1S,11S,7S 2 2 S"),
    ("d1e1", "7S,11S,1S,1S,1S,1S/1S,1S,1S,1,12S,7S 2 2 N"),
    ("c2b2", "7S,12S,1,1S,1S,1S/1S,1S,1S,1,12S,7S 2 2 S"),
    ("f1b2", "7S,13S,1S,2S,2S,2S/1S,1S,1S,1,12S,1S 3 2 N"),
    ("a2e1", "1S,13S,1S,2S,2S,2S/2S,2S,2S,1S,13S,1S 3 3 S"),
    ("d1e1", "1S,13S,1S,2S,2S,2S/2S,2S,2S,1,14S,1S 3 3 N"),
    ("c2b2", "1S,14S,1,2S,2S,2S/2S,2S,2S,1,14S,1S 3 3 S"),
    ("e1e1", "2S,15S,1S,3S,3S,3S/3S,3S,3S,1S,2S,2S 4 3 N")
  )

  val all: List[List[(String, String)]] =
    List(zkX4BBEiZr, zkFJenk3KK, zkeM8lOsme, zk1S7pQDpB, zkVEXz5FSW, zkNhy8xPQ4, playOkLap)

}
