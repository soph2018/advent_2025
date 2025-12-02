import scala.io.Source

def getSecret(init: Int, tuples: List[(Char, Int)]): Int =
  val (_, secret) = tuples.foldLeft(init, 0) {
    case ((dial, zeros), (dir, rot)) =>
      val rotSigned = if dir.equals('R') then rot else - rot
      val moveDial = dial + rotSigned
      val newDial = if moveDial % 100 < 0 then moveDial + 100 else moveDial % 100
      val newZeros = if newDial == 0 then zeros + 1 else zeros
      (newDial, newZeros)
  }
  secret

def getSuperSecret(init: Int, tuples: List[(Char, Int)]): Int =
  val (_, secret) = tuples.foldLeft(init, 0) {
    case ((dial, zeros), (dir, rot)) =>
      val fullRot = rot / 100
      val partialRot = rot % 100
      val rotSigned = if dir.equals('R') then partialRot else -partialRot
      // dial = 0
      assert(dial >= 0)
      val maybeOneMore = if ((dial + rotSigned <= 0) | (dial + rotSigned > 99)) & dial != 0 then 1 else 0
      val moveDial = dial + rotSigned

      val newDial = if (moveDial % 100 < 0) then moveDial + 100 else moveDial % 100
      val newZeros = zeros + fullRot + maybeOneMore
      (newDial, newZeros)
  }
  secret

@main
def main(): Unit =
  //val buffer = Source.fromFile("src/main/inputs/day01/example.txt")
  val buffer = Source.fromFile("src/main/inputs/day01/input.txt")
  val lines = buffer.getLines()
  val parsed = lines.map { code =>
    val dir = code.charAt(0)
    val rot = ("""\d+""".r findFirstIn code).get.toInt
    (dir, rot)
  }.toList
  // val secret = getSecret(50, parsed)
   println(-778 / 100)
//  println(-99 % 100)
  val secret2 = getSuperSecret(50, parsed)
  println(secret2)
  buffer.close



