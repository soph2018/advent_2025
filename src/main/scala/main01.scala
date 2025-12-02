import scala.io.Source

/**
 *
 * @param init dial at initialisation
 * @param tuples directions
 * @return number of times dial finishes on 0
 */
def getSecret(init: Int, tuples: List[(Char, Int)]): Int =
  val (_, secret) = tuples.foldLeft(init, 0) {
    case ((dial, zeros), (dir, rot)) =>
      val rotSigned = if dir.equals('R') then rot else - rot
      val moveDial = (dial + rotSigned) % 100
      val newDial = if moveDial < 0 then moveDial + 100 else moveDial
      val newZeros = if newDial == 0 then zeros + 1 else zeros
      (newDial, newZeros)
  }
  secret

/**
 *
 * @param init dial at initialisation
 * @param tuples directions
 * @return number of times dial passes 0
 */
def getSuperSecret(init: Int, tuples: List[(Char, Int)]): Int =
  val (_, secret) = tuples.foldLeft(init, 0) {
    case ((dial, zeros), (dir, rot)) =>
      val fullRot = rot / 100
      val partialRot = rot % 100
      val rotSigned = if dir.equals('R') then partialRot else - partialRot
      assert(dial >= 0)
      val moveDial = dial + rotSigned
      val maybeOneMore = if (moveDial <= 0 | moveDial > 99) & dial != 0 then 1 else 0

      val newDial = if (moveDial % 100 < 0) then moveDial + 100 else moveDial % 100
      val newZeros = zeros + fullRot + maybeOneMore
      (newDial, newZeros)
  }
  secret

@main
def run01(): Unit =
  //val buffer = Source.fromFile("src/main/inputs/day01/example.txt")
  val buffer = Source.fromFile("src/main/inputs/day01/input.txt")
  val lines = buffer.getLines()
  val parsed = lines.map { code =>
    val dir = code.charAt(0)
    val rot = code.substring(1).toInt
    (dir, rot)
  }.toList
  val secret1 = getSecret(50, parsed)
  val secret2 = getSuperSecret(50, parsed)
  println(s"Secret part 1: $secret1\nSecret part 2: $secret2")
  buffer.close



