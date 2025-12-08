import scala.annotation.tailrec
import scala.collection.mutable
import scala.io.Source
import scala.collection.mutable.IndexedSeq

def forkLiftRolls(rolls: List[String]): Int =
  val rollLines = rolls.map(
    line => line.map(char => if char == '.' then 0 else 1).zipWithIndex
  ).toIndexedSeq.zipWithIndex // index is second position

  def getAdjacentRolls(i: Int, j: Int) =
    val directions =
      for di <- -1 to 1; dj <- -1 to 1
          if !(di == 0 && dj == 0)
      yield (di, dj)

    val validIndices = directions.filter {
      case (k, l) =>
        val di = i + k
        val dj = j + l
        // check indices are in bound
        di >= 0 && di < rolls.length
          && dj >= 0 && dj < rolls.head.length
    }.map((k, l) => (i + k, j + l))
    validIndices.map {
      (k, l) =>
        // get value at the adjacent indice
        val lineK = rollLines(k)._1
        val elem = lineK(l)._1
        elem
    }

  rollLines.foldLeft (0) {
    case (sum, (line, i)) =>
      val resLine = line.map {
        case (roll, j) =>
          //println(s"TEST roll = $roll ,j= $j")
          val adj = getAdjacentRolls(i, j)
          val adjSum = adj.sum
          if adj.sum < 4 && roll == 1 then 1 else 0
      }
      sum + resLine.sum
  }

def recursiveForkLiftRolls(rolls: List[String]): Int =
  val rollLines = rolls.map(
    line => line.map(char => if char == '.' then 0 else 1).to(mutable.IndexedSeq).zipWithIndex
  ).to(mutable.IndexedSeq).zipWithIndex // index is second position
  println(rollLines(0))

  def getAdjIndices(i: Int, j: Int): List[(Int,Int)] =
    val directions =
      for di <- -1 to 1; dj <- -1 to 1
          if !(di == 0 && dj == 0)
      yield (di, dj)

    directions.filter {
      case (k, l) =>
        val di = i + k
        val dj = j + l
        // check indices are in bound
        di >= 0 && di < rolls.length
          && dj >= 0 && dj < rolls.head.length
    }.map((k, l) => (i + k, j + l)).toList

  def getElemAt(i: Int, j: Int): Int =
    val lineK = rollLines(i)._1
    lineK(j)._1


  def lessThan4Neighbors(i: Int, j: Int): Boolean =
    val neighbors = getAdjIndices(i, j)
    neighbors.map((a,b) => getElemAt(a,b)).sum < 4 && getElemAt(i,j) == 1


  var visited: Set[(Int, Int)] = Set()
  // get the initial rolls to remove
  val (numberRemoved, nextRolls) = rollLines.foldLeft (0, List.empty[(Int, Int)]) {
    case ((sumCol, nextRollsCol), (line, i)) =>
      line.foldLeft (sumCol, nextRollsCol) {
        case ((sumLine, nextRollsLine), (currentRoll, j)) =>
          val neighbors = getAdjIndices(i, j)

          val neighborsSum = neighbors.map((ni, nj) => getElemAt(ni, nj)).sum
          val canFork = neighborsSum < 4 && currentRoll == 1
          if canFork then
            val (inner, n) = rollLines(i)
            inner(j) = (0, j)
            rollLines(i) = (inner, n)
            visited += (i, j)
          // get potential neigbors once the roll lifted
          val potentialRolls = neighbors.filter {
            case (ni, nj) => lessThan4Neighbors(ni, nj) && !visited(ni, nj)
          }
          val canForkCurrentRoll = if canFork then 1 else 0
          (canForkCurrentRoll + sumLine, potentialRolls ::: nextRollsLine)
      }

  }
  val distinctNextRolls = nextRolls.distinct



  @tailrec
  def recursive(rollsToLift: List[(Int, Int)], sum: Int): Int =
    println(s"REC: $rollsToLift, sum=$sum")
    rollsToLift match
      case ::((i, j), next) =>
        val currentRoll = getElemAt(i, j)
        val neighbors = getAdjIndices(i, j)
        val neighborsSum = neighbors.map((ni, nj) => getElemAt(ni, nj)).sum
        val canFork = neighborsSum < 4 && currentRoll == 1
        if canFork then
          val (inner, n) = rollLines(i)
          inner(j) = (0, j)
          rollLines(i) = (inner, n)
          visited += (i, j)
        // get potential neigbors once the roll lifted
        val potentialRolls = neighbors.filter {
          case (ni, nj) =>
            lessThan4Neighbors(ni, nj) && !visited(ni, nj)
        }.distinct
        val canForkCurrentRoll = if canFork then 1 else 0
        recursive((potentialRolls ::: next).distinct, sum + canForkCurrentRoll)

      case Nil => sum

  numberRemoved + recursive(distinctNextRolls, 0)

@main
def run04(): Unit =
  val buffer = Source.fromFile("src/main/inputs/day04/input.txt")
  // val buffer = Source.fromFile("src/main/inputs/day04/example.txt")
  val paperRolls = buffer.getLines().toList
  println(s"paperRolls : ${paperRolls.head}")
  val solution1 = forkLiftRolls(paperRolls)


  println(s"SOL1 : $solution1")
  val t1 = System.nanoTime
  val solution2 = recursiveForkLiftRolls(paperRolls)
  val duration = (System.nanoTime - t1) / 1e9d
  println(s"TIME part 2: $duration")

  println(s"output of part 1: $solution1\noutput of part 2: $solution2")

