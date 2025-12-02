import scala.io.Source

def isRepetition(i: Int): Int =
  val str = i.toString
  val len = str.length
  if len % 2 != 0 then 0 else
    val left = str.substring(0, len / 2)
    val right = str.substring(len / 2)
    if left == right then i else 0

def inspectRange(start: Int, end: Int): Int =
  if start > end then 0 else isRepetition(start) + inspectRange(start + 1, end)

def findInvalidIds(tuples: Array[(Int, Int)]): Int =
  tuples.foldLeft(0) {
    case (sum, (start, end)) =>
      sum + inspectRange(start, end)
  }


@main
def run02(): Unit =
  val buffer = Source.fromFile("src/main/inputs/day02/example.txt")
  val str = buffer.getLines().toList.head
  val ranges = str.split(',').map { range =>
      val bounds = range.split('-')
      (bounds.head.toInt, bounds.tail.head.toInt)
  }

  val invalidIds = findInvalidIds(ranges)
  println(s"sum of invalid ids in example : $invalidIds")
  println(s"invalid ids in input : $invalidIds")

// 100-1000 // 1000 - 100'000