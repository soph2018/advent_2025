import scala.annotation.tailrec
import scala.io.Source

def isDoubleRep(i: Long): Long =
  val str = i.toString
  val len = str.length
  if len % 2 != 0 then 0 else
    val left = str.substring(0, len / 2)
    val right = str.substring(len / 2)
    if left == right then i else 0

def isRepetition(str: String, size: Int): Long =
  val chunks = str.grouped(size).toList
  val fst = chunks.head
  val allEqual = str.grouped(size).toList.foldLeft(true) {
    (stillEqual, chunk) =>
      chunk == fst & stillEqual
  }
  if allEqual then str.toLong else 0L

def isMultipleRep(i: Long): Long =
  val str = i.toString
  val len = str.length
  val dividors = (1 until len).filter(len % _ == 0)
  dividors.foldLeft(List.empty[Long]) {
    (ids, size) => isRepetition(str, size) :: ids
  }.distinct.sum

@tailrec
def inspectMultipleInRange(start: Long, end: Long, sum: Long): Long =
  if start > end then sum else inspectMultipleInRange(start + 1, end, isMultipleRep(start) + sum)

def findMulipleRepetitions(tuples: Array[(Long, Long)]): Long =
  val invalidPerRange = tuples.map {
    case (start, end) =>
      inspectMultipleInRange(start, end, 0)
  }
  invalidPerRange.sum

@tailrec
def inspectDoubleRange(start: Long, end: Long, sum: Long): Long =
  if start > end then sum else inspectDoubleRange(start + 1, end, isDoubleRep(start) + sum)

def findDoubles(tuples: Array[(Long, Long)]): Long =
  val invalidPerRange = tuples.map {
    case (start, end) =>
      inspectDoubleRange(start, end, 0)
  }
  invalidPerRange.sum

@main
def run02(): Unit =
  val buffer = Source.fromFile("src/main/inputs/day02/input.txt")
  // val buffer = Source.fromFile("src/main/inputs/day02/example.txt")
  val str = buffer.getLines().toList.head
  val ranges = str.split(',').map { range =>
      val bounds = range.split('-')
      (bounds.head.toLong, bounds.tail.head.toLong)
  }
  val invalidIds = findDoubles(ranges)
  val t1 = System.nanoTime
  val invalidIds2 = findMulipleRepetitions(ranges)
  val duration = (System.nanoTime - t1) / 1e9d
  println(s"TIME : $duration")



  println(s"sum of invalid ids (double repetition only): $invalidIds\nsum of invalid ids (multiple repetitions): $invalidIds2")
