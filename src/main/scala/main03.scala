import scala.io.Source
import scala.math.pow

def findLargestJolt1(batteries: String): Int =
  val numbers = batteries.grouped(1).toList.map(n => n.toInt).zipWithIndex
  val len = numbers.size
  val (left, right) = numbers.foldLeft((0, 0)) {
    case ((a,b), (n, i)) =>
      // it cannot be updated as last indice of the number list because it would be a 1 digit
      if n > a & i != len - 1 then
        // if a is updated, then we need to find b on the right of the number (otherwise it it not the right order
        (n, 0)
      else if n > b then
        (a, n)
      else
        (a, b)
  }
  left * 10 + right


def outputJoltage1(banks: List[String]): Int =
  banks.map(findLargestJolt1).sum


def findLargestJolt2(batteries: String): Long =
  // numbers : array for fast access to elements
  val numbers = batteries.grouped(1).toList.map(n => n.toInt).toArray
  val len = numbers.size
  // memoization of the results
  // two indices to get the result of the Joltage:
  // i : indice in battery list (numbers)
  // k : number of batteries left to pick
  val memoJoltage = collection.mutable.Map[(Int, Int), Option[Long]]()
  memoJoltage.update((0, 0), Some(0))
  memoJoltage.update((1, 1), Some(numbers.head))
  // last element is picked if there is one battery left
  memoJoltage.update((len - 1, 1), Some(numbers(len - 1)))
  // do not pick the last elem since no batteries left
  memoJoltage.update((len - 1, 0), Some(0))

  def joltage(i: Int, k: Int): Option[Long] = {
    if i > len - 1 then None
    else if k <= 0 then Some(0L)
    else if i == len - 1 & k == 1 then
      val last = numbers(len - 1).toLong
      // println(s"picking last digit k==1 : $last")
      Some(numbers(len - 1).toLong) // last digit, no need to multiply by 10
    // batteries left to pick and we are already at end of array
    else if i == len - 1 & k > 1 then None
    else
      // pickCurrentBattery : numbers(i) * 10^k + joltage(i + 1, k - 1)
      // increment indice and decrement number of batteries
      val currentDigit = numbers(i)
      val getRemainingBatteries1 = memoJoltage.getOrElseUpdate((i + 1, k - 1), joltage(i + 1, k - 1))
      // do not pick current battery and check for further combinations
      val getRemainingBatteries2 = memoJoltage.getOrElseUpdate((i + 1, k), joltage(i + 1, k))

      (getRemainingBatteries1, getRemainingBatteries2) match
        case (None, Some(get2)) => Some(get2)
        case (Some(get1), None) =>
          val currentNum = numbers(i).toLong // * pow(10, k - 1).toInt
          Some(numbers(i) * pow(10, k - 1).toLong + get1)
        case (Some(get1), Some(get2)) =>
          val pickCurrentBattery = numbers(i) * pow(10, k - 1).toLong + get1
          if get2 > pickCurrentBattery then
            // println(s"trailing (not picking current battery) : $get2")
            Some(get2) else
            val currentNum = numbers(i)
            // println(s"adding numbers : $currentNum :: $get1, res = $pickCurrentBattery")
            Some(pickCurrentBattery)
        case _ => None
  }


  joltage(0, 12) match
    case Some(res) => res
    case None => -1

def outputJoltage2(banks: List[String]): Long =
  banks.map(findLargestJolt2).sum


@main
def run03(): Unit =
  val buffer = Source.fromFile("src/main/inputs/day03/input.txt")
  // val buffer = Source.fromFile("src/main/inputs/day03/example.txt")
  val banks = buffer.getLines().toList
  val solution1 = outputJoltage1(banks)
  val t1 = System.nanoTime
  val solution2 = outputJoltage2(banks)
  val duration = (System.nanoTime - t1) / 1e9d
  println(s"TIME part 2: $duration")

  println(s"output Joltage of part 1: $solution1\noutput Joltage of part 2: $solution2")