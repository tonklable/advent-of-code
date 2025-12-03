import scala.collection.immutable.NumericRange
import scala.io.Source

object day02 {

  extension (s: String)
    def parse: Vector[NumericRange.Inclusive[Long]] = {
      s.split(',').toVector.map {
        case s"$a-$b" => a.toLong to b.toLong
      }
    }

  extension (l: Long)
    def countDigit: Int = {
      1+math.log10(l.doubleValue).intValue
    }
    def **(n: Int): Long = {
      math.pow(l.doubleValue,n.doubleValue).longValue
    }
    def isInvalid(i: Int): Boolean = {
      val part = l.toString.take(i)
      l.toString.equals(part*(l.countDigit/i))
    }

  extension (i: Int)
    def invalidPattern: Long = {
      10L ** i + 1L
    }

  def part1(): Long = {
    val line: String = Source.fromResource("day02/actual.txt").mkString
    val invalid = for {
      range <- line.parse
      digits <- range.head.countDigit/2 to range.last.countDigit/2
      lowest = range.head / digits.invalidPattern max 10 ** (digits-1)
      highest = range.last / digits.invalidPattern min 10 ** digits -1
      candidate <- lowest to highest if range.contains(candidate * digits.invalidPattern)
    } yield candidate * digits.invalidPattern
    invalid.sum
  }

  def part2(): Long = {
    val line: String = Source.fromResource("day02/actual.txt").mkString
    val invalid = for {
      range <- line.parse
      candidate <- range
      if (1 until candidate.countDigit).exists(digits => candidate.countDigit % digits == 0 && candidate.isInvalid(digits))
    } yield candidate
    print(invalid)
    invalid.sum
  }


  def main(args: Array[String]): Unit = {
    print(part2())
  }
}
