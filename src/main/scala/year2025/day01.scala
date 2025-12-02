import scala.io.Source
import scala.math.abs

object day01 {
  trait Action
  case class R(times: Int) extends Action
  case class L(times: Int) extends Action

  case class Position(sum: Int)

  case class PositionTick(sum: Int, tick: Int)

  extension (s: String)
    def toAction: Action = {
      s.charAt(0) match {
        case 'R' => R(s.drop(1).toInt)
        case 'L' => L(s.drop(1).toInt)
      }
    }

  extension (p: Position)
    private def move(action: Action) = {
      val lambda = action match {
        case R(num) => num
        case L(num) => -num
      }
      Position(((p.sum+lambda)+100)%100)
    }

  extension (p: PositionTick)
    private def move(action: Action) = {
      val lambda = action match {
        case R(num) => num
        case L(num) => -num
      }
      val tick = (p.sum+lambda)
      val remainder = ((p.sum+lambda)%100+100)%100
      PositionTick(remainder, if (tick <= 0 && p.sum != 0) abs(tick/100) + 1 else abs (tick/100))
    }

  def part1(): Unit = {
    val lines: Iterator[String] = Source.fromResource("day01/test.txt").getLines()
    val result = lines.foldLeft(0, Position(50))((tuple, line) => {
      val newPos = tuple._2.move(line.toAction)
      newPos.sum == 0 match {
        case true => (tuple._1 + 1, newPos)
        case false => (tuple._1, newPos)
      }
    }
    )._1
    printf(result.toString)
  }

  def part2(): Unit = {
    val lines: Iterator[String] = Source.fromResource("day01/actual.txt").getLines()
    val result = lines.foldLeft(0, PositionTick(50,0))((tuple, line) => {
      val newPosTick = tuple._2.move(line.toAction)
      print(newPosTick)
      (tuple._1+newPosTick.tick,PositionTick(newPosTick.sum,0))
    }
    )._1
    printf(result.toString)
  }

  def main(args: Array[String]): Unit = {
    part2()
  }
}