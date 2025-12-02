import scala.io.Source

object day01 {
  trait Action
  case class R(times: Int) extends Action
  case class L(times: Int) extends Action

  case class Position(sum: Int)

  extension (s: String)
    def toAction: Action = {
      s.charAt(0) match {
        case 'R' => R(s.drop(1).toInt)
        case 'L' => L(s.drop(1).toInt)
      }
    }

  extension (p: Position)
    def move(action: Action) = {
      val lambda = action match {
        case R(num) => num
        case L(num) => -num
      }
      Position(((p.sum+lambda)+100)%100)
    }

  def main(args: Array[String]): Unit = {
    val lines: Iterator[String] = Source.fromResource("day01/actual.txt").getLines()
    val result = lines.foldLeft(0,Position(50))((tuple,line) => {
      val newPos = tuple._2.move(line.toAction)
      newPos.sum == 0 match {
        case true => (tuple._1 + 1, newPos)
        case false => (tuple._1, newPos)
      }
    }
    )._1
    printf(result.toString)
  }
}