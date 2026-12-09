package day02

import scala.util.{Try, Success, Failure, Using}
import scala.io.Source

def parseInput(line: String) = 6 +: line.collect {
    case 'r' => 6 // Sneaky trick. Make this 6 so that the distance from `r` to itself is zero.
    case 'o' => 1
    case 'y' => 2
    case 'g' => 3
    case 'b' => 4
    case 'v' => 5
}

def evaluatorOne(input: IndexedSeq[Int]): Int = {
    return (input.init zip input.tail).map { (from, to) => to - from }
        .map(it => if it <= 0 then 6 + it else it).sum
}

def evaluatorTwo(input: IndexedSeq[Int]): Int = {
    val furthest = input.map(6 - _).max
    return 6 * (input.size - 1) - furthest
}

def readLinesFromFile(filePath: String): Try[List[String]] =
    Using(Source.fromResource(filePath))(_.getLines().toList)

def hello(): Unit = {
    readLinesFromFile("day02.txt") match {
        case Success(lines) => {
            val input = parseInput(lines.head)
            println(s"Part One: ${evaluatorOne(input)}")
            println(s"Part Two: ${evaluatorTwo(input)}")
        }
        case Failure(exception) => {
            println(s"Error reading file: ${exception.getMessage}")
        }
    }
}