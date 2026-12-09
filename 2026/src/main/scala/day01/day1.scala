package day01

import scala.util.{Try, Success, Failure, Using}
import scala.io.Source

def parseInput(lines: List[String]) = lines.map(_.toInt)

def preComputation(numbers: List[Int]): List[Int] = {
    return numbers.groupMapReduce(identity)(_ => 1)(_ + _).toList.sortBy(-_._2).map(_._1)
}

def evaluatorOne(numbers: List[Int]): Int = numbers.take(3).product
def evaluatorTwo(numbers: List[Int]): Int = numbers.takeRight(3).product

def readLinesFromFile(filePath: String): Try[List[String]] =
    Using(Source.fromResource(filePath))(_.getLines().toList)

def hello(): Unit = {
    readLinesFromFile("day01.txt") match {
        case Success(lines) => {
            val input = preComputation(parseInput(lines))
            println(s"Part One: ${evaluatorOne(input)}")
            println(s"Part Two: ${evaluatorTwo(input)}")
        }
        case Failure(exception) => {
            println(s"Error reading file: ${exception.getMessage}")
        }
    }
}