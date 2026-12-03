package day1

import cats.syntax.all.*
import cats.effect.*
import scala.io.Source
import scala.util.Using


object Hello extends IOApp.Simple:
  def parse(s: String): List[Long] = {
    s.split("\n").map(_.toLong).toList
  }

  def calculate(l: List[Long]): Long = {
    val occurences = l.foldMap(n => Map(n -> 1))

    val List(a,b,c) = occurences.toList.sortBy((k,v) => -v).take(3).map(_._1)


    a * b * c

  }

  def calculatePartTwo(l: List[Long]): Long = {
    val occurences = l.foldMap(n => Map(n -> 1))

    val List(a,b,c) = occurences.toList.sortBy((k,v) => v).take(3).map(_._1)

    a * b * c

  }
  def run: IO[Unit] = {
    val input = Using.resource(Source.fromResource("input.txt"))(_.mkString)
    IO.println(calculatePartTwo(parse(input))) >> IO.pure(ExitCode(0))
  }
