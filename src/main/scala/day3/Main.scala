package day3

import cats.syntax.all.*
import cats.effect.*
import scala.io.Source
import scala.util.Using


object Hello extends IOApp.Simple:
  def parse(s: String): List[List[Char]] = {
    s.split("\n").map(_.toCharArray.toList).toList
  }


  def calculate(l: List[List[Char]]): Int = {
    def step(x: Int, y: Int, row: List[Char]): Int = {
      if (row(x) == '#') {
        var count = 0
        ((x + 1) until row.length).foreach { x2 => 
          if (row(x2) == '#') {
            val dx = x2 - x
            val y2 = y + dx
            if (y2 < l.length && l(y2)(x) == '#' && l(y2)(x2) == '#') {
              count = count + 1
            }
          }
        }
        count
      } else 0
    }
    var count = 0
    (0 until l.length).foreach { y => 
      val row = l(y)
      (0 until row.length).foreach { x =>
        count = count + step(x, y, row)
      }
    }
    count
  }
  def run: IO[Unit] = {
    val input = Using.resource(Source.fromResource("input3.txt"))(_.mkString)
    IO.println(calculate(parse(input))) >> IO.pure(ExitCode(0))
  }
