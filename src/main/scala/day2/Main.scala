package day2

import cats.syntax.all.*
import cats.effect.*
import scala.io.Source
import scala.util.Using


object Hello extends IOApp.Simple:
  def parse(s: String): List[Char] = {
    s.toCharArray.toList
  }

  val x = "roygbv"

  def calculate(l: List[Char]): Int = {
    def step(cur: Char, next: Char): Int = {
      val a = x.indexOf(cur)
      val b = x.indexOf(next)
      if (b > a) b - a else b + (x.length - a)
    }
    
    (l.foldLeft(('r', 0)) { case((acc, count), cur) => (cur, count + step(acc, cur)) })._2
  }
  def run: IO[Unit] = {
    val input = Using.resource(Source.fromResource("input2.txt"))(_.mkString)
    IO.println(calculate(parse(input))) >> IO.pure(ExitCode(0))
  }
