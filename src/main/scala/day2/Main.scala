package day2

import cats.syntax.all.*
import cats.effect.*
import scala.io.Source
import scala.util.Using
import cats.data.NonEmptyList
import cats.kernel.Order


object Hello extends IOApp.Simple:
  def parse(s: String): List[Char] = {
    s.toCharArray.toList
  }

  val x = "roygbv"

  def calculate(l: List[Char]): Int = {
    (l.foldLeft(('r', 0)) { case((acc, count), cur) => (cur, count + distance(acc, cur)) })._2
  }


  def distance(cur: Char, next: Char): Int = {
    val a = x.indexOf(cur)
    val b = x.indexOf(next)
    if (b > a) b - a else b + (x.length - a)
  }

  def calculate2(l: List[Char]): Int = {
    val nel = NonEmptyList.fromList(l).get
    val occurences = nel.groupByNem(identity).map(_.length)

    val ordering = new Order[(Char, Int)] {
      def compare(a: (Char, Int), b: (Char, Int)): Int =
        x.indexOf(a._1).compare(x.indexOf(b._1))
    }
    val NonEmptyList(head, tail) = occurences.toNel.sorted(ordering)

    val (_, count, sequence) = tail.reverse.foldLeft(('r', (head._2) * 6, "r" * head._2)){ case ((lastLetter, count, str), (letter, letterCount)) => 
      (letter, count + (letterCount - 1) * 6 + distance(lastLetter, letter), str + letter.toString * letterCount)
    }

    println(sequence)
    count
  }
  def run: IO[Unit] = {
    val input = Using.resource(Source.fromResource("input2.txt"))(_.mkString)
    IO.println(calculate2(parse(input))) >> IO.pure(ExitCode(0))
  }
