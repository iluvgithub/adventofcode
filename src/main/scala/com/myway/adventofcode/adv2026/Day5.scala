package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil
import com.myway.adventofcode.tools.list.ListUtil
import com.myway.adventofcode.tools.parser.ParserErrorMonad.{digit, ParserError}

import scala.annotation.tailrec

object Day5 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day5.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(data: List[String]): String = solveOne(data.head).toString

  def solveOne(data: String): Long = {
    val ops: List[Op] = Day5.parse(data)
    val subs: List[List[Op]] = ListUtil
      .subseq(ops)
      .filter(_.size <= 3)
      .flatMap(l =>
        l.length match {
          case 0 => Nil
          case 1 => (l.head :: l.head :: l.head :: Nil) :: Nil
          case 2 => List(l.head :: l, l.last :: l.last :: l.head :: Nil)
          case 3 => l :: Nil
        }
      )
    subs
      .flatMap(ListUtil.permutations)
      .map(compute)
      .distinct
      .sum
  }

  def compute(ops: List[Op]): Long = ops.foldLeft(0L)((acc, op) => op.consume(acc))

  import com.myway.adventofcode.tools.parser.ParserErrorMonad.{
    char,
    many,
    orElse,
    string0,
    token,
    MON,
    ParserErrorWrapper
  }

  def parse(s: String): List[Op] = parser.parseSure(s)

  def parser: ParserError[List[Op]] = many(token(parserop))

  def parserop: ParserError[Op] = for {
    _ <- char('[')
    o <- parserop0
    _ <- char(']')
  } yield o

  def parserop0: ParserError[Op] =
    List(octParse, backParse, replParse, divParse, multParse, parserPressed)
      .reduce[ParserError[Op]]((u, v) => orElse(u, v))

  trait Op {
    def consume(l: Long): Long

    override def toString = ""
  }

  val parserPressed: ParserError[Op] = for {
    d <- digit
  } yield Pressed(d)

  case class Pressed(d: Int) extends Op {
    override def consume(l: Long): Long = l * 10 + d

    override def toString = s"[$d]"

  }

  val multParse: ParserError[Op] = for {
    _ <- char('*')
    d <- digit
  } yield Mult(d)

  case class Mult(d: Int) extends Op {
    override def consume(l: Long): Long = l * d

    override def toString = s"[*$d]"
  }

  val divParse: ParserError[Op] = for {
    _ <- char('/')
    d <- digit
  } yield Div(d)

  case class Div(d: Int) extends Op {
    override def consume(l: Long): Long = l / d

    override def toString = s"[/$d]"
  }

  val replParse: ParserError[Op] = for {
    l <- digit
    _ <- char('-')
    _ <- char('>')
    r <- digit
  } yield Repl(l, r)

  case class Repl(l: Int, r: Int) extends Op {
    override def consume(l0: Long): Long =
      l0.toString.replace(s"$l", s"$r").toLong

    override def toString = s"[$l->$r]"
  }

  val octParse: ParserError[Op] = for {
    _ <- string0("oct")
  } yield Oct

  object Oct extends Op {
    override def consume(l: Long): Long = l.toOctalString.toLong

    override def toString = s"oct"
  }

  val backParse: ParserError[Op] = for {
    _ <- string0("bksp")
  } yield Back

  object Back extends Op {
    override def consume(l: Long): Long = l / 10

    override def toString = s"bksp"
  }

  def solve2(data: List[String]): String = solveTwo(data.head).toString

  private def solveTwo(s: String): Long = {
    val ops: List[Op] = Day5.parse(s)
    val ls            = loop(ops, Set(0))
    ls.sum
  }

  @tailrec
  def loop(ops: List[Op], set: Set[Long]): Set[Long] = {
    val newSet = for {
      k      <- set
      op: Op <- ops.toSet
      out = op.consume(k)
      if out <= 9999
    } yield out
    if (newSet.size <= set.size) set else loop(ops, newSet)
  }

}
