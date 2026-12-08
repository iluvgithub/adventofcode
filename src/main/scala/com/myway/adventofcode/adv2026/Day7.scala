package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil
import com.myway.adventofcode.tools.parser.ParserErrorMonad
import com.myway.adventofcode.tools.parser.ParserErrorMonad.{
  char0,
  digits,
  orElse,
  string0,
  word,
  MON,
  ParserError,
  ParserErrorWrapper
}
import com.myway.adventofcode.tools.point.Point

object Day7 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day7.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(data: List[String]): String = solve(data, "SHOVEL")

  def solve(data: List[String], toFind: String): String = {

    val map: Map[String, Location] = parseAll(data).map(x => (x.id, x)).toMap
    val p                          = map(toFind).position(map)
    List(p.x, p.y).mkString(",")
  }
  def solve2(data: List[String]): String = {

    val toFind = "X"

    val l: List[String] = parseAll(data)
      .filter(_.isInstanceOf[Between])
      .map(_.asInstanceOf[Between])
      .flatMap(x => x.right :: x.left :: Nil)
    val map: Map[String, Location] = parseAll(data).map(x => (x.id, x)).toMap
    val p                          = map(toFind).position(map)
    List(p.x, p.y).mkString(",")
  }
  trait Location {
    val id: String
    def position(map: Map[String, Location]): Point
  }

  case class Absolute(override val id: String, x: Int, y: Int) extends Location {
    override def position(map: Map[String, Location]): Point = Point(x, y)
  }

  case class From(override val id: String, x: Int, y: Int, from: String) extends Location {
    override def position(map: Map[String, Location]): Point =
      f(map)(from).position(map).add(Point(x, y))
  }

  def f(map: Map[String, Location]): String => Location = s =>
    map.get(s) match {
      case Some(l) => l
      case None =>
        println(s"s=$s")
        Absolute("s", 0, 0)
    }
  case class Between(override val id: String, left: String, right: String) extends Location {
    override def position(map: Map[String, Location]): Point = {
      val l = f(map)(left).position(map)
      val r = f(map)(right).position(map)
      val p = l.add(r)
      Point(p.x / 2, p.y / 2)
    }
  }

  val parsing: ParserError[Location] = for {
    w    <- word
    _    <- string0(" is ")
    isAt <- orElse(string0("at ").map(_ => true), ParserErrorMonad.ERROR_PARSER_MON.unit(false))
    o <-
      if (isAt) parseAbsolute(w)
      else orElse(parseAFrom(w), parseBetween(w))
  } yield o

  def parseAbsolute(id: String): ParserError[Location] = for {
    x <- digits.map(_.toInt)
    _ <- char0(',')
    y <- digits.map(_.toInt)
  } yield Absolute(id, x, y)

  def parseSign: ParserError[Int] = for {
    d <- orElse(char0('+').map(_ => 1), char0('-').map(_ => -1))
  } yield d

  def parseAFrom(id: String): ParserError[Location] = for {
    dx <- parseSign
    x  <- digits.map(_.toInt)
    _  <- char0(',')
    dy <- parseSign
    y  <- digits.map(_.toInt)
    _  <- string0(" from ")
    w  <- word
  } yield From(id, dx * x, dy * y, w)

  def parseBetween(id: String): ParserError[Location] = for {
    _  <- string0("between ")
    w  <- word
    _  <- string0(" and ")
    w2 <- word
  } yield Between(id, w, w2)
  def parse(s: String): Location = parsing.parseSure(s)

  def parseAll(xs: List[String]): List[Location] = xs.map(parse)
}
