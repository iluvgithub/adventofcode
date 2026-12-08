package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.astar.Graph
import com.myway.adventofcode.tools.file.FileUtil
import com.myway.adventofcode.tools.parser.ParserErrorMonad.{
  char0,
  digits,
  many,
  tokenOf,
  MON,
  ParserError,
  ParserErrorWrapper
}

object Day6 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day6.txt")
    println(solve1(data)) // 1036 too high
    println(solve2(data))
  }

  case class AGraph(map1: Map[Int, Set[Int]], map2: Map[Int, Set[Int]]) extends Graph[Int] {
    override def next(nd: Int): List[Int] =
      (map1.getOrElse(nd, Set()) ++ map2.getOrElse(nd, Set())).toList

    def score(nd: Int): Int = loop(Set(nd), 0)

    def loop(set: Set[Int], count: Int): Int = {
      val newset = set.flatMap(x => x :: next(x))
      if (newset.size.equals(set.size)) count else loop(newset, count + 1)
    }

  }

  def solve1(data: List[String]): String = {
    val edges = data.flatMap(parse)
    val map1  = toMap(edges)
    val map2  = toMap(edges.map { case (x, y) => (y, x) })
    val gr    = AGraph(map1, map2)
    val nodes = edges.flatMap(x => x._1 :: x._2 :: Nil).distinct

    val best = nodes.map(x => (x, gr.score(x))).minBy(_._2)._1
    "" + best
  }

  def toMap(edges: List[(Int, Int)]): Map[Int, Set[Int]] = edges
    .map { case (u, v) => (v, u) }
    .groupBy(_._1)
    .map { case (x, y) => (x, y.map(_._2).toSet) }
    .toMap

  def solve2(data: List[String]): String = ""

  type Edge = (Int, Int)

  def parse(s: String): List[Edge] = parser.parseSure(s)

  def parser: ParserError[List[Edge]] = for {
    n  <- digits
    _  <- char0('-')
    ms <- many(tokenOf(',', digits))
  } yield ms.map(m => (Math.min(n, m).toInt, Math.max(m, n).toInt))
}
