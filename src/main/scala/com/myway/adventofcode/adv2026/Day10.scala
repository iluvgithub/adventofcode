package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.astar.{Astar, AstarGraph}
import com.myway.adventofcode.tools.file.FileUtil
import com.myway.adventofcode.tools.point.Point

object Day10 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day10.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(data: List[String]): String = solveIt(solve, data)

  def solveIt(solver: List[String] => Long, data: List[String]): String = {
    val datas = data.foldLeft[List[List[String]]](Nil :: Nil)((acc, x) =>
      if (x.isEmpty) Nil :: acc
      else {
        acc.head ++ List(x) :: acc.tail
      }
    )
    datas.reverse
      .map(solve)
      .foldLeft(1L)((acc, x) => acc * x)
      .toString
  }

  def solve(l: List[String]): Long = {
    val map: Map[Point, Char] = Point.parse(l)

    val init: List[Point] = map.toList.filter(_._2.equals('@')).map(_._1).sortBy(_.x)

    val target: List[Point] = map.toList.filter(_._2.equals('S')).map(_._1).sortBy(_.x)
    val okChars             = Set('.', 'S')
    val gr = new AstarGraph[Point] {
      override def next(node: Point): List[Point] =
        node.allFour.filter(p => okChars.contains(map.getOrElse(p, '0')))
    }
    val cost: Point => Point => Long = x => y => dist0(x, y)

    val inits: List[List[(Point, Point)]] =
      (init :: Nil)
        .map(_.zip(target))
        .sortBy(
          _.map { case (g, h) => dist0(g, h) }.sum
        )
        .take(1)

    def shortest(t2: (Point, Point)) =
      Some(Astar.find(gr, cost, t2._1, t2._2).size).filter(_ > 0).getOrElse(100000)
    def combo(zs: List[(Point, Point)]) = {
      val o: List[Int] = zs.map(shortest)
      o.sum
    }
    val o = inits.map(combo).min

    0L + o - init.size
  }

  def dist0(p: Point, q: Point): Long = Math.abs(p.x - q.x) + Math.abs(p.y - q.y) + 0L

  def solve2(data: List[String]): String =  solveIt(solveBis, data)

  def solveBis(l: List[String]): Long = {
    val map: Map[Point, Char] = Point.parse(l)
    val init: List[Point] = map.toList.filter(_._2.equals('@')).map(_._1).sortBy(_.x)
    val target: List[Point] = map.toList.filter(_._2.equals('S')).map(_._1).sortBy(_.x)

    val graph = new AstarGraph[List[Point]] {
      override def next(node: List[Point]): List[List[Point]] = ???
    }

    val okChars             = Set('.', 'S')
    val gr = new AstarGraph[Point] {
      override def next(node: Point): List[Point] =
        node.allFour.filter(p => okChars.contains(map.getOrElse(p, '0')))
    }
    val cost: Point => Point => Long = x => y => dist0(x, y)

    val inits: List[List[(Point, Point)]] =
      (init :: Nil)
        .map(_.zip(target))
        .sortBy(
          _.map { case (g, h) => dist0(g, h) }.sum
        )
        .take(1)

    def shortest(t2: (Point, Point)) =
      Some(Astar.find(gr, cost, t2._1, t2._2).size).filter(_ > 0).getOrElse(100000)
    def combo(zs: List[(Point, Point)]) = {
      val o: List[Int] = zs.map(shortest)
      o.sum
    }
    val o = inits.map(combo).min

    0L + o - init.size
  }
}
