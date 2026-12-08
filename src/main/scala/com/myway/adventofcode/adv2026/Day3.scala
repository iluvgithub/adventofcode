package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil
import com.myway.adventofcode.tools.point.Point

object Day3 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day3.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(data: List[String]): String = {
    val map: Map[Point, Char] = Point.parse(data)
    val MX                    = map.keySet.map(_.x).max + 1
    val MY                    = map.keySet.map(_.y).max + 1
    val EDGE                  = Math.min(MX, MY)
    val count = for {
      x <- List.range(0, MX)
      y <- List.range(0, MY)
      p1 = Point(x, y)
      if map.getOrElse(p1, ' ').equals('#')
      e <- List.range(1, EDGE - Math.max(x, y))
      p2 = Point(x + e, y)
      if map.getOrElse(p2, ' ').equals('#')
      p3 = Point(x, y + e)
      if map.getOrElse(p3, ' ').equals('#')
      p4 = Point(x + e, y + e)
      if map.getOrElse(p4, ' ').equals('#')
    } yield 1

    "" + count.sum
  }

  def solve2(data: List[String]): String = {
    val map: Map[Point, Char] = Point.parse(data)
    val MX                    = map.keySet.map(_.x).max + 1
    val MY                    = map.keySet.map(_.y).max + 1
    val EDGE                  = Math.min(MX, MY)
    val count = for {
      x <- List.range(0, MX)
      y <- List.range(0, MY)
      p1 = Point(x, y)
      c  = map.getOrElse(p1, ' ')
      if c.equals('#')
      e <- List.range(1, EDGE + 1)
      v <- possibleVectors(e)
      b = possible(p1, v, map)
      //  _ <- if (b) List(println(s"p1=$p1 $e, $v")) else Nil
      if b
    } yield 1
    "" + count.sum
  }

  def possibleVectors(e: Int): List[Point] = List.range(0, e).map(i => Point(e - i, i))

  def possible(p1: Point, v: Point, map: Map[Point, Char]): Boolean = {
    val v2 = Point(v.x, v.y)
    val p2 = p1.add(v2)
    val v3 = Point(-v.y, v.x)
    val p3 = p2.add(v3)
    val v4 = Point(-v.x, -v.y)
    val p4 = p3.add(v4)

    map.getOrElse(p2, ' ').equals('#') && map.getOrElse(p3, ' ').equals('#') && map
      .getOrElse(p4, ' ')
      .equals('#')
  }

}
