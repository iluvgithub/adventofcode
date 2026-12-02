package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil

object Day2 {

  val circle: String = "roygbv"

  case class Position(p: Int)

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day2.txt")
    println(solve1(data.head))
    println(solve2(data))
  }

  def solve1(prog: String): String =
    prog.toCharArray.toList
      .foldLeft(0, Position(0)) { (acc, instruction) =>
        val score     = acc._1
        val pos       = acc._2.p
        val newCircle = circle.drop(pos) ++ circle.take(pos)
        val newPos =
          if (instruction.equals(newCircle.head)) circle.length
          else newCircle.zipWithIndex.find(_._1.equals(instruction)).get._2
        (score + newPos, Position((pos + newPos) % circle.length))
      }
      ._1
      .toString

  def solve2(data: List[String]): String = ""

}
