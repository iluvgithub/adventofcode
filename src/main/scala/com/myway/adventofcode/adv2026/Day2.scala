package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil

object Day2 {

  val circle: String = "roygbv"

  case class Position(p: Int) {
    def newOne(newPos: Int): Position =
      Position((p + newPos) % circle.length)
  }

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day2.txt")
    println(solve1(data.head))
    println(solve2(data.head))
  }

  def solve1(prog: String): String =
    prog.toCharArray.toList
      .foldLeft(0, Position(0)) { (acc, instruction) =>
        val score  = acc._1
        val newPos = computeShift(acc._2, instruction)
        (score + newPos, acc._2.newOne(newPos))
      }
      ._1
      .toString

  def computeShift(p: Position, instruction: Char): Int = {
    val pos       = p.p
    val newCircle = circle.drop(pos) ++ circle.take(pos)
    if (instruction.equals(newCircle.head)) circle.length
    else newCircle.zipWithIndex.find(_._1.equals(instruction)).get._2
  }

  def solve2(prog: String): String = {
    def replace(c: Char): String => String =
      s => {
        val idx = s.zipWithIndex.find(_._1.equals(c)).get._2
        val out = s.take(idx) ++ s.drop(idx + 1)
        out
      }

    val moves: List[Int] = List.unfold((prog, Position(0), 0))(t3 =>
      if (t3._1.isEmpty) None
      else {
        val chars           = t3._1.toList.sorted.distinct
        val mx: (Char, Int) = chars.map(c => (c, computeShift(t3._2, c))).maxBy(_._2)
        val score           = t3._3 + mx._2

        Some((score, (replace(mx._1)(t3._1), t3._2.newOne(mx._2), score)))
      }
    )
    moves.last.toString
  }

}
