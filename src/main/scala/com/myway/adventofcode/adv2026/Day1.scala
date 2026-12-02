package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil

object Day1 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day1.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(data: List[String]): String = solveOne(data.map(_.toInt)).toString

  def solveOne(data: List[Int]): Long = solve(data, _.reverse)

  def solve(data: List[Int], rev: List[Int] => List[Int]): Long = {
    val list = data.groupBy(identity).map { case (k, l) => (k, l.size) }.toList
    val l    = rev(list.sortBy(_._2).map(_._1))

    l(0) * l(1) * l(2)
  }

  def solve2(data: List[String]): String = solveTwo(data.map(_.toInt)).toString

  def solveTwo(data: List[Int]): Long = solve(data, identity)

}
