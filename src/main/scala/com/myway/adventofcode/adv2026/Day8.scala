package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil

object Day8 {

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day8.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(in: List[String]): String = {
    val pb = parse(in)
    val s = List
      .unfold((0, pb.word)) { case (i, acc) =>
        if (acc.length > pb.len + pb.start) None
        else {
          val newS = acc + acc.slice(i, i + i + 1).reverse
          Some((newS, (i + 1, newS)))
        }
      }
      .last
    s.substring(pb.start - 1, pb.len + pb.start - 1)
  }

  def solve2(data: List[String]): String = ""

  case class Problem(word: String, start: Int, len: Int)
  def parse(in: List[String]): Problem = {
    val w = in.head.replace("Seed: ", "")
    val a = in(1).replace("Password start: ", "")
    val b = in(2).replace("Password length: ", "")
    Problem(w, a.toInt, b.toInt)
  }
}
