package com.myway.adventofcode.adv2026

import com.myway.adventofcode.tools.file.FileUtil
import com.myway.adventofcode.tools.rosetree.unfold.Node

object Day4 {

  val colors = "roygbv"

  def main(args: Array[String]): Unit = {
    val data: List[String] = FileUtil.readFile("adventofcode/2026/day4.txt")
    println(solve1(data))
    println(solve2(data))
  }

  def solve1(data: List[String]): String = "" + data
    .map(solve)
    .sum

  def solve(s: String): Int =
    Node
      .bfs[String, String](
        x =>
          (
            x,
            (for {
              c <- colors.toCharArray.toList
            } yield s"$x$c")
              .filter(candidate => canKeep(candidate, s))
          ),
        "",
        x => doMatch(x)(s)
      )
      .head
      .length

  def doMatch(candidate: String): String => Boolean =
    s =>
      candidate.nonEmpty && List
        .range(0, s.length)
        .forall(i => s(i) == '?' || s(i).equals(candidate(i % candidate.length)))

  def canKeep(candidate: String, s: String): Boolean = s.toCharArray
    .take(candidate.length)
    .zipWithIndex
    .filter(x => x._1 != '?')
    .map(_._2)
    .forall(i => s(i).equals(candidate(i)))

  def solve2(data: List[String]): String = "" + solveBis(data.mkString)

  def solveBis(s: String): Int =
    LazyList
      .range(1, s.length)
      .find { p =>
        val q  = s.length / p
        val r  = s.length % p
        val s0 = s + List.range(0, p - r).map(_ => '?').toString()
        val ls = List.range(0, q).map(j => s0.slice(j * p, j * p + p))
        compatible(ls)
      }
      .get

  def compatible(l: List[String]): Boolean = {
    val k = l.head.length
    List.range(0, k).forall(j => l.map(_(j)).filterNot(_.equals('?')).toSet.size <= 1)

  }

}
