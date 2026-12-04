package com.myway.adventofcode.adv2026

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day3Test extends AnyFunSuite with Matchers {

  val in0 = List(
    "#.#.#",
    ".....",
    "#.#.#",
    ".....",
    "#.#.#")
  val in1 = List(
    "#####",
    "#####",
    "#####",
    "#####",
    "#####")
  val in = List(
    "#...#..",
    ".......",
    "..#...#",
    ".......",
    "#...#..",
    ".......",
    "..#...#")

  test("year:26 day:3 case 1") {
    Day3.solve1(in0) shouldBe "5"
    Day3.solve1(in1) shouldBe "30"
    Day3.solve1(in) shouldBe "2"
  }
  val l = List(
    ".#...",
    "....#",
    ".....",
    "#....",
    "...#.")

  test("year:26 day:3 case 2") {
    Day3.solve2(l) shouldBe "1"
  }

  test("year:26 day:3 case 2 not ok") {
    Day3.solve2(l2) shouldBe "6"
    Day3.solve2(l3) shouldBe "6"
    Day3.solve2(l196) shouldBe "196"
  }

  val l2 =  List(
    "#..#..#",
    ".......",
    ".......",
    "#..#..#",
    ".......",
    ".......",
    "#..#..#")

  val l3 =   List(
    "..#....",
    "....#..",
    ".#....#",
    "...#...",
    "#....#.",
    "..#....",
    "....#..")

  val l196   = List(
    "#######",
    "#######",
    "#######",
    "#######",
    "#######",
    "#######",
    "#######")
}
