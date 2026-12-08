package com.myway.adventofcode.adv2026

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day6Test extends AnyFunSuite with Matchers {
  val in = List(
    "7-8",
    "6-9,8",
    "1-4,6",
    "5-7,6,2",
    "9-2,4",
    "3-1",
    "8-3")

  test("parse") {
    Day6.parse("4-3,5") shouldBe List((3, 4), (4, 5))
    Day6.parse("5-7,6,2") shouldBe List((5, 7), (5, 6), (2, 5))
  }
  test("year:26 day:6 case 1") {
    // arrange
    // act
    val out = Day6.solve1(in)
    // assert
    out shouldBe "6"
  }

  test("year:26 day:6 case 2") {
    // arrange
    // act
    val out = Day6.solve2(in)
    // assert
    out shouldBe ""
  }

}
