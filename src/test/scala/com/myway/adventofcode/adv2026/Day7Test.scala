package com.myway.adventofcode.adv2026

import com.myway.adventofcode.adv2026.Day7.{Absolute, Between, From}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day7Test extends AnyFunSuite with Matchers {
  val in = List(
    "A is at 10606,13707",
    "B is +17,-161 from A",
    "C is -91,+60 from D",
    "E is at 10379,13888",
    "G is +0,-0 from H",
    "SHOVEL is between F and C",
    "F is at 9960,13817",
    "D is between E and B"
  )

  test("parsing1") {
    Day7.parse(in(0)) shouldBe Absolute("A", 10606, 13707)
    Day7.parse(in(1)) shouldBe From("B", 17, -161, "A")
    Day7.parse(in.last) shouldBe Between("D", "E", "B")
  }
  test("year:26 day:7 case 1") {
    Day7.solve1(in) shouldBe "10185,13797"
  }

  test("year:26 day:7 case 2") {
    // arrange
    // act
    // val out = Day7.solve2(in)
    // assert
    //  out shouldBe ""
  }

}
