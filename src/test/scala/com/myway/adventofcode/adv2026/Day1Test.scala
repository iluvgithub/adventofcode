package com.myway.adventofcode.adv2026

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day1Test extends AnyFunSuite with Matchers {
  val in = List(
    "57",
    "57",
    "55",
    "57",
    "76",
    "78",
    "57",
    "45",
    "43",
    "78",
    "43",
    "76",
    "43",
    "78",
    "57",
    "45",
    "57",
    "76",
    "43",
    "43",
    "76"
  )

  test("year:26 day:1 case 1") {
    // arrange
    // act
    val out: String = Day1.solve1(in)
    // assert
    out shouldBe "186276"
  }

  test("year:26 day:1 case 2") {
    // arrange
    // act
    val out = Day1.solve2(in)
    // assert
    out shouldBe "193050"
  }

}
