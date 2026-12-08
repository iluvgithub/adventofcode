package com.myway.adventofcode.adv2026

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day8Test extends AnyFunSuite with Matchers {
  val in = List(
    "Seed: abcde",
    "Password start: 60",
    "Password length: 8")


  test("parse") {
    Day8.parse(in) shouldBe Day8.Problem("abcde", 60,8)

  }
  test("year:26 day:8 case 1") {
     Day8.solve1(in)  shouldBe "dceacbed"
  }

  test("year:26 day:8 case 2") {
    // arrange
    // act
    val out = Day8.solve2(in)
    // assert
    out shouldBe ""
  }

}
