package com.myway.adventofcode.adv2026

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day2Test extends AnyFunSuite with Matchers {

  val in = List("obbvb")

  test("year:26 day:2 case 1") {
    // arrange
    // act
    val out = Day2.solve1(in.head)
    // assert
    out shouldBe "16"

    Day2.solve1("roygbv") shouldBe "11"
    Day2.solve1("vbgyor") shouldBe "30"
    Day2.solve1("vvvvvv") shouldBe "35"
  }

  test("year:26 day:2 case 2") {
    // arrange
    // act
    val out = Day2.solve2( "rybryb")
    // assert
    out shouldBe "32"
    Day2.solve2( "vrvbvg") shouldBe "33"
    Day2.solve2( "groovyyoyo") shouldBe "55"
    Day2.solve2( "roygbvroygbvroygbv") shouldBe "103"
  }

}
