package com.myway.adventofcode.adv2026

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day4Test extends AnyFunSuite with Matchers {
  val in = List(
    "rgbrgbrgbr",
    "?rv",
    "o??v???y",
    "??bg?v??",
    "??b?????",
    "???")


  test("solve") {
    Day4.doMatch("ovyvo")("o??v???y") shouldBe true
    Day4.doMatch("ovvo")("o??v???y") shouldBe false
  }

  test("canKeep") {
    Day4.canKeep("x", "??????") shouldBe true
    Day4.canKeep("ovyvo", "o??v???y") shouldBe true
    Day4.canKeep("ovyro", "o??v???y") shouldBe false
    Day4.canKeep("ovyvo", "o??v???yvo") shouldBe true
    Day4.canKeep("ovyro", "o??v???yvo") shouldBe false
    Day4.canKeep("ovyvo", "o??v???yvoo??v???yvo") shouldBe true
    Day4.canKeep("ovyro", "o??v???yvoo??v???yvo") shouldBe false
  }

  test("year:26 day:4 case 1") {
    Day4.solve1(in(0) :: Nil) shouldBe "3"

    Day4.solve1(in) shouldBe "16"
  }
  val in2 = List(
    "rro??",
    "?g",
    "?g???",
    "??r?????",
    "??g?",
    "??",
    "yy?v?o",
    "???v",
    "b?g??",
    "?y??v?or",
    "????r?o",
    "??",
    "?????",
    "?r??v?r")


  test("canKeep 0") {
    Day4.canKeep("rrovbrgogryybvro", in2.mkString) shouldBe true
  }

  test("year:26 day:4 case 2") {
    Day4.solve2(in2) shouldBe "16"
  }

}
