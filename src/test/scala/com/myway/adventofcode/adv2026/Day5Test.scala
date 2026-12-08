package com.myway.adventofcode.adv2026

import com.myway.adventofcode.adv2026.Day5._
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class Day5Test extends AnyFunSuite with Matchers {

  val in = List("[9] [*9] [/2] [1->9] [oct] [bksp]")

  test("parse0") {
    import com.myway.adventofcode.tools.parser.ParserErrorMonad.{
      MON,
      ParserErrorWrapper,
      char,
      many,
      orElse,
      string0,
      token
    }
    Day5.octParse.parseSure("oct") shouldBe Day5.Oct
    Day5.parserop0.parseSure("oct") shouldBe Day5.Oct
    Day5.parserop0.parseSure("bksp") shouldBe Day5.Back

  }

  test("parse1") {
    Day5.parse("[9]") shouldBe List(Pressed(9))
    Day5.parse(in.head) shouldBe List(Pressed(9), Mult(9), Div(2), Repl(1, 9), Oct, Back)
  }

  test("year:26 day:5 case 1") {
    // arrange
    // act
    val out = Day5.solve1(in)
    // assert
    out shouldBe "4268"
  }

  test("year:26 day:5 case 2") {
    // arrange
    // act
    val out = Day5.solve2(in)
    // assert
    out shouldBe "35332647"
  }

}
