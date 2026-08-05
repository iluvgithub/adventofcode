package com.myway.adventofcode.tools.free

import com.myway.adventofcode.tools.free.StateSyntax.{
  evalS,
  getState,
  pureState,
  setState,
  FreeState
}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class StateSyntaxTest extends AnyFunSuite with Matchers {

  test("state ") {
    // arrange
    val n = 50000
    val lst: List[(Int, Unit)] =
      StateSyntax.zipIndex(List.range(0, n).map(_ => ()))
    // act
    val out = lst.map(_._1).sum
    // assert
    out shouldBe 1L * n * (n - 1) / 2
  }
}
