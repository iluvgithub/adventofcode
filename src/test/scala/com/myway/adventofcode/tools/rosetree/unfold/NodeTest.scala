package com.myway.adventofcode.tools.rosetree.unfold

import com.myway.adventofcode.tools.rosetree.unfold.Node._
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.atomic.AtomicInteger

class NodeTest extends AnyFunSuite with Matchers {

  // ---- fixtures ----

  // infinite binary tree: BFS order is 1, 2, 3, 4, 5, ...
  private val infiniteBinary: Int => (Int, List[Int]) =
    n => (n, List(2 * n, 2 * n + 1))

  // wraps a generator and counts how many times it is called
  private def counting[S, A](g: S => (A, List[S])): (S => (A, List[S]), AtomicInteger) = {
    val calls = new AtomicInteger(0)
    val counted: S => (A, List[S]) = s => {
      calls.incrementAndGet(); g(s)
    }
    (counted, calls)
  }

  test("is breadth-first, not depth-first") {
    val tree = Map(1 -> List(2, 3), 2 -> List(4), 3 -> List(5)).withDefaultValue(List.empty[Int])
    // DFS would give 1, 2, 4, 3, 5
    bfs[Int, Int](n => (n, tree(n)), 1, _ => true).toList shouldBe List(1, 2, 3, 4, 5)
  }

  test("a single-node tree yields the root if it matches, else nothing") {
    val leaf: Int => (Int, List[Int]) = n => (n, Nil)
    bfs[Int, Int](leaf, 42, _ => true).toList shouldBe List(42)
    bfs[Int, Int](leaf, 42, _ => false).toList shouldBe Nil
  }

  test("the predicate applies to values A, which may differ from states S") {
    val g: Int => (String, List[Int]) =
      n => (s"n$n", if (n < 4) List(2 * n, 2 * n + 1) else Nil)
    bfs[Int, String](g, 1, _.last >= '5').toList shouldBe List("n5", "n6", "n7")
    bfs[Int, String](g, 1, _ == "n5").toList shouldBe List("n5")
  }

  // ---- laziness ----

  test("works on an infinite tree when only a prefix is consumed") {
    bfs[Int, Int](infiniteBinary, 1, _ % 2 == 0).take(5).toList shouldBe List(2, 4, 6, 8, 10)
  }

  test("does not expand the tree when constructed") {
    val (g, calls) = counting(infiniteBinary)
    bfs[Int, Int](g, 1, _ => true)
    // only the root, plus at most its first expansion
    calls.get should be <= 3
  }

  test("expands only as many nodes as the consumed prefix needs") {
    val k          = 5
    val (g, calls) = counting(infiniteBinary)
    bfs[Int, Int](g, 1, _ => true).take(k).toList shouldBe (1 to k).toList
    // root + 2 child states per dequeued node, with at most k + 1 dequeues
    calls.get should be <= (2 * (k + 1) + 1)
  }

  test("evaluates the predicate lazily, stopping at the first match") {
    val pCalls = new AtomicInteger(0)
    val lz = bfs[Int, Int](
      infiniteBinary,
      1,
      n => {
        pCalls.incrementAndGet(); n % 2 == 0
      }
    )
    lz.head shouldBe 2
    pCalls.get shouldBe 2 // tested 1 (no) and 2 (yes), nothing more
  }

  test("is memoized: traversing the result twice does not call g again") {
    val (g, calls) = counting(infiniteBinary)
    val lz         = bfs[Int, Int](g, 1, _ => true)
    val first      = lz.take(10).toList
    val afterFirst = calls.get
    lz.take(10).toList shouldBe first
    calls.get shouldBe afterFirst
  }

  // ---- stack safety ----

  test("is stack safe on a very deep tree (degenerate chain)") {
    val n = 1000000
    bfs[Int, Int](
      i => (i, if (i < n - 1) List(i + 1) else Nil),
      0,
      _ == n - 1
    ).toList shouldBe List(n - 1)
  }

  test("is stack safe on a very wide tree (one root, many children)") {
    val n   = 100000
    val all = bfs[Int, Int](i => (i, if (i == 0) (1 to n).toList else Nil), 0, _ => true)
    all.size shouldBe n + 1
    all.head shouldBe 0
  }

  // ---- lazy Node / unfold ----

  test("unfold calls g only for the root until children are requested") {
    val (g, calls) = counting(infiniteBinary)
    val root       = unfold[Int, Int](g, 1)
    calls.get shouldBe 1
    root.children().map(_.a) shouldBe List(2, 3)
    calls.get shouldBe 3
  }

  test("unfold can describe an infinite tree and be explored to a bounded depth") {
    val root = unfold[Int, Int](n => (n, List(n + 1)), 0)
    root.children().head.children().head.a shouldBe 2
  }
}
