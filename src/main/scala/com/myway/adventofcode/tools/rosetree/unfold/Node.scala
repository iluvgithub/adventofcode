package com.myway.adventofcode.tools.rosetree.unfold

final case class Node[A](a: A, children: () => List[Node[A]])

object Node {

  def unfold[S, A](g: S => (A, List[S]), s: S): Node[A] = {
    val (a, ss) = g(s)
    Node(a, () => ss.map(unfold(g, _)))
  }

  def apply[A](a: A, children: () => List[Node[A]]): Node[A] = new Node(a, children)

  import scala.collection.immutable.Queue

  def bfsAll[S, A](g: S => (A, List[S]), s: S): LazyList[A] =
    bfs(g, s, (a: A) => true)

  def bfs[S, A](g: S => (A, List[S]), s: S, p: A => Boolean): LazyList[A] =
    LazyList
      .unfold(Queue(unfold(g, s))) { queue =>
        queue.dequeueOption.map { case (node, rest) =>
          (node.a, rest.enqueueAll(node.children()))
        }
      }
      .filter(p)
}
