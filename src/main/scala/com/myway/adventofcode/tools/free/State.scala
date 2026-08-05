package com.myway.adventofcode.tools.free

import scala.annotation.tailrec

sealed trait StateF[S, A]

case class Get[S, A](f: S => A) extends StateF[S, A]

case class Put[S, A](s: S, a: A) extends StateF[S, A]

object StateSyntax {

  implicit def statefFun[S]: Functor[({ type l[x] = StateF[S, x] })#l] =
    new Functor[({ type l[x] = StateF[S, x] })#l] {
      def map[A, B](m: StateF[S, A])(f: A => B): StateF[S, B] =
        m match {
          case Get(g)    => Get((s: S) => f(g(s)))
          case Put(s, a) => Put(s, f(a))
        }
    }

  type FreeState[S, A] = Free[({ type l[x] = StateF[S, x] })#l, A]

  def pureState[S, A](a: A): FreeState[S, A] = Done(a)

  def getState[S]: FreeState[S, S] = More(Get(s => Done(s)))

  def setState[S](s: S): FreeState[S, Unit] = More(Put(s, Done(())))

  @tailrec
  def evalS[S, A](s: S, t: FreeState[S, A]): A =
    t.resume match {
      case Left(Get(f))    => evalS(s, f(s))
      case Left(Put(n, a)) => evalS(n, a)
      case Right(a)        => a
    }

  implicit class StateWrapper[S, A](t: FreeState[S, A]) {
    def map[B](f: A => B): FreeState[S, B] = flatMap(f andThen pureState)

    def flatMap[B](g: A => FreeState[S, B]): FreeState[S, B] = t.flatMap(g)
  }

  def zipIndex[A](as: List[A]): List[(Int, A)] =
    evalS(
      0,
      as.foldLeft(pureState[Int, List[(Int, A)]](List())) { (acc, a) =>
        for {
          xs <- acc
          n  <- getState
          _  <- setState(n + 1)
        } yield (n, a) :: xs
      }
    ).reverse
}
