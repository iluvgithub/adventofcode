package com.myway.adventofcode.tools.free

import cats.arrow.FunctionK

import scala.annotation.tailrec

// Free<X> = X + F<Free<X>>
sealed trait Free[F[_], A] {

  final def resume(implicit F: Functor[F]): Either[F[Free[F, A]], A] = this match {
    case d: Done[F, A] => Right(d.a)
    case m: More[F, A] => Left(m.k)
    case fm: FlatMap[F, _, A] =>
      fm.a match {
        case d0: Done[F, _]        => fm.k(d0.a).resume
        case m0: More[F, _]        => Left(F.map(m0.k)(_ flatMap fm.k))
        case fm0: FlatMap[F, _, _] => fm0.a.flatMap(x => fm0.k(x).flatMap(fm.k)).resume
      }
  }

  def flatMap[B](g: A => Free[F, B]): Free[F, B] = FlatMap(this, g)

  def map[B](f: A => B): Free[F, B] = flatMap(f.andThen(Done[F, B]))

  def foldMap[M[_]](nt: FunctionK[F, M])(implicit M: Monad[M]): M[A] = this match {
    case Done(a)         => implicitly[Monad[M]].unit(a)
    case More(fa)        => ??? // nt(fa)
    case FlatMap(sub, k) => implicitly[Monad[M]].flatMap(sub.foldMap(nt))(a => k(a).foldMap(nt))
  }

}

case class Done[F[_], A](a: A) extends Free[F, A]

case class More[F[_], A](k: F[Free[F, A]]) extends Free[F, A]

private case class FlatMap[F[_], A, B](
  a: Free[F, A],
  k: A => Free[F, B]
) extends Free[F, B]

object Free {

  type Trampoline[A] = Free[Function0, A]

  implicit val FUN: Functor[Function0] = new Functor[Function0]() {

    override def map[A, B](fa: () => A)(f: A => B): () => B =
      () => f(fa())
  }

  @tailrec
  def solve[A](tr: Trampoline[A]): A = tr.resume match {
    case Left(f0) => solve(f0.apply())
    case Right(a) => a
  }

  implicit class Bouncer[A](tr: Trampoline[A]) {
    def run: A = solve(tr)

  }

  def done[A](a: A): Trampoline[A] = Done[Function0, A](a)

  def more[A](k: () => Trampoline[A]): Trampoline[A] = More[Function0, A](k)

  type Pair[A]    = (A, A)
  type BinTree[A] = Free[Pair, A]

  type Tree[A] = Free[List, A]

  type FreeList[A] = Free[({ type λ[+α] = (A, α) })#λ, Unit]

}
