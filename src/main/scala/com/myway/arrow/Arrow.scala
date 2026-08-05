package com.myway.arrow

import cats.arrow.Category

// https://www.linkedin.com/pulse/arrow-scala-from-tuple-plumbing-composable-elegance-eli-golin-yjpef/
trait Arrow[F[_, _]] extends Category[F] {
  def lift[A, B](f: A => B): F[A, B]

  def first[A, B, C](fa: F[A, B]): F[(A, C), (B, C)]

  def second[A, B, C](fa: F[A, B]): F[(C, A), (C, B)]

  def split[A, B, C, D](f: F[A, B], g: F[C, D]): F[(A, C), (B, D)] // alias: ***

  def merge[A, B, C](f: F[A, B], g: F[A, C]): F[A, (B, C)] // alias: &&&
}

object Arrow {
  val functionArrow: Arrow[Function] = new Arrow[Function1] {
    override def lift[A, B](f: A => B): A => B = f

    override def first[A, B, C](fa: A => B): ((A, C)) => (B, C) = { case (a, c) =>
      (fa(a), c)
    }

    override def second[A, B, C](fa: A => B): ((C, A)) => (C, B) = { case (c, a) =>
      (c, fa(a))
    }

    override def split[A, B, C, D](f: A => B, g: C => D): ((A, C)) => (B, D) = { case (a, c) =>
      (f(a), g(c))
    }

    override def merge[A, B, C](f: A => B, g: A => C): A => (B, C) = a => (f(a), g(a))

    override def id[A]: A => A = a => a

    override def compose[A, B, C](f: B => C, g: A => B): A => C = g andThen f
  }

}
