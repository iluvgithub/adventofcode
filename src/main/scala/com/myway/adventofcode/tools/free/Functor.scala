package com.myway.adventofcode.tools.free

trait Functor[F[_]] {

  def map[A, B](fa: F[A])(f: A => B): F[B]

}

trait Monad[F[_]] extends Functor[F] {

  def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B]

  def unit[A](a: A): F[A]

}
