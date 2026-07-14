package com.myway.cats.rosienadam.core

import cats.effect.{IO, Outcome}

sealed trait JobStatus

object JobStatus {
  def fromCompleted[A](exitCase: Outcome[IO, Throwable, A]): JobStatus =
    exitCase match {
      case Outcome.Succeeded(a) => Success(a)
      case Outcome.Canceled()   => Canceled
      case Outcome.Errored(t)   => Error(t)
    }

  case object Scheduled          extends JobStatus
  case object Running            extends JobStatus
  case class Success[A](a: A)    extends JobStatus
  case class Error(t: Throwable) extends JobStatus
  case object Canceled           extends JobStatus

}
