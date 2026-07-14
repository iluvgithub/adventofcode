package com.myway.cats.rosienadam.reporting

import cats.effect.{IO, Outcome, Ref}
import cats.implicits.catsSyntaxParallelTraverse1
import com.myway.cats.rosienadam.core.JobId
import com.myway.cats.rosienadam.scheduler.JobSchedulerState

trait JobReporting {

  def register(eventHandler: JobEventHandler): IO[Unit]

}
object JobReporting {

  def apply[A](
    schedulerState: Ref[IO, JobSchedulerState[A]],
    registeredHandlers: Ref[IO, JobReportingState]
  ): JobReporting =
    (eventHandler: JobEventHandler) => registeredHandlers.update(_.register(eventHandler))

}

case class JobReportingState(handlers: List[JobEventHandler]) {
  def register(evtHandler: JobEventHandler): JobReportingState =
    copy(handlers = evtHandler :: this.handlers)
}

trait JobEventHandler{

  def scheduled(id: JobId): IO[Unit]

  def running(id: JobId): IO[Unit]

  def completed[A] (id: JobId, outcome: Outcome[IO, Throwable, A]): IO[Unit]

}


trait Notifier {
  def notify(f: JobEventHandler => IO[Unit]): IO[Unit]
}

object Notifier {
  def async(state: Ref[IO, JobReportingState]): Notifier =
    f =>
      state.get
        .flatMap(_.handlers.parTraverse(f))
        .start
        .void
}
