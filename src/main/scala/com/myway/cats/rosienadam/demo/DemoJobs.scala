package com.myway.cats.rosienadam.demo

import cats.effect._
import cats.syntax.all._
import com.myway.cats.rosienadam.core.{BinaryStateMachine, JobId}
import com.myway.cats.rosienadam.reactor.Reactor
import com.myway.cats.rosienadam.reporting.{JobEventHandler, JobReporting, JobReportingState, Notifier}
import com.myway.cats.rosienadam.scheduler.{JobScheduler, JobSchedulerState}

import scala.concurrent.duration.DurationInt

case class InterfaceWrapper[A](
                                scheduler: JobScheduler[A],
                                machine: BinaryStateMachine,
                                reactor: Reactor[A],
                                reporting: JobReporting,
                                notifier: Notifier
                              )

// https://github.com/inner-product/essential-effects-code
object DemoJobs extends IOApp {

  def prepare[A](
                  maxRunning: Int,
                  onStart: JobId => IO[Unit],
                  onComplete: (JobId, Outcome[IO, Throwable, A]) => IO[Either[String, A]],
                  refCount: Ref[IO, Int]
                ): IO[ResourceIO[(JobScheduler[A], JobReporting)]] =
    for {
      wrapper <- prepareObjects[A](maxRunning)
      loop = Reactor.loop(wrapper.reactor, wrapper.machine)(
        j => onStart(j) >> wrapper.notifier.notify(_.running(j)),
        onCompleteWakeUpAndIncreaseCount(onComplete, wrapper.machine, wrapper.notifier, refCount)
      )
    } yield loop.background.as(wrapper.scheduler -> wrapper.reporting)


  def prepareObjects[A](maxRunning: Int): IO[InterfaceWrapper[A]] = {
    val reportState: JobReportingState = JobReportingState(Nil)
    val ioRefReportState: IO[Ref[IO, JobReportingState]] = Ref[IO].of(reportState)
    import com.myway.cats.rosienadam.scheduler.JobScheduler.JobSchedulerMemoryState
    val jobSchedulerState: JobSchedulerState[A] = JobSchedulerMemoryState[A](maxRunning)
    val ioRef: IO[Ref[IO, JobSchedulerState[A]]] = Ref[IO].of(jobSchedulerState)
    for {
      reportingStateRef <- ioRefReportState
      schedulerStateRef <- ioRef
      machine <- BinaryStateMachine.asleep
      reactor = Reactor.fromStateRef[A](schedulerStateRef)
      reporting = JobReporting(schedulerStateRef, reportingStateRef)
      notifier = Notifier.async(reportingStateRef)
      scheduler = JobScheduler.makeScheduler[A](
        schedulerStateRef,
        jobId => machine.wakeUp >> notifier.notify(_.scheduled(jobId))
      )
    } yield InterfaceWrapper[A](scheduler, machine, reactor, reporting, notifier)
  }

  def onCompleteWakeUpAndIncreaseCount[A](
                                           onComplete: (JobId, Outcome[IO, Throwable, A]) => IO[Either[String, A]],
                                           zzz: BinaryStateMachine,
                                           notifier: Notifier,
                                           refCount: Ref[IO, Int]
                                         ): (JobId, Outcome[IO, Throwable, A]) => IO[Either[String, A]] = {
    case (j, o) =>
      val out = onComplete(j, o)
      zzz.wakeUp >> notifier.notify(_.completed(j, o)) >>
        refCount.update(_ + 1) >>
        refCount.get.map(x => println(s"${j.id}. get=$x")) >> out
  }

  override def run(args: List[String]): IO[ExitCode] = {
    val nbTasks = 30
    val maxRunning = 5
    val onStart0 = (jid: JobId) => IO.println(s"Start job:${jid.id}")
    val refCountIO: IO[Ref[IO, Int]] = Ref[IO].of(0)
    val onComplete0 = (id: JobId, outcome: Outcome[IO, Throwable, Int]) =>
      outcome.fold[IO[Either[String, Int]]](
        IO(Left(s"Cancelled job id:$id")),
        e => IO(Left(e.getMessage)),
        _.map(Right(_))
      )

    val tasks: Seq[IO[Int]] = List
      .range(0, nbTasks)
      .map(IO.sleep(20.millis) >> IO(_))

    val io = for {
      refCount <- refCountIO
      res <- prepare[Int](maxRunning, onStart0, onComplete0, refCount)
      _ <- res.use { case (scheduler, reporter) => runTasks(tasks)(scheduler)(reporter)(refCount) }
    } yield ()

    io
      .timeout(16.seconds)
      .handleError(_ => println(s"time out"))
      .as(ExitCode.Success)
  }

  def recursive(refInt: Ref[IO, Int], p: Int => Boolean): IO[Unit] = for {
    _ <- IO.sleep(100.millis)
    nb <- refInt.get
    _ <- if (p(nb)) IO(()) else recursive(refInt, p)
  } yield ()

  private def runTasks[A](
                           tasks: Seq[IO[A]]
                         ): JobScheduler[A] => JobReporting => Ref[IO, Int] => IO[Unit] =
    scheduler =>
      reporter =>
        refInt => for {
          begin <- IO(System.currentTimeMillis())
          _ <- reporter.register(makeEventHandler)
          seq <- tasks.map(scheduler.schedule).sequence
          _ <- recursive(refInt, _ >= seq.size) >> IO(
            println(s"end in:${System.currentTimeMillis() - begin} ms")
          )
        } yield ()


  def makeEventHandler: JobEventHandler = new JobEventHandler {
    def scheduled(id: JobId): IO[Unit] =
      IO.println(s"LOG: -> Scheduled: $id")

    def running(id: JobId): IO[Unit] =
      IO.println(s"LOG: Scheduled -> Running: $id").void

    def completed[A](id: JobId, outcome: Outcome[IO, Throwable, A]): IO[Unit] =
      outcome match {
        case Outcome.Canceled() =>
          IO.println(s"END: Running -> Canceled: $id").void
        case Outcome.Succeeded(a) =>
          IO.println(s"END: Running -> Complete: $id, value=$a").void
        case Outcome.Errored(t) =>
          IO.println(s"END: Running -> Error: $id, ${t.toString}").void
      }

  }
}


