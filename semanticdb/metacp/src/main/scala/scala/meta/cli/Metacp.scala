package scala.meta.cli

import scala.meta.internal.cli.Args
import scala.meta.internal.io.ExecutionContexts
import scala.meta.internal.metacp._
import scala.meta.metacp._

import scala.concurrent.duration.Duration
import scala.concurrent.{Await, Future}
import scala.util.{Failure, Success, Try}

object Metacp {

  def main(args: Array[String]): Unit = {
    val reporter = Reporter()
    implicit val settings: Settings = getSettings(args, reporter)
    if (null eq settings) sys.exit(1)
    else {
      // read the handler before `main` returns; if the thread ended, it has none
      val thread = Thread.currentThread()
      val handler = thread.getUncaughtExceptionHandler
      start(reporter).onComplete(_.flatten match {
        case x: Success[Result] => sys.exit(if (x.value.isSuccess) 0 else 1)
        case x: Failure[Result] =>
          try handler.uncaughtException(thread, x.exception)
          finally sys.exit(1)
      })(ExecutionContexts.parasitic)
    }
  }

  private def getSettings(args: Array[String], reporter: Reporter): Settings = {
    val expandedArgs = Args.expand(args)
    Settings.parse(expandedArgs, reporter).orNull
  }

  def process(settings: Settings, reporter: Reporter): Result = process(reporter)(settings)

  private[meta] def process(reporter: Reporter)(implicit settings: Settings): Result = Await
    .result(start(reporter), Duration.Inf).get

  def processAsync(reporter: Reporter)(implicit settings: Settings): Future[Result] = start(reporter)
    .transform(_.flatten)(ExecutionContexts.parasitic)

  private def start(reporter: Reporter)(implicit settings: Settings): Future[Try[Result]] =
    try new Main(reporter).process()
    catch { case e: Throwable => Future.successful(Failure(e)) }

}
