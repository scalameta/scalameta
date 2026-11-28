package scala.meta.cli

import scala.meta.internal.cli.Args
import scala.meta.internal.metacp._
import scala.meta.metacp._

object Metacp {
  def main(args: Array[String]): Unit = sys.exit(process(args, Reporter()))

  private def process(args: Array[String], reporter: Reporter): Int = {
    implicit val settings: Settings = getSettings(args, reporter)
    if (null eq settings) 1
    else {
      val result = process(reporter)
      if (result.isSuccess) 0 else 1
    }
  }

  private def getSettings(args: Array[String], reporter: Reporter): Settings = {
    val expandedArgs = Args.expand(args)
    Settings.parse(expandedArgs, reporter).orNull
  }

  def process(settings: Settings, reporter: Reporter): Result = process(reporter)(settings)

  private[meta] def process(reporter: Reporter)(implicit settings: Settings): Result =
    new Main(reporter).process()
}
