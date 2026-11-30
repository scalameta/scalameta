package scala.meta.cli

import scala.meta.internal.cli.Args
import scala.meta.internal.metac._
import scala.meta.metac._

object Metac {
  def main(args: Array[String]): Unit = sys.exit(process(args, Reporter()))

  private def process(args: Array[String], reporter: Reporter): Int = {
    val expandedArgs = Args.expand(args)
    Settings.parse(expandedArgs, reporter) match {
      case Some(settings) => if (process(settings, reporter)) 0 else 1
      case None => 1
    }
  }

  def process(settings: Settings, reporter: Reporter): Boolean = {
    val main = new Main(settings, reporter)
    main.process()
  }

}
