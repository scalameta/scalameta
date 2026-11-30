package scala.meta.tests.api

import scala.tools.nsc.Settings
import scala.tools.nsc.reporters.StoreReporter

object ReporterCompat {
  def storeReporter(settings: Settings): StoreReporter = new StoreReporter
}
