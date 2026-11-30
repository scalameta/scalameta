package scala.meta.tests.api

import scala.tools.nsc.Settings
import scala.tools.nsc.reporters.StoreReporter

object ReporterCompat {
  // `settings` limits the number of messages
  def storeReporter(settings: Settings): StoreReporter = new StoreReporter(settings)
}
