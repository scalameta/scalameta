package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.tests.parsers.*

trait BaseDottySuite extends ParseSuite {

  protected implicit val dialect: Dialect = dialects.Scala3

}
