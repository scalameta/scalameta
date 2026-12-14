package scala.meta.tests.semanticdb

import scala.meta.internal.semanticdb.*
import scala.meta.internal.semanticdb.Implicits.*

import munit.FunSuite

class SymbolInformationOpsSuite extends FunSuite {

  private def check(
      flag: SymbolInformation.Flag,
  )(is: SymbolInformation => Boolean)(implicit loc: munit.Location): Unit = test(flag.toString) {
    assert(is(SymbolInformation(flags = 1L << flag.value)))
    assert(!is(SymbolInformation()))
  }

  check(SymbolInformation.Flag.NATIVE)(_.isNative)
  check(SymbolInformation.Flag.SYNCHRONIZED)(_.isSynchronized)
  check(SymbolInformation.Flag.TRANSIENT)(_.isTransient)
  check(SymbolInformation.Flag.VOLATILE)(_.isVolatile)
  check(SymbolInformation.Flag.LOCAL_SYMBOL)(_.isLocalSymbol)

  test("isLocalSymbol of a symbol with the local format")(assert(
    SymbolInformation(symbol = "local5").isLocalSymbol,
  ))

}
