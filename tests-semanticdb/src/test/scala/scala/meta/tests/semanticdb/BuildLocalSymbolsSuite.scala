package scala.meta.tests.semanticdb

import scala.meta.internal.semanticdb.*
import scala.meta.internal.semanticdb.Implicits.*

import munit.FunSuite

class BuildLocalSymbolsSuite extends FunSuite {

  private def flagged(symbol: String): SymbolInformation =
    SymbolInformation(symbol = symbol, flags = LocalSymbolFlag)

  private def method(symbol: String): SymbolInformation =
    SymbolInformation(symbol = symbol, kind = SymbolInformation.Kind.METHOD)

  private def locals(doc: TextDocument, symbols: String*): List[String] = {
    val localSymbols = doc.buildLocalSymbols
    symbols.filter(localSymbols(_)).toList
  }

  test("a symbol with LOCAL_SYMBOL in the Symbols section") {
    val doc = TextDocument(symbols = List(flagged("[_]"), method("_empty_/A.x.")))
    assertEquals(locals(doc, "[_]", "_empty_/A.x."), List("[_]"))
  }

  test("symbols in a document without LOCAL_SYMBOL") {
    val doc =
      TextDocument(symbols = List(SymbolInformation(symbol = "local5"), method("_empty_/A.x.")))
    assertEquals(
      locals(doc, "local5", "local2(a)", "locals/Test.", "[_]", "_empty_/A.x."),
      List("local5", "local2(a)"),
    )
  }

}
