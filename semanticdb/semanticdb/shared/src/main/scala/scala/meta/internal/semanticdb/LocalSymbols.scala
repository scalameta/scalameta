package scala.meta.internal.semanticdb

import scala.meta.internal.semanticdb.Scala.*

/** The local symbols of one document, by the rule "Global or local" of the specification. */
final class LocalSymbols private (flagged: Set[String]) {
  def apply(symbol: String): Boolean = symbol.hasLocalFormat || flagged.contains(symbol)
}

object LocalSymbols {

  private[semanticdb] def apply(doc: TextDocument): LocalSymbols =
    new LocalSymbols(doc.symbols.iterator.filter(isFlagged).map(_.symbol).toSet)

  // the local format alone already marks the other local symbols
  private val isFlagged: SymbolInformation => Boolean =
    info => (info.flags & LocalSymbolFlag) != 0 && !info.symbol.hasLocalFormat

}
