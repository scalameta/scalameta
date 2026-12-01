package scala.meta
package internal
package tokenizers

import scala.meta.inputs.*
import scala.meta.tokens.*

import java.util as ju

import scala.collection.mutable

@deprecated("No longer used", "4.3.0")
private[meta] object PlatformTokenizerCache {
  // On the JVM, this is a weak hashmap.
  // still used in scalafmt-dynamic-3.7.10
  val megaCache = new ju.HashMap[Dialect, mutable.Map[Input, Tokens]]()
}
