package scala.meta
package internal
package tokenizers

import scala.meta.inputs.*
import scala.meta.tokens.*

import java.util.concurrent as juc
import java.util as ju

import scala.collection.mutable

@deprecated("No longer used", "4.3.0")
private[meta] object PlatformTokenizerCache {
  // NOTE: Manipulated by tokenization code in the ScalametaTokenizer class.
  // Caching just in toTokenize wouldn't be enough, because someone could call the tokenizer directly.
  // still used in scalafmt-dynamic-3.7.10
  val megaCache: ju.Map[Dialect, mutable.Map[Input, Tokens]] =
    new juc.ConcurrentHashMap[Dialect, mutable.Map[Input, Tokens]]()
}
