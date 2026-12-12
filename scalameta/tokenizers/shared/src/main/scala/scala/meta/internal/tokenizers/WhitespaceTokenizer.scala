package scala.meta.internal.tokenizers

import scala.meta.tokenizers.*
import scala.meta.tokens.*

import java.util as ju

import scala.collection.mutable.ListBuffer

trait WhitespaceTokenizer {
  def pushHS(token: Token.HSpace): Unit
  def pushVS(token: Token.EOL): Unit

  def flush(): Unit
}

object WhitespaceTokenizer {

  def apply(tokens: ju.Collection[Token])(implicit options: TokenizerOptions): WhitespaceTokenizer =
    if (options.groupWhitespace) new Grouping(tokens) else new Granular(tokens)

  class Granular(tokens: ju.Collection[Token]) extends WhitespaceTokenizer {
    override def pushHS(token: Token.HSpace): Unit = tokens.add(token)
    override def pushVS(token: Token.EOL): Unit = tokens.add(token)
    override def flush(): Unit = {}
  }

  class Grouping(tokens: ju.Collection[Token]) extends WhitespaceTokenizer {
    private val bufHS = new ListBuffer[Token.HSpace] // just horizontal tokens
    private val bufVS = new ListBuffer[Token.EOL] // consecutive EOL, without embedded horizontal space

    private def flushWS[A <: Token](
        buf: ListBuffer[A],
    )(f: (A, Int, List[A]) => Token.Whitespace): Unit = {
      val len = buf.length
      if (len == 0) return
      val last = buf.last
      if (len == 1) tokens.add(last)
      else {
        val res = buf.result()
        tokens.add(f(res.head, last.end, res))
      }
      buf.clear()
    }

    override def flush(): Unit = {
      flushWS(bufVS) { case (head, end, res) =>
        Token.MultiNL(head.input, head.dialect, head.start, end, res)
      }
      flushWS(bufHS) { case (head, end, res) =>
        Token.MultiHS(head.input, head.dialect, head.start, end, res)
      }
    }

    override def pushHS(token: Token.HSpace): Unit = bufHS += token

    override def pushVS(token: Token.EOL): Unit = {
      bufVS += token
      bufHS.clear() // simply ignore trailing space
    }

  }

}
