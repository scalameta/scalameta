package scala.meta.internal.quasiquotes

import scala.annotation.tailrec

private[quasiquotes] object StringPart {

  /**
   * Returns the source offset where a part of an interpolated string ends. In the source of a part,
   * a `$` must start a two-character escape, which is one character of the part's value, and every
   * other character must be one character of the value.
   * @param start
   *   source offset of the part's first character
   * @param length
   *   length of the part's value
   */
  @tailrec
  def end(source: String, start: Int, length: Int): Int =
    if (start >= source.length) source.length
    else if (length <= 0) start
    else end(source, if (source.charAt(start) == '$') start + 2 else start + 1, length - 1)

}
