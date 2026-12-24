package scala.meta
package prettyprinters

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.internal.tokens.Chars.{isIdentifierPart, isOperatorPart}

import java.nio.CharBuffer

import scala.annotation.tailrec
import scala.language.implicitConversions

trait Show[-T] {
  def apply(t: T): Show.Result
}

private[meta] object Show {

  private final val IndentStep = "  "

  /**
   * A separator waiting for the next emission. If followed by a newline, this separator is dropped.
   * A chain of separators emits one space, if any of them has one.
   * @param space
   *   whether to emit a space before the next character
   * @param outer
   *   the previous pending separator, if any
   * @param indented
   *   whether a newline on either side of the next element indents that element
   */
  private final class Pending(val space: Boolean, val outer: Pending, val indented: Boolean) {
    var prev: Int = -1
  }

  private class Serializer {

    private val sb = new StringBuilder
    private val indentation = new StringBuilder
    // 0 within a line, 1 after a newline, 2 after a newline with another one owed
    private var afterEOL = 0
    // text that emits only if a character follows it
    private var delay: CharSequence = _

    /** Whether the next text that starts a line goes at column 0, not at the indentation. */
    private var atColumn0 = false

    private var inComment = false

    /** Whether the current line holds only indentation and comments so far. */
    private var lineHasOnlyComments = true

    /** The number of hanging indents that end before the next code, or -1 if not counted yet. */
    private var hangsBeforeCode = -1

    private var stack: List[Result] = Nil

    private var pending: Pending = _

    private def addIndent(space: Boolean): Pending = {
      val p = new Pending(space, pending, indented = true)
      pending = p
      p
    }

    private def addSpace(): Unit = if ((pending eq null) || pending.indented)
      pending = new Pending(space = true, pending, indented = false)

    private def closePending(p: Pending): Unit = {
      if (pending eq p) pending = p.outer
      // if the separator indented a line inside a region that has ended, its end removed the indent
      if (p.prev >= 0 && p.prev < indentation.length) indentation.setLength(p.prev)
    }

    private def takePending(): Pending = {
      val p = pending
      pending = null
      p
    }

    // nothing precedes the start of the output, so no space separates it
    private def emitPending(p: Pending): Unit = if (sb.length != 0 && hasSpace(p)) sb.append(' ')
    @tailrec
    private def hasSpace(p: Pending): Boolean = (p ne null) && (p.space || hasSpace(p.outer))
    @tailrec
    private def hasIndent(p: Pending): Boolean = (p ne null) && (p.indented || hasIndent(p.outer))

    @tailrec
    private def indentPending(p: Pending): Unit = if (p ne null)
      if (p.indented) {
        p.prev = indentation.length
        indentation.append(IndentStep)
      } else indentPending(p.outer)

    def result: String = sb.result()

    def wasNL: Boolean = afterEOL != 0

    def delay(value: CharSequence = null): Unit = delay = value

    def endTrimmed(value: String): Int = {
      var end = value.length
      while (end > 0 && value.charAt(end - 1) == ' ') end -= 1
      end
    }

    // add the leading spaces before `end` as a separator; return where the text begins
    private def leadingPending(value: String, end: Int): Int = {
      var beg = 0
      while (beg < end && value.charAt(beg) == ' ') beg += 1
      if (beg > 0) addLeadingSpace()
      beg
    }

    // the delayed separator precedes the space, and a space that ends it is enough
    private def addLeadingSpace(): Unit =
      if (!hasDelay) addSpace()
      else {
        appendPrepare()
        if (sb.charAt(sb.length - 1) != ' ') addSpace()
      }

    // the spaces at the ends are separators; `space` adds one before the text
    private def appendStr(value: String, space: Boolean): Unit = {
      val end = endTrimmed(value)
      val last = stack.isEmpty || stack.head.isInstanceOf[Task]
      if (end < value.length && !last) // a trailing space is scoped to what follows
        push(SpaceOrIndent(pop(), space = true))
      var beg = 0
      while (beg < end && value.charAt(beg) == ' ') beg += 1
      // a leading space is scoped to the text after it, unless a delayed separator replaces it
      if ((space || beg > 0) && end > 0) {
        val p = if (hasDelay) null else addIndent(space = true)
        addLeadingSpace()
        appendTrimmed(value, beg, end)
        if (p ne null) closePending(p)
      } else appendTrimmed(value, beg, end)
      if (end < value.length && last) addSpace()
    }

    def appendTrimmed(value: String, beg: Int, end: Int): Unit = if (beg < end) {
      appendPrepare()
      appendImpl(CharBuffer.wrap(value, beg, end))
      endText()
    }

    // leading and trailing spaces are a separator, not text
    def append(value: String): Unit = {
      val end = endTrimmed(value)
      if (end > 0) appendTrimmed(value, leadingPending(value, end), end)
      if (end < value.length) addSpace()
    }

    def appendAsIs(value: String): Unit = if (value.nonEmpty) {
      appendPrepare()
      sb.append(value)
      endText()
    }

    private def endText(): Unit = if (!inComment) {
      lineHasOnlyComments = false
      hangsBeforeCode = -1
    }

    private def appendPrepare(): Unit = {
      if (afterEOL == 2) {
        appendEOL()
        afterEOL = 1
      }
      val p = takePending()
      if (wasNL) indentPending(p) else if (!hasDelay) emitPending(p) // the separator replaces it
      appendDelay()
      if (wasNL) {
        lineHasOnlyComments = true
        if (atColumn0) atColumn0 = false
        else {
          sb.append(indentation)
          /* the comments that end a result may belong to the code around it, so they lose its
           * indentation */
          if (inComment) {
            if (hangsBeforeCode < 0) hangsBeforeCode = countHangsBeforeCode()
            sb.setLength(sb.length - IndentStep.length * hangsBeforeCode)
          }
        }
        afterEOL = 0
      }
    }

    private def hasDelay: Boolean = delay ne null

    private def appendDelay(): Unit = if (hasDelay) {
      appendImpl(delay)
      delay = null
    }

    private def appendEOL(): Unit = sb.append(EOL)

    private def appendImpl(value: CharSequence): Unit = {
      val len = value.length
      var idx = 0
      while (idx < len) {
        value.charAt(idx) match {
          case '\r' =>
            appendEOL()
            // now skip '\n'
            idx += 1
            if (idx < len && value.charAt(idx) != '\n') idx -= 1
          case '\n' => appendEOL()
          case ch => sb.append(ch)
        }
        idx += 1
      }
    }

    /* a blank line, unless the output ends with one, whether text or a newline printed it; the
     * second newline waits for a character, so that the output never ends with an empty line */
    def blank(): Unit = if (afterEOL != 2) trailingEOLs() match {
      case 0 => nl(2)
      case 1 => afterEOL = 2
      case _ => if (afterEOL == 0) afterEOL = 1
    }

    // the line breaks that end the output, through spaces, up to two; nothing counts as two
    private def trailingEOLs(): Int = {
      var idx = sb.length
      var eols = 0
      while ({
        if (idx == 0) return 2
        if (idx >= EOL.length && sb.startsWith(EOL, idx - EOL.length)) {
          if (eols == 1) return 2
          eols += 1
          idx -= EOL.length
          true
        } else {
          idx -= 1
          val ch = sb.charAt(idx)
          ch == ' ' || ch == '\t'
        }
      }) {}
      eols
    }

    private def nl(newAfterEOL: Int): Unit = {
      val p = takePending()
      if (hasDelay) emitPending(p) else indentPending(p)
      appendDelay()
      appendEOL()
      afterEOL = newAfterEOL
    }

    def nl(): Unit = if (afterEOL <= 0) nl(1)

    /** Whether only comments precede the next text on its line. */
    private def startsLine: Boolean = wasNL || lineHasOnlyComments ||
      hasDelay && delay.charAt(delay.length - 1) == '\n'

    /** The number of hanging indents that end before the next code to print. */
    private def countHangsBeforeCode(): Int = {
      var count = 0
      var rest = stack
      while (rest.nonEmpty) {
        rest.head match {
          case Serializer.EndHanging => count += 1
          case _: Task =>
          case res => if (firstText(res) ne null) return count
        }
        rest = rest.tail
      }
      count
    }

    // enter an indent scope, return the restore action
    private def taskIndent(newline: Boolean): Result = {
      val prev = indentation.length
      indentation.append(IndentStep)
      if (newline) nl()
      new RestoreIndent(prev)
    }

    // Iterative render: a deeply nested Result would overflow the stack if each
    // node recursed into its children's `serialize`. Instead, walk an explicit
    // task stack -- each task either emits a Result or runs a deferred action
    // (a child's trailing effect).
    def serialize(top: Result): Unit = {
      stack = top :: Nil
      while (stack.nonEmpty) {
        val task = pop()
        task match {
          case None => // do nothing
          case AsIs(value) => appendAsIs(value)
          case Literal(value) => appendTrimmed(value, 0, value.length)
          case Str(value) => appendStr(value, space = false)
          case Blank => blank()
          case m: Deferred => maybePush(m.value)
          case Keyword(value) => appendStr(
              value,
              space = withPending {
                val len = sb.length
                isOperatorPart(value.charAt(0)) && len >= 1 && {
                  val last = sb.charAt(len - 1)
                  isOperatorPart(last) ||
                  last == '_' && len >= 2 && isIdentifierPart(sb.charAt(len - 2))
                }
              },
            )
          case c: Comment =>
            atColumn0 = c.column0 && wasNL
            inComment = true
            push(Serializer.EndComment)
            maybePush(c.res)
          case LeadingComments(res, breakAtLineStart, under) =>
            val atLineStart = withPending(sb.length == 0 || sb.charAt(sb.length - 1) == '\n')
            if (atLineStart) {
              push(if (breakAtLineStart) newlineOnly else spaceOnly)
              maybePush(under)
            } else {
              val p = pending
              // a newline after the comments indents what follows, as a newline before them would
              push(new AfterLeadingComments(p, under))
            }
            maybePush(res)
          case Newline(res) =>
            nl()
            maybePush(res)
          case NoBlankBefore(res) =>
            if (afterEOL == 2) afterEOL = 1 // the second newline was not written yet
            maybePush(res)
          case OuterNewline(res) =>
            pending = null // the newline replaces the separator, as an indent does
            nl()
            maybePush(res)
          case Indent(res, newline) =>
            if (newline) pending = null // the indent replaces the separator
            push(taskIndent(newline))
            maybePush(res)
          case x: HangingIndent =>
            if (!startsLine) {
              push(Serializer.EndHanging)
              push(taskIndent(newline = false))
            }
            maybePush(x.res)
          case SpaceOrIndent(res, space) =>
            val p = addIndent(space)
            push(new ClosePending(p))
            maybePush(res)
          case SpaceOrNewline(res, space) =>
            if (space) addSpace()
            maybePush(res)
          case Sequence(xs*) =>
            val it = xs.reverseIterator
            while (it.hasNext) maybePush(it.next())
          case Repeat(xs, sep) if sep.forall(_ == ' ') =>
            // a space separator is scoped to the element it precedes
            val it = xs.reverseIterator
            if (sep.isEmpty) while (it.hasNext) maybePush(it.next())
            else if (it.hasNext) {
              var x = it.next() // last element
              while (it.hasNext) {
                push(SpaceOrIndent(x, space = true))
                x = it.next()
              }
              maybePush(x) // first element
            }
          case Repeat(xs, sep) =>
            val sepRun = new Delay(sep)
            push(Serializer.EndDelay)
            val it = xs.reverseIterator // most of the time, walk over IndexedSeq
            while (it.hasNext) {
              push(sepRun)
              maybePush(it.next())
            }
          case r: Run => r.run(this)
          case t: RestoreIndent => indentation.setLength(t.length)
          case t: ClosePending => closePending(t.pending)
          case t: Delay => delay(t.value)
          case t: AfterLeadingComments =>
            if (wasNL && hasIndent(t.pending)) pending = t.pending else push(spaceOnly)
            maybePush(t.under)
        }
      }
    }

    // decide with the pending separator in the output, then take it out again
    private def withPending[A](res: => A): A = {
      val len = sb.length
      if (!wasNL) emitPending(pending)
      try res
      finally sb.setLength(len)
    }

    private def pop(): Result = {
      val res = stack.head
      stack = stack.tail
      res
    }

    private def push(res: Result): Unit = stack = res :: stack
    private def maybePush(res: Result): Unit = if (res ne None) push(res)

  }

  // the tasks that need only the serializer, built once
  private object Serializer {
    val EndComment = new Run(_.inComment = false)
    val EndHanging = new Run(s => if (s.hangsBeforeCode > 0) s.hangsBeforeCode -= 1)
    val EndDelay = new Delay(null)
  }

  sealed abstract class Result {
    def desc: String

    override def toString: String = {
      val builder = new Serializer
      builder.serialize(this)
      builder.result
    }

    final def isEmpty: Boolean = this eq None
  }

  sealed abstract class StringLike extends Result {
    def value: String
  }

  final case object None extends Result {
    override def desc: String = "None"
  }

  final case class AsIs(value: String) extends StringLike {
    override def desc: String = s"AsIs($value)"
  }

  // text with its own spaces, such as a part of an interpolation
  final case class Literal(value: String) extends StringLike {
    override def desc: String = s"Literal($value)"
  }

  final case class Str(value: String) extends StringLike {
    override def desc: String = s"Str($value)"
  }

  final case class Sequence(xs: Result*) extends Result {
    override def desc: String = s"Sequence(#${xs.length})"
  }

  final case class Repeat(xs: Seq[Result], sep: String) extends Result {
    override def desc: String = s"Repeat(#${xs.length}, s=$sep)"
  }

  final case class Indent(res: Result, newline: Boolean = true) extends Result {
    override def desc: String = s"Indent(r=${res.desc})"
  }

  final case class SpaceOrIndent(res: Result, space: Boolean) extends Result {
    override def desc: String = s"SpaceOrIndent(space=$space, r=${res.desc})"
  }

  final case class SpaceOrNewline(res: Result, space: Boolean) extends Result {
    override def desc: String = s"SpaceOrNewline(space=$space, r=${res.desc})"
  }

  final case object Blank extends Result {
    override def desc: String = s"Blank()"
  }

  final case class Newline(res: Result) extends Result {
    override def desc: String = s"Newline(r=${res.desc})"
  }

  /**
   * Indents the lines of the result after the first one, unless the result starts a line. The
   * comments that end the result keep the indentation around it.
   */
  final case class HangingIndent(res: Result) extends Result {
    override def desc: String = s"HangingIndent(r=${res.desc})"
  }

  // a result that a blank line before would detach: one newline replaces the blank line
  final case class NoBlankBefore(res: Result) extends Result {
    override def desc: String = s"NoBlankBefore(r=${res.desc})"
  }

  // a newline at the indentation outside the separator before it, which would indent it otherwise
  final case class OuterNewline(res: Result) extends Result {
    override def desc: String = s"OuterNewline(r=${res.desc})"
  }

  // no eager None-elision: the child render is deferred
  abstract class Deferred extends Result {
    protected def render: Result
    lazy val value: Result = render
    override def desc: String = s"Deferred(...)"
  }

  // `data` can be consulted without materializing the body
  abstract class Meta(val data: Any) extends Deferred {
    override def desc: String = s"Meta(d=$data, ...)"
  }

  // a keyword, after a space if it would otherwise join the operator before it
  final case class Keyword(value: String) extends StringLike {
    override def desc: String = s"Keyword($value)"
  }

  final case class Comment(res: Result, column0: Boolean = false) extends Result {
    override def desc: String = s"Comment(c0=$column0, r=${res.desc})"
  }

  /* comments before a tree, then a newline if they start a line and the last ends it, else a
   * space; `under` holds the comments after the first line break, which indent as the tree does */
  final case class LeadingComments(res: Result, breakAtLineStart: Boolean, under: Result = None)
      extends Result {
    override def desc: String =
      s"LeadingComments(break=$breakAtLineStart, r=${res.desc}, u=${under.desc})"
  }

  // a deferred action of the serializer, not a text to print
  private sealed abstract class Task extends Result

  private final class Run(val run: Serializer => Unit) extends Task {
    override def desc: String = "Run(...)"
  }

  private final class RestoreIndent(val length: Int) extends Task {
    override def desc: String = s"RestoreIndent($length)"
  }

  private final class ClosePending(val pending: Pending) extends Task {
    override def desc: String = "ClosePending(...)"
  }

  private final class Delay(val value: CharSequence) extends Task {
    override def desc: String = s"Delay($value)"
  }

  private final class AfterLeadingComments(val pending: Pending, val under: Result) extends Task {
    override def desc: String = s"AfterLeadingComments(u=${under.desc})"
  }

  def apply[T](f: T => Result): Show[T] = new Show[T] {
    def apply(input: T): Result = f(input)
  }

  def sequenceFiltered(xs: Result*): Result = xs match {
    case Seq() => None
    case Seq(head) => head
    case _ => Sequence(xs*)
  }

  def sequence(xs: Result*): Result = xs match {
    case Seq() => None
    case Seq(head) => head
    case xs: IndexedSeq[Result] =>
      var idx = 0
      while (idx < xs.length) {
        val elem = xs(idx)
        idx += 1
        if (elem ne None) {
          while (idx < xs.length) {
            if (xs(idx) ne None) return Sequence(xs*)
            idx += 1
          }
          return elem
        }
      }
      None
    case _ =>
      val idx = xs.indexWhere(_ ne None)
      if (idx < 0) None else if (xs.indexWhere(_ ne None, idx + 1) < 0) xs(idx) else Sequence(xs*)
  }

  def indent(res: Result): Result = if (res eq None) None else Indent(res)
  def indent(res: Result, cond: Boolean): Result = if (cond) indent(res) else res

  /** Indents the lines that start in the result, without a newline before it. */
  def indentOnly(res: Result, cond: Boolean): Result =
    if (cond && (res ne None)) Indent(res, newline = false) else res

  def repeatFiltered(sep: String)(xs: Seq[Result]): Result = xs match {
    case Seq() => None
    case Seq(head) => head
    case res => Repeat(res, sep)
  }

  def repeat(sep: String)(xs: Result*): Result = repeatFiltered(sep)(xs.filter(_ ne None))
  def repeat(xs: Seq[Result], sep: String = ""): Result = repeat(sep)(xs*)
  def repeat(prefix: => Result, sep: String, suffix: => Result)(xs: Result*): Result =
    wrap(prefix, repeat(xs, sep), suffix)

  def blank(): Result = Blank
  def blank(cond: Boolean): Result = if (cond) Blank else None

  def nosplit[T: Show](x: T): Result = spacei(x, space = false)

  def spacei(x: Result, space: Boolean): Result = if (x.isEmpty) None else SpaceOrIndent(x, space)

  val spaceOnly: Result = Str(" ")
  val spaceOrNewline: Result = SpaceOrNewline(None, space = true)
  def spacen(): Result = spaceOrNewline
  def spacen(x: Result, space: Boolean): Result = if (x.isEmpty) None else SpaceOrNewline(x, space)
  def spacen[T: Show](x: T): Result = spacen(x, space = true)

  val newlineOnly: Result = Newline(None)
  def newline(): Result = newlineOnly
  def newline(res: Result): Result = if (res eq None) None else Newline(res)
  def newline(res: Result, cond: Boolean): Result = if (cond) newline(res) else res
  def outerNewline(res: Result): Result = if (res eq None) None else OuterNewline(res)
  def noBlankBefore(res: Result): Result = if (res eq None) None else NoBlankBefore(res)

  def meta(data: Any, res: Result): Result = new Meta(data) {
    def render = res
  }

  // wrap if non-empty
  def wrap(x: Result, suffix: => String): Result = if (x eq None) None else sequence(x, suffix)
  def wrap(prefix: => String, x: Result): Result = if (x eq None) None else sequence(prefix, x)
  def wrap(prefix: => Result, res: Result, suffix: => Result): Result =
    if (res eq None) None else sequence(prefix, res, suffix)

  // wrap if cond, even if value ends up being none
  def wrap(x: Result, suffix: => String, cond: Boolean): Result =
    if (cond) sequence(x, suffix) else x
  def wrap(prefix: => String, x: Result, cond: Boolean): Result =
    if (cond) sequence(prefix, x) else x
  def wrap(prefix: => Result, x: Result, suffix: => Result, cond: Boolean): Result =
    if (cond) sequence(prefix, x, suffix) else x

  def opt(x: => Result, cond: Boolean): Result = if (cond) x else None
  def opt[T](x: Option[T])(implicit show: Show[T]): Result = x.fold[Result](None)(show.apply)
  def opt[T: Show](x: Option[T], suffix: => Result): Result = x
    .fold[Result](None)(sequence(_, suffix))
  def opt[T: Show](prefix: => Result, x: Option[T]): Result = x
    .fold[Result](None)(sequence(prefix, _))
  def opt[T: Show](prefix: => Result, x: Option[T], suffix: => Result): Result = x
    .fold[Result](None)(sequence(prefix, _, suffix))

  def alt(a: Result, b: => Result): Result = if (a ne None) a else b

  def keyword(value: String): Result = Keyword(value)

  // the first syntax elem of the code that `res` prints, past comments and spaces; null if none
  def firstSyntaxElem(res: Result): String = {
    val text = firstText(res)
    if (text eq null) null else text.trim
  }

  // the first text of `res` that is not blank; null if none
  private def firstText(res: Result): String = res match {
    case x: StringLike => nonBlank(x.value)
    case x: Sequence => firstText(x.xs, 0)
    case x: Repeat =>
      val xs = x.xs
      val head = if (xs.isEmpty) null else firstText(xs.head)
      if ((head ne null) || xs.lengthCompare(1) <= 0) head
      else {
        val sep = nonBlank(x.sep)
        if (sep ne null) sep else firstText(xs, 1)
      }
    case x: Indent => firstText(x.res)
    case x: HangingIndent => firstText(x.res)
    case x: SpaceOrIndent => firstText(x.res)
    case x: SpaceOrNewline => firstText(x.res)
    case x: Newline => firstText(x.res)
    case x: OuterNewline => firstText(x.res)
    case x: NoBlankBefore => firstText(x.res)
    case x: Deferred => firstText(x.value)
    case _ => null // nothing printed, a comment, or a separator
  }

  // the elements from `idx` on; an iterator would allocate, and indexing a list is linear
  @tailrec
  private def firstText(xs: Seq[Result], idx: Int): String = xs match {
    case xs: List[Result] =>
      if (xs.isEmpty) null
      else if (idx > 0) firstText(xs.tail, idx - 1)
      else {
        val text = firstText(xs.head)
        if (text ne null) text else firstText(xs.tail, 0)
      }
    case _ =>
      if (idx >= xs.length) null
      else {
        val text = firstText(xs(idx))
        if (text ne null) text else firstText(xs, idx + 1)
      }
  }

  // the text, unless it has only the characters that `trim` removes
  private def nonBlank(text: String): String = {
    var idx = 0
    while (idx < text.length && text.charAt(idx) <= ' ') idx += 1
    if (idx < text.length) text else null
  }

  def asis(value: String): Result = if (value.isEmpty) None else AsIs(value)
  def literal(value: String): Result = if (value.isEmpty) None else Literal(value)

  implicit def printResult[R <: Result]: Show[R] = apply(identity)
  implicit def printString[T <: String]: Show[T] = apply(str)
  implicit def str(value: String): Result = if (value.isEmpty) None else Str(value)
  implicit def showAsResult[T](x: T)(implicit show: Show[T]): Result = show(x)
  implicit def seq[T](x: Seq[T])(implicit show: Show[T]): Seq[Result] = x.map(show.apply)

}
