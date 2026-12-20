package scala.meta
package internal
package trees

import scala.annotation.tailrec

/**
 * Two lists whose elements alternate in the source, from the first list, such as the parts and the
 * arguments of an interpolation. If one list ends early, the rest of the other follows.
 */
private[meta] object InterlacedLists {

  /** Views both lists as one. */
  def apply(xs: List[Tree], ys: List[Tree]): Iterable[Tree] = new Iterable[Tree] {
    override def foreach[U](f: Tree => U): Unit = InterlacedLists.foreach(xs, ys, f, f)
    override def iterator: Iterator[Tree] = {
      val buf = List.newBuilder[Tree]
      foreach(buf += _)
      buf.result().iterator
    }
  }

  /** Applies `f` to the elements of `xs`, and `g` to those of `ys`. */
  @tailrec
  def foreach(xs: List[Tree], ys: List[Tree], f: Tree => Any, g: Tree => Any): Unit = xs match {
    case x :: rest =>
      f(x)
      foreach(ys, rest, g, f)
    case _ => ys.foreach(g)
  }

  /** The first element that `pred` accepts, or null. */
  @tailrec
  def find(xs: List[Tree], ys: List[Tree], pred: Tree => Boolean): Tree = xs match {
    case x :: rest => if (pred(x)) x else find(ys, rest, pred)
    case _ => if (ys.isEmpty) null else find(ys, xs, pred)
  }

  /** The last element that `pred` accepts, or null. */
  def findLast(xs: List[Tree], ys: List[Tree], pred: Tree => Boolean): Tree = {
    @tailrec
    def loop(xs: List[Tree], ys: List[Tree], last: Tree): Tree = xs match {
      case x :: rest => loop(ys, rest, if (pred(x)) x else last)
      case _ => if (ys.isEmpty) last else loop(ys, xs, last)
    }
    loop(xs, ys, null)
  }

}
