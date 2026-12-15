package scala.meta
package internal
package prettyprinters

import scala.meta.PrettyprinterImplicits.*
import scala.meta.prettyprinters.*

import java.util.regex.Pattern

import scala.annotation.implicitNotFound

@implicitNotFound(msg = "don't know how to show[Summary] for ${T}")
trait Summary[T] extends Show[T]

object Summary {

  def apply[T](f: T => Show.Result): Summary[T] = new Summary[T] {
    def apply(input: T) = f(input)
  }

  private val LineEnd = Pattern.compile("\r\n?|\n")

  implicit def summary[T: Syntax]: Summary[T] = Summary { x =>
    var result = LineEnd.matcher(x.syntax.trim).replaceAll(" ")
    if (result.length > 60) result = result.take(60) + "..."
    Show.Str(result)
  }

}
