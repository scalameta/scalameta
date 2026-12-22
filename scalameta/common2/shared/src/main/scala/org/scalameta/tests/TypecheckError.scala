package org.scalameta
package tests

import scala.meta.internal.CommonImplicits.*

import scala.language.experimental.macros
import scala.reflect.internal.util.Position
import scala.reflect.macros.blackbox.Context
import scala.reflect.macros.{ParseException, TypecheckException}
import scala.tools.nsc.Global
import scala.tools.nsc.reporters.StoreReporter

object typecheckError {
  // Typechecks the enclosed code at compile time
  // and expands into a string literal that contains an error message.
  // Returns an empty string if there's no typecheck error.
  //
  // The options parameter determines whether to print just the error message
  // or also the original code with a familiar-looking caret pointing to the error.
  // Here's an example from the quasiquote suite:
  //
  //   assert(typecheckError("""
  //     import scala.meta.quasiquotes._
  //     import scala.meta.dialects.Scala211
  //     val q"type $name[$X] = $Y" = q"type List[+A] = List[A]"
  //   """) == """
  //     |<macro>:4: not found: value X
  //     |      val q"type $name[$X] = $Y" = q"type List[+A] = List[A]"
  //     |                        ^
  //   """.trim.stripMargin)
  def apply(code: String)(implicit options: Options): String = macro impl

  def impl(c: Context)(code: c.Tree)(options: c.Tree): c.Tree = {
    import c.universe.{Position as _, *}
    val s_code = code match {
      case Literal(Constant(s_code: String)) => s_code
      case _ => c.abort(c.enclosingPosition, "this macro only works with literal strings")
    }
    val tree =
      try c.parse(s_code.tq())
      catch { case _: ParseException => c.abort(c.enclosingPosition, "this code fails to parse") }
    def format(ex: TypecheckException) = {
      if (options.tpe.typeSymbol == symbolOf[Options.WithoutPositions.type]) ex.msg
      else if (options.tpe.typeSymbol == symbolOf[Options.WithPositions.type]) Position
        .formatMessage(ex.pos.asInstanceOf[Position], ex.msg, shortenFile = true)
      else c.abort(c.enclosingPosition, s"unsupported option: ${options.tpe}")
    }.nl2lf

    // the compiler can report an error of the code without throwing it
    val global = c.universe.asInstanceOf[Global]
    val reporter = global.reporter
    val store = new StoreReporter(global.settings)
    global.reporter = store
    val thrown =
      try {
        c.typecheck(tree, silent = false)
        None
      } catch { case ex: TypecheckException => Some(ex) } finally global.reporter = reporter

    // the code can make the compiler check other sources; their messages belong to the build
    val source = tree.find(_.pos != NoPosition).map(_.pos.source)
    val (reported, other) = store.infos.toList
      .partition(x => x.severity == store.ERROR && source.contains(x.pos.source))
    other.foreach(x =>
      x.severity match {
        case store.ERROR => reporter.error(x.pos, x.msg)
        case store.WARNING => reporter.warning(x.pos, x.msg)
        case _ => reporter.echo(x.pos, x.msg)
      },
    )
    val error = reported.headOption.map(x => TypecheckException(x.pos, x.msg)).orElse(thrown)
    q"${error.fold("")(format)}"
  }

  trait Options

  trait LowPriorityOptions {
    implicit object WithPositions extends Options
  }

  object Options extends LowPriorityOptions {
    implicit object WithoutPositions extends Options
  }

}
