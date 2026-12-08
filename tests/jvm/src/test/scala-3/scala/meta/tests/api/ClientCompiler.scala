package scala.meta.tests.api

import scala.collection.mutable

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.Types.{MethodType, TermRef, ThisType}
import dotty.tools.dotc.interfaces.Diagnostic.ERROR
import dotty.tools.dotc.reporting.{Diagnostic, HideNonSensicalMessages, Reporter}
import dotty.tools.dotc.util.SourceFile
import dotty.tools.dotc.{Compiler, Driver}

/** Compiles a client's code against the classpath of this test run. */
object ClientCompiler {

  /** A diagnostic of the client source; `line` and `column` start at 0. */
  final case class Message(isError: Boolean, line: Int, column: Int, text: String)

  /**
   * @param views
   *   for each method of the client's object, the full names of the implicit views in its body,
   *   outer first
   * @param types
   *   for each method of the client's object, the widened type of its body
   */
  final case class Result(
      messages: List[Message],
      views: Map[String, List[String]],
      types: Map[String, String],
  )

  def compile(code: String, options: List[String]): Result = {
    val source = SourceFile.virtual("Client.scala", code)
    val views = Map.newBuilder[String, List[String]]
    val types = Map.newBuilder[String, String]
    val reporter = new Collector
    val classpath = sys.props("sbt.paths.tests.test.classes")
    val args = "-color:never" :: "-cp" :: classpath :: "-Ystop-before:genBCode" :: options
    new ClientDriver(new Views(views, types)).compile(source, args, reporter)
    val messages = reporter.diagnostics.result().collect {
      case d if d.pos.exists && d.pos.outermost.source == source =>
        val pos = d.pos.outermost
        Message(d.level == ERROR, pos.line, pos.column, d.message)
    }
    Result(messages, views.result(), types.result())
  }

  private class Collector extends Reporter with HideNonSensicalMessages {
    val diagnostics = List.newBuilder[Diagnostic]
    def doReport(dia: Diagnostic)(using Context): Unit = diagnostics += dia
  }

  private class ClientDriver(views: Phase) extends Driver {
    override protected def sourcesRequired: Boolean = false

    override protected def newCompiler(using Context): Compiler = new Compiler {
      override def phases: List[List[Phase]] = {
        val all = super.phases
        val (upToTyper, rest) = all.splitAt(all.indexWhere(_.exists(_.phaseName == "typer")) + 1)
        upToTyper ::: List(views) :: rest
      }
    }

    def compile(source: SourceFile, args: List[String], reporter: Reporter): Unit =
      setup(args.toArray, initCtx.fresh.setReporter(reporter)).foreach { case (_, ctx) =>
        newCompiler(using ctx).newRun(using ctx).compileSources(List(source))
      }

  }

  /** Records the views and the type of each method of the client's object. */
  private class Views(
      views: mutable.Builder[(String, List[String]), Map[String, List[String]]],
      types: mutable.Builder[(String, String), Map[String, String]],
  ) extends Phase {
    def phaseName: String = "clientViews"

    def run(using Context): Unit = ctx.compilationUnit.tpdTree.foreachSubTree {
      case t: tpd.Template => t.body.foreach {
          case d: tpd.DefDef if !d.symbol.is(Flags.Synthetic) =>
            val name = d.name.toString
            views += name -> conversions(d.rhs)
            types += name -> d.rhs.tpe.widen.show
          case _ =>
        }
      case _ =>
    }

    /** The full names of the implicit views in `tree`, outer first. */
    private def conversions(tree: tpd.Tree)(using Context): List[String] = tree.filterSubTrees {
      case t: tpd.Apply
          if t.args.lengthCompare(1) == 0 && t.fun.symbol.isOneOf(Flags.GivenOrImplicit) =>
        t.fun.tpe.widen match {
          case mt: MethodType => !mt.isImplicitMethod && !mt.isContextualMethod
          case _ => false
        }
      case _ => false
    }.collect { case t: tpd.Apply => factory(t.fun) }.distinct

    private def factory(fun: tpd.Tree)(using Context): String = fun match {
      case t: tpd.TypeApply => factory(t.fun)
      case t: tpd.Apply => factory(t.fun)
      case t => s"${owner(t)}.${t.symbol.name}"
    }

    /** The full name of the object that holds `fun`; for a package object, the package's name. */
    private def owner(fun: tpd.Tree)(using Context): String = fun.tpe match {
      case tr: TermRef => tr.prefix match {
          case p: TermRef => p.termSymbol.showFullName
          case p: ThisType => p.cls.sourceModule.showFullName
          case p => p.show
        }
      case _ => fun.symbol.owner.showFullName
    }

  }

}
