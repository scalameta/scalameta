package scala.meta.tests.api

import scala.reflect.internal.util.BatchSourceFile
import scala.tools.nsc.{Global, Settings}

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
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    val classpath = sys.props("sbt.paths.tests.test.classes")
    settings.processArguments("-cp" :: classpath :: "-Ystop-after:refchecks" :: options, true)
    val reporter = ReporterCompat.storeReporter(settings)
    val global = new Global(settings, reporter)
    import global._
    val source = new BatchSourceFile("Client.scala", code)
    val run = new Run
    run.compileSources(List(source))

    // name a package object by its package
    def factory(fun: Tree): String = fun match {
      case t: TypeApply => factory(t.fun)
      case t: Apply => factory(t.fun)
      case t: Select => s"${t.qualifier.symbol.fullName.stripSuffix(".package")}.${t.name}"
      case t => t.symbol.fullName
    }
    val views = Map.newBuilder[String, List[String]]
    val types = Map.newBuilder[String, String]
    run.units.foreach(_.body.foreach {
      case m: ModuleDef => m.impl.body.foreach {
          case d: DefDef if !d.symbol.isConstructor =>
            val name = d.name.toString
            views += name -> d.rhs.collect { case v: ApplyImplicitView => factory(v.fun) }.distinct
            types += name -> d.rhs.tpe.widen.toString
          case _ =>
        }
      case _ =>
    })
    val messages = reporter.infos.toList.collect {
      case i if i.pos.isDefined && i.pos.source == source =>
        Message(i.severity == reporter.ERROR, i.pos.line - 1, i.pos.column - 1, i.msg)
    }
    Result(messages, views.result(), types.result())
  }

}
