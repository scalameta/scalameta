package scala.meta.tests
package semanticdb

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.interactive.InteractiveSemanticdb
import scala.meta.internal.{semanticdb => s}
import scala.meta.io._
import scala.meta.transversers._

import java.io.{File, PrintWriter}

import scala.reflect.io._
import scala.tools.nsc.reporters.StoreReporter
import scala.tools.nsc.{CompilerCommand, Global, Settings}
import scala.util.Properties
import scala.{meta => m}

import munit._

abstract class SemanticdbSuite extends FunSuite {
  self =>

  import s.Implicits._
  import s.scalac._

  private def test(code: String)(fn: => Unit): Unit = if (!Properties.isWin) {
    var name = code.trim.replace(EOL, " ")
    if (name.length > 50) name = name.take(50) + "..."
    super.test(name)(fn)
  }

  def yMacroAnnotations: String =
    if (isScala213) "-Ymacro-annotations"
    else {
      val paradiseJar = sys.props("sbt.paths.tests.test.options").split(" ")
        .find(_.contains("paradise")).orNull
      if (paradiseJar == null) fail("Missing scalamacros/paradise from scalacOptions")
      paradiseJar + " -Xplugin-require:macro-paradise-plugin"
    }

  def isScala213: Boolean = scala.util.Properties.versionNumberString.startsWith("2.13")

  def warnUnusedImports: String = if (isScala213) "-Wunused:imports" else "-Ywarn-unused-import"

  lazy val g: Global = {
    def fail(msg: String) = sys.error(s"SemanticdbSuite initialization failed: $msg")
    val classpath = sys.props("sbt.paths.tests.test.classes")
    if (classpath == null) fail("classpath not set. broken build?")
    val pluginjar = sys.props("sbt.paths.semanticdb-scalac-plugin.compile.jar")
    if (pluginjar == null) fail("pluginjar not set. broken build?")
    val options = s"-Yrangepos $warnUnusedImports -cp " + classpath + " -Xplugin:" + pluginjar +
      " -Xplugin-require:semanticdb " + yMacroAnnotations
    val args = CommandLineParser.tokenize(options)
    val emptySettings = new Settings(error => fail(s"couldn't apply settings because $error"))
    val command = new CompilerCommand(args, emptySettings)
    val settings = command.settings
    val g = new Global(settings, new StoreReporter(settings))
    val run = new g.Run
    g.phase = run.parserPhase
    g.globalPhase = run.parserPhase
    g
  }

  private lazy val databaseOps: SemanticdbOps { val global: self.g.type } = new SemanticdbOps {
    val global: self.g.type = self.g
    config = config
      .copy(failures = FailureMode.Error, text = BinaryMode.On, synthetics = BinaryMode.On)
    config = customizeConfig(config)
  }

  def customizeConfig(config: SemanticdbConfig): SemanticdbConfig = config
  import databaseOps._

  private def assertNoReporterErrors()(implicit loc: munit.Location): Unit = {
    val reporter = g.reporter.asInstanceOf[StoreReporter]
    val errors = reporter.infos.filter(_.severity == reporter.ERROR)
    val diagnostics = errors.map(error =>
      s"""|<input>:${error.pos.line}:${error.pos.column}: error ${error.msg}
          |${error.pos.lineContent}
          |${error.pos.lineCaret}""".stripMargin,
    )
    if (errors.nonEmpty) fail(diagnostics.mkString("\n"))
  }

  private def newUnit(code: String): g.CompilationUnit = {
    val javaFile = File.createTempFile("paradise", ".scala")
    val writer = new PrintWriter(javaFile)
    try writer.write(code)
    finally writer.close()
    config = config.copy(sourceroot = AbsolutePath(javaFile.getParentFile))
    val abstractFile = AbstractFile.getFile(javaFile)
    val sourceFile = g.getSourceFile(abstractFile)
    new g.CompilationUnit(sourceFile)
  }

  /** @param before sources that the run compiles ahead of `code` */
  protected def typedUnit(code: String, before: String*): g.CompilationUnit = {
    val run = new g.Run
    val unit = newUnit(code)
    val units = before.map(newUnit).toList :+ unit
    run.compileUnits(units, run.phaseNamed("terminal"))

    g.phase = run.parserPhase
    g.globalPhase = run.parserPhase
    val reporter = new StoreReporter(g.settings)
    g.reporter = reporter
    units.foreach(unit => unit.body = g.newUnitParser(unit).parse())
    assertNoReporterErrors()

    val packageobjectsPhase = run.phaseNamed("packageobjects")
    val basePhases = List(run.parserPhase, run.namerPhase, packageobjectsPhase)
    val phases = if (unit.isJava) basePhases else basePhases :+ run.typerPhase // can't run typer for Java units in 2.11
    reporter.reset()

    /* note(@tgodzik)
     * Since 2.13.7 it seems we need to force loading the scala package objects
     * probably due to https://github.com/scala/scala/pull/9661, but it doesn't
     * break the normal compilation, just here where we force a compiler run until
     * the type.
     */
    phases.foreach { phase =>
      g.phase = phase
      g.globalPhase = phase
      if (phase eq run.typerPhase) g.openPackageModule(g.definitions.ScalaPackage)
      units.foreach(phase.asInstanceOf[g.GlobalPhase].apply)
      assertNoReporterErrors()
    }
    g.phase = run.phaseNamed("patmat")
    g.globalPhase = run.phaseNamed("patmat")

    unit
  }

  protected def computeDatabaseFromSnippet(code: String, before: String*): s.TextDocument =
    documentOf(typedUnit(code, before: _*))

  protected def documentOf(unit: g.CompilationUnit): s.TextDocument = unit.toTextDocument

  protected def computePayloadFromSnippet(code: String, before: String*): String = {
    val document = computeDatabaseFromSnippet(code, before: _*)
    val format = scala.meta.metap.Format.Detailed
    s.Print.document(format, document)
  }

  protected def computeSectionFromPayload(payload: String, sectionName: String): String = {
    val sectionLine = sectionName + ":"
    payload.linesIterator.dropWhile(_ != sectionLine).drop(1).takeWhile(_ != "")
      .mkString("", EOL, EOL)
  }

  protected def computeDatabaseSectionFromSnippet(
      code: String,
      sectionName: String,
      before: String*,
  ): String = computeSectionFromPayload(computePayloadFromSnippet(code, before: _*), sectionName)

  def checkSection(code: String, expected: String, section: String)(implicit
      loc: munit.Location,
  ): Unit = checkSection(code, code, expected, section)

  def checkSection(
      name: TestOptions,
      code: String,
      expected: String,
      section: String,
      compat: (ScalaVersion.Version, String)*,
  )(implicit loc: munit.Location): Unit = test(name) {
    val obtained = computeDatabaseSectionFromSnippet(code, section)
    assertNoDiff(obtained, ScalaVersion.getExpected(compat, expected))
  }

  def checkInteractiveSection(name: TestOptions, code: String, expected: String, section: String)(
      implicit loc: munit.Location,
  ): Unit = test(name) {
    val options = List("-P:semanticdb:synthetics:on", "-P:semanticdb:text:on")
    val pc = InteractiveSemanticdb.newCompiler()
    val document =
      try InteractiveSemanticdb.toTextDocument(pc, code, options)
      finally pc.askShutdown()
    val errors = document.diagnostics.filter(_.severity.isError).map(_.message)
    if (errors.nonEmpty) fail(errors.mkString(EOL))
    val payload = s.Print.document(scala.meta.metap.Format.Detailed, document)
    assertNoDiff(computeSectionFromPayload(payload, section), ScalaVersion.getExpected(Nil, expected))
  }

  def interactiveOccurrences(name: String, code: String, expected: String)(implicit
      loc: munit.Location,
  ): Unit = checkInteractiveSection(s"$name: interactive occurrences", code, expected, "Occurrences")

  def interactiveSynthetics(name: String, code: String, expected: String)(implicit
      loc: munit.Location,
  ): Unit = checkInteractiveSection(s"$name: interactive synthetics", code, expected, "Synthetics")

  def occurrences(code: String, expected: String)(implicit loc: munit.Location): Unit =
    checkSection(code, expected, "Occurrences")

  def occurrences(name: TestOptions, code: String, expected: String)(implicit
      loc: munit.Location,
  ): Unit = checkSection(name, code, expected, "Occurrences")

  /** @param before sources that the run compiles ahead of `code` */
  def occurrences(
      before: Seq[String],
      code: String,
      expected: String,
      compat: (ScalaVersion.Version, String)*,
  )(implicit loc: munit.Location): Unit = test(code) {
    val obtained = computeDatabaseSectionFromSnippet(code, "Occurrences", before: _*)
    assertNoDiff(obtained, ScalaVersion.getExpected(compat, expected))
  }

  def diagnostics(code: String, expected: String)(implicit loc: munit.Location): Unit =
    throw new UnsupportedOperationException(
      "SemanticdbSuite is not able to test against diagnostics. Use ExpectSuite instead.",
    )

  def symbols(code: String, expected: String)(implicit loc: munit.Location): Unit =
    checkSection(code, expected, "Symbols")

  def synthetics(code: String, expected: String)(implicit loc: munit.Location): Unit =
    checkSection(code, expected, "Synthetics")
  def synthetics(name: String, code: String, expected: String)(implicit loc: munit.Location): Unit =
    checkSection(s"$name: synthetics", code, expected, "Synthetics")

  private def computeDatabaseAndOccurrencesFromMarkup(
      markup: String,
  ): (s.TextDocument, List[String]) = {
    val chevrons = "<<(.*?)>>".r
    val ps0 = chevrons.findAllIn(markup).matchData.map(m => (m.start, m.end)).toList
    val ps = ps0.zipWithIndex.map { case ((s, e), i) => (s - 4 * i, e - 4 * i - 4) }
    val code = chevrons.replaceAllIn(markup, "$1")
    val database = computeDatabaseFromSnippet(code)
    val unit = g.currentRun.units.toList.last
    val source = unit.toSource
    val symbols = ps.map { case (s, e) =>
      val symbols = source.collect {
        case name: m.Name if name.pos.start == s && name.pos.end == e =>
          database.occurrences.find(_.range.contains(name.pos.toRange)).map(_.symbol)
      }
      val chevron = "<<" + code.substring(s, e) + ">>"
      symbols match {
        case Nil => sys.error(chevron + " does not wrap a name")
        case List(Some(symbol)) => symbol
        case _ => sys.error("fatal error processing " + chevron)
      }
    }
    (database, symbols)
  }

  trait OverloadHack1
  implicit object OverloadHack1 extends OverloadHack1
  trait OverloadHack2
  implicit object OverloadHack2 extends OverloadHack2
  trait OverloadHack3
  implicit object OverloadHack3 extends OverloadHack3
  trait OverloadHack4
  implicit object OverloadHack4 extends OverloadHack4
  trait OverloadHack5
  implicit object OverloadHack5 extends OverloadHack5

  def targeted(markup: String, fn: s.TextDocument => Unit)(implicit hack: OverloadHack1): Unit =
    test(markup) {
      val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
      occurrences match {
        case List() => fn(database)
        case _ => sys.error(s"0 chevrons expected, ${occurrences.length} chevrons found")
      }
    }

  def targeted(markup: String, fn: (s.TextDocument, String) => Unit)(implicit
      hack: OverloadHack2,
  ): Unit = test(markup) {
    val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
    occurrences match {
      case List(name1) => fn(database, name1)
      case _ => sys.error(s"1 chevron expected, ${occurrences.length} chevrons found")
    }
  }

  def targeted(markup: String, fn: (s.TextDocument, String, String) => Unit)(implicit
      hack: OverloadHack3,
  ): Unit = test(markup) {
    val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
    occurrences match {
      case List(name1, name2) => fn(database, name1, name2)
      case _ => sys.error(s"2 chevrons expected, ${occurrences.length} chevrons found")
    }
  }

  def targeted(markup: String, fn: (s.TextDocument, String, String, String) => Unit)(implicit
      hack: OverloadHack4,
  ): Unit = test(markup) {
    val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
    occurrences match {
      case List(name1, name2, name3) => fn(database, name1, name2, name3)
      case _ => sys.error(s"3 chevrons expected, ${occurrences.length} chevrons found")
    }
  }

  def targeted(markup: String, fn: (s.TextDocument, String, String, String, String) => Unit)(
      implicit hack: OverloadHack5,
  ): Unit = test(markup) {
    val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
    occurrences match {
      case List(name1, name2, name3, name4) => fn(database, name1, name2, name3, name4)
      case _ => sys.error(s"4 chevrons expected, ${occurrences.length} chevrons found")
    }
  }

  def targeted(markup: String, fn: (s.TextDocument, String, String, String, String, String) => Unit)(
      implicit hack: OverloadHack5,
  ): Unit = test(markup) {
    val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
    occurrences match {
      case List(name1, name2, name3, name4, name5) => fn(database, name1, name2, name3, name4, name5)
      case _ => sys.error(s"5 chevrons expected, ${occurrences.length} chevrons found")
    }
  }

  def targeted(
      markup: String,
      fn: (s.TextDocument, String, String, String, String, String, String) => Unit,
  )(implicit hack: OverloadHack5): Unit = test(markup) {
    val (database, occurrences) = computeDatabaseAndOccurrencesFromMarkup(markup)
    occurrences match {
      case List(name1, name2, name3, name4, name5, name6) =>
        fn(database, name1, name2, name3, name4, name5, name6)
      case _ => sys.error(s"6 chevrons expected, ${occurrences.length} chevrons found")
    }
  }

}
