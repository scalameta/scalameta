package scala.meta.internal.semanticdb.scalac

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.internal.{semanticdb => s}

import java.io._
import java.net.URI

import scala.collection.mutable
import scala.tools.nsc.Phase
import scala.tools.nsc.plugins.PluginComponent
import scala.util.control.NonFatal

trait SemanticdbPipeline extends SemanticdbOps {
  self: SemanticdbPlugin =>

  import s.Implicits._

  implicit class XtensionURI(uri: URI) {
    def toFile: File = new File(uri)
  }

  implicit class XtensionUnit(unit: g.CompilationUnit) {

    def isIgnored: Boolean = {
      val matchesExtension = {
        val fileName = unit.source.file.name
        val lastDotIndex = fileName.lastIndexOf('.')
        lastDotIndex > 0 && {
          val ext = fileName.substring(lastDotIndex + 1)
          SemanticdbPipeline.supportedExtensions.contains(ext)
        }
      }
      def matchesFilter = Option(unit.source.file)
        .forall(f => Option(f.file).forall(f => config.fileFilter.matches(f.getAbsolutePath)))
      !matchesExtension || !matchesFilter
    }

  }

  def handleCrash(unit: Option[g.CompilationUnit]): PartialFunction[Throwable, Unit] = {
    case NonFatal(ex) =>
      val writer = new StringWriter()
      val culprit = unit.map(unit => " for " + unit.source.file.path).getOrElse("")
      writer.write(s"failed to generate semanticdb$culprit:$EOL")
      ex.printStackTrace(new PrintWriter(writer))
      val msg = writer.toString
      import scala.meta.internal.semanticdb.scalac.FailureMode._
      config.failures match {
        case Error => global.reporter.error(g.NoPosition, msg)
        case Warning => global.reporter.warning(g.NoPosition, msg)
        case Info => global.reporter.echo(g.NoPosition, msg)
        case Ignore => // do nothing.
      }
  }

  object SemanticdbPipeline {
    val supportedExtensions = Set("scala", "java", "sc", "mill")
  }

  /** the `storedMessages` at each unit's typer document, for the units of one run */
  private val typerStoredMessages = mutable.Map.empty[g.CompilationUnit, Int]

  object SemanticdbTyperComponent extends PluginComponent {
    val global: SemanticdbPipeline.this.global.type = SemanticdbPipeline.this.global
    val runsAfter = List("typer")
    override val runsRightAfter: Some[String] = Some("typer")
    val phaseName = "semanticdb-typer"
    override val description = "compute and persist SemanticDB after typer"
    def newPhase(_prev: Phase): ComputeSemanticdbPhase = new ComputeSemanticdbPhase(_prev)

    class ComputeSemanticdbPhase(prev: Phase) extends StdPhase(prev) {

      def saveSemanticdbForCompilationUnit(unit: g.CompilationUnit): Unit =
        try {
          if (unit.isIgnored || !unit.source.isInSourceroot()) return
          val sdoc = unit.toTextDocument
          if (config.diagnostics.isOn) typerStoredMessages(unit) = storedMessages
          sdoc.save(config.targetroot)
        } catch handleCrash(Some(unit))

      override def apply(unit: g.CompilationUnit): Unit = saveSemanticdbForCompilationUnit(unit)

      private def synchronizeSourcesAndSemanticdbFiles(): Unit = RemoveOrphanSemanticdbFiles
        .process(config)

      override def run(): Unit =
        try {
          timestampComputeStarted = System.nanoTime()
          typerStoredMessages.clear()
          super.run()
          synchronizeSourcesAndSemanticdbFiles()
          timestampComputeFinished = System.nanoTime()
          clearSymbolCaches()
        } catch handleCrash(None)

    }

  }

  object SemanticdbJvmComponent extends PluginComponent {
    val global: SemanticdbPipeline.this.global.type = SemanticdbPipeline.this.global
    val runsAfter = List("jvm")
    override val runsRightAfter: Some[String] = Some("jvm")
    val phaseName = "semanticdb-jvm"
    override val description =
      "compute and persist additional SemanticDB messages created after typer"
    def newPhase(_prev: Phase): PersistSemanticdbPhase = new PersistSemanticdbPhase(_prev)

    class PersistSemanticdbPhase(prev: Phase) extends StdPhase(prev) {

      override def apply(unit: g.CompilationUnit): Unit = {
        if (unit.isIgnored) return
        try if (config.diagnostics.isOn) {
            val gdiagnostics = unit.hijackedDiagnostics(typerStoredMessages.remove(unit).getOrElse(0))
            if (gdiagnostics.hasNext && unit.source.isInSourceroot()) {
              // the index from typer is gone, so index the source again
              val mtrees = unit.toMtrees
              val diagnostics = gdiagnostics.toDiagnostics(mtrees.mstart).toIndexedSeq.sorted
              val sdoc = s.TextDocument(
                schema = s.Schema.SEMANTICDB4,
                uri = unit.source.toUri,
                language = s.Language.SCALA,
                buildTarget = config.buildTarget,
                diagnostics = diagnostics,
              )
              sdoc.append(config.targetroot)
            }
          }
        catch handleCrash(Some(unit))
      }

      override def run(): Unit =
        try {
          timestampPersistStarted = System.nanoTime()
          super.run()
          timestampPersistFinished = System.nanoTime()
          reportSemanticdbSummary()
        } catch handleCrash(None)

    }

  }

  private val timestampPluginCreated = System.nanoTime()
  private var timestampComputeStarted = -1L
  private var timestampComputeFinished = -1L
  private var timestampPersistStarted = -1L
  private var timestampPersistFinished = -1L

  private def reportSemanticdbSummary(): Unit = {
    def createdSemanticdbsMessage = {
      val howMany = g.currentRun.units.length
      val what = if (howMany == 1) "file" else "files"
      var where = config.targetroot.toString
      where = where.stripSuffix("/").stripSuffix("/.")
      where = where + "/META-INF/semanticdb"
      s"Processed $howMany sources into semanticdb $what in $where"
    }
    def performanceOverheadMessage = {
      val computeMs = (timestampComputeFinished - timestampComputeStarted) / 1000000
      val persistMs = (timestampPersistFinished - timestampPersistStarted) / 1000000
      val semanticdbMs = computeMs + persistMs
      val totalMs = (timestampPersistFinished - timestampPluginCreated) / 1000000
      val overhead = s"$computeMs+$persistMs=${semanticdbMs}ms performance overhead"
      val pct = Math.floor(1.0 * semanticdbMs / totalMs * 100).toInt
      s"At the cost of $overhead ($pct% of compilation time)"
    }
    if (config.profiling.isOn) {
      println(createdSemanticdbsMessage)
      println(performanceOverheadMessage)
    }
  }

}
