package scala.meta.internal.bench

import scala.meta.*
import scala.meta.internal.prettyprinters.TreeSyntax

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

/**
 * Benchmarks for the printers on a large parsed file. The reprints ignore the original text.
 *
 * {{{
 * sbt 'bench2_13/Jmh/run -wi 5 -i 10 -f1 -t1 -prof gc ".*PrinterBenchmark.*"'
 * }}}
 */
@State(Scope.Benchmark) @Warmup(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@BenchmarkMode(Array(Mode.AverageTime)) @OutputTimeUnit(TimeUnit.MILLISECONDS)
class PrinterBenchmark {
  import dialects.Scala213

  var tree: Source = _

  @Setup
  def setup(): Unit =
    tree = scala.io.Source.fromInputStream(getClass.getResourceAsStream("/GenJSCode.scala"))("UTF-8")
      .mkString.parse[Source].get

  @Benchmark
  def reprint(): String = TreeSyntax.reprint(tree).toString

  @Benchmark
  def reprintWithoutComments(): String = TreeSyntax.reprint(tree, comments = false).toString

  @Benchmark
  def structure(): String = tree.structure

}
