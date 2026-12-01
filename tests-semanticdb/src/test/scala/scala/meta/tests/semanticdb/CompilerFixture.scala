package scala.meta.tests.semanticdb

import scala.meta.interactive.InteractiveSemanticdb

import scala.tools.nsc.interactive.Global

import munit.Fixture

/** a presentation compiler, started when a test first uses it and shut down after the suite */
class CompilerFixture(scalacOptions: String*) extends Fixture[Global]("compiler") {

  private var compiler: Global = _

  override def apply(): Global = {
    if (compiler eq null) compiler = InteractiveSemanticdb.newCompiler(scalacOptions.toList)
    compiler
  }

  override def afterAll(): Unit = if (compiler ne null) compiler.askShutdown()

}
