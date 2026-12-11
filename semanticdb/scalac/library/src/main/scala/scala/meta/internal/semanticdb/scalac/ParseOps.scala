package scala.meta.internal.semanticdb.scalac

import scala.meta.parsers.*

import scala.meta as m

trait ParseOps {
  self: SemanticdbOps =>

  implicit class XtensionCompilationUnitSource(unit: g.CompilationUnit) {
    def toSource: m.Source = toSource(None)

    def toSource(explicitDialect: Option[m.Dialect]): m.Source = {
      val dialect = explicitDialect.orElse(m.Dialect.standards.get(language))
        .getOrElse(sys.error(s"unsupported dialect $language"))

      toInput(unit.source).parseWith[m.Source](dialect).get
    }

  }

}
