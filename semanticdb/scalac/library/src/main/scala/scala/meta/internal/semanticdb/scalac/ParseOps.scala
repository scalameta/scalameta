package scala.meta.internal.semanticdb.scalac

import scala.meta.parsers._

import scala.{meta => m}

trait ParseOps {
  self: SemanticdbOps =>

  implicit class XtensionCompilationUnitSource(unit: g.CompilationUnit) {
    def toSource: m.Source = toSource(None)

    def toSource(explicitDialect: Option[m.Dialect]): m.Source = {
      val dialect = explicitDialect.orElse(m.Dialect.standards.get(language))
        .getOrElse(sys.error(s"unsupported dialect $language"))

      unit.source.toInput.parseWith[m.Source](dialect).get
    }

  }

}
