package scala.meta

import scala.meta.internal.quasiquotes.*

object QuasiquoteImplicits {

  // TODO: drop with `QuasiquoteImplicitsImport`
  implicit val quasiquoteImplicitsImport: quasiquotes.QuasiquoteImplicitsImport =
    quasiquotes.QuasiquoteImplicitsImport.instance

  implicit object QuasiquoteExtensions {

    // apply methods
    extension (inline sc: StringContext) {

      transparent inline def q(inline args: Any*): Tree =
        ${ ReificationMacros.statImpl('sc, 'args) }
      transparent inline def param(inline args: Any*): Term.Param =
        ${ ReificationMacros.termParamImpl('sc, 'args) }
      transparent inline def t(inline args: Any*): Type =
        ${ ReificationMacros.typeImpl('sc, 'args) }
      transparent inline def tparam(inline args: Any*): Type.Param =
        ${ ReificationMacros.typeParamImpl('sc, 'args) }
      transparent inline def p(inline args: Any*): Tree =
        ${ ReificationMacros.caseOrPatternImpl('sc, 'args) }
      transparent inline def init(inline args: Any*): Init =
        ${ ReificationMacros.initImpl('sc, 'args) }
      transparent inline def self(inline args: Any*): Self =
        ${ ReificationMacros.selfImpl('sc, 'args) }
      transparent inline def template(inline args: Any*): Template =
        ${ ReificationMacros.templateImpl('sc, 'args) }
      transparent inline def mod(inline args: Any*): Mod =
        ${ ReificationMacros.modImpl('sc, 'args) }
      transparent inline def enumerator(inline args: Any*): Enumerator =
        ${ ReificationMacros.enumeratorImpl('sc, 'args) }
      transparent inline def importer(inline args: Any*): Importer =
        ${ ReificationMacros.importerImpl('sc, 'args) }
      transparent inline def importee(inline args: Any*): Importee =
        ${ ReificationMacros.importeeImpl('sc, 'args) }
      transparent inline def source(inline args: Any*): Source =
        ${ ReificationMacros.sourceImpl('sc, 'args) }

    }

    // unapply methods
    extension (stringContext: scala.StringContext)

      @annotation.compileTimeOnly("Use q\"...\" string interpolation.")
      def q: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use param\"...\" string interpolation.")
      def param: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use t\"...\" string interpolation.")
      def t: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use tparam\"...\" string interpolation.")
      def tparam: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use p\"...\" string interpolation.")
      def p: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use init\"...\" string interpolation.")
      def init: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use self\"...\" string interpolation.")
      def self: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use template\"...\" string interpolation.")
      def template: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use mod\"...\" string interpolation.")
      def mod: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use enumerator\"...\" string interpolation.")
      def enumerator: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use importer\"...\" string interpolation.")
      def importer: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use importee\"...\" string interpolation.")
      def importee: quasiquotes.QuasiquoteUnapply = ???

      @annotation.compileTimeOnly("Use source\"...\" string interpolation.")
      def source: quasiquotes.QuasiquoteUnapply = ???

    extension (inline sc: quasiquotes.QuasiquoteUnapply)
      transparent inline def unapply(scrutinee: Any): Any =
        ${ ReificationMacros.unapplyImpl('sc, 'scrutinee) }

  }

}
