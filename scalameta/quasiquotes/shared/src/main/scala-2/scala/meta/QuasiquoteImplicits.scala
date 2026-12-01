package scala.meta

import scala.language.implicitConversions

object QuasiquoteImplicits extends quasiquotes.Api {

  implicit def XtensionQuasiquoteTermImplicit(self: StringContext): XtensionQuasiquoteTerm =
    new XtensionQuasiquoteTerm(self)

  implicit def XtensionQuasiquoteTermParamImplicit(
      self: StringContext,
  ): XtensionQuasiquoteTermParam = new XtensionQuasiquoteTermParam(self)

  implicit def XtensionQuasiquoteTypeImplicit(self: StringContext): XtensionQuasiquoteType =
    new XtensionQuasiquoteType(self)

  implicit def XtensionQuasiquoteTypeParamImplicit(
      self: StringContext,
  ): XtensionQuasiquoteTypeParam = new XtensionQuasiquoteTypeParam(self)

  implicit def XtensionQuasiquoteCaseOrPatternImplicit(
      self: StringContext,
  ): XtensionQuasiquoteCaseOrPattern = new XtensionQuasiquoteCaseOrPattern(self)

  implicit def XtensionQuasiquoteInitImplicit(self: StringContext): XtensionQuasiquoteInit =
    new XtensionQuasiquoteInit(self)
  implicit def XtensionQuasiquoteSelfImplicit(self: StringContext): XtensionQuasiquoteSelf =
    new XtensionQuasiquoteSelf(self)
  implicit def XtensionQuasiquoteTemplateImplicit(self: StringContext): XtensionQuasiquoteTemplate =
    new XtensionQuasiquoteTemplate(self)
  implicit def XtensionQuasiquoteModImplicit(self: StringContext): XtensionQuasiquoteMod =
    new XtensionQuasiquoteMod(self)

  implicit def XtensionQuasiquoteEnumeratorImplicit(
      self: StringContext,
  ): XtensionQuasiquoteEnumerator = new XtensionQuasiquoteEnumerator(self)

  implicit def XtensionQuasiquoteImporterImplicit(self: StringContext): XtensionQuasiquoteImporter =
    new XtensionQuasiquoteImporter(self)
  implicit def XtensionQuasiquoteImporteeImplicit(self: StringContext): XtensionQuasiquoteImportee =
    new XtensionQuasiquoteImportee(self)
  implicit def XtensionQuasiquoteSourceImplicit(self: StringContext): XtensionQuasiquoteSource =
    new XtensionQuasiquoteSource(self)

}
