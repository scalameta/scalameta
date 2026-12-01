package scala.meta
package prettyprinters

import scala.meta.internal.{CompanionStyle, NotGiven}

import scala.annotation.nowarn
import scala.language.implicitConversions

// TODO: drop with the classes of its implicits in a release that breaks binary compatibility
@nowarn("cat=unused-params")
private[meta] trait DeprecatedApi {
  this: Api =>

  @deprecated("import scala.meta.PrettyprinterImplicits._", ">4.17.4")
  implicit def XtensionShowDeprecated[T](self: T)(implicit
      noCompanion: NotGiven[CompanionStyle[T]],
      notImported: NotGiven[PrettyprinterImplicitsImport],
  ): XtensionShow[T] = new XtensionShow(self)

  @deprecated("import scala.meta.PrettyprinterImplicits._", ">4.17.4")
  implicit def XtensionSyntaxDeprecated[T](self: T)(implicit
      noCompanion: NotGiven[CompanionStyle[T]],
      notImported: NotGiven[PrettyprinterImplicitsImport],
      style: Syntax[T],
  ): XtensionSyntax[T] = new XtensionSyntax(self)

  @deprecated("import scala.meta.PrettyprinterImplicits._", ">4.17.4")
  implicit def XtensionReprintDeprecated[T](self: T)(implicit
      noCompanion: NotGiven[CompanionStyle[T]],
      notImported: NotGiven[PrettyprinterImplicitsImport],
      style: Reprint[T],
  ): XtensionReprint[T] = new XtensionReprint(self)

  @deprecated("import scala.meta.PrettyprinterImplicits._", ">4.17.4")
  implicit def XtensionStructureDeprecated[T](self: T)(implicit
      noCompanion: NotGiven[CompanionStyle[T]],
      notImported: NotGiven[PrettyprinterImplicitsImport],
      style: Structure[T],
  ): XtensionStructure[T] = new XtensionStructure(self)

}
