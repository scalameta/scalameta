package scala.meta
package classifiers

import scala.meta.internal.{CompanionClassifiable, NotGiven}

import scala.annotation.nowarn
import scala.language.implicitConversions

// TODO: drop with the classes of its implicits in a release that breaks binary compatibility
@nowarn("cat=unused-params")
private[meta] trait DeprecatedApi {
  this: Api =>

  @deprecated("import scala.meta.ClassifierImplicits._", ">4.17.4")
  implicit def XtensionClassifiableDeprecated[T](self: T)(implicit
      noCompanion: NotGiven[CompanionClassifiable[T]],
      notImported: NotGiven[ClassifierImplicitsImport],
      classifiable: Classifiable[T],
  ): XtensionClassifiable[T] = new XtensionClassifiable(self)

  @deprecated("import scala.meta.ClassifierImplicits._", ">4.17.4")
  implicit def XtensionOptionClassifiableDeprecated[T](self: Option[T])(implicit
      noCompanion: NotGiven[CompanionClassifiable[T]],
      notImported: NotGiven[ClassifierImplicitsImport],
      classifiable: Classifiable[T],
  ): XtensionOptionClassifiable[T] = new XtensionOptionClassifiable(self)

}
