package scala.meta

import scala.meta.internal.{CompanionStyle, NotGiven}
import scala.meta.prettyprinters.{Reprint, Show, Structure, Syntax}

import scala.annotation.nowarn
import scala.language.implicitConversions

/** The extensions that print a value, if scalameta's companions do not provide them. */
@nowarn("cat=unused-params")
object PrettyprinterImplicits {

  // TODO: drop with `PrettyprinterImplicitsImport`
  implicit val prettyprinterImplicitsImport: prettyprinters.PrettyprinterImplicitsImport =
    prettyprinters.PrettyprinterImplicitsImport.instance

  class XtensionShow[T](private val self: T) extends AnyVal {
    def show[Style[X] <: Show[X]](implicit style: Style[T]): String = style(self).toString
  }

  implicit def XtensionShowImplicit[T](self: T)(implicit
      noCompanion: NotGiven[CompanionStyle[T]],
  ): XtensionShow[T] = new XtensionShow(self)

  class XtensionSyntax[T](private val text: String) extends AnyVal {
    def syntax: String = text
  }

  implicit def XtensionSyntaxImplicit[T](
      self: T,
  )(implicit noCompanion: NotGiven[CompanionStyle[T]], style: Syntax[T]): XtensionSyntax[T] =
    new XtensionSyntax(style(self).toString)

  class XtensionReprint[T](private val self: T) extends AnyVal {

    def reprint(withComments: Boolean = false, useOriginal: Boolean = false)(implicit
        style: Reprint[T],
    ): String = style(self, withComments = withComments, useOriginal = useOriginal)

  }

  implicit def XtensionReprintImplicit[T](
      self: T,
  )(implicit noCompanion: NotGiven[CompanionStyle[T]], style: Reprint[T]): XtensionReprint[T] =
    new XtensionReprint(self)

  class XtensionStructure[T](private val text: String) extends AnyVal {
    def structure: String = text
  }

  implicit def XtensionStructureImplicit[T](
      self: T,
  )(implicit noCompanion: NotGiven[CompanionStyle[T]], style: Structure[T]): XtensionStructure[T] =
    new XtensionStructure(style(self).toString)

}
