package scala.meta

import scala.meta.classifiers.{Classifiable, Classifier}
import scala.meta.internal.{CompanionClassifiable, NotGiven}

import scala.annotation.nowarn
import scala.language.implicitConversions

/** The extensions that classify a value, if scalameta's companions do not provide them. */
@nowarn("cat=unused-params")
object ClassifierImplicits {

  // TODO: drop with `ClassifierImplicitsImport`
  implicit val classifierImplicitsImport: classifiers.ClassifierImplicitsImport =
    classifiers.ClassifierImplicitsImport.instance

  class XtensionClassifiable[T](private val self: T) extends AnyVal {
    type C[U] = Classifier[T, U]

    def is[U](implicit c: C[U]): Boolean = c(self)
    def isNot[U](implicit c: C[U]): Boolean = !c(self)

    def isAnyOf(cs: C[_]*): Boolean = cs.exists(_(self))

    def isAny[U1, U2](implicit c1: C[U1], c2: C[U2]): Boolean = c1(self) || c2(self)

    def isAny[U1, U2, U3](implicit c1: C[U1], c2: C[U2], c3: C[U3]): Boolean = c1(self) ||
      c2(self) || c3(self)

    def isAny[U1, U2, U3, U4](implicit c1: C[U1], c2: C[U2], c3: C[U3], c4: C[U4]): Boolean =
      c1(self) || c2(self) || c3(self) || c4(self)
  }

  implicit def XtensionClassifiableImplicit[T](self: T)(implicit
      noCompanion: NotGiven[CompanionClassifiable[T]],
      classifiable: Classifiable[T],
  ): XtensionClassifiable[T] = new XtensionClassifiable(self)

  class XtensionOptionClassifiable[T](private val self: Option[T]) extends AnyVal {

    type C[U] = Classifier[T, U]

    def is[U](implicit c: C[U]): Boolean = self.exists(c.apply)
    def isOpt[U](implicit c: C[U]): Boolean = self.forall(c.apply)

    def isAnyOf(cs: C[_]*): Boolean = self.exists(new XtensionClassifiable(_).isAnyOf(cs: _*))
    def isAnyOfOpt(cs: C[_]*): Boolean = self.forall(new XtensionClassifiable(_).isAnyOf(cs: _*))

    def isAny[U1: C, U2: C]: Boolean = self.exists(new XtensionClassifiable(_).isAny[U1, U2])
    def isAnyOpt[U1: C, U2: C]: Boolean = self.forall(new XtensionClassifiable(_).isAny[U1, U2])

    def isAny[U1: C, U2: C, U3: C]: Boolean = self
      .exists(new XtensionClassifiable(_).isAny[U1, U2, U3])
    def isAnyOpt[U1: C, U2: C, U3: C]: Boolean = self
      .forall(new XtensionClassifiable(_).isAny[U1, U2, U3])

    def isAny[U1: C, U2: C, U3: C, U4: C]: Boolean = self
      .exists(new XtensionClassifiable(_).isAny[U1, U2, U3, U4])
    def isAnyOpt[U1: C, U2: C, U3: C, U4: C]: Boolean = self
      .forall(new XtensionClassifiable(_).isAny[U1, U2, U3, U4])

  }

  implicit def XtensionOptionClassifiableImplicit[T](self: Option[T])(implicit
      noCompanion: NotGiven[CompanionClassifiable[T]],
      classifiable: Classifiable[T],
  ): XtensionOptionClassifiable[T] = new XtensionOptionClassifiable(self)

}
