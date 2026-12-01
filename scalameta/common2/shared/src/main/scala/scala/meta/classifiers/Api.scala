package scala.meta
package classifiers

// TODO: drop in a release that breaks binary compatibility
private[meta] trait Api {

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionClassifiable[T: Classifiable](x: T): XtensionClassifiable[T] =
    new XtensionClassifiable(x)

  class XtensionClassifiable[T: Classifiable](self: T) {
    private def ops = new ClassifierImplicits.XtensionClassifiable(self)

    type C[U] = Classifier[T, U]

    def is[U](implicit c: C[U]): Boolean = ops.is[U]
    def isNot[U](implicit c: C[U]): Boolean = ops.isNot[U]

    def isAnyOf(cs: C[_]*): Boolean = ops.isAnyOf(cs: _*)

    def isAny[U1, U2](implicit c1: C[U1], c2: C[U2]): Boolean = ops.isAny[U1, U2]

    def isAny[U1, U2, U3](implicit c1: C[U1], c2: C[U2], c3: C[U3]): Boolean = ops.isAny[U1, U2, U3]

    def isAny[U1, U2, U3, U4](implicit c1: C[U1], c2: C[U2], c3: C[U3], c4: C[U4]): Boolean = ops
      .isAny[U1, U2, U3, U4]
  }

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionOptionClassifiable[T: Classifiable](x: Option[T]): XtensionOptionClassifiable[T] =
    new XtensionOptionClassifiable(x)

  class XtensionOptionClassifiable[T: Classifiable](self: Option[T]) {

    private def ops = new ClassifierImplicits.XtensionOptionClassifiable(self)

    type C[U] = Classifier[T, U]

    def is[U](implicit c: C[U]): Boolean = ops.is[U]
    def isOpt[U](implicit c: C[U]): Boolean = ops.isOpt[U]

    def isAnyOf(cs: C[_]*): Boolean = ops.isAnyOf(cs: _*)
    def isAnyOfOpt(cs: C[_]*): Boolean = ops.isAnyOfOpt(cs: _*)

    def isAny[U1: C, U2: C]: Boolean = ops.isAny[U1, U2]
    def isAnyOpt[U1: C, U2: C]: Boolean = ops.isAnyOpt[U1, U2]

    def isAny[U1: C, U2: C, U3: C]: Boolean = ops.isAny[U1, U2, U3]
    def isAnyOpt[U1: C, U2: C, U3: C]: Boolean = ops.isAnyOpt[U1, U2, U3]

    def isAny[U1: C, U2: C, U3: C, U4: C]: Boolean = ops.isAny[U1, U2, U3, U4]
    def isAnyOpt[U1: C, U2: C, U3: C, U4: C]: Boolean = ops.isAnyOpt[U1, U2, U3, U4]

  }

}
