package scala.meta
package prettyprinters

// TODO: drop in a release that breaks binary compatibility
private[meta] trait Api {

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionShow[T](x: T): XtensionShow[T] = new XtensionShow(x)

  class XtensionShow[T](self: T) {
    private def ops = new PrettyprinterImplicits.XtensionShow(self)
    def show[Style[X] <: Show[X]](implicit style: Style[T]): String = ops.show[Style]
  }

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionSyntax[T](x: T)(implicit style: Syntax[T]): XtensionSyntax[T] = new XtensionSyntax(x)

  class XtensionSyntax[T](self: T)(implicit style: Syntax[T]) {
    private def ops = new PrettyprinterImplicits.XtensionSyntax[T](style(self).toString)
    def syntax: String = ops.syntax
  }

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionReprint[T](x: T)(implicit style: Reprint[T]): XtensionReprint[T] =
    new XtensionReprint(x)

  class XtensionReprint[T](self: T)(implicit style: Reprint[T]) {
    private def ops = new PrettyprinterImplicits.XtensionReprint(self)
    def reprint(withComments: Boolean = false, useOriginal: Boolean = false): String = ops
      .reprint(withComments = withComments, useOriginal = useOriginal)
  }

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionStructure[T](x: T)(implicit style: Structure[T]): XtensionStructure[T] =
    new XtensionStructure(x)

  class XtensionStructure[T](self: T)(implicit style: Structure[T]) {
    private def ops = new PrettyprinterImplicits.XtensionStructure[T](style(self).toString)
    def structure: String = ops.structure
  }

}
