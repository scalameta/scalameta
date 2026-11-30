package scala.meta

package object metacp {

  private[meta] implicit class ImplicitStringOps(private val self: String) extends AnyVal {

    def toIntOption: Option[Int] =
      try Some(self.toInt)
      catch { case _: NumberFormatException => None }

  }

}
