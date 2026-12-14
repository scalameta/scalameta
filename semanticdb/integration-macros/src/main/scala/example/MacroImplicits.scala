package example

import scala.language.experimental.macros
import scala.language.implicitConversions
import scala.reflect.macros.{blackbox, whitebox}

/** implicits that def macros supply, and code that takes them */
object MacroImplicits {

  trait Black[T]

  object Black {
    implicit def gen[T]: Black[T] = macro blackImpl[T]
  }

  trait White[T]

  object White {
    implicit def gen[T]: White[T] = macro whiteImpl[T]
  }

  class Nested[T]

  object Nested {
    implicit def gen[T](implicit b: Black[T]): Nested[T] = macro nestedImpl[T]
  }

  trait Plain[T]

  object Plain {
    implicit def gen[T](implicit b: Black[T]): Plain[T] = null
  }

  trait Fwd[T]

  object Fwd {
    implicit def gen[T]: Fwd[T] = macro fwdImpl[T]
    def make[T]: Fwd[T] = macro makeImpl[T]
  }

  object Views {

    class Viewed(x: Int) {
      def viewed = x
    }

    implicit def toViewed(x: Int)(implicit b: Black[Int]): Viewed = new Viewed(x)

  }

  class Box[T: scala.reflect.ClassTag]

  abstract class Tagged[T](implicit t: scala.reflect.ClassTag[T])

  object Tagged {
    implicit def gen[T]: Tagged[T] = macro taggedImpl[T]
  }

  def blackImpl[T: c.WeakTypeTag](c: blackbox.Context): c.Tree = {
    import c.universe.*
    q"new _root_.example.MacroImplicits.Black[${weakTypeOf[T]}] {}"
  }

  // an anonymous class, as shapeless and Magnolia expand to
  def whiteImpl[T: c.WeakTypeTag](c: whitebox.Context): c.Tree = {
    import c.universe.*
    q"new _root_.example.MacroImplicits.White[${weakTypeOf[T]}] {}"
  }

  def nestedImpl[T: c.WeakTypeTag](c: whitebox.Context)(b: c.Tree): c.Tree = {
    import c.universe.*
    q"new _root_.example.MacroImplicits.Nested[${weakTypeOf[T]}]"
  }

  def fwdImpl[T: c.WeakTypeTag](c: whitebox.Context): c.Tree = {
    import c.universe.*
    q"_root_.example.MacroImplicits.Fwd.make[${weakTypeOf[T]}]"
  }

  def makeImpl[T: c.WeakTypeTag](c: blackbox.Context): c.Tree = {
    import c.universe.*
    q"new _root_.example.MacroImplicits.Fwd[${weakTypeOf[T]}] {}"
  }

  def taggedImpl[T: c.WeakTypeTag](c: blackbox.Context): c.Tree = {
    import c.universe.*
    q"new _root_.example.MacroImplicits.Tagged[${weakTypeOf[T]}] {}"
  }

}
