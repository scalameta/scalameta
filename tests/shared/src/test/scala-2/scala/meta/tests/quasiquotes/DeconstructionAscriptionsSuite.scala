package scala.meta.tests
package quasiquotes

import scala.meta.*
import scala.meta.dialects.Scala211

import scala.reflect.ClassTag

// Deconstructon ascription is a Scala 2 only feature for now,
// so part of the shared SuccessSuite was moved to this Scala 2 only suite
class DeconstructionAscriptionsSuite extends TreeSuiteBase {

  test("deconstruction ascriptions") {
    val q"foo(..${xs: List[Term]})" = q"foo(x, y)"
    assertEquals(xs.toString, "List(x, y)")
    val q"foo(...${xss: List[List[Term]]})" = q"foo(x, y)"
    assertEquals(xss.toString, "List(List(x, y))")
    val q"var foo = ${x: Term}" = q"var foo = x"
    assertEquals(x.toString, "x")
  }

  test("case q\"foo({x: Int})\"")(q"foo(42)" match {
    case q"$foo(${x: Int})" =>
      assertTree(foo)(tname("foo"))
      assertEquals(x, 42)
  })

  test("1 q\"foo(x, ..ys, z)\"") {
    val q"foo($x, ..$ys, $z)" = q"foo(1, 2, 3)"
    assertTree(x)(int(1))
    assertEquals(ys.toString, "List(2)")
    assertTrees(ys*)(int(2))
    assertTree(z)(int(3))
  }

  test("2 q\"name.this.id\"") {
    val name = q"A"
    val x = q"B"
    // inconsistency with the test above planned, since Name can't be constructed directly
    assertTree(q"$name.this.$x")(Term.Select(Term.This(tname("A")), tname("B")))
  }

  test("1 val q\"def x = {body: Int}\"") {
    val q"def x = ${body: Int}" = q"def x = 42"
    assertEquals(body, 42)
  }

  test("case q\"foo({x: Int}, ..ys, z)\"")(q"foo(1, 2, 3)" match {
    case q"$_(${x: Int}, ..$y, $z)" =>
      assertEquals(x, 1)
      assertEquals(y.map(_.structure), List("Lit.Int(2)"))
      assertTree(z)(int(3))
  })

  test("a list of literals, and a statement of another kind") {
    val res = q"{ 1; a; 2 }" match {
      case q"{ ..${xs: List[Int]} }" => xs
      case _ => Nil
    }
    assertEquals(res, List(1, 2))
  }

  test("a list of a type parameter") {
    def load[T <: Stat](tree: Tree): List[Stat] = tree match {
      case q"{ ..${xs: List[T]} }" => xs
      case _ => Nil
    }
    assertEquals(load[Term.Name](q"{ 1; a }").map(_.syntax), List("1", "a"))
  }

  test("a list of a type parameter with a ClassTag") {
    def load[T <: Stat: ClassTag](tree: Tree): List[String] = tree match {
      case q"{ ..${xs: List[T]} }" => xs.map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load[Term.Name](q"{ a; b }"), List("a", "b"))
    assertEquals(load[Term.Name](q"{ 1; a }"), List("no match"))
  }

  test("a list of names, after another argument") {
    def load(tree: Tree): List[String] = tree match {
      case q"f(1, ..${args: List[Term.Name]})" => args.map(_.value)
      case _ => List("no match")
    }
    assertEquals(load(q"f(1, a, b)"), List("a", "b"))
    assertEquals(load(q"f(1, a, 2)"), List("no match"))
  }

  test("a list of terms, and a definition") {
    def load(tree: Tree): List[String] = tree match {
      case q"{ ..${terms: List[Term]} }" => terms.map(_.syntax)
      case q"{ ..${stats: List[Stat]} }" => "stats" +: stats.map(_.syntax)
    }
    assertEquals(load(q"{ a; 1 }"), List("a", "1"))
    assertEquals(load(q"{ a; val b = 1 }"), List("stats", "a", "val b = 1"))
  }

  test("a list of annotations") {
    def load(tree: Tree): List[String] = tree match {
      case q"..${annots: List[Mod.Annot]} def f = x" => annots.map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a @b def f = x"), List("@a", "@b"))
    assertEquals(load(q"@a final def f = x"), List("no match"))
  }

  test("an option of a type name") {
    def load(tree: Tree): String = tree match {
      case q"def f: ${tpe: Option[Type.Name]} = x" => (tpe: Option[Tree]).toString
      case _ => "no match"
    }
    assertEquals(load(q"def f = x"), "None")
    assertEquals(load(q"def f: A = x"), "Some(A)")
    assertEquals(load(q"def f: A[B] = x"), "no match")
  }

  test("an option of a type parameter") {
    def load[T <: Type](tree: Tree): String = tree match {
      case q"def f: ${tpe: Option[T]} = x" => (tpe: Option[Tree]).toString
      case _ => "no match"
    }
    assertEquals(load[Type.Name](q"def f: A[B] = x"), "Some(A[B])")
  }

  test("an option of a type parameter with a ClassTag") {
    def load[T <: Type: ClassTag](tree: Tree): String = tree match {
      case q"def f: ${tpe: Option[T]} = x" => (tpe: Option[Tree]).toString
      case _ => "no match"
    }
    assertEquals(load[Type.Name](q"def f: A = x"), "Some(A)")
    assertEquals(load[Type.Name](q"def f: A[B] = x"), "no match")
  }

}
