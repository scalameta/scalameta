package scala.meta.tests.transversers

import scala.meta.*
import scala.meta.tests.TreeSuiteBase
import scala.meta.tests.trees.ChildrenSuite

class TransformerSuite extends TreeSuiteBase {

  test("Transformer Ok") {
    val tree0 =
      q"""
      def foo(x: x)(x: Int) = x + x + 1
      class C(x: x) {
        def bar(x: x) = ???
      }
    """
    val tree1 = tree0.transform {
      case Term.Name("x") => Term.Name("y")
      case Type.Name("x") => Type.Name("y")
    }
    assertEquals(
      tree1.toString,
      """|{
         |  def foo(y: y)(y: Int) = y + y + 1
         |  class C(y: y) { def bar(y: y) = ??? }
         |}""".stripMargin.lf2nl,
    )
  }

  test("Transformer Fail") {
    val tree0 =
      q"""
      def foo(x: x)(x: Int) = x + x
      class C(x: x) {
        def bar(x: x) = ???
      }
    """
    intercept[UnsupportedOperationException](tree0.transform { case t if t.toString == "x" => q"y" })
  }

  test("Tree.transform") {
    val tree0: Tree = q"x + y"
    val tree1 = tree0.transform { case Term.Name(s) => Term.Name(s + s) }
    assertEquals(tree1.toString, "xx ++ yy")
    assertEquals(tree1.origin.inputOpt, tree0.origin.inputOpt)
  }

  test("dotty-derives-transform") {

    import dialects.Scala3

    val before = "case class Node(name: String) extends Tree derives a.b.OldName { def a = 1 }"
    val after = "case class Node(name: String) extends Tree derives a.b.NewName { def a = 1 }"

    val beforeTree = before.parse[Source].get

    val afterTree = beforeTree.transform { case Type.Name("OldName") => Type.Name("NewName") }

    assertEquals(afterTree.toString, after)
    assertEquals(afterTree.origin.inputOpt, beforeTree.origin.inputOpt)
  }

  test("transform: fields not in the order of the source") {

    import dialects.Scala3Future

    def structures(tree: Tree) = tree.collect { case t => t.structure }
    val code = ChildrenSuite.movedFields
    val obtained = code.parse[Stat].get.transform {
      case Term.Name("x") => Term.Name("xx")
      case Type.Name("X") => Type.Name("XX")
    }
    val expected = code.replaceAll("\\b[xX]\\b", "$0$0").parse[Stat].get
    assertEquals(structures(obtained), structures(expected))
  }

  test("transform: an interpolation with parts and args that do not match") {
    def check(parts: Int, args: Int) = {
      def tree(suffix: String) = Term.Interpolate(
        Term.Name("s"),
        List.tabulate(parts)(x => Lit.String(s"$x$suffix")),
        List.tabulate(args)(x => Term.Name(s"a$x$suffix")),
      )
      val obtained = tree("").transform {
        case Term.Name(x) if x != "s" => Term.Name(x + "b")
        case Lit.String(x) => Lit.String(x + "b")
      }
      assertEquals(obtained.structure, tree("b").structure)
    }
    check(parts = 1, args = 2)
    check(parts = 3, args = 1)
  }

  test("transform: a comment after the first of three alternatives") {
    val code =
      """|a match {
         |  case Foo(x) // one
         |    | Bar(y) // two
         |    | Baz(z) => b
         |}""".stripMargin
    val tree = code.parse[Stat].get.transform { case Term.Name("Foo") => Term.Name("Foo1") }
    assertEquals(tree.reprint.nl2lf, code.replace("Foo", "Foo1"))
  }

  test("transform: a replacement with a matchable child") {
    val tree = q"a".transform {
      case Term.Name("a") => q"f(b)"
      case Term.Name("b") => Term.Name("c")
    }
    assertEquals(tree.toString, "f(c)")
  }

  test("replaceSubtree: a replacement with a matchable child") {
    val transformer = new Transformer {
      override protected def replaceSubtree(node: Tree): Tree = node match {
        case Term.Name("a") => q"f(b)"
        case _ => null
      }
    }
    assertEquals(transformer.transform(q"a").toString, "f(b)")
  }

  test("replaceSubtree: a replacement that matches itself") {
    val transformer = new Transformer {
      override protected def replaceSubtree(node: Tree): Tree = node match {
        case name @ Term.Name("b") => q"function($name)"
        case _ => null
      }
    }
    assertEquals(transformer.transform(q"a + b").toString, "a + function(b)")
  }

  test("#1200") {
    var i = 0
    val fn: PartialFunction[Tree, Tree] = {
      case q"A" if {
            i += 1
            i < 2
          } => q"B"
    }
    i = 0
    q"A".transform(fn)
  }

}
