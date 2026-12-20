package scala.meta.tests
package transversers

import scala.meta.*
import scala.meta.tests.trees.ChildrenSuite

class TraverserSuite extends TreeSuiteBase {

  test("Traverser Ok") {
    val tree0 =
      q"""
      def foo(x: x)(x: Int) = x + x
      class C(x: x) {
        def bar(x: x) = ???
      }
    """
    val log = scala.collection.mutable.ListBuffer[String]()
    object traverser extends Traverser {
      override def apply(tree: Tree): Unit = {
        log += tree.toString.trim.replaceAll("\r\n?|\n", " ")
        super.apply(tree)
      }
    }
    traverser(tree0)
    assertEquals(
      log.mkString("", "\n", "\n").nl2lf,
      """|def foo(x: x)(x: Int) = x + x       class C(x: x) {         def bar(x: x) = ???       }
         |def foo(x: x)(x: Int) = x + x
         |foo
         |(x: x)(x: Int)
         |
         |(x: x)
         |x: x
         |x
         |x
         |(x: Int)
         |x: Int
         |x
         |Int
         |x + x
         |x
         |+
         |
         |x
         |x
         |class C(x: x) {         def bar(x: x) = ???       }
         |C
         |
         |def this(x: x)
         |
         |(x: x)
         |x: x
         |x
         |x
         |{         def bar(x: x) = ???       }
         |{         def bar(x: x) = ???       }
         |def bar(x: x) = ???
         |bar
         |(x: x)
         |
         |(x: x)
         |x: x
         |x
         |x
         |???
         |""".stripMargin,
    )
  }

  test("Traverser, transform and collect: fields not in the order of the source") {

    import dialects.Scala3Future

    val tree = ChildrenSuite.movedFields.parse[Stat].get
    val traversed = List.newBuilder[String]
    object traverser extends Traverser {
      override def apply(tree: Tree): Unit = {
        traversed += tree.structure
        super.apply(tree)
      }
    }
    traverser(tree)
    val transformed = List.newBuilder[String]
    tree.transform { case t =>
      transformed += t.structure
      t
    }
    val expected = tree.collect { case t => t.structure }
    assertEquals(traversed.result(), expected)
    assertEquals(transformed.result(), expected)
  }

  test("Traverser: an override that takes the trees of each list") {

    import dialects.Scala3

    val tree = "f(s\"a${b}c${d}\", <e>{g}</e>)".parse[Stat].get
    val log = List.newBuilder[String]
    object traverser extends Traverser {
      override def apply(trees: Iterable[Tree]): Unit = {
        log += trees.mkString("[", "] [", "]")
        super.apply(trees)
      }
    }
    traverser(tree)
    assertNoDiff(
      log.result().mkString("\n"),
      """|[s"a${b}c${d}"] [<e>{g}</e>]
         |[a] [c] []
         |[{b}] [{d}]
         |[b]
         |[d]
         |[<e>] [</e>]
         |[{g}]
         |[g]
         |""".stripMargin,
    )
  }

  test("Traverser: an interpolation with parts and args that do not match") {
    def traversed(parts: Int, args: Int): String = {
      val log = List.newBuilder[String]
      object traverser extends Traverser {
        override def apply(tree: Tree): Unit = {
          if (!tree.is[Term.Interpolate]) log += tree.toString
          super.apply(tree)
        }
      }
      val partTrees = List.tabulate(parts)(x => Lit.String(x.toString))
      val argTrees = List.tabulate(args)(x => Term.Name("a" + x))
      traverser(Term.Interpolate(Term.Name("s"), partTrees, argTrees))
      log.result().mkString(" ")
    }
    assertEquals(traversed(parts = 1, args = 2), """s "0" a0 a1""")
    assertEquals(traversed(parts = 3, args = 1), """s "0" "1" "2" a0""")
  }

}
