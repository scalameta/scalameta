package scala.meta.tests
package trees

import scala.meta.*
import scala.meta.dialects.Scala211
import scala.meta.internal.trees.InternalTree.XtensionTreeLike
import scala.meta.tests.parsers.ParseSuite

import scala.reflect.ClassTag

class ChildrenSuite extends ParseSuite {

  import ChildrenSuite.*

  test("Template.children") {
    val tree = stat(
      """|
         |class Foo {
         |  import bar.baz.one
         |  import bar.baz.two
         |}
         |""".stripMargin,
    )
    assertEquals(tree.children.length, 4)
    assertEquals(tree.children(0).productPrefix, "Type.Name")
    assertEquals(tree.children(1).productPrefix, "Type.ParamClause")
    assertEquals(tree.children(2).productPrefix, "Ctor.Primary")
    assertEquals(tree.children(3).productPrefix, "Template")
  }

  test("derives-in-children") {
    val source =
      """|
         |class Foo derives A[T], B[T] {  }
         |""".stripMargin
    val tree = source.parseWith[Stat](dialects.Scala3).get
    val containsBinaryCompatFields = tree.hasChild {
      case t: Template => t.hasChild(c => c.is[Type.Apply] && c.toString == "A[T]")
      case _ => false
    }
    assert(
      containsBinaryCompatFields,
      "Binary compatible fields should be contained in the children method",
    )
  }

  test("lastChild: past an empty option, an empty list, and with no children") {
    val tree = stat(
      """|class A[T](x: Int = 1)(y: Int) extends B {
         |  def f(z: Int): Unit = new D
         |  x match { case 1 => 2 }
         |}
         |""".stripMargin,
    )
    tree.collect { case t => t }
      .foreach(t => assertEquals(t.lastChild, t.children.lastOption.orNull, t.structure))
  }

  test("children: of a parsed tree, with fields not in the order of the source") {
    val obtained = stat(movedFields)(dialects.Scala3Future).collect {
      case t @ (_: Term.If | _: Term.Match | _: Term.ArgClause | _: Term.ParamClause | _: Template |
          _: Defn.Type | _: Type.BoundsAlias | _: Type.TypedParam | _: Term.Interpolate |
          _: Pat.Interpolate | _: Term.Xml | _: Pat.Xml) => t
      case t: Type.Bounds if t.view.nonEmpty => t
    }.map(t => t.children.map(_.text).mkString(t.productPrefix + " [", "] [", "]"))
    assertNoDiff(
      obtained.mkString("\n"),
      """|Term.If [inline] [x] [a] [b]
         |Term.Match [inline] [x] [{ case a => b }]
         |Term.ArgClause [using] [x] [a]
         |Term.ParamClause [using] [x: A] [b: B]
         |Term.ParamClause [implicit] [x: A] [b: B]
         |Term.ArgClause [{ implicit x => a }]
         |Term.ParamClause [implicit] [implicit x]
         |Template [X] [B] [C] [{ d }]
         |Template [X] [B] []
         |Defn.Type [A] [] [<: X] [B]
         |Defn.Type [A] [] [] [X]
         |Type.Bounds [X] [B]
         |Type.BoundsAlias [X] [a]
         |Defn.Type [A] [] [] [(erased a: X) => B]
         |Type.TypedParam [erased] [a] [X]
         |Term.Interpolate [s] [a] [{x}] [b] [{c}] []
         |Term.Match [a] [{ case s"b${x}c${d}" => e }]
         |Pat.Interpolate [s] [b] [x] [c] [d] []
         |Term.Xml [<b>] [{x}] [</b>]
         |Term.Match [a] [{ case <b>{x}</b> => c }]
         |Pat.Xml [<b>] [x] [</b>]
         |""".stripMargin,
    )
  }

  test("children: of a parsed type with captures") {
    val obtained = List(
      "type A = B^{c}",
      "type A = B ->{c} C",
      "type A = B^",
      "type A = (B -> C)^{c}",
      "def f(a: ->{c} B): C",
    ).map(
      stat(_)(dialects.Scala3Future).collect { case t: Type.Capturing => t }.head.children
        .map(_.text).mkString("[", "] [", "]"),
    )
    assertNoDiff(
      obtained.mkString("\n"),
      """|[B] [{c}]
         |[B ->{c} C] [{c}]
         |[B] []
         |[B -> C] [{c}]
         |[->{c} B] [{c}]
         |""".stripMargin,
    )
  }

  test("children: of a tree without positions") {
    def tree = stat(movedFields)(dialects.Scala3Future)
    val bare = tree.withOriginRecursive(trees.Origin.DialectOnly(dialects.Scala3Future))
    def childrenOfEach(tree: Tree) = tree.collect { case t => t.children.map(_.structure) }
    assertEquals(childrenOfEach(bare), childrenOfEach(tree))
  }

  test("children: of an if from a copy, and from a builder") {
    val tree = stat("inline if a then b else c")(dialects.Scala3Future).asInstanceOf[Term.If]
    val copied = tree.copy(thenp = Term.Name("d"))
    assertEquals(copied.children.mkString(" "), "inline a d c")
    val built = tree.toBuilder.thenp(Term.Name("d")).result()
    assertEquals(built.children.mkString(" "), "inline a d c")
  }

  test("children: of a select match and a sub-match, with a modifier") {
    def cases = List(Case(Pat.Wildcard(), None, Term.Name("b")))
    def children(tree: Tree) = tree.children.map(_.productPrefix).mkString(" ")
    val selectMatch = Term.SelectMatch(Term.Name("a"), cases, List(Mod.Inline()))
    assertEquals(children(selectMatch), "Mod.Inline Term.Name Term.CasesBlock")
    val subMatch = Term.SubMatch(Term.Name("a"), cases, List(Mod.Inline()))
    assertEquals(children(subMatch), "Mod.Inline Term.Name Term.CasesBlock")
  }

  test("children: of a quasiquote, with a tree from another input") {
    val body = "B => C".parse[Type].get
    assertEquals(q"type A = $body".children.map(_.toString), List("A", "", "", "B => C"))
  }

  test("children: of an interpolation with parts and args that do not match") {
    def children(parts: Int, args: Int): String = {
      val partTrees = List.tabulate(parts)(x => Lit.String(x.toString))
      val argTrees = List.tabulate(args)(x => Term.Name("a" + x))
      Term.Interpolate(Term.Name("s"), partTrees, argTrees).children.mkString(" ")
    }
    assertEquals(children(parts = 1, args = 2), """s "0" a0 a1""")
    assertEquals(children(parts = 3, args = 1), """s "0" a0 "1" "2"""")
  }

  test("childrenCount and each lookup of a child: with fields not in the order of the source") {
    val all = stat(movedFields)(dialects.Scala3Future).collect { case t => t }
    all.foreach { t =>
      val children = t.children
      assertEquals(t.childrenCount, children.length, t.structure)
      assertEquals(t.lastChild, children.lastOption.orNull, t.structure)
      def check(pred: Tree => Boolean) = {
        val matching = children.filter(pred)
        assertEquals(t.findChild(pred), matching.headOption.orNull, t.structure)
        assertEquals(t.findLastChild(pred), matching.lastOption.orNull, t.structure)
      }
      check(_.is[Mod])
      check(_.is[Type])
      check(_.is[Term.Name])
      check(_.is[Lit.String])
      check(_.text.isEmpty)
      check(_.text.length > 1)
    }
  }

  test("findChild: in each kind of field, and with no match") {
    val tree = stat(
      """|class A[T](x: Int = 1)(y: Int) extends B {
         |  def f(z: Int): Unit = new D
         |  x match { case 1 => 2 }
         |}
         |""".stripMargin,
    )
    def check(pred: Tree => Boolean) = tree.collect { case t => t }
      .foreach(t => assertEquals(t.findChild(pred), t.children.find(pred).orNull, t.structure))
    check(_ => true)
    check(_ => false)
    check(_.is[Term.Name])
    check(_.is[Term.Param])
    check(_.is[Stat])
  }

  test("allElems: the elements of each block, in order") {
    def elems[T <: Tree.Block: ClassTag](tree: Tree): List[String] = tree.collect { case t: T => t }
      .head.allElems.map(_.syntax)
    val scala3 = dialects.Scala3
    val obtained = List(
      elems[Term.Block](term("{ a; b }")),
      elems[Term.CasesBlock](term("x match { case 1 => a; case 2 => b }")),
      elems[Term.EnumeratorsBlock](term("for (x <- xs; if p) yield x")),
      elems[Type.Block](term("'[ type t = Int; List[t] ]")(scala3)),
      elems[Type.CasesBlock](
        stat(
          """|type T = X match {
             |  case Int => A
             |  case _ => B
             |}
             |""".stripMargin,
        )(scala3),
      ),
      elems[Stat.Block](stat("type T = A { def f: Int; def g: Int }")),
      elems[Pkg.Body](source("package a { class B; class C }")),
      elems[Ctor.Block](stat("class A { def this(x: Int) = { this(); f } }")),
      elems[Template.Body](stat("class A { self => f }")),
      elems[Template.Body](stat("class A { f; g }")),
      elems[Source](source("class A; class B")),
    )
    val expected = List(
      List("a", "b"),
      List("case 1 => a;", "case 2 => b"),
      List("x <- xs", "if p"),
      List("type t = Int", "List[t]"),
      List("case Int => A", "case _ => B"),
      List("def f: Int", "def g: Int"),
      List("class B", "class C"),
      List("this()", "f"),
      List("self =>", "f"),
      List("f", "g"),
      List("class A", "class B"),
    )
    assertEquals(obtained, expected)
  }

}

object ChildrenSuite {

  /** Code for each class with a field that is not in the order of the source. */
  val movedFields =
    """|{
       |  inline if x then a else b
       |  inline x match { case a => b }
       |  f(using x, a)
       |  def f(using x: A, b: B) = c
       |  def f(implicit x: A, b: B) = c
       |  f { implicit x => a }
       |  class A extends X derives B, C { d }
       |  class A extends X derives B
       |  type A <: X = B
       |  type A = X
       |  def f[A <% X : B] = c
       |  def f[A: {X as a}] = b
       |  type A = (erased a: X) => B
       |  s"a${x}b${c}"
       |  a match { case s"b${x}c${d}" => e }
       |  val a = <b>{x}</b>
       |  a match { case <b>{x}</b> => c }
       |}
       |""".stripMargin

}
