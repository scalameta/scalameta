package scala.meta.tests

package quasiquotes

import scala.meta.*
import scala.meta.dialects.Scala3

class Scala3SpecificSuccessSuite extends TreeSuiteBase {

  test("multiline - parse when not inlined") {
    def foo(name: Type.Name) =
      q"""
        class $name:
          val a: Int = 1
      """
    assertPositions(
      foo(Type.Name("AAA")),
      """|<?>Defn.Class class AAA { val a: Int = 1 }</?> [0:...class `{$}name`:...:57)
         |<tparamClause>Type.ParamClause         class `{$}name`@@:</tparamClause> [24::24)
         |<ctor>Ctor.Primary         class `{$}name`@@:</ctor> [24::24)
         |<templ>Template { val a: Int = 1 }</templ> [24<:...>50)
         |<body>Template.Body { val a: Int = 1 }</body> [24<:...>50)
         |<stats0>Defn.Val val a: Int = 1</stats0> [36:val a: Int = 1:50)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("multiline - parse when inlined") {
    inline def foo(name: Type.Name) =
      q"""
        class $name:
          val a: Int = 1
      """
    assertPositions(
      foo(Type.Name("AAA")),
      """|<?>Defn.Class class AAA { val a: Int = 1 }</?> [0:...class `{$}name`:...:57)
         |<tparamClause>Type.ParamClause         class `{$}name`@@:</tparamClause> [24::24)
         |<ctor>Ctor.Primary         class `{$}name`@@:</ctor> [24::24)
         |<templ>Template { val a: Int = 1 }</templ> [24<:...>50)
         |<body>Template.Body { val a: Int = 1 }</body> [24<:...>50)
         |<stats0>Defn.Val val a: Int = 1</stats0> [36:val a: Int = 1:50)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("single-line - parse when not inlined") {
    def foo() = q"val aaa: Int = 1"
    assertPositions(
      foo(),
      """|<?>Defn.Val val aaa: Int = 1</?> [0:val aaa: Int = 1:16)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("single-line - parse when inlined") {
    inline def foo() = q"val aaa: Int = 1"
    assertPositions(
      foo(),
      """|<?>Defn.Val val aaa: Int = 1</?> [0:val aaa: Int = 1:16)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("comments: single-line: a literal in braces and an escaped dollar") {
    def lit(s: String) = Lit.String(s)
    val tree = q"0 // ${lit("one")}$$y"
    assertNoDiff(tree.reprint, "0 // one$y")
  }

  test("an interpolation with an escaped dollar before a brace") {
    val tree = q"""s"$${foo}bar""""
    assertNoDiff(tree.syntax, """s"${foo}bar"""")
    assertNoDiff(tree.reprint, """s"${foo}bar"""")
  }

  test("#4434 quasiquote in braces") {
    val fooTypes = Seq(q"Foo", q"Bar")
    val quoted: Tree = q"""${fooTypes(0)}; "any message""""

    assertTokensAsStructureLines(
      quoted.tokens,
      """|BOF [0..0)
         |Ident({$}{fooTypes(0)}) [0..18)
         |Semicolon [18..19)
         |Space [19..20)
         |Constant.String(any message) [20..33)
         |EOF [33..33)
         |""".stripMargin,
    )
    val pos = quoted.pos
    assertNoDiff(pos.toString, """[0,33) in str(`{$}{fooTypes(0)}`; "any message")""")
    assertNoDiff(pos.text, """`{$}{fooTypes(0)}`; "any message"""")
    assertPositions(
      quoted,
      """|<stats1>Lit.String "any message"</stats1> [20:"any message":33)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
    )

    val syntax =
      """|{
         |  Foo
         |  "any message"
         |}
         |""".stripMargin
    assertNoDiff(quoted.text, syntax)
    assertNoDiff(quoted.syntax, syntax)
    assertNoDiff(quoted.reprint, syntax)
    assertTree(quoted)(blk(tname("Foo"), lit("any message")))
  }

  test("a given: tokens") {
    assertTokensAsStructureLines(
      q"given x: Int = 1".tokens,
      """|BOF [0..0)
         |KwGiven [0..5)
         |Space [5..6)
         |Ident(x) [6..7)
         |Colon [7..8)
         |Space [8..9)
         |Ident(Int) [9..12)
         |Space [12..13)
         |Equals [13..14)
         |Space [14..15)
         |Constant.Int(1) [15..16)
         |EOF [16..16)
         |""".stripMargin,
    )
  }

  test("a given: dialect") {
    val tree = q"given x: Int = 1"
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("an import with a spliced ref, a rename and a wildcard: text") {
    val ref = q"a"
    assertNoDiff(q"import $ref.{b as c, *}".text, "import a.{b as c, *}")
  }

  test("a macro quote: tokens") {
    val tree = q"'{ x }"
    assertTokensAsStructureLines(
      tree.tokens,
      """|BOF [0..0)
         |MacroQuote [0..1)
         |LeftBrace [1..2)
         |Space [2..3)
         |Ident(x) [3..4)
         |Space [4..5)
         |RightBrace [5..6)
         |EOF [6..6)
         |""".stripMargin,
    )
  }

  test("a type pattern for a term") {
    val tree: Tree = q"y"
    def load() = tree match {
      case t"$x" => x.structure
      case _ => "no match"
    }
    assertEquals(load(), "no match")
  }

  test("a pattern for the annotations of a method") {
    val res = q"@a @b def f = x" match {
      case q"..@$annots def f = $body" => (body +: annots).map(_.syntax)
      case _ => Nil
    }
    assertEquals(res, List("x", "@a", "@b"))
  }

  test("a pattern for the annotations of a method without one") {
    val res = q"def f = x" match {
      case q"..@$annots def f = $body" => (body +: (annots: List[Tree])).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(res, List("x"))
  }

  test("a pattern for the annotations of a method with another modifier") {
    val res = q"@a final def f = x" match {
      case q"..@$annots def f = $body" => (body +: (annots: List[Tree])).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(res, List("x", "@a", "final"))
  }

  test("a pattern for the annotations of a method and its modifier") {
    val res = q"@a @b final def f = x" match {
      case q"..@$annots final def f = $body" => (body +: (annots: List[Tree])).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(res, List("x", "@a", "@b"))
  }

  test("a pattern for the annotations of a method after the first") {
    val res = q"@a @b final def f = x" match {
      case q"@a ..@$annots def f = $body" => (body +: (annots: List[Tree])).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(res, List("x", "@b", "final"))
  }

  test("a pattern for the annotations of a value") {
    def load(tree: Tree) = tree match {
      case q"..@$annots val v = $body" => (body +: (annots: List[Tree])).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a val v = x"), List("x", "@a"))
    assertEquals(load(q"@a lazy val v = x"), List("x", "@a", "lazy"))
  }

  test("a pattern for the annotations of a local value") {
    def load(tree: Tree) = tree match {
      case q"{ ..@$annots val v = $body }" => (body +: (annots: List[Tree])).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"{ @a val v = x }"), List("x", "@a"))
    assertEquals(load(q"{ @a lazy val v = x }"), List("x", "@a", "lazy"))
  }

  test("a pattern for the annotations of a type") {
    def load(tree: Tree) = tree match {
      case q"..@$annots type T = Int" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a type T = Int"), List("@a"))
    assertEquals(load(q"@a private type T = Int"), List("@a", "private"))
  }

  test("a pattern for the annotations of a class") {
    def load(tree: Tree) = tree match {
      case q"..@$annots class C" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a class C"), List("@a"))
    assertEquals(load(q"@a final class C"), List("@a", "final"))
  }

  test("a pattern for the annotations of a constructor") {
    def load(tree: Tree) = tree match {
      case q"class C ..@$annots (x: Int)" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"class C @a (x: Int)"), List("@a"))
    assertEquals(load(q"class C @a private (x: Int)"), List("@a", "private"))
  }

  test("a pattern for the annotations of a parameter") {
    def load(tree: Tree) = tree match {
      case param"..@$annots x: Int" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(param"@a x: Int"), List("@a"))
    assertEquals(load(param"@a inline x: Int"), List("@a", "inline"))
  }

  test("a pattern for the annotations of a type parameter") {
    def load(tree: Tree) = tree match {
      case tparam"..@$annots T" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(tparam"@a T"), List("@a"))
    assertEquals(load(tparam"@a +T"), List("@a", "+"))
  }

  test("a pattern for the annotations of an object") {
    def load(tree: Tree) = tree match {
      case q"..@$annots object O" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a object O"), List("@a"))
    assertEquals(load(q"@a private object O"), List("@a", "private"))
  }

  test("a pattern for the annotations of a trait") {
    def load(tree: Tree) = tree match {
      case q"..@$annots trait T" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a trait T"), List("@a"))
    assertEquals(load(q"@a sealed trait T"), List("@a", "sealed"))
  }

  test("a pattern for the annotations of a variable") {
    def load(tree: Tree) = tree match {
      case q"..@$annots var v = x" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a var v = x"), List("@a"))
    assertEquals(load(q"@a private var v = x"), List("@a", "private"))
  }

  test("a pattern for the annotations of a declaration") {
    def load(tree: Tree) = tree match {
      case q"..@$annots def f: Int" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a def f: Int"), List("@a"))
    assertEquals(load(q"@a private def f: Int"), List("@a", "private"))
  }

  test("a pattern for the annotations of a given") {
    def load(tree: Tree) = tree match {
      case q"..@$annots given x: Int = 1" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a given x: Int = 1"), List("@a"))
    assertEquals(load(q"@a private given x: Int = 1"), List("@a", "private"))
  }

  test("a pattern for the annotations of an enum case") {
    def load(tree: Tree) = tree match {
      case q"enum E { ..@$annots case A }" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"enum E { @a case A }"), List("@a"))
    assertEquals(load(q"enum E { @a private case A }"), List("@a", "private"))
  }

  test("a pattern for the annotations of a class parameter") {
    def load(tree: Tree) = tree match {
      case q"class C(@a ..@$annots val x: Int)" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"class C(@a @b val x: Int)"), List("@b"))
    assertEquals(load(q"class C(@a @b private val x: Int)"), List("@b", "private"))
  }

  test("a pattern for the annotations of a secondary constructor") {
    def load(tree: Tree) = tree match {
      case q"class C { ..@$annots def this(x: Int) = this() }" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"class C { @a def this(x: Int) = this() }"), List("@a"))
    assertEquals(load(q"class C { @a private def this(x: Int) = this() }"), List("@a", "private"))
  }

  object Client {

    implicit val annotsOnly: Unlift[List[Mod], List[Mod.Annot]] = Unlift { case x =>
      x.collect { case y: Mod.Annot => y }
    }

    def load(tree: Tree): List[String] = tree match {
      case q"..@$annots def f = x" => (annots: List[Tree]).map(_.syntax)
      case _ => List("no match")
    }

  }

  test("a pattern for the annotations of a method, with an Unlift of the client")(
    assertEquals(Client.load(q"@a final def f = x"), List("@a", "final")),
  )

  test("a pattern for the argument clauses of an init in a vector") {
    val tree: Tree = Init(t"A", Name.Anonymous(), Vector(Term.ArgClause(List(q"a"))))
    def load() = tree match {
      case init"A(...$argss)" => argss.map(_.syntax)
      case _ => Nil
    }
    assertEquals(load(), Nil)
  }

}
