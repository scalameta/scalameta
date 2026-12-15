package scala.meta.tests
package prettyprinters

import scala.meta.inputs.*
import scala.meta.internal.prettyprinters.Summary
import scala.meta.{Input as _, Position as _, *}

import java.io.*
import java.nio.charset.Charset

class PublicSuite extends TreeSuiteBase {

  test("scala.meta.Tree.toString (manual)") {
    val tree = tinfix(tname("foo"), "+", tname("bar"))
    assertEquals(tree.toString, "foo + bar")
  }

  test("scala.meta.Tree.syntax") {
    val tree = tinfix(tname("foo"), "+", tname("bar"))
    assertWithOriginalSyntax(tree, "foo + bar", "foo + bar")
  }

  test("scala.meta.Tree.toString (parsed)") {
    val tree = "foo + bar // baz".parse[Term].get
    assertEquals(tree.toString, "foo + bar // baz")
  }

  test("scala.meta.Tree.structure (parsed)") {
    val tree = "foo + bar // baz".parse[Term].get
    val expected = Term.ApplyInfix.newBuilder(tname("foo"), "+", Nil, List(tname("bar")))
      .endComment(Seq("// baz")).result()
    assertTree(tree)(expected)
  }

  test("scala.meta.Tree.syntax (parsed)") {
    val tree = "foo + bar // baz".parse[Term].get
    assertWithOriginalSyntax(tree, "foo + bar // baz", "foo + bar // baz")
  }

  test("scala.meta.Tree.syntax (parsed, LF line ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object A\nobject B\n"
    val tree = code.parse[Source].get
    assertEquals(tree.syntax, code.lf2nl)
    assertEquals(tree.printSyntaxFor(dialect), code)
    assertEquals(tree.text, code)
  }

  test("scala.meta.Tree.syntax (parsed, CRLF line ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object A\r\nobject B\r\n"
    val tree = code.parse[Source].get
    assertEquals(tree.syntax, "object A\nobject B\n".lf2nl)
    assertEquals(tree.printSyntaxFor(dialect), code)
    assertEquals(tree.text, code)
  }

  test("scala.meta.Tree.syntax (parsed, spaces at the ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "  object A\n  "
    val tree = code.parse[Source].get
    assertEquals(tree.syntax, "object A\n".lf2nl)
    assertEquals(tree.printSyntaxFor(dialect), code)
    assertEquals(tree.text, code)
  }

  test("scala.meta.Tree.syntax (parsed, CRLF line ends, a child)") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "object A {\r\n  def f = 1\r\n}\r\n".parse[Source].get.stats.head
    assertEquals(tree.syntax, "object A {\n  def f = 1\n}".lf2nl)
  }

  test("scala.meta.Tree.toString (parsed, CRLF line ends, a child with a scaladoc)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object A {\r\n  /** doc\r\n    */\r\n  def f = 1\r\n}\r\n"
    val tree = code.parse[Source].get.collect { case t: Defn.Def => t }.head
    assertEquals(tree.toString, "\n/** doc\n    */\ndef f = 1".lf2nl)
  }

  test("scala.meta.Tree.toString (parsed, CRLF line ends, a child with a trailing comment)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object A {\r\n  def f = 1 /* a\r\n    b */\r\n}\r\n"
    val tree = code.parse[Source].get.collect { case t: Defn.Def => t }.head
    assertEquals(tree.toString, "def f = 1 /* a\n    b */\n".lf2nl)
  }

  test("scala.meta.Tree.reprint (parsed, CRLF line ends, original)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object A\r\nobject B\r\n"
    val tree = code.parse[Source].get
    val reprint = implicitly[scala.meta.prettyprinters.Reprint[Source]]
    val printed = reprint(tree, withComments = true, useOriginal = true)
    assertEquals(printed, "object A\nobject B\n".lf2nl)
  }

  test("scala.meta.Tree.syntax (parsed term, spaces at the ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "  foo  "
    assertEquals(code.parse[Term].get.syntax, "foo")
  }

  test("scala.meta.Tree.syntax (parsed, interpolation part with spaces at the ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "s\" a \"".parse[Term].get.collect { case t: Lit.String => t }.head
    assertEquals(tree.syntax, "a")
  }

  test("scala.meta.Tree.syntax (parsed, multi-line string literal with CRLF line ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "\"\"\"a\r\nb\"\"\""
    assertEquals(code.parse[Term].get.syntax, "\"\"\"a\nb\"\"\"".lf2nl)
  }

  test("scala.meta.Tree.show[Summary] (parsed, line ends)") {
    implicit val dialect: Dialect = dialects.Scala213
    assertEquals("foo(\r\n  a)".parse[Term].get.show[Summary], "foo(   a)")
    assertEquals("foo(\n  a)".parse[Term].get.show[Summary], "foo(   a)")
  }

  test("scala.meta.Tree.show[Summary] (parsed, spaces at the ends of a long text)") {
    implicit val dialect: Dialect = dialects.Scala213
    assertEquals(("  " + "a" * 70).parse[Term].get.show[Summary], "a" * 60 + "...")
    assertEquals(("a" * 59 + "  ").parse[Term].get.show[Summary], "a" * 59)
  }

  test("scala.meta.dialects.Scala3.toString")(
    assertNoDiff(scala.meta.dialects.Scala3.toString, "Scala39"),
  )

  test("scala.meta.dialects.Scala30.toString")(
    assertNoDiff(scala.meta.dialects.Scala30.toString, "Scala30"),
  )

  test("scala.meta.dialects.Scala31.toString")(
    assertNoDiff(scala.meta.dialects.Scala31.toString, "Scala32"),
  )

  test("scala.meta.dialects.Scala32.toString")(
    assertNoDiff(scala.meta.dialects.Scala32.toString, "Scala32"),
  )

  test("scala.meta.dialects.Scala33.toString")(
    assertNoDiff(scala.meta.dialects.Scala33.toString, "Scala33"),
  )

  test("scala.meta.dialects.Scala34.toString")(
    assertNoDiff(scala.meta.dialects.Scala34.toString, "Scala34"),
  )

  test("scala.meta.dialects.Scala35.toString")(
    assertNoDiff(scala.meta.dialects.Scala35.toString, "Scala35"),
  )

  test("scala.meta.dialects.Scala36.toString")(
    assertNoDiff(scala.meta.dialects.Scala36.toString, "Scala36"),
  )

  test("scala.meta.dialects.Scala37.toString")(
    assertNoDiff(scala.meta.dialects.Scala37.toString, "Scala37"),
  )

  test("scala.meta.dialects.Scala38.toString")(
    assertNoDiff(scala.meta.dialects.Scala38.toString, "Scala39"),
  )

  test("scala.meta.dialects.Scala39.toString")(
    assertNoDiff(scala.meta.dialects.Scala39.toString, "Scala39"),
  )

  test("scala.meta.dialects.Scala3Future.toString")(
    assertNoDiff(scala.meta.dialects.Scala3Future.toString.substring(0, 6), "Scala3"),
  )

  test("scala.meta.dialects.Dotty")(
    // NOTE(olafur): `Dotty` and `Scala3` are identical so it's expected that
    // `toString` returns "Scala3" instead of "Dotty".
    assertEquals(scala.meta.dialects.Dotty, scala.meta.dialects.Scala3),
  )

  test("scala.meta.dialects.Sbt0136.toString")(
    assertNoDiff(scala.meta.dialects.Sbt0136.toString, "Sbt0136"),
  )

  test("scala.meta.dialects.Sbt0137.toString")(
    assertNoDiff(scala.meta.dialects.Sbt0137.toString, "Sbt0137"),
  )

  test("scala.meta.dialects.Sbt.toString")(assertNoDiff(scala.meta.dialects.Sbt.toString, "Sbt1"))

  test("scala.meta.dialects.Sbt1.toString")(assertNoDiff(scala.meta.dialects.Sbt1.toString, "Sbt1"))

  test("scala.meta.dialects.Scala210.toString")(
    assertNoDiff(scala.meta.dialects.Scala210.toString, "Scala210"),
  )

  test("scala.meta.dialects.Scala211.toString")(
    assertNoDiff(scala.meta.dialects.Scala211.toString, "Scala211"),
  )

  test("scala.meta.dialects.Scala212.toString")(
    assertNoDiff(scala.meta.dialects.Scala212.toString, "Scala212"),
  )

  test("scala.meta.dialects.Scala212Source3.toString")(
    assertNoDiff(scala.meta.dialects.Scala212Source3.toString, "Scala212Source3"),
  )

  test("scala.meta.dialects.Scala213.toString")(
    assertNoDiff(scala.meta.dialects.Scala213.toString, "Scala213"),
  )

  test("scala.meta.dialects.Scala213Source3.toString")(
    assertNoDiff(scala.meta.dialects.Scala213Source3.toString, "Scala213Source3"),
  )

  test("scala.meta.dialects.Scala.toString")(
    assertNoDiff(scala.meta.dialects.Scala.toString, "Scala213"),
  )

  test("scala.meta.dialects.Typelevel211.toString")(
    assertNoDiff(scala.meta.dialects.Typelevel211.toString, "Typelevel211"),
  )

  test("scala.meta.dialects.Typelevel212.toString")(
    assertNoDiff(scala.meta.dialects.Typelevel212.toString, "Typelevel212"),
  )

  test("scala.meta.dialects.Paradise211.toString")(
    assertNoDiff(scala.meta.dialects.Paradise211.toString, "Paradise211"),
  )

  test("scala.meta.dialects.Paradise212.toString")(
    assertNoDiff(scala.meta.dialects.Paradise212.toString, "Paradise212"),
  )

  test("scala.meta.dialects.ParadiseTypelevel211.toString")(
    assertNoDiff(scala.meta.dialects.ParadiseTypelevel211.toString, "ParadiseTypelevel211"),
  )

  test("scala.meta.dialects.ParadiseTypelevel212.toString")(
    assertNoDiff(scala.meta.dialects.ParadiseTypelevel212.toString, "ParadiseTypelevel212"),
  )

  test("scala.meta.inputs.Input.None.toString")(assertEquals(Input.None.toString, "Input.None"))

  test("scala.meta.inputs.Input.File.toString") {
    val path = RelativePath("hello.scala").toAbsolute
    val input1 = Input.File(path, Charset.forName("latin1"))
    val input2 = Input.File(path, Charset.forName("UTF-8"))
    input1 match { case _: Input.File => }
    input2 match { case _: Input.File => }
    val syntax = path.toURI.toString
    assertEquals(input1.toString, s"$syntax[ISO-8859-1]")
    assertEquals(input2.toString, s"$syntax[UTF-8]")
  }

  test("scala.meta.inputs.Input.Uri.toString") {
    val uri = RelativePath("hello.scala").toAbsolute.toURI
    val input1 = Input.Uri(uri, Charset.forName("latin1"))
    val input2 = Input.Uri(uri, Charset.forName("UTF-8"))
    input1 match { case _: Input.Uri => }
    input2 match { case _: Input.Uri => }
    val syntax = uri.toString
    assertEquals(input1.toString, s"$syntax[ISO-8859-1]")
    assertEquals(input2.toString, s"$syntax[UTF-8]")
  }

  test("scala.meta.inputs.Input.Slice.toString") {
    val input = Input.Slice(Input.String("foo"), 0, 2)
    input match { case _: Input.Slice => }
    assertEquals(input.toString, """[0,2) in str(foo)""")
  }

  test("scala.meta.inputs.Input.Stream.toString") {
    val latin1 = Charset.forName("latin1")
    val stream = new ByteArrayInputStream("Привет(мир!)".getBytes(latin1))
    val input1 = Input.Stream(stream, latin1)
    val input2 = Input.Stream(stream, Charset.forName("UTF-8"))
    input1 match { case _: Input.Stream => }
    input2 match { case _: Input.Stream => }
    assertEquals(input1.toString, """stream[ISO-8859-1]""")
    assertEquals(input2.toString, """stream[UTF-8]""")
  }

  test("scala.meta.inputs.Input.String.toString") {
    val input = Input.String("foo")
    input match { case _: Input.String => }
    assertEquals(input.toString, """str(foo)""")
  }

  test("scala.meta.inputs.Input.VirtualFile.toString") {
    val input = Input.VirtualFile("foo.scala", "foo")
    input match { case _: Input.VirtualFile => }
    assertEquals(input.toString, s"""virtfile:foo.scala(foo)""")
  }

  test("scala.meta.inputs.Input.Ammonite.toString") {
    val input = Input.Ammonite(Input.None)
    input match { case _: Input.Ammonite => }
    assertEquals(input.toString, s"""ammonite:Input.None""")
  }

  test("scala.meta.inputs.Position.None.toString")(
    assertEquals(Position.None.toString, "Position.None"),
  )

  test("scala.meta.inputs.Position.Range.toString")("foo + bar".parse[Term].get match {
    case Term.ApplyInfix(lhs, _, _, _) =>
      assertEquals(lhs.pos.toString, """[0,3) in str(foo + bar)""")
  })

  test("scala.meta.parsers.ParseException.toString")(intercept[ParseException](
    try "foo + class".parse[Term].get
    catch {
      case ex: ParseException =>
        assertEquals(
          ex.toString,
          """|<input>:1: error: `end of file` expected but `class` found
             |foo + class
             |      ^""".stripMargin.lf2nl,
        )
        throw ex
    },
  ))

  test("scala.meta.parsers.Parsed.Error.toString") {
    val parsed = "foo + class".parse[Term]
    parsed match {
      case _: Parsed.Error =>
      case _ =>
    }
    assertEquals(
      parsed.toString,
      """|<input>:1: error: `end of file` expected but `class` found
         |foo + class
         |      ^""".stripMargin.lf2nl,
    )
  }

  test("scala.meta.parsers.Parsed.Success.toString") {
    val parsed = "foo + bar".parse[Term]
    parsed match {
      case _: Parsed.Success[?] =>
      case _ =>
    }
    assertEquals(parsed.toString, "foo + bar")
  }

  test("scala.meta.tokenizers.Tokenized.Success.toString") {
    val tokenized = "foo + bar".tokenize
    tokenized match {
      case _: Tokenized.Success =>
      case _ =>
    }
    assertEquals(tokenized.toString, "foo + bar")
  }

  test("scala.meta.tokens.Token.toString") {
    val token = "foo + bar".tokenize.get(1)
    assertEquals(token.toString, "foo")
  }

  test("scala.meta.tokens.Token.structure") {
    val token = "foo + bar".tokenize.get(1)
    assertEquals(token.structure, "Ident(foo) [0..3)")
  }

  test("scala.meta.tokens.Token.syntax") {
    val token = "foo + bar".tokenize.get(1)
    assertEquals(token.syntax, "foo")
  }

  test("scala.meta.tokens.Tokens.toString") {
    val tokens = "foo + bar".tokenize.get
    assertEquals(tokens.toString, "foo + bar")
  }

  test("scala.meta.tokens.Tokens.structure") {
    val tokens = "foo + bar".tokenize.get
    assertEquals(
      tokens.structure,
      "Tokens(BOF [0..0), Ident(foo) [0..3), Space [3..4), Ident(+) [4..5), Space [5..6), Ident(bar) [6..9), EOF [9..9))",
    )
  }

  test("scala.meta.tokens.Tokens.syntax") {
    val tokens = "foo + bar".tokenize.get
    assertEquals(tokens.syntax, "foo + bar")
  }

  test("scala.meta.tokens.StringExtensions") {
    import scala.meta.TokenImplicits.*
    assert(!"foo".isBackquoted)
    assert(!"`foo".isBackquoted)
    assert(!"foo`".isBackquoted)
    assert("`".isBackquoted)
    assert("`foo`".isBackquoted)

    assert(!"foo".isIdentSymbolicInfixOperator)
    assert("`foo`".isIdentSymbolicInfixOperator)
    assert("foo_+".isIdentSymbolicInfixOperator)
    assert("+".isIdentSymbolicInfixOperator)
  }

}
