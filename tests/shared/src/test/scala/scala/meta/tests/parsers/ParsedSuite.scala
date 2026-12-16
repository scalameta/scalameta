package scala.meta.tests.parsers

import scala.meta.*
import scala.meta.inputs.InputException
import scala.meta.internal.tokenizers.ScalametaTokenizer
import scala.meta.parsers.{Parse, ParserOptions}
import scala.meta.tests.TreeSuiteBase
import scala.meta.tests.io.TestTree
import scala.meta.tokenizers.{Tokenize, TokenizeException, Tokenized, TokenizerOptions}

class ParsedSuite extends TreeSuiteBase {

  implicit val dialect: Dialect = dialects.Scala213

  private val tmp = FunFixture[AbsolutePath](_ => TestTree.mkdtemp(), TestTree.delete)

  private def writeFile(root: AbsolutePath): AbsolutePath = {
    val path = root.resolve("a.scala")
    TestTree.writeBytes(path, Array[Byte]('a'))
    path
  }

  private def error(parsed: Parsed[Tree]): Parsed.Error = parsed match {
    case e: Parsed.Error => e
    case x => fail(s"expected an error, got $x")
  }

  test("statement, one-argument apply") {
    val parsed = Parse.parseStat(Input.String("val a = 1"))
    assertEquals(
      parsed.get.structure.nl2lf,
      """|Defn.Val(
         |  Nil,
         |  List(
         |    Pat.Var(Term.Name("a"))
         |  ),
         |  None,
         |  Lit.Int(1)
         |)""".stripMargin,
    )
  }

  test("statement, two-argument apply") {
    val parsed = Parse.parseStat(Input.String("val a = 1"), dialect)
    assertEquals(
      parsed.get.structure.nl2lf,
      """|Defn.Val(
         |  Nil,
         |  List(
         |    Pat.Var(Term.Name("a"))
         |  ),
         |  None,
         |  Lit.Int(1)
         |)""".stripMargin,
    )
  }

  test("statement with a parse error, one-argument apply") {
    val e = error(Parse.parseStat(Input.String("val = 1")))
    assertEquals(
      (e.pos.start, e.message, e.details.getClass.getName),
      (4, "illegal start of simple pattern", "scala.meta.parsers.ParseException"),
    )
  }

  test("statement with a parse error, two-argument apply") {
    val e = error(Parse.parseStat(Input.String("val = 1"), dialect))
    assertEquals(
      (e.pos.start, e.message, e.details.getClass.getName),
      (4, "illegal start of simple pattern", "scala.meta.parsers.ParseException"),
    )
  }

  private val failingTokenize: Tokenize = new Tokenize {
    def apply(input: Input, dialect: Dialect): Tokenized = {
      val pos = Position.Range(input, 0, 1)
      Tokenized.Error(pos, "no tokens", TokenizeException(pos, "no tokens"))
    }
  }

  test("statement with a tokenizer error, one-argument apply") {
    val e = Tokenize.global.withValue(failingTokenize)(error(Parse.parseStat(Input.String("a"))))
    assertEquals(
      (e.pos.start, e.message, e.details.getClass.getName),
      (0, "no tokens", "scala.meta.tokenizers.TokenizeException"),
    )
  }

  test("statement with a tokenizer error, two-argument apply") {
    val e = Tokenize.global
      .withValue(failingTokenize)(error(Parse.parseStat(Input.String("a"), dialect)))
    assertEquals(
      (e.pos.start, e.message, e.details.getClass.getName),
      (0, "no tokens", "scala.meta.tokenizers.TokenizeException"),
    )
  }

  private class CustomInputException(input: Input)
      extends InputException(Position.Range(input, 0, 1), "custom")

  private val throwingTokenize: Tokenize = new Tokenize {
    def apply(input: Input, dialect: Dialect): Tokenized = throw new CustomInputException(input)
  }

  test("statement with a custom input exception, one-argument apply") {
    def parse() = Tokenize.global.withValue(throwingTokenize)(Parse.parseStat(Input.String("a")))
    val e = error(parse())
    assertEquals(
      (e.pos.start, e.message, e.details.getClass.getName),
      (0, "custom", classOf[CustomInputException].getName),
    )
  }

  test("statement with a custom input exception, two-argument apply") {
    def parse() = Tokenize.global
      .withValue(throwingTokenize)(Parse.parseStat(Input.String("a"), dialect))
    val e = error(parse())
    assertEquals(
      (e.pos.start, e.message, e.details.getClass.getName),
      (0, "custom", classOf[CustomInputException].getName),
    )
  }

  private def withOwnTokenize(code: String, tokenize: Tokenize): Input = Input.String(code)
    .withTokenizerOptions(TokenizerOptions.default.withTokenize(Some(tokenize)))

  // the parser's tokens: the global `Tokenize` cached them on the input
  private def parserTokens(input: Input): Tokens = ScalametaTokenizer.AsTokenize(input, dialect).get

  test("term with the input's own Tokenize, which delegates") {
    var calls = 0
    val tokenize: Tokenize = new Tokenize {
      def apply(input: Input, dialect: Dialect): Tokenized = {
        calls += 1
        ScalametaTokenizer.AsTokenize(input, dialect)
      }
    }
    val input = withOwnTokenize("a + b", tokenize)
    val tree = Parse.parseTerm(input, dialect).get
    assertEquals(calls, 0)
    val tokens = tree.tokens
    assertEquals(tokens.syntax, "a + b")
    assertEquals((calls, tokens.head eq parserTokens(input).head), (0, true))
  }

  test("term with the input's own Tokenize, which does not cache") {
    val tokenize: Tokenize = new Tokenize {
      def apply(input: Input, dialect: Dialect): Tokenized = Tokenized
        .Success(new ScalametaTokenizer(input, dialect)(TokenizerOptions.default).tokenize())
    }
    val input = withOwnTokenize("a + b", tokenize)
    val tokens = Parse.parseTerm(input, dialect).get.tokens
    assertEquals(tokens.syntax, "a + b")
    assertEquals(tokens.head eq parserTokens(input).head, true)
  }

  private def tokensOfSourceWithoutParserTokens(): Tokens =
    new trees.Origin.ParsedSource(Input.String("f(a,  b)")).tokens

  test("source without the parser's tokens") {
    assertTokensAsStructureLines(
      tokensOfSourceWithoutParserTokens(),
      """|BOF [0..0)
         |Ident(f) [0..1)
         |LeftParen [1..2)
         |Ident(a) [2..3)
         |Comma [3..4)
         |Space [4..5)
         |Space [5..6)
         |Ident(b) [6..7)
         |RightParen [7..8)
         |EOF [8..8)
         |""".stripMargin,
    )
  }

  test("source without the parser's tokens, grouped whitespace") {
    TokenizerOptions.global.withValue(TokenizerOptions.default.withGroupWhitespace(true)) {
      assertTokensAsStructureLines(
        tokensOfSourceWithoutParserTokens(),
        """|BOF [0..0)
           |Ident(f) [0..1)
           |LeftParen [1..2)
           |Ident(a) [2..3)
           |Comma [3..4)
           |MultiHS(2) [4..6)
           |Ident(b) [6..7)
           |RightParen [7..8)
           |EOF [8..8)
           |""".stripMargin,
      )
    }
  }

  test("string, full implicit list") {
    val tree = "a".parse[Term](implicitly, implicitly, dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("string, named implicit list") {
    val tree = "a".parse[Term](convert = implicitly, parse = implicitly, dialect = dialects.Scala3)
      .get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("dialect and input, named implicit list") {
    val tree = (dialects.Scala3, Input.String("a")).parse[Term](parse = implicitly).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("input and dialect, named implicit list") {
    val tree = (Input.String("a"), dialects.Scala3).parse[Term](parse = implicitly).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("string, explicit dialect") {
    val tree = "a".parseWith[Term](dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("string, full implicit list, ParserImplicits") {
    import ParserImplicits.*
    val tree = "a".parse[Term](implicitly, implicitly, dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("string, named implicit list, ParserImplicits") {
    import ParserImplicits.*
    val tree = "a".parse[Term](convert = implicitly, parse = implicitly, dialect = dialects.Scala3)
      .get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("string, explicit dialect, ParserImplicits") {
    import ParserImplicits.*
    val tree = "a".parseWith[Term](dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("input, explicit dialect") {
    val tree = Input.String("a").parseWith[Term](dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("tokens, explicit dialect") {
    val tree = "a".tokenize.get.parseWith[Term](dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  tmp.test("path, explicit dialect") { root =>
    val tree = writeFile(root).parseWith[Term](dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  tmp.test("file, explicit dialect") { root =>
    val tree = writeFile(root).toFile.parseWith[Term](dialects.Scala3).get
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("ammonite script") {
    val code =
      """|object A
         |@
         |object B
         |""".stripMargin
    val parsed = Parse.parseAmmonite(Input.Ammonite(Input.String(code)))
    assertEquals(
      parsed.get.sources.map(_.stats.map(_.syntax)),
      List(List("object A"), List("object B")),
    )
  }

  test("term with a term unquote") {
    val parsed = Parse.parseTerm(Input.String("$a + 1"), dialect.unquoteTerm(multiline = false))
    assertEquals(
      parsed.get.structure.nl2lf,
      """|Term.ApplyInfix(
         |  Term.Quasi(
         |    0,
         |    Term.Name("a")
         |  ),
         |  Term.Name("+"),
         |  Type.ArgClause(Nil),
         |  Term.ArgClause(List(
         |    Lit.Int(1)
         |  ))
         |)""".stripMargin,
    )
  }

  test("pattern with a pattern unquote") {
    val parsed = Parse.parsePat(Input.String("Some($a)"), dialect.unquotePat(multiline = false))
    assertEquals(
      parsed.get.structure.nl2lf,
      """|Pat.Extract(
         |  Term.Name("Some"),
         |  Pat.ArgClause(List(
         |    Pat.Quasi(
         |      0,
         |      Pat.Var(Term.Name("a"))
         |    )
         |  ))
         |)""".stripMargin,
    )
  }

  test("source with a comment, two-argument apply") {
    val code =
      """|package a
         |
         |object B
         |// c1
         |""".stripMargin
    val tree = Parse.parseSource(Input.String(code), dialect).get
    assertEquals(
      tree.collect { case t: Pkg => t.pos.text },
      List(
        """|package a
           |
           |object B
           |// c1""".stripMargin,
      ),
    )
  }

  test("source with a comment, two-argument apply under global options") {
    val code =
      """|package a
         |
         |object B
         |// c1
         |""".stripMargin
    val options = ParserOptions.default.withCaptureComments(false)
    val tree = ParserOptions.global
      .withValue(options)(Parse.parseSource(Input.String(code), dialect).get)
    assertEquals(
      tree.collect { case t: Pkg => t.pos.text },
      List(
        """|package a
           |
           |object B""".stripMargin,
      ),
    )
  }

}
