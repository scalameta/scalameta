package scala.meta.tests
package parsers

import org.scalameta.logger
import scala.meta.*
import scala.meta.internal.parsers.*
import scala.meta.parsers.Parse

import scala.language.implicitConversions

abstract class ParseSuite extends TreeSuiteBase with CommonTrees {

  import MoreHelpers.*

  val escapedEOL = if (EOL == "\n") """\n""" else """\r\n"""

  implicit def parseStat(code: String)(implicit dialect: Dialect): Stat = templStat(code)
  implicit def parseSource(code: String)(implicit dialect: Dialect): Source = source(code)
  implicit def parseType(code: String)(implicit dialect: Dialect): Type = tpe(code)
  implicit def parsePat(code: String)(implicit dialect: Dialect): Pat = pat(code)
  implicit def parseCaseTree(code: String)(implicit dialect: Dialect): Case = parseCase(code)
  implicit def parseMod(code: String)(implicit dialect: Dialect): Mod =
    parseRule(code, Parse.parseMod)

  // This should eventually be replaced by DiffAssertions.assertNoDiff
  def assertSameLines(actual: String, expected: String)(implicit loc: munit.Location) = {
    val actualLines = actual.linesIterator.toList
    val expectedLines = expected.linesIterator.toList
    assertEquals(actualLines, expectedLines)
  }

  def stat(code: String)(implicit dialect: Dialect) = code.parseRule(Parse.parseStat)

  def parseRule[T <: Tree](code: String, f: Parse[T])(implicit dialect: Dialect) = code.parseRule(f)
  def term(code: String)(implicit dialect: Dialect) = parseRule(code, TestEntryPoints.Expr)
  def pat(code: String)(implicit dialect: Dialect) = parseRule(code, TestEntryPoints.Pattern)
  def patternTyp(code: String)(implicit dialect: Dialect) =
    parseRule(code, TestEntryPoints.PatternTyp)
  def tpe(code: String)(implicit dialect: Dialect) = parseRule(code, TestEntryPoints.Typ)
  def topStat(code: String)(implicit dialect: Dialect) = parseRule(code, TestEntryPoints.TopStat)
  def templStat(code: String)(implicit dialect: Dialect) =
    parseRule(code, TestEntryPoints.TemplateStat)
  def blockStat(code: String)(implicit dialect: Dialect) = parseRule(code, TestEntryPoints.BlockStat)
  def parseCase(code: String)(implicit dialect: Dialect) = code.parseRule(Parse.parseCase)
  def source(code: String)(implicit dialect: Dialect) = parseRule(code, TestEntryPoints.Source)

  def ammonite(code: String)(implicit dialect: Dialect) = code.asAmmoniteInput
    .parseRule(Parse.parseAmmonite)

  def testParseErrors(stats: String*)(implicit loc: munit.Location, dialect: Dialect) = stats
    .foreach(x => test(x)(interceptParseError(x)))

  def interceptParseError(stat: String)(implicit loc: munit.Location, dialect: Dialect): Unit =
    try intercept[parsers.ParseException](templStat(stat))
    catch {
      case scala.util.control.NonFatal(t) =>
        val msg = "no exception was thrown"
        val richFeedback = t.getMessage.replace(msg, s"$msg for '$stat'")
        fail(richFeedback)
    }

  def checkError(stat: String)(implicit dialect: Dialect, loc: munit.Location): Unit =
    test(logger.revealWhitespace(stat).take(50))(interceptParseError(stat))
  final def checkErrors(stats: String*)(implicit dialect: Dialect, loc: munit.Location): Unit =
    stats.foreach(checkError)

  def checkOK(stat: String, syntax: String = "")(implicit
      dialect: Dialect,
      loc: munit.Location,
  ): Unit = test(logger.revealWhitespace(stat).take(50))(assertSyntax(syntax)(templStat(stat)))

  final def checkOKs(stats: String*)(implicit dialect: Dialect, loc: munit.Location): Unit = stats
    .foreach(checkOK(_))

  final def checkOKsWithSyntax(
      pairs: (String, String)*,
  )(implicit dialect: Dialect, loc: munit.Location): Unit = pairs.foreach { case (stat, syntax) =>
    checkOK(stat, syntax)
  }

  protected def checkParsedTree[T <: Tree](code: String, f: Parse[T], syntax: String = null)(
      tree: Tree,
  )(implicit loc: munit.Location, dialect: Dialect): Unit =
    checkTree(parseRule(code, f), TestHelpers.getSyntax(code, syntax))(tree)

  protected def checkStat(code: String, syntax: String = null)(
      tree: Tree,
  )(implicit loc: munit.Location, dialect: Dialect): Unit =
    checkParsedTree(code, Parse.parseStat, syntax)(tree)

  /* Parse the code and check the owners of its comments: each group once, with the kinds of the
   * trees that hold it or a part of it, outermost first. Reprint it: without a layout, the reprint
   * is the code; with one, check it, then the owners of its own parse, `reprinted` or the same,
   * or the error that `reprintError` names. The reprint of a reprint is the same, or `twice`. */
  protected def checkComments(
      code: String,
      layout: String = null,
      reprinted: Seq[String] = null,
      reprintError: String = null,
      twice: String = null,
  )(owners: String*)(implicit loc: munit.Location, dialect: Dialect): Source = {
    val parsed = commentOwners(source(code), owners, "owners")
    val printed = parsed.reprint
    if ((layout eq null) || code == layout) {
      assertNoDiff(printed, code, "layout")
      assertEquals(reprintError, null, "reprintError") // the reprint is the code, which parsed
      if (reprinted ne null) assertEquals(reprinted, owners, "reprinted")
    } else {
      assertNoDiff(printed, layout, "layout")
      if (reprintError ne null) {
        runTestError[Source](printed.nl2lf, reprintError)
        assertEquals(reprinted, null, "reprinted") // the reprint has no tree to hold owners
      } else commentOwners(
        source(printed.nl2lf),
        if (reprinted eq null) owners else reprinted,
        "reprinted",
      )
    }
    if (reprintError eq null)
      assertNoDiff(source(printed).reprint, if (twice eq null) printed else twice, "twice")
    else assertEquals(twice, null, "twice") // a reprint that fails to parse has no second reprint
    parsed
  }

  protected def commentOwners[T <: Tree](parsed: T, owners: Seq[String], clue: String)(implicit
      loc: munit.Location,
  ): T = {
    var groups = Vector.empty[(Tree, String, List[String])]
    var entries = List.empty[(Tree, Int)] // each group seen, and the index of its line
    def entryOf(g: Tree) = entries.collectFirst { case (x, i) if x eq g => i }
    parsed.collect { case t if t.hasComments => t }.foreach { t =>
      def add(side: String, x: Option[Tree], parent: Option[Tree]) = x.foreach { g =>
        // a group that overlaps its parent's is printed with it, once: it adds a holder
        val overlapped = parent.filter(p => p.pos.start < g.pos.end && g.pos.start < p.pos.end)
        entryOf(g).orElse(overlapped.flatMap(entryOf)) match {
          case None =>
            groups :+= ((g, side, List(t.productPrefix)))
            entries ::= g -> (groups.length - 1)
          case Some(i) =>
            groups = groups.updated(i, groups(i).copy(_3 = groups(i)._3 :+ t.productPrefix))
            entries ::= g -> i
        }
      }
      add("beg", t.begComment, t.parent.flatMap(_.begComment))
      add("end", t.endComment, t.parent.flatMap(_.endComment))
    }
    val obtained = groups.map { case (g, side, holders) =>
      s"$side ${holders.mkString(", ")}: ${g.toString}"
    }
    assertEquals(obtained.toList, owners.toList, clue)
    parsed
  }

  protected def runTestError[T <: Tree](code: String, expected: String)(implicit
      parser: String => T,
      loc: munit.Location,
  ): Unit = {
    val error =
      try fail(s"Statement $code should not parse! Got result ${parser(code).structure}")
      catch { case e: inputs.InputException => e }
    val obtained = error.getMessage().nl2lf
    assert(obtained.contains(expected), s"Expected [$obtained] to contain [$expected].")
  }

  protected def matchSubStructure[T <: Tree](
      code: String,
      expected: PartialFunction[Tree, Unit],
  )(implicit parser: String => T, loc: munit.Location): Unit = {
    val obtained = parser(code)
    expected.lift(obtained).getOrElse(fail(s"Got unexpected tree: ${obtained.structure}"))
  }

  /**
   * Check if code can be parsed to expected syntax tree.
   *
   * @see
   *   runTestAssert(code, assertLayout)(expected)
   */
  protected def runTestAssert[T <: Tree](code: String, assertLayout: Option[String])(
      expected: Tree,
  )(implicit loc: munit.Location, parser: String => T, dialect: Dialect): Unit =
    runTestAssert[T](code, assertLayout.getOrElse(""))(expected)

  /**
   * General method used to assert a given 'code' parses to expected tree structure and back. We
   * cannot assert trees by equality(==) that's why we check if they are identical by asserting
   * their structure representation and optionally syntax. If expectedLayout is provided then we
   * print back generated tree structure and assert generated text is equal to expectedLayout (in
   * most cases it should be the same as 'code' param but sometimes formatting is a little different
   * or for safety () are added). If you are not interested in asserting layout just provide None.
   * After printing generated tree to text representation we parse it again. This ensures that
   * invariant holds: parse(code) = parse(print(parse(code))), and so does parse(print(expected)) =
   * expected. Reprint cannot be handled by `tree.syntax` because syntax is cached by default and
   * would not be reprinted but only input code would be returned.
   *
   * @param code
   *   valid scala code
   * @param assertLayout
   *   string representation of code to be printed
   * @param expected
   *   provided 'code' should parse to this tree structure
   * @param parser
   *   Function used to convert code into structured tree
   */
  protected def runTestAssert[T <: Tree](code: String, assertLayout: String = null)(
      expected: Tree,
  )(implicit loc: munit.Location, parser: String => T, dialect: Dialect): Unit = {
    val struct = expected.structure
    parseAndCheckTreeWithSyntaxAndStruct[T](code, assertLayout, struct, "Original")
      .foreach(parseAndCheckTreeWithSyntaxAndStruct[T](_, assertLayout, struct, "Reprinted"))
    assertStruct(parser(expected.reprint), "Expected, reprinted")(struct)
  }

  protected def parseAndCheckTree[T <: Tree](code: String, syntax: String = null)(
      expected: Tree,
  )(implicit loc: munit.Location, parser: String => T, dialect: Dialect): Unit =
    parseAndCheckTreeWithSyntaxAndStruct[T](code, syntax, expected.structure)

  private def parseAndCheckTreeWithSyntaxAndStructImpl[T <: Tree](
      code: String,
      syntax: String,
      struct: String,
      extraClue: String,
  )(implicit loc: munit.Location, parser: String => T, dialect: Dialect): String = {
    val obtained: T = parser(code)
    val reprinted = assertSyntaxWithClue(obtained)(syntax)(
      TestHelpers.getMessageWithExtraClue("tree syntax not equal", extraClue) + "\n" + struct,
    )
    assertStruct(obtained, extraClue)(struct)
    reprinted
  }

  protected def parseAndCheckTreeWithSyntaxAndStruct[T <: Tree](
      code: String,
      syntax: String,
      struct: String,
      extraClue: String = "",
  )(implicit loc: munit.Location, parser: String => T, dialect: Dialect): Option[String] = {
    val codeLF = code.replaceAll("\\r+\\n", "\n")
    val expectedSyntax = TestHelpers.getSyntax(codeLF, syntax)
    val reprinted =
      parseAndCheckTreeWithSyntaxAndStructImpl[T](code, expectedSyntax, struct, extraClue)
    def checkAlternative(altCode: String, altMsg: String): Unit = if (code != altCode) {
      val altClue = TestHelpers.getMessageWithExtraClue(altMsg, extraClue)
      val res = parseAndCheckTreeWithSyntaxAndStructImpl[T](altCode, expectedSyntax, struct, altClue)
      if (expectedSyntax.nonEmpty) assertNoDiff(res, reprinted, altClue)
    }
    checkAlternative(codeLF, "LF vs original")
    checkAlternative(codeLF.replace("\n", "\r\n"), "CRLF vs original")
    checkAlternative(codeLF.replace("\n", "\r"), "CR vs original")
    if (reprinted == code) None else Some(reprinted)
  }

  protected def checkWithOriginalSyntax[T <: Tree](tree: T, originalOpt: String = null)(
      reprinted: String,
      reprintedFails: String = null,
  )(implicit loc: munit.Location, parser: String => T, dialect: Dialect): Unit = {
    val original = Option(originalOpt).getOrElse(reprinted)
    assertOriginalSyntax(tree, original)
    if (reprintedFails ne null) {
      runTestError[T](reprinted, reprintedFails)
      if (original != reprinted) checkTree(parser(original), reprinted)(tree)
    } else runTestAssert[T](original, reprinted)(tree)
  }

  protected def scannerTokens(code: String, treeType: Class[? <: Tree])(implicit
      dialect: Dialect,
  ): Iterable[Token] = {
    val st = ScannerTokens(code.asInput, treeType)
    class MyIter extends Iterator[Token] {
      private val ti = LazyTokenIterator(st)
      override def hasNext: Boolean = ti.hasCurr
      override def next(): Token =
        try ti.currToken
        finally ti.next()
    }
    new Iterable[Token] {
      override def iterator: Iterator[Token] = new MyIter
    }
  }

  protected def assertTokenizedAsStructureLines(
      code: String,
      expected: String,
      treeType: Class[? <: Tree],
  )(implicit loc: munit.Location, dialect: Dialect): Unit =
    assertTokensAsStructureLines(scannerTokens(code, treeType), expected)

}
