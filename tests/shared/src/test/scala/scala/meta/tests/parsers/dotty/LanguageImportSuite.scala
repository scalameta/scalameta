package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.ParserImplicits.*
import scala.meta.parsers.LanguageFeatures
import scala.meta.tokenizers.TokenizerOptions
import scala.meta.tokens.Token

class LanguageImportSuite extends BaseDottySuite {

  private def langImport(prefix: Term.Ref, features: String*): Import = Import(List(Importer(
    Term.Select(prefix, tname("experimental")),
    features.map(x => Importee.Name(Name.Indeterminate(x))).toList,
  )))

  private val typeArrow = Defn.Type(Nil, pname("F"), Nil, pinfix("A", "->", "B"))
  private val pureArrow = Defn.Type(Nil, pname("F"), Nil, purefunc("A")("B"))
  private val typeCapture = Defn.Type(Nil, pname("T"), Nil, pcap("A", "c"))

  test("pureFunctions: language") {
    val code =
      """|import language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    runTestAssert[Source](code, Some(code))(Source(
      List(langImport("language", "pureFunctions"), pureArrow),
    ))
  }

  test("pureFunctions: scala.language") {
    val code =
      """|import scala.language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = langImport(tselect("scala", "language"), "pureFunctions")
    runTestAssert[Source](code, Some(code))(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: _root_.scala.language") {
    val code =
      """|import _root_.scala.language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = langImport(tselect("_root_", "scala", "language"), "pureFunctions")
    runTestAssert[Source](code, Some(code))(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: second importer") {
    val code =
      """|import foo.bar, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(
      Importer(tname("foo"), List(Importee.Name(Name.Indeterminate("bar")))),
      Importer(
        tselect("language", "experimental"),
        List(Importee.Name(Name.Indeterminate("pureFunctions"))),
      ),
    ))
    runTestAssert[Source](code, Some(code))(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: after a renamed selector") {
    val code =
      """|import language.experimental.{dedentedStringLiterals as d, pureFunctions}
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("language", "experimental"),
      List(
        Importee.Rename(Name.Indeterminate("dedentedStringLiterals"), Name.Indeterminate("d")),
        Importee.Name(Name.Indeterminate("pureFunctions")),
      ),
    )))
    runTestAssert[Source](code, Some(code))(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: foo.language") {
    val code =
      """|import foo.language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = langImport(tselect("foo", "language"), "pureFunctions")
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeArrow)))
  }

  test("pureFunctions: renamed") {
    val code =
      """|import language.experimental.pureFunctions as pf
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("language", "experimental"),
      List(Importee.Rename(Name.Indeterminate("pureFunctions"), Name.Indeterminate("pf"))),
    )))
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeArrow)))
  }

  test("pureFunctions: no import") {
    val code =
      """|type F = A -> B
         |""".stripMargin
    runTestAssert[Source](code, Some(code))(Source(List(typeArrow)))
  }

  test("pureFunctions: in a package") {
    val code =
      """|package p
         |import language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val tree = Source(List(Pkg(tname("p"), List(langImport("language", "pureFunctions"), pureArrow))))
    runTestAssert[Source](code, Some(code))(tree)
  }

  test("pureFunctions: in nested packages") {
    val code =
      """|package a
         |package b
         |import language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val inner = Pkg(tname("b"), List(langImport("language", "pureFunctions"), pureArrow))
    runTestAssert[Source](code, Some(code))(Source(List(Pkg(tname("a"), List(inner)))))
  }

  test("pureFunctions: in a package with braces") {
    val code =
      """|package p {
         |  import language.experimental.pureFunctions
         |  type F = A -> B
         |}
         |""".stripMargin
    val tree = Source(List(Pkg(tname("p"), List(langImport("language", "pureFunctions"), pureArrow))))
    runTestAssert[Source](code, None)(tree)
  }

  test("pureFunctions: in an object") {
    val code =
      """|object O:
         |  import language.experimental.pureFunctions
         |  type F = A -> B
         |""".stripMargin
    val layout =
      """|object O {
         |  import language.experimental.pureFunctions
         |  type F = A -> B
         |}
         |""".stripMargin
    val tree = Source(
      List(Defn.Object(Nil, tname("O"), tpl(langImport("language", "pureFunctions"), pureArrow))),
    )
    runTestAssert[Source](code, Some(layout))(tree)
  }

  test("pureFunctions: in a block") {
    val code =
      """|val v = {
         |  import language.experimental.pureFunctions
         |  type F = A -> B
         |  0
         |}
         |""".stripMargin
    val body = blk(langImport("language", "pureFunctions"), pureArrow, lit(0))
    runTestAssert[Source](code, Some(code))(Source(List(Defn.Val(Nil, List(patvar("v")), None, body))))
  }

  test("pureFunctions: stat entry point") {
    val code = "object O { import language.experimental.pureFunctions; type F = A -> B }"
    val tree = Defn.Object(Nil, tname("O"), tpl(langImport("language", "pureFunctions"), pureArrow))
    runTestAssert[Stat](code, None)(tree)
  }

  test("captureChecking: pure function") {
    val code =
      """|import language.experimental.captureChecking
         |type F = A -> B
         |""".stripMargin
    runTestAssert[Source](code, Some(code))(Source(
      List(langImport("language", "captureChecking"), pureArrow),
    ))
  }

  test("captureChecking: capture set") {
    val code =
      """|import language.experimental.captureChecking
         |type T = A^{c}
         |""".stripMargin
    runTestAssert[Source](code, Some(code))(Source(
      List(langImport("language", "captureChecking"), typeCapture),
    ))
  }

  test("separationChecking: capture set") {
    val code =
      """|import language.experimental.separationChecking
         |type T = A^{c}
         |""".stripMargin
    runTestAssert[Source](code, Some(code))(Source(
      List(langImport("language", "separationChecking"), typeCapture),
    ))
  }

  test("safe: capture set") {
    val code =
      """|import language.experimental.safe
         |type T = A^{c}
         |""".stripMargin
    runTestAssert[Source](code, Some(code))(Source(List(langImport("language", "safe"), typeCapture)))
  }

  test("pureFunctions and captureChecking: two imports") {
    val code =
      """|import language.experimental.pureFunctions
         |import language.experimental.captureChecking
         |type F = A -> B
         |type T = A^{c}
         |""".stripMargin
    val imp1 = langImport("language", "pureFunctions")
    val imp2 = langImport("language", "captureChecking")
    runTestAssert[Source](code, Some(code))(Source(List(imp1, imp2, pureArrow, typeCapture)))
  }

  test("pureFunctions and captureChecking: comments in a clause") {
    val code =
      """|import language.experimental.{ // c
         |  pureFunctions, // c
         |  captureChecking /* c */
         |}
         |type T = A^{c}
         |""".stripMargin
    val layout =
      """|import language.experimental.{
         |  // c
         |  pureFunctions, // c
         |  captureChecking /* c */
         |}
         |type T = A^{c}
         |""".stripMargin
    val pf = Importee.Name.newBuilder(Name.Indeterminate("pureFunctions"))
      .begComment(comments("// c")).endComment(comments("// c")).result()
    val cc = Importee.Name.newBuilder(Name.Indeterminate("captureChecking"))
      .endComment(comments("/* c */")).result()
    val imp = Import(List(Importer(tselect("language", "experimental"), List(pf, cc))))
    runTestAssert[Source](code, Some(layout))(Source(List(imp, typeCapture)))
  }

  test("pureFunctions and captureChecking: clause over lines") {
    val code =
      """|import language.experimental.{
         |  pureFunctions,
         |  captureChecking
         |}
         |type T = A^{c}
         |""".stripMargin
    val imp = langImport("language", "pureFunctions", "captureChecking")
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeCapture)))
  }

  test("captureChecking: capture set, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|import language.experimental.captureChecking
         |type T = A^{c}
         |""".stripMargin
    val tree = Source(List(langImport("language", "captureChecking"), typeCapture))
    runTestAssert[Source](code, Some(code))(tree)
  }

  test("pureFunctions and modularity: tracked parameter") {
    val code =
      """|import language.experimental.{pureFunctions, modularity}
         |class C(tracked val x: Int)
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("language", "experimental"),
      List(
        Importee.Name(Name.Indeterminate("pureFunctions")),
        Importee.Name(Name.Indeterminate("modularity")),
      ),
    )))
    val param = tparam(List(Mod.Tracked(), Mod.ValParam()), "x", "Int")
    val cls = Defn.Class(Nil, pname("C"), Nil, ctorp(param), tplNoBody())
    runTestAssert[Source](code, Some(code))(Source(List(imp, cls, pureArrow)))
  }

  test("dedentedStringLiterals: dedented string") {
    val code =
      """|import language.experimental.dedentedStringLiterals
         |val s = '''
         |  a
         |  '''
         |""".stripMargin
    val tree = Defn.Val(Nil, List(patvar("s")), None, str("a"))
    runTestAssert[Source](code, Some(code))(Source(
      List(langImport("language", "dedentedStringLiterals"), tree),
    ))
  }

  test("relaxedLambdaSyntax: no flag") {
    val code =
      """|import language.experimental.relaxedLambdaSyntax
         |type F = A -> B
         |""".stripMargin
    val imp = langImport("language", "relaxedLambdaSyntax")
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeArrow)))
  }

  test("pureFunctions: after a braced importer") {
    val code =
      """|import scala.util.{Try, Success}, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(
      Importer(
        tselect("scala", "util"),
        List(Importee.Name(Name.Indeterminate("Try")), Importee.Name(Name.Indeterminate("Success"))),
      ),
      Importer(
        tselect("language", "experimental"),
        List(Importee.Name(Name.Indeterminate("pureFunctions"))),
      ),
    ))
    runTestAssert[Source](code, None)(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: after a renamed importer") {
    val code =
      """|import scala.util.Try as T, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(
      Importer(
        tselect("scala", "util"),
        List(Importee.Rename(Name.Indeterminate("Try"), Name.Indeterminate("T"))),
      ),
      Importer(
        tselect("language", "experimental"),
        List(Importee.Name(Name.Indeterminate("pureFunctions"))),
      ),
    ))
    runTestAssert[Source](code, None)(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: after an arrow rename in a clause") {
    val code =
      """|import language.experimental.{dedentedStringLiterals => d, pureFunctions}
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("language", "experimental"),
      List(
        Importee.Rename(Name.Indeterminate("dedentedStringLiterals"), Name.Indeterminate("d")),
        Importee.Name(Name.Indeterminate("pureFunctions")),
      ),
    )))
    runTestAssert[Source](code, None)(Source(List(imp, pureArrow)))
  }

  test("erasedDefinitions: erased parameter, scala30") {
    implicit val dialect: Dialect = dialects.Scala30
    val code =
      """|import language.experimental.erasedDefinitions
         |def f(erased x: Int) = x
         |""".stripMargin
    assertEquals(source(code).collect { case m: Mod.Erased => m.syntax }, List("erased"))
  }

  test("pureFunctions: second importer on the next line") {
    val code =
      """|import scala.util.chaining.*,
         |  language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val layout =
      """|import scala.util.chaining.*, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(
      Importer(tselect("scala", "util", "chaining"), List(Importee.Wildcard())),
      Importer(
        tselect("language", "experimental"),
        List(Importee.Name(Name.Indeterminate("pureFunctions"))),
      ),
    ))
    runTestAssert[Source](code, Some(layout))(Source(List(imp, pureArrow)))
  }

  test("pureFunctions: trailing comment") {
    val code =
      """|import language.experimental.pureFunctions // c
         |type F = A -> B
         |""".stripMargin
    val imp = langImport("language", "pureFunctions").toBuilder.endComment(comments("// c")).result()
    runTestAssert[Source](code, Some(code))(Source(List(imp, pureArrow)))
  }

  test("dedentedStringLiterals: renamed") {
    val code =
      """|import language.experimental.dedentedStringLiterals as d
         |val s = '''
         |  a
         |  '''
         |""".stripMargin
    val error =
      """|<input>:3: error: illegal start of definition `identifier`
         |  a
         |  ^""".stripMargin
    runTestError[Source](code, error)
  }

  test("modularity: in an object") {
    val code =
      """|object O:
         |  import language.experimental.modularity
         |  class C(tracked val x: Int)
         |""".stripMargin
    val layout =
      """|object O {
         |  import language.experimental.modularity
         |  class C(tracked val x: Int)
         |}
         |""".stripMargin
    val imp = langImport("language", "modularity")
    val param = tparam(List(Mod.Tracked(), Mod.ValParam()), "x", "Int")
    val cls = Defn.Class(Nil, pname("C"), Nil, ctorp(param), tplNoBody())
    runTestAssert[Source](code, Some(layout))(Source(List(Defn.Object(Nil, tname("O"), tpl(imp, cls)))))
  }

  test("pureFunctions: after a language feature") {
    val code =
      """|import language.implicitConversions, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(
      Importer(tname("language"), List(Importee.Name(Name.Indeterminate("implicitConversions")))),
      Importer(
        tselect("language", "experimental"),
        List(Importee.Name(Name.Indeterminate("pureFunctions"))),
      ),
    ))
    runTestAssert[Source](code, Some(code))(Source(List(imp, pureArrow)))
  }

  test("postfixOps: no flag") {
    val code =
      """|import scala.language.postfixOps
         |type F = A -> B
         |""".stripMargin
    val imp = Import(
      List(Importer(tselect("scala", "language"), List(Importee.Name(Name.Indeterminate("postfixOps"))))),
    )
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeArrow)))
  }

  test("postfixOps and experimental: no flag") {
    val code =
      """|import scala.language.{postfixOps, experimental}
         |type F = A -> B
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("scala", "language"),
      List(
        Importee.Name(Name.Indeterminate("postfixOps")),
        Importee.Name(Name.Indeterminate("experimental")),
      ),
    )))
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeArrow)))
  }

  test("experimental: no flag") {
    val code =
      """|import language.experimental
         |type F = A -> B
         |""".stripMargin
    val imp =
      Import(List(Importer(tname("language"), List(Importee.Name(Name.Indeterminate("experimental"))))))
    runTestAssert[Source](code, Some(code))(Source(List(imp, typeArrow)))
  }

  test("deprecated.symbolLiterals: no flag") {
    val code =
      """|import scala.language.deprecated.symbolLiterals
         |val s = 'sym
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("scala", "language", "deprecated"),
      List(Importee.Name(Name.Indeterminate("symbolLiterals"))),
    )))
    val sym = Defn.Val(Nil, List(patvar("s")), None, Term.QuotedMacroExpr(tname("sym")))
    runTestAssert[Source](code, Some(code))(Source(List(imp, sym)))
  }

  test("pureFunctions: the caller's dialect") {
    val code =
      """|import language.experimental.pureFunctions
         |type F = A  ->  B
         |""".stripMargin
    val tree = source(code)
    val text = code.lf2nl
    assertEquals(tree.origin.dialectOpt, Some(dialect))
    assertEquals(tree.syntax, text)
    assertEquals(tree.printSyntaxFor(dialect), code)
    assertEquals(tree.maybeParse.get, tree)
    assertEquals(tree.tokenizeFor(dialect), tree.tokens)
  }

  private def lastDialect(code: String)(implicit dialect: Dialect): Dialect = source(code).tokens
    .last.dialect

  test("pureFunctions: after a given importer") {
    val code =
      """|import a.given, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    assertEquals(lastDialect(code).allowPureFunctions, true)
  }

  test("pureFunctions: after a given with type arguments") {
    val code =
      """|import a.{given Map[K, V]}, language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    assertEquals(lastDialect(code).allowPureFunctions, true)
  }

  test("pureFunctions: after a rename to an underscore") {
    val code =
      """|import language.experimental.{dedentedStringLiterals => _, pureFunctions}
         |type F = A -> B
         |""".stripMargin
    assertEquals(lastDialect(code).allowPureFunctions, true)
  }

  test("pureFunctions: before a renamed captureChecking") {
    val code =
      """|import language.experimental.{pureFunctions, captureChecking as cc}
         |type F = A -> B
         |""".stripMargin
    val obtained = lastDialect(code)
    assertEquals(obtained.allowPureFunctions, true)
    assertEquals(obtained.allowCaptureChecking, false)
  }

  test("pureFunctions: an import that ends a block") {
    val code =
      """|val v = { import language.experimental.pureFunctions }
         |type F = A -> B
         |""".stripMargin
    assertEquals(lastDialect(code).allowPureFunctions, true)
  }

  test("pureFunctions: a comment in the path") {
    val code =
      """|import language./* c */experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    assertEquals(lastDialect(code).allowPureFunctions, true)
  }

  test("experimental.macros: scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code =
      """|import scala.language.experimental.macros
         |object O { def f: Int = macro g }
         |""".stripMargin
    assertEquals(lastDialect(code), dialect)
  }

  test("pureFunctions: token dialects") {
    def load(code: String) = source(code).tokens
    val imported = load(
      """|import language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin,
    )
    assertEquals(imported.last.dialect.allowPureFunctions, true)
    assertEquals(imported.head.dialect, dialect)
    val renamed = load(
      """|import language.experimental.pureFunctions as pf
         |type F = A -> B
         |""".stripMargin,
    )
    assertEquals(renamed.last.dialect, dialect)
    val unmapped = load(
      """|import scala.language.postfixOps
         |type F = A -> B
         |""".stripMargin,
    )
    assertEquals(unmapped.last.dialect, dialect)
  }

  private val blankLinesCode =
    """|import language.experimental.pureFunctions
       |type F = A -> B
       |
       |
       |type G = A -> B
       |""".stripMargin

  test("pureFunctions: dialect of line ends, granular") {
    val tokens = source(blankLinesCode).tokens
    val obtained = tokens.collect { case t: Token.LF => t.dialect.allowPureFunctions }
    assertEquals(obtained.toList, List(false, true, true, true, true))
  }

  test("pureFunctions: dialect of line ends, grouped")(
    TokenizerOptions.global.withValue(TokenizerOptions.default.withGroupWhitespace(true)) {
      val tokens = source(blankLinesCode).tokens
      val obtained = tokens.collect { case t: Token.MultiNL => t.dialect.allowPureFunctions }
      assertEquals(obtained.toList, List(true))
    },
  )

  test("pureFunctions: ammonite") {
    val code =
      """|object A
         |@
         |import language.experimental.pureFunctions
         |type F = A -> B
         |""".stripMargin
    assertEquals(ammonite(code).sources.last.stats.last.structure, pureArrow.structure)
  }

  test("dedentedStringLiterals: tokens of the literal") {
    val tree = source(
      """|import language.experimental.dedentedStringLiterals
         |val s = '''
         |  a
         |  '''
         |""".stripMargin,
    )
    val literal =
      """|'''
         |  a
         |  '''""".stripMargin
    val literals = tree.collect { case t: Lit.String => t.tokens.map(_.text).toList }
    assertEquals(literals, List(List(literal)))
    assertEquals(tree.tokens.toList, tree.pos.input.tokenize.get.toList)
    assertEquals(tree.origin.dialectOpt, Some(dialect))
    assertEquals(tree.finalDialectOrNull.allowDedentedStringLiterals, true)
  }

  private def featuresOf(code: String): Set[String] = LanguageFeatures.enabled(source(code))

  test("enabled: relaxedLambdaSyntax") {
    assertEquals(featuresOf("val f = (x: Int) => x"), Set.empty[String])
    val relative = featuresOf("import language.experimental.relaxedLambdaSyntax")
    assertEquals(relative, Set("experimental.relaxedLambdaSyntax"))
    val absolute = featuresOf("import scala.language.experimental.relaxedLambdaSyntax")
    assertEquals(absolute, Set("experimental.relaxedLambdaSyntax"))
  }

  test("enabled: _root_.scala.language") {
    val rooted = featuresOf("import _root_.scala.language.experimental.pureFunctions")
    assertEquals(rooted, Set("experimental.pureFunctions"))
    assertEquals(featuresOf("import _root_.language.experimental.pureFunctions"), Set.empty[String])
  }

  test("enabled: pureFunctions and modularity") {
    val code =
      """|import language.experimental.{pureFunctions, modularity}
         |class C(tracked val x: Int)
         |""".stripMargin
    assertEquals(featuresOf(code), Set("experimental.pureFunctions", "experimental.modularity"))
  }

  test("enabled: in packages") {
    val inPackage =
      """|package p
         |import language.experimental.pureFunctions
         |""".stripMargin
    assertEquals(featuresOf(inPackage), Set("experimental.pureFunctions"))
    val inNestedPackages =
      """|package a
         |package b
         |import language.experimental.pureFunctions
         |""".stripMargin
    assertEquals(featuresOf(inNestedPackages), Set("experimental.pureFunctions"))
    val inPackageWithBraces =
      """|package p {
         |  import language.experimental.pureFunctions
         |}
         |""".stripMargin
    assertEquals(featuresOf(inPackageWithBraces), Set("experimental.pureFunctions"))
  }

  test("enabled: in an object and in a block") {
    val inObject =
      """|object O:
         |  import language.experimental.pureFunctions
         |""".stripMargin
    assertEquals(featuresOf(inObject), Set.empty[String])
    val inBlock =
      """|val v = {
         |  import language.experimental.pureFunctions
         |  0
         |}
         |""".stripMargin
    assertEquals(featuresOf(inBlock), Set.empty[String])
  }

  test("enabled: another prefix and renames") {
    assertEquals(featuresOf("import foo.language.experimental.pureFunctions"), Set.empty[String])
    assertEquals(featuresOf("import language.experimental.pureFunctions as pf"), Set.empty[String])
    val code = "import language.experimental.{dedentedStringLiterals as d, pureFunctions}"
    assertEquals(featuresOf(code), Set("experimental.pureFunctions"))
  }

  test("enabled: a feature twice") {
    val code =
      """|import language.experimental.pureFunctions
         |import scala.language.experimental.pureFunctions
         |""".stripMargin
    assertEquals(featuresOf(code), Set("experimental.pureFunctions"))
  }

  test("enabled: a package") {
    val code =
      """|package p
         |import language.experimental.pureFunctions
         |""".stripMargin
    val pkg = source(code).stats.collect { case t: Pkg => t }
    assertEquals(pkg.map(LanguageFeatures.enabled), List(Set("experimental.pureFunctions")))
  }

  test("enabled: a tree built by hand") {
    val tree = Source(List(Pkg(tname("p"), List(langImport("language", "pureFunctions")))))
    assertEquals(LanguageFeatures.enabled(tree), Set("experimental.pureFunctions"))
  }

  test("enabled: names outside the table") {
    val afterFeature = "import language.implicitConversions, language.experimental.pureFunctions"
    assertEquals(featuresOf(afterFeature), Set("implicitConversions", "experimental.pureFunctions"))
    assertEquals(featuresOf("import scala.language.postfixOps"), Set("postfixOps"))
    val clause = "import scala.language.{postfixOps, experimental}"
    assertEquals(featuresOf(clause), Set("postfixOps", "experimental"))
    assertEquals(featuresOf("import language.experimental"), Set("experimental"))
    assertEquals(featuresOf("import scala.language.`3.4`"), Set("3.4"))
  }

  test("enabled: deprecated.symbolLiterals") {
    val tree = source(
      """|import scala.language.deprecated.symbolLiterals
         |type F = A -> B
         |""".stripMargin,
    )
    assertEquals(LanguageFeatures.enabled(tree), Set("deprecated.symbolLiterals"))
    assertEquals(tree.finalDialectOrNull, dialect)
  }

  private val pureFunctionsCode =
    """|import language.experimental.pureFunctions
       |type F = A -> B
       |""".stripMargin

  private def defnType(tree: Tree): Defn.Type = tree.collect { case t: Defn.Type => t }.head

  test("finalDialectOrNull: pureFunctions") {
    val tree = source(pureFunctionsCode)
    assertEquals(tree.finalDialectOrNull.allowPureFunctions, true)
    assertEquals(tree.origin.dialectOpt, Some(dialect))
  }

  test("finalDialectOrNull: no import")(
    assertEquals(source("type F = A -> B").finalDialectOrNull, dialect),
  )

  test("finalDialectOrNull: a subtree") {
    val tree = source(pureFunctionsCode)
    assertEquals(defnType(tree).finalDialectOrNull, tree.finalDialectOrNull)
  }

  test("finalDialectOrNull: postfixOps") {
    val code =
      """|import scala.language.postfixOps
         |type F = A -> B
         |""".stripMargin
    assertEquals(source(code).finalDialectOrNull, dialect)
  }

  test("finalDialectOrNull: a tree built by hand")(
    assertEquals(typeArrow.finalDialectOrNull, dialect),
  )

  test("finalDialectOrNull: copy") {
    val tree = source(pureFunctionsCode)
    val copied = defnType(tree).copy(name = Type.Name("G"))
    assertEquals(copied.finalDialectOrNull, tree.finalDialectOrNull)
    assertEquals(copied.origin.dialectOpt, Some(dialect))
  }

  test("finalDialectOrNull: toBuilder") {
    val tree = source(pureFunctionsCode)
    val built = defnType(tree).toBuilder.name(Type.Name("G")).result()
    assertEquals(built.finalDialectOrNull, tree.finalDialectOrNull)
    assertEquals(built.origin.dialectOpt, Some(dialect))
  }

  test("finalDialectOrNull: transformer") {
    val tree = source(pureFunctionsCode)
    val transformed = tree.transform { case t: Type.Name if t.value == "F" => Type.Name("G") }
    assertEquals(transformed.finalDialectOrNull, tree.finalDialectOrNull)
    assertEquals(defnType(transformed).finalDialectOrNull, tree.finalDialectOrNull)
  }

  private def sourceVersionImport(version: String) =
    Import(List(Importer(tselect("scala", "language"), List(Importee.Name(Name.Indeterminate(version))))))

  private def namedArgCode(version: String) = s"""|import scala.language.`$version`
                                                  |val y = o g (x = 1)
                                                  |""".stripMargin

  private def valY(rhs: Term) = Defn.Val(Nil, List(patvar("y")), None, rhs)

  private val ogX = tinfix(tname("o"), "g", Term.Tuple(List(Term.Assign(tname("x"), lit(1)))))

  private val xsMapX = tapply(tselect("xs", "map"), blk(tfunc(tparam("x"))(tname("x"))))

  private val typeT = Defn
    .Type(Nil, pname("T"), Nil, Type.Tuple(List(Type.TypedParam("a", "Int", Nil))), noBounds)

  test("source version 3.3: fewer braces, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`3.3`
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("3.3"), valY(xsMapX))))
  }

  test("source version 3.2: fewer braces, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val tree = Term.Ascribe(tselect("xs", "map"), pfunc(pname("x"))(pname("x")))
    val code =
      """|import scala.language.`3.2`
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("3.2"), valY(tree))))
  }

  test("source version 3.6: context bound and given, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|import scala.language.`3.6`
         |def f[A: Ord as ord](a: A) = a
         |given Ord[Int]:
         |  def x = 1
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(
      sourceVersionImport("3.6"),
      Defn.Def(
        Nil,
        tname("f"),
        List(pcg(
          List(pparam("A", bounds(cb = List(Type.BoundsAlias("ord", "Ord"))))),
          List(tparam("a", "A")),
        )),
        None,
        tname("a"),
      ),
      Defn.Given(
        Nil,
        anon,
        None,
        tpl(List(init(papply("Ord", "Int"))), tplBody(Defn.Def(Nil, tname("x"), Nil, None, lit(1)))),
      ),
    )))
  }

  test("source version 3.7: named argument, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    runTestAssert[Source](namedArgCode("3.7"), None)(Source(
      List(sourceVersionImport("3.7"), valY(ogX)),
    ))
  }

  test("source version future: named tuple type, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|import scala.language.`future`
         |type T = (a: Int)
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("future"), typeT)))
  }

  test("source version 3.13: named argument, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    runTestAssert[Source](namedArgCode("3.13"), None)(Source(
      List(sourceVersionImport("3.13"), valY(ogX)),
    ))
  }

  test("source version 3.7-migration: named argument, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val tree = tinfix(tname("o"), "g", Term.Assign(tname("x"), lit(1)))
    runTestAssert[Source](namedArgCode("3.7-migration"), None)(Source(
      List(sourceVersionImport("3.7-migration"), valY(tree)),
    ))
  }

  test("source version 3.3: named argument, scala3") {
    val tree = tinfix(tname("o"), "g", Term.Tuple(List(Term.Assign(tname("x"), lit(1)))))
    runTestAssert[Source](namedArgCode("3.3"), None)(Source(
      List(sourceVersionImport("3.3"), valY(tree)),
    ))
  }

  test("enabled: source versions")(
    assertEquals(featuresOf("import scala.language.{`3.6`, future}"), Set("3.6", "future")),
  )

  test("source version 3.6: named argument, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val tree = tinfix(tname("o"), "g", Term.Assign(tname("x"), lit(1)))
    runTestAssert[Source](namedArgCode("3.6"), None)(Source(
      List(sourceVersionImport("3.6"), valY(tree)),
    ))
  }

  test("source version 3.5: context bound, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`3.5`
         |def f[A: Ord as ord](a: A) = a
         |""".stripMargin
    assertEquals(source(code).collect { case t: Type.BoundsAlias => t }, Nil)
  }

  test("source version future, no backquotes: named tuple type, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|import scala.language.future
         |type T = (a: Int)
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("future"), typeT)))
  }

  test("postfixOps: fewer braces, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val tree = Term.Ascribe(tselect("xs", "map"), pfunc(pname("x"))(pname("x")))
    val code =
      """|import scala.language.postfixOps
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    val imp = Import(
      List(Importer(tselect("scala", "language"), List(Importee.Name(Name.Indeterminate("postfixOps"))))),
    )
    runTestAssert[Source](code, None)(Source(List(imp, valY(tree))))
  }

  test("source version future-migration: named argument, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val tree = tinfix(tname("o"), "g", Term.Assign(tname("x"), lit(1)))
    runTestAssert[Source](namedArgCode("future-migration"), None)(Source(
      List(sourceVersionImport("future-migration"), valY(tree)),
    ))
  }

  test("source version 3.0-migration: fewer braces, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val tree = Term.Ascribe(tselect("xs", "map"), pfunc(pname("x"))(pname("x")))
    val code =
      """|import scala.language.`3.0-migration`
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("3.0-migration"), valY(tree))))
  }

  test("source version 3.6: clause interleaving, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`3.6`
         |def f[A](a: A)[B](b: B) = a
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(
      sourceVersionImport("3.6"),
      Defn.Def(
        Nil,
        tname("f"),
        List(
          pcg(List(pparam("A")), List(tparam("a", "A"))),
          pcg(List(pparam("B")), List(tparam("b", "B"))),
        ),
        None,
        tname("a"),
      ),
    )))
  }

  test("source version 3.5: clause interleaving, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`3.5`
         |def f[A](a: A)[B](b: B) = a
         |""".stripMargin
    val error =
      """|<input>:2: error: `=` expected but `[` found
         |def f[A](a: A)[B](b: B) = a
         |              ^""".stripMargin
    runTestError[Source](code, error)
  }

  test("source version 3.7-migration: fewer braces, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`3.7-migration`
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("3.7-migration"), valY(xsMapX))))
  }

  test("source version 3.7-migration: named tuple type, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val tree = Defn.Type(Nil, pname("T"), Nil, Type.TypedParam("a", "Int", Nil), noBounds)
    val code =
      """|import scala.language.`3.7-migration`
         |type T = (a: Int)
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(sourceVersionImport("3.7-migration"), tree)))
  }

  test("source version future-migration: fewer braces, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`future-migration`
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(
      List(sourceVersionImport("future-migration"), valY(xsMapX)),
    ))
  }

  test("source version 3.6-migration: context bound and given, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|import scala.language.`3.6-migration`
         |def f[A: Ord as ord](a: A) = a
         |given Ord[Int]:
         |  def x = 1
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(
      sourceVersionImport("3.6-migration"),
      Defn.Def(
        Nil,
        tname("f"),
        List(pcg(
          List(pparam("A", bounds(cb = List(Type.BoundsAlias("ord", "Ord"))))),
          List(tparam("a", "A")),
        )),
        None,
        tname("a"),
      ),
      Defn.Given(
        Nil,
        anon,
        None,
        tpl(List(init(papply("Ord", "Int"))), tplBody(Defn.Def(Nil, tname("x"), Nil, None, lit(1)))),
      ),
    )))
  }

  test("source version 3.6-migration: clause interleaving, scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import scala.language.`3.6-migration`
         |def f[A](a: A)[B](b: B) = a
         |""".stripMargin
    runTestAssert[Source](code, None)(Source(List(
      sourceVersionImport("3.6-migration"),
      Defn.Def(
        Nil,
        tname("f"),
        List(
          pcg(List(pparam("A")), List(tparam("a", "A"))),
          pcg(List(pparam("B")), List(tparam("b", "B"))),
        ),
        None,
        tname("a"),
      ),
    )))
  }

  test("experimental.fewerBraces: scala32") {
    implicit val dialect: Dialect = dialects.Scala32
    val code =
      """|import language.experimental.fewerBraces
         |val y = xs.map: x =>
         |  x
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("language", "experimental"),
      List(Importee.Name(Name.Indeterminate("fewerBraces"))),
    )))
    runTestAssert[Source](code, None)(Source(List(imp, valY(xsMapX))))
  }

  test("experimental.namedTuples: scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|import scala.language.experimental.namedTuples
         |type T = (a: Int)
         |""".stripMargin
    val imp = Import(List(Importer(
      tselect("scala", "language", "experimental"),
      List(Importee.Name(Name.Indeterminate("namedTuples"))),
    )))
    runTestAssert[Source](code, None)(Source(List(imp, typeT)))
  }

  private def directiveDialect(code: String)(implicit dialect: Dialect): Dialect = tokenize(code)
    .last.dialect

  test("directive: options -language") {
    val code =
      """|//> using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: other option keys") {
    val keys = List("option", "scalacOptions", "scalac-option", "test.options")
    val obtained = keys.map(key =>
      directiveDialect(s"//> using $key -language:experimental.captureChecking\nval a = 1\n")
        .allowCaptureChecking,
    )
    assertEquals(obtained, List(true, true, true, true))
  }

  test("directive: more option keys") {
    val keys = List("scalacOption", "scalac-options")
    val obtained = keys.map(key =>
      directiveDialect(s"//> using $key -language:experimental.captureChecking\nval a = 1\n")
        .allowCaptureChecking,
    )
    assertEquals(obtained, List(true, true))
  }

  test("directive: scala without a minor version number") {
    implicit val dialect: Dialect = dialects.Scala35
    val obtained = List("3.x", "3.").map { version =>
      val code = s"//> using scala $version\nval a = 1\n"
      (directiveDialect(code), LanguageFeatures.enabled(source(code)))
    }
    assertEquals(obtained, List((dialect, Set.empty[String]), (dialect, Set.empty[String])))
  }

  test("directive: a quoted list of features") {
    val code =
      """|//> using options "-language:experimental.pureFunctions,experimental.captureChecking"
         |val a = 1
         |""".stripMargin
    val obtained = directiveDialect(code)
    assertEquals(obtained.allowPureFunctions, true)
    assertEquals(obtained.allowCaptureChecking, true)
  }

  test("directive: options -language with a separate value") {
    val code =
      """|//> using options -language experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: options -source:3.7, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|//> using options -source:3.7
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowNamedTuples, true)
  }

  test("directive: options -source 3.7, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|//> using options -source 3.7
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowNamedTuples, true)
  }

  test("directive: scala 3.6.2, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|//> using scala 3.6.2
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowImprovedTypeClassesSyntax, true)
  }

  test("directive: scala 3.6.2 and -source:3.5, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|//> using scala 3.6.2
         |//> using options -source:3.5
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowImprovedTypeClassesSyntax, false)
  }

  test("directive: after a package clause") {
    val code =
      """|package p
         |//> using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: the old form") {
    val code =
      """|// using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: after a comment and a blank line") {
    val code =
      """|// a file
         |
         |//> using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: an option without a feature") {
    val code =
      """|//> using options -Werror
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: scala 2.13.16, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code =
      """|//> using scala 2.13.16
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: two -source options, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|//> using options -source:3.7 -source:3.5
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowNamedTuples, true)
  }

  test("directive: options -language, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|//> using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: scala 3.7.1 2.13.16, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code =
      """|//> using scala 3.7.1 2.13.16
         |val y = o g (x = 1)
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: options --language") {
    val code =
      """|//> using options --language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: options --source, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val obtained = List("--source:3.7", "--source 3.7").map { option =>
      val code = s"""|//> using options $option
                     |val a = 1
                     |""".stripMargin
      directiveDialect(code).allowNamedTuples
    }
    assertEquals(obtained, List(true, true))
  }

  test("directive: a file of only directives") {
    val tree = source("//> using options -language:experimental.captureChecking")
    val obtained = (tree.finalDialectOrNull.allowCaptureChecking, LanguageFeatures.enabled(tree))
    assertEquals(obtained, (true, Set("experimental.captureChecking")))
  }

  test("directive: scala 3 and 3.lts, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val obtained = List("3", "3.lts").map { version =>
      val code = s"""|//> using scala $version
                     |val a = 1
                     |""".stripMargin
      directiveDialect(code)
    }
    assertEquals(obtained, List(dialect, dialect))
  }

  test("directive: a list of features without quotes") {
    val code =
      """|//> using options -language:experimental.pureFunctions,experimental.captureChecking
         |val a = 1
         |""".stripMargin
    val obtained = directiveDialect(code)
    assertEquals((obtained.allowPureFunctions, obtained.allowCaptureChecking), (true, true))
  }

  test("directive: two -language options") {
    val oneLine =
      """|//> using options -language:experimental.pureFunctions -language:experimental.modularity
         |val a = 1
         |""".stripMargin
    val twoLines =
      """|//> using options -language:experimental.pureFunctions
         |//> using options -language:experimental.modularity
         |val a = 1
         |""".stripMargin
    val obtained = List(oneLine, twoLines).map { code =>
      val d = directiveDialect(code)
      (d.allowPureFunctions, d.allowTrackedParameters)
    }
    assertEquals(obtained, List((true, true), (true, true)))
  }

  test("directive: options -source:3.5 -source:3.7, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|//> using options -source:3.5 -source:3.7
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowNamedTuples, false)
  }

  test("directive: options -source:3.5 and scala 3.6.2, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|//> using options -source:3.5
         |//> using scala 3.6.2
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowImprovedTypeClassesSyntax, false)
  }

  test("directive: scala 3.7.1 3.3.6, scala33") {
    implicit val dialect: Dialect = dialects.Scala33
    val code =
      """|//> using scala 3.7.1 3.3.6
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowNamedTuples, false)
  }

  test("directive: scala with a pre-release or a two-digit minor, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val obtained = List("3.7.0-RC1", "3.10.1").map { version =>
      val code = s"""|//> using scala $version
                     |val a = 1
                     |""".stripMargin
      directiveDialect(code).allowNamedTuples
    }
    assertEquals(obtained, List(true, true))
  }

  test("directive: scala 3.6, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val code =
      """|//> using scala 3.6
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowImprovedTypeClassesSyntax, true)
  }

  test("directive: a value in backticks") {
    val code =
      """|//> using options `-language:experimental.captureChecking`
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: values separated by a comma, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|//> using options -language:experimental.captureChecking, -source:3.7
         |val a = 1
         |""".stripMargin
    val obtained = directiveDialect(code)
    assertEquals((obtained.allowCaptureChecking, obtained.allowNamedTuples), (true, true))
  }

  test("directive: after a shebang") {
    val code =
      """|#!/usr/bin/env -S scala-cli shebang
         |//> using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: after a block comment, indented, without a space") {
    val code =
      """|/* header */
         |  //>using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: the old block form") {
    val code =
      """|/*> using options -language:experimental.captureChecking */
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: another key") {
    val code =
      """|//> using compilerOptions -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code), dialect)
  }

  test("directive: after a dependency") {
    val code =
      """|//> using dep com.lihaoyi::os-lib:0.11.3
         |//> using options -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: after an option with colons") {
    val code =
      """|//> using options -Wconf:cat=deprecation:s -language:experimental.captureChecking
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: then a comment") {
    val code =
      """|//> using options -language:experimental.captureChecking
         |// a comment
         |val a = 1
         |""".stripMargin
    assertEquals(directiveDialect(code).allowCaptureChecking, true)
  }

  test("directive: then a language import, scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|//> using options -source:3.7
         |import language.experimental.captureChecking
         |val a = 1
         |""".stripMargin
    val obtained = directiveDialect(code)
    assertEquals((obtained.allowNamedTuples, obtained.allowCaptureChecking), (true, true))
  }

  private val captureCheckingDirectiveCode =
    """|//> using options -language:experimental.captureChecking
       |val a = 1
       |""".stripMargin

  test("directive: dialect of the first code token") {
    val firstCodeToken = tokenize(captureCheckingDirectiveCode)
      .collectFirst { case t: Token.KwVal => t }
    assertEquals(firstCodeToken.map(_.dialect.allowCaptureChecking), Some(true))
  }

  test("enabled: a directive's -language names") {
    val quoted = featuresOf(
      """|//> using options "-language:experimental.pureFunctions,experimental.captureChecking"
         |val a = 1
         |""".stripMargin,
    )
    assertEquals(quoted, Set("experimental.pureFunctions", "experimental.captureChecking"))
    val unmapped = featuresOf(
      """|//> using options -language:postfixOps
         |val a = 1
         |""".stripMargin,
    )
    assertEquals(unmapped, Set("postfixOps"))
  }

  test("enabled: a directive's source version") {
    val source37 =
      """|//> using options -source:3.7
         |val a = 1
         |""".stripMargin
    assertEquals(featuresOf(source37), Set("3.7"))
    val scala362 =
      """|//> using scala 3.6.2
         |val a = 1
         |""".stripMargin
    assertEquals(featuresOf(scala362), Set("3.6"))
    val scala362Source35 =
      """|//> using scala 3.6.2
         |//> using options -source:3.5
         |val a = 1
         |""".stripMargin
    assertEquals(featuresOf(scala362Source35), Set("3.5"))
  }

  test("enabled: a directive and an import") {
    val code =
      """|//> using options -language:experimental.captureChecking
         |import language.experimental.pureFunctions
         |val a = 1
         |""".stripMargin
    assertEquals(featuresOf(code), Set("experimental.captureChecking", "experimental.pureFunctions"))
  }

  test("enabled: a directive and a package") {
    val code =
      """|//> using options -language:experimental.captureChecking
         |package p
         |import language.experimental.pureFunctions
         |val a = 1
         |""".stripMargin
    val pkg = source(code).stats.collect { case t: Pkg => t }
    assertEquals(pkg.map(LanguageFeatures.enabled), List(Set("experimental.pureFunctions")))
  }

  test("enabled: a copy of a source with a directive") {
    val tree = source(captureCheckingDirectiveCode)
    val copied = tree.copy(stats = tree.stats)
    assertEquals(LanguageFeatures.enabled(copied), Set("experimental.captureChecking"))
  }

}
