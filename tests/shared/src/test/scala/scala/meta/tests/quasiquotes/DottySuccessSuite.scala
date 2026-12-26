package scala.meta.tests

package quasiquotes

import scala.meta.*

import scala.annotation.nowarn

class DottySuccessSuite extends TreeSuiteBase {

  test("1 t\"(..tpes) => tpe [param clause]\"") {
    import dialects.Scala3Future
    val t"(..$tpes) => $tpe" = t"(x: X, y: Y) => Z"

    val tpeX = Type.TypedParam(Type.Name("x"), Type.Name("X"))
    val tpeY = Type.TypedParam(Type.Name("y"), Type.Name("Y"))
    checkTree(tpes, "(x: X, y: Y)")(Type.FuncParamClause(List(tpeX, tpeY)))
    checkTree(tpe, "Z")(Type.Name("Z"))

    checkTree(t"(..${tpes.values}) => $tpe", "(x: X, y: Y) => Z")(pfunc(tpes, tpe))
  }

  private final val cparam = tparam("c", "Circle")

  test("extension quasiquotes: triple, no tparams") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3

    val q"extension [..$tparams](...$paramss) { ..$stats }" =
      q"""extension (c: Circle)(using Context, x: Int)(using y: String, File) {
                def crc: Int = 2
              }"""

    assertEquals(tparams.length, 0)

    assertEquals(paramss.length, 3)
    assertTrees(paramss(0)*)(cparam)
    assertTrees(paramss(1)*)(
      tparam(List(Mod.Using()), "", "Context"),
      tparam(List(Mod.Using()), "x", "Int"),
    )
    assertTrees(paramss(2)*)(
      tparam(List(Mod.Using()), "y", "String"),
      tparam(List(Mod.Using()), "", "File"),
    )

    assertTrees(stats*)(Defn.Def(Nil, Term.Name("crc"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(2)))
  }

  test("extension quasiquotes: triple, with tparams") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3

    val q"extension [..$tparams](...$paramss) { ..$stats }" =
      q"""extension [A, B](c: Circle)(using Context, x: Int)(using y: String, File) {
                def crc: Int = 2
              }"""

    assertTrees(tparams*)(pparam("A"), pparam("B"))

    assertEquals(paramss.length, 3)
    assertTrees(paramss(0)*)(cparam)
    assertTrees(paramss(1)*)(
      tparam(List(Mod.Using()), "", "Context"),
      tparam(List(Mod.Using()), "x", "Int"),
    )
    assertTrees(paramss(2)*)(
      tparam(List(Mod.Using()), "y", "String"),
      tparam(List(Mod.Using()), "", "File"),
    )

    assertTrees(stats*)(Defn.Def(Nil, Term.Name("crc"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(2)))
  }

  test("extension quasiquotes: double, no tparams") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3

    val q"extension [..$tparams](..$params) { ..$stats }" =
      q"""extension (c: Circle) {
              def crc: Int = 2
            }"""

    assertEquals(tparams.length, 0)

    assertTrees(params*)(cparam)

    assertTrees(stats*)(Defn.Def(Nil, Term.Name("crc"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(2)))
  }

  test("extension quasiquotes: double, with tparams") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3

    val q"extension [..$tparams](..$params) { ..$stats }" =
      q"""extension [A](c: Circle) {
              def crc: Int = 2
            }"""

    assertTrees(tparams*)(pparam("A"))

    assertTrees(params*)(cparam)

    assertTrees(stats*)(Defn.Def(Nil, Term.Name("crc"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(2)))
  }

  test("extension quasiquotes: single, no tparams") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3

    val q"extension [..$tparams]($param) { ..$stats }" =
      q"""extension (c: Circle) {
              def crb: Int = 1
              def crc: Int = 2
            }"""

    assertEquals(tparams.length, 0)

    assertTree(param)(cparam)

    assertTrees(stats*)(
      Defn.Def(Nil, Term.Name("crb"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(1)),
      Defn.Def(Nil, Term.Name("crc"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(2)),
    )
  }

  test("extension quasiquotes: single, with tparams") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3

    val q"extension [..$tparams]($param) { ..$stats }" =
      q"""extension [A, B, C](c: Circle) {
              def crb: Int = 1
              def crc: Int = 2
            }"""

    assertTrees(tparams*)(pparam("A"), pparam("B"), pparam("C"))

    assertTree(param)(cparam)

    assertTrees(stats*)(
      Defn.Def(Nil, Term.Name("crb"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(1)),
      Defn.Def(Nil, Term.Name("crc"), Nil, Nil, Some(Type.Name("Int")), Lit.Int(2)),
    )
  }

  test("single ..., without tparams") {
    val q"..$mods def $name(...$paramss): $tpe" = q"def f(x: Int)(y: Int): Unit"
    val paramsExpected = tpc(tparam("x", "Int")) :: tpc(tparam("y", "Int")) :: Nil

    checkTreesWithSyntax(paramss*)("(x: Int)", "(y: Int)")(paramsExpected*)
    assertTree(q"..$mods def $name(...$paramss): $tpe")(
      Decl.Def(Nil, Term.Name("f"), pcg(paramsExpected*) :: Nil, Type.Name("Unit")),
    )
  }

  test("single ..., with tparams") {
    val q"..$mods def $name[..$tparams](...$paramss): $tpe" = q"def f[A, B](x: Int)(y: Int): Unit"
    val tparamsExpected = ppc(pparam("A"), pparam("B"))
    val paramsExpected = tpc(tparam("x", "Int")) :: tpc(tparam("y", "Int")) :: Nil

    checkTree(tparams, "[A, B]")(tparamsExpected)
    checkTreesWithSyntax(paramss*)("(x: Int)", "(y: Int)")(paramsExpected*)
    assertTree(q"..$mods def $name[..$tparams](...$paramss): $tpe")(
      Decl.Def(Nil, Term.Name("f"), pcg(tparamsExpected, paramsExpected*) :: Nil, Type.Name("Unit")),
    )
  }

  test("single ...., with tparams") {
    import dialects.Scala3
    val q"..$mods def $name(....$paramss): $tpe" = q"def f(x: Int)[A](y: Int)[B]: Unit"
    val pcGroups = pcg(List(tparam("x", "Int"))) ::
      pcg(List(pparam("A")), List(tparam("y", "Int"))) :: pcg(List(pparam("B"))) :: Nil

    checkTreesWithSyntax(paramss*)("(x: Int)", "[A](y: Int)", "[B]")(pcGroups*)
    assertTree(q"..$mods def $name(....$paramss): $tpe")(
      Decl.Def(Nil, Term.Name("f"), pcGroups, Type.Name("Unit")),
    )
  }

  test("#4434 quasiquote in braces") {
    import dialects.Scala3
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

  test("#4481: quasiquote with ellipsis") {
    import dialects.Scala3
    val terms = List(q"Foo")
    val quoted: Tree = q"""..$terms; "any message""""

    assertTokensAsStructureLines(
      quoted.tokens,
      """|BOF [0..0)
         |Comment( .. ) [0..8)
         |Ident({$}terms) [8..18)
         |Semicolon [18..19)
         |Space [19..20)
         |Constant.String(any message) [20..33)
         |EOF [33..33)
         |""".stripMargin,
    )
    val pos = quoted.pos
    assertNoDiff(pos.toString, """[0,33) in str(/* .. */`{$}terms`; "any message")""")
    assertNoDiff(pos.text, """/* .. */`{$}terms`; "any message"""")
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

  test("SIP-75 colon: lambda with spliced params") {
    import dialects.Scala3
    val ps = List(tparam("a"), tparam("b"))
    val layout =
      """|xs.map {
         |  (a, b) => x
         |}""".stripMargin
    checkTree(q"xs.map: ..$ps => x", layout)(
      tapply(tselect("xs", "map"), blk(tfunc(tparam("a"), tparam("b"))(tname("x")))),
    )
  }

  private val unquoted = q""""x""""

  test("polymorphic pure function type quasiquote") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3Future
    val tp = pparam("T")
    val a = pname("T")
    val b = papply("Option", "T")
    assertTree(t"[$tp] -> $a -> $b")(ppolyfunc(tp)(purefunc(a)(b)))
  }

  test("comments: an unquote and a line break in a comment on its own line, a statement after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val b = tname("b").toBuilder.begComment(Seq("/* x\n  */")).result()
    assertTree(
      q"""def f =
  a
  /* $unquoted
  */ b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, blk(tname("a"), b)))
  }

  test("comments: a line break and an unquote in a comment on its own line, a statement after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val b = tname("b").toBuilder.begComment(Seq("/*\n x */")).result()
    assertTree(
      q"""def f =
  a
  /*
  $unquoted */ b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, blk(tname("a"), b)))
  }

  test("comments: an unquote and a line break in a comment on its own line, a leading infix operator after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val plus = tname("+").toBuilder.begComment(Seq("/* x\n  */")).result()
    assertTree(
      q"""def f =
  a
  /* $unquoted
  */ + b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, tinfix(tname("a"), plus, tname("b"))))
  }

  test("comments: an unquote in a one-line comment after a statement, an outdent after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val f = Defn.Def(Nil, tname("f"), Nil, None, tname("a")).toBuilder.endComment(Seq("/* x */"))
      .result()
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    assertTree(
      q"""object O:
  def f =
    a /* $unquoted */
  def g = 1""",
    )(Defn.Object(Nil, tname("O"), tpl(f, g)))
  }

  test(
    "comments: an unquote at the end of a one-line comment after a statement, an outdent after it",
  ) {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val f = Defn.Def(Nil, tname("f"), Nil, None, tname("a")).toBuilder.endComment(Seq("/* y x*/"))
      .result()
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    assertTree(
      q"""object O:
  def f =
    a /* y $unquoted*/
  def g = 1""",
    )(Defn.Object(Nil, tname("O"), tpl(f, g)))
  }

  test("comments: an unquote at the end of a line comment after a statement, an outdent after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val comment = "// x"
    val f = Defn.Def(Nil, tname("f"), Nil, None, tname("a")).toBuilder.endComment(Seq(comment))
      .result()
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    val tree =
      q"""object O:
  def f =
    a // $unquoted
  def g = 1"""
    assertTree(tree)(Defn.Object(Nil, tname("O"), tpl(f, g)))
  }

  test("comments: an unquote in a one-line comment after a leading infix operator, its operand after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: `a + b`
    val plus = tname("+").toBuilder.endComment(Seq("/* x */")).result()
    assertTree(
      q"""def f =
  a
  + /* $unquoted */ b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, tinfix(tname("a"), plus, tname("b"))))
  }

  test("comments: an unquote in a one-line comment after a leading infix operator, its operand on the next line") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: `a + b`
    val plus = tname("+").toBuilder.endComment(Seq("/* x */")).result()
    assertTree(
      q"""def f =
  a
  + /* $unquoted */
    b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, tinfix(tname("a"), plus, tname("b"))))
  }

  test(
    "comments: an unquote in a one-line comment on its own line after the last statement of a body",
  ) {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: `def f = { a }`, with the comment attached to `a`
    val a = tname("a").toBuilder.endComment(Seq("/* x */")).result()
    val f = Defn.Def(Nil, tname("f"), Nil, None, blk(a))
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    assertTree(
      q"""object O:
  def f =
    a
    /* $unquoted */
  def g = 1""",
    )(Defn.Object(Nil, tname("O"), tpl(f, g)))
  }

  test(
    "comments: a line break and an unquote in a comment opened after the last statement of a body",
  ) {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val f = Defn.Def(Nil, tname("f"), Nil, None, tname("a")).toBuilder
      .endComment(Seq("/* foo\n    bar x */")).result()
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    assertTree(
      q"""object O:
  def f =
    a /* foo
    bar $unquoted */
  def g = 1""",
    )(Defn.Object(Nil, tname("O"), tpl(f, g)))
  }

  test("comments: an unquote in a one-line comment on its own line before the only method of an extension") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: the method is in a block
    val f = Defn.Def(Nil, tname("f"), Nil, None, int(1)).toBuilder
      .begComment(detachedComments("/* x */")).result()
    val group = Member
      .ParamClauseGroup(Type.ParamClause(Nil), List(Term.ParamClause(List(tparam("y", "Int")))))
    assertTree(
      q"""extension (y: Int)
  /* $unquoted */
  def f = 1""",
    )(Defn.ExtensionGroup(Some(group), blk(f)))
  }

  test("comments: an unquote in a one-line comment on its own line before `then`") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: the `then` body is a block with the comment attached
    val thenp = blk(tname("a")).toBuilder.begComment(detachedComments("/* x */")).result()
    assertTree(
      q"""def f =
  if c
  /* $unquoted */
  then
    a
  else b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, tif(tname("c"), thenp, tname("b"))))
  }

  test("comments: an unquote in a one-line comment before `then` on its line") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: the `then` body is a block with the comment attached
    val thenp = blk(tname("a")).toBuilder.begComment(detachedComments("/* x */")).result()
    assertTree(
      q"""def f =
  if c
  /* $unquoted */ then
    a
  else b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, tif(tname("c"), thenp, tname("b"))))
  }

  test("comments: an unquote on the last line of a comment on lines of its own before `then`") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    // without the unquote: the `then` body is a block with the comment attached
    val thenp = blk(tname("a")).toBuilder.begComment(detachedComments("/* foo\n   * x */")).result()
    assertTree(
      q"""def f =
  if c
  /* foo
   * $unquoted */
  then
    a
  else b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, tif(tname("c"), thenp, tname("b"))))
  }

  test("comments: an unquote in a one-line comment after the last statement of a case") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val quoted =
      q"""y match
  case 1 => a /* $unquoted */"""
    assertPositions(
      quoted,
      """|<casesBlock>Term.CasesBlock {
         |  case 1 => a /* x */
         |}</casesBlock> [10:case 1 => a:21)
         |<cases0>Case case 1 => a /* x */
         |</cases0> [10:case 1 => a:21)
         |<body>Term.Name a /* x */
         |</body> [20:a:21)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
    )
  }

  test("comments: an unquote and a line break in a comment opened after a statement, a statement after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val a = tname("a").toBuilder.endComment(Seq("/* x\n  */")).result()
    assertTree(
      q"""def f =
  a /* $unquoted
  */ b""",
    )(Defn.Def(Nil, tname("f"), Nil, None, blk(a, tname("b"))))
  }

  test("comments: an unquote at the start of a line in a comment opened after a statement, a statement after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val a = tname("a").toBuilder.endComment(Seq("/* foo\nx */")).result()
    assertTree(
      q"""a /* foo
$unquoted */ b""",
    )(blk(a, tname("b")))
  }

  test("comments: an unquote and a line break in a comment opened after an end marker, a definition after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val f = Defn.Def(Nil, tname("f"), Nil, None, tname("a"))
    val end = Term.EndMarker(tname("f")).toBuilder.endComment(Seq("/* x\n  */")).result()
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    assertTree(
      q"""object O:
  def f =
    a
  end f /* $unquoted
  */ def g = 1""",
    )(Defn.Object(Nil, tname("O"), tpl(f, end, g)))
  }

  test("comments: an unquote at the start of a line in a comment opened after an end marker, a definition after it") {
    val code =
      """|def f =
         |  a
         |end f /* foo
         |$x */ def g = 1""".stripMargin
    val parsed = code.parseWith[Stat](dialects.Scala3.unquoteTerm(multiline = true))
    assertEquals(
      parsed.toEither.left.map(_.message).map(_.children.map(_.productPrefix)),
      Right(List("Defn.Def", "Term.EndMarker", "Defn.Def")),
    )
  }

  test("comments: a quasiquote with an unquote at the start of a line in a comment opened after an end marker, a definition after it") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val f = Defn.Def(Nil, tname("f"), Nil, None, tname("a"))
    val end = Term.EndMarker(tname("f")).toBuilder.endComment(Seq("/* foo\nx */")).result()
    val g = Defn.Def(Nil, tname("g"), Nil, None, int(1))
    assertTree(
      q"""def f =
  a
end f /* foo
$unquoted */ def g = 1""",
    )(blk(f, end, g))
  }

  test("comments: positions after an unquote and a line break in a comment on its own line") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val tree =
      q"""def f =
  a
  /* $unquoted
  */ b + c"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Defn.Def [def f =\n  a\n  /* $unquoted\n  */ b + c]
         |1 Term.Name [f]
         |2 Term.Block [a\n  /* $unquoted\n  */ b + c]
         |3 Term.Name [a]
         |4 Term.ApplyInfix [b + c]
         |5 Term.Name [b]
         |6 Term.Name [+]
         |7 Type.ArgClause []
         |8 Term.ArgClause [c]
         |9 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions after an unquote in a one-line comment on its own line") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val tree =
      q"""def f =
  a
  // $unquoted here
  b + c"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Defn.Def [def f =\n  a\n  // $unquoted here\n  b + c]
         |1 Term.Name [f]
         |2 Term.Block [a\n  // $unquoted here\n  b + c]
         |3 Term.Name [a]
         |4 Term.ApplyInfix [b + c]
         |5 Term.Name [b]
         |6 Term.Name [+]
         |7 Type.ArgClause []
         |8 Term.ArgClause [c]
         |9 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions of a comment with an unquote and a line break on its own line") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val tree =
      q"""def f =
  a
  /* $unquoted
  */ b + c"""
    val b = tree.collect { case t @ Term.Name("b") => t }.head
    assertNoDiff(
      positionsOrErrors(b.begComment.get),
      """|0 Tree.Comments [/* $unquoted\n  */]
         |1 Tree.Comment [/* $unquoted\n  */]
         |2 Lit.String [/* $unquoted\n  */]
         |3 Lit.String ["x"]
         |4 Lit.String [/* $unquoted\n  */]
         |""".stripMargin,
    )
  }

  test("comments: syntax of a type wildcard after a comment with an unquote") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val tree = q"""/* $unquoted */ type T = F[_]"""
    assertNoDiff(
      tree.syntax,
      """|type T = F[_]
         |""".stripMargin,
    )
  }

  test("comments: an unquote whose value holds a newline, in a comment between a function and its argument") {
    @nowarn("msg=never used|unused") // hides the implicit dialect of the suite
    val dialect: Dialect = null
    import dialects.Scala3
    val content = Lit.String("foo\nbar")
    val tree = q"f /* $content */ (x)"
    val f = tname("f").toBuilder.endComment(Seq("/* foo\nbar */")).result()
    assertTree(tree)(Term.Apply(f, Term.ArgClause(List(tname("x")))))
    val printed = tree.reprint
    assertNoDiff(
      printed,
      """|(f /* foo
         |bar */ )(x)""".stripMargin,
    )
    assertTree(s"{\n$printed\n}".parse[Term].get)(blk(Term.Apply(f, Term.ArgClause(List(tname("x"))))))
  }

  test("unknown soft modifier quasiquotes") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3
    val x = Mod.SoftUnknown("x")
    assertTree(q"x def f = 1")(Defn.Def(List(x), tname("f"), Nil, Nil, None, int(1)))
    assertTree(param"x a: A")(tparam(List(x), "a", "A"))
    assertTree(mod"x")(x)
  }

  test("inline trait quasiquote") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3
    assertTree(q"inline trait S")(Defn.Trait(List(Mod.Inline()), pname("S"), Nil, ctor, tplNoBody()))
  }

  test("soft modifier quasiquotes, scala3future") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3Future
    assertTree(mod"opaque")(Mod.Opaque())
    assertTree(mod"into")(Mod.Into())
    assertTree(mod"tracked")(Mod.Tracked())
  }

  test("capture set with an unquoted list of references") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3Future
    val refs: List[Term.Ref] = List(tname("x"), tselect("y", "z"))
    assertTree(t"A^{..$refs}")(pcap(pname("A"), refs*))
  }

  test("capture set with an unquoted name") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3Future
    val n = Term.Name("y")
    assertTree(t"A^{x.$n}")(pcap(pname("A"), tselect("x", "y")))
  }

  test("capture set with a restricted capability") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3Future
    val x = tname("x")
    val c = pname("C")
    assertTree(t"A^{$x.only[$c]}")(pcap(pname("A"), tapplytype(tselect(x, "only"), c)))
  }

  test("capture set with an unquoted list of capabilities") {
    @nowarn("msg=never used|unused") // the val shadows the suite's implicit dialect
    val dialect: Dialect = null
    import dialects.Scala3Future
    val t"A^{..$xs}" = t"A^{x.only[C], y}"
    val refs: List[Term] = xs
    assertEquals(
      refs.map(_.structure),
      List(tapplytype(tselect("x", "only"), pname("C")), tname("y")).map(_.structure),
    )
    assertTree(t"B^{..$xs}")(pcap(pname("B"), refs*))
  }

  test("a macro splice with an escaped dollar") {
    import dialects.Scala3
    val tree = q"def f = $${ impl }"
    assertNoDiff(tree.syntax, "def f = ${ impl }")
    assertNoDiff(
      tree.structure,
      """|Defn.Def(
         |  Nil,
         |  Term.Name("f"),
         |  Nil,
         |  None,
         |  Term.SplicedMacroExpr(Term.Block(List(
         |    Term.Name("impl")
         |  )))
         |)
         |""".stripMargin,
    )
  }

  test("a macro splice of an identifier with an escaped dollar in a quote") {
    import dialects.Scala3
    val tree = q"'{ $$x }"
    assertNoDiff(tree.syntax, "'{ $x }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Name("x"))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of this with an escaped dollar in a quote") {
    import dialects.Scala3
    val tree = q"'{ $$this }"
    assertNoDiff(tree.syntax, "'{ $this }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.This(Name.Anonymous()))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of a block with an escaped dollar in a quote") {
    import dialects.Scala3
    val tree = q"'{ $${ x } }"
    assertNoDiff(tree.syntax, "'{ ${ x } }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Block(List(
         |    Term.Name("x")
         |  )))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquote with an escaped dollar in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ $${ $x } }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Block(List(
         |    Term.Name("x")
         |  )))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ $$$x }"
    assertNoDiff(tree.syntax, "'{ $x }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Name("x"))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name in braces in a quote") {
    import dialects.Scala3
    val tree = q"'{ $$${Term.Name("x")} }"
    assertNoDiff(tree.syntax, "'{ $x }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Name("x"))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name before an operator in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ $$$x + 1 }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.ApplyInfix(
         |    Term.SplicedMacroExpr(Term.Name("x")),
         |    Term.Name("+"),
         |    Type.ArgClause(Nil),
         |    Term.ArgClause(List(
         |      Lit.Int(1)
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name with an argument in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ $$$x(1) }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Apply(
         |    Term.SplicedMacroExpr(Term.Name("x")),
         |    Term.ArgClause(List(
         |      Lit.Int(1)
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name as an argument in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ f($$$x, 1) }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Apply(
         |    Term.Name("f"),
         |    Term.ArgClause(List(
         |      Term.SplicedMacroExpr(Term.Name("x")),
         |      Lit.Int(1)
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name in a quoted pattern") {
    import dialects.Scala3
    val x = q"x"
    val tree = p"'{ $$$x }"
    assertNoDiff(
      tree.structure,
      """|Pat.Macro(Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Name("x"))
         |))))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name in a quote, as a pattern") {
    import dialects.Scala3
    val res = q"'{ $$y }" match {
      case q"'{ $$$x }" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, """Term.Name("y")""")
  }

  test("a macro splice of an unquoted name in a quote, as a pattern for a splice of a block") {
    import dialects.Scala3
    val res = q"'{ $${ y } }" match {
      case q"'{ $$$x }" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, "no match")
  }

  test("a macro splice of an unquoted name in a quote, as a pattern for a splice of this") {
    import dialects.Scala3
    val res = q"'{ $$this }" match {
      case q"'{ $$$x }" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, "no match")
  }

  test("a macro splice of an unquoted name in a quote, parsed again") {
    import dialects.Scala3
    val res = List("x", "type", "$a", "a b").filter { name =>
      val tree = q"'{ $$${Term.Name(name)} }"
      tree.syntax.parse[Stat].get.structure == tree.structure
    }
    assertEquals(res, List("x", "type", "$a", "a b"))
  }

  test("positions of a macro splice of an unquoted name in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ $$$x }"
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.QuotedMacroExpr ['{ $`{$}x` }]
         |1 Term.Block [{ $`{$}x` }]
         |2 Term.SplicedMacroExpr [$`{$}x`]
         |3 Term.Name [x]
         |""".stripMargin,
    )
  }

  test("an infix dollar before an unquoted name in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ a $$ $x }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.ApplyInfix(
         |    Term.Name("a"),
         |    Term.Name("$"),
         |    Type.ArgClause(Nil),
         |    Term.ArgClause(List(
         |      Term.Name("x")
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a dollar before an unquoted name outside a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"$$$x"
    assertNoDiff(
      tree.structure,
      """|Term.SelectPostfix(
         |  Term.Name("$"),
         |  Term.Name("x")
         |)
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name with backquotes in a quote") {
    import dialects.Scala3
    val names = List("type", "$a", "a b")
    val res = names.map(x => q"'{ $$${Term.Name(x)} }".syntax)
    assertEquals(res, List("'{ $`type` }", "'{ $`$a` }", "'{ $`a b` }"))
  }

  test("a macro splice of an unquoted name in a quoted type") {
    import dialects.Scala3
    val t = q"t"
    val tree = q"'[ List[$$$t] ]"
    assertNoDiff(tree.syntax, "'[ List[$t] ]")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroType(Type.Apply(
         |  Type.Name("List"),
         |  Type.ArgClause(List(
         |    Type.Macro(Term.SplicedMacroExpr(Term.Name("t")))
         |  ))
         |))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquoted name before a selection in a quote") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'{ $$$x.foo }"
    assertNoDiff(tree.syntax, "'{ $x.foo }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Select(
         |    Term.SplicedMacroExpr(Term.Name("x")),
         |    Term.Name("foo")
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro quote of an unquoted name in a splice") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"$${ f('$x) }"
    assertNoDiff(tree.syntax, "${ f('x) }")
    assertNoDiff(
      tree.structure,
      """|Term.SplicedMacroExpr(Term.Block(List(
         |  Term.Apply(
         |    Term.Name("f"),
         |    Term.ArgClause(List(
         |      Term.QuotedMacroExpr(Term.Name("x"))
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro quote of an unquoted name") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"'$x"
    assertNoDiff(tree.syntax, "'x")
    assertNoDiff(tree.structure, """Term.QuotedMacroExpr(Term.Name("x"))""")
  }

  test("a macro quote of an unquoted name in braces") {
    import dialects.Scala3
    val tree = q"'${Term.Name("x")}"
    assertNoDiff(tree.syntax, "'x")
    assertNoDiff(tree.structure, """Term.QuotedMacroExpr(Term.Name("x"))""")
  }

  test("a macro quote of an unquoted name in a pattern") {
    import dialects.Scala3
    val x = q"x"
    val tree = p"'$x"
    assertNoDiff(tree.syntax, "'x")
    assertNoDiff(tree.structure, """Pat.Macro(Term.QuotedMacroExpr(Term.Name("x")))""")
  }

  test("a macro quote of an unquoted name, as a pattern") {
    import dialects.Scala3
    def load(tree: Tree) = tree match {
      case q"'$x" => x.structure
      case _ => "no match"
    }
    assertNoDiff(load(q"'y"), """Term.Name("y")""")
    assertNoDiff(load(q"'this"), "no match")
    assertNoDiff(load(q"'{ y }"), "no match")
  }

  test("a macro quote of an identifier with an escaped dollar") {
    import dialects.Scala3
    val tree = q"'$$x"
    assertNoDiff(tree.syntax, "'$x")
    assertNoDiff(tree.structure, """Term.QuotedMacroExpr(Term.Name("$x"))""")
  }

  test("a macro quote of an unquoted name with backquotes") {
    import dialects.Scala3
    val names = List("type", "$a", "a b")
    val trees = names.map(x => q"'${Term.Name(x)}")
    assertEquals(trees.map(_.syntax), List("'`type`", "'`$a`", "'`a b`"))
  }

  test("a macro quote of an unquoted name in a splice, parsed again") {
    import dialects.Scala3
    val res = List("x", "type", "$a", "a b").filter { name =>
      val tree = q"$${ f('${Term.Name(name)}) }"
      tree.syntax.parse[Stat].get.structure == tree.structure
    }
    assertEquals(res, List("x", "type", "$a", "a b"))
  }

  test("positions of a macro quote of an unquoted name in a splice") {
    import dialects.Scala3
    val x = q"x"
    val tree = q"$${ f('$x) }"
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.SplicedMacroExpr [${ f('`{$}x`) }]
         |1 Term.Block [{ f('`{$}x`) }]
         |2 Term.Apply [f('`{$}x`)]
         |3 Term.Name [f]
         |4 Term.ArgClause [('`{$}x`)]
         |5 Term.QuotedMacroExpr ['`{$}x`]
         |6 Term.Name [x]
         |""".stripMargin,
    )
  }

  test("a macro splice with an escaped dollar in a quoted pattern") {
    import dialects.Scala3
    val tree = p"'{ $${ x } }"
    assertNoDiff(tree.syntax, "'{ ${ x } }")
    assertNoDiff(
      tree.structure,
      """|Pat.Macro(Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroPat(Pat.Var(Term.Name("x")))
         |))))
         |""".stripMargin,
    )
  }

  test("a backquoted identifier with an escaped dollar in a quote") {
    import dialects.Scala3
    val tree = q"'{ `$$x` }"
    assertNoDiff(tree.syntax, "'{ `$x` }")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Name("$x")
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an identifier with an escaped dollar in a quoted type") {
    import dialects.Scala3
    val tree = q"'[ List[$$t] ]"
    assertNoDiff(tree.syntax, "'[ List[$t] ]")
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroType(Type.Apply(
         |  Type.Name("List"),
         |  Type.ArgClause(List(
         |    Type.Macro(Term.SplicedMacroExpr(Term.Name("t")))
         |  ))
         |))
         |""".stripMargin,
    )
  }

  test("a macro splice of a block with an escaped dollar in a type") {
    import dialects.Scala3
    val tree = t"List[$${ x }]"
    assertNoDiff(tree.syntax, "List[${ x }]")
    assertNoDiff(
      tree.structure,
      """|Type.Apply(
         |  Type.Name("List"),
         |  Type.ArgClause(List(
         |    Type.Macro(Term.SplicedMacroExpr(Term.Block(List(
         |      Term.Name("x")
         |    ))))
         |  ))
         |)
         |""".stripMargin,
    )
  }

  test("an interpolation with an escaped dollar before a quote") {
    import dialects.Scala3
    val tree = q"""s"a $$" b""""
    assertNoDiff(tree.syntax, """s"a $" b"""")
    assertNoDiff(
      tree.structure,
      """|Term.Interpolate(
         |  Term.Name("s"),
         |  List(
         |    Lit.String("a \" b")
         |  ),
         |  Nil
         |)
         |""".stripMargin,
    )
  }

  test("a colon argument on the next line after an unquote") {
    import dialects.Scala3
    val f = q"f"
    val tree =
      q"""{
      $f:
        y
    }"""
    assertNoDiff(
      tree.structure,
      """|Term.Block(List(
         |  Term.Apply(
         |    Term.Name("f"),
         |    Term.ArgClause(List(
         |      Term.Block(List(
         |        Term.Name("y")
         |      ))
         |    ))
         |  )
         |))
         |""".stripMargin,
    )
  }

  test("a colon argument on the next line after an unquote, as a pattern") {
    import dialects.Scala3
    val tree =
      q"""{
      f:
        y
    }"""
    val res = tree match {
      case q"""{
        $f:
          $y
      }""" => s"$f, $y"
      case _ => "no match"
    }
    assertEquals(res, "f, y")
  }

  test("an end marker with an unquoted name") {
    import dialects.Scala3
    assertTree(q"end ${q"f"}")(Term.EndMarker(tname("f")))
    val res = q"end f" match {
      case q"end $f" => f.toString
      case _ => "no match"
    }
    assertEquals(res, "f")
  }

  test("a new instance of a type selected from an unquote") {
    import dialects.Scala3
    val res = q"new b.C" match {
      case q"new $b.C" => b.toString
      case _ => "no match"
    }
    assertEquals(res, "b")
  }

  test("an unquote and a type in parentheses after a constructor annotation") {
    import dialects.Scala3
    assertTree(q"class A @a(${q"c"}: C)")(Defn.Class(
      Nil,
      pname("A"),
      Nil,
      Ctor.Primary(List(Mod.Annot(init("a"))), anon, List(tpc(tparam("c", pname("C"))))),
      tplNoBody(),
    ))
    val res = q"class A @a(c: C)" match {
      case q"class A @a($c: C)" => c.toString
      case _ => "no match"
    }
    assertEquals(res, "c")
  }

  test("an inline match on an unquote") {
    import dialects.Scala3
    assertTree(q"inline ${q"x"} match { case 1 => 2 }")(
      tmatch(Mod.Inline())(tname("x"), Case(int(1), None, int(2))),
    )
    val res = q"inline x match { case 1 => 2 }" match {
      case q"inline $x match { case 1 => 2 }" => x.toString
      case _ => "no match"
    }
    assertEquals(res, "x")
  }

  test("an enum case with an unquoted name") {
    import dialects.Scala3
    val tree = q"enum A { case X }"
    assertTree(q"enum A { case ${q"X"} }")(tree)
    val q"enum A { case $x }" = tree
    assertTree(x)(q"X")
  }

  test("an anonymous given with unquoted parameter clauses") {
    import dialects.Scala3
    val tree = q"given (using a: A): T = 1"
    val clause = tpc(Mod.Using(), tparam(List(Mod.Using()), "a", pname("A")))
    val clauses = List(clause)
    assertTree(q"given (...$clauses): T = 1")(tree)
    assertTree(q"given (..$clause): T = 1")(tree)
  }

  test("a given with unquoted type parameters and parameter clauses") {
    import dialects.Scala3
    val tree = q"given n[X](using a: A): T = 1"
    val clauses = List(tpc(Mod.Using(), tparam(List(Mod.Using()), "a", pname("A"))))
    assertTree(q"given n[..${List(pparam("X"))}](...$clauses): T = 1")(tree)
  }

  test("a given with unquoted arguments of its parent") {
    import dialects.Scala3
    val tree = q"given C(a, b) with {}"
    val args = List(tname("a"), tname("b"))
    val argss = List(Term.ArgClause(args))
    assertTree(q"given C(...$argss) with {}")(tree)
    assertTree(q"given C(..$args) with {}")(tree)
  }

  test("an anonymous given with an unquoted tuple type") {
    import dialects.Scala3
    val tree = q"given (A, B) = 1"
    val types = List(pname("A"), pname("B"))
    assertTree(q"given (..$types) = 1")(tree)
  }

  test("an anonymous given with unquoted parameter clauses, before Scala 3.6") {
    import dialects.Scala35
    val tree = q"given (using a: A): T = 1"
    val clause = tpc(Mod.Using(), tparam(List(Mod.Using()), "a", pname("A")))
    val clauses = List(clause)
    assertTree(q"given (...$clauses): T = 1")(tree)
    assertTree(q"given (..$clause): T = 1")(tree)
  }

  test("a given with an unquoted name and parameter clauses") {
    import dialects.Scala3
    val tree = q"given n(using a: A): T = 1"
    val name = tname("n")
    val clause = tpc(Mod.Using(), tparam(List(Mod.Using()), "a", pname("A")))
    val clauses = List(clause)
    assertTree(q"given $name(...$clauses): T = 1")(tree)
    assertTree(q"given $name(..$clause): T = 1")(tree)
  }

  test("a given with unquoted conditions") {
    import dialects.Scala3
    val clause = tpc(tparam("a", pname("A")), tparam("b", pname("B")))
    val clauses = List(clause)
    val anonymous = q"given (a: A, b: B) => T = 1"
    assertTree(q"given (...$clauses) => T = 1")(anonymous)
    assertTree(q"given (..$clause) => T = 1")(anonymous)
    val named = q"given n: (a: A, b: B) => T = 1"
    assertTree(q"given n: (...$clauses) => T = 1")(named)
    assertTree(q"given n: (..$clause) => T = 1")(named)
  }

  test("a named given with an unquoted tuple type") {
    import dialects.Scala3
    val tree = q"given n: (A, B) = 1"
    val types = List(pname("A"), pname("B"))
    assertTree(q"given n: (..$types) = 1")(tree)
  }

  test("a given with an unquoted name") {
    import dialects.Scala3
    val tree = q"given g: T = 1"
    assertTree(q"given ${q"g"}: T = 1")(tree)
    val q"given $g: T = 1" = tree
    assertTree(g)(q"g")
  }

  test("a colon lambda with an unquoted parameter") {
    import dialects.Scala3
    val tree = q"xs.map: x => y"
    assertTree(q"xs.map: ${tparam("x")} => y")(tree)
    val q"xs.map: $x => y" = tree
    assertTree(x)(tparam("x"))
  }

  test("an implicit lambda with an unquoted parameter") {
    import dialects.Scala3
    val tree = q"{ implicit x => y }"
    assertTree(q"{ implicit ${q"x"} => y }")(tree)
    val q"{ implicit $x => y }" = tree
    assertTree(x)(q"x")
  }

  test("a case with an unquoted pattern") {
    import dialects.Scala3
    val tree = q"x match { case y => z }"
    assertTree(q"x match { case ${p"y"} => z }")(tree)
    val q"x match { case $y => z }" = tree
    assertTree(y)(p"y")
  }

  test("a generator with an unquoted typed pattern") {
    import dialects.Scala3
    val tree = q"for (x: T <- y) z"
    assertTree(q"for (${p"x"}: T <- y) z")(tree)
    val q"for ($x: T <- y) z" = tree
    assertTree(x)(p"x")
  }

  test("a type selected from an unquote") {
    import dialects.Scala3
    val tree = q"a: b.C"
    assertTree(q"a: ${q"b"}.C")(tree)
    val q"a: $b.C" = tree
    assertTree(b)(q"b")
  }

  test("a named tuple type with an unquoted name") {
    import dialects.Scala3
    val tree = q"a: (x: B, y: C)"
    assertTree(q"a: (${t"x"}: B, y: C)")(tree)
    val q"a: ($x: B, y: C)" = tree
    assertTree(x)(t"x")
  }

  test("an import of an unquoted name") {
    import dialects.Scala3
    val tree = q"import a.b"
    assertTree(q"import a.${Name("b")}")(tree)
    val q"import a.$b" = tree
    assertTree(b)(Name("b"))
  }

  test("a using parameter with an unquoted type") {
    import dialects.Scala3
    val tree = q"def f(using T): Int"
    assertTree(q"def f(using ${t"T"}): Int")(tree)
    val q"def f(using $t): Int" = tree
    assertTree(t)(Some(t"T"))
  }

  test("a call of an unquote in a template") {
    import dialects.Scala3
    val tree = q"class A { f(1) }"
    assertTree(q"class A { ${q"f"}(1) }")(tree)
    val q"class A { $f(1) }" = tree
    assertTree(f)(q"f")
  }

}
