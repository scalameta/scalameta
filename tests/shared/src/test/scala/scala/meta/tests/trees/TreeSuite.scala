package scala.meta.tests
package trees

import scala.meta.*
import scala.meta.internal.trees.Unary
import scala.meta.parsers.Parse

import scala.annotation.nowarn

class TreeSuite extends TreeSuiteBase {

  test("Name.unapply") {
    assert(Name.unapply(Term.Name("a")).contains("a"))
    assert(Name.unapply(Type.Name("a")).contains("a"))
  }

  test("Tree.Block.unapply") {
    val a = Term.Name("a")
    def extract() = Tree.Block.unapply(Term.Block(List(a)))
    assertEquals(extract(), Some(List[Tree](a)))
  }

  test("Type.FunctionType.unapply") {
    val f = Type.Function(Type.FuncParamClause(List(pname("A"))), pname("B"))
    def extract() = Type.FunctionType.unapply(f)
    assertEquals(extract(), Some((f.paramClause, f.res)))
  }

  test("Importee.ClauseLike.importees") {
    def importees(clause: Importee.ClauseLike) = Importer(tname("a"), clause).clause.importees
      .map(_.syntax)
    val b = Importee.Name(Name("b"))
    val c = Importee.Name(Name("c"))
    assertEquals(importees(b), List("b"))
    assertEquals(importees(Importee.Clause(List(b, c))), List("b", "c"))
  }

  // https://github.com/scalameta/scalameta/issues/1193
  // The same `Term.Name` shape appears both at binding sites (definitions) and use sites
  // (references); `isDefinition`/`isReference` let callers tell them apart.
  test("Name.isDefinition/isReference: val binding vs use") {
    val tree = "val x = y".parseWith[Stat](dialects.Scala213).get
    val names = tree.collect { case n: Term.Name => n.value -> n }.toMap
    assert(names("x").isDefinition)
    assert(!names("x").isReference)
    assert(names("y").isReference)
    assert(!names("y").isDefinition)
  }

  test("Name.isDefinition/isReference: def binding vs use") {
    val tree = "def foo = bar".parseWith[Stat](dialects.Scala213).get
    val names = tree.collect { case n: Term.Name => n.value -> n }.toMap
    assert(names("foo").isDefinition)
    assert(names("bar").isReference)
  }

  test("Name.isReference: a parentless name is a reference") {
    val name = Term.Name("x")
    assert(name.isReference)
    assert(!name.isDefinition)
  }

  Seq(("+", Unary.Plus), ("-", Unary.Minus), ("~", Unary.Tilde), ("!", Unary.Not)).foreach {
    case (op, unary) => test(s"Unary.$unary") {
        import scala.meta.internal.trees.*
        assertEquals(unary.op, op)
        assertEquals(Unary.opMap.get(op), Some(unary))
        assert(op.isUnaryOp)
      }
  }

  test(s"Unary opMap size")(assertEquals(Unary.opMap.size, 4))

  test("parentOrNull/parentOrNoTree walk the parent chain without Option") {
    val tree = "val x = y".parseWith[Stat](dialects.Scala213).get
    val name = tree.collect { case n: Term.Name => n }.find(_.value == "y").get
    // one step up reaches the enclosing tree, matching the Option-based parent
    assertEquals(name.parentOrNull, name.parent.get)
    assertEquals(name.parentOrNoTree, name.parent.get)
    // `y`'s parent is the root `Defn.Val`, whose own parent is missing
    assert(name.parentOrNull ne null)
    assertEquals(name.parentOrNull.parentOrNull, null: Tree)
    assertEquals(name.parentOrNoTree.parentOrNoTree, Tree.NoTree)
    assertEquals(tree.parentOrNull, null: Tree)
    assertEquals(tree.parentOrNoTree, Tree.NoTree)
  }

  test("parentOrNull is null-safe; both bottom out correctly at the root/NoTree fixed point") {
    // parentOrNull guards a null receiver (its chain can yield null); parentOrNoTree does not
    assertEquals((null: Tree).parentOrNull, null: Tree)
    assertEquals(Tree.NoTree.parentOrNull, null: Tree)
    assertEquals(Tree.NoTree.parentOrNoTree, Tree.NoTree)
    // the sentinel is inert: it is not any real node category
    assert(!Tree.NoTree.is[Term])
    assert(!Tree.NoTree.is[Stat])
  }

  test("Tree.maybeParseAs: manual") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = tinfix(tname("foo"), tname("+"), tname("bar"))
    val obtained = tree.maybeParseAs[Stat].get
    assertTree(obtained)(tree)
    assert(obtained.origin.isInstanceOf[trees.Origin.Parsed])
    assertEquals(obtained.maybeParse.get, obtained)
  }

  test("Tree.maybeParseAs: parsed, same dialect") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Stat].get
    assertEquals(tree.maybeParseAs[Term].get, tree)
  }

  test("Tree.maybeParseAs: parsed, different dialect") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = {
      implicit val dialect: Dialect = dialects.Scala3
      tree.maybeParseAs[Stat].get
    }
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParseAs: parsed, different type") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo".parse[Term].get
    assertTree(tree.maybeParseAs[Type].get)(pname("foo"))
  }

  test("Tree.maybeParse: full implicit list") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParse(dialects.Scala3, implicitly).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.reparseAs: full implicit list") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.reparseAs[Stat](dialects.Scala3, implicitly).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParse: named implicit list") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParse(dialect = dialects.Scala3, parse = implicitly[Parse[Term]]).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.reparseAs: named implicit list") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.reparseAs[Stat](dialect = dialects.Scala3, parse = implicitly).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParse: full implicit list, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParse(dialects.Scala3, implicitly).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.reparseAs: full implicit list, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.reparseAs[Stat](dialects.Scala3, implicitly).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParse: named implicit list, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParse(dialect = dialects.Scala3, parse = implicitly[Parse[Term]]).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.reparseAs: named implicit list, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.reparseAs[Stat](dialect = dialects.Scala3, parse = implicitly).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParse: explicit dialect") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParseWith(dialects.Scala3).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParse: explicit dialect equivalent to the origin's, implicit one not") {
    val tree = "foo + bar".parseWith[Term](dialects.Scala213).get
    implicit val dialect: Dialect = dialects.Scala3
    assertEquals(tree.maybeParse.get.origin.dialectOpt, Some(dialects.Scala3))
    assertEquals(tree.maybeParseWith(dialects.Scala213).get, tree)
  }

  test("Tree.maybeParse: implicit dialect equivalent to the origin's, explicit one not") {
    val tree = "foo + bar".parseWith[Term](dialects.Scala213).get
    implicit val dialect: Dialect = dialects.Scala213
    assertEquals(tree.maybeParse.get, tree)
    assertEquals(tree.maybeParseWith(dialects.Scala3).get.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParseAs: explicit dialect, same type") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParseAsWith[Stat](dialects.Scala3).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParseAs: explicit dialect, different type") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo".parse[Term].get
    val obtained = tree.maybeParseAsWith[Type](dialects.Scala3).get
    assertTree(obtained)(pname("foo"))
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.reparseAs: explicit dialect") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.reparseAsWith[Stat](dialects.Scala3).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParse: explicit dialect, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParseWith(dialects.Scala3).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParseAs: explicit dialect, same type, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.maybeParseAsWith[Stat](dialects.Scala3).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.maybeParseAs: explicit dialect, different type, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo".parse[Term].get
    val obtained = tree.maybeParseAsWith[Type](dialects.Scala3).get
    assertTree(obtained)(pname("foo"))
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("Tree.reparseAs: explicit dialect, ParserImplicits") {
    import ParserImplicits.*
    implicit val dialect: Dialect = dialects.Scala213
    val tree = "foo + bar".parse[Term].get
    val obtained = tree.reparseAsWith[Stat](dialects.Scala3).get
    assertTree(obtained)(tree)
    assertEquals(obtained.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("#4351 copy preserves dialect: scala3-specific tree with inline") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn
      .Def(Nil, "m", Nil, None, blk(Defn.Def(Mod.Inline() :: Nil, "n", Nil, None, Lit.Unit())))
    val copy = {
      @nowarn("msg=never used|unused") // in scope to show that `copy` ignores it
      implicit val dialect: Dialect = dialects.Scala213
      tree.copy(body = tree.body)
    }
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
    assertEquals(copy.origin.dialectOpt, Some(dialects.Scala3))
    assertEquals(tree.structure, copy.structure)

    val expectedSyntax =
      """|def m = {
         |  inline def n = ()
         |}""".stripMargin.lf2nl
    // `.syntax` uses implicit dialect unless the tree is parsed
    assertEquals(tree.syntax, expectedSyntax)
    assertEquals(copy.syntax, expectedSyntax)
    // however, `.toString` attempts to take the dialect from the tree
    assertEquals(tree.toString, expectedSyntax)
    assertEquals(copy.toString, expectedSyntax)
  }

  test("Comment: newlines and a blank line after it") {
    def comment(text: String, newlinesAfter: Int) = Tree.Comment.newBuilder(List(Lit.String(text)))
      .newlinesAfter(newlinesAfter).result()
    val mlc0 = comment("/* c */", 0)
    val mlc1 = comment("/* c */", 1)
    val mlc2 = comment("/* c */", 2)
    val slc0 = comment("// c", 0)
    assertEquals(List(mlc0, mlc1, mlc2, slc0).map(_.hasBreakAfter), List(false, true, true, true))
    assertEquals(List(mlc0, mlc1, mlc2, slc0).map(_.hasBlankAfter), List(false, false, true, false))
    assertEquals(List(mlc1, mlc0).hasBreakAfter, false)
    assertEquals(List(mlc0, mlc1).hasBreakAfter, true)
    assertEquals(List(mlc2, mlc1).hasBlankAfter, false)
    assertEquals(List(mlc1, mlc2).hasBlankAfter, true)
    assertEquals(List(mlc1).hasBreakBetween, false)
    assertEquals(List(mlc0, mlc0).hasBreakBetween, false)
    assertEquals(List(mlc1, mlc0).hasBreakBetween, true)
    assertEquals(List(mlc0, slc0, mlc0).hasBreakBetween, true)
    assertEquals(List(mlc0, mlc0).hasBreakAfterAny, false)
    assertEquals(List(mlc1, mlc0).hasBreakAfterAny, true)
    assertEquals(List(mlc0, mlc1).hasBreakAfterAny, true)
  }

  test("Comments: newlines and a blank line around the group") {
    def comment(newlinesAfter: Int) = Tree.Comment.newBuilder(List(Lit.String("/* c */")))
      .newlinesAfter(newlinesAfter).result()
    def comments(newlinesBefore: Int, newlinesAfter: Int*) = Tree.Comments
      .newBuilder(newlinesAfter.map(comment).toList).newlinesBefore(newlinesBefore).result()
    val attached = comments(0, 0)
    val detached = comments(1, 0)
    val blank = comments(2, 0)
    val inner = comments(0, 1, 0)
    val after = comments(0, 0, 1)
    val all = List(attached, detached, blank, inner, after)
    assertEquals(all.map(_.hasBlankBefore), List(false, false, true, false, false))
    assertEquals(all.map(_.hasDetached), List(false, true, true, true, false))
    assertEquals(all.map(_.hasBreakAfter), List(false, false, false, false, true))
    assertEquals(all.map(_.hasBreakBeforeOrAfter), List(false, true, true, false, true))
    assertEquals(all.map(_.hasBreakAround), List(false, true, true, true, true))
    assertEquals(all.map(_.hasBlankAfter), List(false, false, false, false, false))
    assertEquals(comments(0, 2, 0).hasBlankAfter, false)
    assertEquals(comments(0, 0, 2).hasBlankAfter, true)
  }

}
