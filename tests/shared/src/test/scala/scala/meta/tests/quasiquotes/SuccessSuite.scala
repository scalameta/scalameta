package scala.meta.tests
package quasiquotes

import scala.meta.*
import scala.meta.dialects.Scala211
import scala.meta.internal.tokenizers.ScalametaTokenizer
import scala.meta.tokenizers.{Tokenize, Tokenized, TokenizerOptions}
import scala.meta.trees.Origin

import scala.annotation.nowarn

// FIXME: https://github.com/scalatest/scalatest/issues/1112
// I had to remove $ characters from all test names in this file.
// This is because ScalaTest seems to erroneously consider dollars to be name terminators,
// so it would spuriously crash with "duplicated test" exceptions for e.g.:
// test("1 p\"case $x: T => \"") { ... } and test("1 p\"case $x @ $y => \"") { .. }.

class SuccessSuite extends TreeSuiteBase {

  test("rank-0 liftables") {
    assertTree(q"foo[${42}]")(tapplytype(tname("foo"), int(42)))
    assertTree(q"${42}")(int(42))
  }

  test("rank-1 liftables") {
    @nowarn("msg=never used|unused") // scalac 2.12 does not detect that the quasiquote uses it
    implicit def custom: Lift[List[Int], Term.ArgClause] =
      Lift(lst => lst.map(x => q"${x * 2}".asInstanceOf[Term]))
    assertTree(q"foo(..${List(1, 2, 3)})")(tapply(tname("foo"), int(2), int(4), int(6)))
  }

  test("an Unlift of an option to an option of a narrower type") {
    val conv = implicitly[Unlift[Option[Type], Option[Type.Name]]]
    def load(tpe: Option[Type]) = conv(tpe).fold("no match")(x => (x: Option[Tree]).toString)
    assertEquals(load(None), "None")
    assertEquals(load(Some(t"A")), "Some(A)")
    assertEquals(load(Some(t"A[B]")), "no match")
  }

  test("an Unlift of a list of lists to lists of a narrower type") {
    val conv = implicitly[Unlift[List[List[Term]], List[List[Term.Name]]]]
    def load(terms: List[List[Term]]) = conv(terms).fold("no match")(_.toString)
    assertEquals(load(List(List(q"a"), Nil)), "List(List(a), List())")
    assertEquals(load(List(List(q"a", q"1"))), "no match")
  }

  test("1 Type.Var or Type.Name") {
    val q"1 match { case _: List[..$tpes] => }" = q"1 match { case _: List[t] => }"
    assertTrees(tpes*)(Type.Var(pname("t")))
  }

  test("2 Type.Var or Type.Name") {
    val q"1 match {case x: $tpe =>}" = q"1 match {case x: T =>}"
    assertTree(tpe)(pname("T"))
  }

  test("3 Type.Var or Type.Name") {
    val q"1 match {case x: $tpe =>}" = q"1 match {case x: t =>}"
    assertTree(tpe)(pname("t"))
  }

  test("1 p\"case x: T => \"") {
    val p"case $x: T => " = p"case x: T =>"
    assertTree(x)(patvar("x"))
  }

  test("2 p\"case x: T => \"") {
    val x = p"x"
    assertTree(p"case $x: T => ")(Case(Pat.Typed(patvar("x"), pname("T")), None, blk()))
  }

  test("1 p\"case x @ y => \"") {
    val p"case $x @ $y => " = p"case x @ List(1, 2, 3) =>"
    assertTree(x)(patvar("x"))
    assertTree(y)(Pat.Extract(tname("List"), List(int(1), int(2), int(3))))
  }

  test("2 p\"case x @ y => \"") {
    val x = p"x"
    val y = p"List(1, 2, 3)"
    assertTree(p"case $x @ $y => ")(Case(
      Pat.Bind(patvar("x"), Pat.Extract(tname("List"), List(int(1), int(2), int(3)))),
      None,
      blk(),
    ))
  }

  test("1 q\"foo(term, ..terms, term)\"") {
    val q"foo($term1, ..$terms, $term2)" = q"foo(x, y, z, q)"
    assertTree(term1)(tname("x"))
    assertEquals(terms.toString, "List(y, z)")
    assertTrees(terms*)(tname("y"), tname("z"))
    assertTree(term2)(tname("q"))
  }

  test("2 q\"foo(term, ..terms, term)\"") {
    val term = q"x"
    val terms = List(q"y", q"z")
    assertTree(q"foo($term, ..$terms, $term)")(
      tapply(tname("foo"), tname("x"), tname("y"), tname("z"), tname("x")),
    )
  }

  test("2 q\"foo(x, ..ys, z, ..ts)\"") {
    val x = q"1"
    val ys = List(q"2")
    val z = q"3"
    val ts = Nil
    assertTree(q"foo($x, ..$ys, $z, ..$ts)")(tapply(tname("foo"), int(1), int(2), int(3)))
  }

  test("1 val q\"type name[_] = _\"") {
    val q"type $name[$_] = $_" = q"type List[+A] = List[A]"
    assertTree(name)(pname("List"))
  }

  test("2 val q\"type name[a] = b\"") {
    val q"type $name[$a] = $b" = q"type List[+A] = List[A]"
    assertTree(name)(pname("List"))
    assertTree(a)(pparam(List(Mod.Covariant()), "A"))
    assertTree(b)(papply("List", "A"))
  }

  test("3 val q\"type name[a] = b\"") {
    val name = t"List"
    val a = tparam"+A"
    val b = t"B"
    assertTree(q"type $name[$a] = $b")(
      Defn.Type(Nil, pname("List"), List(pparam(List(Mod.Covariant()), "A")), pname("B"), noBounds),
    )
  }

  test("2 val q\"def x = {body: Int}\"") {
    val body = 42
    assertTree(q"def x = ${body: Int}")(Defn.Def(Nil, tname("x"), Nil, Nil, None, int(42)))
  }

  test("1 q\"name.this.id\"") {
    val q"$name.this.$x" = q"SuccessSuite.this.x"
    assertTree(name)(Name("SuccessSuite"))
    assertTree(x)(tname("x"))
  }

  test("2 q\"name.this.id\"") {
    val name = q"A"
    val x = q"B"
    // inconsistency with the test above planned, since Name can't be constructed directly
    assertTree(q"$name.this.$x")(tselect(Term.This("A"), "B"))
  }

  test("1 this variants") {
    val q"this" = q"this"
    val q"$clazz.this" = q"C.this"
    assertTree(clazz)(Name("C"))
  }

  test("2 this variants") {
    val clazz = t"C"
    assertTree(q"this")(Term.This(anon))
    assertTree(q"$clazz.this")(Term.This(pname("C")))
  }

  test("1 q\"name.super[name].id\"") {
    val q"$clazz.super[$tpe].$id" = q"A.super[B].x"
    assertTree(clazz)(Name("A"))
    assertTree(tpe)(Name("B"))
    assertTree(id)(tname("x"))
  }

  test("2 q\"name.super[name].id\"") {
    val clazz = q"A"
    val tpe = t"B"
    assertTree(q"$clazz.super[$tpe]")(Term.Super("A", pname("B")))
    val id = q"x"
    assertTree(q"$clazz.super[$tpe].$id")(tselect(Term.Super("A", pname("B")), "x"))
  }

  test("1 super variants") {
    val q"super" = q"super"
    val q"super[$tpe1]" = q"super[M]"
    val q"$clazz1.super" = q"C.super"
    val q"$clazz2.super[$tpe2]" = q"C.super[M]"
    assertTree(tpe1)(Name("M"))
    assertTree(tpe2)(Name("M"))
    assertTree(clazz1)(Name("C"))
    assertTree(clazz2)(Name("C"))
  }

  test("2 super variants") {
    val clazz = t"C"
    val tpe = t"M"
    assertTree(q"super")(Term.Super(anon, anon))
    assertTree(q"super[$tpe]")(Term.Super(anon, pname("M")))
    assertTree(q"$clazz.super")(Term.Super(pname("C"), anon))
    assertTree(q"$clazz.super[$tpe]")(Term.Super(pname("C"), pname("M")))
  }

  test("1 q\"expr.name\"") {
    val q"$expr.$name" = q"foo.bar"
    assertTree(expr)(tname("foo"))
    assertTree(name)(tname("bar"))
  }

  test("2 q\"expr.name\"") {
    val expr = q"foo"
    val name = q"bar"
    assertTree(q"$expr.$name")(tselect("foo", "bar"))
  }

  test("1 q\"expr(name)\"") {
    val q"$expr($name)" = q"foo(bar)"
    assertTree(expr)(tname("foo"))
    assertTree(name)(tname("bar"))
  }

  test("2 q\"expr(name)\"") {
    val expr = q"foo"
    val name = q"bar"
    assertTree(q"$expr($name)")(tapply(tname("foo"), tname("bar")))
  }

  test("1 q\"foo[..tpes]\"") {
    val q"$foo[..$types]" = q"foo[T, U]"
    assertEquals(foo.toString, "foo")
    assertEquals(types.toString, "[T, U]")
    assertTree(types)(Type.ArgClause(List(pname("T"), pname("U"))))
  }

  test("2 q\"foo[..tpes]\"") {
    val foo = q"foo"
    val types = List(t"T", t"U")
    assertTree(q"$foo[..$types]")(tapplytype(tname("foo"), pname("T"), pname("U")))
  }

  test("4 q\"foo[..tpes]\"") {
    val foo = q"foo"
    val types = List.empty[Type]
    assertTree(q"$foo[..$types]")(tapplytype(tname("foo"), types*))
    assertTree(q"$foo[..$types]()")(tapply(tapplytype(tname("foo"), types*)))
  }

  test("1 q\"expr name[..tpes] (..exprs)\"") {
    val q"$expr $name[..$tpes] (..$exprs)" = q"x method[T, U] (1, b)"
    assertTree(expr)(tname("x"))
    assertTree(name)(tname("method"))
    assertEquals(tpes.toString, "[T, U]")
    assertTree(tpes)(Type.ArgClause(List(pname("T"), pname("U"))))
    assertEquals(exprs.toString, "(1, b)")
    assertTrees(exprs*)(int(1), tname("b"))
  }

  test("2 q\"expr name[..tpes] (..exprs)\"") {
    val expr = q"x"
    val name = q"method"
    val tpes = List(t"T", t"U")
    val exprs = List(q"1", q"b")
    assertTree(q"$expr $name[..$tpes] (..$exprs)")(
      tinfix(tname("x"), "method", List(pname("T"), pname("U")), int(1), tname("b")),
    )
  }

  test("1 q\"a b c\"") {
    val q"$a $b $c" = q"x y z"
    assertTree(a)(tname("x"))
    assertTree(b)(tname("y"))
    assertTree(c)(tname("z"))
  }

  test("2 q\"a b c\"") {
    val a = q"x"
    val b = q"y"
    val c = q"z"
    assertTree(q"$a $b $c")(tinfix(tname("x"), "y", tname("z")))
  }

  test("1 q\"!expr\"") {
    val q"!$x" = q"!foo"
    assertTree(x)(tname("foo"))
  }

  test("2 q\"!expr\"") {
    val x = q"foo"
    assertTree(q"!$x")(Term.ApplyUnary(tname("!"), tname("foo")))
  }

  test("1 q\"~expr\"") {
    val q"~$x" = q"~foo"
    assertTree(x)(tname("foo"))
  }

  test("2 q\"~expr\"") {
    val expr = q"foo"
    assertTree(q"~$expr")(Term.ApplyUnary(tname("~"), tname("foo")))
  }

  test("1 q\"-expr\"") {
    val q"-$x" = q"-foo"
    assertTree(x)(tname("foo"))
  }

  test("2 q\"-expr\"") {
    val x = q"foo"
    assertTree(q"-$x")(Term.ApplyUnary(tname("-"), tname("foo")))
  }

  test("1 q\"+expr\"") {
    val q"+$x" = q"+foo"
    assertTree(x)(tname("foo"))
  }

  test("2 q\"+expr\"") {
    val x = q"foo"
    assertTree(q"+$x")(Term.ApplyUnary(tname("+"), tname("foo")))
  }

  test("1 q\"ref = expr\"") {
    val q"$ref = $expr" = q"a = b"
    assertTree(ref)(tname("a"))
    assertTree(expr)(tname("b"))
  }

  test("2 q\"ref = expr\"") {
    val ref = q"a"
    val expr = q"b"
    assertTree(q"$ref = $expr")(Term.Assign(tname("a"), tname("b")))
  }

  test("1 val q\"x.y = z.w\" = q\"a.b = c.d\"") {
    val q"$x.$y = $z.$w" = q"a.b = c.d"
    assertTree(x)(tname("a"))
    assertTree(y)(tname("b"))
    assertTree(z)(tname("c"))
    assertTree(w)(tname("d"))
  }

  test("2 val q\"x.y = z.w\" = q\"a.b = c.d\"") {
    val x = q"a"
    val y = q"b"
    val z = q"c"
    val w = q"d"
    assertTree(q"$x.$y = $z.$w")(Term.Assign(tselect("a", "b"), tselect("c", "d")))
  }

  test("q\"1 expr(...exprs) = expr\"") {
    val q"$expr1(...$exprs) = $expr2" = q"foo(a, b) = bar"
    assertTree(expr1)(tname("foo"))
    assertEquals(exprs.map(_.toString), List("(a, b)"))
    assertTrees(exprs*)(Term.ArgClause(List(tname("a"), tname("b"))))
    assertTree(expr2)(tname("bar"))
  }

  test("2 q\"expr(...exprs) = expr\"") {
    val expr1 = q"foo"
    val exprs = List(List(q"a", q"b"))
    val expr2 = q"bar"
    assertTree(q"$expr1(...$exprs) = $expr2")(
      Term.Assign(tapply(tname("foo"), tname("a"), tname("b")), tname("bar")),
    )
  }

  test("1 q\"expr(..exprs)(..exprs) = expr\"") {
    val q"$expr1(..$exprs1)(..$exprs2) = $expr2" = q"foo(a, b)(c) = bar"
    assertTree(expr1)(tname("foo"))
    assertEquals(exprs1.toString, "(a, b)")
    assertEquals(exprs2.toString, "(c)")
    assertTrees(exprs1*)(tname("a"), tname("b"))
    assertTrees(exprs2*)(tname("c"))
    assertTree(expr2)(tname("bar"))
  }

  test("2 q\"expr(..exprs)(..exprs) = expr\"") {
    val expr1 = q"foo"
    val exprs1 = List(q"a", q"b")
    val exprs2 = List(q"c")
    val expr2 = q"bar"
    assertTree(q"$expr1(..$exprs1)(..$exprs2) = $expr2")(
      Term.Assign(tapply(tapply(tname("foo"), tname("a"), tname("b")), tname("c")), tname("bar")),
    )
  }

  test("1 q\"(x, y: Int)\"") {
    val q"($x, y: Int)" = q"(x: X, y: Int)"
    assertTree(x)(Term.Ascribe(tname("x"), pname("X")))
  }

  test("2 q\"(x, y: Int)\"") {
    val x = q"x: X"
    assertTree(q"($x, y: Int)")(Term.Tuple(
      List(Term.Ascribe(tname("x"), pname("X")), Term.Ascribe(tname("y"), pname("Int"))),
    ))
  }

  test("1 q\"f(q, y: Y)") {
    val q"f($q, y: Y) = $r" = q"f(x: X, y: Y) = 1"
    assertTree(q)(Term.Ascribe(tname("x"), pname("X")))
    assertTree(r)(int(1))
  }

  test("2 q\"f(q, y: Y)") {
    val q = q"x: X"
    val r = q"1"
    assertTree(q"f($q, y: Y) = $r")(Term.Assign(
      tapply(tname("f"), Term.Ascribe(tname("x"), pname("X")), Term.Ascribe(tname("y"), pname("Y"))),
      int(1),
    ))
  }

  test("1 q\"return expr\"") {
    val q"return $expr" = q"return foo == bar"
    assertTree(expr)(tinfix(tname("foo"), "==", tname("bar")))
  }

  test("2 q\"return expr\"") {
    val expr = q"foo == bar"
    assertTree(q"return $expr")(Term.Return(tinfix(tname("foo"), "==", tname("bar"))))
  }

  test("1 q\"throw expr\"") {
    val q"throw $expr" = q"throw new RuntimeException"
    assertTree(expr)(Term.New(init("RuntimeException")))
  }

  test("2 q\"throw expr\"") {
    val expr = q"new RuntimeException"
    assertTree(q"throw $expr")(Term.Throw(Term.New(init("RuntimeException"))))
  }

  test("1 q\"expr: tpe\"") {
    val q"$exp: $tpe" = q"1: Double"
    assertTree(exp)(int(1))
    assertTree(tpe)(pname("Double"))
  }

  test("2 q\"expr: tpe\"") {
    val exp = q"1"
    val tpe = t"Double"
    assertTree(q"$exp: $tpe")(Term.Ascribe(int(1), pname("Double")))
  }

  test("1 q\"expr: ..@annots\"") {
    val q"$exprr: @q ..@$annotz @$ar" = q"foo: @q @w @e @r"
    assertTree(exprr)(tname("foo"))
    assertEquals(annotz.toString, "List(@w, @e)")
    assertTrees(annotz*)(Mod.Annot(init("w")), Mod.Annot(init("e")))
    assertTree(ar)(Mod.Annot(init("r")))
  }

  test("2 q\"expr: ..@annots\"") {
    val mods = List(mod"@w", mod"@e")
    assertTree(q"foo: @q ..@$mods @r")(Term.Annotate(
      tname("foo"),
      List(Mod.Annot(init("q")), Mod.Annot(init("w")), Mod.Annot(init("e")), Mod.Annot(init("r"))),
    ))
  }

  test("q\"(..exprs)\"") {
    val q"(..$terms)" = q"(y, z)"
    assertEquals(terms.toString, "List(y, z)")
    assertTrees(terms*)(tname("y"), tname("z"))
  }

  test("2 q\"(..exprs)\"") {
    val terms = List(q"y", q"z")
    assertTree(q"(..$terms)")(Term.Tuple(List(tname("y"), tname("z"))))
  }

  test("1 val q\"(..params)\" = q\"(x: Int, y: String)\"") {
    val q"(..$params)" = q"(x: Int, y: String)"
    assertEquals(params.toString, "List(x: Int, y: String)")
    assertTrees(params*)(
      Term.Ascribe(tname("x"), pname("Int")),
      Term.Ascribe(tname("y"), pname("String")),
    )
  }

  test("2 val q\"(..params)\" = q\"(x: Int, y: String)\"") {
    val params = List(q"x: Int", q"y: String")
    assertTree(q"(..$params)")(Term.Tuple(
      List(Term.Ascribe(tname("x"), pname("Int")), Term.Ascribe(tname("y"), pname("String"))),
    ))
  }

  test("1 q\"{ ..stats }\"") {
    val q"{foo; ..$statz; $astat}" = q"{foo; val a = x; val b = y; val c = z}"
    assertEquals(statz.toString, "List(val a = x, val b = y)")
    assertTrees(statz*)(
      Defn.Val(Nil, List(patvar("a")), None, tname("x")),
      Defn.Val(Nil, List(patvar("b")), None, tname("y")),
    )
    assertTree(astat)(Defn.Val(Nil, List(patvar("c")), None, tname("z")))
  }

  test("2 q\"{ ..stats }\"") {
    val stats = List(q"val x = 1", q"val y = 2")
    assertTree(q"{ ..$stats }")(blk(
      Defn.Val(Nil, List(patvar("x")), None, int(1)),
      Defn.Val(Nil, List(patvar("y")), None, int(2)),
    ))
  }

  test("1 q\"if (expr) expr else expr\"") {
    val q"if ($expr1) $expr2 else $expr3" = q"if (1 > 2) a else b"
    assertTree(expr1)(tinfix(int(1), ">", int(2)))
    assertTree(expr2)(tname("a"))
    assertTree(expr3)(tname("b"))
  }

  test("2 q\"if (expr) expr else expr\"") {
    val expr1 = q"1 > 2"
    val expr2 = q"a"
    val expr3 = q"b"
    assertTree(q"if ($expr1) $expr2 else $expr3")(
      Term.If(tinfix(int(1), ">", int(2)), tname("a"), tname("b"), Nil),
    )
  }

  test("1 q\"expr match { ..case cases }\"") {
    val q"$expr match { case bar => baz; ..case $casez; case q => w}" =
      q"foo match { case bar => baz; case _ => foo ; case q => w }"
    assertTree(expr)(tname("foo"))
    assertWithOriginalSyntax(casez*)("case _ => foo ;")("case _ => foo")
    assertTrees(casez*)(Case(patwildcard, None, tname("foo")))
  }

  test("2 q\"expr match { ..case cases }\"") {
    val q"$expr match { case bar => baz; ..case $casez; case _ => foo }" =
      q"foo match { case bar => baz; case _ => foo }"
    assertTree(expr)(tname("foo"))
    assert(casez.isEmpty)
  }

  test("3 q\"expr match { ..case cases }\"") {
    val q"$expr match { ..case $casez }" = q"foo match { case bar => baz; case _ => foo }"
    assertTree(expr)(tname("foo"))
    assertWithOriginalSyntax(casez*)("case bar => baz;", "case _ => foo")(
      "case bar => baz",
      "case _ => foo",
    )
    assertTrees(casez*)(Case(patvar("bar"), None, tname("baz")), Case(patwildcard, None, tname("foo")))
  }

  test("4 q\"expr match { ..case cases }\"") {
    val expr = q"foo"
    val casez = List(p"case a => b", p"case q => w")
    assertTree(q"$expr match { ..case $casez }")(
      tmatch(tname("foo"), Case(patvar("a"), None, tname("b")), Case(patvar("q"), None, tname("w"))),
    )
  }

  test("5 q\"expr match { ..case cases }\"") {
    val term = q"_.toString match { case s => s }"
    val q"$expr match { ..case $casez }" = term.asInstanceOf[Term.AnonymousFunction].body
    assertTree(expr)(tselect(Term.Placeholder(), "toString"))
    assertTrees(casez*)(Case(patvar("s"), None, tname("s")))
  }

  test("1 q\"try expr catch { ..case cases } finally expropt\"") {
    val q"try $expr catch { case $case1 ..case $cases; case $case2 } finally $expropt" =
      q"try foo catch { case a => b; case _ => bar; case 1 => 2; case q => w} finally baz"
    assertTree(expr)(tname("foo"))
    assertWithOriginalSyntax(cases*)("case _ => bar;", "case 1 => 2;")(
      "case _ => bar",
      "case 1 => 2",
    )
    assertTrees(cases*)(Case(patwildcard, None, tname("bar")), Case(int(1), None, int(2)))
    assertTree(case1)(Case(patvar("a"), None, tname("b")))
    assertTree(case2)(Case(patvar("q"), None, tname("w")))
    assertTree(expropt)(Some(tname("baz")))
  }

  test("2 q\"try expr catch { ..case cases } finally expropt\"") {
    val expr = q"foo"
    val cases = List(p"case _ => bar", p"case 1 => 2")
    val case1 = p"case a => b"
    val case2 = p"case q => w"
    val expropt = q"baz"
    assertTree(q"try $expr catch { case $case1 ..case $cases; case $case2 } finally $expropt")(
      Term.Try(
        tname("foo"),
        List(
          Case(patvar("a"), None, tname("b")),
          Case(patwildcard, None, tname("bar")),
          Case(int(1), None, int(2)),
          Case(patvar("q"), None, tname("w")),
        ),
        Some(tname("baz")),
      ),
    )
  }

  test("0 q\"try expr catch expr finally expropt\"") {
    val q"try $expr catch $exprr finally $expropt" = q"try foo catch pf finally bar"
    assertTree(expr)(tname("foo"))
    assertTree(exprr)(tname("pf"))
    assertTree(expropt)(Some(tname("bar")))
  }

  test("1 q\"try expr catch expr finally expropt\"") {
    val q"try $expr catch $exprr finally $expropt" = q"try { foo } catch { pf } finally { bar }"
    assertTree(expr)(blk(tname("foo")))
    assertTree(exprr)(blk(tname("pf")))
    assertTree(expropt)(Some(blk(tname("bar"))))
  }

  test("2 q\"try expr catch expr finally expropt\"") {
    val expr = q"{ foo }"
    val exprr = q"pf"
    val expropt = q"{ bar }"
    assertTree(q"try $expr catch $exprr finally $expropt")(
      Term.TryWithHandler(blk(tname("foo")), tname("pf"), Some(blk(tname("bar")))),
    )
  }

  test("q\"(i: Int) => 42\"")(assertTree(q"(i: Int) => 42")(tfunc(tparam("i", "Int"))(int(42))))

  test("1 q\"(..params) => expr\"") {
    val q"(..$paramz) => $expr" = q"(x: Int, y: String) => 42"
    assertEquals(paramz.toString, "(x: Int, y: String)")
    assertTrees(paramz*)(tparam("x", "Int"), tparam("y", "String"))
    assertTree(expr)(int(42))
  }

  test("2 q\"(..params) => expr\"") {
    val paramz = List(param"x: Int", param"y: String")
    val expr = q"42"
    assertTree(q"(..$paramz) => $expr")(tfunc(tparam("x", "Int"), tparam("y", "String"))(int(42)))
  }

  test("1 val q\"(..q, y: Y, e) => r\" = q\"(x: X, y: Y, z: Z) => 1\"") {
    val q"(..$q, y: Y, $e) => $r" = q"(x: X, y: Y, z: Z) => 1"
    assertEquals(q.toString, "List(x: X)")
    assertTrees(q*)(tparam("x", "X"))
    assertTree(e)(tparam("z", "Z"))
    assertTree(r)(int(1))
  }

  test("2 val q\"(..q, y: Y, e) => r\" = q\"(x: X, y: Y, z: Z) => 1\"") {
    val q = List(param"x: X")
    val e = param"z: Z"
    val r = q"1"
    assertTree(q"(..$q, y: Y, $e) => $r")(
      tfunc(tparam("x", "X"), tparam("y", "Y"), tparam("z", "Z"))(int(1)),
    )
  }

  test("1 q\"{ ..case cases }\"") {
    val q"{ ..case $cases }" = q"{ case i: Int => i + 1 }"
    assertTrees(cases*)(
      Case(Pat.Typed(patvar("i"), pname("Int")), None, tinfix(tname("i"), "+", int(1))),
    )
  }

  test("2 q\"{ ..case cases }\"") {
    val cases = List(p"case i: Int => i + 1")
    assertTree(q"{ ..case $cases }")(Term.PartialFunction(List(
      Case(Pat.Typed(patvar("i"), pname("Int")), None, tinfix(tname("i"), "+", int(1))),
    )))
  }

  test("1 q\"while (expr) expr\"") {
    val q"while ($expr1) $expr2" = q"while (foo) bar"
    assertTree(expr1)(tname("foo"))
    assertTree(expr2)(tname("bar"))
  }

  test("2 q\"while (expr) expr\"") {
    val expr1 = q"foo"
    val expr2 = q"bar"
    assertTree(q"while ($expr1) $expr2")(Term.While(tname("foo"), tname("bar")))
  }

  test("1 q\"do expr while(expr)\"") {
    val q"do $expr1 while($expr2)" = q"do foo while (bar)"
    assertTree(expr1)(tname("foo"))
    assertTree(expr2)(tname("bar"))
  }

  test("2 q\"do expr while(expr)\"") {
    val expr1 = q"foo"
    val expr2 = q"bar"
    assertTree(q"do $expr1 while($expr2)")(Term.Do(tname("foo"), tname("bar")))
  }

  test("1 q\"for (..enumerators) expr\"") {
    val q"for ($enum1; ..$enumerators; if $cond; $enum2) $exprr" =
      q"for (a <- as; x <- xs; y <- ys; if bar; b <- bs) foo(x, y)"
    assertEquals(enumerators.toString, "List(x <- xs, y <- ys)")
    assertTrees(enumerators*)(
      Enumerator.Generator(patvar("x"), tname("xs")),
      Enumerator.Generator(patvar("y"), tname("ys")),
    )
    assertTree(cond)(tname("bar"))
    assertTree(enum1)(Enumerator.Generator(patvar("a"), tname("as")))
    assertTree(enum2)(Enumerator.Generator(patvar("b"), tname("bs")))
    assertTree(exprr)(tapply(tname("foo"), tname("x"), tname("y")))
  }

  test("2 q\"for (..enumerators) expr\"") {
    val a = enumerator"a <- as"
    val b = enumerator"b <- bs"
    val ab = List(a, b)
    assertTree(q"for (..$ab) foo")(Term.For(
      List(
        Enumerator.Generator(patvar("a"), tname("as")),
        Enumerator.Generator(patvar("b"), tname("bs")),
      ),
      tname("foo"),
    ))
  }

  test("1 q\"for (..enumerators) yield expr\"") {
    val q"for (a <- as; ..$enumerators; b <- bs) yield $expr" =
      q"for (a <- as; x <- xs; y <- ys; b <- bs) yield foo(x, y)"
    assertEquals(enumerators.toString, "List(x <- xs, y <- ys)")
    assertTrees(enumerators*)(
      Enumerator.Generator(patvar("x"), tname("xs")),
      Enumerator.Generator(patvar("y"), tname("ys")),
    )
    assertTree(expr)(tapply(tname("foo"), tname("x"), tname("y")))
  }

  test("2 q\"for (..enumerators) yield expr\"") {
    val a = enumerator"a <- as"
    val b = enumerator"b <- bs"
    val ab = List(a, b)
    assertTree(q"for (..$ab) yield foo")(Term.ForYield(
      List(
        Enumerator.Generator(patvar("a"), tname("as")),
        Enumerator.Generator(patvar("b"), tname("bs")),
      ),
      tname("foo"),
    ))
  }

  test("3 q\"for (..enumerators) yield expr\"") {
    val term = q"for (x <- _) yield x"
    val q"for (..$enumerators) yield $expr" = term.asInstanceOf[Term.AnonymousFunction].body
    assertTrees(enumerators*)(Enumerator.Generator(patvar("x"), Term.Placeholder()))
    assertTree(expr)(tname("x"))
  }

  test("4 q\"for (..enumerators) yield expr\"") {
    val ab = List(enumerator"a <- as")
    val tree = Term.AnonymousFunction(
      Term.ForYield(List(Enumerator.Generator(patvar("a"), tname("as"))), Term.Placeholder()),
    )
    assertTree(q"for (..$ab) yield _")(tree)
  }

  test("5 q\"for (..enumerators) yield expr\"") {
    val ab = List(enumerator"a <- as")
    val tree = Term.AnonymousFunction(Term.ForYield(
      List(Enumerator.Generator(patvar("a"), tname("as")), Enumerator.Guard(Term.Placeholder())),
      tname("a"),
    ))
    assertTree(q"for (..$ab; if _) yield a")(tree)
  }

  test("1 q\"new { ..stat } with ..inits { self => ..stats }\"") {
    val q"new $x" = q"new Foo"
    assertTree(x)(init("Foo"))
  }

  test("2 q\"new { ..stat } with ..inits { self => ..stats }\"") {
    val q"new {..$stats; val b = 4} with $a {$tself => ..$statz}" =
      q"new {val a = 2; val b = 4} with A { self => val b = 3 }"
    assertEquals(stats.toString, "List(val a = 2)")
    assertTrees(stats*)(Defn.Val(Nil, List(patvar("a")), None, int(2)))
    assertTree(a)(init("A"))
    assertTree(tself)(Some(self("self")))
    assertEquals(statz.toString, "List(val b = 3)")
    assertTrees(statz*)(Defn.Val(Nil, List(patvar("b")), None, int(3)))
  }

  test("3 q\"new { ..stat } with ..inits { self => ..stats }\"") {
    val q"new X with T { $self => def m = 42}" = q"new X with T { def m = 42 }"
    assertTree(self)(None)
  }

  test("4 q\"new { ..stat } with ..inits { self => ..stats }\"") {
    val stats = List(q"val a = 2")
    val a = init"A"
    val self1 = self"self: A"
    val statz = List(q"val b = 3")
    assertTree(q"new {..$stats; val b = 4} with $a {$self1 => ..$statz}")(Term.NewAnonymous(Template(
      List(
        Defn.Val(Nil, List(patvar("a")), None, int(2)),
        Defn.Val(Nil, List(patvar("b")), None, int(4)),
      ),
      List(init("A")),
      self("self", "A"),
      List(Defn.Val(Nil, List(patvar("b")), None, int(3))),
      Nil,
    )))
  }

  test("q\"new K(..args)(..args) = expr\"") {
    val a = List(q"1")
    val b = List(q"0")
    val tree = Term.Assign(tapply(Term.New(init("K", List(int(1)))), int(0)), int(5))
    assertTree(q"new K(..$a)(..$b) = 5")(tree)
  }

  test("val q\"new init(arg)(arg) = expr\"") {
    val q"new $c($a)($b) = $r" = q"new K(1)(0) = 5"
    assertTrees(c, a, b, r)(pname("K"), int(1), int(0), int(5))
  }

  test("q\"_\"")(assertTree(q"_")(Term.Placeholder()))

  test("1 q\"expr _\"") {
    val q"$expr _" = q"foo _"
    assertTree(expr)(tname("foo"))
  }

  test("2 q\"expr _\"") {
    val expr = q"foo"
    assertTree(q"$expr _")(Term.Eta(tname("foo")))
  }

  test("1 q\"expr: _*\"") {
    val q"$expr: _*" = q"foo: _*"
    assertTree(expr)(tname("foo"))
  }

  test("2 arg\"expr: _*\"") {
    val expr = q"foo"
    assertTree(q"$expr: _*")(Term.Repeated(tname("foo")))
  }

  test("1 q\"lit\"") {
    val q"$x" = q"42"
    assertTree(x)(int(42))
  }

  test("2 q\"lit\"") {
    val lit = q"42"
    assertTree(q"$lit")(int(42))
  }

  test("1 t\"ref.tname\"") {
    val t"$ref.$name" = t"X.Y"
    assertTree(ref)(tname("X"))
    assertTree(name)(pname("Y"))
  }

  test("2 t\"ref.tname\"") {
    val ref = q"X"
    val name = t"Y"
    assertTree(t"$ref.$name")(pselect("X", "Y"))
  }

  test("1 t\"tpe#tname\"") {
    val t"$tpe#$name" = t"X#Y"
    assertTree(tpe)(pname("X"))
    assertTree(name)(pname("Y"))
  }

  test("2 t\"tpe#tname\"") {
    val tpe = t"X"
    val name = t"Y"
    assertTree(t"$tpe#$name")(Type.Project(pname("X"), pname("Y")))
  }

  test("1 t\"ref.type\"") {
    val t"$ref.type" = t"X.type"
    assertTree(ref)(tname("X"))
  }

  test("2 t\"ref.type\"") {
    val ref = q"X"
    assertTree(t"$ref.type")(Type.Singleton(tname("X")))
  }

  /*
   Issue #462
   */
  test("3 t\"ref.type\"") {
    val ref = q"X.a"
    assertTree(t"$ref.type")(Type.Singleton(tselect("X", "a")))
  }

  test("1 t\"tpe[..tpes]") {
    val t"$tpe[..$tpes]" = t"X[Y, Z]"
    assertTree(tpe)(pname("X"))
    assertEquals(tpes.toString, "[Y, Z]")
    assertTree(tpes)(Type.ArgClause(List(pname("Y"), pname("Z"))))
  }

  test("2 t\"tpe[..tpes]") {
    val tpe = t"X"
    val tpes = List(t"Y", t"Z")
    assertTree(t"$tpe[..$tpes]")(papply("X", "Y", "Z"))
  }

  test("1 t\"tpe tname tpe\"") {
    val t"$tpe1 $name $tpe2" = t"X Y Z"
    assertTree(tpe1)(pname("X"))
    assertTree(name)(pname("Y"))
    assertTree(tpe2)(pname("Z"))
  }

  test("2 t\"tpe tname tpe\"") {
    val tpe1 = t"X"
    val name = t"Y"
    val tpe2 = t"Z"
    assertTree(t"$tpe1 $name $tpe2")(pinfix("X", "Y", pname("Z")))
  }

  test("1 t\"(..tpes) => tpe\"") {
    val t"(..$tpes) => $tpe" = t"(X, Y) => Z"
    assertEquals(tpes.toString, "(X, Y)")
    assertTree(tpes)(Type.FuncParamClause(List(pname("X"), pname("Y"))))
    assertTree(tpe)(pname("Z"))
  }

  test("2 t\"(..tpes) => tpe\"") {
    val tpes: List[Type] = List(t"X", t"Y")
    val tpe = t"Z"
    assertTree(t"(..$tpes) => $tpe")(pfunc(pname("X"), pname("Y"))(pname("Z")))
  }

  test("1 t\"(..tpes)\"") {
    val t"(..$tpes)" = t"(X, Y)"
    assertEquals(tpes.toString, "List(X, Y)")
    assertTrees(tpes*)(pname("X"), pname("Y"))
  }

  test("t\"(..tpes)\"") {
    val tpes = List(t"X", t"Y")
    assertTree(t"(..$tpes)")(Type.Tuple(List(pname("X"), pname("Y"))))
  }

  test("1 t\"tpe { ..stats }\"") {
    val t"$tpe {..$stats}" = t"A with B with C { val a: A; val b: B }"
    assertEquals(tpe.toString, "Some(A with B with C)")
    assertTree(tpe)(Some(Type.With(Type.With(pname("A"), pname("B")), pname("C"))))
    assertEquals(stats.toString, "{ val a: A; val b: B }")
    assertTrees(stats*)(
      Decl.Val(Nil, List(patvar("a")), pname("A")),
      Decl.Val(Nil, List(patvar("b")), pname("B")),
    )
  }

  test("2 t\"tpe { ..stats }\"") {
    val tpe = t"X with Y"
    val stats = List(q"val a: A", q"val b: B")
    assertTree(t"$tpe { ..$stats }")(Type.Refine(
      Some(Type.With(pname("X"), pname("Y"))),
      List(Decl.Val(Nil, List(patvar("a")), pname("A")), Decl.Val(Nil, List(patvar("b")), pname("B"))),
    ))
  }

  test("1 t\"tpe { stat }\"") {
    val t"$tpe { $stat }" = t"X { val a: A }"
    assertTree(tpe)(Some(pname("X")))
    assertTree(stat)(Decl.Val(Nil, List(patvar("a")), pname("A")))
  }

  test("2 t\"tpe { stat }\"") {
    val stat = q"val a: A"
    assertTree(t"A { $stat }")(
      Type.Refine(Some(pname("A")), List(Decl.Val(Nil, List(patvar("a")), pname("A")))),
    )
  }

  test("1 t\"tpe forSome { ..stats }\"") {
    val t"$tpe forSome { ..$stats }" = t"X forSome { val a: A; val b: B }"
    assertTree(tpe)(pname("X"))
    assertEquals(stats.toString, "{ val a: A; val b: B }")
    assertTrees(stats*)(
      Decl.Val(Nil, List(patvar("a")), pname("A")),
      Decl.Val(Nil, List(patvar("b")), pname("B")),
    )
  }

  test("2 t\"tpe forSome { ..stats }\"") {
    val tpe = t"X"
    val stats = List(q"val a:A", q"val b:B")
    assertTree(t"$tpe forSome { ..$stats }")(Type.Existential(
      pname("X"),
      List(Decl.Val(Nil, List(patvar("a")), pname("A")), Decl.Val(Nil, List(patvar("b")), pname("B"))),
    ))
  }

  test("1 t\"tpe ..@annots\"") {
    val t"$tpe ..@$annots" = t"X @a @b"
    assertTree(tpe)(pname("X"))
    assertEquals(annots.toString, "List(@a, @b)")
    assertTrees(annots*)(Mod.Annot(init("a")), Mod.Annot(init("b")))
  }

  test("2 t\"tpe ..@annots\"") {
    val tpe = t"X"
    val annots = List(mod"@a", mod"@b")
    assertTree(t"$tpe ..@$annots")(
      Type.Annotate(pname("X"), List(Mod.Annot(init("a")), Mod.Annot(init("b")))),
    )
  }

  test("1 t\"[..tparams] =>> tpe\"") {
    val t"[..$tparams] =>> $tpe" = t"[T] =>> (T, T)"
    assertEquals(tparams.toString, "[T]")
    assertTree(tparams)(ppc(pparam("T")))
    assertEquals(tpe.toString, "(T, T)")
  }

  test("2 t\"(..tparams) =>> tpe\"") {
    val tparams = List(tparam"T")
    val tpe = t"(T, T)"
    assertTree(t"[..$tparams] =>> $tpe")(
      Type.Lambda(List(pparam("T")), Type.Tuple(List(pname("T"), pname("T")))),
    )
  }

  test("1 t\"_ >: tpeopt <: tpeopt\"") {
    val t"_ >: $tpe1 <: $tpe2" = t"_ >: X <: Y"
    assertTree(tpe1)(Some(pname("X")))
    assertTree(tpe2)(Some(pname("Y")))
  }

  test("2 t\"_ >: tpeopt <: tpeopt\"") {
    val tpe1 = t"X"
    val tpe2 = t"Y"
    assertTree(t"_ >: $tpe1 <: $tpe2")(pwildcard(bounds("X", "Y")))
  }

  test("1 t\"=> tpe\"") {
    val t"=> $tpe" = t"=> X"
    assertTree(tpe)(pname("X"))
  }

  test("2 t\"=> tpe\"") {
    val tpe = t"X"
    assertTree(t"=> $tpe")(Type.ByName(pname("X")))
  }

  test("1 t\"tpe *\"") {
    val t"$tpe*" = t"X*"
    assertTree(tpe)(pname("X"))
  }

  test("2 t\"tpe *\"") {
    val tpe = t"X"
    assertTree(t"$tpe*")(Type.Repeated(pname("X")))
  }

  test("t\"lit\"") {
    val lit = q"1"
    assertTree(t"$lit")(int(1))
  }

  test("p\"_\"")(assertTree(p"_")(patwildcard))

  test("p\"name\"")(assertTree(p"name")(patvar("name")))

  test("p\"x\"")(assertTree(p"x")(patvar("x")))

  test("p\"X\"")(assertTree(p"X")(patvar("X")))

  test("p\"`x`\"")(assertTree(p"`x`")(tname("x")))

  test("p\"`X`\"")(assertTree(p"`X`")(tname("X")))

  test("1 p\"pat @ pat\"") {
    val p"$pat1 @ $pat2" = p"x @ y"
    assertTree(pat1)(patvar("x"))
    assertTree(pat2)(patvar("y"))
  }

  test("2 p\"pat1 @ pat\"") {
    val pat1 = p"x"
    val pat2 = p"y"
    assertTree(p"$pat1 @ $pat2")(Pat.Bind(patvar("x"), patvar("y")))
  }

  test("1 p\"pat | pat\"") {
    val p"$pat1 | $pat2" = p"x | y"
    assertTree(pat1)(patvar("x"))
    assertTree(pat2)(patvar("y"))
  }

  test("2 p\"pat | pat\"") {
    val pat1 = q"X"
    val pat2 = q"Y"
    assertTree(p"$pat1 | $pat2")(Pat.Alternative(tname("X"), tname("Y")))
  }

  test("3 p\"pat | pat\"") {
    val pat1 = p"`X`"
    val pat2 = q"Y"
    assertTree(p"$pat1 | $pat2")(Pat.Alternative(tname("X"), tname("Y")))
  }

  test("1 p\"(..pats)\"") {
    val p"(..$pats)" = p"(X, Y)"
    assertEquals(pats.toString, "List(X, Y)")
    assertTrees(pats*)(tname("X"), tname("Y"))
  }

  test("2 p\"(..pats)\"") {
    val pats = List(p"x", p"y")
    assertTree(p"(..$pats)")(Pat.Tuple(List(patvar("x"), patvar("y"))))
  }

  test("3 p\"(..pats)\"") {
    val pats = List(p"`X`", q"Y")
    assertTree(p"(..$pats)")(Pat.Tuple(List(tname("X"), tname("Y"))))
  }

  test("p\"(..pats) :: pat\"") {
    val pats = List(p"a", p"b")
    val tuple = Pat.Tuple(List(patvar("a"), patvar("b")))
    assertTree(p"(..$pats) :: c")(patinfix(tuple, "::", patvar("c")))
  }

  test("1 p\"expr(..pats)\"") {
    val p"$expr(..$pats)" = p"x[A, B](Q, W)"
    assertTree(expr)(tapplytype(tname("x"), pname("A"), pname("B")))
    assertEquals(pats.toString, "(Q, W)")
    assertTrees(pats*)(tname("Q"), tname("W"))
  }

  test("2 p\"expr(..pats)\"") {
    val p"$expr(..$pats)" = p"x(Q, W)"
    assertTree(expr)(tname("x"))
    assertEquals(pats.toString, "(Q, W)")
    assertTrees(pats*)(tname("Q"), tname("W"))
  }

  test("3 p\"expr(..pats)\"") {
    val ref = q"x"
    val tpes = List(t"A", t"B")
    val pats = List(q"Q", q"W")
    assertTree(p"$ref[..$tpes](..$pats)")(
      Pat.Extract(tapplytype(tname("x"), pname("A"), pname("B")), List(tname("Q"), tname("W"))),
    )
  }

  test("4 p\"expr(..pats)\"") {
    val ref = q"`x`"
    val tpes = List(t"`A`", t"B")
    val pats = List(p"`Q`", q"W")
    assertTree(p"$ref[..$tpes](..$pats)")(
      Pat.Extract(tapplytype(tname("x"), pname("A"), pname("B")), List(tname("Q"), tname("W"))),
    )
  }

  /*
   Issue #462
   */
  test("5 p\"expr(..pats)\"") {
    val ref = q"x.a"
    val tpes = List(t"A", t"B")
    val pats = List(q"Q", q"W")
    assertTree(p"$ref[..$tpes](..$pats)")(
      Pat.Extract(tapplytype(tselect("x", "a"), pname("A"), pname("B")), List(tname("Q"), tname("W"))),
    )
  }

  test("1 p\"pat name (..pats)\"") {
    val p"$pat $name (..$pats)" = p"x y (Q, W)"
    assertTree(pat)(patvar("x"))
    assertTree(name)(tname("y"))
    assertEquals(pats.toString, "(Q, W)")
    assertTrees(pats*)(tname("Q"), tname("W"))
  }

  test("2 p\"pat name (..pats)\"") {
    val pat = p"x"
    val name = q"y"
    val pats = List(q"Q", q"W")
    assertTree(p"$pat $name (..$pats)")(patinfix(patvar("x"), "y", tname("Q"), tname("W")))
  }

  test("3 p\"pat name (..pats)\"") {
    val pat = p"`x`"
    val name = q"y"
    val pats = List(q"Q", q"W")
    assertTree(p"$pat $name (..$pats)")(patinfix(tname("x"), "y", tname("Q"), tname("W")))
  }

  test("1 p\"pat: ptpe\"") {
    val p"$pat: $ptpe" = p"x: Y"
    assertTree(pat)(patvar("x"))
    assertTree(ptpe)(pname("Y"))
  }

  test("2 p\"pat: ptpe\"") {
    val pat = p"x"
    val ptpe = t"Y"
    assertTree(p"$pat: $ptpe")(Pat.Typed(patvar("x"), pname("Y")))
  }

  test("1 p\"expr.name\"") {
    val p"$expr.$name" = p"x.y"
    assertTree(expr)(tname("x"))
    assertTree(name)(tname("y"))
  }

  test("2 p\"expr.name\"") {
    val expr = q"x"
    val name = q"y"
    assertTree(p"$expr.$name")(tselect("x", "y"))
  }

  test("3 p\"expr.name\"") {
    val expr = q"`x`"
    val name = q"y"
    assertTree(p"$expr.$name")(tselect("x", "y"))
  }

  test("p\"lit\"") {
    val lit = q"1"
    assertTree(p"$lit")(int(1))
  }

  test("1 p\"case pat if expropt => expr\"") {
    val p"case $pat if $expropt => $expr" = p"case X if foo => bar"
    assertTree(pat)(tname("X"))
    assertTree(expropt)(Some(tname("foo")))
    assertTree(expr)(tname("bar"))
  }

  test("2 p\"case pat if expropt => expr\"") {
    val pat = q"X"
    val expropt = q"foo"
    val expr = q"bar"
    assertTree(p"case $pat if $expropt => $expr")(Case(tname("X"), Some(tname("foo")), tname("bar")))
  }

  test("3 p\"case pat if expropt => expr\"") {
    val pat = p"`X`"
    val expropt = q"`foo`"
    val expr = q"`bar`"
    assertTree(p"case $pat if $expropt => $expr")(Case(tname("X"), Some(tname("foo")), tname("bar")))
  }

  test("1 p\"_*\"")(assertTree(p"case List(_*) =>")(
    Case(Pat.Extract(tname("List"), List(Pat.SeqWildcard())), None, blk()),
  ))

  test("2 p\"_*\"")(assertTree(p"_*")(Pat.SeqWildcard()))

  test("1 p\"pat\"") {
    val pat = p"X"
    assertTree(p"$pat")(patvar("X"))
  }

  test("2 p\"pat\"") {
    val pat = p"`X`"
    assertTree(p"$pat")(tname("X"))
  }

  test("1 q\"..mods val ..pats: tpe\"") {
    val q"..$mods val ..$pats: $tpe" = q"private final val x, y: T"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertEquals(pats.toString, "List(x, y)")
    assertTrees(pats*)(patvar("x"), patvar("y"))
    assertTree(tpe)(pname("T"))
  }

  test("2 q\"..mods val ..pats: tpe\"") {
    val mods = List(mod"private", mod"final")
    val pats = List(p"x", p"y")
    val tpe = t"T"
    assertTree(q"..$mods val ..$pats: $tpe")(
      Decl.Val(List(Mod.Private(anon), Mod.Final()), List(patvar("x"), patvar("y")), pname("T")),
    )
  }

  test("1 q\"..mods var ..pats: tpe\"") {
    val q"..$mods var ..$pats: $tpe" = q"private final var x, y: T"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertEquals(pats.toString, "List(x, y)")
    assertTrees(pats*)(patvar("x"), patvar("y"))
    assertTree(tpe)(pname("T"))
  }

  test("2 q\"..mods var ..pats: tpe\"") {
    val mods = List(mod"private", mod"final")
    val pats = List(p"x", p"y")
    val tpe = t"T"
    assertTree(q"..$mods var ..$pats: $tpe")(
      Decl.Var(List(Mod.Private(anon), Mod.Final()), List(patvar("x"), patvar("y")), pname("T")),
    )
  }

  test("1 q\"..mods def name[..tparams](...paramss): tpe\"") {
    val q"..$mods def $name[..$tparams](...$paramss): $tpe" =
      q"private final def m[T, W](x: X, y: Y): R"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(tname("m"))
    checkTree(tparams, "[T, W]")(ppc(pparam("T"), pparam("W")))
    assertEquals(paramss.lengthCompare(1), 0)
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
    assertTree(tpe)(pname("R"))
  }

  test("2 q\"..mods def name[..tparams](...paramss): tpe\"") {
    val mods = List(mod"private", mod"final")
    val name = q"m"
    val tparams = List(tparam"T", tparam"W")
    val paramss = List(List(param"x: X", param"x: Y"))
    val tpe = t"R"
    assertTree(q"..$mods def $name[..$tparams](...$paramss): $tpe")(Decl.Def(
      List(Mod.Private(anon), Mod.Final()),
      tname("m"),
      List(pparam("T"), pparam("W")),
      List(List(tparam("x", "X"), tparam("x", "Y"))),
      pname("R"),
    ))
  }

  test("1 q\"..mods type tname[..tparams] >: tpeopt <: tpeopt\"") {
    val q"..$mods type $name[..$tparams] >: $tpeopt1 <: $tpeopt2" =
      q"private final type T[T, W] >: A <: B"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(pname("T"))
    assertEquals(tparams.toString, "[T, W]")
    assertTree(tparams)(ppc(pparam("T"), pparam("W")))
    assertTree(tpeopt1)(Some(pname("A")))
    assertTree(tpeopt2)(Some(pname("B")))
  }

  test("2 q\"..mods type tname[..tparams] >: tpeopt <: tpeopt\"") {
    val mods = List(mod"private", mod"final")
    val name = t"T"
    val tparams = List(tparam"T", tparam"W")
    val tpeopt1 = t"A"
    val tpeopt2 = t"A"
    assertTree(q"..$mods type $name[..$tparams] >: $tpeopt1 <: $tpeopt2")(Decl.Type(
      List(Mod.Private(anon), Mod.Final()),
      pname("T"),
      List(pparam("T"), pparam("W")),
      bounds("A", "A"),
    ))
  }

  test("1 q\"..mods val ..pats: tpeopt = expr\"") {
    val q"..$mods val ..$pats: $tpeopt = $expr" = q"private final val x, y: T = t"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertEquals(pats.toString, "List(x, y)")
    assertTrees(pats*)(patvar("x"), patvar("y"))
    assertTree(tpeopt)(Some(pname("T")))
    assertTree(expr)(tname("t"))
  }

  test("2 q\"..mods val ..pats: tpeopt = expr\"") {
    val mods = List(mod"private", mod"final")
    val pats = List(p"x", p"y")
    val tpeopt = t"T"
    val expr = q"t"
    assertTree(q"..$mods val ..$pats: $tpeopt = $expr")(Defn.Val(
      List(Mod.Private(anon), Mod.Final()),
      List(patvar("x"), patvar("y")),
      Some(pname("T")),
      tname("t"),
    ))
  }

  test("1 q\"..mods var ..pats: tpeopt = expropt\"") {
    val q"..$mods var ..$pats: $tpeopt = $expr" = q"private final var x, y: T = t"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertEquals(pats.toString, "List(x, y)")
    assertTrees(pats*)(patvar("x"), patvar("y"))
    assertTree(tpeopt)(Some(pname("T")))
    assertTree(expr)(tname("t"))
  }

  test("2 q\"..mods var ..pats: tpeopt = expropt\"") {
    val mods = List(mod"private", mod"final")
    val pats = List(p"x", p"y")
    val tpeopt = t"T"
    val expropt = q"t"
    assertTree(q"..$mods var ..$pats: $tpeopt = $expropt")(Defn.Var(
      List(Mod.Private(anon), Mod.Final()),
      List(patvar("x"), patvar("y")),
      Some(pname("T")),
      Some(tname("t")),
    ))
  }

  test("1 q\"..mods def name[..tparams](...paramss): tpeopt = expr\"") {
    val q"..$mods def $name[..$tparams](...$paramss): $tpeopt = $expr" =
      q"private final def m[T, W](x: X, y: Y): R = r"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(tname("m"))
    checkTree(tparams, "[T, W]")(ppc(pparam("T"), pparam("W")))
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
    assertTree(tpeopt)(Some(pname("R")))
    assertTree(expr)(tname("r"))
  }

  test("2 q\"..mods def name[..tparams](...paramss): tpeopt = expr\"") {
    val mods = List(mod"private", mod"final")
    val name = q"m"
    val tparams = List(tparam"T", tparam"W")
    val paramss = List(List(param"x: X", param"x: Y"))
    val tpeopt = t"R"
    val expr = q"r"
    assertTree(q"..$mods def $name[..$tparams](...$paramss): $tpeopt = $expr")(Defn.Def(
      List(Mod.Private(anon), Mod.Final()),
      tname("m"),
      List(pparam("T"), pparam("W")),
      List(List(tparam("x", "X"), tparam("x", "Y"))),
      Some(pname("R")),
      tname("r"),
    ))
  }

  test("1 q\"..mods def name[..tparams](...paramss): tpeopt = macro expr\"") {
    val q"..$mods def $name[..$tparams](...$paramss): $tpeopt = macro $expr" =
      q"private final def m[T, W](x: X, y: Y): R = macro r"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(tname("m"))
    checkTree(tparams, "[T, W]")(ppc(pparam("T"), pparam("W")))
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
    assertTree(tpeopt)(Some(pname("R")))
    assertTree(expr)(tname("r"))
  }

  test("2 q\"..mods def name[..tparams](...paramss): tpeopt = macro expr\"") {
    val mods = List(mod"private", mod"final")
    val name = q"m"
    val tparams = List(tparam"T", tparam"W")
    val paramss = List(List(param"x: X", param"x: Y"))
    val tpeopt = Some(t"R")
    val expr = q"r"
    assertTree(q"..$mods def $name[..$tparams](...$paramss): $tpeopt = macro $expr")(Defn.Macro(
      List(Mod.Private(anon), Mod.Final()),
      tname("m"),
      List(pparam("T"), pparam("W")),
      List(List(tparam("x", "X"), tparam("x", "Y"))),
      Some(pname("R")),
      tname("r"),
    ))
  }

  test("1 q\"..mods type tname[..tparams] = tpe\"") {
    val q"..$mods type $name[..$tparams] = $tpe" = q"private final type Q[T, W] = R"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(pname("Q"))
    assertEquals(tparams.toString, "[T, W]")
    assertTree(tparams)(ppc(pparam("T"), pparam("W")))
    assertTree(tpe)(pname("R"))
  }

  test("2 q\"..mods type tname[..tparams] = tpe\"") {
    val mods = List(mod"private", mod"final")
    val name = t"Q"
    val tparams = List(tparam"T", tparam"W")
    val tpe = t"R"
    assertTree(q"..$mods type $name[..$tparams] = $tpe")(Defn.Type(
      List(Mod.Private(anon), Mod.Final()),
      pname("Q"),
      List(pparam("T"), pparam("W")),
      pname("R"),
      noBounds,
    ))
  }

  test("1 q\"..mods class tname[..tparams] mod (...paramss) template\"") {
    val q"..$mods class $name[..$tparams] $mod (...$paramss) $template" =
      q"private final class Q[T, W] private (x: X, y: Y) extends Y"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(pname("Q"))
    assertEquals(tparams.toString, "[T, W]")
    assertTree(tparams)(ppc(pparam("T"), pparam("W")))
    assertTree(mod)(Mod.Private(anon))
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
    assertTree(template)(tplNoBody(init("Y")))
  }

  test("2 q\"..mods class tname[..tparams] mod (...paramss) template\"") {
    val q"..$mods class $name[..$tparams] $mod (...$paramss) $template" =
      q"private final class Q[T, W] protected (x: X, y: Y) extends { def m1 = 42; def m2 = 666 }"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(pname("Q"))
    assertEquals(tparams.toString, "[T, W]")
    assertTree(tparams)(ppc(pparam("T"), pparam("W")))
    assertTree(mod)(Mod.Protected(anon))
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
    assertTree(template)(tpl(
      Defn.Def(Nil, tname("m1"), Nil, Nil, None, int(42)),
      Defn.Def(Nil, tname("m2"), Nil, Nil, None, int(666)),
    ))
  }

  test("3 q\"..mods class tname[..tparams] mod (...paramss) template\"") {
    val mods = List(mod"private", mod"final")
    val name = t"Q"
    val tparams = List(tparam"T", tparam"W")
    val mod = mod"protected"
    val paramss = List(List(param"x: X", param"x: Y"))
    val template = template"F { def m = 42 }"
    assertTree(q"..$mods class $name[..$tparams] $mod (...$paramss) $template")(Defn.Class(
      List(Mod.Private(anon), Mod.Final()),
      pname("Q"),
      List(pparam("T"), pparam("W")),
      ctorp(Mod.Protected(anon))(tparam("x", "X"), tparam("x", "Y")),
      tpl(List(init("F")), List(Defn.Def(Nil, tname("m"), Nil, Nil, None, int(42)))),
    ))
  }

  test("1 q\"..mods trait tname[..tparams] template\"") {
    val q"..$mods trait $name[..$tparams] $template" = q"private sealed trait Q[T, W] extends Y"
    assertEquals(mods.toString, "List(private, sealed)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Sealed())
    assertTree(name)(pname("Q"))
    assertEquals(tparams.toString, "[T, W]")
    assertTree(tparams)(ppc(pparam("T"), pparam("W")))
    assertTree(template)(tplNoBody(init("Y")))
  }

  test("2 q\"..mods trait tname[..tparams] template\"") {
    val q"..$mods trait $name[..$tparams] $template" =
      q"private sealed trait Q[T, W] extends { def m1 = 42; def m2 = 666 }"
    assertEquals(mods.toString, "List(private, sealed)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Sealed())
    assertTree(name)(pname("Q"))
    assertEquals(tparams.toString, "[T, W]")
    assertTree(tparams)(ppc(pparam("T"), pparam("W")))
    assertTree(template)(tpl(
      Defn.Def(Nil, tname("m1"), Nil, Nil, None, int(42)),
      Defn.Def(Nil, tname("m2"), Nil, Nil, None, int(666)),
    ))
  }

  test("3 q\"..mods trait tname[..tparams] template\"") {
    val mods = List(mod"private", mod"sealed")
    val name = t"Q"
    val tparams = List(tparam"T", tparam"W")
    val template = template"F { def m = 42 }"
    assertTree(q"..$mods trait $name[..$tparams] $template")(Defn.Trait(
      List(Mod.Private(anon), Mod.Sealed()),
      pname("Q"),
      List(pparam("T"), pparam("W")),
      EmptyCtor(),
      tpl(List(init("F")), List(Defn.Def(Nil, tname("m"), Nil, Nil, None, int(42)))),
    ))
  }

  test("1 q\"..mods object name template\"") {
    val q"..$mods object $name $template" = q"private final object Q extends Y"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(tname("Q"))
    assertTree(template)(tplNoBody(init("Y")))
  }

  test("2 q\"..mods object name template\"") {
    val q"..$mods object $name $template" =
      q"private final object Q extends { def m1 = 42; def m2 = 666 }"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    assertTree(name)(tname("Q"))
    assertTree(template)(tpl(
      Defn.Def(Nil, tname("m1"), Nil, Nil, None, int(42)),
      Defn.Def(Nil, tname("m2"), Nil, Nil, None, int(666)),
    ))
  }

  test("3 q\"..mods object name template\"") {
    val mods = List(mod"private", mod"final")
    val name = q"Q"
    val template = template"F { def m = 42 }"
    assertTree(q"..$mods object $name $template")(Defn.Object(
      List(Mod.Private(anon), Mod.Final()),
      tname("Q"),
      tpl(List(init("F")), List(Defn.Def(Nil, tname("m"), Nil, Nil, None, int(42)))),
    ))
  }

  test("1 q\"package object name template\"") {
    val q"package object $name $template" = q"package object Q extends Y"
    assertTree(name)(tname("Q"))
    assertTree(template)(tplNoBody(init("Y")))
  }

  test("2 q\"package object name template\"") {
    val q"package object $name $template" =
      q"package object Q extends { def m1 = 42; def m2 = 666 }"
    assertTree(name)(tname("Q"))
    assertTree(template)(tpl(
      Defn.Def(Nil, tname("m1"), Nil, Nil, None, int(42)),
      Defn.Def(Nil, tname("m2"), Nil, Nil, None, int(666)),
    ))
  }

  test("3 q\"package object name template\"") {
    val name = q"Q"
    val template = template"F { def m = 42 }"
    assertTree(q"package object $name $template")(Pkg.Object(
      Nil,
      tname("Q"),
      tpl(List(init("F")), List(Defn.Def(Nil, tname("m"), Nil, Nil, None, int(42)))),
    ))
  }

  test("1 q\"package ref { ..stats }\"") {
    val q"package $ref { ..$stats }" = q"package p { class A; object B }"
    assertTree(ref)(tname("p"))
    assertEquals(stats.toString, "{ class A; object B }")
    assertTree(stats)(Pkg.Body(List(
      Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()),
      Defn.Object(Nil, tname("B"), tplNoBody()),
    )))
  }

  test("2 q\"package ref { ..stats }\"") {
    val ref = q"p"
    val stats = List(q"class A", q"object B")
    assertTree(q"package $ref { ..$stats }")(Pkg(
      tname("p"),
      List(
        Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()),
        Defn.Object(Nil, tname("B"), tplNoBody()),
      ),
    ))
  }

  /*
   Issue #462
   */
  test("3 q\"package ref { ..stats }\"") {
    val ref = q"p.a"
    val stats = List(q"class A", q"object B")
    assertTree(q"package $ref { ..$stats }")(Pkg(
      tselect("p", "a"),
      List(
        Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()),
        Defn.Object(Nil, tname("B"), tplNoBody()),
      ),
    ))
  }

  test("1 q\"..mods def this(...paramss)\"") {
    val q"..$mods def this(...$paramss)" = q"private def this(x: X, y: Y)"
    assertEquals(mods.toString, "List(private)")
    assertTrees(mods*)(Mod.Private(anon))
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
  }

  test("2 q\"..mods def this(...paramss)\"") {
    val mods = List(mod"private")
    val paramss = List(List(param"x: X", param"x: Y"))
    assertTree(q"..$mods def this(...$paramss)")(
      ctorp(Mod.Private(anon))(tparam("x", "X"), tparam("x", "Y")),
    )
  }

  test("1 q\"..mods def this(...paramss) = expr\"") {
    val q"..$mods def this(...$paramss) = $tinit" =
      q"private final def this(x: X, y: Y) = this(foo, bar)"
    assertEquals(mods.toString, "List(private, final)")
    assertTrees(mods*)(Mod.Private(anon), Mod.Final())
    checkTreesWithSyntax(paramss*)("(x: X, y: Y)")(Term.ParamClause(
      List(tparam("x", "X"), tparam("y", "Y")),
    ))
    assertTree(tinit)(init(Type.Singleton(Term.This(anon)), List(tname("foo"), tname("bar"))))
  }

  test("2 q\"..mods def this(...paramss) = expr\"") {
    val mods = List(mod"private", mod"final")
    val paramss = List(List(param"x: X", param"x: Y"))
    val tinit = init"C(foo, bar)"
    assertTree(q"..$mods def this(...$paramss) = $tinit")(Ctor.Secondary(
      List(Mod.Private(anon), Mod.Final()),
      Name.This(),
      List(List(tparam("x", "X"), tparam("x", "Y"))),
      init("C", List(tname("foo"), tname("bar"))),
      Nil,
    ))
  }

  test("1 param\"..mods paramname: tpeopt = expropt\"") {
    val param"..$mods $paramname: $tpeopt = $expropt" = param"private final val x: X = 42"
    assertTrees(mods*)(Mod.Private(anon), Mod.Final(), Mod.ValParam())
    assertTree(paramname)(tname("x"))
    assertTree(tpeopt)(Some(pname("X")))
    assertTree(expropt)(Some(int(42)))
  }

  test("2 param\"..mods paramname: tpeopt = expropt\"") {
    val mods = List(mod"private", mod"final")
    val paramname = q"x"
    val tpeopt = t"X"
    val expropt = q"42"
    assertTree(param"..$mods $paramname: $tpeopt = $expropt")(
      Term.Param(List(Mod.Private(anon), Mod.Final()), tname("x"), Some(pname("X")), Some(int(42))),
    )
  }

  test("1 tparam\"..mods tparamname[..tparams] >: tpeopt <: tpeopt <% ..tpes : ..tpes\"") {
    val tparam"..$mods $tparamname[..$tparams] >: $tpeopt1 <: $tpeopt2 <% ..$tpes1 : ..$tpes2" =
      tparam"+Z[Q,W] >: E <: R <% T with Y : U with I"
    assertEquals(mods.toString, "List(+)")
    assertTrees(mods*)(Mod.Covariant())
    assertTree(tparamname)(pname("Z"))
    assertWithOriginalSyntax(tparams)("[Q,W]")("[Q, W]")
    assertTree(tparams)(ppc(pparam("Q"), pparam("W")))
    assertTree(tpeopt1)(Some(pname("E")))
    assertTree(tpeopt2)(Some(pname("R")))
    assertEquals(tpes1.toString, "List(T with Y)")
    assertTrees(tpes1*)(Type.With(pname("T"), pname("Y")))
    assertEquals(tpes2.toString, "List(U with I)")
    assertTrees(tpes2*)(Type.With(pname("U"), pname("I")))
  }

  test("2 tparam\"..mods tparamname[..tparams] >: tpeopt <: tpeopt <% ..tpes : ..tpes\"") {
    val mods = List(mod"+")
    val tparamname = t"Z"
    val tparams = List(tparam"Q", tparam"W")
    val tpeopt1 = t"E"
    val tpeopt2 = t"R"
    val tpes1 = List(t"T with Y")
    val tpes2 = List(t"U with I")
    assertTree(
      tparam"..$mods $tparamname[..$tparams] >: $tpeopt1 <: $tpeopt2 <% ..$tpes1 : ..$tpes2",
    )(pparam(
      List(Mod.Covariant()),
      "Z",
      List(pparam("Q"), pparam("W")),
      bounds(
        "E",
        "R",
        cb = List(Type.With(pname("U"), pname("I"))),
        vb = List(Type.With(pname("T"), pname("Y"))),
      ),
    ))
  }

  test("1 init\"tpe(...exprss)\"") {
    val init"$tpe(...$exprss)" = init"C(40)(2)"
    assertEquals(tpe.toString, "C")
    assertTree(tpe)(pname("C"))
    assertEquals(exprss.map(_.toString), List("(40)", "(2)"))
    assertTrees(exprss*)(Term.ArgClause(List(int(40))), Term.ArgClause(List(int(2))))
  }

  test("2 init\"tpe(...exprss)\"") {
    val tpe = t"C"
    val exprss = List(List(q"40"), List(q"2"))
    assertTree(init"$tpe(...$exprss)")(init("C", List(int(40)), List(int(2))))
  }

  test("1 init\"this(...exprss)\"") {
    val init"this(...$exprss)" = init"this(40)(2)"
    assertEquals(exprss.map(_.toString), List("(40)", "(2)"))
    assertTrees(exprss*)(Term.ArgClause(List(int(40))), Term.ArgClause(List(int(2))))
  }

  test("2 init\"this(...exprss)\"") {
    val exprss = List(List(q"40"), List(q"2"))
    assertTree(init"this(...$exprss)")(
      init(Type.Singleton(Term.This(anon)), List(int(40)), List(int(2))),
    )
  }

  test("1 self\"name: tpeopt\"") {
    val self"$name: $tpeopt" = self"x: T"
    assertEquals(name.toString, "x")
    assertTree(name)(tname("x"))
    assertEquals(tpeopt.toString, "Some(T)")
    assertTree(tpeopt)(Some(pname("T")))
  }

  test("2 self\"name: tpeopt\"") {
    val name = q"x"
    val tpeopt = t"T"
    assertTree(self"$name: $tpeopt")(self("x", "T"))
  }

  test("1 self\"this: tpeopt\"") {
    val self"$name: $tpeopt" = self"this: T"
    assertEquals(name.toString, "this")
    assertTree(name)(Name.This())
    assertEquals(tpeopt.toString, "Some(T)")
    assertTree(tpeopt)(Some(pname("T")))
  }

  test("2 self\"this: tpeopt\"") {
    val tpeopt = t"T"
    assertTree(self"this: $tpeopt")(self(Name.This(), pname("T")))
  }

  test("1 template\"{ ..stats } with ..inits { self => ..stats }\"") {
    val template"{ ..$stats1 } with ..$inits { $self1 => ..$stats2 }" =
      template"{ val a = 2; val b = 2 } with T with U { self: Z => def m = 2; def n = 2 }"
    assertEquals(stats1.toString, "Some({ val a = 2; val b = 2 })")
    assertTree(stats1)(Some(stats(
      Defn.Val(Nil, List(patvar("a")), None, int(2)),
      Defn.Val(Nil, List(patvar("b")), None, int(2)),
    )))
    assertEquals(inits.toString, "List(T, U)")
    assertTrees(inits*)(init("T"), init("U"))
    assertTree(self1)(Some(self("self", "Z")))
    assertEquals(stats2.toString, "List(def m = 2, def n = 2)")
    assertTrees(stats2*)(
      Defn.Def(Nil, tname("m"), Nil, Nil, None, int(2)),
      Defn.Def(Nil, tname("n"), Nil, Nil, None, int(2)),
    )
  }

  test("2 template\"{ ..stats } with ..inits { self => ..stats }\"") {
    val stats1 = List(q"val a = 2", q"val b = 2")
    val inits = List(init"T", init"U")
    val self1 = self"self: S"
    val stats2 = List(q"def m = 2", q"def n = 2")
    assertTree(template"{ ..$stats1 } with ..$inits { $self1 => ..$stats2 }")(Template(
      List(
        Defn.Val(Nil, List(patvar("a")), None, int(2)),
        Defn.Val(Nil, List(patvar("b")), None, int(2)),
      ),
      List(init("T"), init("U")),
      self("self", "S"),
      List(
        Defn.Def(Nil, tname("m"), Nil, Nil, None, int(2)),
        Defn.Def(Nil, tname("n"), Nil, Nil, None, int(2)),
      ),
      Nil,
    ))
  }

  test("1 mod\"@expr\"") {
    val mod"@$expr" = mod"@a"
    assertTree(expr)(Mod.Annot(init("a")))
  }

  test("2 mod\"@expr\"") {
    val expr = mod"@a"
    assertTree(mod"@$expr")(Mod.Annot(init("a")))
  }

  test("1 mod\"private[name]\"") {
    val mod"private[$name]" = mod"private[X]"
    assertTree(name)(Name("X"))
  }

  test("2 mod\"private[name]\"") {
    val mod"private[$name]" = mod"private"
    assertTree(name)(anon)
  }

  test("3 mod\"private[this]\"") { val mod"private[this]" = mod"private[this]" }

  test("4 mod\"private[name]\"") {
    val name = q"q"
    assertTree(mod"private[$name]")(Mod.Private(tname("q")))
  }

  test("1 mod\"protected[name]\"") {
    val mod"protected[$name]" = mod"protected[X]"
    assertTree(name)(Name("X"))
  }

  test("2 mod\"protected[name]\"") {
    val mod"protected[$name]" = mod"protected"
    assertTree(name)(anon)
  }

  test("3 mod\"protected[this]\"") { val mod"protected[this]" = mod"protected[this]" }

  test("4 mod\"protected[name]\"") {
    val name = q"q"
    assertTree(mod"protected[$name]")(Mod.Protected(tname("q")))
  }

  test("mod\"implicit\"")(assertTree(mod"implicit")(Mod.Implicit()))

  test("mod\"final\"")(assertTree(mod"final")(Mod.Final()))

  test("mod\"sealed\"")(assertTree(mod"sealed")(Mod.Sealed()))

  test("mod\"override\"")(assertTree(mod"override")(Mod.Override()))

  test("mod\"case\"")(assertTree(mod"case")(Mod.Case()))

  test("mod\"abstract\"")(assertTree(mod"abstract")(Mod.Abstract()))

  test("mod\"+\"")(assertTree(mod"+")(Mod.Covariant()))

  test("mod\"-\"")(assertTree(mod"-")(Mod.Contravariant()))

  test("mod\"lazy\"")(assertTree(mod"lazy")(Mod.Lazy()))

  test("mod\"val\"")(assertTree(mod"valparam")(Mod.ValParam()))

  test("mod\"var\"")(assertTree(mod"varparam")(Mod.VarParam()))

  test("1 enumerator\"pat <- expr\"") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val enumerator"$pat <- $expr" = enumerator"x <- xs"
    assertTree(pat)(patvar("x"))
  }

  test("2 enumerator\"pat <- expr\"") {
    val pat = p"x"
    val expr = q"xs"
    assertTree(enumerator"$pat <- $expr")(Enumerator.Generator(patvar("x"), tname("xs")))
  }

  test("3 enumerator\"pat <- expr\"") {
    val pat = p"X"
    val expr = q"xs"
    assertTree(enumerator"$pat <- $expr")(Enumerator.Generator(patvar("X"), tname("xs")))
  }

  test("1 enumerator\"pat = expr\"") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val enumerator"$pat = $expr" = enumerator"x = xs"
    assertTree(pat)(patvar("x"))
  }

  test("2 enumerator\"pat = expr\"") {
    val pat = p"x"
    val expr = q"xs"
    assertTree(enumerator"$pat = $expr")(Enumerator.Val(patvar("x"), tname("xs")))
  }

  test("1 enumerator\"if expr\"") {
    val enumerator"if $expr" = enumerator"if x"
    assertTree(expr)(tname("x"))
  }

  test("2 enumerator\"if expr\"") {
    val expr = q"x"
    assertTree(enumerator"if $expr")(Enumerator.Guard(tname("x")))
  }

  test("1 q\"import ..importers\"") {
    val importers = List(importer"foo.bar", importer"bar.{baz, _}")
    assertEquals(q"import ..$importers".syntax, "import foo.bar, bar.{baz, _}")
  }

  test("2 q\"import ..importers\"") {
    val q"import ..$importers" = q"import a.A"
    assertEquals(importers.map(_.syntax), List("a.A"))
  }

  test("1 importer\"ref.{..importees}\"") {
    val ref = q"bar"
    val importees = List(importee"baz", importee"_")
    assertEquals(importer"$ref.{..$importees}".syntax, "bar.{baz, _}")
  }

  test("2 importer\"ref. ..importees\"") {
    val importer"$ref.{..$importees}" = importer"bar.{baz, _}"
    assertEquals(ref.syntax, "bar")
    assertEquals(importees.map(_.syntax), List("baz", "_"))
  }

  /*
   Issue #462
   */
  test("3 importer\"ref.{..importees}\"") {
    val ref = q"bar.a"
    val importees = List(importee"baz", importee"_")
    assertEquals(importer"$ref.{..$importees}".syntax, "bar.a.{baz, _}")
  }

  test("importer\"ref.{..importees}\" on an importer without braces") {
    val importer"$ref.{..$importees}" = importer"bar.baz"
    assertEquals((ref.syntax, importees.map(_.syntax)), ("bar", List("baz")))
  }

  test("importer\"ref.{..importees}\" with one importee") {
    val importees = List(importee"baz")
    assertEquals(importer"bar.{..$importees}".syntax, "bar.{baz}")
  }

  test("1 importee\"iname\"") {
    val importee"$iname" = importee"x"
    assertTree(iname)(Name("x"))
  }

  test("2 importee\"iname\"") {
    // $iname can't be constructed, only extracted from importee"..." and mod"..."
    val importee"$iname" = importee"x"
    assertTree(importee"$iname")(Importee.Name(Name("x")))
  }

  test("1 importee\"iname => iname\"") {
    val importee"$iname1 => $iname2" = importee"x => y"
    assertTree(iname1)(Name("x"))
    assertTree(iname2)(Name("y"))
  }

  test("2 importee\"iname => iname\"") {
    // $iname can't be constructed, only extracted from importee"..." and mod"..."
    val importee"$iname1 => $iname2" = importee"x => y"
    assertTree(importee"$iname1 => $iname2")(Importee.Rename(Name("x"), Name("y")))
  }

  test("1 importee\"iname => _\"") {
    val importee"$iname => _" = importee"x => _"
    assertTree(iname)(Name("x"))
  }

  test("2 importee\"iname => _\"") {
    // $iname can't be constructed, only extracted from importee"..." and mod"..."
    val importee"$iname => _" = importee"x => _"
    assertTree(importee"$iname => _")(Importee.Unimport(Name("x")))
  }

  test("importee\"_\"")(assertTree(importee"_")(Importee.Wildcard()))

  test("1 source\"..stats\"") {
    val source"..$stats" = source"class A { val a = 'a'}"
    assertWithOriginalSyntax(stats*)("class A { val a = 'a'}")("class A { val a = 'a' }")
    assertTrees(stats*)(
      Defn
        .Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Defn.Val(Nil, List(patvar("a")), None, lit('a')))),
    )
  }

  test("2 source\"..stats\"") {
    val source"class B { val b = 'b'}; ..$stats" =
      source"class B { val b = 'b'}; class A { val a = 'a'}"
    assertWithOriginalSyntax(stats*)("class A { val a = 'a'}")("class A { val a = 'a' }")
    assertTrees(stats*)(
      Defn
        .Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Defn.Val(Nil, List(patvar("a")), None, lit('a')))),
    )
  }

  test("3 source\"..stats\"") {
    val stats = List(q"class A { val x = 1 }", q"object B")
    assertTree(source"..$stats")(Source(List(
      Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Defn.Val(Nil, List(patvar("x")), None, int(1)))),
      Defn.Object(Nil, tname("B"), tplNoBody()),
    )))
  }

  test("unquote T into Option[T]") {
    val cond = q"cond"
    assertTree(p"case _ if $cond =>")(Case(patwildcard, Some(tname("cond")), blk()))
  }

  test("unquote Option[T] into Option[T]") {
    val condopt = Some(q"cond")
    assertTree(p"case _ if $condopt =>")(Case(patwildcard, Some(tname("cond")), blk()))
  }

  test("extract Some[T] from Option[T]") {
    val p"case _ if $condopt =>" = p"case _ if cond =>"
    assertTree(condopt)(Some(tname("cond")))
  }

  test("extract None from Option[T]") {
    val p"case _ if $condopt =>" = p"case _ =>"
    assertTree(condopt)(None)
  }

  test("initial support for ...") {
    val q"..$mods def $name[..$tparams](...$paramss): $tpe = $rhs" = q"def f(x: Int) = ???"
    checkTree(tparams, "")(noPpc)
    checkTreesWithSyntax(paramss*)("(x: Int)")(tpc(tparam("x", "Int")))
    assertTree(q"..$mods def $name[..$tparams](...$paramss): $tpe = $rhs")(
      Defn.Def(Nil, tname("f"), Nil, List(List(tparam("x", "Int"))), None, tname("???")),
    )
  }

  test("initial support for ..., with tparams") {
    val q"..$mods def $name[..$tparams](...$paramss): $tpe = $rhs" = q"def f[A](x: Int) = ???"
    assertTree(tparams)(ppc(pparam("A")))
    checkTreesWithSyntax(paramss*)("(x: Int)")(tpc(tparam("x", "Int")))
    assertTree(q"..$mods def $name[..$tparams](...$paramss): $tpe = $rhs")(
      Defn.Def(Nil, tname("f"), List(pparam("A")), List(List(tparam("x", "Int"))), None, tname("???")),
    )
  }

  test("ellipses in template stats") {
    val mods = List(mod"private")
    val tree = q"class C { ..$mods def x = 2 }"
    assertTree(tree)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      EmptyCtor(),
      tpl(Defn.Def(List(Mod.Private(anon)), tname("x"), Nil, Nil, None, int(2))),
    ))
  }

  test("#300") {
    val q"class $tname1 ..$mods1" = q"class C"
    assertEquals(q"class $tname1 ..$mods1".syntax, "class C")
    val q"class $tname2 ..$mods2" = q"class C private"
    assertEquals(q"class $tname2 ..$mods2".syntax, "class C private")
  }

  test("#448") {
    val parent = init"_root_.scala.AnyVal"
    val template = template"$parent"
    assertEquals(q"class C $template".syntax, "class C extends _root_.scala.AnyVal")
    assertEquals(q"class C extends $parent {}".syntax, "class C extends _root_.scala.AnyVal")
    assertEquals(q"class C extends $parent".syntax, "class C extends _root_.scala.AnyVal")
    assert(
      q"class C extends $parent with $parent".syntax ==
        "class C extends _root_.scala.AnyVal with _root_.scala.AnyVal",
    )
  }

  test("#452") {
    val stat = q"class C"
    assertEquals(
      q"$stat; $stat".syntax,
      """|{
         |  class C
         |  class C
         |}""".stripMargin.lf2nl,
    )
    assertEquals(
      q"{ $stat; $stat }".syntax,
      """|{
         |  class C
         |  class C
         |}""".stripMargin.lf2nl,
    )
  }

  test("#450") {
    val defDefns = List(q"def baz {}")
    val objectDefn =
      q"""
      object M {
        def foo = bar
        println("another stat")
        ..$defDefns
      }
    """
    assertEquals(
      objectDefn.syntax,
      """|object M {
         |  def foo = bar
         |  println("another stat")
         |  def baz: Unit = {}
         |}""".stripMargin.lf2nl,
    )
  }

  test("#458") {
    val name = q"x"
    val tpe = t"T"
    val lambda = q"($name: $tpe) => ???"
    assertEquals(lambda.syntax, "(x: T) => ???")
  }

  test("#458 II") {
    val name = q"x"
    val lambda = q"($name: T) => ???"
    assertEquals(lambda.syntax, "(x: T) => ???")
  }

  test("#455 - unquote None") {
    val defnopt: Option[Stat] = None
    assertTree(q"..$defnopt")(blk())
  }

  test("#455 - unquote Some") {
    val defnoptSomeOption: Some[Stat] = Some(q"val x = 42")
    assertTree(q"..$defnoptSomeOption")(blk(Defn.Val(Nil, List(patvar("x")), None, int(42))))
  }

  test("#455 - unquote Option") {
    val defnopt: Option[Stat] = Option(q"val x = 42")
    assertTree(q"..$defnopt")(blk(Defn.Val(Nil, List(patvar("x")), None, int(42))))
  }

  test("#468 - primary constructor I") {
    val q"case class A($param)" = q"case class A(a: Int)"
    assertEquals(param.syntax, "a: Int")
  }

  test("#468 - primary constructor II") {
    val q"case class A($param, ..$params)" = q"case class A(a: Int, b: Int, c: Int)"
    assertEquals(param.syntax, "a: Int")
    assertEquals(params.map(_.syntax), List("b: Int", "c: Int"))
  }

  test("#468 - primary constructor III") {
    val q"case class A(..$params)" = q"case class A(a: Int, b: String)"
    checkTreesWithSyntax(params)("(a: Int, b: String)")(Term.ParamClause(
      List(tparam("a", "Int"), tparam("b", "String")),
    ))
  }

  test("#468 - primary constructor IV") {
    val q"case class A(...$paramss)" = q"case class A(a: Int)(b: String)"
    assertEquals(paramss.length, 2)
    checkTreesWithSyntax(paramss*)("(a: Int)", "(b: String)")(
      tpc(tparam("a", "Int")),
      tpc(tparam("b", "String")),
    )
  }

  test("#468 - function parameter list I") {
    val q"def foo($param): Int = a" = q"def foo(a: Int): Int = a"
    assertEquals(param.syntax, "a: Int")
  }

  test("#468 - function parameter list II") {
    val q"def foo($param, ..$params): Int = a" = q"def foo(a: Int, b: Int, c: Int): Int = a"
    assertEquals(param.syntax, "a: Int")
    assertEquals(params.map(_.syntax), List("b: Int", "c: Int"))
  }

  test("#468 - function parameter list III") {
    val q"def foo(..$params): Int = a" = q"def foo(a: Int, b: String): Int = a"
    checkTreesWithSyntax(params)("(a: Int, b: String)")(Term.ParamClause(
      List(tparam("a", "Int"), tparam("b", "String")),
    ))
  }

  test("#468 - function parameter list IV") {
    val q"def foo(...$paramss): Int = a" = q"def foo(a: Int)(b: String): Int = a"
    assertEquals(paramss.length, 2)
    checkTreesWithSyntax(paramss*)("(a: Int)", "(b: String)")(
      tpc(tparam("a", "Int")),
      tpc(tparam("b", "String")),
    )
  }

  test("#468 - function parameter list V") {
    val q"def foo(...$paramss)(..$params)($param): Int = a" =
      q"def foo(a: Int)(b: String)(c: Long): Int = a"
    checkTreesWithSyntax(paramss*)("(a: Int)")(tpc(tparam("a", "Int")))
    checkTree(params, "(b: String)")(tpc(tparam("b", "String")))
    checkTree(param, "c: Long")(tparam("c", "Long"))
  }

  test("#230 - tparam extensions I") {
    val tparam = tparam"@foo ${Mod.Covariant()} T"
    assertEquals(tparam.syntax, "@foo +T")
  }

  test("#1006 - tparam extensions II") {
    val t1 = pname("T1")
    val t2 = pname("T2")
    val tparam1 = tparam"$t1"
    assertEquals(tparam1.syntax, "T1")
    val tparam2 = tparam"$t1 : $t2"
    assertEquals(tparam2.syntax, "T1: T2")
  }

  test("#829 - lambda extensions I") {
    val param = param"x:Int"
    val lambda = q"map($param => 3)"
    assertEquals(lambda.syntax, "map((x: Int) => 3)")
  }

  test("#843") {
    val t = t"x.${pname("T")}"
    assertEquals(t.syntax, "x.T")
  }

  test("#915") {
    val a = q"a"
    val importer = importer"$a.b"
    assertEquals(importer.syntax, "a.b")
  }

  test("#833") {
    val ys = List(tname("y"))
    val block = q"x; ..$ys; z"
    assertEquals(
      block.syntax,
      """|{
         |  x
         |  y
         |  z
         |}""".stripMargin.lf2nl,
    )
  }

  test("#2841 empty, with extends") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename extends $template" = q"object X extends Y"
    assertTree(template)(init("Y"))
    assertEquals(mods, Nil)
  }

  test("#2841 empty") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename $template" = q"object X extends Y"
    assertTree(template)(tplNoBody(init("Y")))
    assertEquals(mods, Nil)
  }

  test("#2841 non-empty, with extends")(intercept[MatchError] {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename extends $template" = q"object X extends Y { def foo }"
  })

  test("#2841 non-empty, no extends") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename $template" = q"object X extends Y { def foo }"
    assertTree(template)(
      tpl(List(init("Y")), List(Decl.Def(Nil, tname("foo"), Nil, Nil, pname("Unit")))),
    )
    assertEquals(mods, Nil)
  }

  test("#2841 empty, full sig") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename extends { ..$earlydefns } with ..$parents { $self => ..$stats }" =
      q"object X extends Y"
    assertEquals(mods, Nil)
    assertEquals(earlydefns, None)
    assertTrees(parents*)(init("Y"))
    assertTree(self)(None)
    assertEquals(stats, Nil)
  }

  test("#2841 non-empty, full sig") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename extends { ..$earlydefns } with ..$parents { $self => ..$stats }" =
      q"object X extends Y { def foo }"
    assertEquals(mods, Nil)
    assertEquals(earlydefns, None)
    assertTrees(parents*)(init("Y"))
    assertTree(self)(None)
    assertTrees(stats*)(Decl.Def(Nil, tname("foo"), Nil, Nil, pname("Unit")))
  }

  test("#2841 empty, partial sig") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename extends ..$parents { ..$stats }" = q"object X extends Y"
    assertEquals(mods, Nil)
    assertTrees(parents*)(init("Y"))
    assertEquals(stats, Nil)
  }

  test("#2841 non-empty, partial sig") {
    @nowarn("msg=never used|unused") // the pattern names every part
    val q"..$mods object $ename extends ..$parents { ..$stats }" = q"object X extends Y { def foo }"
    assertEquals(mods, Nil)
    assertTrees(parents*)(init("Y"))
    assertTrees(stats*)(Decl.Def(Nil, tname("foo"), Nil, Nil, pname("Unit")))
  }

  test("#3388") {
    val term = q"""new Foo(a = a, b = b)"""
    val assignA = Term.Assign(tname("a"), tname("a"))
    val assignB = Term.Assign(tname("b"), tname("b"))

    val q"""new Foo(..$params2)""" = term
    assertTrees(params2*)(assignA, assignB)

    val q"""new Foo(...$params3)""" = term
    assertTrees(params3*)(Term.ArgClause(List(assignA, assignB), None))
  }

  test("#3409") {
    val code: Tree = source"object Generated {}"
    code.origin match {
      case x: Origin.Parsed => x.input match {
          case Input.String("object Generated {}") =>
          case y => fail(s"origin input doesn't match: $y")
        }
      case x => fail(s"origin doesn't match: $x")
    }
  }

  test("#3409 check interpolated origin") {
    val valX = q"x // X"
    val fOfX = q"func( $valX )"

    assertWithOriginalSyntax(valX, "x // X", "x // X")
    assertWithOriginalSyntax(fOfX, "func(\n  x // X\n)", "func(\n  x // X\n)")

    def assertOriginType(obtained: Tree, expected: Class[? <: Origin]): Unit = assertEquals(
      obtained.origin.getClass.asInstanceOf[Class[Origin]],
      expected.asInstanceOf[Class[Origin]],
    )

    assertOriginType(valX, classOf[Origin.Parsed])
    assertOriginType(fOfX, classOf[Origin.ParsedSpliced])
  }

  test("extract pattern with named fields") {
    val q"Foo(name = $name, id = $id)" = q"""Foo(name = "123", id = 456)"""
    assertTrees(name, id)(lit("123"), lit(456))
    assertWithOriginalSyntax(name, "\"123\"", "\"123\"")
    assertWithOriginalSyntax(id, "456", "456")
  }

  test("two adjacent unquotes in an argument") {
    val x = q"x"
    val tree = q"f($x$x)"
    assertNoDiff(tree.reprint, "f(x x)")
  }

  test("comments: single-line: literal") {
    val content = q""""real content""""
    assertTree(q"0 // $content has been unquoted")(
      Lit.Int.newBuilder(0).endComment(Seq("// real content has been unquoted")).result(),
    )
  }

  test("comments: single-line: two adjacent literals") {
    val content = q""""real content""""
    val tree = q"0 // foo $content$content"
    assertNoDiff(tree.reprint, "0 // foo real contentreal content")
  }

  test("comments: single-line: literal at the end of the line, a statement after it") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  // $content
  b
}"""
    assertTree(tree)(blk(tname("a"), tname("b").toBuilder.begComment(Seq("// real content")).result()))
  }

  test("comments: single-line: two literals in braces at the end of the line, a statement after it") {
    def lit(s: String) = Lit.String(s)
    val tree =
      q"""{
  a
  // ${lit("one")}${lit("two")}
  b
}"""
    val b = tname("b").toBuilder.begComment(Seq("// onetwo")).result()
    assertTree(tree)(blk(tname("a"), b))
  }

  test("comments: single-line: literal at the end of the line in an argument clause") {
    val content = q""""real content""""
    val tree = q"""f(a, // $content
  b)"""
    assertNoDiff(
      tree.reprint,
      """|f(
         |  a, // real content
         |  b
         |)""".stripMargin,
    )
  }

  test("comments: multi-line: literal") {
    val content = q""""real content""""
    val begComment = List("/* bc1 */", "/* real content bc */", "/* bc2 */")
    val endComment = List("/* ec1 */", "/* real content ec */", "/* ec2 */")
    assertTree(q"/* bc1 */ /* $content bc */ /* bc2 */ 0 /* ec1 */ /* $content ec */ /* ec2 */")(
      Lit.Int.newBuilder(0).begComment(begComment).endComment(endComment).result(),
    )
  }

  test("comments: multi-line: two literals") {
    val content = q""""real content""""
    val tree = q"0 /* foo $content and $content bar */"
    assertEquals(
      tree.endComment.map(_.values.map(_.parts.map(_.value))),
      Some(List(List("/* foo ", "real content", " and ", "real content", " bar */"))),
    )
    assertNoDiff(tree.reprint, "0 /* foo real content and real content bar */")
  }

  test("comments: multi-line: two adjacent literals") {
    val content = q""""real content""""
    val tree = q"0 /* foo $content$content bar */"
    assertNoDiff(tree.reprint, "0 /* foo real contentreal content bar */")
  }

  test("comments: multi-line: a literal and an adjacent literal in braces") {
    val content = q""""real content""""
    val tree = q"0 /* foo $content${Lit.String("more")} bar */"
    assertNoDiff(tree.reprint, "0 /* foo real contentmore bar */")
  }

  test("comments: multi-line: three literals") {
    val content = q""""real content""""
    val tree = q"0 /* $content and $content and $content */"
    assertNoDiff(
      tree.endComment.get.values.map(_.parts.map(_.value).mkString("|")).mkString("\n"),
      "/* |real content| and |real content| and |real content| */",
    )
    assertNoDiff(tree.reprint, "0 /* real content and real content and real content */")
  }

  test("comments: multi-line: two literals and one character between them") {
    val content = q""""real content""""
    val tree = q"0 /* $content $content */"
    assertNoDiff(tree.reprint, "0 /* real content real content */")
  }

  test("comments: multi-line: two adjacent literals in braces") {
    def lit(s: String) = Lit.String(s)
    val tree = q"0 /* ${lit("one")}${lit("two")} */"
    assertNoDiff(tree.reprint, "0 /* onetwo */")
  }

  test("comments: multi-line: a literal in braces and an adjacent literal") {
    val content = q""""real content""""
    val tree = q"0 /* ${Lit.String("more")}$content */"
    assertNoDiff(tree.reprint, "0 /* morereal content */")
  }

  test("an escaped dollar in an identifier") {
    val tree = q"f(a$$b, c)"
    assertNoDiff(tree.reprint, "f(a$b, c)")
    assertNoDiff(tree.syntax, "f(a$b, c)")
    assertNoDiff(
      tree.structure,
      """|Term.Apply(
         |  Term.Name("f"),
         |  Term.ArgClause(List(
         |    Term.Name("a$b"),
         |    Term.Name("c")
         |  ))
         |)
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Apply [f(a$b, c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(a$b, c)]
         |3 Term.Name [a$b]
         |4 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("an escaped dollar as an identifier") {
    val tree = q"f($$, c)"
    assertNoDiff(tree.reprint, "f($, c)")
    assertNoDiff(
      tree.structure,
      """|Term.Apply(
         |  Term.Name("f"),
         |  Term.ArgClause(List(
         |    Term.Name("$"),
         |    Term.Name("c")
         |  ))
         |)
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Apply [f($, c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [($, c)]
         |3 Term.Name [$]
         |4 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("an escaped dollar before an unquote in a pattern") {
    val res = q"f(a$$b, c)" match {
      case q"f(a$$b, $x)" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, """Term.Name("c")""")
  }

  test("an escaped dollar in a string literal") {
    val tree = q"""f("a$$b")"""
    assertNoDiff(tree.reprint, """f("a$b")""")
    assertNoDiff(tree.syntax, """f("a$b")""")
    assertNoDiff(
      tree.structure,
      """|Term.Apply(
         |  Term.Name("f"),
         |  Term.ArgClause(List(
         |    Lit.String("a$b")
         |  ))
         |)
         |""".stripMargin,
    )
  }

  test("an escaped dollar in a type") {
    val tree = t"F[a$$b]"
    assertNoDiff(tree.reprint, "F[a$b]")
    assertNoDiff(
      tree.structure,
      """|Type.Apply(
         |  Type.Name("F"),
         |  Type.ArgClause(List(
         |    Type.Name("a$b")
         |  ))
         |)
         |""".stripMargin,
    )
  }

  test("an escaped dollar after an unquote in a pattern") {
    val res = q"f(c, a$$b)" match {
      case q"f($x, a$$b)" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, """Term.Name("c")""")
  }

  test("an escaped dollar before an unquote") {
    val x = q"x"
    val tree = q"f(a$$b, $x)"
    assertNoDiff(tree.reprint, "f(a$b, x)")
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Apply [f(a$b, `{$}x`)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(a$b, `{$}x`)]
         |3 Term.Name [a$b]
         |4 Term.Name [x]
         |""".stripMargin,
    )
  }

  test("comments: an escaped dollar in a line comment") {
    val tree = q"0 // a $$ b"
    assertNoDiff(tree.reprint, "0 // a $ b")
  }

  test("comments: an escaped dollar in a block comment") {
    val tree = q"0 /* a $$ b */"
    assertNoDiff(tree.reprint, "0 /* a $ b */")
  }

  test("comments: an unquote and an escaped dollar in a block comment") {
    val content = q""""real content""""
    val tree = q"0 /* $content $$ b */"
    assertNoDiff(tree.reprint, "0 /* real content $ b */")
  }

  test("comments: an unquote in braces and an escaped dollar in a line comment") {
    val tree = q"0 // ${Lit.String("x")}$$y"
    assertNoDiff(tree.reprint, "0 // x$y")
  }

  test("comments: positions after a line comment with an escaped dollar after an unquote") {
    val x = q"x"
    val tree =
      q"""{
  $x
  a // b $$ c
  d
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  `{$}x`\n  a // b $ c\n  d\n}]
         |1 Term.Name [x]
         |2 Term.Name [a]
         |3 Term.Name [d]
         |""".stripMargin,
    )
  }

  test("comments: two escaped dollars in a line comment") {
    val tree = q"0 // a $$$$ b"
    assertNoDiff(tree.reprint, "0 // a $$ b")
  }

  test("comments: an escaped dollar before an unquote in a block comment") {
    val content = q""""real content""""
    val tree = q"0 /* a $$ $content */"
    assertNoDiff(tree.reprint, "0 /* a $ real content */")
  }

  test("comments: positions after a line comment with an escaped dollar before an unquote") {
    val x = q"x"
    val tree =
      q"""{
  a // b $$ c
  d
  $x
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a // b $ c\n  d\n  `{$}x`\n}]
         |1 Term.Name [a]
         |2 Term.Name [d]
         |3 Term.Name [x]
         |""".stripMargin,
    )
  }

  test("comments: multi-line: with comma and eol") {
    val content = q""""real content""""
    val tree =
      q"""
         foo(
           0, /* c1 */ /* $content c */ /* c2 */
           1
         )
      """
    assertTree(tree)(tapply(
      "foo",
      Lit.Int.newBuilder(0).endComment(List("/* c1 */", "/* real content c */", "/* c2 */")).result(),
      lit(1),
    ))
  }

  test("comments: multi-line: with comma and no eol") {
    val content = q""""real content""""
    val tree =
      q"""
         foo(
           0, /* c1 */ /* $content c */ /* c2 */ 1
         )
      """
    assertTree(tree)(tapply(
      "foo",
      lit(0),
      Lit.Int.newBuilder(1).begComment(List("/* c1 */", "/* real content c */", "/* c2 */")).result(),
    ))
  }

  test("comments: single-line: definition") {
    val content = q""""real content""""
    val tree = Defn.Val.newBuilder(Nil, List(patvar("foo")), None, lit(0))
      .endComment(Seq("// real content has been unquoted")).result()
    assertTree(q"val foo = 0 // $content has been unquoted")(tree)
  }

  test("comments: multi-line: definition") {
    val content = q""""real content""""
    val tree = Defn.Val.newBuilder(Nil, List(patvar("foo")), None, lit(0))
      .endComment(Seq("/* real content has been unquoted */")).result()
    assertTree(q"val foo = 0 /* $content has been unquoted */")(tree)
  }

  test("comments: annotation, unquoted modifiers, DSLC before def") {
    val mods = List(Mod.Private(Name.Anonymous()), Mod.Final())
    val tree = q"""@a ..$mods
// c
def f = 1"""
    assertTree(tree)(
      Defn.Def.newBuilder(Mod.Annot(init("a")) :: mods, tname("f"), Nil, None, int(1))
        .begComment(detachedComments("// c")).result(),
    )
  }

  test("comments: annotation, unquoted modifier, DSLC before def") {
    val mod = Mod.Final()
    val tree = q"""@a $mod
// c
def f = 1"""
    assertTree(tree)(
      Defn.Def.newBuilder(List(Mod.Annot(init("a")), mod), tname("f"), Nil, None, int(1))
        .begComment(detachedComments("// c")).result(),
    )
  }

  test("comments: annotation, unquoted modifier, DSLC before a modifier") {
    val mod = Mod.Private(Name.Anonymous())
    val tree = q"""@a $mod
// c
final def f = 1"""
    val fin = Mod.Final.newBuilder().begComment(detachedComments("// c")).result()
    assertTree(tree)(Defn.Def(List(Mod.Annot(init("a")), mod, fin), tname("f"), Nil, None, int(1)))
  }

  test("comments: DSLC before the paren of an unquoted arg clause") {
    val clauses = List(Term.ArgClause(List(tname("a"), tname("b"))))
    val tree = q"""f(...$clauses // c
)"""
    assertTree(tree)(tapply(tname("f"), tname("a"), tname("b")))
  }

  test("comments: DSLC before the paren of unquoted args") {
    val args = List(tname("a"), tname("b"))
    val tree = q"""f(..$args
  // c
)"""
    assertTree(tree)(tapply(tname("f"), tname("a"), tname("b")))
  }

  test("comments: DSLC before the brace of unquoted stats") {
    val args = List(tname("a"), tname("b"))
    val tree = q"""{ ..$args
  // c
}"""
    assertTree(tree)(blk(tname("a"), tname("b")))
  }

  test("comments: positions after an unquote in a block comment") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  /* $content */ b + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  /* $content */ b + c\n}]
         |1 Term.Name [a]
         |2 Term.ApplyInfix [b + c]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [c]
         |7 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions after two unquotes in a block comment") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  /* $content and $content */ b + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  /* $content and $content */ b + c\n}]
         |1 Term.Name [a]
         |2 Term.ApplyInfix [b + c]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [c]
         |7 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions after an unquote in a line comment") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  // $content here
  b + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  // $content here\n  b + c\n}]
         |1 Term.Name [a]
         |2 Term.ApplyInfix [b + c]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [c]
         |7 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions of a block comment with an unquote") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  /* $content here */ b + c
}"""
    val b = tree.collect { case t @ Term.Name("b") => t }.head
    assertNoDiff(
      positionsOrErrors(b.begComment.get),
      """|0 Tree.Comments [/* $content here */]
         |1 Tree.Comment [/* $content here */]
         |2 Lit.String [/* $content here */]
         |3 Lit.String ["real content"]
         |4 Lit.String [/* $content here */]
         |""".stripMargin,
    )
  }

  test("comments: positions after an end comment with an unquote") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  b /* $content */ + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  b /* $content */ + c\n}]
         |1 Term.Name [a]
         |2 Term.ApplyInfix [b /* $content */ + c]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [c]
         |7 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions after an unquote in braces in a block comment") {
    val tree =
      q"""{
  a
  /* ${Lit.String("real content")} */ b + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  /* ${Lit.String("real content")} */ b + c\n}]
         |1 Term.Name [a]
         |2 Term.ApplyInfix [b + c]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [c]
         |7 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions of a line comment with an unquote") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  // $content here
  b + c
}"""
    val b = tree.collect { case t @ Term.Name("b") => t }.head
    assertNoDiff(
      positionsOrErrors(b.begComment.get),
      """|0 Tree.Comments [// $content here]
         |1 Tree.Comment [// $content here]
         |2 Lit.String [// $content here]
         |3 Lit.String ["real content"]
         |4 Lit.String [// $content here]
         |""".stripMargin,
    )
  }

  test("comments: positions after two comments with unquotes") {
    val content = q""""real content""""
    val tree =
      q"""{
  a /* $content */
  // $content here
  b + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a /* $content */\n  // $content here\n  b + c\n}]
         |1 Term.Name [a]
         |2 Term.ApplyInfix [b + c]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [c]
         |7 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions after an unquote in a comment that starts the quasiquote") {
    val content = q""""real content""""
    val tree = q"/* $content */ b + c"
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.ApplyInfix [/* $content */ b + c]
         |1 Term.Name [b]
         |2 Term.Name [+]
         |3 Type.ArgClause []
         |4 Term.ArgClause [c]
         |5 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions of a comment with an unquote that starts the quasiquote") {
    val content = q""""real content""""
    val tree = q"/* $content */ b + c"
    val commented = tree.collect { case t if t.begComment.isDefined => t }.head
    assertNoDiff(
      positionsOrErrors(commented.begComment.get),
      """|0 Tree.Comments [/* $content */]
         |1 Tree.Comment [/* $content */]
         |2 Lit.String [/* $content */]
         |3 Lit.String ["real content"]
         |4 Lit.String [/* $content */]
         |""".stripMargin,
    )
  }

  test("comments: positions after an unquote and a comment with an unquote") {
    val content = q""""real content""""
    val tree =
      q"""{
  b + $content /* $content */ + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  b + `{$}content` /* $content */ + c\n}]
         |1 Term.ApplyInfix [b + `{$}content` /* $content */ + c]
         |2 Term.ApplyInfix [b + `{$}content`]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [`{$}content`]
         |7 Lit.String ["real content"]
         |8 Term.Name [+]
         |9 Type.ArgClause []
         |10 Term.ArgClause [c]
         |11 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions after an unquote right before a comment with an unquote") {
    val content = q""""real content""""
    val tree =
      q"""{
  b + $content/* $content */ + c
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  b + `{$}content`/* $content */ + c\n}]
         |1 Term.ApplyInfix [b + `{$}content`/* $content */ + c]
         |2 Term.ApplyInfix [b + `{$}content`]
         |3 Term.Name [b]
         |4 Term.Name [+]
         |5 Type.ArgClause []
         |6 Term.ArgClause [`{$}content`]
         |7 Lit.String ["real content"]
         |8 Term.Name [+]
         |9 Type.ArgClause []
         |10 Term.ArgClause [c]
         |11 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions of a block comment with two different unquotes") {
    val first = q""""one""""
    val second = q""""two""""
    val tree = q"0 /* $first and $second */"
    assertNoDiff(
      tree.endComment.get.values.map(_.parts.map(_.value).mkString("|")).mkString("\n"),
      """|/* |one| and |two| */
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree.endComment.get),
      """|0 Tree.Comments [/* $first and $second */]
         |1 Tree.Comment [/* $first and $second */]
         |2 Lit.String [/* $first and $second */]
         |3 Lit.String ["one"]
         |4 Lit.String [/* $first and $second */]
         |5 Lit.String ["two"]
         |6 Lit.String [/* $first and $second */]
         |""".stripMargin,
    )
  }

  test("comments: positions after a line comment with two different unquotes") {
    val first = q""""one""""
    val second = q""""two""""
    val tree =
      q"""{
  a // $first and $second here
  b
}"""
    val a = tree.collect { case t @ Term.Name("a") => t }.head
    assertNoDiff(
      a.endComment.get.values.map(_.parts.map(_.value).mkString("|")).mkString("\n"),
      """|// |one| and |two| here
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a // $first and $second here\n  b\n}]
         |1 Term.Name [a]
         |2 Term.Name [b]
         |""".stripMargin,
    )
  }

  test("comments: positions after a line comment that ends in an unquote") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  // $content
  b
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  // $content\n  b\n}]
         |1 Term.Name [a]
         |2 Term.Name [b]
         |""".stripMargin,
    )
  }

  test("comments: positions of a block comment with two unquotes in braces") {
    def lit(s: String) = Lit.String(s)
    val tree = q"0 /* ${lit("one")} and ${lit("two")} */"
    assertNoDiff(
      tree.endComment.get.values.map(_.parts.map(_.value).mkString("|")).mkString("\n"),
      """|/* |one| and |two| */
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree.endComment.get),
      """|0 Tree.Comments [/* ${lit("one")} and ${lit("two")} */]
         |1 Tree.Comment [/* ${lit("one")} and ${lit("two")} */]
         |2 Lit.String [/* ${lit("one")} and ${lit("two")} */]
         |3 Lit.String []
         |4 Lit.String [/* ${lit("one")} and ${lit("two")} */]
         |5 Lit.String []
         |6 Lit.String [/* ${lit("one")} and ${lit("two")} */]
         |""".stripMargin,
    )
  }

  test("comments: positions of a block comment with two unquotes before a tree") {
    val content = q""""real content""""
    val tree =
      q"""{
  a
  /* foo $content and $content bar */ b
}"""
    val b = tree.collect { case t @ Term.Name("b") => t }.head
    assertNoDiff(
      b.begComment.get.values.map(_.parts.map(_.value).mkString("|")).mkString("\n"),
      """|/* foo |real content| and |real content| bar */
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  a\n  /* foo $content and $content bar */ b\n}]
         |1 Term.Name [a]
         |2 Term.Name [b]
         |""".stripMargin,
    )
    assertNoDiff(
      tree.reprint,
      """|{
         |  a
         |  /* foo real content and real content bar */ b
         |}
         |""".stripMargin,
    )
  }

  test("comments: positions of a line comment that ends the quasiquote with an unquote") {
    val content = q""""real content""""
    val tree = q"b + c // $content"
    val c = tree.collect { case t @ Term.Name("c") => t }.head
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.ApplyInfix [b + c // $content]
         |1 Term.Name [b]
         |2 Term.Name [+]
         |3 Type.ArgClause []
         |4 Term.ArgClause [c]
         |5 Term.Name [c]
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(c.endComment.get),
      """|0 Tree.Comments [// $content]
         |1 Tree.Comment [// $content]
         |2 Lit.String [// $content]
         |3 Lit.String ["real content"]
         |4 Lit.String [// $content]
         |""".stripMargin,
    )
  }

  test("comments: syntax of a string literal after a comment with an unquote") {
    val content = q""""real content""""
    val tree = q"""/* $content */ f("a")"""
    assertNoDiff(
      tree.syntax,
      """|f("a")
         |""".stripMargin,
    )
  }

  test("comments: positions before a comment with an unquote that ends the quasiquote") {
    val content = q""""real content""""
    val tree = q"b + c /* $content */"
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.ApplyInfix [b + c /* $content */]
         |1 Term.Name [b]
         |2 Term.Name [+]
         |3 Type.ArgClause []
         |4 Term.ArgClause [c]
         |5 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: positions of a comment with an unquote that ends the quasiquote") {
    val content = q""""real content""""
    val tree = q"b + c /* $content */"
    val c = tree.collect { case t @ Term.Name("c") => t }.head
    assertNoDiff(
      positionsOrErrors(c.endComment.get),
      """|0 Tree.Comments [/* $content */]
         |1 Tree.Comment [/* $content */]
         |2 Lit.String [/* $content */]
         |3 Lit.String ["real content"]
         |4 Lit.String [/* $content */]
         |""".stripMargin,
    )
  }

  test("comments: positions after a comment with an unquote beside unquoted args") {
    val content = q""""real content""""
    val args = List(q"x", q"y")
    val tree = q"f(..$args, /* $content */ c)"
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Apply [f(/* .. */`{$}args`, /* $content */ c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(/* .. */`{$}args`, /* $content */ c)]
         |3 Term.Name [x]
         |4 Term.Name [y]
         |5 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("comments: a pattern with a comment, a tree without one")(assertEquals(
    q"0" match {
      case q"0 /* a */" => true
      case _ => false
    },
    true,
  ))

  test("comments: a pattern without a comment, a tree with one")(assertEquals(
    q"0 /* a */" match {
      case q"0" => true
      case _ => false
    },
    true,
  ))

  test("comments: a pattern with an unquote and a comment")(assertEquals(
    q"f(0)" match {
      case q"f($x /* a */)" => x.syntax
      case _ => "none"
    },
    "0",
  ))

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

  test("#4481: quasiquote with ellipsis") {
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

  test("#4711 unquote in generated origin input") {
    val terms = List(q"a")
    val x = terms.head
    def inputText(tree: Tree): String = tree.origin match {
      case y: Origin.ParsedSpliced => y.input.text
      case y => fail(s"origin doesn't match: $y")
    }
    assertNoDiff(inputText(q"$x.b"), "`{$}x`.b")
    assertNoDiff(inputText(q"${terms(0)}.c"), "`{$}{terms(0)}`.c")
  }

  private def withRunsOfSpaces(): Tree = q"f(a,  b,  c)"

  private def withRunsOfSpacesAfterUnquote(): Tree = {
    val x = q"a"
    q"f($x,  b,  c)"
  }

  private def multiLine(): Tree =
    q"""{
      a
      b
    }"""

  private val withGroupedWhitespace = TokenizerOptions.default.withGroupWhitespace(true)

  private val groupingTokenize: Tokenize = new Tokenize {
    def apply(input: Input, dialect: Dialect): Tokenized = Tokenized
      .Success(new ScalametaTokenizer(input, dialect)(withGroupedWhitespace).tokenize())
  }

  test("quasiquote with runs of spaces: positions")(assertNoDiff(
    positionsOrErrors(withRunsOfSpaces()),
    """|0 Term.Apply [f(a,  b,  c)]
       |1 Term.Name [f]
       |2 Term.ArgClause [(a,  b,  c)]
       |3 Term.Name [a]
       |4 Term.Name [b]
       |5 Term.Name [c]
       |""".stripMargin,
  ))

  test("quasiquote with runs of spaces: positions, grouped whitespace") {
    val expected =
      """|0 Term.Apply [f(a,  b,  c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(a,  b,  c)]
         |3 Term.Name [a]
         |4 Term.Name [b]
         |5 Term.Name [c]
         |""".stripMargin
    TokenizerOptions.global
      .withValue(withGroupedWhitespace)(assertNoDiff(positionsOrErrors(withRunsOfSpaces()), expected))
  }

  test("quasiquote with runs of spaces: positions, options with a Tokenize that groups") {
    val expected =
      """|0 Term.Apply [f(a,  b,  c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(a,  b,  c)]
         |3 Term.Name [a]
         |4 Term.Name [b]
         |5 Term.Name [c]
         |""".stripMargin
    TokenizerOptions.global.withValue(
      TokenizerOptions.default.withTokenize(Some(groupingTokenize)),
    )(assertNoDiff(positionsOrErrors(withRunsOfSpaces()), expected))
  }

  test("quasiquote with runs of spaces: positions, a global Tokenize that groups") {
    val expected =
      """|0 Term.Apply [f(a,  b,  c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(a,  b,  c)]
         |3 Term.Name [a]
         |4 Term.Name [b]
         |5 Term.Name [c]
         |""".stripMargin
    Tokenize.global
      .withValue(groupingTokenize)(assertNoDiff(positionsOrErrors(withRunsOfSpaces()), expected))
  }

  test("quasiquote with runs of spaces: tokens") {
    assertTokensAsStructureLines(
      withRunsOfSpaces().tokens,
      """|BOF [0..0)
         |Ident(f) [0..1)
         |LeftParen [1..2)
         |Ident(a) [2..3)
         |Comma [3..4)
         |Space [4..5)
         |Space [5..6)
         |Ident(b) [6..7)
         |Comma [7..8)
         |Space [8..9)
         |Space [9..10)
         |Ident(c) [10..11)
         |RightParen [11..12)
         |EOF [12..12)
         |""".stripMargin,
    )
  }

  test("quasiquote with runs of spaces: tokens, grouped whitespace") {
    val expected =
      """|BOF [0..0)
         |Ident(f) [0..1)
         |LeftParen [1..2)
         |Ident(a) [2..3)
         |Comma [3..4)
         |Space [4..5)
         |Space [5..6)
         |Ident(b) [6..7)
         |Comma [7..8)
         |Space [8..9)
         |Space [9..10)
         |Ident(c) [10..11)
         |RightParen [11..12)
         |EOF [12..12)
         |""".stripMargin
    TokenizerOptions.global.withValue(withGroupedWhitespace)(
      assertTokensAsStructureLines(withRunsOfSpaces().tokens, expected),
    )
  }

  test("quasiquote with runs of spaces after an unquote: positions")(assertNoDiff(
    positionsOrErrors(withRunsOfSpacesAfterUnquote()),
    """|0 Term.Apply [f(`{$}x`,  b,  c)]
       |1 Term.Name [f]
       |2 Term.ArgClause [(`{$}x`,  b,  c)]
       |3 Term.Name [a]
       |4 Term.Name [b]
       |5 Term.Name [c]
       |""".stripMargin,
  ))

  test("quasiquote with runs of spaces after an unquote: positions, grouped whitespace") {
    val expected =
      """|0 Term.Apply [f(`{$}x`,  b,  c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(`{$}x`,  b,  c)]
         |3 Term.Name [a]
         |4 Term.Name [b]
         |5 Term.Name [c]
         |""".stripMargin
    TokenizerOptions.global.withValue(withGroupedWhitespace)(
      assertNoDiff(positionsOrErrors(withRunsOfSpacesAfterUnquote()), expected),
    )
  }

  test("quasiquote with runs of spaces: its input's tokens, grouped whitespace") {
    TokenizerOptions.global.withValue(withGroupedWhitespace) {
      val tree = withRunsOfSpaces()
      tree.tokens // the source's first read
      assertTokensAsStructureLines(
        tree.origin.inputOpt.get.tokenize.get,
        """|BOF [0..0)
           |Ident(f) [0..1)
           |LeftParen [1..2)
           |Ident(a) [2..3)
           |Comma [3..4)
           |MultiHS(2) [4..6)
           |Ident(b) [6..7)
           |Comma [7..8)
           |MultiHS(2) [8..10)
           |Ident(c) [10..11)
           |RightParen [11..12)
           |EOF [12..12)
           |""".stripMargin,
      )
    }
  }

  test("quasiquote with runs of spaces after an unquote: tokens") {
    assertTokensAsStructureLines(
      withRunsOfSpacesAfterUnquote().tokens,
      """|BOF [0..0)
         |Ident(f) [0..1)
         |LeftParen [1..2)
         |Ident({$}x) [2..8)
         |Comma [8..9)
         |Space [9..10)
         |Space [10..11)
         |Ident(b) [11..12)
         |Comma [12..13)
         |Space [13..14)
         |Space [14..15)
         |Ident(c) [15..16)
         |RightParen [16..17)
         |EOF [17..17)
         |""".stripMargin,
    )
  }

  test("quasiquote with runs of spaces after an unquote: tokens, grouped whitespace") {
    val expected =
      """|BOF [0..0)
         |Ident(f) [0..1)
         |LeftParen [1..2)
         |Ident({$}x) [2..8)
         |Comma [8..9)
         |Space [9..10)
         |Space [10..11)
         |Ident(b) [11..12)
         |Comma [12..13)
         |Space [13..14)
         |Space [14..15)
         |Ident(c) [15..16)
         |RightParen [16..17)
         |EOF [17..17)
         |""".stripMargin
    TokenizerOptions.global.withValue(withGroupedWhitespace)(
      assertTokensAsStructureLines(withRunsOfSpacesAfterUnquote().tokens, expected),
    )
  }

  test("multi-line quasiquote: positions")(assertNoDiff(
    positionsOrErrors(multiLine()),
    """|0 Term.Block [{\n      a\n      b\n    }]
       |1 Term.Name [a]
       |2 Term.Name [b]
       |""".stripMargin,
  ))

  test("multi-line quasiquote: positions, grouped whitespace") {
    val expected =
      """|0 Term.Block [{\n      a\n      b\n    }]
         |1 Term.Name [a]
         |2 Term.Name [b]
         |""".stripMargin
    TokenizerOptions.global
      .withValue(withGroupedWhitespace)(assertNoDiff(positionsOrErrors(multiLine()), expected))
  }

}
