// FIXME: https://github.com/scalatest/scalatest/issues/1112
// If a test suite is defined in an empty package (i.e. outside any package declarations),
// then it will spuriously fail to compile.
// Discussion: https://github.com/scalameta/scalameta/issues/772#issuecomment-362380136

// package scala.meta.tests
package quasiquotes

import org.scalameta.tests.*
import scala.meta.tests.TreeSuiteBase

import typecheckError.Options.WithPositions

// FIXME: https://github.com/scalatest/scalatest/issues/1112
// I had to remove $ characters from all test names in this file.
// This is because ScalaTest seems to erroneously consider dollars to be name terminators,
// so it would spuriously crash with "duplicated test" exceptions for e.g.:
// test("...$ in Pat.Extract") { ... } and test("...$ in Pat.ExtractInfix")  { .. }.

class ErrorSuite extends TreeSuiteBase {

  test("val q\"type name[A] = B\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val q"type $name[$X] = $Y" = q"type List[+A] = List[A]"
    """,
      )
        // Scala 2.13.7 adds additional message
        .replaceAll(
          "Identifiers that begin with uppercase are not pattern variables but match the value in scope.\r?\n",
          "",
        ),
      """|<macro>:4: not found: value X
         |      val q"type $name[$X] = $Y" = q"type List[+A] = List[A]"
         |                        ^""".stripMargin,
    )
  }

  test("an ambiguous Unlift") {
    val error = typecheckError {
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      implicit val one: quasiquotes.Unlift[Term, Int] = quasiquotes.Unlift { case _ => 1 }
      implicit val two: quasiquotes.Unlift[Term, Int] = quasiquotes.Unlift { case _ => 2 }
      q"x + y" match { case q"${x: Int} + y" => x }
    """
    }
      // Scala 2.12 lists the candidates in another format
      .replaceAll(" (both|and) value .*\r?\n", "")
    assertNoDiff(
      error,
      """|<macro>:6: ambiguous implicit values:
         | match expected type scala.meta.quasiquotes.Unlift[scala.meta.Term,Int]
         |      q"x + y" match { case q"${x: Int} + y" => x }
         |                            ^""".stripMargin,
    )
  }

  test("q\"foo + class\"")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"foo + class"
    """,
    ),
    """|<macro>:4: `;` expected but `class` found
       |      q"foo + class"
       |              ^""".stripMargin,
  ))

  test("q\"new init = 5\"")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val init = init"K(1)(0)"
      q"new $init = 5"
    """,
    ),
    """|<macro>:5: `;` expected but `=` found
       |      q"new $init = 5"
       |                  ^""".stripMargin,
  ))

  test("q\"foo(x)\" when x has incompatible type") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      class Dummy
      val x = new Dummy
      q"foo($x)"
    """,
      ),
      """|<macro>:6: type mismatch when unquoting;
         | found   : Dummy
         | required: scala.meta.Term
         |      q"foo($x)"
         |            ^""".stripMargin,
    )
  }

  test("q\"x\" when x has incompatible type") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      class Dummy
      val x = new Dummy
      q"$x"
    """,
      ),
      """|<macro>:6: type mismatch when unquoting;
         | found   : Dummy
         | required: scala.meta.Stat
         |      q"$x"
         |        ^""".stripMargin,
    )
  }

  test("q\"foo(..xs)\" when xs has incompatible type") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      class Dummy
      val xs = List(new Dummy)
      q"foo(..$xs)"
    """,
      ),
      """|<macro>:6: type mismatch when unquoting;
         | found   : List[Dummy]
         | required: scala.meta.Term.ArgClause
         |      q"foo(..$xs)"
         |           ^""".stripMargin,
    )
  }

  test("q\"foo(xs)\" when xs has incompatible type") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xs = List(q"x")
      q"foo($xs)"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : List[scala.meta.Term.Name]
         | required: scala.meta.Term
         |      q"foo($xs)"
         |            ^""".stripMargin,
    )
  }

  test("q\"xs\" when xs has incompatible type") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xs = List(q"x")
      q"$xs"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : List[scala.meta.Term.Name]
         | required: scala.meta.Stat
         |      q"$xs"
         |        ^""".stripMargin,
    )
  }

  test("q\"...xss\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xss = List(List(q"x"))
      q"...$xss"
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      q"...$xss"
         |        ^""".stripMargin,
    )
  }

  test("q\"xss\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xss = List(List(q"x"))
      q"$xss"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : List[List[scala.meta.Term.Name]]
         | required: scala.meta.Stat
         |      q"$xss"
         |        ^""".stripMargin,
    )
  }

  test("q\"foo[..terms]\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val terms = List(q"T", q"U")
      q"foo[..$terms]"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : List[scala.meta.Term.Name]
         | required: scala.meta.Type.ArgClause
         |      q"foo[..$terms]"
         |           ^""".stripMargin,
    )
  }

  test("q\"foo(x, ..ys, z, ..ts)\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val tree = q"foo(1, 2, 3)"
      tree match {
        case q"$_($x, ..$ys, $z, ..$ts)" =>
          println(x)
          println(ys)
          println(z)
      }
    """,
      ),
      """|<macro>:6: rank mismatch when unquoting;
         | found   : ..$
         | required: $
         |Note that you can extract a list into an unquote when pattern matching,
         |it just cannot follow another list either directly or indirectly.
         |        case q"$_($x, ..$ys, $z, ..$ts)" =>
         |                                 ^""".stripMargin,
    )
  }

  test("q\"\"\" \"$x\" \"\"\"")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val x = "hello"
      qQQQ "$x" QQQ
    """,
    ),
    """|<macro>:5: can't unquote into string literals
      |      qQQQ "$x" QQQ
      |            ^""".replace("QQQ", "\"\"\"").stripMargin,
  ))

  test("q\"val name = foo\"")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = q"x"
      q"val $name = foo"
    """,
    ),
    """|<macro>:5: can't unquote a name here, use a pattern instead (e.g. p"x")
       |      q"val $name = foo"
       |            ^""".stripMargin,
  ))

  test("q\"var name = foo\"")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = q"x"
      q"var $name = foo"
    """,
    ),
    """|<macro>:5: can't unquote a name here, use a pattern instead (e.g. p"x")
       |      q"var $name = foo"
       |            ^""".stripMargin,
  ))

  test("p\"name: T\"")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = q"x"
      p"$name: T"
    """,
    ),
    """|<macro>:5: can't unquote a name here, use a pattern instead (e.g. p"x")
       |      p"$name: T"
       |        ^""".stripMargin,
  ))

  test("""q"qname" when qname has incompatible type """) {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = t"x"
      q"$name"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : scala.meta.Type.Name
         | required: scala.meta.Stat
         |      q"$name"
         |        ^""".stripMargin,
    )
  }

  test("""q"expr: tpe" when tpe has incompatible type """) {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val tpe = q"T"
      q"expr: $tpe"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : scala.meta.Term.Name
         | required: scala.meta.Type
         |      q"expr: $tpe"
         |              ^""".stripMargin,
    )
  }

  test("""q"expr: tpe" when expr has incompatible type """) {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val expr = t"x"
      q"$expr: tpe"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : scala.meta.Type.Name
         | required: scala.meta.Term
         |      q"$expr: tpe"
         |        ^""".stripMargin,
    )
  }

  test("""q"expr: tpes" """)(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val tpes = List(q"T")
      q"expr: ..$tpes"
    """,
    ),
    """|<macro>:5: `identifier` expected but `ellipsis` found
       |      q"expr: ..$tpes"
       |              ^""".stripMargin,
  ))

  test("""q"expr.name" when name has incompatible type """) {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = t"T"
      q"expr.$name"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : scala.meta.Type.Name
         | required: scala.meta.Term.Name
         |      q"expr.$name"
         |             ^""".stripMargin,
    )
  }

  test("""q"expr.name" when expr has incompatible type """) {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val expr = t"T"
      q"$expr.name"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : scala.meta.Type.Name
         | required: scala.meta.Term
         |      q"$expr.name"
         |        ^""".stripMargin,
    )
  }

  test("""q"expr.names" """)(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val names = List(q"T")
      q"expr. ..$names"
    """,
    ),
    """|<macro>:5: `identifier` expected but `ellipsis` found
       |      q"expr. ..$names"
       |              ^""".stripMargin,
  ))

  test("""p"pat @ pat"""") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val pat1 = p"`x`"
      val pat2 = p"y"
      p"$pat1 @ $pat2"
    """,
      ),
      """|<macro>:6: can't unquote a name here, use a pattern instead (e.g. p"x")
         |      p"$pat1 @ $pat2"
         |        ^""".stripMargin,
    )
  }

  test("""p"ref[..tpes](..pats)""") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val p"$ref[..$tpes](..$pats)" = p"x[A, B]"
    """,
      ),
      """|<macro>:4: pattern must be a value or have parens: x[A, B]
         |      val p"$ref[..$tpes](..$pats)" = p"x[A, B]"
         |                                               ^""".stripMargin,
    )
  }

  test("""p"pat: tpe"""") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val pat = p"`x`"
      val tpe = t"T"
      p"$pat: $tpe"
    """,
      ),
      """|<macro>:6: can't unquote a name here, use a pattern instead (e.g. p"x")
         |      p"$pat: $tpe"
         |        ^""".stripMargin,
    )
  }

  test("p\"case X: T =>\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val p"case $X: T => " = p"case x: T =>"
    """,
      ) // Scala 2.13.7 adds additional message
        .replaceAll(
          "Identifiers that begin with uppercase are not pattern variables but match the value in scope.\r?\n",
          "",
        ),
      """|<macro>:4: not found: value X
         |      val p"case $X: T => " = p"case x: T =>"
         |                  ^""".stripMargin,
    )
  }

  test("""q"..mods def this(...paramss) = expr"""") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"private final def this(x: X, y: Y) = foo"
    """,
      ),
      """|<macro>:4: `this` expected but `identifier` found
         |      q"private final def this(x: X, y: Y) = foo"
         |                                             ^""".stripMargin,
    )
  }

  test("unquote List[T] into Option[List[T]]") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val stats = List(q"def x = 42")
      q"class C { $stats }"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : List[scala.meta.Defn.Def]
         | required: scala.meta.Stat
         |      q"class C { $stats }"
         |                  ^""".stripMargin,
    )
  }

  test("unquote Option[List[T]] into Option[List[T]]") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val stats = Some(List(q"def x = 42"))
      q"class C { $stats }"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : Some[List[scala.meta.Defn.Def]]
         | required: scala.meta.Stat
         |      q"class C { $stats }"
         |                  ^""".stripMargin,
    )
  }

  test("q\"package foo {}; package bar {}\"") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"package foo {}; package bar {}"
    """,
      ),
      """|<macro>:4: these statements can't be mixed together, try source"..." instead
         |      q"package foo {}; package bar {}"
         |        ^""".stripMargin,
    )
  }

  test("unquote into character literals")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = 'f'
      q"'$foo'"
    """,
    ),
    """|<macro>:5: can't unquote into character literals
       |      q"'$foo'"
       |         ^""".stripMargin,
  ))

  test("unquote into single-line string literals")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = "foo"
      qQQQ "$foo" QQQ
    """,
    ),
    """|<macro>:5: can't unquote into string literals
       |      qQQQ "$foo" QQQ
       |            ^""".stripMargin.replace("QQQ", "\"\"\""),
  ))

  test("unquote into single-line string interpolations")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = "foo"
      qQQQ s"$foo" QQQ
    """,
    ),
    """|<macro>:5: can't unquote into string interpolations
      |      qQQQ s"$foo" QQQ
      |             ^""".replace("QQQ", "\"\"\"").stripMargin,
  ))

  test("unquote into single-line string interpolations, with braces") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = "foo"
      qQQQ s"${foo}" QQQ
    """,
      ),
      """|<macro>:5: can't unquote into string interpolations
         |      qQQQ s"${foo}" QQQ
         |             ^""".replace("QQQ", "\"\"\"").stripMargin,
    )
  }

  test("unquote into single-line string interpolations, with braces amd complex expression") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = "foo"
      qQQQ s"${foo + foo}" QQQ
    """,
      ),
      """|<macro>:5: can't unquote into string interpolations
         |      qQQQ s"${foo + foo}" QQQ
         |             ^""".replace("QQQ", "\"\"\"").stripMargin,
    )
  }

  test("unquote into xml literals") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = "foo"
      q"<$foo></foo>"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : String
         | required: scala.meta.Term.Name
         |      q"<$foo></foo>"
         |         ^""".stripMargin,
    )
  }

  test("unquote into backquoted identifiers")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val foo = "foo"
      q"`$foo`"
    """,
    ),
    """|<macro>:5: can't unquote into quoted identifiers
       |      q"`$foo`"
       |         ^""".stripMargin,
  ))

  test("weirdness after dot-dot")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"..x${???}"
    """,
    ),
    """|<macro>:4: $, ( or { expected but identifier found
       |      q"..x${???}"
       |          ^""".stripMargin,
  ))

  test("weirdness after triple-dor")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"foo(...x${???})"
    """,
    ),
    """|<macro>:4: $, ( or { expected but identifier found
       |      q"foo(...x${???})"
       |               ^""".stripMargin,
  ))

  test("x before triple-dot") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xss = List(List(q"x"))
      q"foo(x, ...$xss)"
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      q"foo(x, ...$xss)"
         |               ^""".stripMargin,
    )
  }

  test("no-dot before triple-dot") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val x = q"x"
      val xss = List(List(q"x"))
      q"foo($x, ...$xss)"
    """,
      ),
      """|<macro>:6: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      q"foo($x, ...$xss)"
         |                ^""".stripMargin,
    )
  }

  test("dot-dot before triple-dot") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xs = List(q"x")
      val xss = List(List(q"x"))
      q"foo(..$xs, ...$xss)"
    """,
      ),
      """|<macro>:6: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      q"foo(..$xs, ...$xss)"
         |                   ^""".stripMargin,
    )
  }

  test("triple-dot before triple-dot")(assertNoDiff(
    typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val xss = List(List(q"x"))
      q"foo(...$xss, ...$xss)"
    """,
    ),
    """|<macro>:5: `)` expected but `,` found
       |      q"foo(...$xss, ...$xss)"
       |                   ^""".stripMargin,
  ))

  test("triple-dot inside triple-dot (1)") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      ??? match {
        case q"$_(...$argss)(...$_)" =>
      }
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ..$
         | required: $
         |Note that you can extract a list into an unquote when pattern matching,
         |it just cannot follow another list either directly or indirectly.
         |        case q"$_(...$argss)(...$_)" =>
         |                            ^""".stripMargin,
    )
  }

  test("triple-dot inside triple-dot (2)") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      ??? match {
        case q"$_(...$argss)(foo)(...$_)" =>
      }
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ..$
         | required: $
         |Note that you can extract a list into an unquote when pattern matching,
         |it just cannot follow another list either directly or indirectly.
         |        case q"$_(...$argss)(foo)(...$_)" =>
         |                                 ^""".stripMargin,
    )
  }

  test("triple-dot in Term.ApplyInfix") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val argss = List(List("y"))
      q"x + (...$argss)"
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      q"x + (...$argss)"
         |             ^""".stripMargin,
    )
  }

  test("triple-dot in Pat.Extract") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val patss = List(List("x"))
      p"Foo(...$patss)"
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      p"Foo(...$patss)"
         |            ^""".stripMargin,
    )
  }

  test("triple-dot in Pat.ExtractInfix") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val patss = List(List("x"))
      p"x Foo (...$patss)"
    """,
      ),
      """|<macro>:5: rank mismatch when unquoting;
         | found   : ...$
         | required: $ or ..$
         |      p"x Foo (...$patss)"
         |               ^""".stripMargin,
    )
  }

  test("expected-template") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      val notReallyAParent = t"_root_.scala.AnyVal"
      q"class C $notReallyAParent"
    """,
      ),
      """|<macro>:4: type mismatch when unquoting;
         | found   : scala.meta.Type.Select
         | required: scala.meta.Template
         |      q"class C $notReallyAParent"
         |                ^
         |""".stripMargin,
    )
  }

  test("expected-init") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      val notReallyAParent = t"_root_.scala.AnyVal"
      q"class C extends $notReallyAParent"
    """,
      ),
      """|<macro>:4: type mismatch when unquoting;
         | found   : scala.meta.Type.Select
         | required: scala.meta.Init
         |      q"class C extends $notReallyAParent"
         |                        ^
         |""".stripMargin,
    )
  }

  test("comments: a hole of the wrong type in a comment") {
    assertNoDiff(
      typecheckError(
        """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = q"x"
      q"0 /* $name */"
    """,
      ),
      """|<macro>:5: type mismatch when unquoting;
         | found   : scala.meta.Term.Name
         | required: scala.meta.Lit.String
         |      q"0 /* $name */"
         |              ^
         |""".stripMargin,
    )
  }

  test("comments: an unclosed comment") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0 /* foo"
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: unclosed comment
         |      q"0 /* foo"
         |               ^""".stripMargin,
    )
  }

  test("comments: an unclosed comment with an unquote") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      val name = Lit.String("x")
      q"0 /* $name"
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:5: unclosed comment
         |      q"0 /* $name"
         |                  ^""".stripMargin,
    )
  }

  test("comments: an unquote in a comment of a pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: can't unquote inside a comment of a pattern
         |      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
         |                                ^""".stripMargin,
    )
  }

  test("comments: an unquote in a line comment of a pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: can't unquote inside a comment of a pattern
         |      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
         |                                ^""".stripMargin,
    )
  }

  test("comments: an unquote in a comment before a pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: can't unquote inside a comment of a pattern
         |      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
         |                              ^""".stripMargin,
    )
  }

  test("comments: an unquote in code and one in a comment of a pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: can't unquote inside a comment of a pattern
         |      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
         |                                 ^""".stripMargin,
    )
  }

  test("comments: an unquote in a comment of a triple-quoted pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case qQQQ0 /* $c */QQQ => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: can't unquote inside a comment of a pattern
       |      q"0" match { case qQQQ0 /* $c */QQQ => c.toString; case _ => "none" }
       |                                  ^""".replace("QQQ", "\"\"\"").stripMargin,
    )
  }

  test("comments: an unquote in a comment of an inner tree of a pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: can't unquote inside a comment of a pattern
         |      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
         |                                  ^""".stripMargin,
    )
  }

  test("a pattern for the arguments of a call, as names") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"f(a)" match { case q"f(..${args: List[Term.Name]})" => args; case _ => Nil }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: type mismatch when unquoting;
         | found   : scala.meta.Term.ArgClause
         | required: List[scala.meta.Term.Name]
         |      q"f(a)" match { case q"f(..${args: List[Term.Name]})" => args; case _ => Nil }
         |                              ^""".stripMargin,
    )
  }

  test("an enum case with an unquoted name") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"enum A { case ${q"X"} }" match { case q"enum A { case $x }" => x }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: illegal start of definition `case`
         |      q"enum A { case ${q"X"} }" match { case q"enum A { case $x }" => x }
         |                 ^""".stripMargin,
    )
  }

  test("a given with an unquoted name") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"given ${q"g"}: T = 1" match { case q"given $g: T = 1" => g }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: `;` expected but `:` found
         |      q"given ${q"g"}: T = 1" match { case q"given $g: T = 1" => g }
         |                     ^""".stripMargin,
    )
  }

  test("an implicit lambda with an unquoted parameter") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"{ implicit ${q"x"} => y }" match { case q"{ implicit $x => y }" => x }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: expected start of definition
         |      q"{ implicit ${q"x"} => y }" match { case q"{ implicit $x => y }" => x }
         |                           ^""".stripMargin,
    )
  }

  test("a case with an unquoted pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"x match { case ${p"y"} => z }" match { case q"x match { case $y => z }" => y }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: `}` expected but `=>` found
         |      q"x match { case ${p"y"} => z }" match { case q"x match { case $y => z }" => y }
         |                               ^""".stripMargin,
    )
  }

  test("a generator with an unquoted typed pattern") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"for (${p"x"}: T <- y) z" match { case q"for ($x: T <- y) z" => x }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: `)` expected but `<-` found
         |      q"for (${p"x"}: T <- y) z" match { case q"for ($x: T <- y) z" => x }
         |                        ^""".stripMargin,
    )
  }

  test("a type selected from an unquote") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"a: ${q"b"}.C" match { case q"a: $b.C" => b }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: identifier expected
         |      q"a: ${q"b"}.C" match { case q"a: $b.C" => b }
         |           ^""".stripMargin,
    )
  }

  test("a named tuple type with an unquoted name") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"a: (${t"x"}: B, y: C)" match { case q"a: ($x: B, y: C)" => x }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: `)` expected but `:` found
         |      q"a: (${t"x"}: B, y: C)" match { case q"a: ($x: B, y: C)" => x }
         |                   ^""".stripMargin,
    )
  }

  test("an import of an unquoted name") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"import a.${q"b"}" match { case q"import a.$b" => b }
    """,
    ).linesIterator.take(2).mkString("\n")
    assertNoDiff(
      error,
      """|<macro>:4: exception during macro expansion: 
         |java.lang.UnsupportedOperationException: unsupported unquoting position""".stripMargin,
    )
  }

  test("a using parameter with an unquoted type") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"def f(using ${t"T"}): Int" match { case q"def f(using $t): Int" => t }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: `identifier` expected but `)` found
         |      q"def f(using ${t"T"}): Int" match { case q"def f(using $t): Int" => t }
         |                           ^""".stripMargin,
    )
  }

  test("a call of an unquote in a template") {
    val error = typecheckError(
      """
      import scala.meta._
      import scala.meta.dialects.Scala3
      q"class A { ${q"f"}(1) }" match { case q"class A { $f(1) }" => f }
    """,
    )
    assertNoDiff(
      error,
      """|<macro>:4: `;` expected but `(` found
         |      q"class A { ${q"f"}(1) }" match { case q"class A { $f(1) }" => f }
         |                         ^""".stripMargin,
    )
  }

}
