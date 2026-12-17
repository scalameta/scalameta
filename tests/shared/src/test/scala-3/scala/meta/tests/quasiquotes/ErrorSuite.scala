package scala.meta.tests

package quasiquotes

class ErrorSuite extends TreeSuiteBase {

  test("comments: an unquote in a comment of a pattern") {
    val error = compileErrors(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|error: Not found: c
         |      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
         |                                         ^
         |error: Wrong number of argument patterns for _root_.scala.StringContext("0 /* ", " */").q; expected: ()
         |      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
         |                        ^
         |error:  <error macro expansion was stopped> is not a valid result type of an unapply method of an extractor.
         |      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
         |                        ^
         |error: can't unquote inside a comment of a pattern
         |      q"0" match { case q"0 /* $c */" => c.toString; case _ => "none" }
         |                               ^""".stripMargin,
    )
  }

  test("comments: an unquote in a line comment of a pattern") {
    val error = compileErrors(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|error: Not found: c
         |      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
         |                                      ^
         |error: Wrong number of argument patterns for _root_.scala.StringContext("0 // ", "").q; expected: ()
         |      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
         |                        ^
         |error:  <error macro expansion was stopped> is not a valid result type of an unapply method of an extractor.
         |      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
         |                        ^
         |error: can't unquote inside a comment of a pattern
         |      q"0" match { case q"0 // $c" => c.toString; case _ => "none" }
         |                               ^""".stripMargin,
    )
  }

  test("comments: an unquote in a comment before a pattern") {
    val error = compileErrors(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|error: Not found: c
         |      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
         |                                         ^
         |error: Wrong number of argument patterns for _root_.scala.StringContext("/* ", " */ 0").q; expected: ()
         |      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
         |                        ^
         |error:  <error macro expansion was stopped> is not a valid result type of an unapply method of an extractor.
         |      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
         |                        ^
         |error: can't unquote inside a comment of a pattern
         |      q"0" match { case q"/* $c */ 0" => c.toString; case _ => "none" }
         |                             ^""".stripMargin,
    )
  }

  test("comments: an unquote in code and one in a comment of a pattern") {
    val error = compileErrors(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|error: Not found: c
         |      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
         |                                          ^
         |error: Wrong number of argument patterns for _root_.scala.StringContext("", " /* ", " */").q; expected: ()
         |      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
         |                        ^
         |error:  <error macro expansion was stopped> is not a valid result type of an unapply method of an extractor.
         |      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
         |                        ^
         |error: can't unquote inside a comment of a pattern
         |      q"0" match { case q"$x /* $c */" => c.toString; case _ => "none" }
         |                                ^""".stripMargin,
    )
  }

  test("comments: an unquote in a comment of a triple-quoted pattern") {
    val error =
      compileErrors("import scala.meta._; import scala.meta.dialects.Scala211; q\"0\" match { case q\"\"\"0 /* $c */\"\"\" => c.toString; case _ => \"none\" }")
    assertNoDiff(
      error,
      """|error: Not found: c
       |import scala.meta._; import scala.meta.dialects.Scala211; q"0" match { case qQQQ0 /* $c */QQQ => c.toString; case _ => "none" }
       |                                                                                                 ^
       |error: Wrong number of argument patterns for _root_.scala.StringContext("0 /* ", " */").q; expected: ()
       |import scala.meta._; import scala.meta.dialects.Scala211; q"0" match { case qQQQ0 /* $c */QQQ => c.toString; case _ => "none" }
       |                                                                            ^
       |error:  <error macro expansion was stopped> is not a valid result type of an unapply method of an extractor.
       |import scala.meta._; import scala.meta.dialects.Scala211; q"0" match { case qQQQ0 /* $c */QQQ => c.toString; case _ => "none" }
       |                                                                            ^
       |error: can't unquote inside a comment of a pattern
       |import scala.meta._; import scala.meta.dialects.Scala211; q"0" match { case qQQQ0 /* $c */QQQ => c.toString; case _ => "none" }
       |                                                                                     ^"""
        .replace("QQQ", "\"\"\"").stripMargin,
    )
  }

  test("comments: an unquote in a comment of an inner tree of a pattern") {
    val error = compileErrors(
      """
      import scala.meta._
      import scala.meta.dialects.Scala211
      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
    """,
    )
    assertNoDiff(
      error,
      """|error: Not found: c
         |      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
         |                                            ^
         |error: Wrong number of argument patterns for _root_.scala.StringContext("f(0 /* ", " */)").q; expected: ()
         |      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
         |                        ^
         |error:  <error macro expansion was stopped> is not a valid result type of an unapply method of an extractor.
         |      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
         |                        ^
         |error: can't unquote inside a comment of a pattern
         |      q"0" match { case q"f(0 /* $c */)" => c.toString; case _ => "none" }
         |                                 ^""".stripMargin,
    )
  }

}
