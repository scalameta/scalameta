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
      error.linesIterator.find(_.contains("Exception:")).getOrElse(""),
      "java.util.NoSuchElementException: None.get",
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
      error.linesIterator.find(_.contains("Exception:")).getOrElse(""),
      "java.util.NoSuchElementException: None.get",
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
      error.linesIterator.find(_.contains("Exception:")).getOrElse(""),
      "java.util.NoSuchElementException: None.get",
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
      error.linesIterator.find(_.contains("Exception:")).getOrElse(""),
      "java.util.NoSuchElementException: None.get",
    )
  }

  test("comments: an unquote in a comment of a triple-quoted pattern") {
    val error =
      compileErrors("import scala.meta._; import scala.meta.dialects.Scala211; q\"0\" match { case q\"\"\"0 /* $c */\"\"\" => c.toString; case _ => \"none\" }")
    assertNoDiff(
      error.linesIterator.find(_.contains("Exception:")).getOrElse(""),
      "java.util.NoSuchElementException: None.get",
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
      error.linesIterator.find(_.contains("Exception:")).getOrElse(""),
      "java.util.NoSuchElementException: None.get",
    )
  }

}
