package scala.meta.tests.parsers.dotty

import scala.meta.*

class LanguageExtensionsSuite extends BaseDottySuite {

  private val trackedDialect: Dialect = dialects.Scala3.withAllowTrackedParameters(true)
  private val captureCheckingDialect: Dialect = dialects.Scala3.withAllowCaptureChecking(true)

  test("tracked modifier for val param of class") {
    implicit val dialect: Dialect = trackedDialect
    val code = """|class Vec(tracked val size: Int)""".stripMargin
    val tree = Defn.Class(
      Nil,
      Type.Name("Vec"),
      Nil,
      ctorp(Term.Param(
        List(Mod.Tracked(), Mod.ValParam()),
        Term.Name("size"),
        Some(Type.Name("Int")),
        None,
      )),
      tplNoBody(),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("tracked modifier for non-val param of class") {
    implicit val dialect: Dialect = trackedDialect
    val code = """|class Vec(tracked size: Int)""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("tracked modifier for a def parameter") {
    implicit val dialect: Dialect = trackedDialect
    val code = """|def foo(tracked x: Int) = x""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("tracked modifier for a def") {
    implicit val dialect: Dialect = trackedDialect
    val code = """|tracked def foo(x: Int) = x""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("update modifier for a def") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "update def foo() = 1"
    runTestError[Stat](code, "error")
  }

  test("update modifier after an access modifier") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "private update def foo() = 1"
    runTestError[Stat](code, "error")
  }

  test("consume modifier for a def") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "consume def foo() = 1"
    runTestError[Stat](code, "error")
  }

  test("consume modifier for a def parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(consume x: A) = 1"
    runTestError[Stat](code, "error")
  }

  test("consume modifier for a later def parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(a: A, consume x: B) = 1"
    runTestError[Stat](code, "error")
  }

  test("consume modifier for a using parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(using consume x: A) = 1"
    runTestError[Stat](code, "error")
  }

  test("consume modifier for a class parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "class Foo(consume x: A)"
    runTestError[Stat](code, "error")
  }

  test("consume modifier for a val class parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "class Foo(consume val x: A)"
    runTestError[Stat](code, "error")
  }

  test("update and consume as parameter names") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(consume: A, update: B) = 1"
    val tree = Defn.Def(
      Nil,
      tname("foo"),
      Nil,
      List(List(tparam("consume", "A"), tparam("update", "B"))),
      None,
      int(1),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("update and consume as terms") {
    implicit val dialect: Dialect = captureCheckingDialect
    runTestAssert[Stat]("update(consume)")(Term.Apply(tname("update"), List(tname("consume"))))
  }

}
