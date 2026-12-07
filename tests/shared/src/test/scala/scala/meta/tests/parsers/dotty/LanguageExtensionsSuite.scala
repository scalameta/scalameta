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
    runTestAssert[Stat](code)(Defn.Def(List(Mod.Update()), tname("foo"), Nil, List(Nil), None, int(1)))
  }

  test("update modifier after an access modifier") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "private update def foo() = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.Private(anon), Mod.Update()), tname("foo"), Nil, List(Nil), None, int(1)),
    )
  }

  test("consume modifier for a def") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "consume def foo() = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.Consume()), tname("foo"), Nil, List(Nil), None, int(1)),
    )
  }

  test("consume modifier for a def parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(consume x: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("foo"),
      Nil,
      List(List(Term.Param(List(Mod.Consume()), tname("x"), Some(pname("A")), None))),
      None,
      int(1),
    ))
  }

  test("consume modifier for a later def parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(a: A, consume x: B) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("foo"),
      Nil,
      List(List(tparam("a", "A"), Term.Param(List(Mod.Consume()), tname("x"), Some(pname("B")), None))),
      None,
      int(1),
    ))
  }

  test("consume modifier for a using parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "def foo(using consume x: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("foo"),
      Nil,
      List(List(Term.Param(List(Mod.Using(), Mod.Consume()), tname("x"), Some(pname("A")), None))),
      None,
      int(1),
    ))
  }

  test("consume modifier for a class parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "class Foo(consume x: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("Foo"),
      Nil,
      ctorp(Term.Param(List(Mod.Consume()), tname("x"), Some(pname("A")), None)),
      tplNoBody(),
    ))
  }

  test("consume modifier for a val class parameter") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "class Foo(consume val x: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("Foo"),
      Nil,
      ctorp(Term.Param(List(Mod.Consume(), Mod.ValParam()), tname("x"), Some(pname("A")), None)),
      tplNoBody(),
    ))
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

  private def assertScala3Error(code: String)(implicit loc: munit.Location): Unit =
    assert(dialects.Scala3(code).parse[Stat].isInstanceOf[Parsed.Error], code)

  test("update modifier without capture checking")(assertScala3Error("update def foo() = 1"))

  test("consume modifier without capture checking")(assertScala3Error("consume def foo() = 1"))

  test("consume parameter without capture checking")(assertScala3Error("def foo(consume x: A) = 1"))

  test("update and consume as method names in any dialect") {
    implicit val dialect: Dialect = captureCheckingDialect
    val code = "x.update(consume)"
    val tree = Term.Apply(Term.Select(tname("x"), tname("update")), List(tname("consume")))
    runTestAssert[Stat](code)(tree)
    assertEquals(dialects.Scala3(code).parse[Stat].get.structure, tree.structure)
  }

  test("update as an infix operator in any dialect") {
    implicit val dialect: Dialect = captureCheckingDialect
    val tree = Term.ApplyInfix(tname("a"), tname("update"), Nil, List(tname("b")))
    runTestAssert[Stat]("a update b")(tree)
    assertEquals(dialects.Scala3("a update b").parse[Stat].get.structure, tree.structure)
  }

}
