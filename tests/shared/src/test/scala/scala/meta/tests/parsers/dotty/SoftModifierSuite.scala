package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.internal.parsers.SoftKeywords

class SoftModifierSuite extends BaseDottySuite {

  test("opaque in the modifier entry point, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "opaque"
    runTestAssert[Mod](code)(Mod.Opaque())
  }

  test("into in the modifier entry point, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "into"
    runTestAssert[Mod](code)(Mod.Into())
  }

  test("tracked in the modifier entry point, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "tracked"
    runTestAssert[Mod](code)(Mod.Tracked())
  }

  test("using in the modifier entry point") {
    val code = "using"
    runTestAssert[Mod](code)(Mod.Using())
  }

  private val soft = new SoftKeywords(dialects.Scala3Future)

  private val softMods = List[Mod.Soft](
    Mod.Open(),
    Mod.Infix(),
    Mod.Inline(),
    Mod.Opaque(),
    Mod.Transparent(),
    Mod.Erased(),
    Mod.Tracked(),
    Mod.Into(),
    Mod.Using(),
  )

  softMods.foreach(softMod =>
    test(s"Mod.Soft.kw: `${softMod.kw}`") {
      val expectedkw = softMod.productPrefix.stripPrefix("Mod.").toLowerCase
      assertEquals(softMod.kw, expectedkw)
      val parsedMod = soft.asKwMod(expectedkw)
      assertNotEquals(parsedMod, null)
      assertEquals(parsedMod.name, expectedkw)
      assertEquals(parsedMod.mod().productPrefix, softMod.productPrefix)
    },
  )

  test("tracked modifier for val param of class") {
    implicit val dialect: Dialect = dialects.Scala3Future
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
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|class Vec(tracked size: Int)""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("tracked modifier for a def parameter") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|def foo(tracked x: Int) = x""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("tracked modifier for a def") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|tracked def foo(x: Int) = x""".stripMargin
    val tree = Defn
      .Def(List(Mod.Tracked()), tname("foo"), Nil, List(List(tparam("x", "Int"))), None, tname("x"))
    runTestAssert[Stat](code)(tree)
  }

}
