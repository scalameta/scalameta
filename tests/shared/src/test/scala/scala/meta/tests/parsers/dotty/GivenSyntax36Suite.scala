package scala.meta.tests.parsers.dotty

import scala.meta.*

class GivenSyntax36Suite extends BaseDottySuite {

  test("named-bounds") {
    val code =
      """|def reduce[A: Monoid as mm](xs: A): A = ???
         |""".stripMargin
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      "reduce",
      List(pparam("A", bounds(cb = List(Type.BoundsAlias("mm", "Monoid"))))),
      List(List(tparam("xs", "A"))),
      Some("A"),
      "???",
    ))
  }

  //
  // class B extends A:
  //   def showMax[X : {Ordering as ordering, Show as show}](x: X, y: X): String =
  test("agregate-bounds") {
    val code = "trait A { def showMax[X: {Ordering, Show}](x: X, y: X): String }"
    val tree = Defn.Trait(
      Nil,
      pname("A"),
      Nil,
      ctor,
      tpl(Decl.Def(
        Nil,
        "showMax",
        List(pparam("X", bounds(cb = List("Ordering", "Show")))),
        List(List(tparam("x", "X"), tparam("y", "X"))),
        "String",
      )),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("agregate-bounds-named") {
    val code =
      "trait A { def showMax[X: {Ordering as ordering, Show as show}](x: X, y: X): String }"
    val tree = Defn.Trait(
      Nil,
      pname("A"),
      Nil,
      ctor,
      tpl(Decl.Def(
        Nil,
        "showMax",
        List(pparam(
          "X",
          bounds(cb = List(Type.BoundsAlias("ordering", "Ordering"), Type.BoundsAlias("show", "Show"))),
        )),
        List(List(tparam("x", "X"), tparam("y", "X"))),
        "String",
      )),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("deferred") {
    runTestAssert[Stat](
      """|trait Sorted:
         |  type Element
         |  given Ord[Element] = compiletime.deferred
         |""".stripMargin,
      assertLayout = Some(
        """|trait Sorted {
           |  type Element
           |  given Ord[Element] = compiletime.deferred
           |}
           |""".stripMargin,
      ),
    )(Defn.Trait(
      Nil,
      pname("Sorted"),
      Nil,
      ctor,
      tpl(
        Decl.Type(Nil, pname("Element"), Nil, noBounds),
        Defn.GivenAlias(Nil, anon, None, papply("Ord", "Element"), tselect("compiletime", "deferred")),
      ),
    ))
  }

  test("poly-function")(
    runTestAssert[Stat](
      """|type Comparer = [X: Ord] => (x: X, y: X) => Boolean
         |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("Comparer"),
      Nil,
      ppolyfunc(
        pparam("X", bounds(cb = List("Ord"))),
      )(pfunc(Type.TypedParam("x", "X", Nil), Type.TypedParam("y", "X", Nil))("Boolean")),
      noBounds,
    )),
  )

  test("poly-function-val") {
    runTestAssert[Stat](
      """|val less: Comparer = [X: Ord as ord] => (x: X, y: X) =>
         |  ord.compare(x, y) < 0
         |""".stripMargin,
      assertLayout =
        Some("val less: Comparer = [X: Ord as ord] => (x: X, y: X) => ord.compare(x, y) < 0"),
    )(Defn.Val(
      Nil,
      List(patvar("less")),
      Some("Comparer"),
      tpolyfunc(
        pparam("X", bounds(cb = List(Type.BoundsAlias("ord", "Ord")))),
      )(tfunc(tparam("x", "X"), tparam("y", "X"))(
        tinfix(tapply(tselect("ord", "compare"), "x", "y"), "<", lit(0)),
      )),
    ))
  }

  val body = tplBody(
    Defn.Def(Nil, "compare", Nil, List(List(tparam("x", "Int"), tparam("y", "Int"))), None, "???"),
  )

  test("given")(
    runTestAssert[Stat](
      """|given Ord[Int] with
         |   def compare(x: Int, y: Int) = ???
         |""".stripMargin,
      assertLayout = Some("given Ord[Int] with { def compare(x: Int, y: Int) = ??? }"),
    )(Defn.Given(Nil, anon, None, tpl(List(init(papply("Ord", "Int"))), body))),
  )

  val bodyBounds = tpl(
    List(init(papply("Ord", papply("List", "A")))),
    List(Defn.Def(
      Nil,
      "compare",
      Nil,
      List(List(tparam("x", papply("List", "A")), tparam("y", papply("List", "A")))),
      None,
      "???",
    )),
  )

  test("given-context")(
    runTestAssert[Stat](
      """|given [A: Ord]: Ord[List[A]] with
         |  def compare(x: List[A], y: List[A]) = ???
         |""".stripMargin,
      assertLayout =
        Some("given [A: Ord]: Ord[List[A]] with { def compare(x: List[A], y: List[A]) = ??? }"),
    )(Defn.Given(Nil, anon, List(pparam("A", bounds(cb = List("Ord")))), Nil, bodyBounds)),
  )

  test("given-context-using") {
    runTestAssert[Stat](
      """|given [A](using Ord[A]): Ord[List[A]] with
         |  def compare(x: List[A], y: List[A]) = ???
         |""".stripMargin,
      assertLayout = Some(
        "given [A](using Ord[A]): Ord[List[A]] with { def compare(x: List[A], y: List[A]) = ??? }",
      ),
    )(Defn.Given(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparamUsing("", papply("Ord", "A")))),
      bodyBounds,
    ))
  }

  test("given-context-using-named") {
    runTestAssert[Stat](
      """|given [A](using ord: Ord[A]): Ord[List[A]] with
         |  def compare(x: List[A], y: List[A]) = ???
         |""".stripMargin,
      assertLayout =
        Some("given [A](using ord: Ord[A]): Ord[List[A]] with { def compare(x: List[A], y: List[A]) = ??? }"),
    )(Defn.Given(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparamUsing("ord", papply("Ord", "A")))),
      bodyBounds,
    ))
  }

  test("given-simple-alias")(runTestAssert[Stat]("given Ord[Int] = IntOrd()")(
    Defn.GivenAlias(Nil, anon, None, papply("Ord", "Int"), tapply("IntOrd")),
  ))

  test("given-alias-context-bound")(
    runTestAssert[Stat]("given [A: Ord]: Ord[List[A]] = ListOrd[A]")(Defn.GivenAlias(
      Nil,
      anon,
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      papply("Ord", papply("List", "A")),
      tapplytype("ListOrd", "A"),
    )),
  )

  test("given-alias-context-param")(
    runTestAssert[Stat]("given [A](using Ord[A]): Ord[List[A]] = ListOrd[A]")(Defn.GivenAlias(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparamUsing("", papply("Ord", "A")))),
      papply("Ord", papply("List", "A")),
      tapplytype("ListOrd", "A"),
    )),
  )

  test("given-by-name")(runTestAssert[Stat]("given [DummySoItsByName]: Context = curCtx")(
    Defn.GivenAlias(Nil, anon, List(pparam("DummySoItsByName")), Nil, "Context", "curCtx"),
  ))

  test("given-named")(
    runTestAssert[Stat](
      """|given intOrd: Ord[Int] with
         |   def compare(x: Int, y: Int) = ???
         |""".stripMargin,
      assertLayout = Some("given intOrd: Ord[Int] with { def compare(x: Int, y: Int) = ??? }"),
    )(Defn.Given(Nil, "intOrd", None, tpl(List(init(papply("Ord", "Int"))), body))),
  )

  test("given-context-named") {
    runTestAssert[Stat](
      """|given listOrd[A: Ord]: Ord[List[A]] with
         |  def compare(x: List[A], y: List[A]) = ???
         |""".stripMargin,
      assertLayout = Some(
        "given listOrd[A: Ord]: Ord[List[A]] with { def compare(x: List[A], y: List[A]) = ??? }",
      ),
    )(Defn.Given(Nil, "listOrd", List(pparam("A", bounds(cb = List("Ord")))), Nil, bodyBounds))
  }

  test("given-context-using") {
    runTestAssert[Stat](
      """|given listOrd[A](using Ord[A]): Ord[List[A]] with
         |  def compare(x: List[A], y: List[A]) = ???
         |""".stripMargin,
      assertLayout =
        Some("given listOrd[A](using Ord[A]): Ord[List[A]] with { def compare(x: List[A], y: List[A]) = ??? }"),
    )(Defn.Given(
      Nil,
      "listOrd",
      List(pparam("A")),
      List(List(tparamUsing("", papply("Ord", "A")))),
      bodyBounds,
    ))
  }

  test("given-context-using-named") {
    runTestAssert[Stat](
      """|given listOrd[A](using ord: Ord[A]): Ord[List[A]] with
         |  def compare(x: List[A], y: List[A]) = ???
         |""".stripMargin,
      assertLayout =
        Some("given listOrd[A](using ord: Ord[A]): Ord[List[A]] with { def compare(x: List[A], y: List[A]) = ??? }"),
    )(Defn.Given(
      Nil,
      "listOrd",
      List(pparam("A")),
      List(List(tparamUsing("ord", papply("Ord", "A")))),
      bodyBounds,
    ))
  }

  test("given-simple-alias-named")(runTestAssert[Stat]("given intOrd: Ord[Int] = IntOrd()")(
    Defn.GivenAlias(Nil, "intOrd", None, papply("Ord", "Int"), tapply("IntOrd")),
  ))

  test("given-alias-context-bound-named")(
    runTestAssert[Stat]("given listOrd[A: Ord]: Ord[List[A]] = ListOrd[A]")(Defn.GivenAlias(
      Nil,
      "listOrd",
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      papply("Ord", papply("List", "A")),
      tapplytype("ListOrd", "A"),
    )),
  )

  test("given-alias-context-param-named")(
    runTestAssert[Stat]("given listOrd[A](using Ord[A]): Ord[List[A]] = ListOrd[A]")(Defn.GivenAlias(
      Nil,
      "listOrd",
      List(pparam("A")),
      List(List(tparamUsing("", papply("Ord", "A")))),
      papply("Ord", papply("List", "A")),
      tapplytype("ListOrd", "A"),
    )),
  )

  test("given-by-name-named")(
    runTestAssert[Stat]("given context[DummySoItsByName]: Context = curCtx")(
      Defn.GivenAlias(Nil, "context", List(pparam("DummySoItsByName")), Nil, "Context", "curCtx"),
    ),
  )

  test("given-abstract-named")(
    runTestAssert[Stat]("given context: Context")(Decl.Given(Nil, "context", None, "Context")),
  )

  // https://docs3.scala-lang.org/sips/sips/typeclasses-syntax.html#7-cleanup-of-given-syntax

  // Simple typeclass
  test("Simple anonymous typeclass, coloneol") {
    val code =
      """|given Ord[Int]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given Ord[Int] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      tpl(List(init(papply("Ord", "Int"))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Simple anonymous typeclass, braces") {
    val code =
      """|given Ord[Int] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given Ord[Int] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      tpl(List(init(papply("Ord", "Int"))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Simple named typeclass, coloneol") {
    val code =
      """|given ord: Ord[Int]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: Ord[Int] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      tpl(List(init(papply("Ord", "Int"))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Simple named typeclass, braces") {
    val code =
      """|given ord: Ord[Int] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: Ord[Int] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      tpl(List(init(papply("Ord", "Int"))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // Parameterized typeclass with context bound
  test("Parameterized anonymous typeclass with context bound, coloneol") {
    val code =
      """|given [A : Ord] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given [A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized anonymous typeclass with context bound, braces") {
    val code =
      """|given [A : Ord] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given [A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with context bound, coloneol") {
    val code =
      """|given ord: [A : Ord] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord[A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with context bound, braces") {
    val code =
      """|given ord: [A : Ord] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord[A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // Parameterized typeclass with context bound
  test("Parameterized anonymous typeclass with context bound, coloneol") {
    val code =
      """|given [A : Ord] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given [A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized anonymous typeclass with context bound, braces") {
    val code =
      """|given [A : Ord] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given [A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with context bound, coloneol") {
    val code =
      """|given ord: [A : Ord] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord[A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with context bound, braces") {
    val code =
      """|given ord: [A : Ord] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord[A: Ord]: Ord[List[A]] with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A", bounds(cb = List("Ord")))),
      Nil,
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // Parameterized typeclass with named context parameter
  test("Parameterized anonymous typeclass with named context parameter, coloneol") {
    val code =
      """|given [A] => (ord: Ord[A]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given [A] => (ord: Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparam("ord", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized anonymous typeclass with named context parameter, braces") {
    val code =
      """|given [A] => (ord: Ord[A]) => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given [A] => (ord: Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparam("ord", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with named context parameter, coloneol") {
    val code =
      """|given ord: [A] => (ord: Ord[A]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: [A] => (ord: Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A")),
      List(List(tparam("ord", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with named context parameter, braces") {
    val code =
      """|given ord: [A] => (ord: Ord[A]) => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: [A] => (ord: Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A")),
      List(List(tparam("ord", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // Parameterized typeclass with anonymous context parameter
  test("Parameterized anonymous typeclass with anonymous context parameter, coloneol") {
    val code =
      """|given [A] => (Ord[A]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given [A] => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized anonymous typeclass with anonymous context parameter, braces") {
    val code =
      """|given [A] => (Ord[A]) => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given [A] => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      List(pparam("A")),
      List(List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with anonymous context parameter, coloneol") {
    val code =
      """|given ord: [A] => (Ord[A]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: [A] => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A")),
      List(List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("Parameterized named typeclass with anonymous context parameter, braces") {
    val code =
      """|given ord: [A] => (Ord[A]) => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: [A] => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      tname("ord"),
      List(pparam("A")),
      List(List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // extra new syntax tests: functions

  test("context a lambda function, coloneol") {
    val code =
      """|given ord: ([A] =>> Ord[A]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: ([A] =>> Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam("", Type.Lambda(List(pparam("A")), papply("Ord", "A"))))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("context a lambda function, braces") {
    val code =
      """|given ord: ([A] =>> Ord[A]) => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: ([A] =>> Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam("", Type.Lambda(List(pparam(Nil, "A")), papply("Ord", "A"))))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("context a poly function, coloneol") {
    val code =
      """|given ord: ([A] => (Ord[A]) => Ord[List[A]]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: ([A] => Ord[A] => Ord[List[A]]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam(
        "",
        ppolyfunc(pparam(Nil, "A"))(pfunc(papply("Ord", "A"))(papply("Ord", papply("List", "A")))),
      ))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("context a poly function, braces") {
    val code =
      """|given ord: ([A] => (Ord[A]) => Ord[List[A]]) => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: ([A] => Ord[A] => Ord[List[A]]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam(
        "",
        ppolyfunc(pparam(Nil, "A"))(pfunc(papply("Ord", "A"))(papply("Ord", papply("List", "A")))),
      ))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("given type a function, coloneol") {
    val code =
      """|given ord: [A] => (Ord[A] => Ord[List[A]]):
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord[A]: (Ord[A] => Ord[List[A]]) with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      List(pparam(Nil, "A")),
      Nil,
      tpl(
        List(init(pfunc(papply("Ord", "A"))(papply("Ord", papply("List", "A"))))),
        List(Defn.Def(Nil, "foo", Nil, None, "???")),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("given type a function, braces") {
    val code =
      """|given ord: [A] => (Ord[A] => Ord[List[A]]) {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord[A]: (Ord[A] => Ord[List[A]]) with { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      List(pparam(Nil, "A")),
      Nil,
      tpl(
        List(init(pfunc(papply("Ord", "A"))(papply("Ord", papply("List", "A"))))),
        List(Defn.Def(Nil, "foo", Nil, None, "???")),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // extra new syntax tests: param clause first

  test("named, param clause first, coloneol") {
    val code =
      """|given ord: (a: A) => Ord[A] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: (a: A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam("a", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("named, param clause first, braces") {
    val code =
      """|given ord: (a: A) => Ord[A] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: (a: A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam("a", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("anonymous, param clause first, coloneol") {
    val code =
      """|given (a: A) => Ord[A] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given (a: A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("a", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("anonymous, param clause first, braces") {
    val code =
      """|given (a: A) => Ord[A] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given (a: A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("a", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  // extra new syntax tests: func arg types

  test("named, func arg types, coloneol") {
    val code =
      """|given ord: (A) => Ord[A] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given ord: (A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam("", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("named, func arg types, braces") {
    val code =
      """|given ord: (A) => Ord[A] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given ord: (A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      "ord",
      Nil,
      List(List(tparam("", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("anonymous, func arg types, coloneol") {
    val code =
      """|given (A) => Ord[A] => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given (A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("anonymous, func arg types, braces") {
    val code =
      """|given (A) => Ord[A] => Ord[List[A]] {
         |  def foo = ???
         |}
         |""".stripMargin
    val layout = "given (A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("breaks after arrow 1") {
    val code =
      """|given (A) =>
         |  Ord[A] =>
         |  Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given (A) => (Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("", "A")), List(tparam("", papply("Ord", "A")))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("breaks after arrow 2") {
    val code =
      """|given (a: A =>
         |  Ord[A]) => Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given (a: A => Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("a", pfunc("A")(papply("Ord", "A"))))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("breaks after arrow 3") {
    val code =
      """|given (a: A =>
         |  Ord[A]) =>
         |  Ord[List[A]]:
         |  def foo = ???
         |""".stripMargin
    val layout = "given (a: A => Ord[A]) => Ord[List[A]] { def foo = ??? }"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("a", pfunc("A")(papply("Ord", "A"))))),
      tpl(List(init(papply("Ord", papply("List", "A")))), List(Defn.Def(Nil, "foo", Nil, None, "???"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("import given is not a given") {
    val code =
      """|object a:
         |  import scala.util.chaining.given
         |  import scala.util.control.{
         |     ControlThrowable, NonFatal}
         |""".stripMargin
    val layout =
      """|object a {
         |  import scala.util.chaining.given
         |  import scala.util.control.{ ControlThrowable, NonFatal }
         |}
         |""".stripMargin
    val tree = Defn.Object(
      Nil,
      "a",
      tpl(
        Import(List(Importer(tselect("scala", "util", "chaining"), List(Importee.GivenAll())))),
        Import(List(Importer(
          tselect("scala", "util", "control"),
          List(Importee.Name(Name("ControlThrowable")), Importee.Name(Name("NonFatal"))),
        ))),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("given decl") {
    val code =
      """|object a:
         |  given TreeMethods: TreeMethods
         |  trait TreeMethods {}
         |""".stripMargin
    val layout =
      """|object a {
         |  given TreeMethods: TreeMethods
         |  trait TreeMethods
         |}
         |""".stripMargin
    val tree = Defn.Object(
      Nil,
      "a",
      tpl(
        Decl.Given(Nil, "TreeMethods", Nil, "TreeMethods"),
        Defn.Trait(Nil, pname("TreeMethods"), Nil, ctor, tplNoBody()),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#4091 given") {
    val code = "given List[Int] => Object {}"
    val layout = "given (List[Int]) => Object {}"
    val tree = Defn.Given(
      Nil,
      anon,
      Nil,
      List(List(tparam("", papply("List", "Int")))),
      tpl(List(init("Object")), Nil),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#4190 given") {
    val code =
      """|def m =
         |  given Random(1)
         |  for _ <- 1 to 10 do
         |    foo("Hello"):
         |      for i <- 0 to 10 yield i
         |""".stripMargin
    val layout =
      """|def m = {
         |  given Random(1)
         |  for (_ <- 1 to 10) foo("Hello") {
         |    for (i <- 0 to 10)
         |    yield i
         |  }
         |}
         |""".stripMargin
    val tree = Defn.Def(
      Nil,
      "m",
      Nil,
      None,
      blk(
        Defn.Given(Nil, anon, Nil, tpl(List(init("Random", List(lit(1)))), tplBody())),
        Term.For(
          Term.EnumeratorsBlock(List(Enumerator.Generator(patwildcard, tinfix(lit(1), "to", lit(10))))),
          tapply(
            tapply("foo", lit("Hello")),
            blk(Term.ForYield(
              Term
                .EnumeratorsBlock(List(Enumerator.Generator(patvar("i"), tinfix(lit(0), "to", lit(10))))),
              tname("i"),
            )),
          ),
        ),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("abstract-given-anonymous") {
    runTestAssert[Stat]("given Ord[Int]")(Decl.GivenAnonymous(Nil, anon, Nil, papply("Ord", "Int")))
    runTestAssert[Stat]("given [T](using ord: Ord[T]): Ord[Set[T]]")(Decl.GivenAnonymous(
      Nil,
      anon,
      List(Member.ParamClauseGroup(List(pparam("T")), List(List(tparamUsing("ord", papply("Ord", "T")))))),
      papply("Ord", papply("Set", "T")),
    ))
    runTestAssert[Stat]("given (using Ord[String]): Ord[Int]")(Decl.GivenAnonymous(
      Nil,
      anon,
      List(Member.ParamClauseGroup(Nil, List(List(tparamUsing("", papply("Ord", "String")))))),
      papply("Ord", "Int"),
    ))
  }

  test("#4532") {
    val code =
      """|given A[Int] & B[Int] = new A[Int] with B[Int] {}
         |""".stripMargin
    val layout = "given (A[Int] & B[Int]) = new A[Int] with B[Int]"
    val tree = Defn.GivenAlias(
      Nil,
      anon,
      Nil,
      pinfix(papply("A", "Int"), "&", papply("B", "Int")),
      Term.NewAnonymous(tpl(List(init(papply("A", "Int")), init(papply("B", "Int"))), tplBody())),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  private def testContextBounds(cbounds: String, layout: String = null)(
      expected: Type*,
  )(implicit loc: munit.Location): Unit = test(s"context bounds, $cbounds") {
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = expected.toList))), Nil, "Int")
    val layoutOpt = Option(layout).map(x => s"def f[A: $x]: Int")
    runTestAssert[Stat](s"def f[A: $cbounds]: Int", layoutOpt)(tree)
  }

  testContextBounds("F[X] as m")(Type.BoundsAlias("m", papply("F", "X")))

  testContextBounds("p.B as m")(Type.BoundsAlias("m", pselect("p", "B")))

  testContextBounds("p.F[X] as m")(Type.BoundsAlias("m", papply(pselect("p", "F"), "X")))

  testContextBounds("P#Q as m")(Type.BoundsAlias("m", Type.Project("P", "Q")))

  testContextBounds("x.type as m")(Type.BoundsAlias("m", Type.Singleton("x")))

  testContextBounds("B & C as m")(Type.BoundsAlias("m", pinfix("B", "&", "C")))

  testContextBounds("B @c as m")(Type.BoundsAlias("m", Type.Annotate("B", List(Mod.Annot(init("c"))))))

  testContextBounds("B with C as m")(Type.BoundsAlias("m", Type.With("B", "C")))

  testContextBounds("([X] =>> F[X]) as m")(
    Type.BoundsAlias("m", Type.Lambda(List(pparam("X")), papply("F", "X"))),
  )

  testContextBounds("(X => B) as m")(Type.BoundsAlias("m", pfunc("X")("B")))

  testContextBounds("F[*, E] as m")(
    Type.BoundsAlias("m", Type.AnonymousLambda(papply("F", Type.AnonymousParam(None), "E"))),
  )

  testContextBounds("F[_, E] as m")(
    Type.BoundsAlias("m", Type.AnonymousLambda(papply("F", Type.AnonymousParam(None), "E"))),
  )

  testContextBounds("X => B as m")(pfunc("X")(pinfix("B", "as", "m")))

  testContextBounds("F[B as C] as m")(Type.BoundsAlias("m", papply("F", pinfix("B", "as", "C"))))

  testContextBounds("F[B as C]")(papply("F", pinfix("B", "as", "C")))

  testContextBounds("F[X] as m: G[X] as n")(
    Type.BoundsAlias("m", papply("F", "X")),
    Type.BoundsAlias("n", papply("G", "X")),
  )

  testContextBounds("{F[X] as m, G as n, p.H as o}")(
    Type.BoundsAlias("m", papply("F", "X")),
    Type.BoundsAlias("n", "G"),
    Type.BoundsAlias("o", pselect("p", "H")),
  )

  testContextBounds("{(X => B) as m, G}")(Type.BoundsAlias("m", pfunc("X")("B")), "G")

  testContextBounds("(B as C) as m", "(B as C) as m")(Type.BoundsAlias("m", pinfix("B", "as", "C")))

  testContextBounds("(B as C) or D", "(B as C) or D")(pinfix(pinfix("B", "as", "C"), "or", "D"))

  testContextBounds("(B as C) => D", "(B as C) => D")(pfunc(pinfix("B", "as", "C"))("D"))

  testContextBounds("(B as C, D) => E")(pfunc(pinfix("B", "as", "C"), "D")("E"))

  testContextBounds("D or (B as C)")(pinfix("D", "or", pinfix("B", "as", "C")))

  testContextBounds("((B as C) => D) as m", "((B as C) => D) as m")(
    Type.BoundsAlias("m", pfunc(pinfix("B", "as", "C"))("D")),
  )

  testContextBounds("(F[*, E] as C)", "(F[*, E] as C)")(
    Type.AnonymousLambda(pinfix(papply("F", Type.AnonymousParam(None), "E"), "as", "C")),
  )

  testContextBounds("B `as` C", "(B as C)")(pinfix("B", "as", "C"))

  test("context bound of a capturing function type, with an operator named `as`") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val bound = pcap(purefunc(pinfix("B", "as", "C"))("D"), "x")
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = List(bound)))), Nil, "Int")
    runTestAssert[Stat]("def f[A: (B as C) ->{x} D]: Int", "def f[A: (B as C) ->{x} D]: Int")(tree)
  }

  test("context bound of a match type, with an operator named `as`") {
    val code =
      """|def f[A: (B as C) match {
         |  case D => E
         |}]: Int
         |""".stripMargin
    val layout =
      """|def f[A: (B as C) match {
         |  case D => E
         |}]: Int
         |""".stripMargin
    val cases = Type.CasesBlock(List(TypeCase("D", "E")))
    val bound = Type.Match(pinfix("B", "as", "C"), cases)
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = List(bound)))), Nil, "Int")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("upper bound of an infix type, with an operator named `as`") {
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(hi = pinfix("B", "as", "C")))), Nil, "Int")
    runTestAssert[Stat]("def f[A <: B as C]: Int")(tree)
  }

  test("named context bound of an applied type, `as` on the next line") {
    val code =
      """|def f[
         |  A: F[X]
         |  as m
         |]: Int
         |""".stripMargin
    val bound = Type.BoundsAlias("m", papply("F", "X"))
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = List(bound)))), Nil, "Int")
    runTestAssert[Stat](code, "def f[A: F[X] as m]: Int")(tree)
  }

  test("context bound of an infix type, with an operator named `as`, scala35") {
    implicit val dialect: Dialect = dialects.Scala35
    val bound = pinfix(papply("F", "X"), "as", "C")
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = List(bound)))), Nil, "Int")
    runTestAssert[Stat]("def f[A: F[X] as C]: Int")(tree)
  }

  test("named context bound of a refined type") {
    val code =
      """|def f[A: B {
         |  type T = Int
         |} as m]: Int
         |""".stripMargin
    val refined = Type.Refine(
      Some(pname("B")),
      Stat.Block(List(Defn.Type(Nil, pname("T"), Nil, pname("Int"), noBounds))),
    )
    val bound = Type.BoundsAlias("m", refined)
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = List(bound)))), Nil, "Int")
    runTestAssert[Stat](code)(tree)
  }

  test("context bound of an infix type in parens, with an operator named `as`") {
    val tree = Decl
      .Def(Nil, "f", List(pparam("A", bounds(cb = List(pinfix("B", "as", "C"))))), Nil, "Int")
    runTestAssert[Stat]("def f[A: (B as C)]: Int", "def f[A: (B as C)]: Int")(tree)
  }

  test("context bound of an infix type in parens, with an operator named `as`, applied type") {
    val bound = pinfix(papply("F", "X"), "as", "C")
    val tree = Decl.Def(Nil, "f", List(pparam("A", bounds(cb = List(bound)))), Nil, "Int")
    runTestAssert[Stat]("def f[A: (F[X] as C)]: Int", "def f[A: (F[X] as C)]: Int")(tree)
  }

  test("abstract type with a named context bound of an applied type")(
    runTestAssert[Stat]("type T: F[X] as m")(
      Decl.Type(Nil, pname("T"), Nil, bounds(cb = List(Type.BoundsAlias("m", papply("F", "X"))))),
    ),
  )

  test("given with a named context bound of an applied type")(
    runTestAssert[Stat]("given [A: F[X] as m] => G[A] = x", "given [A: F[X] as m]: G[A] = x")(
      Defn.GivenAlias(
        Nil,
        anon,
        List(Member.ParamClauseGroup(
          List(pparam("A", bounds(cb = List(Type.BoundsAlias("m", papply("F", "X")))))),
          Nil,
        )),
        papply("G", "A"),
        "x",
      ),
    ),
  )

  private def alias(name: Name, tpe: Type, conds: Type*) = {
    val pcgs =
      if (conds.isEmpty) Nil
      else List(Member.ParamClauseGroup(Nil, conds.toList.map(x => tpc(tparam("", x)))))
    Defn.GivenAlias(Nil, name, pcgs, tpe, lit(1))
  }

  test("given a type with a wildcard") {
    val code = "given A[?] = 1"
    val layout = "given A[?] = 1"
    runTestAssert[Stat](code, layout)(alias(anon, papply("A", pwildcard)))
  }

  test("given a type with a bounded wildcard") {
    val code = "given A[? >: B <: C] = 1"
    val layout = "given A[? >: B <: C] = 1"
    runTestAssert[Stat](code, layout)(alias(anon, papply("A", pwildcard(bounds("B", "C")))))
  }

  test("given a type with a nested wildcard") {
    val code = "given A[B[? <: C], D] = 1"
    val layout = "given A[B[? <: C], D] = 1"
    runTestAssert[Stat](code, layout)(
      alias(anon, papply("A", papply("B", pwildcard(hiBound("C"))), "D")),
    )
  }

  test("given a type with an underscore") {
    val code = "given A[_] = 1"
    val layout = "given A[_] = 1"
    runTestAssert[Stat](code, layout)(alias(anon, papply("A", pwildcard)))
  }

  test("given a type with a star") {
    val code = "given A[*] = 1"
    val layout = "given (A[*]) = 1"
    runTestAssert[Stat](code, layout)(
      alias(anon, Type.AnonymousLambda(papply("A", Type.AnonymousParam(None)))),
    )
  }

  test("given an infix type that starts with a tuple, with a star") {
    val code = "given (A, *) ~> F = 1"
    val layout = "given ((A, *) ~> F) = 1"
    val tuple = Type.Tuple(List(pname("A"), Type.AnonymousParam(None)))
    val tree = alias(anon, Type.AnonymousLambda(pinfix(tuple, "~>", "F")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("given an infix type with a wildcard") {
    val code = "given A[?] & B = 1"
    val layout = "given (A[?] & B) = 1"
    runTestAssert[Stat](code, layout)(alias(anon, pinfix(papply("A", pwildcard), "&", "B")))
  }

  test("given with a condition, a type with a wildcard") {
    val code = "given A[?] => B = 1"
    val layout = "given (A[?]) => B = 1"
    runTestAssert[Stat](code, layout)(alias(anon, "B", papply("A", pwildcard)))
  }

  test("given a type with a wildcard, body in braces") {
    val code = "given A[?] { def f = 1 }"
    val layout = "given A[?] { def f = 1 }"
    val parent = papply("A", pwildcard)
    val body = Defn.Def(Nil, "f", Nil, None, lit(1))
    runTestAssert[Stat](code, layout)(Defn.Given(Nil, anon, Nil, tpl(List(init(parent)), List(body))))
  }

  test("given a type projection") {
    val code = "given A[B]#C = 1"
    runTestAssert[Stat](code)(alias(anon, Type.Project(papply("A", "B"), "C")))
  }

  test("given an annotated type") {
    val code = "given A[B] @a = 1"
    runTestAssert[Stat](code)(alias(anon, Type.Annotate(papply("A", "B"), List(Mod.Annot(init("a"))))))
  }

  test("given a type with two argument clauses") {
    val code = "given A[B][C] = 1"
    runTestAssert[Stat](code)(alias(anon, papply(papply("A", "B"), "C")))
  }

  test("given an infix type, a qualified type as an argument") {
    val code = "given A[b.C] & D = 1"
    val layout = "given (A[b.C] & D) = 1"
    runTestAssert[Stat](code, layout)(alias(anon, pinfix(papply("A", pselect("b", "C")), "&", "D")))
  }

  test("given with a condition, a qualified type as an argument") {
    val code = "given A[b.C] => D = 1"
    val layout = "given (A[b.C]) => D = 1"
    runTestAssert[Stat](code, layout)(alias(anon, "D", papply("A", pselect("b", "C"))))
  }

  test("given with a condition, a type projection") {
    val code = "given A[B]#C => D = 1"
    val layout = "given (A[B]#C) => D = 1"
    runTestAssert[Stat](code, layout)(alias(anon, "D", Type.Project(papply("A", "B"), "C")))
  }

  test("given an infix type, first operand in parens") {
    val code = "given (A) & B = 1"
    val layout = "given (A & B) = 1"
    runTestAssert[Stat](code, layout)(alias(anon, pinfix("A", "&", "B")))
  }

  test("named given an infix type, first operand in parens") {
    val code = "given n: (A => B) & C = 1"
    val layout = "given n: ((A => B) & C) = 1"
    runTestAssert[Stat](code, layout)(alias("n", pinfix(pfunc("A")("B"), "&", "C")))
  }

  test("given with a type parameter, an infix type, first operand in parens") {
    val code = "given [X] => (A, X) & B = 1"
    val layout = "given [X]: ((A, X) & B) = 1"
    val pcgs = List(Member.ParamClauseGroup(List(pparam("X")), Nil))
    val tpe = pinfix(Type.Tuple(List("A", "X")), "&", "B")
    runTestAssert[Stat](code, layout)(Defn.GivenAlias(Nil, anon, pcgs, tpe, lit(1)))
  }

  test("given with a condition, an infix type, first operand in parens") {
    val code = "given (A => B) & C => D = 1"
    val layout = "given ((A => B) & C) => D = 1"
    runTestAssert[Stat](code, layout)(alias(anon, "D", pinfix(pfunc("A")("B"), "&", "C")))
  }

  test("given with two conditions, the second an infix type, first operand in parens") {
    val code = "given A => (B) & C => D = 1"
    val layout = "given (A) => (B & C) => D = 1"
    runTestAssert[Stat](code, layout)(alias(anon, "D", "A", pinfix("B", "&", "C")))
  }

  test("named given a type projection in parens") {
    val code = "given n: (A & B)#C = 1"
    runTestAssert[Stat](code)(alias("n", Type.Project(pinfix("A", "&", "B"), "C")))
  }

  test("named given an annotated type in parens") {
    val code = "given n: (A & B) @a = 1"
    runTestAssert[Stat](code)(
      alias("n", Type.Annotate(pinfix("A", "&", "B"), List(Mod.Annot(init("a"))))),
    )
  }

  test("named given a type lambda in parens with an argument") {
    val code = "given n: ([X] =>> A[X])[B] = 1"
    runTestAssert[Stat](code)(
      alias("n", papply(Type.Lambda(List(pparam("X")), papply("A", "X")), "B")),
    )
  }

  test("named given an infix type, first operand in parens, body in braces") {
    val code = "given n: (A => B) & C { def f = 1 }"
    val layout = "given n: ((A => B) & C) { def f = 1 }"
    val parent = pinfix(pfunc("A")("B"), "&", "C")
    val body = Defn.Def(Nil, "f", Nil, None, lit(1))
    runTestAssert[Stat](code, layout)(Defn.Given(Nil, "n", Nil, tpl(List(init(parent)), List(body))))
  }

  test("named given a type in parens") {
    val code = "given n: (A & B) = 1"
    runTestAssert[Stat](code, code)(alias("n", pinfix("A", "&", "B")))
  }

  test("named given a tuple") {
    val code = "given n: (A, B) = 1"
    runTestAssert[Stat](code, code)(alias("n", Type.Tuple(List("A", "B"))))
  }

  test("given with a by-name condition") {
    val code = "given (=> A) => B = 1"
    runTestAssert[Stat](code, code)(alias(anon, "B", Type.ByName("A")))
  }

  test("named given with two conditions in one clause") {
    val code = "given n: (A, B) => C = 1"
    val clause = tpc(tparam("", "A"), tparam("", "B"))
    val tree = Defn
      .GivenAlias(Nil, "n", List(Member.ParamClauseGroup(Nil, List(clause))), "C", lit(1))
    runTestAssert[Stat](code, code)(tree)
  }

  test("given a type with an underscore as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "given A[_] = 1"
    val layout = "given (A[_]) = 1"
    runTestAssert[Stat](code, layout)(
      alias(anon, Type.AnonymousLambda(papply("A", Type.AnonymousParam(None)))),
    )
  }

  test("given with an empty condition, an infix type") {
    val code = "given () => A & B = 1"
    val layout = "given () => (A & B) = 1"
    val pcgs = List(Member.ParamClauseGroup(Nil, List(noTpc)))
    val tpe = pinfix("A", "&", "B")
    runTestAssert[Stat](code, layout)(Defn.GivenAlias(Nil, anon, pcgs, tpe, lit(1)))
  }

  test("given an infix type, first operand a type of this") {
    val code = "given this.T & B = 1"
    val layout = "given (this.T & B) = 1"
    runTestAssert[Stat](code, layout)(alias(anon, pinfix(pselect(Term.This(anon), "T"), "&", "B")))
  }

  test("given with a condition, a refinement") {
    val code = "given { type X = A } => B = 1"
    val layout =
      """|given ({
         |  type X = A
         |}) => B = 1
         |""".stripMargin
    val refinement = Type.Refine(None, List(Defn.Type(Nil, pname("X"), Nil, pname("A"), noBounds)))
    runTestAssert[Stat](code, layout)(alias(anon, "B", refinement))
  }

  test("given with a type parameter and a colon, a type with a star") {
    val code = "given n[X]: A[*] = 1"
    val pcgs = List(Member.ParamClauseGroup(List(pparam("X")), Nil))
    val tpe = Type.AnonymousLambda(papply("A", Type.AnonymousParam(None)))
    runTestAssert[Stat](code, "given n[X]: (A[*]) = 1")(Defn.GivenAlias(Nil, "n", pcgs, tpe, lit(1)))
  }

  test("given a type with a nested underscore") {
    val code = "given A[B[_]] = 1"
    val layout = "given A[B[_]] = 1"
    runTestAssert[Stat](code, layout)(
      alias(anon, papply("A", Type.AnonymousLambda(papply("B", Type.AnonymousParam(None))))),
    )
  }

  test("named given an infix type, first operand a named tuple") {
    val code = "given n: (a: A, b: B) & C = 1"
    val layout = "given n: ((a: A, b: B) & C) = 1"
    val tuple = Type.Tuple(List(Type.TypedParam("a", "A"), Type.TypedParam("b", "B")))
    runTestAssert[Stat](code, layout)(alias("n", pinfix(tuple, "&", "C")))
  }

  test("given an infix type, first operand in parens, indented body") {
    val code =
      """|given (A) & B:
         |  def f = 1
         |""".stripMargin
    val layout = "given (A & B) { def f = 1 }"
    val parent = pinfix("A", "&", "B")
    val body = Defn.Def(Nil, "f", Nil, None, lit(1))
    runTestAssert[Stat](code, layout)(Defn.Given(Nil, anon, Nil, tpl(List(init(parent)), List(body))))
  }

  test("named given a type in parens with an argument, body in braces") {
    val code = "given n: (A)(1) { def f = 1 }"
    val layout = "given n: A(1) with { def f = 1 }"
    val body = Defn.Def(Nil, "f", Nil, None, lit(1))
    val tree = Defn.Given(Nil, "n", Nil, tpl(List(init("A", List(lit(1)))), List(body)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("given with a type parameter, a using clause and a colon, a tuple") {
    val code = "given n[X](using A): (B, C) = 1"
    val pcgs = List(Member.ParamClauseGroup(List(pparam("X")), List(List(tparamUsing("", "A")))))
    val tree = Defn.GivenAlias(Nil, "n", pcgs, Type.Tuple(List("B", "C")), lit(1))
    runTestAssert[Stat](code, code)(tree)
  }

  test("given a named tuple, first name `using`") {
    val code = "given (using: A, b: B) = 1"
    val tpe = Type.Tuple(List(Type.TypedParam("using", "A"), Type.TypedParam("b", "B")))
    runTestAssert[Stat](code, code)(alias(anon, tpe))
  }

  test("given an infix type, first operand a refinement") {
    val code = "given { type X = A } & B = 1"
    val layout =
      """|given ({
         |  type X = A
         |} & B) = 1
         |""".stripMargin
    val refinement = Type.Refine(None, List(Defn.Type(Nil, pname("X"), Nil, pname("A"), noBounds)))
    runTestAssert[Stat](code, layout)(alias(anon, pinfix(refinement, "&", "B")))
  }

  test("given with a condition, a type projection of a tuple") {
    val code = "given (A, B)#C => D = 1"
    val layout = "given ((A, B)#C) => D = 1"
    runTestAssert[Stat](code, layout)(alias(anon, "D", Type.Project(Type.Tuple(List("A", "B")), "C")))
  }

  test("given an infix type, first operand in parens, named as a modifier") {
    val code = "given (inline) & B = 1"
    val layout = "given (inline & B) = 1"
    runTestAssert[Stat](code, layout)(alias(anon, pinfix("inline", "&", "B")))
  }

  test("given a parent, a placeholder function in its argument") {
    val code = "given C((_: Int) + 1) with {}"
    val layout = "given C((_: Int) + 1)"
    val arg = Term.AnonymousFunction(tinfix(Term.Ascribe(Term.Placeholder(), "Int"), "+", lit(1)))
    runTestAssert[Stat](code, layout)(Defn.Given(Nil, anon, Nil, tpl(List(init("C", List(arg))), Nil)))
  }

  test("given a parent, a call as its using argument") {
    val code = "given C(using f(a)) with {}"
    val layout = "given C(using f(a))"
    val args = Term.ArgClause(List(tapply("f", "a")), Some(Mod.Using()))
    runTestAssert[Stat](code, layout)(Defn.Given(Nil, anon, Nil, tpl(List(init("C", args)), Nil)))
  }

  test("given a parent, a name as its using argument, indented body") {
    val code =
      """|given C(using a):
         |  def f = 1
         |""".stripMargin
    val layout = "given C(using a) with { def f = 1 }"
    val args = Term.ArgClause(List("a"), Some(Mod.Using()))
    val body = Defn.Def(Nil, "f", Nil, None, lit(1))
    val tree = Defn.Given(Nil, anon, Nil, tpl(List(init("C", args)), List(body)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("abstract given a type in parens, a tuple on the next line") {
    val code =
      """|{
         |  given n: (A)
         |  (a, b)
         |}
         |""".stripMargin
    val layout =
      """|{
         |  given n: A
         |  (a, b)
         |}
         |""".stripMargin
    val decl = Decl.Given(Nil, "n", Nil, "A")
    runTestAssert[Stat](code, layout)(blk(decl, Term.Tuple(List("a", "b"))))
  }

}
