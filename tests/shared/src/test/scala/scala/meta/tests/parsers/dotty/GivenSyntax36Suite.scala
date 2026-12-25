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

}
