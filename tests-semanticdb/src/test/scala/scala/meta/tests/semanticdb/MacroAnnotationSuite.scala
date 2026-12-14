package scala.meta.tests.semanticdb

// NOTE(olafur): when this test suite is merged with TargetedSuite you get the following warning:
//   package ap  @org.scalameta.data.data class A(a: In... *** FAILED ***
//   <input>:3:2: error macro implementation not found: macroTransform
//   (the most common reason for that is that you cannot use macro implementations in the same compilation run that defines them)
//   @org.scalameta.data.data
//    ^ (SemanticdbSuite.scala:70)
// I am unable to reproduce the error when running this test individually with `-- -z "package ap"`
// or by moving the test to a separate suite.
class MacroAnnotationSuite extends SemanticdbSuite {

  occurrences(
    "#1789: class and companion",
    """|package a
       |@example.MacroAnnotation
       |class A
       |object A
       |""".stripMargin,
    """|[0:8..0:9): a <= a/
       |[1:1..1:8): example => example/
       |[1:9..1:24): MacroAnnotation => example/MacroAnnotation#
       |[2:6..2:7): A <= a/A#
       |[2:7..2:7):  <= a/A#`<init>`().
       |[3:7..3:8): A <= a/A.
       |""".stripMargin,
  )

  occurrences(
    "#1789: imported annotation with empty arguments",
    """|package b
       |import example.MacroAnnotation
       |@MacroAnnotation() class B[T](x: T)
       |object B
       |""".stripMargin,
    """|[0:8..0:9): b <= b/
       |[1:7..1:14): example => example/
       |[1:15..1:30): MacroAnnotation => example/MacroAnnotation#
       |[1:15..1:30): MacroAnnotation => example/MacroAnnotation.
       |[2:1..2:16): MacroAnnotation => example/MacroAnnotation#
       |[2:25..2:26): B <= b/B#
       |[2:27..2:28): T <= b/B#[T]
       |[2:29..2:29):  <= b/B#`<init>`().
       |[2:30..2:31): x <= b/B#`<init>`().(x)
       |[2:30..2:31): x <= b/B#x.
       |[2:33..2:34): T => b/B#[T]
       |[3:7..3:8): B <= b/B.
       |""".stripMargin,
  )

  occurrences(
    "#1789: @data class",
    """|package c
       |@org.scalameta.data.data
       |class C(a: Int)
       |""".stripMargin,
    """|[0:8..0:9): c <= c/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): C <= c/C#
       |[2:7..2:7):  <= c/C#`<init>`().
       |[2:8..2:9): a <= c/C#`<init>`().(a)
       |[2:8..2:9): a <= c/C#a.
       |[2:11..2:14): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "#1789: after another annotation",
    """|package d
       |@deprecated @example.MacroAnnotation class D
       |object D
       |""".stripMargin,
    """|[0:8..0:9): d <= d/
       |[1:1..1:11): deprecated => scala/deprecated#
       |[1:11..1:11):  => scala/deprecated#`<init>`().
       |[1:13..1:20): example => example/
       |[1:21..1:36): MacroAnnotation => example/MacroAnnotation#
       |[1:43..1:44): D <= d/D#
       |[1:44..1:44):  <= d/D#`<init>`().
       |[2:7..2:8): D <= d/D.
       |""".stripMargin,
  )

  occurrences(
    "#1789: an annotation that is not a macro",
    """|package e
       |@deprecated class E
       |object E
       |""".stripMargin,
    """|[0:8..0:9): e <= e/
       |[1:1..1:11): deprecated => scala/deprecated#
       |[1:11..1:11):  => scala/deprecated#`<init>`().
       |[1:18..1:19): E <= e/E#
       |[1:19..1:19):  <= e/E#`<init>`().
       |[2:7..2:8): E <= e/E.
       |""".stripMargin,
  )

  occurrences(
    "#1789: member class and companion",
    """|package f
       |object F {
       |  @example.MacroAnnotation class G
       |  object G
       |  val g = new G().classNumber + G.objectNumber
       |}
       |""".stripMargin,
    """|[0:8..0:9): f <= f/
       |[1:7..1:8): F <= f/F.
       |[2:3..2:10): example => example/
       |[2:11..2:26): MacroAnnotation => example/MacroAnnotation#
       |[2:33..2:34): G <= f/F.G#
       |[2:34..2:34):  <= f/F.G#`<init>`().
       |[3:9..3:10): G <= f/F.G.
       |[4:6..4:7): g <= f/F.g.
       |[4:14..4:15): G => f/F.G#
       |[4:15..4:15):  => f/F.G#`<init>`().
       |[4:18..4:29): classNumber => f/F.G#classNumber().
       |[4:30..4:31): + => scala/Int#`+`(+4).
       |[4:32..4:33): G => f/F.G.
       |[4:34..4:46): objectNumber => f/F.G.objectNumber().
       |""".stripMargin,
  )

  occurrences(
    "#1789: @root trait",
    """|package s
       |@org.scalameta.adt.root trait R
       |""".stripMargin,
    """|[0:8..0:9): s <= s/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:18): adt => org/scalameta/adt/
       |[1:19..1:23): root => org/scalameta/adt/root#
       |[1:30..1:31): R <= s/R#
       |""".stripMargin,
  )

  occurrences(
    "#1815: class and companion",
    """|package a
       |@example.MacroAnnotation
       |class A
       |object A
       |""".stripMargin,
    """|[0:8..0:9): a <= a/
       |[1:1..1:8): example => example/
       |[1:9..1:24): MacroAnnotation => example/MacroAnnotation#
       |[2:6..2:7): A <= a/A#
       |[2:7..2:7):  <= a/A#`<init>`().
       |[3:7..3:8): A <= a/A.
       |""".stripMargin,
  )

  occurrences(
    "#1815: _root_ prefix",
    """|package b
       |@_root_.example.MacroAnnotation class B
       |object B
       |""".stripMargin,
    """|[0:8..0:9): b <= b/
       |[1:1..1:7): _root_ => _root_/
       |[1:8..1:15): example => example/
       |[1:16..1:31): MacroAnnotation => example/MacroAnnotation#
       |[1:38..1:39): B <= b/B#
       |[1:39..1:39):  <= b/B#`<init>`().
       |[2:7..2:8): B <= b/B.
       |""".stripMargin,
  )

  occurrences(
    "#1815: quasiquote with a type argument",
    """|package scala.meta
       |package c
       |object C {
       |  @scala.meta.internal.trees.quasiquote[Stat]("q")
       |  implicit class XtensionQuasiquoteC(ctx: StringContext)
       |}
       |""".stripMargin,
    """|[0:8..0:13): scala => scala/
       |[0:14..0:18): meta => scala/meta/
       |[1:8..1:9): c <= scala/meta/c/
       |[2:7..2:8): C <= scala/meta/c/C.
       |[3:3..3:8): scala => scala/
       |[3:9..3:13): meta => scala/meta/
       |[3:14..3:22): internal => scala/meta/internal/
       |[3:23..3:28): trees => scala/meta/internal/trees/
       |[3:29..3:39): quasiquote => scala/meta/internal/trees/quasiquote#
       |[3:40..3:44): Stat => scala/meta/Stat#
       |[4:17..4:36): XtensionQuasiquoteC <= scala/meta/c/C.XtensionQuasiquoteC#
       |[4:36..4:36):  <= scala/meta/c/C.XtensionQuasiquoteC#`<init>`().
       |[4:37..4:40): ctx <= scala/meta/c/C.XtensionQuasiquoteC#`<init>`().(ctx)
       |[4:37..4:40): ctx <= scala/meta/c/C.XtensionQuasiquoteC#ctx.
       |[4:42..4:55): StringContext => scala/StringContext#
       |""".stripMargin,
  )

  occurrences(
    "#1815: before another annotation",
    """|package d
       |@example.MacroAnnotation() @deprecated class D
       |object D
       |""".stripMargin,
    """|[0:8..0:9): d <= d/
       |[1:1..1:8): example => example/
       |[1:9..1:24): MacroAnnotation => example/MacroAnnotation#
       |[1:28..1:38): deprecated => scala/deprecated#
       |[1:38..1:38):  => scala/deprecated#`<init>`().
       |[1:45..1:46): D <= d/D#
       |[1:46..1:46):  <= d/D#`<init>`().
       |[2:7..2:8): D <= d/D.
       |""".stripMargin,
  )

  occurrences(
    "#1815: imported annotation",
    """|package e
       |import example.MacroAnnotation
       |@MacroAnnotation class E
       |object E
       |""".stripMargin,
    """|[0:8..0:9): e <= e/
       |[1:7..1:14): example => example/
       |[1:15..1:30): MacroAnnotation => example/MacroAnnotation#
       |[1:15..1:30): MacroAnnotation => example/MacroAnnotation.
       |[2:1..2:16): MacroAnnotation => example/MacroAnnotation#
       |[2:23..2:24): E <= e/E#
       |[2:24..2:24):  <= e/E#`<init>`().
       |[3:7..3:8): E <= e/E.
       |""".stripMargin,
  )

  occurrences(
    "#1815: @data from an enclosing package",
    """|package org.scalameta
       |package f
       |@data.data class F(a: Int)
       |""".stripMargin,
    """|[0:8..0:11): org => org/
       |[0:12..0:21): scalameta => org/scalameta/
       |[1:8..1:9): f <= org/scalameta/f/
       |[2:1..2:5): data => org/scalameta/data/
       |[2:6..2:10): data => org/scalameta/data/data#
       |[2:17..2:18): F <= org/scalameta/f/F#
       |[2:18..2:18):  <= org/scalameta/f/F#`<init>`().
       |[2:19..2:20): a <= org/scalameta/f/F#`<init>`().(a)
       |[2:19..2:20): a <= org/scalameta/f/F#a.
       |[2:22..2:25): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "#1815: @data from an imported package",
    """|package g
       |import org.scalameta.data
       |@data.data class G(a: Int)
       |""".stripMargin,
    """|[0:8..0:9): g <= g/
       |[1:7..1:10): org => org/
       |[1:11..1:20): scalameta => org/scalameta/
       |[1:21..1:25): data => org/scalameta/data/
       |[2:1..2:5): data => org/scalameta/data/
       |[2:6..2:10): data => org/scalameta/data/data#
       |[2:17..2:18): G <= g/G#
       |[2:18..2:18):  <= g/G#`<init>`().
       |[2:19..2:20): a <= g/G#`<init>`().(a)
       |[2:19..2:20): a <= g/G#a.
       |[2:22..2:25): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix shadowed by an object",
    """|package h
       |object example
       |@example.MacroAnnotation class H
       |object H
       |""".stripMargin,
    """|[0:8..0:9): h <= h/
       |[1:7..1:14): example <= h/example.
       |[2:1..2:8): example => example/
       |[2:9..2:24): MacroAnnotation => example/MacroAnnotation#
       |[2:31..2:32): H <= h/H#
       |[2:32..2:32):  <= h/H#`<init>`().
       |[3:7..3:8): H <= h/H.
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix shadowed by a member object",
    """|package i
       |object I {
       |  object example
       |  @example.MacroAnnotation class J
       |  object J
       |}
       |""".stripMargin,
    """|[0:8..0:9): i <= i/
       |[1:7..1:8): I <= i/I.
       |[2:9..2:16): example <= i/I.example.
       |[3:3..3:10): example => example/
       |[3:11..3:26): MacroAnnotation => example/MacroAnnotation#
       |[3:33..3:34): J <= i/I.J#
       |[3:34..3:34):  <= i/I.J#`<init>`().
       |[4:9..4:10): J <= i/I.J.
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix shadowed by a wildcard import",
    """|package j
       |object Ex {
       |  object example
       |}
       |import Ex._
       |@example.MacroAnnotation class J
       |object J
       |""".stripMargin,
    """|[0:8..0:9): j <= j/
       |[1:7..1:9): Ex <= j/Ex.
       |[2:9..2:16): example <= j/Ex.example.
       |[4:7..4:9): Ex => j/Ex.
       |[5:1..5:8): example => example/
       |[5:9..5:24): MacroAnnotation => example/MacroAnnotation#
       |[5:31..5:32): J <= j/J#
       |[5:32..5:32):  <= j/J#`<init>`().
       |[6:7..6:8): J <= j/J.
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix shadowed by an import",
    """|package k
       |object Ex {
       |  object example
       |}
       |import Ex.example
       |@example.MacroAnnotation class K
       |object K
       |""".stripMargin,
    """|[0:8..0:9): k <= k/
       |[1:7..1:9): Ex <= k/Ex.
       |[2:9..2:16): example <= k/Ex.example.
       |[4:7..4:9): Ex => k/Ex.
       |[4:10..4:17): example => k/Ex.example.
       |[5:1..5:8): example => example/
       |[5:9..5:24): MacroAnnotation => example/MacroAnnotation#
       |[5:31..5:32): K <= k/K#
       |[5:32..5:32):  <= k/K#`<init>`().
       |[6:7..6:8): K <= k/K.
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix shadowed by an object with a class of that name",
    """|package t
       |object example { class MacroAnnotation extends scala.annotation.StaticAnnotation }
       |@example.MacroAnnotation class T
       |object T
       |object W { new T().classNumber }
       |""".stripMargin,
    """|[0:8..0:9): t <= t/
       |[1:7..1:14): example <= t/example.
       |[1:23..1:38): MacroAnnotation <= t/example.MacroAnnotation#
       |[1:39..1:39):  <= t/example.MacroAnnotation#`<init>`().
       |[1:47..1:52): scala => scala/
       |[1:53..1:63): annotation => scala/annotation/
       |[1:64..1:80): StaticAnnotation => scala/annotation/StaticAnnotation#
       |[1:80..1:80):  => scala/annotation/Annotation#`<init>`().
       |[2:1..2:8): example => example/
       |[2:9..2:24): MacroAnnotation => example/MacroAnnotation#
       |[2:31..2:32): T <= t/T#
       |[2:32..2:32):  <= t/T#`<init>`().
       |[3:7..3:8): T <= t/T.
       |[4:7..4:8): W <= t/W.
       |[4:15..4:16): T => t/T#
       |[4:16..4:16):  => t/T#`<init>`().
       |[4:19..4:30): classNumber => t/T#classNumber().
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix shadowed by a member object, on a method",
    """|package u
       |object U {
       |  object example
       |  @example.RebuildDef def f(i: Int) = i
       |}
       |""".stripMargin,
    """|[0:8..0:9): u <= u/
       |[1:7..1:8): U <= u/U.
       |[2:9..2:16): example <= u/U.example.
       |[3:3..3:10): example => example/
       |[3:11..3:21): RebuildDef => example/RebuildDef#
       |[3:26..3:27): f <= u/U.f().
       |[3:28..3:29): i <= u/U.f().(i)
       |[3:31..3:34): Int => scala/Int#
       |[3:38..3:39): i => u/U.f().(i)
       |""".stripMargin,
  )

  occurrences(
    "#1815: prefix beside an object of that name",
    """|package v
       |object Ex { object example }
       |@example.MacroAnnotation class V
       |object V
       |""".stripMargin,
    """|[0:8..0:9): v <= v/
       |[1:7..1:9): Ex <= v/Ex.
       |[1:19..1:26): example <= v/Ex.example.
       |[2:1..2:8): example => example/
       |[2:9..2:24): MacroAnnotation => example/MacroAnnotation#
       |[2:31..2:32): V <= v/V#
       |[2:32..2:32):  <= v/V#`<init>`().
       |[3:7..3:8): V <= v/V.
       |""".stripMargin,
  )

  occurrences(
    "#1815: local class and companion",
    """|package l
       |object L {
       |  def f = {
       |    @example.MacroAnnotation class M
       |    object M
       |    new M
       |  }
       |}
       |""".stripMargin,
    """|[0:8..0:9): l <= l/
       |[1:7..1:8): L <= l/L.
       |[2:6..2:7): f <= l/L.f().
       |[3:5..3:12): example => example/
       |[3:13..3:28): MacroAnnotation => example/MacroAnnotation#
       |[3:35..3:36): M <= local1
       |[3:36..3:36):  <= local2
       |[4:11..4:12): M <= local3
       |[5:8..5:9): M => local1
       |[5:9..5:9):  => local2
       |""".stripMargin,
  )

  occurrences(
    "#1815: annotations that are not macros",
    """|package n
       |@_root_.scala.deprecated class N
       |@scala.deprecated class O
       |object P
       |""".stripMargin,
    """|[0:8..0:9): n <= n/
       |[1:1..1:7): _root_ => _root_/
       |[1:8..1:13): scala => scala/
       |[1:14..1:24): deprecated => scala/deprecated#
       |[1:24..1:24):  => scala/deprecated#`<init>`().
       |[1:31..1:32): N <= n/N#
       |[1:32..1:32):  <= n/N#`<init>`().
       |[2:1..2:6): scala => scala/
       |[2:7..2:17): deprecated => scala/deprecated#
       |[2:17..2:17):  => scala/deprecated#`<init>`().
       |[2:24..2:25): O <= n/O#
       |[2:25..2:25):  <= n/O#`<init>`().
       |[3:7..3:8): P <= n/P.
       |""".stripMargin,
  )

  // an unqualified name from the enclosing package, without a term of that name
  occurrences(
    "#1815: unqualified annotation",
    """|package org.scalameta.adt
       |@root trait R
       |""".stripMargin,
    """|[0:8..0:11): org => org/
       |[0:12..0:21): scalameta => org/scalameta/
       |[0:22..0:25): adt => org/scalameta/adt/
       |[1:1..1:5): root => org/scalameta/adt/root#
       |[1:12..1:13): R <= org/scalameta/adt/R#
       |""".stripMargin,
  )

  // a renamed import
  occurrences(
    "#1815: renamed import",
    """|package p
       |import example.{MacroAnnotation => MA}
       |@MA class P
       |object P
       |""".stripMargin,
    """|[0:8..0:9): p <= p/
       |[1:7..1:14): example => example/
       |[1:16..1:31): MacroAnnotation => example/MacroAnnotation#
       |[1:16..1:31): MacroAnnotation => example/MacroAnnotation.
       |[2:1..2:3): MA => example/MacroAnnotation#
       |[2:10..2:11): P <= p/P#
       |[2:11..2:11):  <= p/P#`<init>`().
       |[3:7..3:8): P <= p/P.
       |""".stripMargin,
  )

  // a wildcard import
  occurrences(
    "#1815: wildcard import",
    """|package q
       |import example._
       |@MacroAnnotation class Q
       |object Q
       |""".stripMargin,
    """|[0:8..0:9): q <= q/
       |[1:7..1:14): example => example/
       |[2:1..2:16): MacroAnnotation => example/MacroAnnotation#
       |[2:23..2:24): Q <= q/Q#
       |[2:24..2:24):  <= q/Q#`<init>`().
       |[3:7..3:8): Q <= q/Q.
       |""".stripMargin,
  )

  // an import in an enclosing object
  occurrences(
    "#1815: import in an enclosing object",
    """|package r
       |object R {
       |  import example.MacroAnnotation
       |  @MacroAnnotation class S
       |  object S
       |}
       |""".stripMargin,
    """|[0:8..0:9): r <= r/
       |[1:7..1:8): R <= r/R.
       |[2:9..2:16): example => example/
       |[2:17..2:32): MacroAnnotation => example/MacroAnnotation#
       |[2:17..2:32): MacroAnnotation => example/MacroAnnotation.
       |[3:3..3:18): MacroAnnotation => example/MacroAnnotation#
       |[3:25..3:26): S <= r/R.S#
       |[3:26..3:26):  <= r/R.S#`<init>`().
       |[4:9..4:10): S <= r/R.S.
       |""".stripMargin,
  )

  targeted(
    """|package a
       |
       |@org.scalameta.data.data
       |class A(a: Int)
       |""".stripMargin,
    { doc =>
      val symbols = doc.symbols.map(_.symbol).sorted
      assert(symbols.contains("a/A#"))
      assert(symbols.contains("a/A#productElement()."))
      assert(symbols.contains("a/A.unapply()."))
      assert(symbols.contains("a/A.apply()."))
    },
  )

  occurrences(
    """|package ma1
       |@org.scalameta.data.data
       |class A(a: Int)
       |object o { val x = A(1); x.a; val A(y) = x }
       |""".stripMargin,
    """|[0:8..0:11): ma1 <= ma1/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): A <= ma1/A#
       |[2:7..2:7):  <= ma1/A#`<init>`().
       |[2:8..2:9): a <= ma1/A#`<init>`().(a)
       |[2:8..2:9): a <= ma1/A#a.
       |[2:11..2:14): Int => scala/Int#
       |[3:7..3:8): o <= ma1/o.
       |[3:15..3:16): x <= ma1/o.x.
       |[3:19..3:20): A => ma1/A.
       |[3:25..3:26): x => ma1/o.x.
       |[3:27..3:28): a => ma1/A#a.
       |[3:34..3:35): A => ma1/A.
       |[3:36..3:37): y <= ma1/o.y.
       |[3:41..3:42): x => ma1/o.x.
       |""".stripMargin,
  )

  occurrences(
    """|package ma2
       |@org.scalameta.data.data
       |class A[T](a: Int, val b: T)(c: String) {
       |  val v = a
       |  def d(x: Int) = b
       |}
       |object A { val w = 1 }
       |""".stripMargin,
    """|[0:8..0:11): ma2 <= ma2/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): A <= ma2/A#
       |[2:8..2:9): T <= ma2/A#[T]
       |[2:10..2:10):  <= ma2/A#`<init>`().
       |[2:11..2:12): a <= ma2/A#`<init>`().(a)
       |[2:11..2:12): a <= ma2/A#a.
       |[2:14..2:17): Int => scala/Int#
       |[2:23..2:24): b <= ma2/A#`<init>`().(b)
       |[2:23..2:24): b <= ma2/A#b.
       |[2:26..2:27): T => ma2/A#[T]
       |[2:29..2:30): c <= ma2/A#`<init>`().(c)
       |[2:29..2:30): c <= ma2/A#c.
       |[2:32..2:38): String => scala/Predef.String#
       |[3:6..3:7): v <= ma2/A#v.
       |[3:10..3:11): a => ma2/A#a.
       |[4:6..4:7): d <= ma2/A#d().
       |[4:8..4:9): x <= ma2/A#d().(x)
       |[4:11..4:14): Int => scala/Int#
       |[4:18..4:19): b => ma2/A#b.
       |[6:7..6:8): A <= ma2/A.
       |[6:15..6:16): w <= ma2/A.w.
       |""".stripMargin,
  )

  // the class of ma2 without the annotation
  occurrences(
    """|package ma3
       |class A[T](a: Int, val b: T)(c: String) {
       |  val v = a
       |  def d(x: Int) = b
       |}
       |object A { val w = 1 }
       |""".stripMargin,
    """|[0:8..0:11): ma3 <= ma3/
       |[1:6..1:7): A <= ma3/A#
       |[1:8..1:9): T <= ma3/A#[T]
       |[1:10..1:10):  <= ma3/A#`<init>`().
       |[1:11..1:12): a <= ma3/A#`<init>`().(a)
       |[1:11..1:12): a <= ma3/A#a.
       |[1:14..1:17): Int => scala/Int#
       |[1:23..1:24): b <= ma3/A#`<init>`().(b)
       |[1:23..1:24): b <= ma3/A#b.
       |[1:26..1:27): T => ma3/A#[T]
       |[1:29..1:30): c <= ma3/A#`<init>`().(c)
       |[1:29..1:30): c <= ma3/A#c.
       |[1:32..1:38): String => scala/Predef.String#
       |[2:6..2:7): v <= ma3/A#v.
       |[2:10..2:11): a => ma3/A#a.
       |[3:6..3:7): d <= ma3/A#d().
       |[3:8..3:9): x <= ma3/A#d().(x)
       |[3:11..3:14): Int => scala/Int#
       |[3:18..3:19): b => ma3/A#b.
       |[5:7..5:8): A <= ma3/A.
       |[5:15..5:16): w <= ma3/A.w.
       |""".stripMargin,
  )

  // the macro replaces the members of the companion with those of the class
  occurrences(
    """|package ma4
       |@example.MacroAnnotation
       |class A[T](a: Int, val b: T)(c: String)
       |object A { val w = 1 }
       |""".stripMargin,
    """|[0:8..0:11): ma4 <= ma4/
       |[1:1..1:8): example => example/
       |[1:9..1:24): MacroAnnotation => example/MacroAnnotation#
       |[2:6..2:7): A <= ma4/A#
       |[2:8..2:9): T <= ma4/A#[T]
       |[2:10..2:10):  <= ma4/A#`<init>`().
       |[2:11..2:12): a <= ma4/A#`<init>`().(a)
       |[2:11..2:12): a <= ma4/A#a.
       |[2:14..2:17): Int => scala/Int#
       |[2:23..2:24): b <= ma4/A#`<init>`().(b)
       |[2:23..2:24): b <= ma4/A#b.
       |[2:26..2:27): T => ma4/A#[T]
       |[2:29..2:30): c <= ma4/A#`<init>`().(c)
       |[2:29..2:30): c <= ma4/A#c.
       |[2:32..2:38): String => scala/Predef.String#
       |[3:7..3:8): A <= ma4/A.
       |""".stripMargin,
  )

  occurrences(
    """|package ma5
       |@org.scalameta.data.data class A(private val a: Int = 1, b: String = "")
       |class U { def u = A(b = "b").b }
       |""".stripMargin,
    """|[0:8..0:11): ma5 <= ma5/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[1:31..1:32): A <= ma5/A#
       |[1:32..1:32):  <= ma5/A#`<init>`().
       |[1:45..1:46): a <= ma5/A#`<init>`().(a)
       |[1:45..1:46): a <= ma5/A#a.
       |[1:48..1:51): Int => scala/Int#
       |[1:57..1:58): b <= ma5/A#`<init>`().(b)
       |[1:57..1:58): b <= ma5/A#b.
       |[1:60..1:66): String => scala/Predef.String#
       |[2:6..2:7): U <= ma5/U#
       |[2:8..2:8):  <= ma5/U#`<init>`().
       |[2:14..2:15): u <= ma5/U#u().
       |[2:18..2:19): A => ma5/A.
       |[2:20..2:21): b => ma5/A.apply().(b)
       |[2:29..2:30): b => ma5/A#b.
       |""".stripMargin,
  )

  occurrences(
    """|package ma6
       |object N {
       |  @org.scalameta.data.data class A(a: Int)
       |  def f = { @org.scalameta.data.data class B(b: Int); B(1).b }
       |}
       |""".stripMargin,
    """|[0:8..0:11): ma6 <= ma6/
       |[1:7..1:8): N <= ma6/N.
       |[2:3..2:6): org => org/
       |[2:7..2:16): scalameta => org/scalameta/
       |[2:17..2:21): data => org/scalameta/data/
       |[2:22..2:26): data => org/scalameta/data/data#
       |[2:33..2:34): A <= ma6/N.A#
       |[2:34..2:34):  <= ma6/N.A#`<init>`().
       |[2:35..2:36): a <= ma6/N.A#`<init>`().(a)
       |[2:35..2:36): a <= ma6/N.A#a.
       |[2:38..2:41): Int => scala/Int#
       |[3:6..3:7): f <= ma6/N.f().
       |[3:13..3:16): org => org/
       |[3:17..3:26): scalameta => org/scalameta/
       |[3:27..3:31): data => org/scalameta/data/
       |[3:32..3:36): data => org/scalameta/data/data#
       |[3:43..3:44): B <= local1
       |[3:44..3:44):  <= local3
       |[3:45..3:46): b <= local2
       |[3:48..3:51): Int => scala/Int#
       |[3:54..3:55): B => local19
       |[3:59..3:60): b => local2
       |""".stripMargin,
  )

  // `@byNeed` renames the parameter to `_a` and adds a method `a`
  occurrences(
    """|package ma7
       |@org.scalameta.data.data
       |class A(a: Int @byNeed, b: Int)
       |""".stripMargin,
    """|[0:8..0:11): ma7 <= ma7/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): A <= ma7/A#
       |[2:7..2:7):  <= ma7/A#`<init>`().
       |[2:8..2:9): a <= ma7/A#a().
       |[2:11..2:14): Int => scala/Int#
       |[2:24..2:25): b <= ma7/A#`<init>`().(b)
       |[2:24..2:25): b <= ma7/A#b.
       |[2:27..2:30): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    """|package ma8
       |@org.scalameta.adt.root trait R[T] { def r(t: T): Int; val q: Int }
       |object R { def s = 1 }
       |@org.scalameta.adt.leaf class L(a: Int) extends R[Int] { def r(t: Int) = a; val q = 1 }
       |@org.scalameta.adt.leaf object O extends R[Int] { def r(t: Int) = 1; val q = 2 }
       |""".stripMargin,
    """|[0:8..0:11): ma8 <= ma8/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:18): adt => org/scalameta/adt/
       |[1:19..1:23): root => org/scalameta/adt/root#
       |[1:30..1:31): R <= ma8/R#
       |[1:32..1:33): T <= ma8/R#[T]
       |[1:41..1:42): r <= ma8/R#r().
       |[1:43..1:44): t <= ma8/R#r().(t)
       |[1:46..1:47): T => ma8/R#[T]
       |[1:50..1:53): Int => scala/Int#
       |[1:59..1:60): q <= ma8/R#q.
       |[1:62..1:65): Int => scala/Int#
       |[2:7..2:8): R <= ma8/R.
       |[2:15..2:16): s <= ma8/R.s().
       |[3:1..3:4): org => org/
       |[3:5..3:14): scalameta => org/scalameta/
       |[3:15..3:18): adt => org/scalameta/adt/
       |[3:19..3:23): leaf => org/scalameta/adt/leaf#
       |[3:30..3:31): L <= ma8/L#
       |[3:31..3:31):  <= ma8/L#`<init>`().
       |[3:32..3:33): a <= ma8/L#`<init>`().(a)
       |[3:32..3:33): a <= ma8/L#a.
       |[3:35..3:38): Int => scala/Int#
       |[3:48..3:49): R => ma8/R#
       |[3:50..3:53): Int => scala/Int#
       |[3:54..3:54):  => java/lang/Object#`<init>`().
       |[3:61..3:62): r <= ma8/L#r().
       |[3:63..3:64): t <= ma8/L#r().(t)
       |[3:66..3:69): Int => scala/Int#
       |[3:73..3:74): a => ma8/L#a.
       |[3:80..3:81): q <= ma8/L#q.
       |[4:1..4:4): org => org/
       |[4:5..4:14): scalameta => org/scalameta/
       |[4:15..4:18): adt => org/scalameta/adt/
       |[4:19..4:23): leaf => org/scalameta/adt/leaf#
       |[4:31..4:32): O <= ma8/O.
       |[4:41..4:42): R => ma8/R#
       |[4:43..4:46): Int => scala/Int#
       |[4:47..4:47):  => java/lang/Object#`<init>`().
       |[4:54..4:55): r <= ma8/O.r().
       |[4:56..4:57): t <= ma8/O.r().(t)
       |[4:59..4:62): Int => scala/Int#
       |[4:73..4:74): q <= ma8/O.q.
       |""".stripMargin,
  )

  occurrences(
    """|package ma9
       |@example.KeepClass case class A[T](a: Int, b: T) { def d(x: Int) = a }
       |@example.KeepClass case class B(c: Int)
       |object B { val w = 1 }
       |object U { A(1, "").copy(a = 2).a + B(3).c + B.w + A.lens + B.lens }
       |""".stripMargin,
    """|[0:8..0:11): ma9 <= ma9/
       |[1:1..1:8): example => example/
       |[1:9..1:18): KeepClass => example/KeepClass#
       |[1:30..1:31): A <= ma9/A#
       |[1:32..1:33): T <= ma9/A#[T]
       |[1:34..1:34):  <= ma9/A#`<init>`().
       |[1:35..1:36): a <= ma9/A#`<init>`().(a)
       |[1:35..1:36): a <= ma9/A#a.
       |[1:38..1:41): Int => scala/Int#
       |[1:43..1:44): b <= ma9/A#`<init>`().(b)
       |[1:43..1:44): b <= ma9/A#b.
       |[1:46..1:47): T => ma9/A#[T]
       |[1:55..1:56): d <= ma9/A#d().
       |[1:57..1:58): x <= ma9/A#d().(x)
       |[1:60..1:63): Int => scala/Int#
       |[1:67..1:68): a => ma9/A#a.
       |[2:1..2:8): example => example/
       |[2:9..2:18): KeepClass => example/KeepClass#
       |[2:30..2:31): B <= ma9/B#
       |[2:31..2:31):  <= ma9/B#`<init>`().
       |[2:32..2:33): c <= ma9/B#`<init>`().(c)
       |[2:32..2:33): c <= ma9/B#c.
       |[2:35..2:38): Int => scala/Int#
       |[3:7..3:8): B <= ma9/B.
       |[3:15..3:16): w <= ma9/B.w.
       |[4:7..4:8): U <= ma9/U.
       |[4:11..4:12): A => ma9/A.
       |[4:20..4:24): copy => ma9/A#copy().
       |[4:25..4:26): a => ma9/A#copy().(a)
       |[4:32..4:33): a => ma9/A#a.
       |[4:34..4:35): + => scala/Int#`+`(+4).
       |[4:36..4:37): B => ma9/B.
       |[4:41..4:42): c => ma9/B#c.
       |[4:43..4:44): + => scala/Int#`+`(+4).
       |[4:45..4:46): B => ma9/B.
       |[4:47..4:48): w => ma9/B.w.
       |[4:49..4:50): + => scala/Int#`+`(+4).
       |[4:51..4:52): A => ma9/A.
       |[4:53..4:57): lens => ma9/A.lens().
       |[4:58..4:59): + => scala/Int#`+`(+4).
       |[4:60..4:61): B => ma9/B.
       |[4:62..4:66): lens => ma9/B.lens().
       |""".stripMargin,
  )

  // the classes of ma9 without the annotation
  occurrences(
    """|package ma10
       |case class A[T](a: Int, b: T) { def d(x: Int) = a }
       |case class B(c: Int)
       |object B { val w = 1 }
       |object U { A(1, "").copy(a = 2).a + B(3).c + B.w }
       |""".stripMargin,
    """|[0:8..0:12): ma10 <= ma10/
       |[1:11..1:12): A <= ma10/A#
       |[1:13..1:14): T <= ma10/A#[T]
       |[1:15..1:15):  <= ma10/A#`<init>`().
       |[1:16..1:17): a <= ma10/A#`<init>`().(a)
       |[1:16..1:17): a <= ma10/A#a.
       |[1:19..1:22): Int => scala/Int#
       |[1:24..1:25): b <= ma10/A#`<init>`().(b)
       |[1:24..1:25): b <= ma10/A#b.
       |[1:27..1:28): T => ma10/A#[T]
       |[1:36..1:37): d <= ma10/A#d().
       |[1:38..1:39): x <= ma10/A#d().(x)
       |[1:41..1:44): Int => scala/Int#
       |[1:48..1:49): a => ma10/A#a.
       |[2:11..2:12): B <= ma10/B#
       |[2:12..2:12):  <= ma10/B#`<init>`().
       |[2:13..2:14): c <= ma10/B#`<init>`().(c)
       |[2:13..2:14): c <= ma10/B#c.
       |[2:16..2:19): Int => scala/Int#
       |[3:7..3:8): B <= ma10/B.
       |[3:15..3:16): w <= ma10/B.w.
       |[4:7..4:8): U <= ma10/U.
       |[4:11..4:12): A => ma10/A.
       |[4:20..4:24): copy => ma10/A#copy().
       |[4:25..4:26): a => ma10/A#copy().(a)
       |[4:32..4:33): a => ma10/A#a.
       |[4:34..4:35): + => scala/Int#`+`(+4).
       |[4:36..4:37): B => ma10/B.
       |[4:41..4:42): c => ma10/B#c.
       |[4:43..4:44): + => scala/Int#`+`(+4).
       |[4:45..4:46): B => ma10/B.
       |[4:47..4:48): w => ma10/B.w.
       |""".stripMargin,
  )

  occurrences(
    """|package ma11
       |object O {
       |  @example.RebuildDef
       |  def f[T](x: Int)(y: T): Int = x
       |  def f(s: String): Int = 1
       |  def g = f(1)("") + f("")
       |}
       |""".stripMargin,
    """|[0:8..0:12): ma11 <= ma11/
       |[1:7..1:8): O <= ma11/O.
       |[2:3..2:10): example => example/
       |[2:11..2:21): RebuildDef => example/RebuildDef#
       |[3:6..3:7): f <= ma11/O.f(+1).
       |[3:8..3:9): T <= ma11/O.f(+1).[T]
       |[3:11..3:12): x <= ma11/O.f(+1).(x)
       |[3:14..3:17): Int => scala/Int#
       |[3:19..3:20): y <= ma11/O.f(+1).(y)
       |[3:22..3:23): T => ma11/O.f(+1).[T]
       |[3:26..3:29): Int => scala/Int#
       |[3:32..3:33): x => ma11/O.f(+1).(x)
       |[4:6..4:7): f <= ma11/O.f().
       |[4:8..4:9): s <= ma11/O.f().(s)
       |[4:11..4:17): String => scala/Predef.String#
       |[4:20..4:23): Int => scala/Int#
       |[5:6..5:7): g <= ma11/O.g().
       |[5:10..5:11): f => ma11/O.f(+1).
       |[5:19..5:20): + => scala/Int#`+`(+4).
       |[5:21..5:22): f => ma11/O.f().
       |""".stripMargin,
  )

  // the methods of ma11 without the annotation
  occurrences(
    """|package ma12
       |object O {
       |  def f[T](x: Int)(y: T): Int = x
       |  def f(s: String): Int = 1
       |  def g = f(1)("") + f("")
       |}
       |""".stripMargin,
    """|[0:8..0:12): ma12 <= ma12/
       |[1:7..1:8): O <= ma12/O.
       |[2:6..2:7): f <= ma12/O.f().
       |[2:8..2:9): T <= ma12/O.f().[T]
       |[2:11..2:12): x <= ma12/O.f().(x)
       |[2:14..2:17): Int => scala/Int#
       |[2:19..2:20): y <= ma12/O.f().(y)
       |[2:22..2:23): T => ma12/O.f().[T]
       |[2:26..2:29): Int => scala/Int#
       |[2:32..2:33): x => ma12/O.f().(x)
       |[3:6..3:7): f <= ma12/O.f(+1).
       |[3:8..3:9): s <= ma12/O.f(+1).(s)
       |[3:11..3:17): String => scala/Predef.String#
       |[3:20..3:23): Int => scala/Int#
       |[4:6..4:7): g <= ma12/O.g().
       |[4:10..4:11): f => ma12/O.f().
       |[4:19..4:20): + => scala/Int#`+`(+4).
       |[4:21..4:22): f => ma12/O.f(+1).
       |""".stripMargin,
  )

  occurrences(
    """|package ma13
       |@example.RebuildDefs object O { def f(x: Int) = x }
       |@example.RebuildDefs class C { def f(x: Int) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma13 <= ma13/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:28..1:29): O <= ma13/O.
       |[1:36..1:37): f <= ma13/O.f().
       |[1:38..1:39): x <= ma13/O.f().(x)
       |[1:41..1:44): Int => scala/Int#
       |[1:48..1:49): x => ma13/O.f().(x)
       |[2:1..2:8): example => example/
       |[2:9..2:20): RebuildDefs => example/RebuildDefs#
       |[2:27..2:28): C <= ma13/C#
       |[2:29..2:29):  <= ma13/C#`<init>`().
       |[2:35..2:36): f <= ma13/C#f().
       |[2:37..2:38): x <= ma13/C#f().(x)
       |[2:40..2:43): Int => scala/Int#
       |[2:47..2:48): x => ma13/C#f().(x)
       |""".stripMargin,
  )

  occurrences(
    """|package ma14
       |@example.PrependOverloads class A { def f(s: String) = 1 }
       |object U { new A().f("") + new A().f(1) }
       |""".stripMargin,
    """|[0:8..0:12): ma14 <= ma14/
       |[1:1..1:8): example => example/
       |[1:9..1:25): PrependOverloads => example/PrependOverloads#
       |[1:32..1:33): A <= ma14/A#
       |[1:34..1:34):  <= ma14/A#`<init>`().
       |[1:40..1:41): f <= ma14/A#f(+1).
       |[1:42..1:43): s <= ma14/A#f(+1).(s)
       |[1:45..1:51): String => scala/Predef.String#
       |[2:7..2:8): U <= ma14/U.
       |[2:15..2:16): A => ma14/A#
       |[2:16..2:16):  => ma14/A#`<init>`().
       |[2:19..2:20): f => ma14/A#f(+1).
       |[2:25..2:26): + => scala/Int#`+`(+4).
       |[2:31..2:32): A => ma14/A#
       |[2:32..2:32):  => ma14/A#`<init>`().
       |[2:35..2:36): f => ma14/A#f().
       |""".stripMargin,
  )

  occurrences(
    """|package ma15
       |@org.scalameta.data.data
       |class O(o: Int) { @org.scalameta.data.data class I(i: Int) }
       |""".stripMargin,
    """|[0:8..0:12): ma15 <= ma15/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): O <= ma15/O#
       |[2:7..2:7):  <= ma15/O#`<init>`().
       |[2:8..2:9): o <= ma15/O#`<init>`().(o)
       |[2:8..2:9): o <= ma15/O#o.
       |[2:11..2:14): Int => scala/Int#
       |[2:19..2:22): org => org/
       |[2:23..2:32): scalameta => org/scalameta/
       |[2:33..2:37): data => org/scalameta/data/
       |[2:38..2:42): data => org/scalameta/data/data#
       |[2:49..2:50): I <= ma15/O#I#
       |[2:50..2:50):  <= ma15/O#I#`<init>`().
       |[2:51..2:52): i <= ma15/O#I#`<init>`().(i)
       |[2:51..2:52): i <= ma15/O#I#i.
       |[2:54..2:57): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    """|package ma16
       |@org.scalameta.adt.root trait T
       |object T { @org.scalameta.data.data class I(i: Int) }
       |""".stripMargin,
    """|[0:8..0:12): ma16 <= ma16/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:18): adt => org/scalameta/adt/
       |[1:19..1:23): root => org/scalameta/adt/root#
       |[1:30..1:31): T <= ma16/T#
       |[2:7..2:8): T <= ma16/T.
       |[2:12..2:15): org => org/
       |[2:16..2:25): scalameta => org/scalameta/
       |[2:26..2:30): data => org/scalameta/data/
       |[2:31..2:35): data => org/scalameta/data/data#
       |[2:42..2:43): I <= ma16/T.I#
       |[2:43..2:43):  <= ma16/T.I#`<init>`().
       |[2:44..2:45): i <= ma16/T.I#`<init>`().(i)
       |[2:44..2:45): i <= ma16/T.I#i.
       |[2:47..2:50): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    """|package scala.meta
       |package ma17
       |@scala.meta.internal.trees.branch trait B extends Tree
       |object B { @scala.meta.internal.trees.ast class N(value: String) extends B }
       |object U { def u(n: B.N) = n.value }
       |""".stripMargin,
    """|[0:8..0:13): scala => scala/
       |[0:14..0:18): meta => scala/meta/
       |[1:8..1:12): ma17 <= scala/meta/ma17/
       |[2:1..2:6): scala => scala/
       |[2:7..2:11): meta => scala/meta/
       |[2:12..2:20): internal => scala/meta/internal/
       |[2:21..2:26): trees => scala/meta/internal/trees/
       |[2:27..2:33): branch => scala/meta/internal/trees/branch#
       |[2:40..2:41): B <= scala/meta/ma17/B#
       |[2:50..2:54): Tree => scala/meta/Tree#
       |[3:7..3:8): B <= scala/meta/ma17/B.
       |[3:12..3:17): scala => scala/
       |[3:18..3:22): meta => scala/meta/
       |[3:23..3:31): internal => scala/meta/internal/
       |[3:32..3:37): trees => scala/meta/internal/trees/
       |[3:38..3:41): ast => scala/meta/internal/trees/ast#
       |[3:48..3:49): N <= scala/meta/ma17/B.N#
       |[3:49..3:49):  <= scala/meta/ma17/B.N#`<init>`().
       |[3:50..3:55): value <= scala/meta/ma17/B.N#value().
       |[3:57..3:63): String => scala/Predef.String#
       |[3:73..3:74): B => scala/meta/ma17/B#
       |[4:7..4:8): U <= scala/meta/ma17/U.
       |[4:15..4:16): u <= scala/meta/ma17/U.u().
       |[4:17..4:18): n <= scala/meta/ma17/U.u().(n)
       |[4:20..4:21): B => scala/meta/ma17/B.
       |[4:22..4:23): N => scala/meta/ma17/B.N#
       |[4:27..4:28): n => scala/meta/ma17/U.u().(n)
       |[4:29..4:34): value => scala/meta/ma17/B.N#value().
       |""".stripMargin,
  )

  occurrences(
    """|package ma18
       |object O {
       |  @example.RebuildVal val v: Int = 1
       |  def g = v
       |}
       |""".stripMargin,
    """|[0:8..0:12): ma18 <= ma18/
       |[1:7..1:8): O <= ma18/O.
       |[2:3..2:10): example => example/
       |[2:11..2:21): RebuildVal => example/RebuildVal#
       |[2:26..2:27): v <= ma18/O.v.
       |[2:29..2:32): Int => scala/Int#
       |[3:6..3:7): g <= ma18/O.g().
       |[3:10..3:11): v => ma18/O.v.
       |""".stripMargin,
  )

  occurrences(
    """|package ma19
       |@example.RebuildDefs class C { def f(x: Int) = x; def f(s: String) = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma19 <= ma19/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): C <= ma19/C#
       |[1:29..1:29):  <= ma19/C#`<init>`().
       |[1:35..1:36): f <= ma19/C#f().
       |[1:37..1:38): x <= ma19/C#f().(x)
       |[1:40..1:43): Int => scala/Int#
       |[1:47..1:48): x => ma19/C#f().(x)
       |[1:54..1:55): f <= ma19/C#f(+1).
       |[1:56..1:57): s <= ma19/C#f(+1).(s)
       |[1:59..1:65): String => scala/Predef.String#
       |""".stripMargin,
  )

  occurrences(
    """|package ma20
       |@example.RebuildDefs class C { def f(x: Int) = x }
       |object C { def g = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma20 <= ma20/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): C <= ma20/C#
       |[1:29..1:29):  <= ma20/C#`<init>`().
       |[1:35..1:36): f <= ma20/C#f().
       |[1:37..1:38): x <= ma20/C#f().(x)
       |[1:40..1:43): Int => scala/Int#
       |[1:47..1:48): x => ma20/C#f().(x)
       |[2:7..2:8): C <= ma20/C.
       |[2:15..2:16): g <= ma20/C.g().
       |""".stripMargin,
  )

  occurrences(
    """|package ma21
       |@example.KeepClass class A { val x = new Object {} }
       |""".stripMargin,
    """|[0:8..0:12): ma21 <= ma21/
       |[1:1..1:8): example => example/
       |[1:9..1:18): KeepClass => example/KeepClass#
       |[1:25..1:26): A <= ma21/A#
       |[1:27..1:27):  <= ma21/A#`<init>`().
       |[1:33..1:34): x <= ma21/A#x.
       |[1:41..1:41):  <= local0
       |[1:41..1:47): Object => java/lang/Object#
       |[1:47..1:47):  => java/lang/Object#`<init>`().
       |""".stripMargin,
  )

  occurrences(
    """|package ma22
       |object O { def f = { @example.RebuildDef def g(x: Int) = x; g(1) } }
       |""".stripMargin,
    """|[0:8..0:12): ma22 <= ma22/
       |[1:7..1:8): O <= ma22/O.
       |[1:15..1:16): f <= ma22/O.f().
       |[1:22..1:29): example => example/
       |[1:30..1:40): RebuildDef => example/RebuildDef#
       |[1:45..1:46): g <= local0
       |[1:47..1:48): x <= local1
       |[1:50..1:53): Int => scala/Int#
       |[1:57..1:58): x => local1
       |[1:60..1:61): g => local0
       |""".stripMargin,
  )

  occurrences(
    """|package ma23
       |class O
       |@example.RebuildDefs object O { def f(x: Int) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma23 <= ma23/
       |[1:6..1:7): O <= ma23/O#
       |[1:7..1:7):  <= ma23/O#`<init>`().
       |[2:1..2:8): example => example/
       |[2:9..2:20): RebuildDefs => example/RebuildDefs#
       |[2:28..2:29): O <= ma23/O.
       |[2:36..2:37): f <= ma23/O.f().
       |[2:38..2:39): x <= ma23/O.f().(x)
       |[2:41..2:44): Int => scala/Int#
       |[2:48..2:49): x => ma23/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    """|package ma24
       |object O { val v = { @org.scalameta.data.data class B(b: Int); B(1).b } }
       |""".stripMargin,
    """|[0:8..0:12): ma24 <= ma24/
       |[1:7..1:8): O <= ma24/O.
       |[1:15..1:16): v <= ma24/O.v.
       |[1:22..1:25): org => org/
       |[1:26..1:35): scalameta => org/scalameta/
       |[1:36..1:40): data => org/scalameta/data/
       |[1:41..1:45): data => org/scalameta/data/data#
       |[1:52..1:53): B <= local0
       |[1:53..1:53):  <= local2
       |[1:54..1:55): b <= local1
       |[1:57..1:60): Int => scala/Int#
       |[1:63..1:64): B => local18
       |[1:68..1:69): b => local1
       |""".stripMargin,
  )

  occurrences(
    """|package ma25
       |object N { def f = { class B(b: Int); class C(val c: Int); new C(1).c } }
       |""".stripMargin,
    """|[0:8..0:12): ma25 <= ma25/
       |[1:7..1:8): N <= ma25/N.
       |[1:15..1:16): f <= ma25/N.f().
       |[1:27..1:28): B <= local0
       |[1:28..1:28):  <= local2
       |[1:29..1:30): b <= local1
       |[1:32..1:35): Int => scala/Int#
       |[1:44..1:45): C <= local3
       |[1:45..1:45):  <= local5
       |[1:50..1:51): c <= local4
       |[1:53..1:56): Int => scala/Int#
       |[1:63..1:64): C => local3
       |[1:64..1:64):  => local5
       |[1:68..1:69): c => local4
       |""".stripMargin,
  )

  occurrences(
    """|package ma26
       |object O { @example.PrependMethodOverload def f(s: String) = 1 }
       |object U { O.f("") + O.f(1) }
       |""".stripMargin,
    """|[0:8..0:12): ma26 <= ma26/
       |[1:7..1:8): O <= ma26/O.
       |[1:12..1:19): example => example/
       |[1:20..1:41): PrependMethodOverload => example/PrependMethodOverload#
       |[1:46..1:47): f <= ma26/O.f(+1).
       |[1:48..1:49): s <= ma26/O.f(+1).(s)
       |[1:51..1:57): String => scala/Predef.String#
       |[2:7..2:8): U <= ma26/U.
       |[2:11..2:12): O => ma26/O.
       |[2:13..2:14): f => ma26/O.f(+1).
       |[2:19..2:20): + => scala/Int#`+`(+4).
       |[2:21..2:22): O => ma26/O.
       |[2:23..2:24): f => ma26/O.f().
       |""".stripMargin,
  )

  occurrences(
    """|package ma27
       |object O { @example.AppendMethodOverload def f(s: String) = 1 }
       |object U { O.f("") + O.f(1) }
       |""".stripMargin,
    """|[0:8..0:12): ma27 <= ma27/
       |[1:7..1:8): O <= ma27/O.
       |[1:12..1:19): example => example/
       |[1:20..1:40): AppendMethodOverload => example/AppendMethodOverload#
       |[1:45..1:46): f <= ma27/O.f().
       |[1:47..1:48): s <= ma27/O.f().(s)
       |[1:50..1:56): String => scala/Predef.String#
       |[2:7..2:8): U <= ma27/U.
       |[2:11..2:12): O => ma27/O.
       |[2:13..2:14): f => ma27/O.f().
       |[2:19..2:20): + => scala/Int#`+`(+4).
       |[2:21..2:22): O => ma27/O.
       |[2:23..2:24): f => ma27/O.f(+1).
       |""".stripMargin,
  )

  occurrences(
    """|package ma28
       |object O { @example.PrependMethodOverload def f = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma28 <= ma28/
       |[1:7..1:8): O <= ma28/O.
       |[1:12..1:19): example => example/
       |[1:20..1:41): PrependMethodOverload => example/PrependMethodOverload#
       |""".stripMargin,
  )

  occurrences(
    """|package ma29
       |@example.RebuildDefs class C { def f = 1; def f(x: Int) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma29 <= ma29/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): C <= ma29/C#
       |[1:29..1:29):  <= ma29/C#`<init>`().
       |[1:46..1:47): f <= ma29/C#f(+1).
       |[1:48..1:49): x <= ma29/C#f(+1).(x)
       |[1:51..1:54): Int => scala/Int#
       |[1:58..1:59): x => ma29/C#f(+1).(x)
       |""".stripMargin,
  )

  occurrences(
    """|package ma30
       |object O { @example.PrependMethodOverload def f[T](t: T) = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma30 <= ma30/
       |[1:7..1:8): O <= ma30/O.
       |[1:12..1:19): example => example/
       |[1:20..1:41): PrependMethodOverload => example/PrependMethodOverload#
       |[1:46..1:47): f <= ma30/O.f(+1).
       |[1:48..1:49): T <= ma30/O.f(+1).[T]
       |[1:51..1:52): t <= ma30/O.f(+1).(t)
       |[1:54..1:55): T => ma30/O.f(+1).[T]
       |""".stripMargin,
  )

  private val ma49Code =
    """|package ma49
       |object O { @example.RenameDef def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = { val z = O.f(1); z } }
       |""".stripMargin

  occurrences(
    "a method that a macro annotation renames",
    ma49Code,
    """|[0:8..0:12): ma49 <= ma49/
       |[1:7..1:8): O <= ma49/O.
       |[1:12..1:19): example => example/
       |[1:20..1:29): RenameDef => example/RenameDef#
       |[1:34..1:35): f <= ma49/O.f().
       |[1:36..1:37): x <= ma49/O.f$impl().(x)
       |[1:36..1:37): x <= ma49/O.f().(x)
       |[1:39..1:42): Int => scala/Int#
       |[1:52..1:53): y <= local0
       |[1:56..1:57): x => ma49/O.f$impl().(x)
       |[1:58..1:59): + => scala/Int#`+`(+4).
       |[1:63..1:64): y => local0
       |[2:7..2:8): U <= ma49/U.
       |[2:15..2:16): g <= ma49/U.g().
       |[2:25..2:26): z <= local1
       |[2:29..2:30): O => ma49/O.
       |[2:31..2:32): f => ma49/O.f().
       |[2:37..2:38): z => local1
       |""".stripMargin,
  )

  checkSection(
    "a method that a macro annotation renames: symbols",
    ma49Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |local1 => val local z: Int
       |  Int => scala/Int#
       |ma49/O. => final object O extends AnyRef { +2 decls }
       |  AnyRef => scala/AnyRef#
       |ma49/O.f$impl(). => method f$impl(x: Int): Int
       |  x => ma49/O.f$impl().(x)
       |  Int => scala/Int#
       |ma49/O.f$impl().(x) => param x: Int
       |  Int => scala/Int#
       |ma49/O.f(). => method f(x: Int): Int
       |  x => ma49/O.f().(x)
       |  Int => scala/Int#
       |ma49/O.f().(x) => param x: Int
       |  Int => scala/Int#
       |ma49/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma49/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  private val ma50Code =
    """|package ma50
       |@example.RenameDefs class C { def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = { val z = new C().f(1); z } }
       |""".stripMargin

  occurrences(
    "a method of a class that a macro annotation renames",
    ma50Code,
    """|[0:8..0:12): ma50 <= ma50/
       |[1:1..1:8): example => example/
       |[1:9..1:19): RenameDefs => example/RenameDefs#
       |[1:26..1:27): C <= ma50/C#
       |[1:28..1:28):  <= ma50/C#`<init>`().
       |[1:34..1:35): f <= ma50/C#f().
       |[1:36..1:37): x <= ma50/C#f$impl().(x)
       |[1:36..1:37): x <= ma50/C#f().(x)
       |[1:39..1:42): Int => scala/Int#
       |[1:52..1:53): y <= local0
       |[1:56..1:57): x => ma50/C#f$impl().(x)
       |[1:58..1:59): + => scala/Int#`+`(+4).
       |[1:63..1:64): y => local0
       |[2:7..2:8): U <= ma50/U.
       |[2:15..2:16): g <= ma50/U.g().
       |[2:25..2:26): z <= local1
       |[2:33..2:34): C => ma50/C#
       |[2:34..2:34):  => ma50/C#`<init>`().
       |[2:37..2:38): f => ma50/C#f().
       |[2:43..2:44): z => local1
       |""".stripMargin,
  )

  checkSection(
    "a method of a class that a macro annotation renames: symbols",
    ma50Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |local1 => val local z: Int
       |  Int => scala/Int#
       |ma50/C# => class C extends AnyRef { +3 decls }
       |  AnyRef => scala/AnyRef#
       |ma50/C#`<init>`(). => primary ctor <init>()
       |ma50/C#f$impl(). => method f$impl(x: Int): Int
       |  x => ma50/C#f$impl().(x)
       |  Int => scala/Int#
       |ma50/C#f$impl().(x) => param x: Int
       |  Int => scala/Int#
       |ma50/C#f(). => method f(x: Int): Int
       |  x => ma50/C#f().(x)
       |  Int => scala/Int#
       |ma50/C#f().(x) => param x: Int
       |  Int => scala/Int#
       |ma50/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma50/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  private val ma51Code =
    """|package ma51
       |@example.RenameDefs class C { def f(x: Int) = { val y = x + 1; y } }
       |object C
       |object U { def g = { val z = new C().f(1); z } }
       |""".stripMargin

  occurrences(
    "a method of a class with a companion that a macro annotation renames",
    ma51Code,
    """|[0:8..0:12): ma51 <= ma51/
       |[1:1..1:8): example => example/
       |[1:9..1:19): RenameDefs => example/RenameDefs#
       |[1:26..1:27): C <= ma51/C#
       |[1:28..1:28):  <= ma51/C#`<init>`().
       |[1:34..1:35): f <= ma51/C#f().
       |[1:36..1:37): x <= ma51/C#f$impl().(x)
       |[1:36..1:37): x <= ma51/C#f().(x)
       |[1:39..1:42): Int => scala/Int#
       |[1:52..1:53): y <= local0
       |[1:56..1:57): x => ma51/C#f$impl().(x)
       |[1:58..1:59): + => scala/Int#`+`(+4).
       |[1:63..1:64): y => local0
       |[2:7..2:8): C <= ma51/C.
       |[3:7..3:8): U <= ma51/U.
       |[3:15..3:16): g <= ma51/U.g().
       |[3:25..3:26): z <= local1
       |[3:33..3:34): C => ma51/C#
       |[3:34..3:34):  => ma51/C#`<init>`().
       |[3:37..3:38): f => ma51/C#f().
       |[3:43..3:44): z => local1
       |""".stripMargin,
  )

  checkSection(
    "a method of a class with a companion that a macro annotation renames: symbols",
    ma51Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |local1 => val local z: Int
       |  Int => scala/Int#
       |ma51/C# => class C extends AnyRef { +3 decls }
       |  AnyRef => scala/AnyRef#
       |ma51/C#`<init>`(). => primary ctor <init>()
       |ma51/C#f$impl(). => method f$impl(x: Int): Int
       |  x => ma51/C#f$impl().(x)
       |  Int => scala/Int#
       |ma51/C#f$impl().(x) => param x: Int
       |  Int => scala/Int#
       |ma51/C#f(). => method f(x: Int): Int
       |  x => ma51/C#f().(x)
       |  Int => scala/Int#
       |ma51/C#f().(x) => param x: Int
       |  Int => scala/Int#
       |ma51/C. => final object C extends AnyRef
       |  AnyRef => scala/AnyRef#
       |ma51/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma51/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  private val ma52Code =
    """|package ma52
       |object O { @example.RenameDef def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = O.f(x = 1) }
       |""".stripMargin

  occurrences(
    "a named argument of a method that a macro annotation renames",
    ma52Code,
    """|[0:8..0:12): ma52 <= ma52/
       |[1:7..1:8): O <= ma52/O.
       |[1:12..1:19): example => example/
       |[1:20..1:29): RenameDef => example/RenameDef#
       |[1:34..1:35): f <= ma52/O.f().
       |[1:36..1:37): x <= ma52/O.f$impl().(x)
       |[1:36..1:37): x <= ma52/O.f().(x)
       |[1:39..1:42): Int => scala/Int#
       |[1:52..1:53): y <= local0
       |[1:56..1:57): x => ma52/O.f$impl().(x)
       |[1:58..1:59): + => scala/Int#`+`(+4).
       |[1:63..1:64): y => local0
       |[2:7..2:8): U <= ma52/U.
       |[2:15..2:16): g <= ma52/U.g().
       |[2:19..2:20): O => ma52/O.
       |[2:21..2:22): f => ma52/O.f().
       |[2:23..2:24): x => ma52/O.f().(x)
       |""".stripMargin,
  )

  checkSection(
    "a named argument of a method that a macro annotation renames: symbols",
    ma52Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |ma52/O. => final object O extends AnyRef { +2 decls }
       |  AnyRef => scala/AnyRef#
       |ma52/O.f$impl(). => method f$impl(x: Int): Int
       |  x => ma52/O.f$impl().(x)
       |  Int => scala/Int#
       |ma52/O.f$impl().(x) => param x: Int
       |  Int => scala/Int#
       |ma52/O.f(). => method f(x: Int): Int
       |  x => ma52/O.f().(x)
       |  Int => scala/Int#
       |ma52/O.f().(x) => param x: Int
       |  Int => scala/Int#
       |ma52/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma52/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  private val ma53Code =
    """|package ma53
       |object O { @example.RenameDefCopyFirst def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = O.f(x = 1) }
       |""".stripMargin

  occurrences(
    "a method that a macro annotation renames, the renamed copy first",
    ma53Code,
    """|[0:8..0:12): ma53 <= ma53/
       |[1:7..1:8): O <= ma53/O.
       |[1:12..1:19): example => example/
       |[1:20..1:38): RenameDefCopyFirst => example/RenameDefCopyFirst#
       |[1:43..1:44): f <= ma53/O.f().
       |[1:45..1:46): x <= ma53/O.f$impl().(x)
       |[1:45..1:46): x <= ma53/O.f().(x)
       |[1:48..1:51): Int => scala/Int#
       |[1:61..1:62): y <= local0
       |[1:65..1:66): x => ma53/O.f$impl().(x)
       |[1:67..1:68): + => scala/Int#`+`(+4).
       |[1:72..1:73): y => local0
       |[2:7..2:8): U <= ma53/U.
       |[2:15..2:16): g <= ma53/U.g().
       |[2:19..2:20): O => ma53/O.
       |[2:21..2:22): f => ma53/O.f().
       |[2:23..2:24): x => ma53/O.f().(x)
       |""".stripMargin,
  )

  checkSection(
    "a method that a macro annotation renames, the renamed copy first: symbols",
    ma53Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |ma53/O. => final object O extends AnyRef { +2 decls }
       |  AnyRef => scala/AnyRef#
       |ma53/O.f$impl(). => method f$impl(x: Int): Int
       |  x => ma53/O.f$impl().(x)
       |  Int => scala/Int#
       |ma53/O.f$impl().(x) => param x: Int
       |  Int => scala/Int#
       |ma53/O.f(). => method f(x: Int): Int
       |  x => ma53/O.f().(x)
       |  Int => scala/Int#
       |ma53/O.f().(x) => param x: Int
       |  Int => scala/Int#
       |ma53/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma53/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  private val ma54Code =
    """|package ma54
       |object O { @example.PrependForwarder def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = O.f(x = 1) }
       |""".stripMargin

  occurrences(
    "a method that a macro annotation forwards to, the forwarder first",
    ma54Code,
    """|[0:8..0:12): ma54 <= ma54/
       |[1:7..1:8): O <= ma54/O.
       |[1:12..1:19): example => example/
       |[1:20..1:36): PrependForwarder => example/PrependForwarder#
       |[1:41..1:42): f <= ma54/O.f().
       |[1:43..1:44): x <= ma54/O.f$fwd().(x)
       |[1:43..1:44): x <= ma54/O.f().(x)
       |[1:46..1:49): Int => scala/Int#
       |[1:59..1:60): y <= local0
       |[1:63..1:64): x => ma54/O.f().(x)
       |[1:65..1:66): + => scala/Int#`+`(+4).
       |[1:70..1:71): y => local0
       |[2:7..2:8): U <= ma54/U.
       |[2:15..2:16): g <= ma54/U.g().
       |[2:19..2:20): O => ma54/O.
       |[2:21..2:22): f => ma54/O.f().
       |[2:23..2:24): x => ma54/O.f().(x)
       |""".stripMargin,
  )

  checkSection(
    "a method that a macro annotation forwards to, the forwarder first: symbols",
    ma54Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |ma54/O. => final object O extends AnyRef { +2 decls }
       |  AnyRef => scala/AnyRef#
       |ma54/O.f$fwd(). => method f$fwd(x: Int): Int
       |  x => ma54/O.f$fwd().(x)
       |  Int => scala/Int#
       |ma54/O.f$fwd().(x) => param x: Int
       |  Int => scala/Int#
       |ma54/O.f(). => method f(x: Int): Int
       |  x => ma54/O.f().(x)
       |  Int => scala/Int#
       |ma54/O.f().(x) => param x: Int
       |  Int => scala/Int#
       |ma54/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma54/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  private val ma55Code =
    """|package ma55
       |object O { @example.AppendForwarder def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = O.f(x = 1) }
       |""".stripMargin

  occurrences(
    "a method that a macro annotation forwards to, the forwarder after it",
    ma55Code,
    """|[0:8..0:12): ma55 <= ma55/
       |[1:7..1:8): O <= ma55/O.
       |[1:12..1:19): example => example/
       |[1:20..1:35): AppendForwarder => example/AppendForwarder#
       |[1:40..1:41): f <= ma55/O.f().
       |[1:42..1:43): x <= ma55/O.f$fwd().(x)
       |[1:42..1:43): x <= ma55/O.f().(x)
       |[1:45..1:48): Int => scala/Int#
       |[1:58..1:59): y <= local0
       |[1:62..1:63): x => ma55/O.f().(x)
       |[1:64..1:65): + => scala/Int#`+`(+4).
       |[1:69..1:70): y => local0
       |[2:7..2:8): U <= ma55/U.
       |[2:15..2:16): g <= ma55/U.g().
       |[2:19..2:20): O => ma55/O.
       |[2:21..2:22): f => ma55/O.f().
       |[2:23..2:24): x => ma55/O.f().(x)
       |""".stripMargin,
  )

  checkSection(
    "a method that a macro annotation forwards to, the forwarder after it: symbols",
    ma55Code,
    """|local0 => val local y: Int
       |  Int => scala/Int#
       |ma55/O. => final object O extends AnyRef { +2 decls }
       |  AnyRef => scala/AnyRef#
       |ma55/O.f$fwd(). => method f$fwd(x: Int): Int
       |  x => ma55/O.f$fwd().(x)
       |  Int => scala/Int#
       |ma55/O.f$fwd().(x) => param x: Int
       |  Int => scala/Int#
       |ma55/O.f(). => method f(x: Int): Int
       |  x => ma55/O.f().(x)
       |  Int => scala/Int#
       |ma55/O.f().(x) => param x: Int
       |  Int => scala/Int#
       |ma55/U. => final object U extends AnyRef { +1 decls }
       |  AnyRef => scala/AnyRef#
       |ma55/U.g(). => method g: Int
       |  Int => scala/Int#
       |""".stripMargin,
    "Symbols",
  )

  occurrences(
    "a local method that a macro annotation renames",
    """|package ma56
       |object U { def g = { @example.RenameDef def f(x: Int) = x + 1; f(x = 2) } }
       |""".stripMargin,
    """|[0:8..0:12): ma56 <= ma56/
       |[1:7..1:8): U <= ma56/U.
       |[1:15..1:16): g <= ma56/U.g().
       |[1:22..1:29): example => example/
       |[1:30..1:39): RenameDef => example/RenameDef#
       |[1:44..1:45): f <= local0
       |[1:46..1:47): x <= local1
       |[1:46..1:47): x <= local3
       |[1:49..1:52): Int => scala/Int#
       |[1:56..1:57): x => local3
       |[1:58..1:59): + => scala/Int#`+`(+4).
       |[1:63..1:64): f => local0
       |[1:65..1:66): x => local1
       |""".stripMargin,
  )

  occurrences(
    "a method with a local method and a lambda that a macro annotation renames",
    """|package ma57
       |object O {
       |  @example.RenameDef def f(x: Int) = { def g(y: Int) = y + x; Option(1).map(z => g(z)).get }
       |}
       |""".stripMargin,
    """|[0:8..0:12): ma57 <= ma57/
       |[1:7..1:8): O <= ma57/O.
       |[2:3..2:10): example => example/
       |[2:11..2:20): RenameDef => example/RenameDef#
       |[2:25..2:26): f <= ma57/O.f().
       |[2:27..2:28): x <= ma57/O.f$impl().(x)
       |[2:27..2:28): x <= ma57/O.f().(x)
       |[2:30..2:33): Int => scala/Int#
       |[2:43..2:44): g <= local0
       |[2:45..2:46): y <= local1
       |[2:48..2:51): Int => scala/Int#
       |[2:55..2:56): y => local1
       |[2:57..2:58): + => scala/Int#`+`(+4).
       |[2:59..2:60): x => ma57/O.f$impl().(x)
       |[2:62..2:68): Option => scala/Option.
       |[2:72..2:75): map => scala/Option#map().
       |[2:76..2:77): z <= local2
       |[2:81..2:82): g => local0
       |[2:83..2:84): z => local2
       |[2:87..2:90): get => scala/Option#get().
       |""".stripMargin,
  )

  occurrences(
    "a method with a type parameter that a macro annotation renames",
    """|package ma58
       |object O { @example.RenameGenericDef def f[T](x: T): Option[T] = Option[T](x) }
       |object U { def g = O.f[Int](x = 1) }
       |""".stripMargin,
    """|[0:8..0:12): ma58 <= ma58/
       |[1:7..1:8): O <= ma58/O.
       |[1:12..1:19): example => example/
       |[1:20..1:36): RenameGenericDef => example/RenameGenericDef#
       |[1:41..1:42): f <= ma58/O.f().
       |[1:43..1:44): T <= ma58/O.f$impl().[T]
       |[1:43..1:44): T <= ma58/O.f().[T]
       |[1:46..1:47): x <= ma58/O.f$impl().(x)
       |[1:46..1:47): x <= ma58/O.f().(x)
       |[1:49..1:50): T => ma58/O.f().[T]
       |[1:53..1:59): Option => scala/Option#
       |[1:60..1:61): T => ma58/O.f$impl().[T]
       |[1:65..1:71): Option => scala/Option.
       |[1:72..1:73): T => ma58/O.f$impl().[T]
       |[1:75..1:76): x => ma58/O.f$impl().(x)
       |[2:7..2:8): U <= ma58/U.
       |[2:15..2:16): g <= ma58/U.g().
       |[2:19..2:20): O => ma58/O.
       |[2:21..2:22): f => ma58/O.f().
       |[2:23..2:26): Int => scala/Int#
       |[2:28..2:29): x => ma58/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    "a named argument of a forwarder that a macro annotation adds first",
    """|package ma59
       |object O { @example.PrependForwarder def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = O.f$fwd(x = 1) }
       |""".stripMargin,
    """|[0:8..0:12): ma59 <= ma59/
       |[1:7..1:8): O <= ma59/O.
       |[1:12..1:19): example => example/
       |[1:20..1:36): PrependForwarder => example/PrependForwarder#
       |[1:41..1:42): f <= ma59/O.f().
       |[1:43..1:44): x <= ma59/O.f$fwd().(x)
       |[1:43..1:44): x <= ma59/O.f().(x)
       |[1:46..1:49): Int => scala/Int#
       |[1:59..1:60): y <= local0
       |[1:63..1:64): x => ma59/O.f().(x)
       |[1:65..1:66): + => scala/Int#`+`(+4).
       |[1:70..1:71): y => local0
       |[2:7..2:8): U <= ma59/U.
       |[2:15..2:16): g <= ma59/U.g().
       |[2:19..2:20): O => ma59/O.
       |[2:21..2:26): f$fwd => ma59/O.f$fwd().
       |[2:27..2:28): x => ma59/O.f$fwd().(x)
       |""".stripMargin,
  )

  occurrences(
    "a named argument of a forwarder that a macro annotation adds after the method",
    """|package ma60
       |object O { @example.AppendForwarder def f(x: Int) = { val y = x + 1; y } }
       |object U { def g = O.f$fwd(x = 1) }
       |""".stripMargin,
    """|[0:8..0:12): ma60 <= ma60/
       |[1:7..1:8): O <= ma60/O.
       |[1:12..1:19): example => example/
       |[1:20..1:35): AppendForwarder => example/AppendForwarder#
       |[1:40..1:41): f <= ma60/O.f().
       |[1:42..1:43): x <= ma60/O.f$fwd().(x)
       |[1:42..1:43): x <= ma60/O.f().(x)
       |[1:45..1:48): Int => scala/Int#
       |[1:58..1:59): y <= local0
       |[1:62..1:63): x => ma60/O.f().(x)
       |[1:64..1:65): + => scala/Int#`+`(+4).
       |[1:69..1:70): y => local0
       |[2:7..2:8): U <= ma60/U.
       |[2:15..2:16): g <= ma60/U.g().
       |[2:19..2:20): O => ma60/O.
       |[2:21..2:26): f$fwd => ma60/O.f$fwd().
       |[2:27..2:28): x => ma60/O.f$fwd().(x)
       |""".stripMargin,
  )

  occurrences(
    "a rebuilt method with an implicit parameter that has a default",
    """|package ma61
       |object O { @example.RebuildDef def f(x: Int)(implicit y: Int = 0) = x + y }
       |object U { def g = O.f(1) }
       |""".stripMargin,
    """|[0:8..0:12): ma61 <= ma61/
       |[1:7..1:8): O <= ma61/O.
       |[1:12..1:19): example => example/
       |[1:20..1:30): RebuildDef => example/RebuildDef#
       |[1:35..1:36): f <= ma61/O.f().
       |[1:37..1:38): x <= ma61/O.f().(x)
       |[1:40..1:43): Int => scala/Int#
       |[1:54..1:55): y <= ma61/O.f().(y)
       |[1:57..1:60): Int => scala/Int#
       |[1:68..1:69): x => ma61/O.f().(x)
       |[1:70..1:71): + => scala/Int#`+`(+4).
       |[1:72..1:73): y => ma61/O.f().(y)
       |[2:7..2:8): U <= ma61/U.
       |[2:15..2:16): g <= ma61/U.g().
       |[2:19..2:20): O => ma61/O.
       |[2:21..2:22): f => ma61/O.f().
       |""".stripMargin,
  )

  occurrences(
    "a method that a macro annotation renames, its body wrapped",
    """|package ma62
       |object O { @example.RenameDefWrapped def f(x: Int) = x + 1 }
       |object U { def g = O.f(x = 1) }
       |""".stripMargin,
    """|[0:8..0:12): ma62 <= ma62/
       |[1:7..1:8): O <= ma62/O.
       |[1:12..1:19): example => example/
       |[1:20..1:36): RenameDefWrapped => example/RenameDefWrapped#
       |[1:41..1:42): f <= ma62/O.f().
       |[1:43..1:44): x <= ma62/O.f$impl().(x)
       |[1:43..1:44): x <= ma62/O.f().(x)
       |[1:46..1:49): Int => scala/Int#
       |[1:53..1:54): x => ma62/O.f$impl().(x)
       |[1:55..1:56): + => scala/Int#`+`(+4).
       |[2:7..2:8): U <= ma62/U.
       |[2:15..2:16): g <= ma62/U.g().
       |[2:19..2:20): O => ma62/O.
       |[2:21..2:22): f => ma62/O.f().
       |[2:23..2:24): x => ma62/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    "constructor parameters that a macro annotation copies to a companion method",
    """|package ma63
       |@example.CompanionApply class B[T](t: T)
       |object U { def g = B(t = 1) }
       |""".stripMargin,
    """|[0:8..0:12): ma63 <= ma63/
       |[1:1..1:8): example => example/
       |[1:9..1:23): CompanionApply => example/CompanionApply#
       |[1:30..1:31): B <= ma63/B#
       |[1:32..1:33): T <= ma63/B#[T]
       |[1:32..1:33): T <= ma63/B.apply().[T]
       |[1:34..1:34):  <= ma63/B#`<init>`().
       |[1:35..1:36): t <= ma63/B#`<init>`().(t)
       |[1:35..1:36): t <= ma63/B#t.
       |[1:35..1:36): t <= ma63/B.apply().(t)
       |[1:38..1:39): T => ma63/B#[T]
       |[2:7..2:8): U <= ma63/U.
       |[2:15..2:16): g <= ma63/U.g().
       |[2:19..2:20): B => ma63/B.
       |[2:21..2:22): t => ma63/B.apply().(t)
       |""".stripMargin,
  )

  occurrences(
    "a case class whose methods a macro annotation renames",
    """|package ma64
       |@example.RenameDefs case class C(a: Int) { def f(x: Int) = x + a }
       |object U { def g = C(a = 1).copy(a = 2).f(x = 3) }
       |""".stripMargin,
    """|[0:8..0:12): ma64 <= ma64/
       |[1:1..1:8): example => example/
       |[1:9..1:19): RenameDefs => example/RenameDefs#
       |[1:31..1:32): C <= ma64/C#
       |[1:32..1:32):  <= ma64/C#`<init>`().
       |[1:33..1:34): a <= ma64/C#`<init>`().(a)
       |[1:33..1:34): a <= ma64/C#a.
       |[1:36..1:39): Int => scala/Int#
       |[1:47..1:48): f <= ma64/C#f().
       |[1:49..1:50): x <= ma64/C#f$impl().(x)
       |[1:49..1:50): x <= ma64/C#f().(x)
       |[1:52..1:55): Int => scala/Int#
       |[1:59..1:60): x => ma64/C#f$impl().(x)
       |[1:61..1:62): + => scala/Int#`+`(+4).
       |[1:63..1:64): a => ma64/C#a.
       |[2:7..2:8): U <= ma64/U.
       |[2:15..2:16): g <= ma64/U.g().
       |[2:19..2:20): C => ma64/C.
       |[2:21..2:22): a => ma64/C.apply().(a)
       |[2:28..2:32): copy => ma64/C#copy().
       |[2:33..2:34): a => ma64/C#copy().(a)
       |[2:40..2:41): f => ma64/C#f().
       |[2:42..2:43): x => ma64/C#f().(x)
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound that a macro annotation renames",
    """|package ma65
       |object O { @example.RenameGenericDef def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma65 <= ma65/
       |[1:7..1:8): O <= ma65/O.
       |[1:12..1:19): example => example/
       |[1:20..1:36): RenameGenericDef => example/RenameGenericDef#
       |[1:41..1:42): f <= ma65/O.f().
       |[1:43..1:44): T <= ma65/O.f$impl().[T]
       |[1:43..1:44): T <= ma65/O.f().[T]
       |[1:46..1:46):  <= ma65/O.f().(evidence$1)
       |[1:46..1:54): Ordering => scala/package.Ordering#
       |[1:56..1:57): x <= ma65/O.f$impl().(x)
       |[1:56..1:57): x <= ma65/O.f().(x)
       |[1:59..1:60): T => ma65/O.f().[T]
       |[1:64..1:65): x => ma65/O.f$impl().(x)
       |""".stripMargin,
  )

  occurrences(
    "a method with a for that a macro annotation renames",
    """|package ma66
       |object O { @example.RenameDef def f(xs: List[Int]) = for (a <- xs if a > 0) yield a }
       |""".stripMargin,
    """|[0:8..0:12): ma66 <= ma66/
       |[1:7..1:8): O <= ma66/O.
       |[1:12..1:19): example => example/
       |[1:20..1:29): RenameDef => example/RenameDef#
       |[1:34..1:35): f <= ma66/O.f().
       |[1:36..1:38): xs <= ma66/O.f$impl().(xs)
       |[1:36..1:38): xs <= ma66/O.f().(xs)
       |[1:40..1:44): List => scala/package.List#
       |[1:45..1:48): Int => scala/Int#
       |[1:58..1:59): a <= local0
       |[1:63..1:65): xs => ma66/O.f$impl().(xs)
       |[1:69..1:70): a => local0
       |[1:71..1:72): > => scala/Int#`>`(+3).
       |[1:82..1:83): a => local0
       |""".stripMargin,
  )

  occurrences(
    "a rebuilt method with a default that refers to a parameter",
    """|package ma67
       |object O { @example.RebuildDef def f(x: Int)(y: Int = x) = x + y }
       |object U { def g = O.f(1)() }
       |""".stripMargin,
    """|[0:8..0:12): ma67 <= ma67/
       |[1:7..1:8): O <= ma67/O.
       |[1:12..1:19): example => example/
       |[1:20..1:30): RebuildDef => example/RebuildDef#
       |[1:35..1:36): f <= ma67/O.f().
       |[1:37..1:38): x <= ma67/O.f().(x)
       |[1:40..1:43): Int => scala/Int#
       |[1:45..1:46): y <= ma67/O.f().(y)
       |[1:48..1:51): Int => scala/Int#
       |[1:54..1:55): x => ma67/O.f().(x)
       |[1:59..1:60): x => ma67/O.f().(x)
       |[1:61..1:62): + => scala/Int#`+`(+4).
       |[1:63..1:64): y => ma67/O.f().(y)
       |[2:7..2:8): U <= ma67/U.
       |[2:15..2:16): g <= ma67/U.g().
       |[2:19..2:20): O => ma67/O.
       |[2:21..2:22): f => ma67/O.f().
       |""".stripMargin,
  )

  occurrences(
    "a method with a default that refers to a parameter",
    """|package ma68
       |object O { def f(x: Int)(y: Int = x) = x + y }
       |object U { def g = O.f(1)() }
       |""".stripMargin,
    """|[0:8..0:12): ma68 <= ma68/
       |[1:7..1:8): O <= ma68/O.
       |[1:15..1:16): f <= ma68/O.f().
       |[1:17..1:18): x <= ma68/O.f().(x)
       |[1:20..1:23): Int => scala/Int#
       |[1:25..1:26): y <= ma68/O.f().(y)
       |[1:28..1:31): Int => scala/Int#
       |[1:34..1:35): x => ma68/O.f().(x)
       |[1:39..1:40): x => ma68/O.f().(x)
       |[1:41..1:42): + => scala/Int#`+`(+4).
       |[1:43..1:44): y => ma68/O.f().(y)
       |[2:7..2:8): U <= ma68/U.
       |[2:15..2:16): g <= ma68/U.g().
       |[2:19..2:20): O => ma68/O.
       |[2:21..2:22): f => ma68/O.f().
       |""".stripMargin,
  )

  occurrences(
    """|package ma31
       |@deprecated(since = "1") class N
       |object N
       |""".stripMargin,
    """|[0:8..0:12): ma31 <= ma31/
       |[1:1..1:11): deprecated => scala/deprecated#
       |[1:11..1:11):  => scala/deprecated#`<init>`().
       |[1:12..1:17): since => scala/deprecated#`<init>`().(since)
       |[1:31..1:32): N <= ma31/N#
       |[1:32..1:32):  <= ma31/N#`<init>`().
       |[2:7..2:8): N <= ma31/N.
       |""".stripMargin,
  )

  occurrences(
    """|package ma32
       |object O { @deprecated("m", "1") def g = 1; @deprecated(since = "1") val v = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma32 <= ma32/
       |[1:7..1:8): O <= ma32/O.
       |[1:12..1:22): deprecated => scala/deprecated#
       |[1:22..1:22):  => scala/deprecated#`<init>`().
       |[1:37..1:38): g <= ma32/O.g().
       |[1:45..1:55): deprecated => scala/deprecated#
       |[1:55..1:55):  => scala/deprecated#`<init>`().
       |[1:56..1:61): since => scala/deprecated#`<init>`().(since)
       |[1:73..1:74): v <= ma32/O.v.
       |""".stripMargin,
  )

  occurrences(
    """|package ma33
       |object O { type dep = scala.deprecated; @dep(since = "1") class N; object N }
       |""".stripMargin,
    """|[0:8..0:12): ma33 <= ma33/
       |[1:7..1:8): O <= ma33/O.
       |[1:16..1:19): dep <= ma33/O.dep#
       |[1:22..1:27): scala => scala/
       |[1:28..1:38): deprecated => scala/deprecated#
       |[1:41..1:44): dep => scala/deprecated#
       |[1:44..1:44):  => scala/deprecated#`<init>`().
       |[1:45..1:50): since => scala/deprecated#`<init>`().(since)
       |[1:64..1:65): N <= ma33/O.N#
       |[1:65..1:65):  <= ma33/O.N#`<init>`().
       |[1:74..1:75): N <= ma33/O.N.
       |""".stripMargin,
  )

  occurrences(
    """|package ma34
       |class ann(a: Int = 1, b: Int = 2) extends scala.annotation.StaticAnnotation
       |@ann(b = 3) class N
       |object N
       |""".stripMargin,
    """|[0:8..0:12): ma34 <= ma34/
       |[1:6..1:9): ann <= ma34/ann#
       |[1:9..1:9):  <= ma34/ann#`<init>`().
       |[1:10..1:11): a <= ma34/ann#`<init>`().(a)
       |[1:10..1:11): a <= ma34/ann#a.
       |[1:13..1:16): Int => scala/Int#
       |[1:22..1:23): b <= ma34/ann#`<init>`().(b)
       |[1:22..1:23): b <= ma34/ann#b.
       |[1:25..1:28): Int => scala/Int#
       |[1:42..1:47): scala => scala/
       |[1:48..1:58): annotation => scala/annotation/
       |[1:59..1:75): StaticAnnotation => scala/annotation/StaticAnnotation#
       |[1:75..1:75):  => scala/annotation/Annotation#`<init>`().
       |[2:1..2:4): ann => ma34/ann#
       |[2:4..2:4):  => ma34/ann#`<init>`().
       |[2:5..2:6): b => ma34/ann#`<init>`().(b)
       |[2:18..2:19): N <= ma34/N#
       |[2:19..2:19):  <= ma34/N#`<init>`().
       |[3:7..3:8): N <= ma34/N.
       |""".stripMargin,
  )

  occurrences(
    """|package ma35
       |class A(@example.KeepParamOwner a: Int)
       |""".stripMargin,
    """|[0:8..0:12): ma35 <= ma35/
       |[1:6..1:7): A <= ma35/A#
       |[1:7..1:7):  <= ma35/A#`<init>`().
       |[1:9..1:16): example => example/
       |[1:17..1:31): KeepParamOwner => example/KeepParamOwner#
       |[1:32..1:33): a <= ma35/A#`<init>`().(a)
       |[1:32..1:33): a <= ma35/A#a.
       |[1:35..1:38): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    """|package ma36
       |class B[@example.KeepParamOwner T]
       |""".stripMargin,
    """|[0:8..0:12): ma36 <= ma36/
       |[1:6..1:7): B <= ma36/B#
       |[1:9..1:16): example => example/
       |[1:17..1:31): KeepParamOwner => example/KeepParamOwner#
       |[1:32..1:33): T <= ma36/B#[T]
       |[1:34..1:34):  <= ma36/B#`<init>`().
       |""".stripMargin,
  )

  occurrences(
    """|package ma37
       |object O { def f(@example.KeepParamOwner s: String) = s }
       |""".stripMargin,
    """|[0:8..0:12): ma37 <= ma37/
       |[1:7..1:8): O <= ma37/O.
       |[1:15..1:16): f <= ma37/O.f().
       |[1:18..1:25): example => example/
       |[1:26..1:40): KeepParamOwner => example/KeepParamOwner#
       |[1:41..1:42): s <= ma37/O.f().(s)
       |[1:44..1:50): String => scala/Predef.String#
       |[1:54..1:55): s => ma37/O.f().(s)
       |""".stripMargin,
  )

  occurrences(
    """|package ma38
       |trait T[@example.KeepParamOwner X]
       |""".stripMargin,
    """|[0:8..0:12): ma38 <= ma38/
       |[1:6..1:7): T <= ma38/T#
       |[1:9..1:16): example => example/
       |[1:17..1:31): KeepParamOwner => example/KeepParamOwner#
       |[1:32..1:33): X <= ma38/T#[X]
       |""".stripMargin,
  )

  occurrences(
    """|package ma39
       |object O { def f[@example.KeepParamOwner X](x: X) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma39 <= ma39/
       |[1:7..1:8): O <= ma39/O.
       |[1:15..1:16): f <= ma39/O.f().
       |[1:18..1:25): example => example/
       |[1:26..1:40): KeepParamOwner => example/KeepParamOwner#
       |[1:41..1:42): X <= ma39/O.f().[X]
       |[1:44..1:45): x <= ma39/O.f().(x)
       |[1:47..1:48): X => ma39/O.f().[X]
       |[1:52..1:53): x => ma39/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    """|package ma40
       |object O { type dep = scala.deprecated; class N(@dep(since = "1") a: Int) }
       |""".stripMargin,
    """|[0:8..0:12): ma40 <= ma40/
       |[1:7..1:8): O <= ma40/O.
       |[1:16..1:19): dep <= ma40/O.dep#
       |[1:22..1:27): scala => scala/
       |[1:28..1:38): deprecated => scala/deprecated#
       |[1:46..1:47): N <= ma40/O.N#
       |[1:47..1:47):  <= ma40/O.N#`<init>`().
       |[1:49..1:52): dep => scala/deprecated#
       |[1:52..1:52):  => scala/deprecated#`<init>`().
       |[1:53..1:58): since => scala/deprecated#`<init>`().(since)
       |[1:66..1:67): a <= ma40/O.N#`<init>`().(a)
       |[1:66..1:67): a <= ma40/O.N#a.
       |[1:69..1:72): Int => scala/Int#
       |""".stripMargin,
  )

  // another file of the run declares the package first, at an offset within the annottee
  occurrences(
    Seq(
      """|/* Copyright 2026 */
         |package ma41
         |class Other
         |""".stripMargin,
    ),
    """|package ma41
       |@org.scalameta.data.data
       |class A(a: Int)
       |object A { val w = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma41 <= ma41/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): A <= ma41/A#
       |[2:7..2:7):  <= ma41/A#`<init>`().
       |[2:8..2:9): a <= ma41/A#`<init>`().(a)
       |[2:8..2:9): a <= ma41/A#a.
       |[2:11..2:14): Int => scala/Int#
       |[3:7..3:8): A <= ma41/A.
       |[3:15..3:16): w <= ma41/A.w.
       |""".stripMargin,
  )

  occurrences(
    Seq(
      """|/* Copyright 2026 */
         |package ma42
         |class Other
         |""".stripMargin,
    ),
    """|package ma42
       |@example.RebuildDefs object O { def f(x: Int) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma42 <= ma42/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:28..1:29): O <= ma42/O.
       |[1:36..1:37): f <= ma42/O.f().
       |[1:38..1:39): x <= ma42/O.f().(x)
       |[1:41..1:44): Int => scala/Int#
       |[1:48..1:49): x => ma42/O.f().(x)
       |""".stripMargin,
  )

  // the file of ma41 without the other file
  occurrences(
    """|package ma43
       |@org.scalameta.data.data
       |class A(a: Int)
       |object A { val w = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma43 <= ma43/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[2:6..2:7): A <= ma43/A#
       |[2:7..2:7):  <= ma43/A#`<init>`().
       |[2:8..2:9): a <= ma43/A#`<init>`().(a)
       |[2:8..2:9): a <= ma43/A#a.
       |[2:11..2:14): Int => scala/Int#
       |[3:7..3:8): A <= ma43/A.
       |[3:15..3:16): w <= ma43/A.w.
       |""".stripMargin,
  )

  // paradise rejects a case class annottee with a context bound
  if (ScalaVersion.is213) occurrences(
    """|package ma44
       |@example.KeepClass case class B[T: Ordering](t: T)
       |""".stripMargin,
    """|[0:8..0:12): ma44 <= ma44/
       |[1:1..1:8): example => example/
       |[1:9..1:18): KeepClass => example/KeepClass#
       |[1:30..1:31): B <= ma44/B#
       |[1:32..1:33): T <= ma44/B#[T]
       |[1:35..1:35):  <= ma44/B#`<init>`().(evidence$1)
       |[1:35..1:35):  <= ma44/B#evidence$1.
       |[1:35..1:43): Ordering => scala/package.Ordering#
       |[1:44..1:44):  <= ma44/B#`<init>`().
       |[1:45..1:46): t <= ma44/B#`<init>`().(t)
       |[1:45..1:46): t <= ma44/B#t.
       |[1:48..1:49): T => ma44/B#[T]
       |""".stripMargin,
  )

  // the class of ma44 without the annotation
  occurrences(
    """|package ma45
       |case class B[T: Ordering](t: T)
       |""".stripMargin,
    """|[0:8..0:12): ma45 <= ma45/
       |[1:11..1:12): B <= ma45/B#
       |[1:13..1:14): T <= ma45/B#[T]
       |[1:16..1:16):  <= ma45/B#`<init>`().(evidence$1)
       |[1:16..1:16):  <= ma45/B#evidence$1.
       |[1:16..1:24): Ordering => scala/package.Ordering#
       |[1:26..1:27): t <= ma45/B#`<init>`().(t)
       |[1:26..1:27): t <= ma45/B#t.
       |[1:29..1:30): T => ma45/B#[T]
       |""".stripMargin,
  )

  occurrences(
    """|package ma46
       |object O { @example.RebuildDef def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma46 <= ma46/
       |[1:7..1:8): O <= ma46/O.
       |[1:12..1:19): example => example/
       |[1:20..1:30): RebuildDef => example/RebuildDef#
       |[1:35..1:36): f <= ma46/O.f().
       |[1:37..1:38): T <= ma46/O.f().[T]
       |[1:40..1:40):  <= ma46/O.f().(evidence$1)
       |[1:40..1:48): Ordering => scala/package.Ordering#
       |[1:50..1:51): x <= ma46/O.f().(x)
       |[1:53..1:54): T => ma46/O.f().[T]
       |[1:58..1:59): x => ma46/O.f().(x)
       |""".stripMargin,
  )

  // the method of ma46 without the annotation
  occurrences(
    """|package ma47
       |object O { def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma47 <= ma47/
       |[1:7..1:8): O <= ma47/O.
       |[1:15..1:16): f <= ma47/O.f().
       |[1:17..1:18): T <= ma47/O.f().[T]
       |[1:20..1:20):  <= ma47/O.f().(evidence$1)
       |[1:20..1:28): Ordering => scala/package.Ordering#
       |[1:30..1:31): x <= ma47/O.f().(x)
       |[1:33..1:34): T => ma47/O.f().[T]
       |[1:38..1:39): x => ma47/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    """|package ma48
       |@example.RebuildDefs class K { var n = 0; def inc() = n += 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma48 <= ma48/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): K <= ma48/K#
       |[1:29..1:29):  <= ma48/K#`<init>`().
       |[1:35..1:36): n <= ma48/K#n().
       |[1:46..1:49): inc <= ma48/K#inc().
       |[1:54..1:55): n => ma48/K#`n_=`().
       |[1:54..1:55): n => ma48/K#n().
       |[1:56..1:58): += => scala/Int#`+`(+4).
       |""".stripMargin,
  )

  occurrences(
    """|package ma69
       |@example.AddMember object O { def f = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma69 <= ma69/
       |[1:1..1:8): example => example/
       |[1:9..1:18): AddMember => example/AddMember#
       |[1:26..1:27): O <= ma69/O.
       |[1:34..1:35): f <= ma69/O.f().
       |""".stripMargin,
  )

  // the call of `example.AnonymousExpansion` that `example.AddMember` adds, in the source
  occurrences(
    """|package ma70
       |object O { def call = example.AnonymousExpansion() }
       |""".stripMargin,
    """|[0:8..0:12): ma70 <= ma70/
       |[1:7..1:8): O <= ma70/O.
       |[1:15..1:19): call <= ma70/O.call().
       |[1:22..1:29): example => example/
       |[1:30..1:48): AnonymousExpansion => example/AnonymousExpansion.
       |""".stripMargin,
  )

  // written classes in an annottee that the annotation expands to one definition
  occurrences(
    """|package ma71
       |@example.AddMember object O {
       |  val v = new AnyRef { def w = 1 }
       |  val p: PartialFunction[Int, Int] = { case 1 => 2 }
       |}
       |""".stripMargin,
    """|[0:8..0:12): ma71 <= ma71/
       |[1:1..1:8): example => example/
       |[1:9..1:18): AddMember => example/AddMember#
       |[1:26..1:27): O <= ma71/O.
       |[2:6..2:7): v <= ma71/O.v.
       |[2:14..2:14):  <= local0
       |[2:14..2:20): AnyRef => scala/AnyRef#
       |[2:20..2:20):  => java/lang/Object#`<init>`().
       |[2:27..2:28): w <= local1
       |[3:6..3:7): p <= ma71/O.p.
       |[3:9..3:24): PartialFunction => scala/PartialFunction#
       |[3:25..3:28): Int => scala/Int#
       |[3:30..3:33): Int => scala/Int#
       |[3:37..3:37):  <= local2
       |""".stripMargin,
  )

  // a written SAM lambda in an annottee that the annotation expands to one definition
  occurrences(
    """|package ma72
       |@example.AddMember object O { val r: Runnable = () => () }
       |""".stripMargin,
    """|[0:8..0:12): ma72 <= ma72/
       |[1:1..1:8): example => example/
       |[1:9..1:18): AddMember => example/AddMember#
       |[1:26..1:27): O <= ma72/O.
       |[1:34..1:35): r <= ma72/O.r.
       |[1:37..1:45): Runnable => java/lang/Runnable#
       |""".stripMargin,
  )

  occurrences(
    "a class with several bounds and an implicit clause that a macro annotation keeps",
    """|package ma73
       |@example.KeepClass class B[T: Ordering: Numeric, U <% Int](t: T, u: U)(implicit i: Int)
       |""".stripMargin,
    """|[0:8..0:12): ma73 <= ma73/
       |[1:1..1:8): example => example/
       |[1:9..1:18): KeepClass => example/KeepClass#
       |[1:25..1:26): B <= ma73/B#
       |[1:27..1:28): T <= ma73/B#[T]
       |[1:30..1:30):  <= ma73/B#`<init>`().(evidence$1)
       |[1:30..1:30):  <= ma73/B#evidence$1.
       |[1:30..1:38): Ordering => scala/package.Ordering#
       |[1:40..1:40):  <= ma73/B#`<init>`().(evidence$2)
       |[1:40..1:40):  <= ma73/B#evidence$2.
       |[1:40..1:47): Numeric => scala/package.Numeric#
       |[1:49..1:50): U <= ma73/B#[U]
       |[1:54..1:54):  <= ma73/B#`<init>`().(evidence$3)
       |[1:54..1:54):  <= ma73/B#evidence$3.
       |[1:54..1:57): Int => scala/Int#
       |[1:58..1:58):  <= ma73/B#`<init>`().
       |[1:59..1:60): t <= ma73/B#`<init>`().(t)
       |[1:59..1:60): t <= ma73/B#t.
       |[1:62..1:63): T => ma73/B#[T]
       |[1:65..1:66): u <= ma73/B#`<init>`().(u)
       |[1:65..1:66): u <= ma73/B#u.
       |[1:68..1:69): U => ma73/B#[U]
       |[1:80..1:81): i <= ma73/B#`<init>`().(i)
       |[1:80..1:81): i <= ma73/B#i.
       |[1:83..1:86): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "a method with an implicit clause and a context bound that a macro rebuilds in an object",
    """|package ma74
       |@example.RebuildDefs object O { def f[T: Ordering](x: T)(implicit i: Int) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma74 <= ma74/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:28..1:29): O <= ma74/O.
       |[1:36..1:37): f <= ma74/O.f().
       |[1:38..1:39): T <= ma74/O.f().[T]
       |[1:41..1:41):  <= ma74/O.f().(evidence$1)
       |[1:41..1:49): Ordering => scala/package.Ordering#
       |[1:51..1:52): x <= ma74/O.f().(x)
       |[1:54..1:55): T => ma74/O.f().[T]
       |[1:66..1:67): i <= ma74/O.f().(i)
       |[1:69..1:72): Int => scala/Int#
       |[1:76..1:77): x => ma74/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound that a macro annotation keeps beside an overload",
    """|package ma75
       |object O { @example.PrependMethodOverload def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma75 <= ma75/
       |[1:7..1:8): O <= ma75/O.
       |[1:12..1:19): example => example/
       |[1:20..1:41): PrependMethodOverload => example/PrependMethodOverload#
       |[1:46..1:47): f <= ma75/O.f(+1).
       |[1:48..1:49): T <= ma75/O.f(+1).[T]
       |[1:51..1:51):  <= ma75/O.f(+1).(evidence$1)
       |[1:51..1:59): Ordering => scala/package.Ordering#
       |[1:61..1:62): x <= ma75/O.f(+1).(x)
       |[1:64..1:65): T => ma75/O.f(+1).[T]
       |[1:69..1:70): x => ma75/O.f(+1).(x)
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound on a type parameter with a macro annotation",
    """|package ma76
       |class B[@example.KeepParamOwner T: Ordering](t: T)
       |""".stripMargin,
    """|[0:8..0:12): ma76 <= ma76/
       |[1:6..1:7): B <= ma76/B#
       |[1:9..1:16): example => example/
       |[1:17..1:31): KeepParamOwner => example/KeepParamOwner#
       |[1:32..1:33): T <= ma76/B#[T]
       |[1:35..1:35):  <= ma76/B#`<init>`().(evidence$1)
       |[1:35..1:35):  <= ma76/B#evidence$1.
       |[1:35..1:43): Ordering => scala/package.Ordering#
       |[1:44..1:44):  <= ma76/B#`<init>`().
       |[1:45..1:46): t <= ma76/B#`<init>`().(t)
       |[1:45..1:46): t <= ma76/B#t.
       |[1:48..1:49): T => ma76/B#[T]
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound on a type parameter with a macro annotation",
    """|package ma77
       |object O { def f[@example.KeepParamOwner X: Ordering](x: X) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma77 <= ma77/
       |[1:7..1:8): O <= ma77/O.
       |[1:15..1:16): f <= ma77/O.f().
       |[1:18..1:25): example => example/
       |[1:26..1:40): KeepParamOwner => example/KeepParamOwner#
       |[1:41..1:42): X <= ma77/O.f().[X]
       |[1:44..1:44):  <= ma77/O.f().(evidence$1)
       |[1:44..1:52): Ordering => scala/package.Ordering#
       |[1:54..1:55): x <= ma77/O.f().(x)
       |[1:57..1:58): X => ma77/O.f().[X]
       |[1:62..1:63): x => ma77/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound and no written clause that a macro annotation rebuilds",
    """|package ma78
       |object O { @example.RebuildDef def f[T: Ordering]: Int = 1 }
       |""".stripMargin,
    """|[0:8..0:12): ma78 <= ma78/
       |[1:7..1:8): O <= ma78/O.
       |[1:12..1:19): example => example/
       |[1:20..1:30): RebuildDef => example/RebuildDef#
       |[1:35..1:36): f <= ma78/O.f().
       |[1:37..1:38): T <= ma78/O.f().[T]
       |[1:40..1:40):  <= ma78/O.f().(evidence$1)
       |[1:40..1:48): Ordering => scala/package.Ordering#
       |[1:51..1:54): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound whose parameters a macro annotation copies to a companion method",
    """|package ma79
       |@example.CompanionApply class B[T: Ordering](t: T)
       |""".stripMargin,
    """|[0:8..0:12): ma79 <= ma79/
       |[1:1..1:8): example => example/
       |[1:9..1:23): CompanionApply => example/CompanionApply#
       |[1:30..1:31): B <= ma79/B#
       |[1:32..1:33): T <= ma79/B#[T]
       |[1:32..1:33): T <= ma79/B.apply().[T]
       |[1:35..1:35):  <= ma79/B#`<init>`().(evidence$1)
       |[1:35..1:35):  <= ma79/B#evidence$1.
       |[1:35..1:43): Ordering => scala/package.Ordering#
       |[1:44..1:44):  <= ma79/B#`<init>`().
       |[1:45..1:46): t <= ma79/B#`<init>`().(t)
       |[1:45..1:46): t <= ma79/B#t.
       |[1:45..1:46): t <= ma79/B.apply().(t)
       |[1:48..1:49): T => ma79/B#[T]
       |""".stripMargin,
  )

  occurrences(
    "a method with bounds whose parameters a macro annotation rebuilds",
    """|package ma83
       |object O { @example.RebuildParams def f[T: Ordering, U <% Map[Int, U]](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma83 <= ma83/
       |[1:7..1:8): O <= ma83/O.
       |[1:12..1:19): example => example/
       |[1:20..1:33): RebuildParams => example/RebuildParams#
       |[1:38..1:39): f <= ma83/O.f().
       |[1:40..1:41): T <= ma83/O.f().[T]
       |[1:43..1:43):  <= ma83/O.f().(evidence$1)
       |[1:43..1:51): Ordering => scala/package.Ordering#
       |[1:53..1:54): U <= ma83/O.f().[U]
       |[1:58..1:58):  <= ma83/O.f().(evidence$2)
       |[1:58..1:61): Map => scala/Predef.Map#
       |[1:62..1:65): Int => scala/Int#
       |[1:67..1:68): U => ma83/O.f().[U]
       |[1:71..1:72): x <= ma83/O.f().(x)
       |[1:74..1:75): T => ma83/O.f().[T]
       |[1:79..1:80): x => ma83/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound whose parameters a macro annotation rebuilds",
    """|package ma84
       |@example.RebuildParams class B[T: Ordering](t: T)
       |""".stripMargin,
    """|[0:8..0:12): ma84 <= ma84/
       |[1:1..1:8): example => example/
       |[1:9..1:22): RebuildParams => example/RebuildParams#
       |[1:29..1:30): B <= ma84/B#
       |[1:31..1:32): T <= ma84/B#[T]
       |[1:34..1:34):  <= ma84/B#`<init>`().(evidence$1)
       |[1:34..1:34):  <= ma84/B#evidence$1.
       |[1:34..1:42): Ordering => scala/package.Ordering#
       |[1:43..1:43):  <= ma84/B#`<init>`().
       |[1:44..1:45): t <= ma84/B#`<init>`().(t)
       |[1:44..1:45): t <= ma84/B#t.
       |[1:47..1:48): T => ma84/B#[T]
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound and @data",
    """|package ma85
       |@org.scalameta.data.data class A[T: Ordering](a: T)
       |""".stripMargin,
    """|[0:8..0:12): ma85 <= ma85/
       |[1:1..1:4): org => org/
       |[1:5..1:14): scalameta => org/scalameta/
       |[1:15..1:19): data => org/scalameta/data/
       |[1:20..1:24): data => org/scalameta/data/data#
       |[1:31..1:32): A <= ma85/A#
       |[1:33..1:34): T <= ma85/A#[T]
       |[1:36..1:36):  <= ma85/A#`<init>`().(evidence$1)
       |[1:36..1:36):  <= ma85/A#evidence$1.
       |[1:36..1:44): Ordering => scala/package.Ordering#
       |[1:45..1:45):  <= ma85/A#`<init>`().
       |[1:46..1:47): a <= ma85/A#`<init>`().(a)
       |[1:46..1:47): a <= ma85/A#a.
       |[1:49..1:50): T => ma85/A#[T]
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound, beside another one that a macro annotation adds",
    """|package ma86
       |object O { @example.AppendBoundedMethod def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma86 <= ma86/
       |[1:7..1:8): O <= ma86/O.
       |[1:12..1:19): example => example/
       |[1:20..1:39): AppendBoundedMethod => example/AppendBoundedMethod#
       |[1:44..1:45): f <= ma86/O.f().
       |[1:46..1:47): T <= ma86/O.f().[T]
       |[1:49..1:49):  <= ma86/O.f().(evidence$1)
       |[1:49..1:57): Ordering => scala/package.Ordering#
       |[1:59..1:60): x <= ma86/O.f().(x)
       |[1:62..1:63): T => ma86/O.f().[T]
       |[1:67..1:68): x => ma86/O.f().(x)
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound, and a method with one that a macro annotation rebuilds",
    """|package ma87
       |@example.RebuildDefs class C[T: Ordering] { def f[U: Numeric](u: U) = u }
       |""".stripMargin,
    """|[0:8..0:12): ma87 <= ma87/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): C <= ma87/C#
       |[1:29..1:30): T <= ma87/C#[T]
       |[1:32..1:32):  <= ma87/C#`<init>`().(evidence$1)
       |[1:32..1:32):  <= ma87/C#evidence$1.
       |[1:32..1:40): Ordering => scala/package.Ordering#
       |[1:42..1:42):  <= ma87/C#`<init>`().
       |[1:48..1:49): f <= ma87/C#f().
       |[1:50..1:51): U <= ma87/C#f().[U]
       |[1:53..1:53):  <= ma87/C#f().(evidence$2)
       |[1:53..1:60): Numeric => scala/package.Numeric#
       |[1:62..1:63): u <= ma87/C#f().(u)
       |[1:65..1:66): U => ma87/C#f().[U]
       |[1:70..1:71): u => ma87/C#f().(u)
       |""".stripMargin,
  )

  occurrences(
    "a local method with a context bound that a macro annotation rebuilds",
    """|package ma88
       |object O { def g = { @example.RebuildDef def f[T: Ordering](x: T) = x; f(1) } }
       |""".stripMargin,
    """|[0:8..0:12): ma88 <= ma88/
       |[1:7..1:8): O <= ma88/O.
       |[1:15..1:16): g <= ma88/O.g().
       |[1:22..1:29): example => example/
       |[1:30..1:40): RebuildDef => example/RebuildDef#
       |[1:45..1:46): f <= local0
       |[1:47..1:48): T <= local3
       |[1:50..1:50):  <= local2
       |[1:50..1:58): Ordering => scala/package.Ordering#
       |[1:60..1:61): x <= local1
       |[1:63..1:64): T => local3
       |[1:68..1:69): x => local1
       |[1:71..1:72): f => local0
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound that a macro annotation rebuilds",
    """|package ma89
       |@example.MacroAnnotation class A[T: Ordering](t: T)
       |object A
       |""".stripMargin,
    """|[0:8..0:12): ma89 <= ma89/
       |[1:1..1:8): example => example/
       |[1:9..1:24): MacroAnnotation => example/MacroAnnotation#
       |[1:31..1:32): A <= ma89/A#
       |[1:33..1:34): T <= ma89/A#[T]
       |[1:36..1:36):  <= ma89/A#`<init>`().(evidence$1)
       |[1:36..1:36):  <= ma89/A#evidence$1.
       |[1:36..1:44): Ordering => scala/package.Ordering#
       |[1:45..1:45):  <= ma89/A#`<init>`().
       |[1:46..1:47): t <= ma89/A#`<init>`().(t)
       |[1:46..1:47): t <= ma89/A#t.
       |[1:49..1:50): T => ma89/A#[T]
       |[2:7..2:8): A <= ma89/A.
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound in a class that a macro annotation keeps",
    """|package ma90
       |@example.PrependOverloads class B { def f[U: Ordering](x: U) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma90 <= ma90/
       |[1:1..1:8): example => example/
       |[1:9..1:25): PrependOverloads => example/PrependOverloads#
       |[1:32..1:33): B <= ma90/B#
       |[1:34..1:34):  <= ma90/B#`<init>`().
       |[1:40..1:41): f <= ma90/B#f(+1).
       |[1:42..1:43): U <= ma90/B#f(+1).[U]
       |[1:45..1:45):  <= ma90/B#f(+1).(evidence$1)
       |[1:45..1:53): Ordering => scala/package.Ordering#
       |[1:55..1:56): x <= ma90/B#f(+1).(x)
       |[1:58..1:59): U => ma90/B#f(+1).[U]
       |[1:63..1:64): x => ma90/B#f(+1).(x)
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound in a class, a macro annotation renames it",
    """|package ma91
       |@example.RenameGenericDefs class C { def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma91 <= ma91/
       |[1:1..1:8): example => example/
       |[1:9..1:26): RenameGenericDefs => example/RenameGenericDefs#
       |[1:33..1:34): C <= ma91/C#
       |[1:35..1:35):  <= ma91/C#`<init>`().
       |[1:41..1:42): f <= ma91/C#f().
       |[1:43..1:44): T <= ma91/C#f$impl().[T]
       |[1:43..1:44): T <= ma91/C#f().[T]
       |[1:46..1:46):  <= ma91/C#f$impl().(evidence$1)
       |[1:46..1:46):  <= ma91/C#f().(evidence$1)
       |[1:46..1:54): Ordering => scala/package.Ordering#
       |[1:56..1:57): x <= ma91/C#f$impl().(x)
       |[1:56..1:57): x <= ma91/C#f().(x)
       |[1:59..1:60): T => ma91/C#f().[T]
       |[1:64..1:65): x => ma91/C#f$impl().(x)
       |""".stripMargin,
  )

  occurrences(
    "a method with a context bound in a class, a macro annotation puts the copy first",
    """|package ma92
       |@example.RenameGenericDefsCopyFirst class C { def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma92 <= ma92/
       |[1:1..1:8): example => example/
       |[1:9..1:35): RenameGenericDefsCopyFirst => example/RenameGenericDefsCopyFirst#
       |[1:42..1:43): C <= ma92/C#
       |[1:44..1:44):  <= ma92/C#`<init>`().
       |[1:50..1:51): f <= ma92/C#f().
       |[1:52..1:53): T <= ma92/C#f$impl().[T]
       |[1:52..1:53): T <= ma92/C#f().[T]
       |[1:55..1:55):  <= ma92/C#f$impl().(evidence$1)
       |[1:55..1:55):  <= ma92/C#f().(evidence$1)
       |[1:55..1:63): Ordering => scala/package.Ordering#
       |[1:65..1:66): x <= ma92/C#f$impl().(x)
       |[1:65..1:66): x <= ma92/C#f().(x)
       |[1:68..1:69): T => ma92/C#f$impl().[T]
       |[1:73..1:74): x => ma92/C#f$impl().(x)
       |""".stripMargin,
  )

  occurrences(
    "a class with a method with a context bound, a macro annotation adds a copy of the method",
    """|package ma93
       |@example.AppendGenericForwarders class C { def f[T: Ordering](x: T) = x }
       |""".stripMargin,
    """|[0:8..0:12): ma93 <= ma93/
       |[1:1..1:8): example => example/
       |[1:9..1:32): AppendGenericForwarders => example/AppendGenericForwarders#
       |[1:39..1:40): C <= ma93/C#
       |[1:41..1:41):  <= ma93/C#`<init>`().
       |[1:47..1:48): f <= ma93/C#f().
       |[1:49..1:50): T <= ma93/C#f$fwd().[T]
       |[1:49..1:50): T <= ma93/C#f().[T]
       |[1:52..1:52):  <= ma93/C#f$fwd().(evidence$1)
       |[1:52..1:52):  <= ma93/C#f().(evidence$1)
       |[1:52..1:60): Ordering => scala/package.Ordering#
       |[1:62..1:63): x <= ma93/C#f$fwd().(x)
       |[1:62..1:63): x <= ma93/C#f().(x)
       |[1:65..1:66): T => ma93/C#f().[T]
       |[1:70..1:71): x => ma93/C#f().(x)
       |""".stripMargin,
  )

  occurrences(
    "an implicit class with a context bound that a macro annotation keeps",
    """|package ma98
       |object O { @example.RebuildDefs implicit class B[T: Ordering](t: T) { def g = t } }
       |""".stripMargin,
    """|[0:8..0:12): ma98 <= ma98/
       |[1:7..1:8): O <= ma98/O.
       |[1:12..1:19): example => example/
       |[1:20..1:31): RebuildDefs => example/RebuildDefs#
       |[1:47..1:48): B <= ma98/O.B#
       |[1:49..1:50): T <= ma98/O.B#[T]
       |[1:52..1:52):  <= ma98/O.B#`<init>`().(evidence$1)
       |[1:52..1:52):  <= ma98/O.B#evidence$1.
       |[1:52..1:60): Ordering => scala/package.Ordering#
       |[1:61..1:61):  <= ma98/O.B#`<init>`().
       |[1:62..1:63): t <= ma98/O.B#`<init>`().(t)
       |[1:62..1:63): t <= ma98/O.B#t.
       |[1:65..1:66): T => ma98/O.B#[T]
       |[1:74..1:75): g <= ma98/O.B#g().
       |[1:78..1:79): t => ma98/O.B#t.
       |""".stripMargin,
  )

  occurrences(
    "a local class with a context bound that a macro annotation keeps",
    """|package ma99
       |object O { def g = { @example.RebuildDefs class B[T: Ordering](t: T); 1 } }
       |""".stripMargin,
    """|[0:8..0:12): ma99 <= ma99/
       |[1:7..1:8): O <= ma99/O.
       |[1:15..1:16): g <= ma99/O.g().
       |[1:22..1:29): example => example/
       |[1:30..1:41): RebuildDefs => example/RebuildDefs#
       |[1:48..1:49): B <= local0
       |[1:50..1:51): T <= local4
       |[1:53..1:53):  <= local2
       |[1:53..1:61): Ordering => scala/package.Ordering#
       |[1:62..1:62):  <= local3
       |[1:63..1:64): t <= local1
       |[1:66..1:67): T => local4
       |""".stripMargin,
  )

  occurrences(
    "an abstract method with a context bound on a type parameter with a macro annotation",
    """|package ma100
       |trait B { def f[@example.KeepParamOwner X: Ordering](x: X): X }
       |""".stripMargin,
    """|[0:8..0:13): ma100 <= ma100/
       |[1:6..1:7): B <= ma100/B#
       |[1:14..1:15): f <= ma100/B#f().
       |[1:17..1:24): example => example/
       |[1:25..1:39): KeepParamOwner => example/KeepParamOwner#
       |[1:40..1:41): X <= ma100/B#f().[X]
       |[1:43..1:43):  <= ma100/B#f().(evidence$1)
       |[1:43..1:51): Ordering => scala/package.Ordering#
       |[1:53..1:54): x <= ma100/B#f().(x)
       |[1:56..1:57): X => ma100/B#f().[X]
       |[1:60..1:61): X => ma100/B#f().[X]
       |""".stripMargin,
  )

  occurrences(
    "a class with a context bound and a secondary constructor that a macro annotation keeps",
    """|package ma102
       |@example.RebuildDefs class C[T: Ordering](t: T) { def this(t: T, n: Int) = this(t) }
       |""".stripMargin,
    """|[0:8..0:13): ma102 <= ma102/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): C <= ma102/C#
       |[1:29..1:30): T <= ma102/C#[T]
       |[1:32..1:32):  <= ma102/C#`<init>`().(evidence$1)
       |[1:32..1:32):  <= ma102/C#evidence$1.
       |[1:32..1:40): Ordering => scala/package.Ordering#
       |[1:41..1:41):  <= ma102/C#`<init>`().
       |[1:42..1:43): t <= ma102/C#`<init>`().(t)
       |[1:42..1:43): t <= ma102/C#t.
       |[1:45..1:46): T => ma102/C#[T]
       |[1:59..1:60): t <= ma102/C#`<init>`(+1).(t)
       |[1:62..1:63): T => ma102/C#[T]
       |[1:65..1:66): n <= ma102/C#`<init>`(+1).(n)
       |[1:68..1:71): Int => scala/Int#
       |[1:79..1:79):  => ma102/C#`<init>`().
       |[1:80..1:81): t => ma102/C#`<init>`(+1).(t)
       |""".stripMargin,
  )

  occurrences(
    "overloads with a context bound that a macro annotation rebuilds",
    """|package ma103
       |@example.RebuildDefs class C { def f[T: Ordering](x: T) = x; def f[T: Numeric](x: T, y: Int) = y }
       |""".stripMargin,
    """|[0:8..0:13): ma103 <= ma103/
       |[1:1..1:8): example => example/
       |[1:9..1:20): RebuildDefs => example/RebuildDefs#
       |[1:27..1:28): C <= ma103/C#
       |[1:29..1:29):  <= ma103/C#`<init>`().
       |[1:35..1:36): f <= ma103/C#f().
       |[1:37..1:38): T <= ma103/C#f().[T]
       |[1:40..1:40):  <= ma103/C#f().(evidence$1)
       |[1:40..1:48): Ordering => scala/package.Ordering#
       |[1:50..1:51): x <= ma103/C#f().(x)
       |[1:53..1:54): T => ma103/C#f().[T]
       |[1:58..1:59): x => ma103/C#f().(x)
       |[1:65..1:66): f <= ma103/C#f(+1).
       |[1:67..1:68): T <= ma103/C#f(+1).[T]
       |[1:70..1:70):  <= ma103/C#f(+1).(evidence$2)
       |[1:70..1:77): Numeric => scala/package.Numeric#
       |[1:79..1:80): x <= ma103/C#f(+1).(x)
       |[1:82..1:83): T => ma103/C#f(+1).[T]
       |[1:85..1:86): y <= ma103/C#f(+1).(y)
       |[1:88..1:91): Int => scala/Int#
       |[1:95..1:96): y => ma103/C#f(+1).(y)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a method that a macro annotation rebuilds",
    """|package ma104
       |object O {
       |  def p[T: Ordering](x: T) = { implicitly[Ordering[T]]; Option(1); "a".reverse; Option[Int](1); for (y <- Option(1)) yield y }
       |  @example.RebuildDef def f[T: Ordering](x: T) = { implicitly[Ordering[T]]; Option(1); "a".reverse; Option[Int](1); for (y <- Option(1)) yield y }
       |}
       |""".stripMargin,
    """|[2:31..2:54): implicitly[Ordering[T]] => *(evidence$1)
       |  evidence$1 => ma104/O.p().(evidence$1)
       |[2:56..2:62): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:67..2:70): "a" => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[2:80..2:86): Option => *.apply
       |  apply => scala/Option.apply().
       |[2:96..2:124): for (y <- Option(1)) yield y => orig(Option(1)).map[Int]({(y) => orig(y)})
       |  map => scala/Option#map().
       |  Int => scala/Int#
       |  y => local0
       |[2:106..2:112): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[3:51..3:74): implicitly[Ordering[T]] => *(evidence$2)
       |  evidence$2 => ma104/O.f().(evidence$2)
       |[3:76..3:82): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[3:87..3:90): "a" => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[3:100..3:106): Option => *.apply
       |  apply => scala/Option.apply().
       |[3:116..3:144): for (y <- Option(1)) yield y => orig(Option(1)).map[Int]({(y) => orig(y)})
       |  map => scala/Option#map().
       |  Int => scala/Int#
       |  y => local1
       |[3:126..3:132): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a class that a macro annotation keeps",
    """|package ma105
       |class P { val v = implicitly[Ordering[Int]]; def f[T: Ordering](x: T) = { implicitly[Ordering[T]]; Option(1); "a".reverse; Option[Int](1); for (y <- Option(1)) yield y } }
       |@example.KeepClass class B { val v = implicitly[Ordering[Int]]; def f[T: Ordering](x: T) = { implicitly[Ordering[T]]; Option(1); "a".reverse; Option[Int](1); for (y <- Option(1)) yield y } }
       |""".stripMargin,
    """|[1:18..1:43): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[1:74..1:97): implicitly[Ordering[T]] => *(evidence$1)
       |  evidence$1 => ma105/P#f().(evidence$1)
       |[1:99..1:105): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[1:110..1:113): "a" => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[1:123..1:129): Option => *.apply
       |  apply => scala/Option.apply().
       |[1:139..1:167): for (y <- Option(1)) yield y => orig(Option(1)).map[Int]({(y) => orig(y)})
       |  map => scala/Option#map().
       |  Int => scala/Int#
       |  y => local0
       |[1:149..1:155): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:37..2:62): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:93..2:116): implicitly[Ordering[T]] => *(evidence$2)
       |  evidence$2 => ma105/B#f().(evidence$2)
       |[2:118..2:124): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:129..2:132): "a" => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[2:142..2:148): Option => *.apply
       |  apply => scala/Option.apply().
       |[2:158..2:186): for (y <- Option(1)) yield y => orig(Option(1)).map[Int]({(y) => orig(y)})
       |  map => scala/Option#map().
       |  Int => scala/Int#
       |  y => local1
       |[2:168..2:174): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a companion that a macro annotation rebuilds",
    """|package ma106
       |@example.KeepClass class B
       |object B { val v = implicitly[Ordering[Int]]; def f[T: Ordering](x: T) = implicitly[Ordering[T]] }
       |object P { val v = implicitly[Ordering[Int]]; def f[T: Ordering](x: T) = implicitly[Ordering[T]] }
       |""".stripMargin,
    """|[2:19..2:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:73..2:96): implicitly[Ordering[T]] => *(evidence$1)
       |  evidence$1 => ma106/B.f().(evidence$1)
       |[3:19..3:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[3:73..3:96): implicitly[Ordering[T]] => *(evidence$2)
       |  evidence$2 => ma106/P.f().(evidence$2)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a val that a macro annotation rebuilds",
    """|package ma107
       |object O {
       |  val p = implicitly[Ordering[Int]]
       |  @example.RebuildVal val v = implicitly[Ordering[Int]]
       |}
       |""".stripMargin,
    """|[2:10..2:35): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[3:30..3:55): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a method in a class that a macro annotation keeps and whose methods it rebuilds",
    """|package ma108
       |class P { def f[T: Ordering](x: T) = implicitly[Ordering[T]] }
       |@example.RebuildDefs class C { def f[T: Ordering](x: T) = implicitly[Ordering[T]] }
       |""".stripMargin,
    """|[1:37..1:60): implicitly[Ordering[T]] => *(evidence$1)
       |  evidence$1 => ma108/P#f().(evidence$1)
       |[2:58..2:81): implicitly[Ordering[T]] => *(evidence$2)
       |  evidence$2 => ma108/C#f().(evidence$2)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a method in a class that a macro annotation keeps and whose methods it copies",
    """|package ma111
       |class P { def f[T: Ordering](x: T) = implicitly[Ordering[T]] }
       |@example.RenameGenericDefs class C { def f[T: Ordering](x: T) = implicitly[Ordering[T]] }
       |""".stripMargin,
    """|[1:37..1:60): implicitly[Ordering[T]] => *(evidence$1)
       |  evidence$1 => ma111/P#f().(evidence$1)
       |[2:64..2:87): implicitly[Ordering[T]] => *(evidence$2)
       |  evidence$2 => ma111/C#f$impl().(evidence$2)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a def macro in a class that a macro annotation keeps",
    """|package ma109
       |@example.KeepClass class B { def g = example.ExpansionSynthetics.implicitArg() }
       |""".stripMargin,
    "",
  )

  synthetics(
    "synthetics of a method that a macro annotation adds",
    """|package ma110
       |@example.AddImplicit object O
       |""".stripMargin,
    "",
  )

  synthetics(
    "synthetics of a default argument of a method that a macro annotation rebuilds",
    """|package ma112
       |object O {
       |  def p(xs: Option[Int] = Option(1)) = xs
       |  @example.RebuildDef def d(xs: Option[Int] = Option(1)) = xs
       |}
       |""".stripMargin,
    """|[2:26..2:32): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[3:46..3:52): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a for in a class that a macro annotation keeps",
    """|package ma113
       |class P { def f = for (a <- Option(1); b <- Option(2) if a > b; c = a + b; (d, e) <- Option((1, 2))) yield c + d }
       |@example.KeepClass class B { def f = for (a <- Option(1); b <- Option(2) if a > b; c = a + b; (d, e) <- Option((1, 2))) yield c + d }
       |""".stripMargin,
    """|[1:18..1:112): for (a <- Option(1); b <- Option(2) if a > b; c = a + b; (d, e) <- Option((1, 2))) yield c + d => orig(Option(1)).flatMap[Int]({(a) => orig(Option(2)).withFilter({(b) => orig(a > b)}).map[Tuple2[Int, Int]]({(b) => orig(c = a + b)}).flatMap[Int]({(x$2) => orig(Option((1, 2))).map[Int]({(x$1) => orig(c + d)})})})
       |  flatMap => scala/Option#flatMap().
       |  Int => scala/Int#
       |  a => local0
       |  withFilter => scala/Option#withFilter().
       |  b => local1
       |  map => scala/Option#WithFilter#map().
       |  Tuple2 => scala/Tuple2#
       |  x$2 => local2
       |  x$1 => local3
       |[1:28..1:34): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[1:44..1:50): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[1:85..1:91): Option => *.apply[Tuple2[Int, Int]]
       |  apply => scala/Option.apply().
       |  Tuple2 => scala/Tuple2#
       |  Int => scala/Int#
       |[2:37..2:131): for (a <- Option(1); b <- Option(2) if a > b; c = a + b; (d, e) <- Option((1, 2))) yield c + d => orig(Option(1)).flatMap[Int]({(a) => orig(Option(2)).withFilter({(b) => orig(a > b)}).map[Tuple2[Int, Int]]({(b) => orig(c = a + b)}).flatMap[Int]({(x$4) => orig(Option((1, 2))).map[Int]({(x$3) => orig(c + d)})})})
       |  flatMap => scala/Option#flatMap().
       |  Int => scala/Int#
       |  a => local7
       |  withFilter => scala/Option#withFilter().
       |  b => local8
       |  map => scala/Option#WithFilter#map().
       |  Tuple2 => scala/Tuple2#
       |  x$4 => local9
       |  x$3 => local10
       |[2:47..2:53): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:63..2:69): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:104..2:110): Option => *.apply[Tuple2[Int, Int]]
       |  apply => scala/Option.apply().
       |  Tuple2 => scala/Tuple2#
       |  Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "synthetics of operators and other shapes in a class that a macro annotation keeps",
    """|package ma114
       |class C(x: Int)(implicit o: Ordering[Int])
       |class P { def g(a: Int, b: Option[Int]) = a; def h(arr: Array[Int], c: Boolean) = { 1 -> "a"; 1 +: Array(2); arr(0) += 1; g(b = Option(1), a = 2); ("a": String).reverse; implicitly[Numeric[Int]].zero + implicitly[Ordering[Int]].hashCode; (if (c) "a" else "b").reverse; new C(1) } }
       |@example.KeepClass class B { def g(a: Int, b: Option[Int]) = a; def h(arr: Array[Int], c: Boolean) = { 1 -> "a"; 1 +: Array(2); arr(0) += 1; g(b = Option(1), a = 2); ("a": String).reverse; implicitly[Numeric[Int]].zero + implicitly[Ordering[Int]].hashCode; (if (c) "a" else "b").reverse; new C(1) } }
       |""".stripMargin,
    """|[2:84..2:85): 1 => Predef.ArrowAssoc[Int](*)
       |  Predef => scala/Predef.
       |  ArrowAssoc => scala/Predef.ArrowAssoc().
       |  Int => scala/Int#
       |[2:84..2:88): 1 -> => *[String]
       |  String => java/lang/String#
       |[2:94..2:107): 1 +: Array(2) => *(package.materializeClassTag[Int]())
       |  package => scala/reflect/package.
       |  materializeClassTag => scala/reflect/package.materializeClassTag().
       |  Int => scala/Int#
       |[2:96..2:107): +: Array(2) => *[Int]
       |  Int => scala/Int#
       |[2:99..2:104): Array => *.apply
       |  apply => scala/Array.apply(+5).
       |[2:99..2:107): Array(2) => intArrayOps(*)
       |  intArrayOps => scala/Predef.intArrayOps().
       |[2:109..2:112): arr => *.update
       |  update => scala/Array#update().
       |[2:109..2:112): arr => *.apply
       |  apply => scala/Array#apply().
       |[2:128..2:134): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:148..2:159): "a": String => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[2:170..2:194): implicitly[Numeric[Int]] => *(IntIsIntegral)
       |  IntIsIntegral => scala/math/Numeric.IntIsIntegral.
       |[2:202..2:227): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:239..2:258): if (c) "a" else "b" => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[2:269..2:277): new C(1) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[3:103..3:104): 1 => Predef.ArrowAssoc[Int](*)
       |  Predef => scala/Predef.
       |  ArrowAssoc => scala/Predef.ArrowAssoc().
       |  Int => scala/Int#
       |[3:103..3:107): 1 -> => *[String]
       |  String => java/lang/String#
       |[3:113..3:126): 1 +: Array(2) => *(package.materializeClassTag[Int]())
       |  package => scala/reflect/package.
       |  materializeClassTag => scala/reflect/package.materializeClassTag().
       |  Int => scala/Int#
       |[3:115..3:126): +: Array(2) => *[Int]
       |  Int => scala/Int#
       |[3:118..3:123): Array => *.apply
       |  apply => scala/Array.apply(+5).
       |[3:118..3:126): Array(2) => intArrayOps(*)
       |  intArrayOps => scala/Predef.intArrayOps().
       |[3:128..3:131): arr => *.update
       |  update => scala/Array#update().
       |[3:128..3:131): arr => *.apply
       |  apply => scala/Array#apply().
       |[3:147..3:153): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[3:167..3:178): "a": String => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[3:189..3:213): implicitly[Numeric[Int]] => *(IntIsIntegral)
       |  IntIsIntegral => scala/math/Numeric.IntIsIntegral.
       |[3:221..3:246): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[3:258..3:277): if (c) "a" else "b" => augmentString(*)
       |  augmentString => scala/Predef.augmentString().
       |[3:288..3:296): new C(1) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a def macro call with an implicit argument in a class that a macro annotation keeps",
    """|package ma115
       |class P { def g = example.ExpansionSynthetics.implicitParam(1) }
       |@example.KeepClass class B { def g = example.ExpansionSynthetics.implicitParam(1) }
       |""".stripMargin,
    """|[1:18..1:62): example.ExpansionSynthetics.implicitParam(1) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:37..2:81): example.ExpansionSynthetics.implicitParam(1) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a companion written before a class that a macro annotation keeps",
    """|package ma116
       |object B { val v = implicitly[Ordering[Int]] }
       |@example.KeepClass class B
       |object P { val v = implicitly[Ordering[Int]] }
       |""".stripMargin,
    """|[1:19..1:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[3:19..3:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of updates, views and folded constants in a class that a macro annotation keeps",
    """|package ma117
       |class P { final val k = 2; def h(m: collection.mutable.Map[Int, Int], j: collection.mutable.Map[String, java.lang.Integer], s: String, i: Int) = { m(1) += 1; j("a") += 1; s.trim.toInt; (1, 2) -> 3; (2 * 3).max(1); k.max(1); (i + 1) -> "a" } }
       |@example.KeepClass class B { final val k = 2; def h(m: collection.mutable.Map[Int, Int], j: collection.mutable.Map[String, java.lang.Integer], s: String, i: Int) = { m(1) += 1; j("a") += 1; s.trim.toInt; (1, 2) -> 3; (2 * 3).max(1); k.max(1); (i + 1) -> "a" } }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:147..1:148): m => *.update
         |  update => scala/collection/mutable/MapLike#update().
         |[1:147..1:148): m => *.apply
         |  apply => scala/collection/MapLike#apply().
         |[1:158..1:159): j => *.update
         |  update => scala/collection/mutable/MapLike#update().
         |[1:158..1:159): j => *.apply
         |  apply => scala/collection/MapLike#apply().
         |[1:158..1:169): j("a") += 1 => int2Integer(*)
         |  int2Integer => scala/Predef.int2Integer().
         |[1:158..1:169): j("a") += 1 => Integer2int(*)
         |  Integer2int => scala/Predef.Integer2int().
         |[1:171..1:177): s.trim => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:185..1:191): (1, 2) => Predef.ArrowAssoc[Tuple2[Int, Int]](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[1:185..1:194): (1, 2) -> => *[Int]
         |  Int => scala/Int#
         |[1:199..1:204): 2 * 3 => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[1:214..1:215): k => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[1:224..1:234): (i + 1) -> => *[String]
         |  String => java/lang/String#
         |[1:225..1:230): i + 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:166..2:167): m => *.update
         |  update => scala/collection/mutable/MapLike#update().
         |[2:166..2:167): m => *.apply
         |  apply => scala/collection/MapLike#apply().
         |[2:177..2:178): j => *.update
         |  update => scala/collection/mutable/MapLike#update().
         |[2:177..2:178): j => *.apply
         |  apply => scala/collection/MapLike#apply().
         |[2:177..2:188): j("a") += 1 => int2Integer(*)
         |  int2Integer => scala/Predef.int2Integer().
         |[2:177..2:188): j("a") += 1 => Integer2int(*)
         |  Integer2int => scala/Predef.Integer2int().
         |[2:190..2:196): s.trim => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:204..2:210): (1, 2) => Predef.ArrowAssoc[Tuple2[Int, Int]](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:204..2:213): (1, 2) -> => *[Int]
         |  Int => scala/Int#
         |[2:218..2:223): 2 * 3 => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[2:233..2:234): k => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[2:243..2:253): (i + 1) -> => *[String]
         |  String => java/lang/String#
         |[2:244..2:249): i + 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:147..1:148): m => *.update
         |  update => scala/collection/mutable/MapOps#update().
         |[1:147..1:148): m => *.apply
         |  apply => scala/collection/MapOps#apply().
         |[1:158..1:159): j => *.update
         |  update => scala/collection/mutable/MapOps#update().
         |[1:158..1:159): j => *.apply
         |  apply => scala/collection/MapOps#apply().
         |[1:158..1:169): j("a") += 1 => int2Integer(*)
         |  int2Integer => scala/Predef.int2Integer().
         |[1:158..1:169): j("a") += 1 => Integer2int(*)
         |  Integer2int => scala/Predef.Integer2int().
         |[1:171..1:177): s.trim => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:185..1:191): (1, 2) => Predef.ArrowAssoc[Tuple2[Int, Int]](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[1:185..1:194): (1, 2) -> => *[Int]
         |  Int => scala/Int#
         |[1:199..1:204): 2 * 3 => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[1:214..1:215): k => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[1:224..1:234): (i + 1) -> => *[String]
         |  String => java/lang/String#
         |[1:225..1:230): i + 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:166..2:167): m => *.update
         |  update => scala/collection/mutable/MapOps#update().
         |[2:166..2:167): m => *.apply
         |  apply => scala/collection/MapOps#apply().
         |[2:177..2:178): j => *.update
         |  update => scala/collection/mutable/MapOps#update().
         |[2:177..2:178): j => *.apply
         |  apply => scala/collection/MapOps#apply().
         |[2:177..2:188): j("a") += 1 => int2Integer(*)
         |  int2Integer => scala/Predef.int2Integer().
         |[2:177..2:188): j("a") += 1 => Integer2int(*)
         |  Integer2int => scala/Predef.Integer2int().
         |[2:190..2:196): s.trim => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:204..2:210): (1, 2) => Predef.ArrowAssoc[Tuple2[Int, Int]](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:204..2:213): (1, 2) -> => *[Int]
         |  Int => scala/Int#
         |[2:218..2:223): 2 * 3 => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[2:233..2:234): k => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[2:243..2:253): (i + 1) -> => *[String]
         |  String => java/lang/String#
         |[2:244..2:249): i + 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a for over a list with a value definition in a class that a macro annotation keeps",
    """|package ma118
       |class P { def f = for (x <- List(1); (b, c) = (x, x)) yield b + c }
       |@example.KeepClass class B { def f = for (x <- List(1); (b, c) = (x, x)) yield b + c }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:18..1:65): for (x <- List(1); (b, c) = (x, x)) yield b + c => orig(List(1)).map[Tuple2[Int, Tuple2[Int, Int]], List[Tuple2[Int, Tuple2[Int, Int]]]]({(x) => orig((b, c) = (x, x))})(List.canBuildFrom[Tuple2[Int, Tuple2[Int, Int]]]).map[Int, List[Int]]({(x$3) => orig(b + c)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local0
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  x$3 => local1
         |[1:28..1:32): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:37..1:43): (b, c) => *.apply[Tuple2[Int, Int], Int, Int]
         |  apply => scala/Tuple3.apply().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:37..2:84): for (x <- List(1); (b, c) = (x, x)) yield b + c => orig(List(1)).map[Tuple2[Int, Tuple2[Int, Int]], List[Tuple2[Int, Tuple2[Int, Int]]]]({(x) => orig((b, c) = (x, x))})(List.canBuildFrom[Tuple2[Int, Tuple2[Int, Int]]]).map[Int, List[Int]]({(x$6) => orig(b + c)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local4
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  x$6 => local5
         |[2:47..2:51): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:18..1:65): for (x <- List(1); (b, c) = (x, x)) yield b + c => orig(List(1)).map[Tuple2[Int, Tuple2[Int, Int]]]({(x) => orig((b, c) = (x, x))}).map[Int]({(x$3) => orig(b + c)})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local0
         |  x$3 => local1
         |[1:28..1:32): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:37..1:43): (b, c) => *.apply[Tuple2[Int, Int], Int, Int]
         |  apply => scala/Tuple3.apply().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:37..2:84): for (x <- List(1); (b, c) = (x, x)) yield b + c => orig(List(1)).map[Tuple2[Int, Tuple2[Int, Int]]]({(x) => orig((b, c) = (x, x))}).map[Int]({(x$6) => orig(b + c)})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local4
         |  x$6 => local5
         |[2:47..2:51): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a def macro call whose expansion copies its argument in a class that a macro annotation keeps",
    """|package ma119
       |class P { def g = example.ExpansionSynthetics.implicitParam(Option(1).get) }
       |@example.KeepClass class B { def g = example.ExpansionSynthetics.implicitParam(Option(1).get) }
       |""".stripMargin,
    """|[1:18..1:74): example.ExpansionSynthetics.implicitParam(Option(1).get) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[1:60..1:66): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:37..2:93): example.ExpansionSynthetics.implicitParam(Option(1).get) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:79..2:85): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "synthetics of pattern definitions in a class that a macro annotation keeps",
    """|package ma120
       |class P { def f = { val (a, b) = (1, 2); val List(x, y) = List(1, 2); a + x } }
       |@example.KeepClass class B { def f = { val (a, b) = (1, 2); val List(x, y) = List(1, 2); a + x } }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:24..1:30): (a, b) => *.apply[Int, Int]
         |  apply => scala/Tuple2.apply().
         |  Int => scala/Int#
         |[1:45..1:49): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[1:45..1:55): List(x, y) => *.apply[Int, Int]
         |  apply => scala/Tuple2.apply().
         |  Int => scala/Int#
         |[1:58..1:62): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:64..2:68): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[2:77..2:81): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:24..1:30): (a, b) => *.apply[Int, Int]
         |  apply => scala/Tuple2.apply().
         |  Int => scala/Int#
         |[1:45..1:49): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[1:45..1:55): List(x, y) => *.apply[Int, Int]
         |  apply => scala/Tuple2.apply().
         |  Int => scala/Int#
         |[1:58..1:62): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:64..2:68): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[2:77..2:81): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of interpolations in a class that a macro annotation keeps",
    """|package ma121
       |class P { def f(x: Int) = s"$x".length; def g(x: Int) = s"$x".toInt + List(x).sum }
       |@example.KeepClass class B { def f(x: Int) = s"$x".length; def g(x: Int) = s"$x".toInt + List(x).sum }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:56..1:61): s"$x" => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:70..1:74): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:70..1:81): List(x).sum => *(IntIsIntegral)
         |  IntIsIntegral => scala/math/Numeric.IntIsIntegral.
         |[1:70..1:81): List(x).sum => *[Int]
         |  Int => scala/Int#
         |[2:75..2:80): s"$x" => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:89..2:93): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:89..2:100): List(x).sum => *(IntIsIntegral)
         |  IntIsIntegral => scala/math/Numeric.IntIsIntegral.
         |[2:89..2:100): List(x).sum => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:70..1:74): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:70..1:81): List(x).sum => *(IntIsIntegral)
         |  IntIsIntegral => scala/math/Numeric.IntIsIntegral.
         |[1:70..1:81): List(x).sum => *[Int]
         |  Int => scala/Int#
         |[2:89..2:93): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:89..2:100): List(x).sum => *(IntIsIntegral)
         |  IntIsIntegral => scala/math/Numeric.IntIsIntegral.
         |[2:89..2:100): List(x).sum => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of guards and value definitions in a for in a class that a macro annotation keeps",
    """|package ma122
       |class P { def f(xs: List[Int], ys: List[Int]) = for (a <- xs if a > 0; b <- ys) yield a + b; def g(xs: List[Int]) = for (x <- xs if x > 0; y = x; z = y) yield y + z; def h = for { a <- Option(1); b = a; if b > 0; c <- Option(b) } yield (a, b, c) }
       |@example.KeepClass class B { def f(xs: List[Int], ys: List[Int]) = for (a <- xs if a > 0; b <- ys) yield a + b; def g(xs: List[Int]) = for (x <- xs if x > 0; y = x; z = y) yield y + z; def h = for { a <- Option(1); b = a; if b > 0; c <- Option(b) } yield (a, b, c) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:48..1:91): for (a <- xs if a > 0; b <- ys) yield a + b => orig(xs).withFilter({(a) => orig(a > 0)}).flatMap[Int, List[Int]]({(a) => orig(ys).map[Int, List[Int]]({(b) => orig(a + b)})(List.canBuildFrom[Int])})(List.canBuildFrom[Int])
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  a => local0
         |  flatMap => scala/collection/generic/FilterMonadic#flatMap().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  map => scala/collection/immutable/List#map().
         |  b => local1
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[1:116..1:164): for (x <- xs if x > 0; y = x; z = y) yield y + z => orig(xs).withFilter({(x) => orig(x > 0)}).map[Tuple3[Int, Int, Int], List[Tuple3[Int, Int, Int]]]({(x) => orig(y = x; z = y)})(List.canBuildFrom[Tuple3[Int, Int, Int]]).map[Int, List[Int]]({(x$1) => orig(y + z)})(List.canBuildFrom[Int])
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  x => local2
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Tuple3 => scala/Tuple3#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  map => scala/collection/immutable/List#map().
         |  x$1 => local3
         |[1:174..1:245): for { a <- Option(1); b = a; if b > 0; c <- Option(b) } yield (a, b, c) => orig(Option(1)).map[Tuple2[Int, Int]]({(a) => orig(b = a)}).withFilter({(x$2) => orig(b > 0)}).flatMap[Tuple3[Int, Int, Int]]({(x$3) => orig(Option(b)).map[Tuple3[Int, Int, Int]]({(c) => orig((a, b, c))})})
         |  map => scala/Option#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  a => local6
         |  withFilter => scala/Option#withFilter().
         |  x$2 => local7
         |  flatMap => scala/Option#WithFilter#flatMap().
         |  Tuple3 => scala/Tuple3#
         |  x$3 => local8
         |  c => local9
         |[1:185..1:191): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:218..1:224): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:67..2:110): for (a <- xs if a > 0; b <- ys) yield a + b => orig(xs).withFilter({(a) => orig(a > 0)}).flatMap[Int, List[Int]]({(a) => orig(ys).map[Int, List[Int]]({(b) => orig(a + b)})(List.canBuildFrom[Int])})(List.canBuildFrom[Int])
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  a => local11
         |  flatMap => scala/collection/generic/FilterMonadic#flatMap().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  map => scala/collection/immutable/List#map().
         |  b => local12
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[2:135..2:183): for (x <- xs if x > 0; y = x; z = y) yield y + z => orig(xs).withFilter({(x) => orig(x > 0)}).map[Tuple3[Int, Int, Int], List[Tuple3[Int, Int, Int]]]({(x) => orig(y = x; z = y)})(List.canBuildFrom[Tuple3[Int, Int, Int]]).map[Int, List[Int]]({(x$4) => orig(y + z)})(List.canBuildFrom[Int])
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  x => local13
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Tuple3 => scala/Tuple3#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  map => scala/collection/immutable/List#map().
         |  x$4 => local14
         |[2:193..2:264): for { a <- Option(1); b = a; if b > 0; c <- Option(b) } yield (a, b, c) => orig(Option(1)).map[Tuple2[Int, Int]]({(a) => orig(b = a)}).withFilter({(x$5) => orig(b > 0)}).flatMap[Tuple3[Int, Int, Int]]({(x$6) => orig(Option(b)).map[Tuple3[Int, Int, Int]]({(c) => orig((a, b, c))})})
         |  map => scala/Option#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  a => local17
         |  withFilter => scala/Option#withFilter().
         |  x$5 => local18
         |  flatMap => scala/Option#WithFilter#flatMap().
         |  Tuple3 => scala/Tuple3#
         |  x$6 => local19
         |  c => local20
         |[2:204..2:210): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:237..2:243): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:48..1:91): for (a <- xs if a > 0; b <- ys) yield a + b => orig(xs).withFilter({(a) => orig(a > 0)}).flatMap[Int]({(a) => orig(ys).map[Int]({(b) => orig(a + b)})})
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  a => local0
         |  flatMap => scala/collection/WithFilter#flatMap().
         |  Int => scala/Int#
         |  map => scala/collection/immutable/List#map().
         |  b => local1
         |[1:116..1:164): for (x <- xs if x > 0; y = x; z = y) yield y + z => orig(xs).withFilter({(x) => orig(x > 0)}).map[Tuple3[Int, Int, Int]]({(x) => orig(y = x; z = y)}).map[Int]({(x$1) => orig(y + z)})
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  x => local2
         |  map => scala/collection/WithFilter#map().
         |  Tuple3 => scala/Tuple3#
         |  Int => scala/Int#
         |  map => scala/collection/immutable/List#map().
         |  x$1 => local3
         |[1:174..1:245): for { a <- Option(1); b = a; if b > 0; c <- Option(b) } yield (a, b, c) => orig(Option(1)).map[Tuple2[Int, Int]]({(a) => orig(b = a)}).withFilter({(x$2) => orig(b > 0)}).flatMap[Tuple3[Int, Int, Int]]({(x$3) => orig(Option(b)).map[Tuple3[Int, Int, Int]]({(c) => orig((a, b, c))})})
         |  map => scala/Option#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  a => local6
         |  withFilter => scala/Option#withFilter().
         |  x$2 => local7
         |  flatMap => scala/Option#WithFilter#flatMap().
         |  Tuple3 => scala/Tuple3#
         |  x$3 => local8
         |  c => local9
         |[1:185..1:191): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:218..1:224): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:67..2:110): for (a <- xs if a > 0; b <- ys) yield a + b => orig(xs).withFilter({(a) => orig(a > 0)}).flatMap[Int]({(a) => orig(ys).map[Int]({(b) => orig(a + b)})})
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  a => local11
         |  flatMap => scala/collection/WithFilter#flatMap().
         |  Int => scala/Int#
         |  map => scala/collection/immutable/List#map().
         |  b => local12
         |[2:135..2:183): for (x <- xs if x > 0; y = x; z = y) yield y + z => orig(xs).withFilter({(x) => orig(x > 0)}).map[Tuple3[Int, Int, Int]]({(x) => orig(y = x; z = y)}).map[Int]({(x$4) => orig(y + z)})
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  x => local13
         |  map => scala/collection/WithFilter#map().
         |  Tuple3 => scala/Tuple3#
         |  Int => scala/Int#
         |  map => scala/collection/immutable/List#map().
         |  x$4 => local14
         |[2:193..2:264): for { a <- Option(1); b = a; if b > 0; c <- Option(b) } yield (a, b, c) => orig(Option(1)).map[Tuple2[Int, Int]]({(a) => orig(b = a)}).withFilter({(x$5) => orig(b > 0)}).flatMap[Tuple3[Int, Int, Int]]({(x$6) => orig(Option(b)).map[Tuple3[Int, Int, Int]]({(c) => orig((a, b, c))})})
         |  map => scala/Option#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  a => local17
         |  withFilter => scala/Option#withFilter().
         |  x$5 => local18
         |  flatMap => scala/Option#WithFilter#flatMap().
         |  Tuple3 => scala/Tuple3#
         |  x$6 => local19
         |  c => local20
         |[2:204..2:210): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:237..2:243): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a for in a generator in a class that a macro annotation keeps",
    """|package ma123
       |class P { def f(xs: List[Int]) = for (a <- for (b <- xs) yield b; c <- Option(a)) yield c }
       |@example.KeepClass class B { def f(xs: List[Int]) = for (a <- for (b <- xs) yield b; c <- Option(a)) yield c }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:33..1:89): for (a <- for (b <- xs) yield b; c <- Option(a)) yield c => orig(for (b <- xs) yield b).flatMap[Int, List[Int]]({(a) => Option.option2Iterable[Int](orig(Option(a)).map[Int]({(c) => orig(c)}))})(List.canBuildFrom[Int])
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  a => local0
         |  Option => scala/Option.
         |  option2Iterable => scala/Option.option2Iterable().
         |  map => scala/Option#map().
         |  c => local1
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[1:43..1:64): for (b <- xs) yield b => orig(xs).map[Int, List[Int]]({(b) => orig(b)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  b => local2
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[1:71..1:77): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:52..2:108): for (a <- for (b <- xs) yield b; c <- Option(a)) yield c => orig(for (b <- xs) yield b).flatMap[Int, List[Int]]({(a) => Option.option2Iterable[Int](orig(Option(a)).map[Int]({(c) => orig(c)}))})(List.canBuildFrom[Int])
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  a => local3
         |  Option => scala/Option.
         |  option2Iterable => scala/Option.option2Iterable().
         |  map => scala/Option#map().
         |  c => local4
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[2:62..2:83): for (b <- xs) yield b => orig(xs).map[Int, List[Int]]({(b) => orig(b)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  b => local5
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[2:90..2:96): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:33..1:89): for (a <- for (b <- xs) yield b; c <- Option(a)) yield c => orig(for (b <- xs) yield b).flatMap[Int]({(a) => orig(Option(a)).map[Int]({(c) => orig(c)})})
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  Int => scala/Int#
         |  a => local0
         |  map => scala/Option#map().
         |  c => local1
         |[1:43..1:64): for (b <- xs) yield b => orig(xs).map[Int]({(b) => orig(b)})
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  b => local2
         |[1:71..1:77): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:52..2:108): for (a <- for (b <- xs) yield b; c <- Option(a)) yield c => orig(for (b <- xs) yield b).flatMap[Int]({(a) => orig(Option(a)).map[Int]({(c) => orig(c)})})
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  Int => scala/Int#
         |  a => local3
         |  map => scala/Option#map().
         |  c => local4
         |[2:62..2:83): for (b <- xs) yield b => orig(xs).map[Int]({(b) => orig(b)})
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  b => local5
         |[2:90..2:96): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of assignment operators in a class that a macro annotation keeps",
    """|package ma124
       |class P { def g() = Array(1, 2); def f = { g()(0) += 1 }; def h = { var xs = List(1); xs +:= 0; var s = "a"; s *= 2; xs } }
       |@example.KeepClass class B { def g() = Array(1, 2); def f = { g()(0) += 1 }; def h = { var xs = List(1); xs +:= 0; var s = "a"; s *= 2; xs } }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:20..1:25): Array => *.apply
         |  apply => scala/Array.apply(+5).
         |[1:43..1:46): g() => *.update
         |  update => scala/Array#update().
         |[1:43..1:46): g() => *.apply
         |  apply => scala/Array#apply().
         |[1:77..1:81): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:86..1:92): xs +:= => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[1:86..1:94): xs +:= 0 => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[1:109..1:110): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:39..2:44): Array => *.apply
         |  apply => scala/Array.apply(+5).
         |[2:62..2:65): g() => *.update
         |  update => scala/Array#update().
         |[2:62..2:65): g() => *.apply
         |  apply => scala/Array#apply().
         |[2:96..2:100): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:105..2:111): xs +:= => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[2:105..2:113): xs +:= 0 => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[2:128..2:129): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin
    else
      """|[1:20..1:25): Array => *.apply
         |  apply => scala/Array.apply(+5).
         |[1:43..1:46): g() => *.update
         |  update => scala/Array#update().
         |[1:43..1:46): g() => *.apply
         |  apply => scala/Array#apply().
         |[1:77..1:81): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:86..1:92): xs +:= => *[Int]
         |  Int => scala/Int#
         |[1:109..1:110): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:39..2:44): Array => *.apply
         |  apply => scala/Array.apply(+5).
         |[2:62..2:65): g() => *.update
         |  update => scala/Array#update().
         |[2:62..2:65): g() => *.apply
         |  apply => scala/Array#apply().
         |[2:96..2:100): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:105..2:111): xs +:= => *[Int]
         |  Int => scala/Int#
         |[2:128..2:129): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of defaults in a class that a macro annotation keeps",
    """|package ma125
       |class P { def f(x: Option[Int] = Option(1), y: List[Int] = List(2)) = x; def g(a: Int = 1, b: Option[Int])(implicit o: Ordering[Int]) = a; def h = g(b = Option(1)); def k[T](xs: List[T] = Nil): List[T] = xs; def l = k(); case class D(x: Option[Int] = Option(1)); def m = D().copy() }
       |@example.KeepClass class B { def f(x: Option[Int] = Option(1), y: List[Int] = List(2)) = x; def g(a: Int = 1, b: Option[Int])(implicit o: Ordering[Int]) = a; def h = g(b = Option(1)); def k[T](xs: List[T] = Nil): List[T] = xs; def l = k(); case class D(x: Option[Int] = Option(1)); def m = D().copy() }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:33..1:39): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:59..1:63): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:147..1:163): g(b = Option(1)) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[1:153..1:159): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:216..1:217): k => *[Nothing]
         |  Nothing => scala/Nothing#
         |[1:251..1:257): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:271..1:272): D => *.apply
         |  apply => ma125/P#D.apply().
         |[2:52..2:58): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:78..2:82): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:166..2:182): g(b = Option(1)) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:172..2:178): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:235..2:236): k => *[Nothing]
         |  Nothing => scala/Nothing#
         |[2:270..2:276): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:290..2:291): D => *.apply
         |  apply => ma125/B#D.apply().
         |""".stripMargin
    else
      """|[1:33..1:39): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:59..1:63): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:147..1:163): g(b = Option(1)) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[1:153..1:159): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:216..1:217): k => *[Nothing]
         |  Nothing => scala/Nothing#
         |[1:251..1:257): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:271..1:272): D => *.apply
         |  apply => ma125/P#D.apply().
         |[2:52..2:58): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:78..2:82): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:166..2:182): g(b = Option(1)) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:172..2:178): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:235..2:236): k => *[Nothing]
         |  Nothing => scala/Nothing#
         |[2:270..2:276): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:290..2:291): D => *.apply
         |  apply => ma125/B#D.apply().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of chains in a class that a macro annotation keeps",
    """|package ma126
       |class P { def f = List((1, 2)).sorted; def g(xs: List[Int]) = xs.map(x => x + 1).filter(_ > 0).sorted }
       |@example.KeepClass class B { def f = List((1, 2)).sorted; def g(xs: List[Int]) = xs.map(x => x + 1).filter(_ > 0).sorted }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:18..1:22): List => *.apply[Tuple2[Int, Int]]
         |  apply => scala/collection/immutable/List.apply().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[1:18..1:37): List((1, 2)).sorted => *(Ordering.Tuple2[Int, Int](Int, Int))
         |  Ordering => scala/math/Ordering.
         |  Tuple2 => scala/math/Ordering.Tuple2().
         |  Int => scala/Int#
         |  Int => scala/math/Ordering.Int.
         |[1:18..1:37): List((1, 2)).sorted => *[Tuple2[Int, Int]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[1:62..1:68): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[1:62..1:80): xs.map(x => x + 1) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[1:62..1:101): xs.map(x => x + 1).filter(_ > 0).sorted => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[1:62..1:101): xs.map(x => x + 1).filter(_ > 0).sorted => *[Int]
         |  Int => scala/Int#
         |[2:37..2:41): List => *.apply[Tuple2[Int, Int]]
         |  apply => scala/collection/immutable/List.apply().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:37..2:56): List((1, 2)).sorted => *(Ordering.Tuple2[Int, Int](Int, Int))
         |  Ordering => scala/math/Ordering.
         |  Tuple2 => scala/math/Ordering.Tuple2().
         |  Int => scala/Int#
         |  Int => scala/math/Ordering.Int.
         |[2:37..2:56): List((1, 2)).sorted => *[Tuple2[Int, Int]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:81..2:87): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[2:81..2:99): xs.map(x => x + 1) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[2:81..2:120): xs.map(x => x + 1).filter(_ > 0).sorted => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:81..2:120): xs.map(x => x + 1).filter(_ > 0).sorted => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:18..1:22): List => *.apply[Tuple2[Int, Int]]
         |  apply => scala/collection/IterableFactory#apply().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[1:18..1:37): List((1, 2)).sorted => *(Ordering.Tuple2[Int, Int](Int, Int))
         |  Ordering => scala/math/Ordering.
         |  Tuple2 => scala/math/Ordering.Tuple2().
         |  Int => scala/Int#
         |  Int => scala/math/Ordering.Int.
         |[1:18..1:37): List((1, 2)).sorted => *[Tuple2[Int, Int]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[1:62..1:68): xs.map => *[Int]
         |  Int => scala/Int#
         |[1:62..1:101): xs.map(x => x + 1).filter(_ > 0).sorted => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[1:62..1:101): xs.map(x => x + 1).filter(_ > 0).sorted => *[Int]
         |  Int => scala/Int#
         |[2:37..2:41): List => *.apply[Tuple2[Int, Int]]
         |  apply => scala/collection/IterableFactory#apply().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:37..2:56): List((1, 2)).sorted => *(Ordering.Tuple2[Int, Int](Int, Int))
         |  Ordering => scala/math/Ordering.
         |  Tuple2 => scala/math/Ordering.Tuple2().
         |  Int => scala/Int#
         |  Int => scala/math/Ordering.Int.
         |[2:37..2:56): List((1, 2)).sorted => *[Tuple2[Int, Int]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[2:81..2:87): xs.map => *[Int]
         |  Int => scala/Int#
         |[2:81..2:120): xs.map(x => x + 1).filter(_ > 0).sorted => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:81..2:120): xs.map(x => x + 1).filter(_ > 0).sorted => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of lambdas in a class that a macro annotation keeps",
    """|package ma147
       |class P { def h = { Option(1).fold(0)(_ + 1); -BigInt(1); List(1).foreach { x => println(x) } } }
       |@example.KeepClass class B { def h = { Option(1).fold(0)(_ + 1); -BigInt(1); List(1).foreach { x => println(x) } } }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:20..1:26): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:20..1:34): Option(1).fold => *[Int]
         |  Int => scala/Int#
         |[1:47..1:53): BigInt => *.apply
         |  apply => scala/math/BigInt.apply().
         |[1:58..1:62): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:58..1:73): List(1).foreach => *[Unit]
         |  Unit => scala/Unit#
         |[2:39..2:45): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:39..2:53): Option(1).fold => *[Int]
         |  Int => scala/Int#
         |[2:66..2:72): BigInt => *.apply
         |  apply => scala/math/BigInt.apply().
         |[2:77..2:81): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:77..2:92): List(1).foreach => *[Unit]
         |  Unit => scala/Unit#
         |""".stripMargin
    else
      """|[1:20..1:26): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:20..1:34): Option(1).fold => *[Int]
         |  Int => scala/Int#
         |[1:47..1:53): BigInt => *.apply
         |  apply => scala/math/BigInt.apply().
         |[1:58..1:62): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:58..1:73): List(1).foreach => *[Unit]
         |  Unit => scala/Unit#
         |[2:39..2:45): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:39..2:53): Option(1).fold => *[Int]
         |  Int => scala/Int#
         |[2:66..2:72): BigInt => *.apply
         |  apply => scala/math/BigInt.apply().
         |[2:77..2:81): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:77..2:92): List(1).foreach => *[Unit]
         |  Unit => scala/Unit#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of patterns in a class that a macro annotation keeps",
    """|package ma148
       |class P { def i(x: Any) = (x match { case s: String => s; case _ => "" }).reverse; def j(m: Map[Int, Int]) = m.map { case (k, v) => k -> v }.toList.sortBy(_._1) }
       |@example.KeepClass class B { def i(x: Any) = (x match { case s: String => s; case _ => "" }).reverse; def j(m: Map[Int, Int]) = m.map { case (k, v) => k -> v }.toList.sortBy(_._1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:27..1:72): x match { case s: String => s; case _ => "" } => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:109..1:114): m.map => *[Tuple2[Int, Int], Map[Int, Int]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  Map => scala/collection/immutable/Map#
         |[1:109..1:140): m.map { case (k, v) => k -> v } => *(Map.canBuildFrom[Int, Int])
         |  Map => scala/collection/immutable/Map.
         |  canBuildFrom => scala/collection/immutable/Map.canBuildFrom().
         |  Int => scala/Int#
         |[1:109..1:154): m.map { case (k, v) => k -> v }.toList.sortBy => *[Int]
         |  Int => scala/Int#
         |[1:109..1:160): m.map { case (k, v) => k -> v }.toList.sortBy(_._1) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[1:132..1:133): k => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[1:132..1:136): k -> => *[Int]
         |  Int => scala/Int#
         |[2:46..2:91): x match { case s: String => s; case _ => "" } => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:128..2:133): m.map => *[Tuple2[Int, Int], Map[Int, Int]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  Map => scala/collection/immutable/Map#
         |[2:128..2:159): m.map { case (k, v) => k -> v } => *(Map.canBuildFrom[Int, Int])
         |  Map => scala/collection/immutable/Map.
         |  canBuildFrom => scala/collection/immutable/Map.canBuildFrom().
         |  Int => scala/Int#
         |[2:128..2:173): m.map { case (k, v) => k -> v }.toList.sortBy => *[Int]
         |  Int => scala/Int#
         |[2:128..2:179): m.map { case (k, v) => k -> v }.toList.sortBy(_._1) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:151..2:152): k => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:151..2:155): k -> => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:27..1:72): x match { case s: String => s; case _ => "" } => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:109..1:114): m.map => *[Int, Int]
         |  Int => scala/Int#
         |[1:109..1:154): m.map { case (k, v) => k -> v }.toList.sortBy => *[Int]
         |  Int => scala/Int#
         |[1:109..1:160): m.map { case (k, v) => k -> v }.toList.sortBy(_._1) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[1:132..1:133): k => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[1:132..1:136): k -> => *[Int]
         |  Int => scala/Int#
         |[2:46..2:91): x match { case s: String => s; case _ => "" } => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:128..2:133): m.map => *[Int, Int]
         |  Int => scala/Int#
         |[2:128..2:173): m.map { case (k, v) => k -> v }.toList.sortBy => *[Int]
         |  Int => scala/Int#
         |[2:128..2:179): m.map { case (k, v) => k -> v }.toList.sortBy(_._1) => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:151..2:152): k => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:151..2:155): k -> => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of defaults that a macro annotation copies",
    """|package ma127
       |class P { def f(x: Option[Int] = Option(1)) = x }
       |@example.AppendGenericForwarders class K { def f(x: Option[Int] = Option(1)) = x }
       |@example.RenameGenericDefs class R { def f[T](x: Option[Int] = Option(1)) = x }
       |""".stripMargin,
    """|[1:33..1:39): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:66..2:72): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[3:63..3:69): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "synthetics of nested def macros and an anonymous class in a class that a macro annotation keeps",
    """|package ma128
       |class P { def f = example.ExpansionSynthetics.implicitParam(example.ExpansionSynthetics.implicitParam(Option(1).get)); def g = new Ordering[Int] { def compare(a: Int, b: Int) = Option(a).get.compare(b) } }
       |@example.KeepClass class B { def f = example.ExpansionSynthetics.implicitParam(example.ExpansionSynthetics.implicitParam(Option(1).get)); def g = new Ordering[Int] { def compare(a: Int, b: Int) = Option(a).get.compare(b) } }
       |""".stripMargin,
    """|[1:18..1:117): example.ExpansionSynthetics.implicitParam(example.ExpansionSynthetics.implicitParam(Option(1).get)) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[1:60..1:116): example.ExpansionSynthetics.implicitParam(Option(1).get) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[1:102..1:108): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[1:177..1:183): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[1:177..1:190): Option(a).get => intWrapper(*)
       |  intWrapper => scala/LowPriorityImplicits#intWrapper().
       |[2:37..2:136): example.ExpansionSynthetics.implicitParam(example.ExpansionSynthetics.implicitParam(Option(1).get)) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:79..2:135): example.ExpansionSynthetics.implicitParam(Option(1).get) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:121..2:127): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:196..2:202): Option => *.apply[Int]
       |  apply => scala/Option.apply().
       |  Int => scala/Int#
       |[2:196..2:209): Option(a).get => intWrapper(*)
       |  intWrapper => scala/LowPriorityImplicits#intWrapper().
       |""".stripMargin,
  )

  synthetics(
    "synthetics of bare calls of apply and map in a companion and a trait that a macro annotation keeps",
    """|package ma129
       |class P(x: Int)
       |object P { def apply(x: Int, y: Int): P = apply(x + y); def apply(x: Int): P = new P(x) }
       |@example.KeepClass class C(x: Int)
       |object C { def apply(x: Int, y: Int): C = apply(x + y); def apply(x: Int): C = new C(x) }
       |trait F[G[_]] { def map[A, D](fa: G[A])(f: A => D): G[D]; def as[A, D](fa: G[A], d: D): G[D] = map(fa)(_ => d) }
       |@example.KeepClass trait H[G[_]] { def map[A, D](fa: G[A])(f: A => D): G[D]; def as[A, D](fa: G[A], d: D): G[D] = map(fa)(_ => d) }
       |""".stripMargin,
    """|[5:95..5:98): map => *[A, D]
       |  A => ma129/F#as().[A]
       |  D => ma129/F#as().[D]
       |[6:114..6:117): map => *[A, D]
       |  A => ma129/H#as().[A]
       |  D => ma129/H#as().[D]
       |""".stripMargin,
  )

  occurrences(
    "bare calls of apply and map in a companion and a trait that a macro annotation keeps",
    """|package ma129
       |class P(x: Int)
       |object P { def apply(x: Int, y: Int): P = apply(x + y); def apply(x: Int): P = new P(x) }
       |@example.KeepClass class C(x: Int)
       |object C { def apply(x: Int, y: Int): C = apply(x + y); def apply(x: Int): C = new C(x) }
       |trait F[G[_]] { def map[A, D](fa: G[A])(f: A => D): G[D]; def as[A, D](fa: G[A], d: D): G[D] = map(fa)(_ => d) }
       |@example.KeepClass trait H[G[_]] { def map[A, D](fa: G[A])(f: A => D): G[D]; def as[A, D](fa: G[A], d: D): G[D] = map(fa)(_ => d) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:13): ma129 <= ma129/
         |[1:6..1:7): P <= ma129/P#
         |[1:7..1:7):  <= ma129/P#`<init>`().
         |[1:8..1:9): x <= ma129/P#`<init>`().(x)
         |[1:8..1:9): x <= ma129/P#x.
         |[1:11..1:14): Int => scala/Int#
         |[2:7..2:8): P <= ma129/P.
         |[2:15..2:20): apply <= ma129/P.apply().
         |[2:21..2:22): x <= ma129/P.apply().(x)
         |[2:24..2:27): Int => scala/Int#
         |[2:29..2:30): y <= ma129/P.apply().(y)
         |[2:32..2:35): Int => scala/Int#
         |[2:38..2:39): P => ma129/P#
         |[2:42..2:47): apply => ma129/P.apply(+1).
         |[2:48..2:49): x => ma129/P.apply().(x)
         |[2:50..2:51): + => scala/Int#`+`(+4).
         |[2:52..2:53): y => ma129/P.apply().(y)
         |[2:60..2:65): apply <= ma129/P.apply(+1).
         |[2:66..2:67): x <= ma129/P.apply(+1).(x)
         |[2:69..2:72): Int => scala/Int#
         |[2:75..2:76): P => ma129/P#
         |[2:83..2:84): P => ma129/P#
         |[2:84..2:84):  => ma129/P#`<init>`().
         |[2:85..2:86): x => ma129/P.apply(+1).(x)
         |[3:1..3:8): example => example/
         |[3:9..3:18): KeepClass => example/KeepClass#
         |[3:25..3:26): C <= ma129/C#
         |[3:26..3:26):  <= ma129/C#`<init>`().
         |[3:27..3:28): x <= ma129/C#`<init>`().(x)
         |[3:27..3:28): x <= ma129/C#x.
         |[3:30..3:33): Int => scala/Int#
         |[4:7..4:8): C <= ma129/C.
         |[4:15..4:20): apply <= ma129/C.apply().
         |[4:21..4:22): x <= ma129/C.apply().(x)
         |[4:24..4:27): Int => scala/Int#
         |[4:29..4:30): y <= ma129/C.apply().(y)
         |[4:32..4:35): Int => scala/Int#
         |[4:38..4:39): C => ma129/C#
         |[4:42..4:47): apply => ma129/C.apply(+1).
         |[4:48..4:49): x => ma129/C.apply().(x)
         |[4:50..4:51): + => scala/Int#`+`(+4).
         |[4:52..4:53): y => ma129/C.apply().(y)
         |[4:60..4:65): apply <= ma129/C.apply(+1).
         |[4:66..4:67): x <= ma129/C.apply(+1).(x)
         |[4:69..4:72): Int => scala/Int#
         |[4:75..4:76): C => ma129/C#
         |[4:83..4:84): C => ma129/C#
         |[4:84..4:84):  => ma129/C#`<init>`().
         |[4:85..4:86): x => ma129/C.apply(+1).(x)
         |[5:6..5:7): F <= ma129/F#
         |[5:8..5:9): G <= ma129/F#[G]
         |[5:10..5:11): _ <= ma129/F#[G][_$$1]
         |[5:14..5:14):  <= ma129/F#`<init>`().
         |[5:20..5:23): map <= ma129/F#map().
         |[5:24..5:25): A <= ma129/F#map().[A]
         |[5:27..5:28): D <= ma129/F#map().[D]
         |[5:30..5:32): fa <= ma129/F#map().(fa)
         |[5:34..5:35): G => ma129/F#[G]
         |[5:36..5:37): A => ma129/F#map().[A]
         |[5:40..5:41): f <= ma129/F#map().(f)
         |[5:43..5:44): A => ma129/F#map().[A]
         |[5:48..5:49): D => ma129/F#map().[D]
         |[5:52..5:53): G => ma129/F#[G]
         |[5:54..5:55): D => ma129/F#map().[D]
         |[5:62..5:64): as <= ma129/F#as().
         |[5:65..5:66): A <= ma129/F#as().[A]
         |[5:68..5:69): D <= ma129/F#as().[D]
         |[5:71..5:73): fa <= ma129/F#as().(fa)
         |[5:75..5:76): G => ma129/F#[G]
         |[5:77..5:78): A => ma129/F#as().[A]
         |[5:81..5:82): d <= ma129/F#as().(d)
         |[5:84..5:85): D => ma129/F#as().[D]
         |[5:88..5:89): G => ma129/F#[G]
         |[5:90..5:91): D => ma129/F#as().[D]
         |[5:95..5:98): map => ma129/F#map().
         |[5:99..5:101): fa => ma129/F#as().(fa)
         |[5:103..5:104): _ <= local0
         |[5:108..5:109): d => ma129/F#as().(d)
         |[6:1..6:8): example => example/
         |[6:9..6:18): KeepClass => example/KeepClass#
         |[6:25..6:26): H <= ma129/H#
         |[6:27..6:28): G <= ma129/H#[G]
         |[6:29..6:30): _ <= ma129/H#[G][_$$1]
         |[6:33..6:33):  <= ma129/H#`<init>`().
         |[6:39..6:42): map <= ma129/H#map().
         |[6:43..6:44): A <= ma129/H#map().[A]
         |[6:46..6:47): D <= ma129/H#map().[D]
         |[6:49..6:51): fa <= ma129/H#map().(fa)
         |[6:53..6:54): G => ma129/H#[G]
         |[6:55..6:56): A => ma129/H#map().[A]
         |[6:59..6:60): f <= ma129/H#map().(f)
         |[6:62..6:63): A => ma129/H#map().[A]
         |[6:67..6:68): D => ma129/H#map().[D]
         |[6:71..6:72): G => ma129/H#[G]
         |[6:73..6:74): D => ma129/H#map().[D]
         |[6:81..6:83): as <= ma129/H#as().
         |[6:84..6:85): A <= ma129/H#as().[A]
         |[6:87..6:88): D <= ma129/H#as().[D]
         |[6:90..6:92): fa <= ma129/H#as().(fa)
         |[6:94..6:95): G => ma129/H#[G]
         |[6:96..6:97): A => ma129/H#as().[A]
         |[6:100..6:101): d <= ma129/H#as().(d)
         |[6:103..6:104): D => ma129/H#as().[D]
         |[6:107..6:108): G => ma129/H#[G]
         |[6:109..6:110): D => ma129/H#as().[D]
         |[6:114..6:117): map => ma129/H#map().
         |[6:118..6:120): fa => ma129/H#as().(fa)
         |[6:122..6:123): _ <= local1
         |[6:127..6:128): d => ma129/H#as().(d)
         |""".stripMargin
    else
      """|[0:8..0:13): ma129 <= ma129/
         |[1:6..1:7): P <= ma129/P#
         |[1:7..1:7):  <= ma129/P#`<init>`().
         |[1:8..1:9): x <= ma129/P#`<init>`().(x)
         |[1:8..1:9): x <= ma129/P#x.
         |[1:11..1:14): Int => scala/Int#
         |[2:7..2:8): P <= ma129/P.
         |[2:15..2:20): apply <= ma129/P.apply().
         |[2:21..2:22): x <= ma129/P.apply().(x)
         |[2:24..2:27): Int => scala/Int#
         |[2:29..2:30): y <= ma129/P.apply().(y)
         |[2:32..2:35): Int => scala/Int#
         |[2:38..2:39): P => ma129/P#
         |[2:42..2:47): apply => ma129/P.apply(+1).
         |[2:48..2:49): x => ma129/P.apply().(x)
         |[2:50..2:51): + => scala/Int#`+`(+4).
         |[2:52..2:53): y => ma129/P.apply().(y)
         |[2:60..2:65): apply <= ma129/P.apply(+1).
         |[2:66..2:67): x <= ma129/P.apply(+1).(x)
         |[2:69..2:72): Int => scala/Int#
         |[2:75..2:76): P => ma129/P#
         |[2:83..2:84): P => ma129/P#
         |[2:84..2:84):  => ma129/P#`<init>`().
         |[2:85..2:86): x => ma129/P.apply(+1).(x)
         |[3:1..3:8): example => example/
         |[3:9..3:18): KeepClass => example/KeepClass#
         |[3:25..3:26): C <= ma129/C#
         |[3:26..3:26):  <= ma129/C#`<init>`().
         |[3:27..3:28): x <= ma129/C#`<init>`().(x)
         |[3:27..3:28): x <= ma129/C#x.
         |[3:30..3:33): Int => scala/Int#
         |[4:7..4:8): C <= ma129/C.
         |[4:15..4:20): apply <= ma129/C.apply().
         |[4:21..4:22): x <= ma129/C.apply().(x)
         |[4:24..4:27): Int => scala/Int#
         |[4:29..4:30): y <= ma129/C.apply().(y)
         |[4:32..4:35): Int => scala/Int#
         |[4:38..4:39): C => ma129/C#
         |[4:42..4:47): apply => ma129/C.apply(+1).
         |[4:48..4:49): x => ma129/C.apply().(x)
         |[4:50..4:51): + => scala/Int#`+`(+4).
         |[4:52..4:53): y => ma129/C.apply().(y)
         |[4:60..4:65): apply <= ma129/C.apply(+1).
         |[4:66..4:67): x <= ma129/C.apply(+1).(x)
         |[4:69..4:72): Int => scala/Int#
         |[4:75..4:76): C => ma129/C#
         |[4:83..4:84): C => ma129/C#
         |[4:84..4:84):  => ma129/C#`<init>`().
         |[4:85..4:86): x => ma129/C.apply(+1).(x)
         |[5:6..5:7): F <= ma129/F#
         |[5:8..5:9): G <= ma129/F#[G]
         |[5:10..5:11): _ <= ma129/F#[G][_$$1]
         |[5:14..5:14):  <= ma129/F#`<init>`().
         |[5:20..5:23): map <= ma129/F#map().
         |[5:24..5:25): A <= ma129/F#map().[A]
         |[5:27..5:28): D <= ma129/F#map().[D]
         |[5:30..5:32): fa <= ma129/F#map().(fa)
         |[5:34..5:35): G => ma129/F#[G]
         |[5:36..5:37): A => ma129/F#map().[A]
         |[5:40..5:41): f <= ma129/F#map().(f)
         |[5:43..5:44): A => ma129/F#map().[A]
         |[5:48..5:49): D => ma129/F#map().[D]
         |[5:52..5:53): G => ma129/F#[G]
         |[5:54..5:55): D => ma129/F#map().[D]
         |[5:62..5:64): as <= ma129/F#as().
         |[5:65..5:66): A <= ma129/F#as().[A]
         |[5:68..5:69): D <= ma129/F#as().[D]
         |[5:71..5:73): fa <= ma129/F#as().(fa)
         |[5:75..5:76): G => ma129/F#[G]
         |[5:77..5:78): A => ma129/F#as().[A]
         |[5:81..5:82): d <= ma129/F#as().(d)
         |[5:84..5:85): D => ma129/F#as().[D]
         |[5:88..5:89): G => ma129/F#[G]
         |[5:90..5:91): D => ma129/F#as().[D]
         |[5:95..5:98): map => ma129/F#map().
         |[5:99..5:101): fa => ma129/F#as().(fa)
         |[5:103..5:104): _ <= local0
         |[5:108..5:109): d => ma129/F#as().(d)
         |[6:1..6:8): example => example/
         |[6:9..6:18): KeepClass => example/KeepClass#
         |[6:25..6:26): H <= ma129/H#
         |[6:27..6:28): G <= ma129/H#[G]
         |[6:29..6:30): _ <= ma129/H#[G][_$$2]
         |[6:33..6:33):  <= ma129/H#`<init>`().
         |[6:39..6:42): map <= ma129/H#map().
         |[6:43..6:44): A <= ma129/H#map().[A]
         |[6:46..6:47): D <= ma129/H#map().[D]
         |[6:49..6:51): fa <= ma129/H#map().(fa)
         |[6:53..6:54): G => ma129/H#[G]
         |[6:55..6:56): A => ma129/H#map().[A]
         |[6:59..6:60): f <= ma129/H#map().(f)
         |[6:62..6:63): A => ma129/H#map().[A]
         |[6:67..6:68): D => ma129/H#map().[D]
         |[6:71..6:72): G => ma129/H#[G]
         |[6:73..6:74): D => ma129/H#map().[D]
         |[6:81..6:83): as <= ma129/H#as().
         |[6:84..6:85): A <= ma129/H#as().[A]
         |[6:87..6:88): D <= ma129/H#as().[D]
         |[6:90..6:92): fa <= ma129/H#as().(fa)
         |[6:94..6:95): G => ma129/H#[G]
         |[6:96..6:97): A => ma129/H#as().[A]
         |[6:100..6:101): d <= ma129/H#as().(d)
         |[6:103..6:104): D => ma129/H#as().[D]
         |[6:107..6:108): G => ma129/H#[G]
         |[6:109..6:110): D => ma129/H#as().[D]
         |[6:114..6:117): map => ma129/H#map().
         |[6:118..6:120): fa => ma129/H#as().(fa)
         |[6:122..6:123): _ <= local1
         |[6:127..6:128): d => ma129/H#as().(d)
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a for with a guard between value definitions in a class that a macro annotation keeps",
    """|package ma130
       |class P { def f(xs: List[Int]) = for (x <- xs; y = x + 1; if y > 1; z = y * 2) yield z }
       |@example.KeepClass class B { def f(xs: List[Int]) = for (x <- xs; y = x + 1; if y > 1; z = y * 2) yield z }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:33..1:86): for (x <- xs; y = x + 1; if y > 1; z = y * 2) yield z => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x + 1)})(List.canBuildFrom[Tuple2[Int, Int]]).withFilter({(x$1) => orig(y > 1)}).map[Tuple2[Tuple2[Int, Int], Int], List[Tuple2[Tuple2[Int, Int], Int]]]({(x$3) => orig(z = y * 2)})(List.canBuildFrom[Tuple2[Tuple2[Int, Int], Int]]).map[Int, List[Int]]({(x$4) => orig(z)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local0
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  x$1 => local1
         |  map => scala/collection/generic/FilterMonadic#map().
         |  x$3 => local2
         |  x$4 => local3
         |[2:52..2:105): for (x <- xs; y = x + 1; if y > 1; z = y * 2) yield z => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x + 1)})(List.canBuildFrom[Tuple2[Int, Int]]).withFilter({(x$5) => orig(y > 1)}).map[Tuple2[Tuple2[Int, Int], Int], List[Tuple2[Tuple2[Int, Int], Int]]]({(x$7) => orig(z = y * 2)})(List.canBuildFrom[Tuple2[Tuple2[Int, Int], Int]]).map[Int, List[Int]]({(x$8) => orig(z)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local6
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  x$5 => local7
         |  map => scala/collection/generic/FilterMonadic#map().
         |  x$7 => local8
         |  x$8 => local9
         |""".stripMargin
    else
      """|[1:33..1:86): for (x <- xs; y = x + 1; if y > 1; z = y * 2) yield z => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x + 1)}).withFilter({(x$1) => orig(y > 1)}).map[Tuple2[Tuple2[Int, Int], Int]]({(x$3) => orig(z = y * 2)}).map[Int]({(x$4) => orig(z)})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local0
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  x$1 => local1
         |  map => scala/collection/WithFilter#map().
         |  x$3 => local2
         |  x$4 => local3
         |[2:52..2:105): for (x <- xs; y = x + 1; if y > 1; z = y * 2) yield z => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x + 1)}).withFilter({(x$5) => orig(y > 1)}).map[Tuple2[Tuple2[Int, Int], Int]]({(x$7) => orig(z = y * 2)}).map[Int]({(x$8) => orig(z)})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local6
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  x$5 => local7
         |  map => scala/collection/WithFilter#map().
         |  x$7 => local8
         |  x$8 => local9
         |""".stripMargin,
  )

  synthetics(
    "synthetics of extractor patterns in a for and a partial function in a class that a macro annotation keeps",
    """|package ma131
       |class P { def f(xss: List[List[Int]]) = for (List(a, b) <- xss) yield a + b; def g(xss: List[List[Int]]) = xss.collect { case List(a, b) => a + b } }
       |@example.KeepClass class B { def f(xss: List[List[Int]]) = for (List(a, b) <- xss) yield a + b; def g(xss: List[List[Int]]) = xss.collect { case List(a, b) => a + b } }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:40..1:75): for (List(a, b) <- xss) yield a + b => orig(xss).map[Int, List[Int]]({(x$1) => orig(a + b)})(List.canBuildFrom[Int])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x$1 => local0
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[1:45..1:49): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[1:107..1:118): xss.collect => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[1:107..1:147): xss.collect { case List(a, b) => a + b } => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[1:126..1:130): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[2:59..2:94): for (List(a, b) <- xss) yield a + b => orig(xss).map[Int, List[Int]]({(x$2) => orig(a + b)})(List.canBuildFrom[Int])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x$2 => local13
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[2:64..2:68): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[2:126..2:137): xss.collect => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[2:126..2:166): xss.collect { case List(a, b) => a + b } => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[2:145..2:149): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:40..1:75): for (List(a, b) <- xss) yield a + b => orig(xss).map[Int]({(x$1) => orig(a + b)})
         |  map => scala/collection/WithFilter#map().
         |  Int => scala/Int#
         |  x$1 => local0
         |[1:45..1:49): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[1:107..1:118): xss.collect => *[Int]
         |  Int => scala/Int#
         |[1:126..1:130): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[2:59..2:94): for (List(a, b) <- xss) yield a + b => orig(xss).map[Int]({(x$2) => orig(a + b)})
         |  map => scala/collection/WithFilter#map().
         |  Int => scala/Int#
         |  x$2 => local13
         |[2:64..2:68): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[2:126..2:137): xss.collect => *[Int]
         |  Int => scala/Int#
         |[2:145..2:149): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a parent with an implicit argument of a class that a macro annotation keeps",
    """|package ma132
       |class A(implicit o: Ordering[Int])
       |class P extends A
       |@example.KeepClass class B extends A
       |""".stripMargin,
    "",
  )

  synthetics(
    "synthetics of bare calls of imported apply and map in a class that a macro annotation keeps",
    """|package ma133
       |object Ops { def map[A, C](xs: List[A])(f: A => C): List[C] = xs.map(f); def apply(x: Int): Int = x }
       |class P { import Ops._; def f = map(List(1))(_ + 1); def g = apply(1) }
       |@example.KeepClass class B { import Ops._; def f = map(List(1))(_ + 1); def g = apply(1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:62..1:68): xs.map => *[C, List[C]]
         |  C => ma133/Ops.map().[C]
         |  List => scala/package.List#
         |[1:62..1:71): xs.map(f) => *(List.canBuildFrom[C])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  C => ma133/Ops.map().[C]
         |[2:32..2:35): map => *[Int, Int]
         |  Int => scala/Int#
         |[2:36..2:40): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[3:51..3:54): map => *[Int, Int]
         |  Int => scala/Int#
         |[3:55..3:59): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:62..1:68): xs.map => *[C]
         |  C => ma133/Ops.map().[C]
         |[2:32..2:35): map => *[Int, Int]
         |  Int => scala/Int#
         |[2:36..2:40): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[3:51..3:54): map => *[Int, Int]
         |  Int => scala/Int#
         |[3:55..3:59): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  occurrences(
    "bare calls of imported apply and map in a class that a macro annotation keeps",
    """|package ma133
       |object Ops { def map[A, C](xs: List[A])(f: A => C): List[C] = xs.map(f); def apply(x: Int): Int = x }
       |class P { import Ops._; def f = map(List(1))(_ + 1); def g = apply(1) }
       |@example.KeepClass class B { import Ops._; def f = map(List(1))(_ + 1); def g = apply(1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:13): ma133 <= ma133/
         |[1:7..1:10): Ops <= ma133/Ops.
         |[1:17..1:20): map <= ma133/Ops.map().
         |[1:21..1:22): A <= ma133/Ops.map().[A]
         |[1:24..1:25): C <= ma133/Ops.map().[C]
         |[1:27..1:29): xs <= ma133/Ops.map().(xs)
         |[1:31..1:35): List => scala/package.List#
         |[1:36..1:37): A => ma133/Ops.map().[A]
         |[1:40..1:41): f <= ma133/Ops.map().(f)
         |[1:43..1:44): A => ma133/Ops.map().[A]
         |[1:48..1:49): C => ma133/Ops.map().[C]
         |[1:52..1:56): List => scala/package.List#
         |[1:57..1:58): C => ma133/Ops.map().[C]
         |[1:62..1:64): xs => ma133/Ops.map().(xs)
         |[1:65..1:68): map => scala/collection/immutable/List#map().
         |[1:69..1:70): f => ma133/Ops.map().(f)
         |[1:77..1:82): apply <= ma133/Ops.apply().
         |[1:83..1:84): x <= ma133/Ops.apply().(x)
         |[1:86..1:89): Int => scala/Int#
         |[1:92..1:95): Int => scala/Int#
         |[1:98..1:99): x => ma133/Ops.apply().(x)
         |[2:6..2:7): P <= ma133/P#
         |[2:8..2:8):  <= ma133/P#`<init>`().
         |[2:17..2:20): Ops => ma133/Ops.
         |[2:28..2:29): f <= ma133/P#f().
         |[2:32..2:35): map => ma133/Ops.map().
         |[2:36..2:40): List => scala/collection/immutable/List.
         |[2:45..2:46): _ <= local0
         |[2:47..2:48): + => scala/Int#`+`(+4).
         |[2:57..2:58): g <= ma133/P#g().
         |[2:61..2:66): apply => ma133/Ops.apply().
         |[3:1..3:8): example => example/
         |[3:9..3:18): KeepClass => example/KeepClass#
         |[3:25..3:26): B <= ma133/B#
         |[3:27..3:27):  <= ma133/B#`<init>`().
         |[3:36..3:39): Ops => ma133/Ops.
         |[3:47..3:48): f <= ma133/B#f().
         |[3:51..3:54): map => ma133/Ops.map().
         |[3:55..3:59): List => scala/collection/immutable/List.
         |[3:64..3:65): _ <= local1
         |[3:66..3:67): + => scala/Int#`+`(+4).
         |[3:76..3:77): g <= ma133/B#g().
         |[3:80..3:85): apply => ma133/Ops.apply().
         |""".stripMargin
    else
      """|[0:8..0:13): ma133 <= ma133/
         |[1:7..1:10): Ops <= ma133/Ops.
         |[1:17..1:20): map <= ma133/Ops.map().
         |[1:21..1:22): A <= ma133/Ops.map().[A]
         |[1:24..1:25): C <= ma133/Ops.map().[C]
         |[1:27..1:29): xs <= ma133/Ops.map().(xs)
         |[1:31..1:35): List => scala/package.List#
         |[1:36..1:37): A => ma133/Ops.map().[A]
         |[1:40..1:41): f <= ma133/Ops.map().(f)
         |[1:43..1:44): A => ma133/Ops.map().[A]
         |[1:48..1:49): C => ma133/Ops.map().[C]
         |[1:52..1:56): List => scala/package.List#
         |[1:57..1:58): C => ma133/Ops.map().[C]
         |[1:62..1:64): xs => ma133/Ops.map().(xs)
         |[1:65..1:68): map => scala/collection/immutable/List#map().
         |[1:69..1:70): f => ma133/Ops.map().(f)
         |[1:77..1:82): apply <= ma133/Ops.apply().
         |[1:83..1:84): x <= ma133/Ops.apply().(x)
         |[1:86..1:89): Int => scala/Int#
         |[1:92..1:95): Int => scala/Int#
         |[1:98..1:99): x => ma133/Ops.apply().(x)
         |[2:6..2:7): P <= ma133/P#
         |[2:8..2:8):  <= ma133/P#`<init>`().
         |[2:17..2:20): Ops => ma133/Ops.
         |[2:28..2:29): f <= ma133/P#f().
         |[2:32..2:35): map => ma133/Ops.map().
         |[2:36..2:40): List => scala/package.List.
         |[2:45..2:46): _ <= local0
         |[2:47..2:48): + => scala/Int#`+`(+4).
         |[2:57..2:58): g <= ma133/P#g().
         |[2:61..2:66): apply => ma133/Ops.apply().
         |[3:1..3:8): example => example/
         |[3:9..3:18): KeepClass => example/KeepClass#
         |[3:25..3:26): B <= ma133/B#
         |[3:27..3:27):  <= ma133/B#`<init>`().
         |[3:36..3:39): Ops => ma133/Ops.
         |[3:47..3:48): f <= ma133/B#f().
         |[3:51..3:54): map => ma133/Ops.map().
         |[3:55..3:59): List => scala/package.List.
         |[3:64..3:65): _ <= local1
         |[3:66..3:67): + => scala/Int#`+`(+4).
         |[3:76..3:77): g <= ma133/B#g().
         |[3:80..3:85): apply => ma133/Ops.apply().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a for over a field named map and a call of a field named apply in a class that a macro annotation keeps",
    """|package ma134
       |class P { val map = Map(1 -> 2); def f = for ((k, v) <- map) yield k + v; val apply = List(1); def g = apply(0) }
       |@example.KeepClass class B { val map = Map(1 -> 2); def f = for ((k, v) <- map) yield k + v; val apply = List(1); def g = apply(0) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:20..1:23): Map => *.apply[Int, Int]
         |  apply => scala/collection/generic/GenMapFactory#apply().
         |  Int => scala/Int#
         |[1:24..1:25): 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[1:24..1:28): 1 -> => *[Int]
         |  Int => scala/Int#
         |[1:41..1:72): for ((k, v) <- map) yield k + v => orig(map).map[Int, Iterable[Int]]({(x$1) => orig(k + v)})(Iterable.canBuildFrom[Int])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Int => scala/Int#
         |  Iterable => scala/collection/immutable/Iterable#
         |  x$1 => local0
         |  Iterable => scala/collection/immutable/Iterable.
         |  canBuildFrom => scala/collection/immutable/Iterable.canBuildFrom().
         |[1:86..1:90): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:103..1:108): apply => *.apply
         |  apply => scala/collection/LinearSeqOptimized#apply().
         |[2:39..2:42): Map => *.apply[Int, Int]
         |  apply => scala/collection/generic/GenMapFactory#apply().
         |  Int => scala/Int#
         |[2:43..2:44): 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:43..2:47): 1 -> => *[Int]
         |  Int => scala/Int#
         |[2:60..2:91): for ((k, v) <- map) yield k + v => orig(map).map[Int, Iterable[Int]]({(x$2) => orig(k + v)})(Iterable.canBuildFrom[Int])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Int => scala/Int#
         |  Iterable => scala/collection/immutable/Iterable#
         |  x$2 => local3
         |  Iterable => scala/collection/immutable/Iterable.
         |  canBuildFrom => scala/collection/immutable/Iterable.canBuildFrom().
         |[2:105..2:109): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:122..2:127): apply => *.apply
         |  apply => scala/collection/LinearSeqOptimized#apply().
         |""".stripMargin
    else
      """|[1:20..1:23): Map => *.apply[Int, Int]
         |  apply => scala/collection/MapFactory#apply().
         |  Int => scala/Int#
         |[1:24..1:25): 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[1:24..1:28): 1 -> => *[Int]
         |  Int => scala/Int#
         |[1:41..1:72): for ((k, v) <- map) yield k + v => orig(map).map[Int]({(x$1) => orig(k + v)})
         |  map => scala/collection/IterableOps.WithFilter#map().
         |  Int => scala/Int#
         |  x$1 => local0
         |[1:86..1:90): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:103..1:108): apply => *.apply
         |  apply => scala/collection/LinearSeqOps#apply().
         |[2:39..2:42): Map => *.apply[Int, Int]
         |  apply => scala/collection/MapFactory#apply().
         |  Int => scala/Int#
         |[2:43..2:44): 1 => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:43..2:47): 1 -> => *[Int]
         |  Int => scala/Int#
         |[2:60..2:91): for ((k, v) <- map) yield k + v => orig(map).map[Int]({(x$2) => orig(k + v)})
         |  map => scala/collection/IterableOps.WithFilter#map().
         |  Int => scala/Int#
         |  x$2 => local3
         |[2:105..2:109): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:122..2:127): apply => *.apply
         |  apply => scala/collection/LinearSeqOps#apply().
         |""".stripMargin,
  )

  occurrences(
    "a for over a field named map and a call of a field named apply in a class that a macro annotation keeps",
    """|package ma134
       |class P { val map = Map(1 -> 2); def f = for ((k, v) <- map) yield k + v; val apply = List(1); def g = apply(0) }
       |@example.KeepClass class B { val map = Map(1 -> 2); def f = for ((k, v) <- map) yield k + v; val apply = List(1); def g = apply(0) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:13): ma134 <= ma134/
         |[1:6..1:7): P <= ma134/P#
         |[1:8..1:8):  <= ma134/P#`<init>`().
         |[1:14..1:17): map <= ma134/P#map.
         |[1:20..1:23): Map => scala/Predef.Map.
         |[1:26..1:28): -> => scala/Predef.ArrowAssoc#`->`().
         |[1:37..1:38): f <= ma134/P#f().
         |[1:47..1:48): k <= local1
         |[1:50..1:51): v <= local2
         |[1:56..1:59): map => ma134/P#map.
         |[1:67..1:68): k => local1
         |[1:69..1:70): + => scala/Int#`+`(+4).
         |[1:71..1:72): v => local2
         |[1:78..1:83): apply <= ma134/P#apply.
         |[1:86..1:90): List => scala/collection/immutable/List.
         |[1:99..1:100): g <= ma134/P#g().
         |[1:103..1:108): apply => ma134/P#apply.
         |[2:1..2:8): example => example/
         |[2:9..2:18): KeepClass => example/KeepClass#
         |[2:25..2:26): B <= ma134/B#
         |[2:27..2:27):  <= ma134/B#`<init>`().
         |[2:33..2:36): map <= ma134/B#map.
         |[2:39..2:42): Map => scala/Predef.Map.
         |[2:45..2:47): -> => scala/Predef.ArrowAssoc#`->`().
         |[2:56..2:57): f <= ma134/B#f().
         |[2:75..2:78): map => ma134/B#map.
         |[2:86..2:87): k => local4
         |[2:88..2:89): + => scala/Int#`+`(+4).
         |[2:90..2:91): v => local5
         |[2:97..2:102): apply <= ma134/B#apply.
         |[2:105..2:109): List => scala/collection/immutable/List.
         |[2:118..2:119): g <= ma134/B#g().
         |[2:122..2:127): apply => ma134/B#apply.
         |""".stripMargin
    else
      """|[0:8..0:13): ma134 <= ma134/
         |[1:6..1:7): P <= ma134/P#
         |[1:8..1:8):  <= ma134/P#`<init>`().
         |[1:14..1:17): map <= ma134/P#map.
         |[1:20..1:23): Map => scala/Predef.Map.
         |[1:26..1:28): -> => scala/Predef.ArrowAssoc#`->`().
         |[1:37..1:38): f <= ma134/P#f().
         |[1:47..1:48): k <= local1
         |[1:50..1:51): v <= local2
         |[1:56..1:59): map => ma134/P#map.
         |[1:67..1:68): k => local1
         |[1:69..1:70): + => scala/Int#`+`(+4).
         |[1:71..1:72): v => local2
         |[1:78..1:83): apply <= ma134/P#apply.
         |[1:86..1:90): List => scala/package.List.
         |[1:99..1:100): g <= ma134/P#g().
         |[1:103..1:108): apply => ma134/P#apply.
         |[2:1..2:8): example => example/
         |[2:9..2:18): KeepClass => example/KeepClass#
         |[2:25..2:26): B <= ma134/B#
         |[2:27..2:27):  <= ma134/B#`<init>`().
         |[2:33..2:36): map <= ma134/B#map.
         |[2:39..2:42): Map => scala/Predef.Map.
         |[2:45..2:47): -> => scala/Predef.ArrowAssoc#`->`().
         |[2:56..2:57): f <= ma134/B#f().
         |[2:75..2:78): map => ma134/B#map.
         |[2:86..2:87): k => local4
         |[2:88..2:89): + => scala/Int#`+`(+4).
         |[2:90..2:91): v => local5
         |[2:97..2:102): apply <= ma134/B#apply.
         |[2:105..2:109): List => scala/package.List.
         |[2:118..2:119): g <= ma134/B#g().
         |[2:122..2:127): apply => ma134/B#apply.
         |""".stripMargin,
  )

  synthetics(
    "synthetics of fors with blocks, runs of value definitions and guards in a class that a macro annotation keeps",
    """|package ma135
       |class P { def f(xs: List[Int]) = for (x <- xs) yield { val y = x + 1; (x, y) }; def g(xs: List[Int]) = for (x <- xs; y = x; if y > 0; z = y; if z > 1) yield z; def h(xs: List[Int]) = for (x <- xs; y = x + 1) println(y); def k(xs: List[Int]) = for (x <- xs; y = x; z <- List(y)) yield z }
       |@example.KeepClass class B { def f(xs: List[Int]) = for (x <- xs) yield { val y = x + 1; (x, y) }; def g(xs: List[Int]) = for (x <- xs; y = x; if y > 0; z = y; if z > 1) yield z; def h(xs: List[Int]) = for (x <- xs; y = x + 1) println(y); def k(xs: List[Int]) = for (x <- xs; y = x; z <- List(y)) yield z }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:33..1:78): for (x <- xs) yield { val y = x + 1; (x, y) } => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig({ val y = x + 1; (x, y) })})(List.canBuildFrom[Tuple2[Int, Int]])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local0
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[1:103..1:158): for (x <- xs; y = x; if y > 0; z = y; if z > 1) yield z => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x)})(List.canBuildFrom[Tuple2[Int, Int]]).withFilter({(x$1) => orig(y > 0)}).map[Tuple2[Tuple2[Int, Int], Int], List[Tuple2[Tuple2[Int, Int], Int]]]({(x$3) => orig(z = y)})(List.canBuildFrom[Tuple2[Tuple2[Int, Int], Int]]).withFilter({(x$4) => orig(z > 1)}).map[Int, List[Int]]({(x$5) => orig(z)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local2
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  x$1 => local3
         |  map => scala/collection/generic/FilterMonadic#map().
         |  x$3 => local4
         |  x$4 => local5
         |  x$5 => local6
         |[1:183..1:218): for (x <- xs; y = x + 1) println(y) => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x + 1)})(List.canBuildFrom[Tuple2[Int, Int]]).foreach[Unit]({(x$6) => orig(println(y))})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local9
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  foreach => scala/collection/immutable/List#foreach().
         |  Unit => scala/Unit#
         |  x$6 => local10
         |[1:243..1:285): for (x <- xs; y = x; z <- List(y)) yield z => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x)})(List.canBuildFrom[Tuple2[Int, Int]]).flatMap[Int, List[Int]]({(x$7) => orig(List(y)).map[Int, List[Int]]({(z) => orig(z)})(List.canBuildFrom[Int])})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local12
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  x$7 => local13
         |  z => local14
         |[1:269..1:273): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:52..2:97): for (x <- xs) yield { val y = x + 1; (x, y) } => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig({ val y = x + 1; (x, y) })})(List.canBuildFrom[Tuple2[Int, Int]])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local16
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[2:122..2:177): for (x <- xs; y = x; if y > 0; z = y; if z > 1) yield z => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x)})(List.canBuildFrom[Tuple2[Int, Int]]).withFilter({(x$8) => orig(y > 0)}).map[Tuple2[Tuple2[Int, Int], Int], List[Tuple2[Tuple2[Int, Int], Int]]]({(x$10) => orig(z = y)})(List.canBuildFrom[Tuple2[Tuple2[Int, Int], Int]]).withFilter({(x$11) => orig(z > 1)}).map[Int, List[Int]]({(x$12) => orig(z)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local18
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  withFilter => scala/collection/TraversableLike#withFilter().
         |  x$8 => local19
         |  map => scala/collection/generic/FilterMonadic#map().
         |  x$10 => local20
         |  x$11 => local21
         |  x$12 => local22
         |[2:202..2:237): for (x <- xs; y = x + 1) println(y) => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x + 1)})(List.canBuildFrom[Tuple2[Int, Int]]).foreach[Unit]({(x$13) => orig(println(y))})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local25
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  foreach => scala/collection/immutable/List#foreach().
         |  Unit => scala/Unit#
         |  x$13 => local26
         |[2:262..2:304): for (x <- xs; y = x; z <- List(y)) yield z => orig(xs).map[Tuple2[Int, Int], List[Tuple2[Int, Int]]]({(x) => orig(y = x)})(List.canBuildFrom[Tuple2[Int, Int]]).flatMap[Int, List[Int]]({(x$14) => orig(List(y)).map[Int, List[Int]]({(z) => orig(z)})(List.canBuildFrom[Int])})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local28
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  x$14 => local29
         |  z => local30
         |[2:288..2:292): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:33..1:78): for (x <- xs) yield { val y = x + 1; (x, y) } => orig(xs).map[Tuple2[Int, Int]]({(x) => orig({ val y = x + 1; (x, y) })})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local0
         |[1:103..1:158): for (x <- xs; y = x; if y > 0; z = y; if z > 1) yield z => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x)}).withFilter({(x$1) => orig(y > 0)}).map[Tuple2[Tuple2[Int, Int], Int]]({(x$3) => orig(z = y)}).withFilter({(x$4) => orig(z > 1)}).map[Int]({(x$5) => orig(z)})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local2
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  x$1 => local3
         |  map => scala/collection/WithFilter#map().
         |  x$3 => local4
         |  x$4 => local5
         |  x$5 => local6
         |[1:183..1:218): for (x <- xs; y = x + 1) println(y) => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x + 1)}).foreach[Unit]({(x$6) => orig(println(y))})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local9
         |  foreach => scala/collection/immutable/List#foreach().
         |  Unit => scala/Unit#
         |  x$6 => local10
         |[1:243..1:285): for (x <- xs; y = x; z <- List(y)) yield z => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x)}).flatMap[Int]({(x$7) => orig(List(y)).map[Int]({(z) => orig(z)})})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local12
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  x$7 => local13
         |  z => local14
         |[1:269..1:273): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:52..2:97): for (x <- xs) yield { val y = x + 1; (x, y) } => orig(xs).map[Tuple2[Int, Int]]({(x) => orig({ val y = x + 1; (x, y) })})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local16
         |[2:122..2:177): for (x <- xs; y = x; if y > 0; z = y; if z > 1) yield z => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x)}).withFilter({(x$8) => orig(y > 0)}).map[Tuple2[Tuple2[Int, Int], Int]]({(x$10) => orig(z = y)}).withFilter({(x$11) => orig(z > 1)}).map[Int]({(x$12) => orig(z)})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local18
         |  withFilter => scala/collection/IterableOps#withFilter().
         |  x$8 => local19
         |  map => scala/collection/WithFilter#map().
         |  x$10 => local20
         |  x$11 => local21
         |  x$12 => local22
         |[2:202..2:237): for (x <- xs; y = x + 1) println(y) => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x + 1)}).foreach[Unit]({(x$13) => orig(println(y))})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local25
         |  foreach => scala/collection/immutable/List#foreach().
         |  Unit => scala/Unit#
         |  x$13 => local26
         |[2:262..2:304): for (x <- xs; y = x; z <- List(y)) yield z => orig(xs).map[Tuple2[Int, Int]]({(x) => orig(y = x)}).flatMap[Int]({(x$14) => orig(List(y)).map[Int]({(z) => orig(z)})})
         |  map => scala/collection/immutable/List#map().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  x => local28
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  x$14 => local29
         |  z => local30
         |[2:288..2:292): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "synthetics of bare calls of update, foreach and unapply in a class that a macro annotation keeps",
    """|package ma136
       |class P { def update(i: Int, v: Int): Unit = (); def foreach(f: Int => Unit): Unit = (); def unapply(x: Int): Option[Int] = Some(x); def set(i: Int) = update(i, 0); def each = foreach(println); def un = unapply(1); def put(i: Int) = this(i) = 1 }
       |@example.KeepClass class B { def update(i: Int, v: Int): Unit = (); def foreach(f: Int => Unit): Unit = (); def unapply(x: Int): Option[Int] = Some(x); def set(i: Int) = update(i, 0); def each = foreach(println); def un = unapply(1); def put(i: Int) = this(i) = 1 }
       |""".stripMargin,
    """|[1:124..1:128): Some => *.apply[Int]
       |  apply => scala/Some.apply().
       |  Int => scala/Int#
       |[1:233..1:237): this => *.update
       |  update => ma136/P#update().
       |[2:143..2:147): Some => *.apply[Int]
       |  apply => scala/Some.apply().
       |  Int => scala/Int#
       |[2:252..2:256): this => *.update
       |  update => ma136/B#update().
       |""".stripMargin,
  )

  occurrences(
    "bare calls of update, foreach and unapply in a class that a macro annotation keeps",
    """|package ma136
       |class P { def update(i: Int, v: Int): Unit = (); def foreach(f: Int => Unit): Unit = (); def unapply(x: Int): Option[Int] = Some(x); def set(i: Int) = update(i, 0); def each = foreach(println); def un = unapply(1); def put(i: Int) = this(i) = 1 }
       |@example.KeepClass class B { def update(i: Int, v: Int): Unit = (); def foreach(f: Int => Unit): Unit = (); def unapply(x: Int): Option[Int] = Some(x); def set(i: Int) = update(i, 0); def each = foreach(println); def un = unapply(1); def put(i: Int) = this(i) = 1 }
       |""".stripMargin,
    """|[0:8..0:13): ma136 <= ma136/
       |[1:6..1:7): P <= ma136/P#
       |[1:8..1:8):  <= ma136/P#`<init>`().
       |[1:14..1:20): update <= ma136/P#update().
       |[1:21..1:22): i <= ma136/P#update().(i)
       |[1:24..1:27): Int => scala/Int#
       |[1:29..1:30): v <= ma136/P#update().(v)
       |[1:32..1:35): Int => scala/Int#
       |[1:38..1:42): Unit => scala/Unit#
       |[1:53..1:60): foreach <= ma136/P#foreach().
       |[1:61..1:62): f <= ma136/P#foreach().(f)
       |[1:64..1:67): Int => scala/Int#
       |[1:71..1:75): Unit => scala/Unit#
       |[1:78..1:82): Unit => scala/Unit#
       |[1:93..1:100): unapply <= ma136/P#unapply().
       |[1:101..1:102): x <= ma136/P#unapply().(x)
       |[1:104..1:107): Int => scala/Int#
       |[1:110..1:116): Option => scala/Option#
       |[1:117..1:120): Int => scala/Int#
       |[1:124..1:128): Some => scala/Some.
       |[1:129..1:130): x => ma136/P#unapply().(x)
       |[1:137..1:140): set <= ma136/P#set().
       |[1:141..1:142): i <= ma136/P#set().(i)
       |[1:144..1:147): Int => scala/Int#
       |[1:151..1:157): update => ma136/P#update().
       |[1:158..1:159): i => ma136/P#set().(i)
       |[1:169..1:173): each <= ma136/P#each().
       |[1:176..1:183): foreach => ma136/P#foreach().
       |[1:184..1:191): println => scala/Predef.println(+1).
       |[1:198..1:200): un <= ma136/P#un().
       |[1:203..1:210): unapply => ma136/P#unapply().
       |[1:219..1:222): put <= ma136/P#put().
       |[1:223..1:224): i <= ma136/P#put().(i)
       |[1:226..1:229): Int => scala/Int#
       |[1:238..1:239): i => ma136/P#put().(i)
       |[2:1..2:8): example => example/
       |[2:9..2:18): KeepClass => example/KeepClass#
       |[2:25..2:26): B <= ma136/B#
       |[2:27..2:27):  <= ma136/B#`<init>`().
       |[2:33..2:39): update <= ma136/B#update().
       |[2:40..2:41): i <= ma136/B#update().(i)
       |[2:43..2:46): Int => scala/Int#
       |[2:48..2:49): v <= ma136/B#update().(v)
       |[2:51..2:54): Int => scala/Int#
       |[2:57..2:61): Unit => scala/Unit#
       |[2:72..2:79): foreach <= ma136/B#foreach().
       |[2:80..2:81): f <= ma136/B#foreach().(f)
       |[2:83..2:86): Int => scala/Int#
       |[2:90..2:94): Unit => scala/Unit#
       |[2:97..2:101): Unit => scala/Unit#
       |[2:112..2:119): unapply <= ma136/B#unapply().
       |[2:120..2:121): x <= ma136/B#unapply().(x)
       |[2:123..2:126): Int => scala/Int#
       |[2:129..2:135): Option => scala/Option#
       |[2:136..2:139): Int => scala/Int#
       |[2:143..2:147): Some => scala/Some.
       |[2:148..2:149): x => ma136/B#unapply().(x)
       |[2:156..2:159): set <= ma136/B#set().
       |[2:160..2:161): i <= ma136/B#set().(i)
       |[2:163..2:166): Int => scala/Int#
       |[2:170..2:176): update => ma136/B#update().
       |[2:177..2:178): i => ma136/B#set().(i)
       |[2:188..2:192): each <= ma136/B#each().
       |[2:195..2:202): foreach => ma136/B#foreach().
       |[2:203..2:210): println => scala/Predef.println(+1).
       |[2:217..2:219): un <= ma136/B#un().
       |[2:222..2:229): unapply => ma136/B#unapply().
       |[2:238..2:241): put <= ma136/B#put().
       |[2:242..2:243): i <= ma136/B#put().(i)
       |[2:245..2:248): Int => scala/Int#
       |[2:257..2:258): i => ma136/B#put().(i)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of parents with implicit constructor arguments of classes that a macro annotation keeps",
    """|package ma137
       |class A(implicit o: Ordering[Int]); class A2(i: Int)(implicit o: Ordering[Int])
       |class P1(x: Int) extends A; class P2 extends A2(1); class P3(x: Int) extends A2(x); case class P4(x: Int) extends A
       |@example.KeepClass class B1(x: Int) extends A
       |@example.KeepClass class B2 extends A2(1)
       |@example.KeepClass class B3(x: Int) extends A2(x)
       |@example.KeepClass case class B4(x: Int) extends A
       |""".stripMargin,
    if (ScalaVersion.is212 || !ScalaVersion.atLeast213_16)
      """|[2:9..2:15): x: Int => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:48..2:49): 1 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:61..2:81): x: Int) extends A2(x => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:98..2:104): x: Int => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin
    else
      """|[2:8..2:25): (x: Int) extends  => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:45..2:49): A2(1 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:60..2:81): (x: Int) extends A2(x => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:97..2:114): (x: Int) extends  => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a companion that a macro annotation returns as written",
    """|package ma138
       |class P(x: Int) { def f = 1 }
       |object P { val v = implicitly[Ordering[Int]]; def apply(x: Int, y: Int): P = apply(x + y); def apply(x: Int): P = new P(x) }
       |@example.RebuildDefs class C(x: Int) { def f = 1 }
       |object C { val v = implicitly[Ordering[Int]]; def apply(x: Int, y: Int): C = apply(x + y); def apply(x: Int): C = new C(x) }
       |""".stripMargin,
    """|[2:19..2:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[4:19..4:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  occurrences(
    "a companion that a macro annotation returns as written",
    """|package ma138
       |class P(x: Int) { def f = 1 }
       |object P { val v = implicitly[Ordering[Int]]; def apply(x: Int, y: Int): P = apply(x + y); def apply(x: Int): P = new P(x) }
       |@example.RebuildDefs class C(x: Int) { def f = 1 }
       |object C { val v = implicitly[Ordering[Int]]; def apply(x: Int, y: Int): C = apply(x + y); def apply(x: Int): C = new C(x) }
       |""".stripMargin,
    """|[0:8..0:13): ma138 <= ma138/
       |[1:6..1:7): P <= ma138/P#
       |[1:7..1:7):  <= ma138/P#`<init>`().
       |[1:8..1:9): x <= ma138/P#`<init>`().(x)
       |[1:8..1:9): x <= ma138/P#x.
       |[1:11..1:14): Int => scala/Int#
       |[1:22..1:23): f <= ma138/P#f().
       |[2:7..2:8): P <= ma138/P.
       |[2:15..2:16): v <= ma138/P.v.
       |[2:19..2:29): implicitly => scala/Predef.implicitly().
       |[2:30..2:38): Ordering => scala/package.Ordering#
       |[2:39..2:42): Int => scala/Int#
       |[2:50..2:55): apply <= ma138/P.apply().
       |[2:56..2:57): x <= ma138/P.apply().(x)
       |[2:59..2:62): Int => scala/Int#
       |[2:64..2:65): y <= ma138/P.apply().(y)
       |[2:67..2:70): Int => scala/Int#
       |[2:73..2:74): P => ma138/P#
       |[2:77..2:82): apply => ma138/P.apply(+1).
       |[2:83..2:84): x => ma138/P.apply().(x)
       |[2:85..2:86): + => scala/Int#`+`(+4).
       |[2:87..2:88): y => ma138/P.apply().(y)
       |[2:95..2:100): apply <= ma138/P.apply(+1).
       |[2:101..2:102): x <= ma138/P.apply(+1).(x)
       |[2:104..2:107): Int => scala/Int#
       |[2:110..2:111): P => ma138/P#
       |[2:118..2:119): P => ma138/P#
       |[2:119..2:119):  => ma138/P#`<init>`().
       |[2:120..2:121): x => ma138/P.apply(+1).(x)
       |[3:1..3:8): example => example/
       |[3:9..3:20): RebuildDefs => example/RebuildDefs#
       |[3:27..3:28): C <= ma138/C#
       |[3:28..3:28):  <= ma138/C#`<init>`().
       |[3:29..3:30): x <= ma138/C#`<init>`().(x)
       |[3:29..3:30): x <= ma138/C#x.
       |[3:32..3:35): Int => scala/Int#
       |[3:43..3:44): f <= ma138/C#f().
       |[4:7..4:8): C <= ma138/C.
       |[4:15..4:16): v <= ma138/C.v.
       |[4:19..4:29): implicitly => scala/Predef.implicitly().
       |[4:30..4:38): Ordering => scala/package.Ordering#
       |[4:39..4:42): Int => scala/Int#
       |[4:50..4:55): apply <= ma138/C.apply().
       |[4:56..4:57): x <= ma138/C.apply().(x)
       |[4:59..4:62): Int => scala/Int#
       |[4:64..4:65): y <= ma138/C.apply().(y)
       |[4:67..4:70): Int => scala/Int#
       |[4:73..4:74): C => ma138/C#
       |[4:77..4:82): apply => ma138/C.apply(+1).
       |[4:83..4:84): x => ma138/C.apply().(x)
       |[4:85..4:86): + => scala/Int#`+`(+4).
       |[4:87..4:88): y => ma138/C.apply().(y)
       |[4:95..4:100): apply <= ma138/C.apply(+1).
       |[4:101..4:102): x <= ma138/C.apply(+1).(x)
       |[4:104..4:107): Int => scala/Int#
       |[4:110..4:111): C => ma138/C#
       |[4:118..4:119): C => ma138/C#
       |[4:119..4:119):  => ma138/C#`<init>`().
       |[4:120..4:121): x => ma138/C.apply(+1).(x)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a companion written first that a macro annotation returns as written",
    """|package ma139
       |object C { val v = implicitly[Ordering[Int]]; def apply(x: Int, y: Int): C = apply(x + y); def apply(x: Int): C = new C(x) }
       |@example.RebuildDefs class C(x: Int) { def f = 1 }
       |class P(x: Int) { def f = 1 }
       |object P { val v = implicitly[Ordering[Int]]; def apply(x: Int, y: Int): P = apply(x + y); def apply(x: Int): P = new P(x) }
       |""".stripMargin,
    """|[1:19..1:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[4:19..4:44): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of members that a macro annotation builds with positions of their own",
    """|package ma140
       |object P { def f = 1; def g = implicitly[Ordering[Int]] }
       |@example.ParsedMember object O { def f = 1 }
       |@example.PositionedMember object Q { def f = 1 }
       |""".stripMargin,
    """|[1:30..1:55): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of local definitions that a macro annotation rebuilds",
    """|package ma141
       |class P { def m = { def g(x: Int) = implicitly[Ordering[Int]].compare(x, 1); g(1) } }
       |class B { def m = { @example.RebuildDef def g(x: Int) = implicitly[Ordering[Int]].compare(x, 1); g(1) } }
       |class Q { def m = { val v = implicitly[Ordering[Int]]; v.hashCode } }
       |class R { def m = { @example.RebuildVal val v = implicitly[Ordering[Int]]; v.hashCode } }
       |""".stripMargin,
    """|[1:36..1:61): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:56..2:81): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[3:28..3:53): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[4:48..4:73): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of an object in the argument of a def macro in a class that a macro annotation keeps",
    """|package ma142
       |class P { def f = example.ExpansionSynthetics.implicitParam({ object X { val v = implicitly[Ordering[Int]].compare(1, 2) }; X.v }) }
       |@example.KeepClass class B { def f = example.ExpansionSynthetics.implicitParam({ object X { val v = implicitly[Ordering[Int]].compare(1, 2) }; X.v }) }
       |""".stripMargin,
    """|[1:18..1:130): example.ExpansionSynthetics.implicitParam({ object X { val v = implicitly[Ordering[Int]].compare(1, 2) }; X.v }) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[1:81..1:106): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:37..2:149): example.ExpansionSynthetics.implicitParam({ object X { val v = implicitly[Ordering[Int]].compare(1, 2) }; X.v }) => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[2:100..2:125): implicitly[Ordering[Int]] => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
  )

  synthetics(
    "synthetics of placeholders in a class that a macro annotation keeps",
    """|package ma143
       |class P { def f(xs: List[String]) = xs.map(_.toInt); def g(xs: List[Int]) = xs.map(_ -> "a"); def h(fs: List[Int => Int]) = fs.foreach(_(1)) }
       |@example.KeepClass class B { def f(xs: List[String]) = xs.map(_.toInt); def g(xs: List[Int]) = xs.map(_ -> "a"); def h(fs: List[Int => Int]) = fs.foreach(_(1)) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:36..1:42): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[1:36..1:51): xs.map(_.toInt) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[1:43..1:44): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:76..1:82): xs.map => *[Tuple2[Int, String], List[Tuple2[Int, String]]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  String => java/lang/String#
         |  List => scala/collection/immutable/List#
         |[1:76..1:92): xs.map(_ -> "a") => *(List.canBuildFrom[Tuple2[Int, String]])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  String => java/lang/String#
         |[1:83..1:84): _ => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[1:83..1:87): _ -> => *[String]
         |  String => java/lang/String#
         |[1:124..1:134): fs.foreach => *[Int]
         |  Int => scala/Int#
         |[1:135..1:136): _ => *.apply
         |  apply => scala/Function1#apply().
         |[2:55..2:61): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[2:55..2:70): xs.map(_.toInt) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[2:62..2:63): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:95..2:101): xs.map => *[Tuple2[Int, String], List[Tuple2[Int, String]]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  String => java/lang/String#
         |  List => scala/collection/immutable/List#
         |[2:95..2:111): xs.map(_ -> "a") => *(List.canBuildFrom[Tuple2[Int, String]])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  String => java/lang/String#
         |[2:102..2:103): _ => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:102..2:106): _ -> => *[String]
         |  String => java/lang/String#
         |[2:143..2:153): fs.foreach => *[Int]
         |  Int => scala/Int#
         |[2:154..2:155): _ => *.apply
         |  apply => scala/Function1#apply().
         |""".stripMargin
    else
      """|[1:36..1:42): xs.map => *[Int]
         |  Int => scala/Int#
         |[1:43..1:44): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[1:76..1:82): xs.map => *[Tuple2[Int, String]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  String => java/lang/String#
         |[1:83..1:84): _ => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[1:83..1:87): _ -> => *[String]
         |  String => java/lang/String#
         |[1:124..1:134): fs.foreach => *[Int]
         |  Int => scala/Int#
         |[1:135..1:136): _ => *.apply
         |  apply => scala/Function1#apply().
         |[2:55..2:61): xs.map => *[Int]
         |  Int => scala/Int#
         |[2:62..2:63): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:95..2:101): xs.map => *[Tuple2[Int, String]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  String => java/lang/String#
         |[2:102..2:103): _ => Predef.ArrowAssoc[Int](*)
         |  Predef => scala/Predef.
         |  ArrowAssoc => scala/Predef.ArrowAssoc().
         |  Int => scala/Int#
         |[2:102..2:106): _ -> => *[String]
         |  String => java/lang/String#
         |[2:143..2:153): fs.foreach => *[Int]
         |  Int => scala/Int#
         |[2:154..2:155): _ => *.apply
         |  apply => scala/Function1#apply().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a catch handler, eta-expansions and typed placeholders in classes that a macro annotation keeps",
    """|package ma144
       |class P { def h: PartialFunction[Throwable, Int] = { case _: Exception => 0 }; def t = try 1 catch h }
       |@example.KeepClass class B { def h: PartialFunction[Throwable, Int] = { case _: Exception => 0 }; def t = try 1 catch h }
       |class Q { def f(i: Int)(implicit o: Ordering[Int]) = i; def k() = this; def e(xs: List[Int]) = xs.map(f); def e2(xs: List[Int]) = xs.map(k().f) }
       |@example.KeepClass class R { def f(i: Int)(implicit o: Ordering[Int]) = i; def k() = this; def e(xs: List[Int]) = xs.map(f); def e2(xs: List[Int]) = xs.map(k().f) }
       |class S { def f(xs: List[String]) = xs.map((_: String).toInt); def g(xs: List[String]) = xs.map(_.toInt.max(1)); def h(xs: List[String]) = xs.map(x => (x, x)).map(_._1.toInt) }
       |@example.KeepClass class T { def f(xs: List[String]) = xs.map((_: String).toInt); def g(xs: List[String]) = xs.map(_.toInt.max(1)); def h(xs: List[String]) = xs.map(x => (x, x)).map(_._1.toInt) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:99..1:100): h => *.apply
         |  apply => scala/Function1#apply().
         |[2:118..2:119): h => *.apply
         |  apply => scala/Function1#apply().
         |[3:95..3:101): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[3:95..3:104): xs.map(f) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[3:102..3:103): f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[3:130..3:136): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[3:130..3:143): xs.map(k().f) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[3:137..3:142): k().f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[4:114..4:120): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[4:114..4:123): xs.map(f) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[4:121..4:122): f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[4:149..4:155): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[4:149..4:162): xs.map(k().f) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[4:156..4:161): k().f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[5:36..5:42): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[5:36..5:61): xs.map((_: String).toInt) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[5:44..5:53): _: String => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[5:89..5:95): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[5:89..5:111): xs.map(_.toInt.max(1)) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[5:96..5:97): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[5:96..5:103): _.toInt => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[5:139..5:145): xs.map => *[Tuple2[String, String], List[Tuple2[String, String]]]
         |  Tuple2 => scala/Tuple2#
         |  String => scala/Predef.String#
         |  List => scala/collection/immutable/List#
         |[5:139..5:158): xs.map(x => (x, x)) => *(List.canBuildFrom[Tuple2[String, String]])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Tuple2 => scala/Tuple2#
         |  String => scala/Predef.String#
         |[5:139..5:162): xs.map(x => (x, x)).map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[5:139..5:174): xs.map(x => (x, x)).map(_._1.toInt) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[5:163..5:167): _._1 => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[6:55..6:61): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[6:55..6:80): xs.map((_: String).toInt) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[6:63..6:72): _: String => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[6:108..6:114): xs.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[6:108..6:130): xs.map(_.toInt.max(1)) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[6:115..6:116): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[6:115..6:122): _.toInt => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[6:158..6:164): xs.map => *[Tuple2[String, String], List[Tuple2[String, String]]]
         |  Tuple2 => scala/Tuple2#
         |  String => scala/Predef.String#
         |  List => scala/collection/immutable/List#
         |[6:158..6:177): xs.map(x => (x, x)) => *(List.canBuildFrom[Tuple2[String, String]])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Tuple2 => scala/Tuple2#
         |  String => scala/Predef.String#
         |[6:158..6:181): xs.map(x => (x, x)).map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[6:158..6:193): xs.map(x => (x, x)).map(_._1.toInt) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[6:182..6:186): _._1 => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin
    else
      """|[1:99..1:100): h => *.apply
         |  apply => scala/Function1#apply().
         |[2:118..2:119): h => *.apply
         |  apply => scala/Function1#apply().
         |[3:95..3:101): xs.map => *[Int]
         |  Int => scala/Int#
         |[3:102..3:103): f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[3:130..3:136): xs.map => *[Int]
         |  Int => scala/Int#
         |[3:137..3:142): k().f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[4:114..4:120): xs.map => *[Int]
         |  Int => scala/Int#
         |[4:121..4:122): f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[4:149..4:155): xs.map => *[Int]
         |  Int => scala/Int#
         |[4:156..4:161): k().f => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[5:36..5:42): xs.map => *[Int]
         |  Int => scala/Int#
         |[5:44..5:53): _: String => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[5:89..5:95): xs.map => *[Int]
         |  Int => scala/Int#
         |[5:96..5:97): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[5:96..5:103): _.toInt => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[5:139..5:145): xs.map => *[Tuple2[String, String]]
         |  Tuple2 => scala/Tuple2#
         |  String => scala/Predef.String#
         |[5:139..5:162): xs.map(x => (x, x)).map => *[Int]
         |  Int => scala/Int#
         |[5:163..5:167): _._1 => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[6:55..6:61): xs.map => *[Int]
         |  Int => scala/Int#
         |[6:63..6:72): _: String => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[6:108..6:114): xs.map => *[Int]
         |  Int => scala/Int#
         |[6:115..6:116): _ => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[6:115..6:122): _.toInt => intWrapper(*)
         |  intWrapper => scala/LowPriorityImplicits#intWrapper().
         |[6:158..6:164): xs.map => *[Tuple2[String, String]]
         |  Tuple2 => scala/Tuple2#
         |  String => scala/Predef.String#
         |[6:158..6:181): xs.map(x => (x, x)).map => *[Int]
         |  Int => scala/Int#
         |[6:182..6:186): _._1 => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of default and named arguments of an added apply in a class that a macro annotation keeps",
    """|package ma145
       |class F { def apply(a: Int = 1) = a }; class F2 { def apply(a: Int, b: Int) = a }
       |class P { def g() = new F; def t = g()(); def g2() = new F2; def t2 = g2()(b = 1, a = 2) }
       |@example.KeepClass class B { def g() = new F; def t = g()(); def g2() = new F2; def t2 = g2()(b = 1, a = 2) }
       |""".stripMargin,
    """|[2:35..2:38): g() => *.apply
       |  apply => ma145/F#apply().
       |[2:70..2:74): g2() => *.apply
       |  apply => ma145/F2#apply().
       |[3:54..3:57): g() => *.apply
       |  apply => ma145/F#apply().
       |[3:89..3:93): g2() => *.apply
       |  apply => ma145/F2#apply().
       |""".stripMargin,
  )

  synthetics(
    "synthetics of an implicit argument of a stabilized qualifier in a class that a macro annotation keeps",
    """|package ma146
       |trait Codec { type T; def enc(t: T): Int }
       |class P { def t(implicit c: Codec { type T = Int }) = implicitly[Codec { type T = Int }].enc(1) }
       |@example.KeepClass class B { def t(implicit c: Codec { type T = Int }) = implicitly[Codec { type T = Int }].enc(1) }
       |""".stripMargin,
    """|[2:54..2:88): implicitly[Codec { type T = Int }] => *(c)
       |  c => ma146/P#t().(c)
       |[3:73..3:107): implicitly[Codec { type T = Int }] => *(c)
       |  c => ma146/B#t().(c)
       |""".stripMargin,
  )

  synthetics(
    "synthetics of a for over tuples in a class that a macro annotation keeps",
    """|package ma149
       |class P { def k(xs: Seq[(Int, String)]) = for ((i, s) <- xs) yield s * i }
       |@example.KeepClass class B { def k(xs: Seq[(Int, String)]) = for ((i, s) <- xs) yield s * i }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:42..1:72): for ((i, s) <- xs) yield s * i => orig(xs).map[String, Seq[String]]({(x$1) => orig(s * i)})(Seq.canBuildFrom[String])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  String => scala/Predef.String#
         |  Seq => scala/collection/Seq#
         |  x$1 => local0
         |  Seq => scala/collection/Seq.
         |  canBuildFrom => scala/collection/Seq.canBuildFrom().
         |[1:67..1:68): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:61..2:91): for ((i, s) <- xs) yield s * i => orig(xs).map[String, Seq[String]]({(x$2) => orig(s * i)})(Seq.canBuildFrom[String])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  String => scala/Predef.String#
         |  Seq => scala/collection/Seq#
         |  x$2 => local3
         |  Seq => scala/collection/Seq.
         |  canBuildFrom => scala/collection/Seq.canBuildFrom().
         |[2:86..2:87): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin
    else
      """|[1:42..1:72): for ((i, s) <- xs) yield s * i => orig(xs).map[String]({(x$1) => orig(s * i)})
         |  map => scala/collection/WithFilter#map().
         |  String => scala/Predef.String#
         |  x$1 => local0
         |[1:67..1:68): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |[2:61..2:91): for ((i, s) <- xs) yield s * i => orig(xs).map[String]({(x$2) => orig(s * i)})
         |  map => scala/collection/WithFilter#map().
         |  String => scala/Predef.String#
         |  x$2 => local3
         |[2:86..2:87): s => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a call of a function value in a class that a macro annotation keeps",
    """|package ma150
       |class P { def l = { val g: Int => Option[Int] = x => Option(x); List(1).flatMap(g(_)) } }
       |@example.KeepClass class B { def l = { val g: Int => Option[Int] = x => Option(x); List(1).flatMap(g(_)) } }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[1:53..1:59): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:64..1:68): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[1:64..1:79): List(1).flatMap => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[1:64..1:85): List(1).flatMap(g(_)) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[1:80..1:81): g => *.apply
         |  apply => scala/Function1#apply().
         |[1:80..1:84): g(_) => Option.option2Iterable[Int](*)
         |  Option => scala/Option.
         |  option2Iterable => scala/Option.option2Iterable().
         |  Int => scala/Int#
         |[2:72..2:78): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:83..2:87): List => *.apply[Int]
         |  apply => scala/collection/immutable/List.apply().
         |  Int => scala/Int#
         |[2:83..2:98): List(1).flatMap => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[2:83..2:104): List(1).flatMap(g(_)) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[2:99..2:100): g => *.apply
         |  apply => scala/Function1#apply().
         |[2:99..2:103): g(_) => Option.option2Iterable[Int](*)
         |  Option => scala/Option.
         |  option2Iterable => scala/Option.option2Iterable().
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[1:53..1:59): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[1:64..1:68): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[1:64..1:79): List(1).flatMap => *[Int]
         |  Int => scala/Int#
         |[1:80..1:81): g => *.apply
         |  apply => scala/Function1#apply().
         |[2:72..2:78): Option => *.apply[Int]
         |  apply => scala/Option.apply().
         |  Int => scala/Int#
         |[2:83..2:87): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[2:83..2:98): List(1).flatMap => *[Int]
         |  Int => scala/Int#
         |[2:99..2:100): g => *.apply
         |  apply => scala/Function1#apply().
         |""".stripMargin,
  )

  synthetics(
    "synthetics of a parent with two argument clauses and an implicit one of a class that a macro annotation keeps",
    """|package ma151
       |class A3(i: Int)(j: Int)(implicit o: Ordering[Int])
       |class P extends A3(1)(2)
       |@example.KeepClass class B extends A3(1)(2)
       |""".stripMargin,
    if (ScalaVersion.is212 || !ScalaVersion.atLeast213_16)
      """|[2:19..2:23): 1)(2 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin
    else
      """|[2:16..2:23): A3(1)(2 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin,
  )

  synthetics(
    "synthetics of more parents with implicit constructor arguments of classes that a macro annotation keeps",
    """|package ma157
       |class A(implicit o: Ordering[Int]); class C[U](u: U)(implicit o: Ordering[U])
       |class P5 extends A; class P7 extends C[Int](1); class P8 extends C(1)
       |@example.KeepClass class B5 extends A
       |@example.KeepClass class B7 extends C[Int](1)
       |@example.KeepClass class B8 extends C(1)
       |""".stripMargin,
    if (ScalaVersion.is212 || !ScalaVersion.atLeast213_16)
      """|[2:44..2:45): 1 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:67..2:68): 1 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin
    else
      """|[2:37..2:45): C[Int](1 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[2:65..2:68): C(1 => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin,
  )

  occurrences(
    "named arguments in a class that a macro annotation keeps",
    """|package ma152
       |object M { def mk(a: Int, b: Int) = a }
       |class P { def t = M.mk(b = 1, a = 2) }
       |@example.KeepClass class B { def t = M.mk(b = 1, a = 2) }
       |""".stripMargin,
    """|[0:8..0:13): ma152 <= ma152/
       |[1:7..1:8): M <= ma152/M.
       |[1:15..1:17): mk <= ma152/M.mk().
       |[1:18..1:19): a <= ma152/M.mk().(a)
       |[1:21..1:24): Int => scala/Int#
       |[1:26..1:27): b <= ma152/M.mk().(b)
       |[1:29..1:32): Int => scala/Int#
       |[1:36..1:37): a => ma152/M.mk().(a)
       |[2:6..2:7): P <= ma152/P#
       |[2:8..2:8):  <= ma152/P#`<init>`().
       |[2:14..2:15): t <= ma152/P#t().
       |[2:18..2:19): M => ma152/M.
       |[2:20..2:22): mk => ma152/M.mk().
       |[2:23..2:24): b => ma152/M.mk().(b)
       |[2:30..2:31): a => ma152/M.mk().(a)
       |[3:1..3:8): example => example/
       |[3:9..3:18): KeepClass => example/KeepClass#
       |[3:25..3:26): B <= ma152/B#
       |[3:27..3:27):  <= ma152/B#`<init>`().
       |[3:33..3:34): t <= ma152/B#t().
       |[3:37..3:38): M => ma152/M.
       |[3:39..3:41): mk => ma152/M.mk().
       |[3:42..3:43): b => ma152/M.mk().(b)
       |[3:49..3:50): a => ma152/M.mk().(a)
       |""".stripMargin,
  )

  occurrences(
    "named constructor arguments in a class that a macro annotation keeps",
    """|package ma153
       |class C(a: Int, b: Int)
       |class P { def t = new C(b = 1, a = 2) }
       |@example.KeepClass class B { def t = new C(b = 1, a = 2) }
       |""".stripMargin,
    """|[0:8..0:13): ma153 <= ma153/
       |[1:6..1:7): C <= ma153/C#
       |[1:7..1:7):  <= ma153/C#`<init>`().
       |[1:8..1:9): a <= ma153/C#`<init>`().(a)
       |[1:8..1:9): a <= ma153/C#a.
       |[1:11..1:14): Int => scala/Int#
       |[1:16..1:17): b <= ma153/C#`<init>`().(b)
       |[1:16..1:17): b <= ma153/C#b.
       |[1:19..1:22): Int => scala/Int#
       |[2:6..2:7): P <= ma153/P#
       |[2:8..2:8):  <= ma153/P#`<init>`().
       |[2:14..2:15): t <= ma153/P#t().
       |[2:22..2:23): C => ma153/C#
       |[2:23..2:23):  => ma153/C#`<init>`().
       |[2:24..2:25): b => ma153/C#`<init>`().(b)
       |[2:31..2:32): a => ma153/C#`<init>`().(a)
       |[3:1..3:8): example => example/
       |[3:9..3:18): KeepClass => example/KeepClass#
       |[3:25..3:26): B <= ma153/B#
       |[3:27..3:27):  <= ma153/B#`<init>`().
       |[3:33..3:34): t <= ma153/B#t().
       |[3:41..3:42): C => ma153/C#
       |[3:42..3:42):  => ma153/C#`<init>`().
       |[3:43..3:44): b => ma153/C#`<init>`().(b)
       |[3:50..3:51): a => ma153/C#`<init>`().(a)
       |""".stripMargin,
  )

  occurrences(
    "named arguments before a default argument in a class that a macro annotation keeps",
    """|package ma154
       |object M { def mk(a: Int, b: Int)(c: Int = 0) = a }
       |class C(a: Int, b: Int)(c: Int = 0)
       |class P { def t = M.mk(b = 1, a = 2)(); def u = new C(b = 1, a = 2)() }
       |@example.KeepClass class B { def t = M.mk(b = 1, a = 2)(); def u = new C(b = 1, a = 2)() }
       |""".stripMargin,
    """|[0:8..0:13): ma154 <= ma154/
       |[1:7..1:8): M <= ma154/M.
       |[1:15..1:17): mk <= ma154/M.mk().
       |[1:18..1:19): a <= ma154/M.mk().(a)
       |[1:21..1:24): Int => scala/Int#
       |[1:26..1:27): b <= ma154/M.mk().(b)
       |[1:29..1:32): Int => scala/Int#
       |[1:34..1:35): c <= ma154/M.mk().(c)
       |[1:37..1:40): Int => scala/Int#
       |[1:48..1:49): a => ma154/M.mk().(a)
       |[2:6..2:7): C <= ma154/C#
       |[2:7..2:7):  <= ma154/C#`<init>`().
       |[2:8..2:9): a <= ma154/C#`<init>`().(a)
       |[2:8..2:9): a <= ma154/C#a.
       |[2:11..2:14): Int => scala/Int#
       |[2:16..2:17): b <= ma154/C#`<init>`().(b)
       |[2:16..2:17): b <= ma154/C#b.
       |[2:19..2:22): Int => scala/Int#
       |[2:24..2:25): c <= ma154/C#`<init>`().(c)
       |[2:24..2:25): c <= ma154/C#c.
       |[2:27..2:30): Int => scala/Int#
       |[3:6..3:7): P <= ma154/P#
       |[3:8..3:8):  <= ma154/P#`<init>`().
       |[3:14..3:15): t <= ma154/P#t().
       |[3:18..3:19): M => ma154/M.
       |[3:20..3:22): mk => ma154/M.mk().
       |[3:23..3:24): b => ma154/M.mk().(b)
       |[3:30..3:31): a => ma154/M.mk().(a)
       |[3:44..3:45): u <= ma154/P#u().
       |[3:52..3:53): C => ma154/C#
       |[3:53..3:53):  => ma154/C#`<init>`().
       |[3:54..3:55): b => ma154/C#`<init>`().(b)
       |[3:61..3:62): a => ma154/C#`<init>`().(a)
       |[4:1..4:8): example => example/
       |[4:9..4:18): KeepClass => example/KeepClass#
       |[4:25..4:26): B <= ma154/B#
       |[4:27..4:27):  <= ma154/B#`<init>`().
       |[4:33..4:34): t <= ma154/B#t().
       |[4:37..4:38): M => ma154/M.
       |[4:39..4:41): mk => ma154/M.mk().
       |[4:42..4:43): b => ma154/M.mk().(b)
       |[4:49..4:50): a => ma154/M.mk().(a)
       |[4:63..4:64): u <= ma154/B#u().
       |[4:71..4:72): C => ma154/C#
       |[4:72..4:72):  => ma154/C#`<init>`().
       |[4:73..4:74): b => ma154/C#`<init>`().(b)
       |[4:80..4:81): a => ma154/C#`<init>`().(a)
       |""".stripMargin,
  )

  occurrences(
    "named arguments of a parent constructor in a class that a macro annotation keeps",
    """|package ma155
       |class Base(a: Int, b: Int)
       |class P extends Base(b = 1, a = 2)
       |@example.KeepClass class B extends Base(b = 1, a = 2)
       |""".stripMargin,
    """|[0:8..0:13): ma155 <= ma155/
       |[1:6..1:10): Base <= ma155/Base#
       |[1:10..1:10):  <= ma155/Base#`<init>`().
       |[1:11..1:12): a <= ma155/Base#`<init>`().(a)
       |[1:11..1:12): a <= ma155/Base#a.
       |[1:14..1:17): Int => scala/Int#
       |[1:19..1:20): b <= ma155/Base#`<init>`().(b)
       |[1:19..1:20): b <= ma155/Base#b.
       |[1:22..1:25): Int => scala/Int#
       |[2:6..2:7): P <= ma155/P#
       |[2:8..2:8):  <= ma155/P#`<init>`().
       |[2:16..2:20): Base => ma155/Base#
       |[2:20..2:20):  => ma155/Base#`<init>`().
       |[2:21..2:22): b => ma155/Base#`<init>`().(b)
       |[2:28..2:29): a => ma155/Base#`<init>`().(a)
       |[3:1..3:8): example => example/
       |[3:9..3:18): KeepClass => example/KeepClass#
       |[3:25..3:26): B <= ma155/B#
       |[3:27..3:27):  <= ma155/B#`<init>`().
       |[3:35..3:39): Base => ma155/Base#
       |[3:39..3:39):  => ma155/Base#`<init>`().
       |[3:40..3:41): b => ma155/Base#`<init>`().(b)
       |[3:47..3:48): a => ma155/Base#`<init>`().(a)
       |""".stripMargin,
  )

  occurrences(
    "a named argument of an annotation of a member in a class that a macro annotation keeps",
    """|package ma156
       |class P { @deprecated(since = "1") def f = 1 }
       |@example.KeepClass class B { @deprecated(since = "1") def f = 1 }
       |""".stripMargin,
    """|[0:8..0:13): ma156 <= ma156/
       |[1:6..1:7): P <= ma156/P#
       |[1:8..1:8):  <= ma156/P#`<init>`().
       |[1:11..1:21): deprecated => scala/deprecated#
       |[1:21..1:21):  => scala/deprecated#`<init>`().
       |[1:22..1:27): since => scala/deprecated#`<init>`().(since)
       |[1:39..1:40): f <= ma156/P#f().
       |[2:1..2:8): example => example/
       |[2:9..2:18): KeepClass => example/KeepClass#
       |[2:25..2:26): B <= ma156/B#
       |[2:27..2:27):  <= ma156/B#`<init>`().
       |[2:30..2:40): deprecated => scala/deprecated#
       |[2:40..2:40):  => scala/deprecated#`<init>`().
       |[2:41..2:46): since => scala/deprecated#`<init>`().(since)
       |[2:58..2:59): f <= ma156/B#f().
       |""".stripMargin,
  )

}
