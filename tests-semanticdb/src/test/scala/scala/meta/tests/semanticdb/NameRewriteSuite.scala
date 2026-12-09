package scala.meta.tests.semanticdb

import scala.meta.internal.semanticdb.scalac.TyperOps

class NameRewriteSuite extends SemanticdbSuite {

  private def occurrences(name: String, code: String, expected: String)(implicit
      loc: munit.Location,
  ): Unit = checkSection(s"$name: occurrences", code, expected, "Occurrences")

  private def symbols(name: String, code: String, expected: String)(implicit
      loc: munit.Location,
  ): Unit = checkSection(s"$name: symbols", code, expected, "Symbols")

  occurrences(
    "assignments to vars and setters",
    """|object n1 {
       |  class C { var x = 1; x = 2; this.x = 3; x_=(4); x += 1 }
       |  val c = new C
       |  c.x = 5
       |  c.x += 1
       |  c.x_=(6)
       |  class D { def y = 1; def y_=(v: Int) = () }
       |  val d = new D
       |  d.y = 2
       |  d.y += 1
       |  def m = { var v = 1; v = 2; v += 1; v -= 1; v }
       |  class L { def ::(i: Int) = this; def +(i: Int) = this }
       |  var s = new L
       |  s += 2
       |  s ::= 2
       |}
       |""".stripMargin,
    """|[0:7..0:9): n1 <= _empty_/n1.
       |[1:8..1:9): C <= _empty_/n1.C#
       |[1:10..1:10):  <= _empty_/n1.C#`<init>`().
       |[1:16..1:17): x <= _empty_/n1.C#x().
       |[1:23..1:24): x => _empty_/n1.C#`x_=`().
       |[1:35..1:36): x => _empty_/n1.C#`x_=`().
       |[1:42..1:45): x_= => _empty_/n1.C#`x_=`().
       |[1:50..1:51): x => _empty_/n1.C#`x_=`().
       |[1:50..1:51): x => _empty_/n1.C#x().
       |[1:52..1:54): += => scala/Int#`+`(+4).
       |[2:6..2:7): c <= _empty_/n1.c.
       |[2:14..2:15): C => _empty_/n1.C#
       |[2:15..2:15):  => _empty_/n1.C#`<init>`().
       |[3:2..3:3): c => _empty_/n1.c.
       |[3:4..3:5): x => _empty_/n1.C#`x_=`().
       |[4:2..4:3): c => _empty_/n1.c.
       |[4:4..4:5): x => _empty_/n1.C#`x_=`().
       |[4:4..4:5): x => _empty_/n1.C#x().
       |[4:6..4:8): += => scala/Int#`+`(+4).
       |[5:2..5:3): c => _empty_/n1.c.
       |[5:4..5:7): x_= => _empty_/n1.C#`x_=`().
       |[6:8..6:9): D <= _empty_/n1.D#
       |[6:10..6:10):  <= _empty_/n1.D#`<init>`().
       |[6:16..6:17): y <= _empty_/n1.D#y().
       |[6:27..6:30): y_= <= _empty_/n1.D#`y_=`().
       |[6:31..6:32): v <= _empty_/n1.D#`y_=`().(v)
       |[6:34..6:37): Int => scala/Int#
       |[7:6..7:7): d <= _empty_/n1.d.
       |[7:14..7:15): D => _empty_/n1.D#
       |[7:15..7:15):  => _empty_/n1.D#`<init>`().
       |[8:2..8:3): d => _empty_/n1.d.
       |[8:4..8:5): y => _empty_/n1.D#`y_=`().
       |[9:2..9:3): d => _empty_/n1.d.
       |[9:4..9:5): y => _empty_/n1.D#`y_=`().
       |[9:4..9:5): y => _empty_/n1.D#y().
       |[9:6..9:8): += => scala/Int#`+`(+4).
       |[10:6..10:7): m <= _empty_/n1.m().
       |[10:16..10:17): v <= local0
       |[10:23..10:24): v => local0
       |[10:30..10:31): v => local0
       |[10:32..10:34): += => scala/Int#`+`(+4).
       |[10:38..10:39): v => local0
       |[10:40..10:42): -= => scala/Int#`-`(+3).
       |[10:46..10:47): v => local0
       |[11:8..11:9): L <= _empty_/n1.L#
       |[11:10..11:10):  <= _empty_/n1.L#`<init>`().
       |[11:16..11:18): :: <= _empty_/n1.L#`::`().
       |[11:19..11:20): i <= _empty_/n1.L#`::`().(i)
       |[11:22..11:25): Int => scala/Int#
       |[11:39..11:40): + <= _empty_/n1.L#`+`().
       |[11:41..11:42): i <= _empty_/n1.L#`+`().(i)
       |[11:44..11:47): Int => scala/Int#
       |[12:6..12:7): s <= _empty_/n1.s().
       |[12:14..12:15): L => _empty_/n1.L#
       |[12:15..12:15):  => _empty_/n1.L#`<init>`().
       |[13:2..13:3): s => _empty_/n1.`s_=`().
       |[13:2..13:3): s => _empty_/n1.s().
       |[13:4..13:6): += => _empty_/n1.L#`+`().
       |[14:2..14:3): s => _empty_/n1.`s_=`().
       |[14:2..14:3): s => _empty_/n1.s().
       |[14:4..14:7): ::= => _empty_/n1.L#`::`().
       |""".stripMargin,
  )

  occurrences(
    "updates and assignment operators on applications",
    """|object n2 {
       |  val a = Array(1)
       |  a(0) = 2
       |  a(0) += 1
       |  a.update(0, 4)
       |  class M { def apply(i: Int) = i; def update(i: Int, v: Int) = () }
       |  val m = new M
       |  m(1) = 3
       |  m(1) += 1
       |  class B { def +=(i: Int) = this; def -=(i: Int) = this; def ++=(i: Int) = this }
       |  val b = new B
       |  b += 2
       |  b -= 2
       |  b ++= 3
       |}
       |""".stripMargin,
    """|[0:7..0:9): n2 <= _empty_/n2.
       |[1:6..1:7): a <= _empty_/n2.a.
       |[1:10..1:15): Array => scala/Array.
       |[2:2..2:3): a => _empty_/n2.a.
       |[3:2..3:3): a => _empty_/n2.a.
       |[3:7..3:9): += => scala/Int#`+`(+4).
       |[4:2..4:3): a => _empty_/n2.a.
       |[4:4..4:10): update => scala/Array#update().
       |[5:8..5:9): M <= _empty_/n2.M#
       |[5:10..5:10):  <= _empty_/n2.M#`<init>`().
       |[5:16..5:21): apply <= _empty_/n2.M#apply().
       |[5:22..5:23): i <= _empty_/n2.M#apply().(i)
       |[5:25..5:28): Int => scala/Int#
       |[5:32..5:33): i => _empty_/n2.M#apply().(i)
       |[5:39..5:45): update <= _empty_/n2.M#update().
       |[5:46..5:47): i <= _empty_/n2.M#update().(i)
       |[5:49..5:52): Int => scala/Int#
       |[5:54..5:55): v <= _empty_/n2.M#update().(v)
       |[5:57..5:60): Int => scala/Int#
       |[6:6..6:7): m <= _empty_/n2.m.
       |[6:14..6:15): M => _empty_/n2.M#
       |[6:15..6:15):  => _empty_/n2.M#`<init>`().
       |[7:2..7:3): m => _empty_/n2.m.
       |[8:2..8:3): m => _empty_/n2.m.
       |[8:7..8:9): += => scala/Int#`+`(+4).
       |[9:8..9:9): B <= _empty_/n2.B#
       |[9:10..9:10):  <= _empty_/n2.B#`<init>`().
       |[9:16..9:18): += <= _empty_/n2.B#`+=`().
       |[9:19..9:20): i <= _empty_/n2.B#`+=`().(i)
       |[9:22..9:25): Int => scala/Int#
       |[9:39..9:41): -= <= _empty_/n2.B#`-=`().
       |[9:42..9:43): i <= _empty_/n2.B#`-=`().(i)
       |[9:45..9:48): Int => scala/Int#
       |[9:62..9:65): ++= <= _empty_/n2.B#`++=`().
       |[9:66..9:67): i <= _empty_/n2.B#`++=`().(i)
       |[9:69..9:72): Int => scala/Int#
       |[10:6..10:7): b <= _empty_/n2.b.
       |[10:14..10:15): B => _empty_/n2.B#
       |[10:15..10:15):  => _empty_/n2.B#`<init>`().
       |[11:2..11:3): b => _empty_/n2.b.
       |[11:4..11:6): += => _empty_/n2.B#`+=`().
       |[12:2..12:3): b => _empty_/n2.b.
       |[12:4..12:6): -= => _empty_/n2.B#`-=`().
       |[13:2..13:3): b => _empty_/n2.b.
       |[13:4..13:7): ++= => _empty_/n2.B#`++=`().
       |""".stripMargin,
  )

  occurrences(
    "applications of objects, values and functions",
    """|object n4 {
       |  case class Foo(a: Int)
       |  Foo(1)
       |  val f = Foo
       |  f(1)
       |  val g = (i: Int) => i
       |  g(1)
       |  g.apply(2)
       |  Option(1)
       |  List()
       |  List[Int]()
       |  object A { def apply() = 1; def apply(i: Int) = i }
       |  A()
       |  A(1)
       |  class B { def apply(i: Int) = i }
       |  val b = new B
       |  b(1)
       |  new B()(1)
       |}
       |""".stripMargin,
    """|[0:7..0:9): n4 <= _empty_/n4.
       |[1:13..1:16): Foo <= _empty_/n4.Foo#
       |[1:16..1:16):  <= _empty_/n4.Foo#`<init>`().
       |[1:17..1:18): a <= _empty_/n4.Foo#`<init>`().(a)
       |[1:17..1:18): a <= _empty_/n4.Foo#a.
       |[1:20..1:23): Int => scala/Int#
       |[2:2..2:5): Foo => _empty_/n4.Foo.
       |[3:6..3:7): f <= _empty_/n4.f.
       |[3:10..3:13): Foo => _empty_/n4.Foo.
       |[4:2..4:3): f => _empty_/n4.f.
       |[5:6..5:7): g <= _empty_/n4.g.
       |[5:11..5:12): i <= local0
       |[5:14..5:17): Int => scala/Int#
       |[5:22..5:23): i => local0
       |[6:2..6:3): g => _empty_/n4.g.
       |[7:2..7:3): g => _empty_/n4.g.
       |[7:4..7:9): apply => scala/Function1#apply().
       |[8:2..8:8): Option => scala/Option.
       |[9:2..9:6): List => <List.>
       |[10:2..10:6): List => <List.>
       |[10:7..10:10): Int => scala/Int#
       |[11:9..11:10): A <= _empty_/n4.A.
       |[11:17..11:22): apply <= _empty_/n4.A.apply().
       |[11:34..11:39): apply <= _empty_/n4.A.apply(+1).
       |[11:40..11:41): i <= _empty_/n4.A.apply(+1).(i)
       |[11:43..11:46): Int => scala/Int#
       |[11:50..11:51): i => _empty_/n4.A.apply(+1).(i)
       |[12:2..12:3): A => _empty_/n4.A.
       |[13:2..13:3): A => _empty_/n4.A.
       |[14:8..14:9): B <= _empty_/n4.B#
       |[14:10..14:10):  <= _empty_/n4.B#`<init>`().
       |[14:16..14:21): apply <= _empty_/n4.B#apply().
       |[14:22..14:23): i <= _empty_/n4.B#apply().(i)
       |[14:25..14:28): Int => scala/Int#
       |[14:32..14:33): i => _empty_/n4.B#apply().(i)
       |[15:6..15:7): b <= _empty_/n4.b.
       |[15:14..15:15): B => _empty_/n4.B#
       |[15:15..15:15):  => _empty_/n4.B#`<init>`().
       |[16:2..16:3): b => _empty_/n4.b.
       |[17:6..17:7): B => _empty_/n4.B#
       |[17:7..17:7):  => _empty_/n4.B#`<init>`().
       |""".stripMargin,
  )

  occurrences(
    "selections on a Dynamic",
    """|import scala.language.dynamics
       |class n5d extends Dynamic {
       |  def selectDynamic(n: String) = 1
       |  def applyDynamic(n: String)(as: Any*) = 1
       |  def applyDynamicNamed(n: String)(kvs: (String, Any)*) = 1
       |  def updateDynamic(n: String)(v: Any) = ()
       |}
       |object n5 {
       |  val d = new n5d
       |  d.foo
       |  d.bar(1)
       |  d.baz = 2
       |  d.qux(a = 1)
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5d <= _empty_/n5d#
       |[1:10..1:10):  <= _empty_/n5d#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5d#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5d#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[3:6..3:18): applyDynamic <= _empty_/n5d#applyDynamic().
       |[3:19..3:20): n <= _empty_/n5d#applyDynamic().(n)
       |[3:22..3:28): String => scala/Predef.String#
       |[3:30..3:32): as <= _empty_/n5d#applyDynamic().(as)
       |[3:34..3:37): Any => scala/Any#
       |[4:6..4:23): applyDynamicNamed <= _empty_/n5d#applyDynamicNamed().
       |[4:24..4:25): n <= _empty_/n5d#applyDynamicNamed().(n)
       |[4:27..4:33): String => scala/Predef.String#
       |[4:35..4:38): kvs <= _empty_/n5d#applyDynamicNamed().(kvs)
       |[4:41..4:47): String => scala/Predef.String#
       |[4:49..4:52): Any => scala/Any#
       |[5:6..5:19): updateDynamic <= _empty_/n5d#updateDynamic().
       |[5:20..5:21): n <= _empty_/n5d#updateDynamic().(n)
       |[5:23..5:29): String => scala/Predef.String#
       |[5:31..5:32): v <= _empty_/n5d#updateDynamic().(v)
       |[5:34..5:37): Any => scala/Any#
       |[7:7..7:9): n5 <= _empty_/n5.
       |[8:6..8:7): d <= _empty_/n5.d.
       |[8:14..8:17): n5d => _empty_/n5d#
       |[8:17..8:17):  => _empty_/n5d#`<init>`().
       |[9:2..9:3): d => _empty_/n5.d.
       |[9:4..9:7): foo => _empty_/n5d#selectDynamic().
       |[10:2..10:3): d => _empty_/n5.d.
       |[10:4..10:7): bar => _empty_/n5d#applyDynamic().
       |[11:2..11:3): d => _empty_/n5.d.
       |[11:4..11:7): baz => _empty_/n5d#updateDynamic().
       |[12:2..12:3): d => _empty_/n5.d.
       |[12:4..12:7): qux => _empty_/n5d#applyDynamicNamed().
       |""".stripMargin,
  )

  synthetics(
    "selections on a Dynamic",
    """|import scala.language.dynamics
       |class n5d extends Dynamic {
       |  def selectDynamic(n: String) = 1
       |  def applyDynamic(n: String)(as: Any*) = 1
       |  def applyDynamicNamed(n: String)(kvs: (String, Any)*) = 1
       |  def updateDynamic(n: String)(v: Any) = ()
       |}
       |object n5 {
       |  val d = new n5d
       |  d.foo
       |  d.bar(1)
       |  d.baz = 2
       |  d.qux(a = 1)
       |}
       |""".stripMargin,
    "",
  )

  occurrences(
    "more selections on a Dynamic",
    """|import scala.language.dynamics
       |class n5e extends Dynamic {
       |  def selectDynamic(n: String): n5e = this
       |  def applyDynamic[T](n: String)(as: T*): Int = 1
       |  def updateDynamic(n: String)(v: Int): Unit = ()
       |}
       |object n5f {
       |  val d = new n5e
       |  d.foo.bar
       |  d.foo[Int](1)
       |  d foo 1
       |  d.foo += 1
       |  d.foo(1).toString
       |  (d).foo
       |  d.selectDynamic("foo")
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5e <= _empty_/n5e#
       |[1:10..1:10):  <= _empty_/n5e#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5e#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5e#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:35): n5e => _empty_/n5e#
       |[3:6..3:18): applyDynamic <= _empty_/n5e#applyDynamic().
       |[3:19..3:20): T <= _empty_/n5e#applyDynamic().[T]
       |[3:22..3:23): n <= _empty_/n5e#applyDynamic().(n)
       |[3:25..3:31): String => scala/Predef.String#
       |[3:33..3:35): as <= _empty_/n5e#applyDynamic().(as)
       |[3:37..3:38): T => _empty_/n5e#applyDynamic().[T]
       |[3:42..3:45): Int => scala/Int#
       |[4:6..4:19): updateDynamic <= _empty_/n5e#updateDynamic().
       |[4:20..4:21): n <= _empty_/n5e#updateDynamic().(n)
       |[4:23..4:29): String => scala/Predef.String#
       |[4:31..4:32): v <= _empty_/n5e#updateDynamic().(v)
       |[4:34..4:37): Int => scala/Int#
       |[4:40..4:44): Unit => scala/Unit#
       |[6:7..6:10): n5f <= _empty_/n5f.
       |[7:6..7:7): d <= _empty_/n5f.d.
       |[7:14..7:17): n5e => _empty_/n5e#
       |[7:17..7:17):  => _empty_/n5e#`<init>`().
       |[8:2..8:3): d => _empty_/n5f.d.
       |[8:4..8:7): foo => _empty_/n5e#selectDynamic().
       |[8:8..8:11): bar => _empty_/n5e#selectDynamic().
       |[9:2..9:3): d => _empty_/n5f.d.
       |[9:4..9:7): foo => _empty_/n5e#applyDynamic().
       |[9:8..9:11): Int => scala/Int#
       |[10:2..10:3): d => _empty_/n5f.d.
       |[10:4..10:7): foo => _empty_/n5e#applyDynamic().
       |[11:2..11:3): d => _empty_/n5f.d.
       |[11:4..11:7): foo => _empty_/n5e#selectDynamic().
       |[11:8..11:10): += => _empty_/n5e#applyDynamic().
       |[12:2..12:3): d => _empty_/n5f.d.
       |[12:4..12:7): foo => _empty_/n5e#applyDynamic().
       |[12:11..12:19): toString => scala/Any#toString().
       |[13:3..13:4): d => _empty_/n5f.d.
       |[13:6..13:9): foo => _empty_/n5e#selectDynamic().
       |[14:2..14:3): d => _empty_/n5f.d.
       |[14:4..14:17): selectDynamic => _empty_/n5e#selectDynamic().
       |""".stripMargin,
  )

  checkSection(
    "more selections on a Dynamic: synthetics",
    """|import scala.language.dynamics
       |class n5e extends Dynamic {
       |  def selectDynamic(n: String): n5e = this
       |  def applyDynamic[T](n: String)(as: T*): Int = 1
       |  def updateDynamic(n: String)(v: Int): Unit = ()
       |}
       |object n5f {
       |  val d = new n5e
       |  d.foo.bar
       |  d.foo[Int](1)
       |  d foo 1
       |  d.foo += 1
       |  d.foo(1).toString
       |  (d).foo
       |  d.selectDynamic("foo")
       |}
       |""".stripMargin,
    """|[10:2..10:3): d => *[Int]
       |  Int => scala/Int#
       |[11:2..11:7): d.foo => *[Int]
       |  Int => scala/Int#
       |[12:2..12:3): d => *[Int]
       |  Int => scala/Int#
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[10:2..10:3): d => *[Int]
         |  Int => scala/Int#
         |[11:2..11:3): d => *[Int]
         |  Int => scala/Int#
         |[12:2..12:3): d => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
  )

  checkSection(
    "a call that scalac gives a unit argument: occurrences",
    """|object n5j {
       |  scala.concurrent.Future.successful()
       |  Some()
       |  List(())
       |}
       |""".stripMargin,
    """|[0:7..0:10): n5j <= _empty_/n5j.
       |[1:2..1:7): scala => scala/
       |[1:8..1:18): concurrent => scala/concurrent/
       |[1:19..1:25): Future => scala/concurrent/Future.
       |[1:26..1:36): successful => scala/concurrent/Future.successful().
       |[2:2..2:6): Some => scala/Some.
       |[3:2..3:6): List => scala/package.List.
       |""".stripMargin,
    "Occurrences",
    ScalaVersion.Scala212 ->
      """|[0:7..0:10): n5j <= _empty_/n5j.
         |[1:2..1:7): scala => scala/
         |[1:8..1:18): concurrent => scala/concurrent/
         |[1:19..1:25): Future => scala/concurrent/Future.
         |[1:26..1:36): successful => scala/concurrent/Future.successful().
         |[2:2..2:6): Some => scala/Some.
         |[3:2..3:6): List => scala/collection/immutable/List.
         |""".stripMargin,
  )

  checkSection(
    "a call that scalac gives a unit argument: synthetics",
    """|object n5j {
       |  scala.concurrent.Future.successful()
       |  Some()
       |  List(())
       |}
       |""".stripMargin,
    """|[1:2..1:36): scala.concurrent.Future.successful => *[Unit]
       |  Unit => scala/Unit#
       |[2:2..2:6): Some => *.apply[Unit]
       |  apply => scala/Some.apply().
       |  Unit => scala/Unit#
       |[3:2..3:6): List => *.apply[Unit]
       |  apply => scala/collection/IterableFactory#apply().
       |  Unit => scala/Unit#
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[1:2..1:36): scala.concurrent.Future.successful => *[Unit]
         |  Unit => scala/Unit#
         |[2:2..2:6): Some => *.apply[Unit]
         |  apply => scala/Some.apply().
         |  Unit => scala/Unit#
         |[3:2..3:6): List => *.apply[Unit]
         |  apply => scala/collection/immutable/List.apply().
         |  Unit => scala/Unit#
         |""".stripMargin,
  )

  checkSection(
    "selections on a Dynamic with implicit parameters, postfix and operators: occurrences",
    """|import scala.language.{dynamics, implicitConversions, postfixOps}
       |class n5k extends Dynamic {
       |  def selectDynamic(n: String)(implicit o: Ordering[Int]): List[Int] = Nil
       |  def applyDynamic(n: String)(i: Int): Int = i
       |  def applyDynamicNamed(n: String)(kvs: (String, Any)*): Int = 1
       |}
       |object n5l {
       |  implicit def toS(i: List[Int]): String = ""
       |  def g(s: String): Int = 1
       |  val d = new n5k
       |  d.foo
       |  d foo
       |  d(a = 1)
       |  d - 1
       |  for (x <- d.foo) yield x
       |  g(d.foo)
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:23..0:31): dynamics => scala/language.dynamics.
       |[0:33..0:52): implicitConversions => scala/language.implicitConversions.
       |[0:54..0:64): postfixOps => scala/language.postfixOps.
       |[1:6..1:9): n5k <= _empty_/n5k#
       |[1:10..1:10):  <= _empty_/n5k#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5k#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5k#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:40..2:41): o <= _empty_/n5k#selectDynamic().(o)
       |[2:43..2:51): Ordering => scala/package.Ordering#
       |[2:52..2:55): Int => scala/Int#
       |[2:59..2:63): List => scala/package.List#
       |[2:64..2:67): Int => scala/Int#
       |[2:71..2:74): Nil => scala/package.Nil.
       |[3:6..3:18): applyDynamic <= _empty_/n5k#applyDynamic().
       |[3:19..3:20): n <= _empty_/n5k#applyDynamic().(n)
       |[3:22..3:28): String => scala/Predef.String#
       |[3:30..3:31): i <= _empty_/n5k#applyDynamic().(i)
       |[3:33..3:36): Int => scala/Int#
       |[3:39..3:42): Int => scala/Int#
       |[3:45..3:46): i => _empty_/n5k#applyDynamic().(i)
       |[4:6..4:23): applyDynamicNamed <= _empty_/n5k#applyDynamicNamed().
       |[4:24..4:25): n <= _empty_/n5k#applyDynamicNamed().(n)
       |[4:27..4:33): String => scala/Predef.String#
       |[4:35..4:38): kvs <= _empty_/n5k#applyDynamicNamed().(kvs)
       |[4:41..4:47): String => scala/Predef.String#
       |[4:49..4:52): Any => scala/Any#
       |[4:57..4:60): Int => scala/Int#
       |[6:7..6:10): n5l <= _empty_/n5l.
       |[7:15..7:18): toS <= _empty_/n5l.toS().
       |[7:19..7:20): i <= _empty_/n5l.toS().(i)
       |[7:22..7:26): List => scala/package.List#
       |[7:27..7:30): Int => scala/Int#
       |[7:34..7:40): String => scala/Predef.String#
       |[8:6..8:7): g <= _empty_/n5l.g().
       |[8:8..8:9): s <= _empty_/n5l.g().(s)
       |[8:11..8:17): String => scala/Predef.String#
       |[8:20..8:23): Int => scala/Int#
       |[9:6..9:7): d <= _empty_/n5l.d.
       |[9:14..9:17): n5k => _empty_/n5k#
       |[9:17..9:17):  => _empty_/n5k#`<init>`().
       |[10:2..10:3): d => _empty_/n5l.d.
       |[10:4..10:7): foo => _empty_/n5k#selectDynamic().
       |[11:2..11:3): d => _empty_/n5l.d.
       |[11:4..11:7): foo => _empty_/n5k#applyDynamic().
       |[12:2..12:3): d => _empty_/n5l.d.
       |[13:2..13:3): d => _empty_/n5l.d.
       |[13:4..13:5): - => _empty_/n5k#applyDynamic().
       |[14:7..14:8): x <= local0
       |[14:12..14:13): d => _empty_/n5l.d.
       |[14:14..14:17): foo => _empty_/n5k#selectDynamic().
       |[14:25..14:26): x => local0
       |[15:2..15:3): g => _empty_/n5l.g().
       |[15:4..15:5): d => _empty_/n5l.d.
       |[15:6..15:9): foo => _empty_/n5k#selectDynamic().
       |""".stripMargin,
    "Occurrences",
    ScalaVersion.Scala212 ->
      """|[0:7..0:12): scala => scala/
         |[0:13..0:21): language => scala/language.
         |[0:23..0:31): dynamics => scala/language.dynamics.
         |[0:33..0:52): implicitConversions => scala/language.implicitConversions.
         |[0:54..0:64): postfixOps => scala/language.postfixOps.
         |[1:6..1:9): n5k <= _empty_/n5k#
         |[1:10..1:10):  <= _empty_/n5k#`<init>`().
         |[1:18..1:25): Dynamic => scala/Dynamic#
         |[1:25..1:25):  => java/lang/Object#`<init>`().
         |[2:6..2:19): selectDynamic <= _empty_/n5k#selectDynamic().
         |[2:20..2:21): n <= _empty_/n5k#selectDynamic().(n)
         |[2:23..2:29): String => scala/Predef.String#
         |[2:40..2:41): o <= _empty_/n5k#selectDynamic().(o)
         |[2:43..2:51): Ordering => scala/package.Ordering#
         |[2:52..2:55): Int => scala/Int#
         |[2:59..2:63): List => scala/package.List#
         |[2:64..2:67): Int => scala/Int#
         |[2:71..2:74): Nil => scala/collection/immutable/Nil.
         |[3:6..3:18): applyDynamic <= _empty_/n5k#applyDynamic().
         |[3:19..3:20): n <= _empty_/n5k#applyDynamic().(n)
         |[3:22..3:28): String => scala/Predef.String#
         |[3:30..3:31): i <= _empty_/n5k#applyDynamic().(i)
         |[3:33..3:36): Int => scala/Int#
         |[3:39..3:42): Int => scala/Int#
         |[3:45..3:46): i => _empty_/n5k#applyDynamic().(i)
         |[4:6..4:23): applyDynamicNamed <= _empty_/n5k#applyDynamicNamed().
         |[4:24..4:25): n <= _empty_/n5k#applyDynamicNamed().(n)
         |[4:27..4:33): String => scala/Predef.String#
         |[4:35..4:38): kvs <= _empty_/n5k#applyDynamicNamed().(kvs)
         |[4:41..4:47): String => scala/Predef.String#
         |[4:49..4:52): Any => scala/Any#
         |[4:57..4:60): Int => scala/Int#
         |[6:7..6:10): n5l <= _empty_/n5l.
         |[7:15..7:18): toS <= _empty_/n5l.toS().
         |[7:19..7:20): i <= _empty_/n5l.toS().(i)
         |[7:22..7:26): List => scala/package.List#
         |[7:27..7:30): Int => scala/Int#
         |[7:34..7:40): String => scala/Predef.String#
         |[8:6..8:7): g <= _empty_/n5l.g().
         |[8:8..8:9): s <= _empty_/n5l.g().(s)
         |[8:11..8:17): String => scala/Predef.String#
         |[8:20..8:23): Int => scala/Int#
         |[9:6..9:7): d <= _empty_/n5l.d.
         |[9:14..9:17): n5k => _empty_/n5k#
         |[9:17..9:17):  => _empty_/n5k#`<init>`().
         |[10:2..10:3): d => _empty_/n5l.d.
         |[10:4..10:7): foo => _empty_/n5k#selectDynamic().
         |[11:2..11:3): d => _empty_/n5l.d.
         |[11:4..11:7): foo => _empty_/n5k#applyDynamic().
         |[12:2..12:3): d => _empty_/n5l.d.
         |[13:2..13:3): d => _empty_/n5l.d.
         |[13:4..13:5): - => _empty_/n5k#applyDynamic().
         |[14:7..14:8): x <= local0
         |[14:12..14:13): d => _empty_/n5l.d.
         |[14:14..14:17): foo => _empty_/n5k#selectDynamic().
         |[14:25..14:26): x => local0
         |[15:2..15:3): g => _empty_/n5l.g().
         |[15:4..15:5): d => _empty_/n5l.d.
         |[15:6..15:9): foo => _empty_/n5k#selectDynamic().
         |""".stripMargin,
  )

  checkSection(
    "selections on a Dynamic with implicit parameters, postfix and operators: synthetics",
    """|import scala.language.{dynamics, implicitConversions, postfixOps}
       |class n5k extends Dynamic {
       |  def selectDynamic(n: String)(implicit o: Ordering[Int]): List[Int] = Nil
       |  def applyDynamic(n: String)(i: Int): Int = i
       |  def applyDynamicNamed(n: String)(kvs: (String, Any)*): Int = 1
       |}
       |object n5l {
       |  implicit def toS(i: List[Int]): String = ""
       |  def g(s: String): Int = 1
       |  val d = new n5k
       |  d.foo
       |  d foo
       |  d(a = 1)
       |  d - 1
       |  for (x <- d.foo) yield x
       |  g(d.foo)
       |}
       |""".stripMargin,
    """|[10:2..10:7): d.foo => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[14:2..14:26): for (x <- d.foo) yield x => orig(d.foo).map[Int]({(x) => orig(x)})
       |  map => scala/collection/immutable/List#map().
       |  Int => scala/Int#
       |  x => local0
       |[14:12..14:17): d.foo => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[15:4..15:9): d.foo => toS(*)
       |  toS => _empty_/n5l.toS().
       |[15:4..15:9): d.foo => *(Int)
       |  Int => scala/math/Ordering.Int.
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[10:2..10:3): d => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[14:2..14:26): for (x <- d.foo) yield x => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[14:12..14:13): d => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[14:12..14:17): d.foo => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[15:4..15:5): d => toS(*)
         |  toS => _empty_/n5l.toS().
         |[15:4..15:5): d => *(Int)
         |  Int => scala/math/Ordering.Int.
         |""".stripMargin,
  )

  checkSection(
    "a for over a selection on a Dynamic: occurrences",
    """|import scala.language.dynamics
       |class n5m extends Dynamic {
       |  def selectDynamic(n: String): List[Int] = Nil
       |}
       |object n5n {
       |  val d = new n5m
       |  for (x <- d.foo) yield x
       |  for (x <- d.foo; y <- d.bar) yield x + y
       |  d.foo.map(x => x)
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5m <= _empty_/n5m#
       |[1:10..1:10):  <= _empty_/n5m#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5m#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5m#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:36): List => scala/package.List#
       |[2:37..2:40): Int => scala/Int#
       |[2:44..2:47): Nil => scala/package.Nil.
       |[4:7..4:10): n5n <= _empty_/n5n.
       |[5:6..5:7): d <= _empty_/n5n.d.
       |[5:14..5:17): n5m => _empty_/n5m#
       |[5:17..5:17):  => _empty_/n5m#`<init>`().
       |[6:7..6:8): x <= local0
       |[6:12..6:13): d => _empty_/n5n.d.
       |[6:14..6:17): foo => _empty_/n5m#selectDynamic().
       |[6:25..6:26): x => local0
       |[7:7..7:8): x <= local1
       |[7:12..7:13): d => _empty_/n5n.d.
       |[7:14..7:17): foo => _empty_/n5m#selectDynamic().
       |[7:19..7:20): y <= local2
       |[7:24..7:25): d => _empty_/n5n.d.
       |[7:26..7:29): bar => _empty_/n5m#selectDynamic().
       |[7:37..7:38): x => local1
       |[7:39..7:40): + => scala/Int#`+`(+4).
       |[7:41..7:42): y => local2
       |[8:2..8:3): d => _empty_/n5n.d.
       |[8:4..8:7): foo => _empty_/n5m#selectDynamic().
       |[8:8..8:11): map => scala/collection/immutable/List#map().
       |[8:12..8:13): x <= local3
       |[8:17..8:18): x => local3
       |""".stripMargin,
    "Occurrences",
    ScalaVersion.Scala212 ->
      """|[0:7..0:12): scala => scala/
         |[0:13..0:21): language => scala/language.
         |[0:22..0:30): dynamics => scala/language.dynamics.
         |[1:6..1:9): n5m <= _empty_/n5m#
         |[1:10..1:10):  <= _empty_/n5m#`<init>`().
         |[1:18..1:25): Dynamic => scala/Dynamic#
         |[1:25..1:25):  => java/lang/Object#`<init>`().
         |[2:6..2:19): selectDynamic <= _empty_/n5m#selectDynamic().
         |[2:20..2:21): n <= _empty_/n5m#selectDynamic().(n)
         |[2:23..2:29): String => scala/Predef.String#
         |[2:32..2:36): List => scala/package.List#
         |[2:37..2:40): Int => scala/Int#
         |[2:44..2:47): Nil => scala/collection/immutable/Nil.
         |[4:7..4:10): n5n <= _empty_/n5n.
         |[5:6..5:7): d <= _empty_/n5n.d.
         |[5:14..5:17): n5m => _empty_/n5m#
         |[5:17..5:17):  => _empty_/n5m#`<init>`().
         |[6:7..6:8): x <= local0
         |[6:12..6:13): d => _empty_/n5n.d.
         |[6:14..6:17): foo => _empty_/n5m#selectDynamic().
         |[6:25..6:26): x => local0
         |[7:7..7:8): x <= local1
         |[7:12..7:13): d => _empty_/n5n.d.
         |[7:14..7:17): foo => _empty_/n5m#selectDynamic().
         |[7:19..7:20): y <= local2
         |[7:24..7:25): d => _empty_/n5n.d.
         |[7:26..7:29): bar => _empty_/n5m#selectDynamic().
         |[7:37..7:38): x => local1
         |[7:39..7:40): + => scala/Int#`+`(+4).
         |[7:41..7:42): y => local2
         |[8:2..8:3): d => _empty_/n5n.d.
         |[8:4..8:7): foo => _empty_/n5m#selectDynamic().
         |[8:8..8:11): map => scala/collection/immutable/List#map().
         |[8:12..8:13): x <= local3
         |[8:17..8:18): x => local3
         |""".stripMargin,
  )

  checkSection(
    "a for over a selection on a Dynamic: synthetics",
    """|import scala.language.dynamics
       |class n5m extends Dynamic {
       |  def selectDynamic(n: String): List[Int] = Nil
       |}
       |object n5n {
       |  val d = new n5m
       |  for (x <- d.foo) yield x
       |  for (x <- d.foo; y <- d.bar) yield x + y
       |  d.foo.map(x => x)
       |}
       |""".stripMargin,
    """|[6:2..6:26): for (x <- d.foo) yield x => orig(d.foo).map[Int]({(x) => orig(x)})
       |  map => scala/collection/immutable/List#map().
       |  Int => scala/Int#
       |  x => local0
       |[7:2..7:42): for (x <- d.foo; y <- d.bar) yield x + y => orig(d.foo).flatMap[Int]({(x) => orig(d.bar).map[Int]({(y) => orig(x + y)})})
       |  flatMap => scala/collection/immutable/List#flatMap().
       |  Int => scala/Int#
       |  x => local1
       |  map => scala/collection/immutable/List#map().
       |  y => local2
       |[8:2..8:11): d.foo.map => *[Int]
       |  Int => scala/Int#
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[6:2..6:26): for (x <- d.foo) yield x => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[6:12..6:17): d.foo => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[7:2..7:42): for (x <- d.foo; y <- d.bar) yield x + y => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[7:12..7:17): d.foo => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[7:19..7:42): y <- d.bar) yield x + y => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[7:24..7:29): d.bar => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[8:2..8:11): d.foo.map => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[8:2..8:19): d.foo.map(x => x) => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |""".stripMargin,
  )

  private val dynamicOtherFors =
    """|import scala.language.dynamics
       |class n5y extends Dynamic {
       |  def selectDynamic(n: String): List[Int] = null
       |}
       |class n5z extends Dynamic {
       |  def selectDynamic(n: String)(implicit o: Ordering[Int]): Array[Int] = null
       |}
       |class n6b extends Dynamic {
       |  def selectDynamic(n: String): List[(Int, Int)] = null
       |}
       |class n6c extends Dynamic {
       |  def selectDynamic[T](n: String): List[T] = null
       |}
       |object n6a {
       |  val a = new n5y
       |  val b = new n5z
       |  val c = new n6b
       |  val d = new n6c
       |  def xs: List[Int] = null
       |  for (x <- a.foo) println(x)
       |  for (x <- a.foo if x > 0) yield x
       |  for (x <- b.foo) yield x
       |  for (x <- xs; y <- a.foo) yield x + y
       |  for (x <- a.foo; y <- xs) yield x + y
       |  for ((x, 1) <- c.foo) yield x
       |  for (x <- d.foo[Int]) yield x
       |}
       |""".stripMargin

  occurrences(
    "other fors over a selection on a Dynamic",
    dynamicOtherFors,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5y <= _empty_/n5y#
       |[1:10..1:10):  <= _empty_/n5y#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5y#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5y#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:36): List => scala/package.List#
       |[2:37..2:40): Int => scala/Int#
       |[4:6..4:9): n5z <= _empty_/n5z#
       |[4:10..4:10):  <= _empty_/n5z#`<init>`().
       |[4:18..4:25): Dynamic => scala/Dynamic#
       |[4:25..4:25):  => java/lang/Object#`<init>`().
       |[5:6..5:19): selectDynamic <= _empty_/n5z#selectDynamic().
       |[5:20..5:21): n <= _empty_/n5z#selectDynamic().(n)
       |[5:23..5:29): String => scala/Predef.String#
       |[5:40..5:41): o <= _empty_/n5z#selectDynamic().(o)
       |[5:43..5:51): Ordering => scala/package.Ordering#
       |[5:52..5:55): Int => scala/Int#
       |[5:59..5:64): Array => scala/Array#
       |[5:65..5:68): Int => scala/Int#
       |[7:6..7:9): n6b <= _empty_/n6b#
       |[7:10..7:10):  <= _empty_/n6b#`<init>`().
       |[7:18..7:25): Dynamic => scala/Dynamic#
       |[7:25..7:25):  => java/lang/Object#`<init>`().
       |[8:6..8:19): selectDynamic <= _empty_/n6b#selectDynamic().
       |[8:20..8:21): n <= _empty_/n6b#selectDynamic().(n)
       |[8:23..8:29): String => scala/Predef.String#
       |[8:32..8:36): List => scala/package.List#
       |[8:38..8:41): Int => scala/Int#
       |[8:43..8:46): Int => scala/Int#
       |[10:6..10:9): n6c <= _empty_/n6c#
       |[10:10..10:10):  <= _empty_/n6c#`<init>`().
       |[10:18..10:25): Dynamic => scala/Dynamic#
       |[10:25..10:25):  => java/lang/Object#`<init>`().
       |[11:6..11:19): selectDynamic <= _empty_/n6c#selectDynamic().
       |[11:20..11:21): T <= _empty_/n6c#selectDynamic().[T]
       |[11:23..11:24): n <= _empty_/n6c#selectDynamic().(n)
       |[11:26..11:32): String => scala/Predef.String#
       |[11:35..11:39): List => scala/package.List#
       |[11:40..11:41): T => _empty_/n6c#selectDynamic().[T]
       |[13:7..13:10): n6a <= _empty_/n6a.
       |[14:6..14:7): a <= _empty_/n6a.a.
       |[14:14..14:17): n5y => _empty_/n5y#
       |[14:17..14:17):  => _empty_/n5y#`<init>`().
       |[15:6..15:7): b <= _empty_/n6a.b.
       |[15:14..15:17): n5z => _empty_/n5z#
       |[15:17..15:17):  => _empty_/n5z#`<init>`().
       |[16:6..16:7): c <= _empty_/n6a.c.
       |[16:14..16:17): n6b => _empty_/n6b#
       |[16:17..16:17):  => _empty_/n6b#`<init>`().
       |[17:6..17:7): d <= _empty_/n6a.d.
       |[17:14..17:17): n6c => _empty_/n6c#
       |[17:17..17:17):  => _empty_/n6c#`<init>`().
       |[18:6..18:8): xs <= _empty_/n6a.xs().
       |[18:10..18:14): List => scala/package.List#
       |[18:15..18:18): Int => scala/Int#
       |[19:7..19:8): x <= local0
       |[19:12..19:13): a => _empty_/n6a.a.
       |[19:14..19:17): foo => _empty_/n5y#selectDynamic().
       |[19:19..19:26): println => scala/Predef.println(+1).
       |[19:27..19:28): x => local0
       |[20:7..20:8): x <= local1
       |[20:12..20:13): a => _empty_/n6a.a.
       |[20:14..20:17): foo => _empty_/n5y#selectDynamic().
       |[20:21..20:22): x => local1
       |[20:23..20:24): > => scala/Int#`>`(+3).
       |[20:34..20:35): x => local1
       |[21:7..21:8): x <= local2
       |[21:12..21:13): b => _empty_/n6a.b.
       |[21:14..21:17): foo => _empty_/n5z#selectDynamic().
       |[21:25..21:26): x => local2
       |[22:7..22:8): x <= local3
       |[22:12..22:14): xs => _empty_/n6a.xs().
       |[22:16..22:17): y <= local4
       |[22:21..22:22): a => _empty_/n6a.a.
       |[22:23..22:26): foo => _empty_/n5y#selectDynamic().
       |[22:34..22:35): x => local3
       |[22:36..22:37): + => scala/Int#`+`(+4).
       |[22:38..22:39): y => local4
       |[23:7..23:8): x <= local5
       |[23:12..23:13): a => _empty_/n6a.a.
       |[23:14..23:17): foo => _empty_/n5y#selectDynamic().
       |[23:19..23:20): y <= local6
       |[23:24..23:26): xs => _empty_/n6a.xs().
       |[23:34..23:35): x => local5
       |[23:36..23:37): + => scala/Int#`+`(+4).
       |[23:38..23:39): y => local6
       |[24:8..24:9): x <= local8
       |[24:17..24:18): c => _empty_/n6a.c.
       |[24:19..24:22): foo => _empty_/n6b#selectDynamic().
       |[24:30..24:31): x => local8
       |[25:7..25:8): x <= local9
       |[25:12..25:13): d => _empty_/n6a.d.
       |[25:14..25:17): foo => _empty_/n6c#selectDynamic().
       |[25:18..25:21): Int => scala/Int#
       |[25:30..25:31): x => local9
       |""".stripMargin,
  )

  checkSection(
    "other fors over a selection on a Dynamic: synthetics",
    dynamicOtherFors,
    """|[19:2..19:29): for (x <- a.foo) println(x) => orig(a.foo).foreach[Unit]({(x) => orig(println(x))})
       |  foreach => scala/collection/immutable/List#foreach().
       |  Unit => scala/Unit#
       |  x => local0
       |[20:2..20:35): for (x <- a.foo if x > 0) yield x => orig(a.foo).withFilter({(x) => orig(x > 0)}).map[Int]({(x) => orig(x)})
       |  withFilter => scala/collection/IterableOps#withFilter().
       |  x => local1
       |  map => scala/collection/WithFilter#map().
       |  Int => scala/Int#
       |[21:2..21:26): for (x <- b.foo) yield x => orig(b.foo).map[Int]({(x) => orig(x)})((`macro-expandee` : ClassTag[Int]))
       |  map => scala/collection/ArrayOps#map().
       |  Int => scala/Int#
       |  x => local2
       |  ClassTag => scala/reflect/ClassTag#
       |[21:12..21:17): b.foo => intArrayOps(*)
       |  intArrayOps => scala/Predef.intArrayOps().
       |[21:12..21:17): b.foo => *(Int)
       |  Int => scala/math/Ordering.Int.
       |[22:2..22:39): for (x <- xs; y <- a.foo) yield x + y => orig(xs).flatMap[Int]({(x) => orig(a.foo).map[Int]({(y) => orig(x + y)})})
       |  flatMap => scala/collection/immutable/List#flatMap().
       |  Int => scala/Int#
       |  x => local3
       |  map => scala/collection/immutable/List#map().
       |  y => local4
       |[23:2..23:39): for (x <- a.foo; y <- xs) yield x + y => orig(a.foo).flatMap[Int]({(x) => orig(xs).map[Int]({(y) => orig(x + y)})})
       |  flatMap => scala/collection/immutable/List#flatMap().
       |  Int => scala/Int#
       |  x => local5
       |  map => scala/collection/immutable/List#map().
       |  y => local6
       |[24:2..24:31): for ((x, 1) <- c.foo) yield x => orig(c.foo).map[Int]({(x$1) => orig(x)})
       |  map => scala/collection/WithFilter#map().
       |  Int => scala/Int#
       |  x$1 => local7
       |[25:12..25:22): d.foo[Int] => *[Int]
       |  Int => scala/Int#
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[19:12..19:17): a.foo => *[Unit]
         |  Unit => scala/Unit#
         |[20:2..20:35): for (x <- a.foo if x > 0) yield x => orig(a.foo if x > 0).map[Int, List[Int]]({(x) => orig(x)})(List.canBuildFrom[Int])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local1
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[21:2..21:26): for (x <- b.foo) yield x => *(canBuildFrom((`macro-expandee` : ClassTag[Int])))
         |  canBuildFrom => scala/Array.canBuildFrom().
         |  ClassTag => scala/reflect/ClassTag#
         |  Int => scala/Int#
         |[21:12..21:13): b => intArrayOps(*)
         |  intArrayOps => scala/Predef.intArrayOps().
         |[21:12..21:13): b => *(Int)
         |  Int => scala/math/Ordering.Int.
         |[21:12..21:17): b.foo => *[Int, Array[Int]]
         |  Int => scala/Int#
         |  Array => scala/Array#
         |[22:2..22:39): for (x <- xs; y <- a.foo) yield x + y => orig(xs).flatMap[Int, List[Int]]({(x) => orig(y <- a.foo) yield x + y)})(List.canBuildFrom[Int])
         |  flatMap => scala/collection/immutable/List#flatMap().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x => local3
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[22:16..22:39): y <- a.foo) yield x + y => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[22:21..22:26): a.foo => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[23:2..23:39): for (x <- a.foo; y <- xs) yield x + y => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[23:12..23:17): a.foo => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |[23:19..23:39): y <- xs) yield x + y => orig(xs).map[Int, List[Int]]({(y) => orig(x + y)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  y => local6
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[24:2..24:31): for ((x, 1) <- c.foo) yield x => orig(c.foo).map[Int, List[Int]]({(x$1) => orig(x)})(List.canBuildFrom[Int])
         |  map => scala/collection/generic/FilterMonadic#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x$1 => local7
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[25:2..25:31): for (x <- d.foo[Int]) yield x => *(List.canBuildFrom[Int])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Int => scala/Int#
         |[25:12..25:22): d.foo[Int] => *[Int, List[Int]]
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |""".stripMargin,
  )

  checkSection(
    "a for over a selection on a Dynamic, with a value definition: occurrences",
    """|import scala.language.dynamics
       |class n6d extends Dynamic {
       |  def selectDynamic(n: String): List[Int] = null
       |}
       |object n6e {
       |  val a = new n6d
       |  for (x <- a.foo; y = x + 1) yield y
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n6d <= _empty_/n6d#
       |[1:10..1:10):  <= _empty_/n6d#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n6d#selectDynamic().
       |[2:20..2:21): n <= _empty_/n6d#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:36): List => scala/package.List#
       |[2:37..2:40): Int => scala/Int#
       |[4:7..4:10): n6e <= _empty_/n6e.
       |[5:6..5:7): a <= _empty_/n6e.a.
       |[5:14..5:17): n6d => _empty_/n6d#
       |[5:17..5:17):  => _empty_/n6d#`<init>`().
       |[6:7..6:8): x <= local0
       |[6:12..6:13): a => _empty_/n6e.a.
       |[6:14..6:17): foo => _empty_/n6d#selectDynamic().
       |[6:19..6:20): y <= local2
       |[6:23..6:24): x => local0
       |[6:25..6:26): + => scala/Int#`+`(+4).
       |[6:36..6:37): y => local2
       |""".stripMargin,
    "Occurrences",
    ScalaVersion.Scala212 ->
      """|[0:7..0:12): scala => scala/
         |[0:13..0:21): language => scala/language.
         |[0:22..0:30): dynamics => scala/language.dynamics.
         |[1:6..1:9): n6d <= _empty_/n6d#
         |[1:10..1:10):  <= _empty_/n6d#`<init>`().
         |[1:18..1:25): Dynamic => scala/Dynamic#
         |[1:25..1:25):  => java/lang/Object#`<init>`().
         |[2:6..2:19): selectDynamic <= _empty_/n6d#selectDynamic().
         |[2:20..2:21): n <= _empty_/n6d#selectDynamic().(n)
         |[2:23..2:29): String => scala/Predef.String#
         |[2:32..2:36): List => scala/package.List#
         |[2:37..2:40): Int => scala/Int#
         |[4:7..4:10): n6e <= _empty_/n6e.
         |[5:6..5:7): a <= _empty_/n6e.a.
         |[5:14..5:17): n6d => _empty_/n6d#
         |[5:17..5:17):  => _empty_/n6d#`<init>`().
         |[6:7..6:8): x <= local1
         |[6:12..6:13): a => _empty_/n6e.a.
         |[6:14..6:17): foo => _empty_/n6d#selectDynamic().
         |[6:19..6:20): y <= local2
         |[6:23..6:24): x => local1
         |[6:25..6:26): + => scala/Int#`+`(+4).
         |[6:36..6:37): y => local2
         |""".stripMargin,
  )

  checkSection(
    "a for over a selection on a Dynamic, with a value definition: synthetics",
    """|import scala.language.dynamics
       |class n6d extends Dynamic {
       |  def selectDynamic(n: String): List[Int] = null
       |}
       |object n6e {
       |  val a = new n6d
       |  for (x <- a.foo; y = x + 1) yield y
       |}
       |""".stripMargin,
    """|[6:2..6:37): for (x <- a.foo; y = x + 1) yield y => orig(a.foo).map[Tuple2[Int, Int]]({(x) => orig(y = x + 1)}).map[Int]({(x$1) => orig(y)})
       |  map => scala/collection/immutable/List#map().
       |  Tuple2 => scala/Tuple2#
       |  Int => scala/Int#
       |  x => local0
       |  x$1 => local1
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[6:2..6:37): for (x <- a.foo; y = x + 1) yield y => orig(x <- a.foo; y = x + 1).map[Int, List[Int]]({(x$1) => orig(y)})(List.canBuildFrom[Int])
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |  x$1 => local0
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |[6:7..6:28): x <- a.foo; y = x + 1 => *(List.canBuildFrom[Tuple2[Int, Int]])
         |  List => scala/collection/immutable/List.
         |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |[6:12..6:17): a.foo => *[Tuple2[Int, Int], List[Tuple2[Int, Int]]]
         |  Tuple2 => scala/Tuple2#
         |  Int => scala/Int#
         |  List => scala/collection/immutable/List#
         |""".stripMargin,
  )

  occurrences(
    "a postfix selection on a Dynamic",
    """|import scala.language.{dynamics, postfixOps}
       |class n5o extends Dynamic {
       |  def selectDynamic(n: String): Int = 1
       |}
       |object n5p {
       |  val d = new n5o
       |  val a = d foo
       |  val b = (d foo)
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:23..0:31): dynamics => scala/language.dynamics.
       |[0:33..0:43): postfixOps => scala/language.postfixOps.
       |[1:6..1:9): n5o <= _empty_/n5o#
       |[1:10..1:10):  <= _empty_/n5o#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5o#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5o#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:35): Int => scala/Int#
       |[4:7..4:10): n5p <= _empty_/n5p.
       |[5:6..5:7): d <= _empty_/n5p.d.
       |[5:14..5:17): n5o => _empty_/n5o#
       |[5:17..5:17):  => _empty_/n5o#`<init>`().
       |[6:6..6:7): a <= _empty_/n5p.a.
       |[6:10..6:11): d => _empty_/n5p.d.
       |[6:12..6:15): foo => _empty_/n5o#selectDynamic().
       |[7:6..7:7): b <= _empty_/n5p.b.
       |[7:11..7:12): d => _empty_/n5p.d.
       |[7:13..7:16): foo => _empty_/n5o#selectDynamic().
       |""".stripMargin,
  )

  checkSection(
    "a postfix selection on a Dynamic: synthetics",
    """|import scala.language.{dynamics, postfixOps}
       |class n5o extends Dynamic {
       |  def selectDynamic(n: String): Int = 1
       |}
       |object n5p {
       |  val d = new n5o
       |  val a = d foo
       |  val b = (d foo)
       |}
       |""".stripMargin,
    "",
    "Synthetics",
  )

  private val dynamicOtherForms =
    """|import scala.language.dynamics
       |class n5g extends Dynamic {
       |  def selectDynamic(n: String): n5g = this
       |  def applyDynamic[T](n: String)(as: T*): Int = 1
       |  def applyDynamicNamed(n: String)(kvs: (String, Int)*): Int = 1
       |  def updateDynamic(n: String)(v: Int): Unit = ()
       |}
       |object n5h {
       |  val d = new n5g
       |  d(1)
       |  d.foo(1) = 2
       |  d.`foo-bar`
       |  d.foo.bar(1)
       |  d.foo.baz = 1
       |  d.foo(a = 1)
       |  d foo (a = 1)
       |  ((d)).foo
       |}
       |""".stripMargin

  occurrences(
    "other selections on a Dynamic",
    dynamicOtherForms,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5g <= _empty_/n5g#
       |[1:10..1:10):  <= _empty_/n5g#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[1:25..1:25):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5g#selectDynamic().
       |[2:20..2:21): n <= _empty_/n5g#selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:35): n5g => _empty_/n5g#
       |[3:6..3:18): applyDynamic <= _empty_/n5g#applyDynamic().
       |[3:19..3:20): T <= _empty_/n5g#applyDynamic().[T]
       |[3:22..3:23): n <= _empty_/n5g#applyDynamic().(n)
       |[3:25..3:31): String => scala/Predef.String#
       |[3:33..3:35): as <= _empty_/n5g#applyDynamic().(as)
       |[3:37..3:38): T => _empty_/n5g#applyDynamic().[T]
       |[3:42..3:45): Int => scala/Int#
       |[4:6..4:23): applyDynamicNamed <= _empty_/n5g#applyDynamicNamed().
       |[4:24..4:25): n <= _empty_/n5g#applyDynamicNamed().(n)
       |[4:27..4:33): String => scala/Predef.String#
       |[4:35..4:38): kvs <= _empty_/n5g#applyDynamicNamed().(kvs)
       |[4:41..4:47): String => scala/Predef.String#
       |[4:49..4:52): Int => scala/Int#
       |[4:57..4:60): Int => scala/Int#
       |[5:6..5:19): updateDynamic <= _empty_/n5g#updateDynamic().
       |[5:20..5:21): n <= _empty_/n5g#updateDynamic().(n)
       |[5:23..5:29): String => scala/Predef.String#
       |[5:31..5:32): v <= _empty_/n5g#updateDynamic().(v)
       |[5:34..5:37): Int => scala/Int#
       |[5:40..5:44): Unit => scala/Unit#
       |[7:7..7:10): n5h <= _empty_/n5h.
       |[8:6..8:7): d <= _empty_/n5h.d.
       |[8:14..8:17): n5g => _empty_/n5g#
       |[8:17..8:17):  => _empty_/n5g#`<init>`().
       |[9:2..9:3): d => _empty_/n5h.d.
       |[10:2..10:3): d => _empty_/n5h.d.
       |[10:4..10:7): foo => _empty_/n5g#selectDynamic().
       |[11:2..11:3): d => _empty_/n5h.d.
       |[11:4..11:13): `foo-bar` => _empty_/n5g#selectDynamic().
       |[12:2..12:3): d => _empty_/n5h.d.
       |[12:4..12:7): foo => _empty_/n5g#selectDynamic().
       |[12:8..12:11): bar => _empty_/n5g#applyDynamic().
       |[13:2..13:3): d => _empty_/n5h.d.
       |[13:4..13:7): foo => _empty_/n5g#selectDynamic().
       |[13:8..13:11): baz => _empty_/n5g#updateDynamic().
       |[14:2..14:3): d => _empty_/n5h.d.
       |[14:4..14:7): foo => _empty_/n5g#applyDynamicNamed().
       |[15:2..15:3): d => _empty_/n5h.d.
       |[15:4..15:7): foo => _empty_/n5g#applyDynamicNamed().
       |[16:4..16:5): d => _empty_/n5h.d.
       |[16:8..16:11): foo => _empty_/n5g#selectDynamic().
       |""".stripMargin,
  )

  checkSection(
    "other selections on a Dynamic: synthetics",
    dynamicOtherForms,
    """|[9:2..9:3): d => *[Int]
       |  Int => scala/Int#
       |[10:2..10:7): d.foo => *[Int]
       |  Int => scala/Int#
       |[12:2..12:7): d.foo => *[Int]
       |  Int => scala/Int#
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[9:2..9:3): d => *[Int]
         |  Int => scala/Int#
         |[10:2..10:3): d => *[Int]
         |  Int => scala/Int#
         |[12:2..12:3): d => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
  )

  private val dynamicInheritedTyped =
    """|import scala.language.dynamics
       |trait n5q extends Dynamic {
       |  def selectDynamic[T](n: String): T = null.asInstanceOf[T]
       |  def updateDynamic[T](n: String)(v: T): Unit = ()
       |  def applyDynamicNamed[T](n: String)(kvs: (String, T)*): Int = 1
       |}
       |class n5r extends n5q
       |object n5s {
       |  val d = new n5r
       |  d.foo[Int]
       |  d.bar = 1
       |  d.qux[Int](a = 1)
       |}
       |""".stripMargin

  occurrences(
    "inherited and typed selections on a Dynamic",
    dynamicInheritedTyped,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5q <= _empty_/n5q#
       |[1:10..1:10):  <= _empty_/n5q#`<init>`().
       |[1:18..1:25): Dynamic => scala/Dynamic#
       |[2:6..2:19): selectDynamic <= _empty_/n5q#selectDynamic().
       |[2:20..2:21): T <= _empty_/n5q#selectDynamic().[T]
       |[2:23..2:24): n <= _empty_/n5q#selectDynamic().(n)
       |[2:26..2:32): String => scala/Predef.String#
       |[2:35..2:36): T => _empty_/n5q#selectDynamic().[T]
       |[2:44..2:56): asInstanceOf => scala/Any#asInstanceOf().
       |[2:57..2:58): T => _empty_/n5q#selectDynamic().[T]
       |[3:6..3:19): updateDynamic <= _empty_/n5q#updateDynamic().
       |[3:20..3:21): T <= _empty_/n5q#updateDynamic().[T]
       |[3:23..3:24): n <= _empty_/n5q#updateDynamic().(n)
       |[3:26..3:32): String => scala/Predef.String#
       |[3:34..3:35): v <= _empty_/n5q#updateDynamic().(v)
       |[3:37..3:38): T => _empty_/n5q#updateDynamic().[T]
       |[3:41..3:45): Unit => scala/Unit#
       |[4:6..4:23): applyDynamicNamed <= _empty_/n5q#applyDynamicNamed().
       |[4:24..4:25): T <= _empty_/n5q#applyDynamicNamed().[T]
       |[4:27..4:28): n <= _empty_/n5q#applyDynamicNamed().(n)
       |[4:30..4:36): String => scala/Predef.String#
       |[4:38..4:41): kvs <= _empty_/n5q#applyDynamicNamed().(kvs)
       |[4:44..4:50): String => scala/Predef.String#
       |[4:52..4:53): T => _empty_/n5q#applyDynamicNamed().[T]
       |[4:58..4:61): Int => scala/Int#
       |[6:6..6:9): n5r <= _empty_/n5r#
       |[6:10..6:10):  <= _empty_/n5r#`<init>`().
       |[6:18..6:21): n5q => _empty_/n5q#
       |[6:21..6:21):  => java/lang/Object#`<init>`().
       |[7:7..7:10): n5s <= _empty_/n5s.
       |[8:6..8:7): d <= _empty_/n5s.d.
       |[8:14..8:17): n5r => _empty_/n5r#
       |[8:17..8:17):  => _empty_/n5r#`<init>`().
       |[9:2..9:3): d => _empty_/n5s.d.
       |[9:4..9:7): foo => _empty_/n5q#selectDynamic().
       |[9:8..9:11): Int => scala/Int#
       |[10:2..10:3): d => _empty_/n5s.d.
       |[10:4..10:7): bar => _empty_/n5q#updateDynamic().
       |[11:2..11:3): d => _empty_/n5s.d.
       |[11:4..11:7): qux => _empty_/n5q#applyDynamicNamed().
       |[11:8..11:11): Int => scala/Int#
       |""".stripMargin,
  )

  checkSection(
    "inherited and typed selections on a Dynamic: synthetics",
    dynamicInheritedTyped,
    """|[10:2..10:3): d => *[Int]
       |  Int => scala/Int#
       |""".stripMargin,
    "Synthetics",
  )

  private val dynamicInExpressions =
    """|import scala.language.dynamics
       |class n5u { var x = 1; def update(k: Int, v: Int): Unit = () }
       |class n5t extends Dynamic {
       |  def selectDynamic(n: String): n5u = new n5u
       |  def applyDynamic(n: String)(i: Int): Int = i
       |}
       |object n5v {
       |  val d = new n5t
       |  def show(t: sourcecode.Text[n5u]) = t.source
       |  d.foo(1) = 2
       |  d.foo.x += 1
       |  s"${d.foo}"
       |  show(d.foo)
       |  1 +: d
       |}
       |""".stripMargin

  occurrences(
    "selections on a Dynamic in other expressions",
    dynamicInExpressions,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:6..1:9): n5u <= _empty_/n5u#
       |[1:10..1:10):  <= _empty_/n5u#`<init>`().
       |[1:16..1:17): x <= _empty_/n5u#x().
       |[1:27..1:33): update <= _empty_/n5u#update().
       |[1:34..1:35): k <= _empty_/n5u#update().(k)
       |[1:37..1:40): Int => scala/Int#
       |[1:42..1:43): v <= _empty_/n5u#update().(v)
       |[1:45..1:48): Int => scala/Int#
       |[1:51..1:55): Unit => scala/Unit#
       |[2:6..2:9): n5t <= _empty_/n5t#
       |[2:10..2:10):  <= _empty_/n5t#`<init>`().
       |[2:18..2:25): Dynamic => scala/Dynamic#
       |[2:25..2:25):  => java/lang/Object#`<init>`().
       |[3:6..3:19): selectDynamic <= _empty_/n5t#selectDynamic().
       |[3:20..3:21): n <= _empty_/n5t#selectDynamic().(n)
       |[3:23..3:29): String => scala/Predef.String#
       |[3:32..3:35): n5u => _empty_/n5u#
       |[3:42..3:45): n5u => _empty_/n5u#
       |[3:45..3:45):  => _empty_/n5u#`<init>`().
       |[4:6..4:18): applyDynamic <= _empty_/n5t#applyDynamic().
       |[4:19..4:20): n <= _empty_/n5t#applyDynamic().(n)
       |[4:22..4:28): String => scala/Predef.String#
       |[4:30..4:31): i <= _empty_/n5t#applyDynamic().(i)
       |[4:33..4:36): Int => scala/Int#
       |[4:39..4:42): Int => scala/Int#
       |[4:45..4:46): i => _empty_/n5t#applyDynamic().(i)
       |[6:7..6:10): n5v <= _empty_/n5v.
       |[7:6..7:7): d <= _empty_/n5v.d.
       |[7:14..7:17): n5t => _empty_/n5t#
       |[7:17..7:17):  => _empty_/n5t#`<init>`().
       |[8:6..8:10): show <= _empty_/n5v.show().
       |[8:11..8:12): t <= _empty_/n5v.show().(t)
       |[8:14..8:24): sourcecode => sourcecode/
       |[8:25..8:29): Text => sourcecode/Text#
       |[8:30..8:33): n5u => _empty_/n5u#
       |[8:38..8:39): t => _empty_/n5v.show().(t)
       |[8:40..8:46): source => sourcecode/Text#source.
       |[9:2..9:3): d => _empty_/n5v.d.
       |[9:4..9:7): foo => _empty_/n5t#selectDynamic().
       |[10:2..10:3): d => _empty_/n5v.d.
       |[10:4..10:7): foo => _empty_/n5t#selectDynamic().
       |[10:8..10:9): x => _empty_/n5u#`x_=`().
       |[10:8..10:9): x => _empty_/n5u#x().
       |[10:10..10:12): += => scala/Int#`+`(+4).
       |[11:2..11:3): s => scala/StringContext#s().
       |[11:6..11:7): d => _empty_/n5v.d.
       |[11:8..11:11): foo => _empty_/n5t#selectDynamic().
       |[12:2..12:6): show => _empty_/n5v.show().
       |[12:7..12:8): d => _empty_/n5v.d.
       |[12:9..12:12): foo => _empty_/n5t#selectDynamic().
       |[13:4..13:6): +: => _empty_/n5t#applyDynamic().
       |[13:7..13:8): d => _empty_/n5v.d.
       |""".stripMargin,
  )

  checkSection(
    "selections on a Dynamic in other expressions: synthetics",
    dynamicInExpressions,
    """|[11:2..11:2):  => *.apply
       |  apply => scala/StringContext.apply().
       |[12:7..12:12): d.foo => Text.generate[n5u](*)
       |  Text => sourcecode/Text.
       |  generate => sourcecode/TextMacros#generate().
       |  n5u => _empty_/n5u#
       |""".stripMargin,
    "Synthetics",
    ScalaVersion.Scala212 ->
      """|[11:2..11:2):  => *.apply
         |  apply => scala/StringContext.apply().
         |[12:7..12:8): d => Text.generate[n5u](*)
         |  Text => sourcecode/Text.
         |  generate => sourcecode/TextMacros#generate().
         |  n5u => _empty_/n5u#
         |""".stripMargin,
  )

  occurrences(
    "selections on a Dynamic object",
    """|import scala.language.dynamics
       |object n5w extends Dynamic {
       |  def selectDynamic(n: String): Int = 1
       |  def applyDynamic(n: String)(i: Int): Int = i
       |}
       |object n5x {
       |  n5w.foo
       |  n5w.bar(1)
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:21): language => scala/language.
       |[0:22..0:30): dynamics => scala/language.dynamics.
       |[1:7..1:10): n5w <= _empty_/n5w.
       |[1:19..1:26): Dynamic => scala/Dynamic#
       |[1:26..1:26):  => java/lang/Object#`<init>`().
       |[2:6..2:19): selectDynamic <= _empty_/n5w.selectDynamic().
       |[2:20..2:21): n <= _empty_/n5w.selectDynamic().(n)
       |[2:23..2:29): String => scala/Predef.String#
       |[2:32..2:35): Int => scala/Int#
       |[3:6..3:18): applyDynamic <= _empty_/n5w.applyDynamic().
       |[3:19..3:20): n <= _empty_/n5w.applyDynamic().(n)
       |[3:22..3:28): String => scala/Predef.String#
       |[3:30..3:31): i <= _empty_/n5w.applyDynamic().(i)
       |[3:33..3:36): Int => scala/Int#
       |[3:39..3:42): Int => scala/Int#
       |[3:45..3:46): i => _empty_/n5w.applyDynamic().(i)
       |[5:7..5:10): n5x <= _empty_/n5x.
       |[6:2..6:5): n5w => _empty_/n5w.
       |[6:6..6:9): foo => _empty_/n5w.selectDynamic().
       |[7:2..7:5): n5w => _empty_/n5w.
       |[7:6..7:9): bar => _empty_/n5w.applyDynamic().
       |""".stripMargin,
  )

  synthetics(
    "selections on a Dynamic object",
    """|import scala.language.dynamics
       |object n5w extends Dynamic {
       |  def selectDynamic(n: String): Int = 1
       |  def applyDynamic(n: String)(i: Int): Int = i
       |}
       |object n5x {
       |  n5w.foo
       |  n5w.bar(1)
       |}
       |""".stripMargin,
    "",
  )

  occurrences(
    "string interpolators",
    """|object n6 {
       |  val x = 1
       |  s"a $x"
       |  raw"\n$x"
       |  implicit class Ctx(sc: StringContext) { def my(args: Any*) = 1 }
       |  my"a $x"
       |}
       |""".stripMargin,
    """|[0:7..0:9): n6 <= _empty_/n6.
       |[1:6..1:7): x <= _empty_/n6.x.
       |[2:2..2:3): s => scala/StringContext#s().
       |[2:7..2:8): x => _empty_/n6.x.
       |[3:2..3:5): raw => scala/StringContext#raw().
       |[3:9..3:10): x => _empty_/n6.x.
       |[4:17..4:20): Ctx <= _empty_/n6.Ctx#
       |[4:20..4:20):  <= _empty_/n6.Ctx#`<init>`().
       |[4:21..4:23): sc <= _empty_/n6.Ctx#`<init>`().(sc)
       |[4:21..4:23): sc <= _empty_/n6.Ctx#sc.
       |[4:25..4:38): StringContext => scala/StringContext#
       |[4:46..4:48): my <= _empty_/n6.Ctx#my().
       |[4:49..4:53): args <= _empty_/n6.Ctx#my().(args)
       |[4:55..4:58): Any => scala/Any#
       |[5:2..5:4): my => _empty_/n6.Ctx#my().
       |[5:8..5:9): x => _empty_/n6.x.
       |""".stripMargin,
  )

  if (ScalaVersion.is213) occurrences(
    "a string interpolator in a pattern",
    """|object n6p {
       |  "a-b" match { case s"$a-$b" => a + b }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n6p <= _empty_/n6p.
       |[1:21..1:22): s => scala/StringContext#s.
       |[1:24..1:25): a <= local0
       |[1:27..1:28): b <= local1
       |[1:33..1:34): a => local0
       |[1:35..1:36): + => java/lang/String#`+`().
       |[1:37..1:38): b => local1
       |""".stripMargin,
  )

  synthetics(
    "an s interpolation",
    """|package n6a
       |object O { val x = 1; def a = s"a $x" }
       |""".stripMargin,
    """|[1:30..1:30):  => *.apply
       |  apply => scala/StringContext.apply().
       |""".stripMargin,
  )

  synthetics(
    "a raw interpolation",
    """|package n6b
       |object O { val x = 1; def b = raw"\n$x" }
       |""".stripMargin,
    """|[1:30..1:30):  => *.apply
       |  apply => scala/StringContext.apply().
       |""".stripMargin,
  )

  synthetics(
    "an f interpolation",
    """|package n6c
       |object O { val x = 1; def c = f"$x" }
       |""".stripMargin,
    """|[1:30..1:30):  => *.apply
       |  apply => scala/StringContext.apply().
       |[1:30..1:35): f"$x" => *[Any]
       |  Any => scala/Any#
       |""".stripMargin,
  )

  synthetics(
    "an interpolator of an implicit class",
    """|package n6d
       |object O { val x = 1; implicit class Ctx(sc: StringContext) { def my(args: Any*) = 1 }; def d = my"a $x" }
       |""".stripMargin,
    """|[1:96..1:96):  => *.apply
       |  apply => scala/StringContext.apply().
       |[1:96..1:104): my"a $x" => Ctx(*)
       |  Ctx => n6d/O.Ctx().
       |""".stripMargin,
  )

  synthetics(
    "an interpolation inside an interpolation",
    """|package n6e
       |object O { val x = 1; def i = s"${s"$x"}" }
       |""".stripMargin,
    """|[1:30..1:30):  => *.apply
       |  apply => scala/StringContext.apply().
       |[1:34..1:34):  => *.apply
       |  apply => scala/StringContext.apply().
       |""".stripMargin,
  )

  synthetics(
    "an interpolation without arguments",
    """|package n6f
       |object O { def h = s"abc" }
       |""".stripMargin,
    """|[1:19..1:19):  => *.apply
       |  apply => scala/StringContext.apply().
       |""".stripMargin,
  )

  if (ScalaVersion.is213) synthetics(
    "an interpolation in a pattern",
    """|package n6g
       |object O { def k(o: Any) = o match { case s"a$y" => y; case _ => "" } }
       |""".stripMargin,
    """|[1:42..1:42):  => *.apply
       |  apply => scala/StringContext.apply().
       |[1:42..1:48): s"a$y" => *.unapplySeq
       |  unapplySeq => scala/StringContext#s.unapplySeq().
       |""".stripMargin,
  )

  synthetics(
    "a symbol literal",
    """|package n6h
       |object O { def s = 'foo }
       |""".stripMargin,
    """|[1:19..1:19):  => *.apply
       |  apply => scala/Symbol.apply().
       |""".stripMargin,
  )

  synthetics(
    "a written StringContext",
    """|package n6i
       |object O { val x = 1; def g = StringContext("a", "").s(x) }
       |""".stripMargin,
    """|[1:30..1:43): StringContext => *.apply
       |  apply => scala/StringContext.apply().
       |""".stripMargin,
  )

  synthetics(
    "a written Symbol",
    """|package n6j
       |object O { def t = Symbol("x") }
       |""".stripMargin,
    """|[1:19..1:25): Symbol => *.apply
       |  apply => scala/Symbol.apply().
       |""".stripMargin,
  )

  synthetics(
    "a tuple literal",
    """|package n6k
       |object O { def b = (1, 2) }
       |""".stripMargin,
    "",
  )

  synthetics(
    "an interpolator that is an object with an apply",
    """|package n6l
       |object O { val x = 1; implicit class Ctx(sc: StringContext) { object my { def apply(args: Any*) = 1 } }; def d = my"a $x" }
       |""".stripMargin,
    """|[1:113..1:113):  => *.apply
       |  apply => scala/StringContext.apply().
       |[1:113..1:121): my"a $x" => *.apply
       |  apply => n6l/O.Ctx#my.apply().
       |[1:113..1:121): my"a $x" => Ctx(*)
       |  Ctx => n6l/O.Ctx().
       |""".stripMargin,
  )

  synthetics(
    "an interpolator of an implicit class in a pattern",
    """|package n6m
       |object O { implicit class R(sc: StringContext) { object my { def unapplySeq(s: String): Option[Seq[String]] = None } }; def k(o: String) = o match { case my"a$y" => y; case _ => "" } }
       |""".stripMargin,
    """|[1:154..1:154):  => *.apply
       |  apply => scala/StringContext.apply().
       |[1:154..1:161): my"a$y" => *.unapplySeq
       |  unapplySeq => n6m/O.R#my.unapplySeq().
       |[1:154..1:161): my"a$y" => R(*)
       |  R => n6m/O.R().
       |""".stripMargin,
  )

  occurrences(
    "references through renamed imports",
    """|object n7a { def b = 1; class B; object O; type T = Int; case class K(i: Int); var v = 1 }
       |object n7 {
       |  import n7a.{b => c, B => D, O => Q, T => U, K => L, v => w}
       |  c
       |  new D
       |  val d: D = null
       |  Q
       |  val u: U = 1
       |  L(1)
       |  w = 2
       |  w += 1
       |}
       |""".stripMargin,
    """|[0:7..0:10): n7a <= _empty_/n7a.
       |[0:17..0:18): b <= _empty_/n7a.b().
       |[0:30..0:31): B <= _empty_/n7a.B#
       |[0:31..0:31):  <= _empty_/n7a.B#`<init>`().
       |[0:40..0:41): O <= _empty_/n7a.O.
       |[0:48..0:49): T <= _empty_/n7a.T#
       |[0:52..0:55): Int => scala/Int#
       |[0:68..0:69): K <= _empty_/n7a.K#
       |[0:69..0:69):  <= _empty_/n7a.K#`<init>`().
       |[0:70..0:71): i <= _empty_/n7a.K#`<init>`().(i)
       |[0:70..0:71): i <= _empty_/n7a.K#i.
       |[0:73..0:76): Int => scala/Int#
       |[0:83..0:84): v <= _empty_/n7a.v().
       |[1:7..1:9): n7 <= _empty_/n7.
       |[2:9..2:12): n7a => _empty_/n7a.
       |[2:14..2:15): b => _empty_/n7a.b().
       |[2:22..2:23): B => _empty_/n7a.B#
       |[2:30..2:31): O => _empty_/n7a.O.
       |[2:38..2:39): T => _empty_/n7a.T#
       |[2:46..2:47): K => _empty_/n7a.K#
       |[2:46..2:47): K => _empty_/n7a.K.
       |[2:54..2:55): v => _empty_/n7a.v().
       |[3:2..3:3): c => _empty_/n7a.b().
       |[4:6..4:7): D => _empty_/n7a.B#
       |[4:7..4:7):  => _empty_/n7a.B#`<init>`().
       |[5:6..5:7): d <= _empty_/n7.d.
       |[5:9..5:10): D => _empty_/n7a.B#
       |[6:2..6:3): Q => _empty_/n7a.O.
       |[7:6..7:7): u <= _empty_/n7.u.
       |[7:9..7:10): U => _empty_/n7a.T#
       |[8:2..8:3): L => _empty_/n7a.K.
       |[9:2..9:3): w => _empty_/n7a.`v_=`().
       |[10:2..10:3): w => _empty_/n7a.`v_=`().
       |[10:2..10:3): w => _empty_/n7a.v().
       |[10:4..10:6): += => scala/Int#`+`(+4).
       |""".stripMargin,
  )

  occurrences(
    "references through a self alias",
    """|class n8 { self =>
       |  val x = 1
       |  self.x
       |  this.x
       |  n8.this.x
       |}
       |trait n8t { this: n8 => def y = x }
       |""".stripMargin,
    """|[0:6..0:8): n8 <= _empty_/n8#
       |[0:9..0:9):  <= _empty_/n8#`<init>`().
       |[0:11..0:15): self <= local0
       |[1:6..1:7): x <= _empty_/n8#x.
       |[2:2..2:6): self => local0
       |[2:7..2:8): x => _empty_/n8#x.
       |[3:7..3:8): x => _empty_/n8#x.
       |[4:2..4:4): n8 => _empty_/n8#
       |[4:10..4:11): x => _empty_/n8#x.
       |[6:6..6:9): n8t <= _empty_/n8t#
       |[6:10..6:10):  <= _empty_/n8t#`<init>`().
       |[6:18..6:20): n8 => _empty_/n8#
       |[6:28..6:29): y <= _empty_/n8t#y().
       |[6:32..6:33): x => _empty_/n8#x.
       |""".stripMargin,
  )

  occurrences(
    "implicit conversions and numeric widening",
    """|object n9 {
       |  implicit class Rich(i: Int) { def twice = i * 2 }
       |  1.twice
       |  val one = 1
       |  one.twice
       |  implicit def i2s(i: Int): String = ""
       |  val t: String = one
       |  val big: BigInt = one
       |  val lg: Long = one
       |  val db: Double = one
       |}
       |""".stripMargin,
    """|[0:7..0:9): n9 <= _empty_/n9.
       |[1:17..1:21): Rich <= _empty_/n9.Rich#
       |[1:21..1:21):  <= _empty_/n9.Rich#`<init>`().
       |[1:22..1:23): i <= _empty_/n9.Rich#`<init>`().(i)
       |[1:22..1:23): i <= _empty_/n9.Rich#i.
       |[1:25..1:28): Int => scala/Int#
       |[1:36..1:41): twice <= _empty_/n9.Rich#twice().
       |[1:44..1:45): i => _empty_/n9.Rich#i.
       |[1:46..1:47): * => scala/Int#`*`(+3).
       |[2:4..2:9): twice => _empty_/n9.Rich#twice().
       |[3:6..3:9): one <= _empty_/n9.one.
       |[4:2..4:5): one => _empty_/n9.one.
       |[4:6..4:11): twice => _empty_/n9.Rich#twice().
       |[5:15..5:18): i2s <= _empty_/n9.i2s().
       |[5:19..5:20): i <= _empty_/n9.i2s().(i)
       |[5:22..5:25): Int => scala/Int#
       |[5:28..5:34): String => scala/Predef.String#
       |[6:6..6:7): t <= _empty_/n9.t.
       |[6:9..6:15): String => scala/Predef.String#
       |[6:18..6:21): one => _empty_/n9.one.
       |[7:6..7:9): big <= _empty_/n9.big.
       |[7:11..7:17): BigInt => scala/package.BigInt#
       |[7:20..7:23): one => _empty_/n9.one.
       |[8:6..8:8): lg <= _empty_/n9.lg.
       |[8:10..8:14): Long => scala/Long#
       |[8:17..8:20): one => _empty_/n9.one.
       |[9:6..9:8): db <= _empty_/n9.db.
       |[9:10..9:16): Double => scala/Double#
       |[9:19..9:22): one => _empty_/n9.one.
       |""".stripMargin,
  )

  occurrences(
    "super calls",
    """|class n10a { def m = 1 }
       |trait n10t extends n10a { override def m = 2 }
       |class n10 extends n10a with n10t { override def m = super.m + super[n10t].m }
       |""".stripMargin,
    """|[0:6..0:10): n10a <= _empty_/n10a#
       |[0:11..0:11):  <= _empty_/n10a#`<init>`().
       |[0:17..0:18): m <= _empty_/n10a#m().
       |[1:6..1:10): n10t <= _empty_/n10t#
       |[1:11..1:11):  <= _empty_/n10t#`<init>`().
       |[1:19..1:23): n10a => _empty_/n10a#
       |[1:39..1:40): m <= _empty_/n10t#m().
       |[2:6..2:9): n10 <= _empty_/n10#
       |[2:10..2:10):  <= _empty_/n10#`<init>`().
       |[2:18..2:22): n10a => _empty_/n10a#
       |[2:22..2:22):  => _empty_/n10a#`<init>`().
       |[2:28..2:32): n10t => _empty_/n10t#
       |[2:48..2:49): m <= _empty_/n10#m().
       |[2:52..2:52):  => _empty_/n10#
       |[2:57..2:57):  => _empty_/n10t#
       |[2:58..2:59): m => _empty_/n10t#m().
       |[2:60..2:61): + => scala/Int#`+`(+4).
       |[2:62..2:62):  => _empty_/n10#
       |[2:68..2:72): n10t => _empty_/n10t#
       |[2:74..2:75): m => _empty_/n10t#m().
       |""".stripMargin,
  )

  occurrences(
    "named and default arguments",
    """|object n11 {
       |  def f(a: Int = 1, b: Int = 2) = a
       |  f(b = 3)
       |  f()
       |  case class K(a: Int = 1, b: Int = 2)
       |  K(b = 1).copy(a = 2)
       |  new K(b = 3)
       |}
       |""".stripMargin,
    """|[0:7..0:10): n11 <= _empty_/n11.
       |[1:6..1:7): f <= _empty_/n11.f().
       |[1:8..1:9): a <= _empty_/n11.f().(a)
       |[1:11..1:14): Int => scala/Int#
       |[1:20..1:21): b <= _empty_/n11.f().(b)
       |[1:23..1:26): Int => scala/Int#
       |[1:34..1:35): a => _empty_/n11.f().(a)
       |[2:2..2:3): f => _empty_/n11.f().
       |[2:4..2:5): b => _empty_/n11.f().(b)
       |[3:2..3:3): f => _empty_/n11.f().
       |[4:13..4:14): K <= _empty_/n11.K#
       |[4:14..4:14):  <= _empty_/n11.K#`<init>`().
       |[4:15..4:16): a <= _empty_/n11.K#`<init>`().(a)
       |[4:15..4:16): a <= _empty_/n11.K#a.
       |[4:18..4:21): Int => scala/Int#
       |[4:27..4:28): b <= _empty_/n11.K#`<init>`().(b)
       |[4:27..4:28): b <= _empty_/n11.K#b.
       |[4:30..4:33): Int => scala/Int#
       |[5:2..5:3): K => _empty_/n11.K.
       |[5:4..5:5): b => _empty_/n11.K.apply().(b)
       |[5:11..5:15): copy => _empty_/n11.K#copy().
       |[5:16..5:17): a => _empty_/n11.K#copy().(a)
       |[6:6..6:7): K => _empty_/n11.K#
       |[6:7..6:7):  => _empty_/n11.K#`<init>`().
       |[6:8..6:9): b => _empty_/n11.K#`<init>`().(b)
       |""".stripMargin,
  )

  occurrences(
    "macro calls",
    """|object n15 {
       |  val n = sourcecode.Name.generate
       |  val l = sourcecode.Line.generate
       |}
       |""".stripMargin,
    """|[0:7..0:10): n15 <= _empty_/n15.
       |[1:6..1:7): n <= _empty_/n15.n.
       |[1:10..1:20): sourcecode => sourcecode/
       |[1:21..1:25): Name => sourcecode/Name.
       |[1:26..1:34): generate => sourcecode/NameMacros#generate().
       |[2:6..2:7): l <= _empty_/n15.l.
       |[2:10..2:20): sourcecode => sourcecode/
       |[2:21..2:25): Line => sourcecode/Line.
       |[2:26..2:34): generate => sourcecode/LineMacros#generate().
       |""".stripMargin,
  )

  occurrences(
    "assignments to explicit setters through renamed imports",
    """|object n14a { private var u = 0; def v = u; def v_=(i: Int): Unit = u = i }
       |object n14 {
       |  import n14a.{v => w}
       |  w = 2
       |  w += 1
       |}
       |""".stripMargin,
    """|[0:7..0:11): n14a <= _empty_/n14a.
       |[0:26..0:27): u <= _empty_/n14a.u().
       |[0:37..0:38): v <= _empty_/n14a.v().
       |[0:41..0:42): u => _empty_/n14a.u().
       |[0:48..0:51): v_= <= _empty_/n14a.`v_=`().
       |[0:52..0:53): i <= _empty_/n14a.`v_=`().(i)
       |[0:55..0:58): Int => scala/Int#
       |[0:61..0:65): Unit => scala/Unit#
       |[0:68..0:69): u => _empty_/n14a.`u_=`().
       |[0:72..0:73): i => _empty_/n14a.`v_=`().(i)
       |[1:7..1:10): n14 <= _empty_/n14.
       |[2:9..2:13): n14a => _empty_/n14a.
       |[2:15..2:16): v => _empty_/n14a.v().
       |[3:2..3:3): w => _empty_/n14a.`v_=`().
       |[4:2..4:3): w => _empty_/n14a.`v_=`().
       |[4:2..4:3): w => _empty_/n14a.v().
       |[4:4..4:6): += => scala/Int#`+`(+4).
       |""".stripMargin,
  )

  occurrences(
    "empty lists through a qualified or an explicit apply",
    """|object n16 {
       |  List.apply()
       |  scala.List()
       |  scala.collection.immutable.List[Int]()
       |}
       |""".stripMargin,
    """|[0:7..0:10): n16 <= _empty_/n16.
       |[1:2..1:6): List => <List.>
       |[1:7..1:12): apply => <List.apply().>
       |[2:2..2:7): scala => scala/
       |[2:8..2:12): List => <List.>
       |[3:2..3:7): scala => scala/
       |[3:8..3:18): collection => scala/collection/
       |[3:19..3:28): immutable => scala/collection/immutable/
       |[3:29..3:33): List => scala/collection/immutable/List.
       |[3:34..3:37): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "empty lists through a qualified name",
    """|object n17 {
       |  val a = scala.collection.immutable.Nil
       |  import scala.collection.immutable
       |  val b = immutable.Nil
       |}
       |""".stripMargin,
    """|[0:7..0:10): n17 <= _empty_/n17.
       |[1:6..1:7): a <= _empty_/n17.a.
       |[1:10..1:15): scala => scala/
       |[1:16..1:26): collection => scala/collection/
       |[1:27..1:36): immutable => scala/collection/immutable/
       |[1:37..1:40): Nil => scala/collection/immutable/Nil.
       |[2:9..2:14): scala => scala/
       |[2:15..2:25): collection => scala/collection/
       |[2:26..2:35): immutable => scala/collection/immutable/
       |[3:6..3:7): b <= _empty_/n17.b.
       |[3:10..3:19): immutable => scala/collection/immutable/
       |[3:20..3:23): Nil => scala/collection/immutable/Nil.
       |""".stripMargin,
  )

  occurrences(
    "empty lists through an import, a pattern and a qualified `List`",
    """|import scala.collection.immutable
       |object n18 {
       |  def f(xs: List[Int]) = xs match {
       |    case immutable.Nil => 0
       |    case _ => 1
       |  }
       |  val a = scala.List()
       |  val b = immutable.List[Int]()
       |  import scala.collection.immutable.Nil
       |  val c = Nil
       |}
       |""".stripMargin,
    """|[0:7..0:12): scala => scala/
       |[0:13..0:23): collection => scala/collection/
       |[0:24..0:33): immutable => scala/collection/immutable/
       |[1:7..1:10): n18 <= _empty_/n18.
       |[2:6..2:7): f <= _empty_/n18.f().
       |[2:8..2:10): xs <= _empty_/n18.f().(xs)
       |[2:12..2:16): List => scala/package.List#
       |[2:17..2:20): Int => scala/Int#
       |[2:25..2:27): xs => _empty_/n18.f().(xs)
       |[3:9..3:18): immutable => scala/collection/immutable/
       |[3:19..3:22): Nil => scala/collection/immutable/Nil.
       |[6:6..6:7): a <= _empty_/n18.a.
       |[6:10..6:15): scala => scala/
       |[6:16..6:20): List => <List.>
       |[7:6..7:7): b <= _empty_/n18.b.
       |[7:10..7:19): immutable => scala/collection/immutable/
       |[7:20..7:24): List => scala/collection/immutable/List.
       |[7:25..7:28): Int => scala/Int#
       |[8:9..8:14): scala => scala/
       |[8:15..8:25): collection => scala/collection/
       |[8:26..8:35): immutable => scala/collection/immutable/
       |[8:36..8:39): Nil => scala/collection/immutable/Nil.
       |[9:6..9:7): c <= _empty_/n18.c.
       |[9:10..9:13): Nil => scala/collection/immutable/Nil.
       |""".stripMargin,
  )

  occurrences(
    "constant references and folded expressions",
    """|object n19 {
       |  final val K = 1
       |  final val S = "a"
       |  final val T = true
       |  val a = K
       |  val b = K + 1
       |  val c = -K
       |  val d = n19.K
       |  val e = K.toLong
       |  val f: Long = K
       |  val g = S + K
       |  val h = !T
       |  val i = (K: Int)
       |  val j: S.type = S
       |  val k = Int.MaxValue
       |  val l = Integer.MAX_VALUE
       |  val m = java.lang.Math.PI
       |  import n19.{K => J}
       |  val n = J * 2
       |}
       |""".stripMargin,
    """|[0:7..0:10): n19 <= _empty_/n19.
       |[1:12..1:13): K <= _empty_/n19.K.
       |[2:12..2:13): S <= _empty_/n19.S.
       |[3:12..3:13): T <= _empty_/n19.T.
       |[4:6..4:7): a <= _empty_/n19.a.
       |[4:10..4:11): K => _empty_/n19.K.
       |[5:6..5:7): b <= _empty_/n19.b.
       |[5:10..5:11): K => _empty_/n19.K.
       |[5:12..5:13): + => scala/Int#`+`(+4).
       |[6:6..6:7): c <= _empty_/n19.c.
       |[6:10..6:11): - => scala/Int#`unary_-`().
       |[6:11..6:12): K => _empty_/n19.K.
       |[7:6..7:7): d <= _empty_/n19.d.
       |[7:10..7:13): n19 => _empty_/n19.
       |[7:14..7:15): K => _empty_/n19.K.
       |[8:6..8:7): e <= _empty_/n19.e.
       |[8:10..8:11): K => _empty_/n19.K.
       |[8:12..8:18): toLong => scala/Int#toLong().
       |[9:6..9:7): f <= _empty_/n19.f.
       |[9:9..9:13): Long => scala/Long#
       |[9:16..9:17): K => _empty_/n19.K.
       |[10:6..10:7): g <= _empty_/n19.g.
       |[10:10..10:11): S => _empty_/n19.S.
       |[10:12..10:13): + => java/lang/String#`+`().
       |[10:14..10:15): K => _empty_/n19.K.
       |[11:6..11:7): h <= _empty_/n19.h.
       |[11:10..11:11): ! => scala/Boolean#`unary_!`().
       |[11:11..11:12): T => _empty_/n19.T.
       |[12:6..12:7): i <= _empty_/n19.i.
       |[12:11..12:12): K => _empty_/n19.K.
       |[12:14..12:17): Int => scala/Int#
       |[13:6..13:7): j <= _empty_/n19.j.
       |[13:9..13:10): S => _empty_/n19.S.
       |[13:18..13:19): S => _empty_/n19.S.
       |[14:6..14:7): k <= _empty_/n19.k.
       |[14:10..14:13): Int => scala/Int.
       |[14:14..14:22): MaxValue => scala/Int.MaxValue.
       |[15:6..15:7): l <= _empty_/n19.l.
       |[15:10..15:17): Integer => java/lang/Integer#
       |[15:18..15:27): MAX_VALUE => java/lang/Integer#MAX_VALUE.
       |[16:6..16:7): m <= _empty_/n19.m.
       |[16:10..16:14): java => java/
       |[16:15..16:19): lang => java/lang/
       |[16:20..16:24): Math => java/lang/Math#
       |[16:25..16:27): PI => java/lang/Math#PI.
       |[17:9..17:12): n19 => _empty_/n19.
       |[17:14..17:15): K => _empty_/n19.K.
       |[18:6..18:7): n <= _empty_/n19.n.
       |[18:10..18:11): J => _empty_/n19.K.
       |[18:12..18:13): * => scala/Int#`*`(+3).
       |""".stripMargin,
  )

  occurrences(
    "constants in patterns",
    """|object n20 {
       |  final val K = 1
       |  object O { final val K = 2 }
       |  def f(x: Int) = x match { case K => 0; case O.K => 1; case _ => 2 }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n20 <= _empty_/n20.
       |[1:12..1:13): K <= _empty_/n20.K.
       |[2:9..2:10): O <= _empty_/n20.O.
       |[2:23..2:24): K <= _empty_/n20.O.K.
       |[3:6..3:7): f <= _empty_/n20.f().
       |[3:8..3:9): x <= _empty_/n20.f().(x)
       |[3:11..3:14): Int => scala/Int#
       |[3:18..3:19): x => _empty_/n20.f().(x)
       |[3:33..3:34): K => _empty_/n20.K.
       |[3:46..3:47): O => _empty_/n20.O.
       |[3:48..3:49): K => _empty_/n20.O.K.
       |""".stripMargin,
  )

  occurrences(
    "right-associative operators on constants",
    """|object n21 {
       |  final val K = 1
       |  final val S = "a"
       |  val x = 1
       |  class R { def +:(i: Int) = this; def ::(i: => Int) = this }
       |  val r = new R
       |  val a = K :: Nil
       |  val b = (K + 1) :: Nil
       |  val c = 1 :: Nil
       |  val d = x :: Nil
       |  val e = S +: Seq()
       |  val f = Int.MaxValue :: Nil
       |  val g = K +: r
       |  val h = K :: r
       |  val i = x :: r
       |  val j = (K: Int) :: Nil
       |  val k = -K :: Nil
       |  val l = n21.K :: Nil
       |  val m = K :: K :: Nil
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n21 <= _empty_/n21.
             |[1:12..1:13): K <= _empty_/n21.K.
             |[2:12..2:13): S <= _empty_/n21.S.
             |[3:6..3:7): x <= _empty_/n21.x.
             |[4:8..4:9): R <= _empty_/n21.R#
             |[4:10..4:10):  <= _empty_/n21.R#`<init>`().
             |[4:16..4:18): +: <= _empty_/n21.R#`+:`().
             |[4:19..4:20): i <= _empty_/n21.R#`+:`().(i)
             |[4:22..4:25): Int => scala/Int#
             |[4:39..4:41): :: <= _empty_/n21.R#`::`().
             |[4:42..4:43): i <= _empty_/n21.R#`::`().(i)
             |[4:48..4:51): Int => scala/Int#
             |[5:6..5:7): r <= _empty_/n21.r.
             |[5:14..5:15): R => _empty_/n21.R#
             |[5:15..5:15):  => _empty_/n21.R#`<init>`().
             |[6:6..6:7): a <= _empty_/n21.a.
             |[6:10..6:11): K => _empty_/n21.K.
             |[6:12..6:14): :: => scala/collection/immutable/List#`::`().
             |[6:15..6:18): Nil => scala/collection/immutable/Nil.
             |[7:6..7:7): b <= _empty_/n21.b.
             |[7:11..7:12): K => _empty_/n21.K.
             |[7:13..7:14): + => scala/Int#`+`(+4).
             |[7:18..7:20): :: => scala/collection/immutable/List#`::`().
             |[7:21..7:24): Nil => scala/collection/immutable/Nil.
             |[8:6..8:7): c <= _empty_/n21.c.
             |[8:12..8:14): :: => scala/collection/immutable/List#`::`().
             |[8:15..8:18): Nil => scala/collection/immutable/Nil.
             |[9:6..9:7): d <= _empty_/n21.d.
             |[9:10..9:11): x => _empty_/n21.x.
             |[9:12..9:14): :: => scala/collection/immutable/List#`::`().
             |[9:15..9:18): Nil => scala/collection/immutable/Nil.
             |[10:6..10:7): e <= _empty_/n21.e.
             |[10:10..10:11): S => _empty_/n21.S.
             |[10:12..10:14): +: => scala/collection/SeqLike#`+:`().
             |[10:15..10:18): Seq => scala/collection/Seq.
             |[11:6..11:7): f <= _empty_/n21.f.
             |[11:10..11:13): Int => scala/Int.
             |[11:14..11:22): MaxValue => scala/Int.MaxValue.
             |[11:23..11:25): :: => scala/collection/immutable/List#`::`().
             |[11:26..11:29): Nil => scala/collection/immutable/Nil.
             |[12:6..12:7): g <= _empty_/n21.g.
             |[12:10..12:11): K => _empty_/n21.K.
             |[12:12..12:14): +: => _empty_/n21.R#`+:`().
             |[12:15..12:16): r => _empty_/n21.r.
             |[13:6..13:7): h <= _empty_/n21.h.
             |[13:10..13:11): K => _empty_/n21.K.
             |[13:12..13:14): :: => _empty_/n21.R#`::`().
             |[13:15..13:16): r => _empty_/n21.r.
             |[14:6..14:7): i <= _empty_/n21.i.
             |[14:10..14:11): x => _empty_/n21.x.
             |[14:12..14:14): :: => _empty_/n21.R#`::`().
             |[14:15..14:16): r => _empty_/n21.r.
             |[15:6..15:7): j <= _empty_/n21.j.
             |[15:11..15:12): K => _empty_/n21.K.
             |[15:14..15:17): Int => scala/Int#
             |[15:19..15:21): :: => scala/collection/immutable/List#`::`().
             |[15:22..15:25): Nil => scala/collection/immutable/Nil.
             |[16:6..16:7): k <= _empty_/n21.k.
             |[16:10..16:11): - => scala/Int#`unary_-`().
             |[16:11..16:12): K => _empty_/n21.K.
             |[16:13..16:15): :: => scala/collection/immutable/List#`::`().
             |[16:16..16:19): Nil => scala/collection/immutable/Nil.
             |[17:6..17:7): l <= _empty_/n21.l.
             |[17:10..17:13): n21 => _empty_/n21.
             |[17:14..17:15): K => _empty_/n21.K.
             |[17:16..17:18): :: => scala/collection/immutable/List#`::`().
             |[17:19..17:22): Nil => scala/collection/immutable/Nil.
             |[18:6..18:7): m <= _empty_/n21.m.
             |[18:10..18:11): K => _empty_/n21.K.
             |[18:12..18:14): :: => scala/collection/immutable/List#`::`().
             |[18:15..18:16): K => _empty_/n21.K.
             |[18:17..18:19): :: => scala/collection/immutable/List#`::`().
             |[18:20..18:23): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n21 <= _empty_/n21.
         |[1:12..1:13): K <= _empty_/n21.K.
         |[2:12..2:13): S <= _empty_/n21.S.
         |[3:6..3:7): x <= _empty_/n21.x.
         |[4:8..4:9): R <= _empty_/n21.R#
         |[4:10..4:10):  <= _empty_/n21.R#`<init>`().
         |[4:16..4:18): +: <= _empty_/n21.R#`+:`().
         |[4:19..4:20): i <= _empty_/n21.R#`+:`().(i)
         |[4:22..4:25): Int => scala/Int#
         |[4:39..4:41): :: <= _empty_/n21.R#`::`().
         |[4:42..4:43): i <= _empty_/n21.R#`::`().(i)
         |[4:48..4:51): Int => scala/Int#
         |[5:6..5:7): r <= _empty_/n21.r.
         |[5:14..5:15): R => _empty_/n21.R#
         |[5:15..5:15):  => _empty_/n21.R#`<init>`().
         |[6:6..6:7): a <= _empty_/n21.a.
         |[6:10..6:11): K => _empty_/n21.K.
         |[6:12..6:14): :: => scala/collection/immutable/List#`::`().
         |[6:15..6:18): Nil => scala/package.Nil.
         |[7:6..7:7): b <= _empty_/n21.b.
         |[7:11..7:12): K => _empty_/n21.K.
         |[7:13..7:14): + => scala/Int#`+`(+4).
         |[7:18..7:20): :: => scala/collection/immutable/List#`::`().
         |[7:21..7:24): Nil => scala/package.Nil.
         |[8:6..8:7): c <= _empty_/n21.c.
         |[8:12..8:14): :: => scala/collection/immutable/List#`::`().
         |[8:15..8:18): Nil => scala/package.Nil.
         |[9:6..9:7): d <= _empty_/n21.d.
         |[9:10..9:11): x => _empty_/n21.x.
         |[9:12..9:14): :: => scala/collection/immutable/List#`::`().
         |[9:15..9:18): Nil => scala/package.Nil.
         |[10:6..10:7): e <= _empty_/n21.e.
         |[10:10..10:11): S => _empty_/n21.S.
         |[10:12..10:14): +: => scala/collection/SeqOps#`+:`().
         |[10:15..10:18): Seq => scala/package.Seq.
         |[11:6..11:7): f <= _empty_/n21.f.
         |[11:10..11:13): Int => scala/Int.
         |[11:14..11:22): MaxValue => scala/Int.MaxValue.
         |[11:23..11:25): :: => scala/collection/immutable/List#`::`().
         |[11:26..11:29): Nil => scala/package.Nil.
         |[12:6..12:7): g <= _empty_/n21.g.
         |[12:10..12:11): K => _empty_/n21.K.
         |[12:12..12:14): +: => _empty_/n21.R#`+:`().
         |[12:15..12:16): r => _empty_/n21.r.
         |[13:6..13:7): h <= _empty_/n21.h.
         |[13:10..13:11): K => _empty_/n21.K.
         |[13:12..13:14): :: => _empty_/n21.R#`::`().
         |[13:15..13:16): r => _empty_/n21.r.
         |[14:6..14:7): i <= _empty_/n21.i.
         |[14:10..14:11): x => _empty_/n21.x.
         |[14:12..14:14): :: => _empty_/n21.R#`::`().
         |[14:15..14:16): r => _empty_/n21.r.
         |[15:6..15:7): j <= _empty_/n21.j.
         |[15:11..15:12): K => _empty_/n21.K.
         |[15:14..15:17): Int => scala/Int#
         |[15:19..15:21): :: => scala/collection/immutable/List#`::`().
         |[15:22..15:25): Nil => scala/package.Nil.
         |[16:6..16:7): k <= _empty_/n21.k.
         |[16:10..16:11): - => scala/Int#`unary_-`().
         |[16:11..16:12): K => _empty_/n21.K.
         |[16:13..16:15): :: => scala/collection/immutable/List#`::`().
         |[16:16..16:19): Nil => scala/package.Nil.
         |[17:6..17:7): l <= _empty_/n21.l.
         |[17:10..17:13): n21 => _empty_/n21.
         |[17:14..17:15): K => _empty_/n21.K.
         |[17:16..17:18): :: => scala/collection/immutable/List#`::`().
         |[17:19..17:22): Nil => scala/package.Nil.
         |[18:6..18:7): m <= _empty_/n21.m.
         |[18:10..18:11): K => _empty_/n21.K.
         |[18:12..18:14): :: => scala/collection/immutable/List#`::`().
         |[18:15..18:16): K => _empty_/n21.K.
         |[18:17..18:19): :: => scala/collection/immutable/List#`::`().
         |[18:20..18:23): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  if (ScalaVersion.is213) occurrences(
    "lazy list conses on constants",
    """|object n22 {
       |  final val K = 1
       |  val x = 1
       |  val a = K #:: LazyList.empty
       |  val b = x #:: LazyList.empty
       |}
       |""".stripMargin,
    """|[0:7..0:10): n22 <= _empty_/n22.
       |[1:12..1:13): K <= _empty_/n22.K.
       |[2:6..2:7): x <= _empty_/n22.x.
       |[3:6..3:7): a <= _empty_/n22.a.
       |[3:10..3:11): K => _empty_/n22.K.
       |[3:12..3:15): #:: => scala/collection/immutable/LazyList.Deferrer#`#::`().
       |[3:16..3:24): LazyList => scala/package.LazyList.
       |[3:25..3:30): empty => scala/collection/immutable/LazyList.empty().
       |[4:6..4:7): b <= _empty_/n22.b.
       |[4:10..4:11): x => _empty_/n22.x.
       |[4:12..4:15): #:: => scala/collection/immutable/LazyList.Deferrer#`#::`().
       |[4:16..4:24): LazyList => scala/package.LazyList.
       |[4:25..4:30): empty => scala/collection/immutable/LazyList.empty().
       |""".stripMargin,
  )

  occurrences(
    "references to `List`, `Seq` and `Nil` through the scala package",
    """|object n23 {
       |  val a = List(1)
       |  val b = Seq(1)
       |  val c = Nil
       |  val d = scala.List(1)
       |  val e = scala.Seq(1)
       |  val f = scala.Nil
       |  val g = List.empty[Int]
       |  val h = Vector(1)
       |  val i: List[Int] = Nil
       |  val j = List
       |  val k = Seq
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n23 <= _empty_/n23.
             |[1:6..1:7): a <= _empty_/n23.a.
             |[1:10..1:14): List => scala/collection/immutable/List.
             |[2:6..2:7): b <= _empty_/n23.b.
             |[2:10..2:13): Seq => scala/collection/Seq.
             |[3:6..3:7): c <= _empty_/n23.c.
             |[3:10..3:13): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): d <= _empty_/n23.d.
             |[4:10..4:15): scala => scala/
             |[4:16..4:20): List => scala/collection/immutable/List.
             |[5:6..5:7): e <= _empty_/n23.e.
             |[5:10..5:15): scala => scala/
             |[5:16..5:19): Seq => scala/collection/Seq.
             |[6:6..6:7): f <= _empty_/n23.f.
             |[6:10..6:15): scala => scala/
             |[6:16..6:19): Nil => scala/collection/immutable/Nil.
             |[7:6..7:7): g <= _empty_/n23.g.
             |[7:10..7:14): List => scala/collection/immutable/List.
             |[7:15..7:20): empty => scala/collection/immutable/List.empty().
             |[7:21..7:24): Int => scala/Int#
             |[8:6..8:7): h <= _empty_/n23.h.
             |[8:10..8:16): Vector => scala/package.Vector.
             |[9:6..9:7): i <= _empty_/n23.i.
             |[9:9..9:13): List => scala/package.List#
             |[9:14..9:17): Int => scala/Int#
             |[9:21..9:24): Nil => scala/collection/immutable/Nil.
             |[10:6..10:7): j <= _empty_/n23.j.
             |[10:10..10:14): List => scala/collection/immutable/List.
             |[11:6..11:7): k <= _empty_/n23.k.
             |[11:10..11:13): Seq => scala/collection/Seq.
             |""".stripMargin
      },
      """|[0:7..0:10): n23 <= _empty_/n23.
         |[1:6..1:7): a <= _empty_/n23.a.
         |[1:10..1:14): List => scala/package.List.
         |[2:6..2:7): b <= _empty_/n23.b.
         |[2:10..2:13): Seq => scala/package.Seq.
         |[3:6..3:7): c <= _empty_/n23.c.
         |[3:10..3:13): Nil => scala/package.Nil.
         |[4:6..4:7): d <= _empty_/n23.d.
         |[4:10..4:15): scala => scala/
         |[4:16..4:20): List => scala/package.List.
         |[5:6..5:7): e <= _empty_/n23.e.
         |[5:10..5:15): scala => scala/
         |[5:16..5:19): Seq => scala/package.Seq.
         |[6:6..6:7): f <= _empty_/n23.f.
         |[6:10..6:15): scala => scala/
         |[6:16..6:19): Nil => scala/package.Nil.
         |[7:6..7:7): g <= _empty_/n23.g.
         |[7:10..7:14): List => scala/package.List.
         |[7:15..7:20): empty => scala/collection/immutable/List.empty().
         |[7:21..7:24): Int => scala/Int#
         |[8:6..8:7): h <= _empty_/n23.h.
         |[8:10..8:16): Vector => scala/package.Vector.
         |[9:6..9:7): i <= _empty_/n23.i.
         |[9:9..9:13): List => scala/package.List#
         |[9:14..9:17): Int => scala/Int#
         |[9:21..9:24): Nil => scala/package.Nil.
         |[10:6..10:7): j <= _empty_/n23.j.
         |[10:10..10:14): List => scala/package.List.
         |[11:6..11:7): k <= _empty_/n23.k.
         |[11:10..11:13): Seq => scala/package.Seq.
         |""".stripMargin,
    ),
  )

  occurrences(
    "empty collections",
    """|object n24 {
       |  val a = Seq()
       |  val b = Array[Int]()
       |  val c = Vector()
       |  val d = Set()
       |  val e = Map()
       |  val f = Option.empty[Int]
       |  val g = List[Int]()
       |  val h = scala.collection.immutable.List.apply[Int]()
       |  def m(xs: List[Int]) = xs match { case List() => 0; case _ => 1 }
       |  def v(xs: Int*) = xs
       |  v(List(): _*)
       |  val i = List(List())
       |  val j = (List(), List())
       |  val k = List() ++ List()
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n24 <= _empty_/n24.
             |[1:6..1:7): a <= _empty_/n24.a.
             |[1:10..1:13): Seq => scala/collection/Seq.
             |[2:6..2:7): b <= _empty_/n24.b.
             |[2:10..2:15): Array => scala/Array.
             |[2:16..2:19): Int => scala/Int#
             |[3:6..3:7): c <= _empty_/n24.c.
             |[3:10..3:16): Vector => scala/package.Vector.
             |[4:6..4:7): d <= _empty_/n24.d.
             |[4:10..4:13): Set => scala/Predef.Set.
             |[5:6..5:7): e <= _empty_/n24.e.
             |[5:10..5:13): Map => scala/Predef.Map.
             |[6:6..6:7): f <= _empty_/n24.f.
             |[6:10..6:16): Option => scala/Option.
             |[6:17..6:22): empty => scala/Option.empty().
             |[6:23..6:26): Int => scala/Int#
             |[7:6..7:7): g <= _empty_/n24.g.
             |[7:10..7:14): List => scala/collection/immutable/List.
             |[7:15..7:18): Int => scala/Int#
             |[8:6..8:7): h <= _empty_/n24.h.
             |[8:10..8:15): scala => scala/
             |[8:16..8:26): collection => scala/collection/
             |[8:27..8:36): immutable => scala/collection/immutable/
             |[8:37..8:41): List => scala/collection/immutable/List.
             |[8:42..8:47): apply => scala/collection/immutable/List.apply().
             |[8:48..8:51): Int => scala/Int#
             |[9:6..9:7): m <= _empty_/n24.m().
             |[9:8..9:10): xs <= _empty_/n24.m().(xs)
             |[9:12..9:16): List => scala/package.List#
             |[9:17..9:20): Int => scala/Int#
             |[9:25..9:27): xs => _empty_/n24.m().(xs)
             |[9:41..9:45): List => scala/collection/immutable/List.
             |[10:6..10:7): v <= _empty_/n24.v().
             |[10:8..10:10): xs <= _empty_/n24.v().(xs)
             |[10:12..10:15): Int => scala/Int#
             |[10:20..10:22): xs => _empty_/n24.v().(xs)
             |[11:2..11:3): v => _empty_/n24.v().
             |[11:4..11:8): List => scala/collection/immutable/List.
             |[12:6..12:7): i <= _empty_/n24.i.
             |[12:10..12:14): List => scala/collection/immutable/List.
             |[12:15..12:19): List => scala/collection/immutable/List.
             |[13:6..13:7): j <= _empty_/n24.j.
             |[13:11..13:15): List => scala/collection/immutable/List.
             |[13:19..13:23): List => scala/collection/immutable/List.
             |[14:6..14:7): k <= _empty_/n24.k.
             |[14:10..14:14): List => scala/collection/immutable/List.
             |[14:17..14:19): ++ => scala/collection/immutable/List#`++`().
             |[14:20..14:24): List => scala/collection/immutable/List.
             |""".stripMargin
      },
      """|[0:7..0:10): n24 <= _empty_/n24.
         |[1:6..1:7): a <= _empty_/n24.a.
         |[1:10..1:13): Seq => scala/package.Seq.
         |[2:6..2:7): b <= _empty_/n24.b.
         |[2:10..2:15): Array => scala/Array.
         |[2:16..2:19): Int => scala/Int#
         |[3:6..3:7): c <= _empty_/n24.c.
         |[3:10..3:16): Vector => scala/package.Vector.
         |[4:6..4:7): d <= _empty_/n24.d.
         |[4:10..4:13): Set => scala/Predef.Set.
         |[5:6..5:7): e <= _empty_/n24.e.
         |[5:10..5:13): Map => scala/Predef.Map.
         |[6:6..6:7): f <= _empty_/n24.f.
         |[6:10..6:16): Option => scala/Option.
         |[6:17..6:22): empty => scala/Option.empty().
         |[6:23..6:26): Int => scala/Int#
         |[7:6..7:7): g <= _empty_/n24.g.
         |[7:10..7:14): List => scala/package.List.
         |[7:15..7:18): Int => scala/Int#
         |[8:6..8:7): h <= _empty_/n24.h.
         |[8:10..8:15): scala => scala/
         |[8:16..8:26): collection => scala/collection/
         |[8:27..8:36): immutable => scala/collection/immutable/
         |[8:37..8:41): List => scala/collection/immutable/List.
         |[8:42..8:47): apply => scala/collection/IterableFactory#apply().
         |[8:48..8:51): Int => scala/Int#
         |[9:6..9:7): m <= _empty_/n24.m().
         |[9:8..9:10): xs <= _empty_/n24.m().(xs)
         |[9:12..9:16): List => scala/package.List#
         |[9:17..9:20): Int => scala/Int#
         |[9:25..9:27): xs => _empty_/n24.m().(xs)
         |[9:41..9:45): List => scala/package.List.
         |[10:6..10:7): v <= _empty_/n24.v().
         |[10:8..10:10): xs <= _empty_/n24.v().(xs)
         |[10:12..10:15): Int => scala/Int#
         |[10:20..10:22): xs => _empty_/n24.v().(xs)
         |[11:2..11:3): v => _empty_/n24.v().
         |[11:4..11:8): List => scala/package.List.
         |[12:6..12:7): i <= _empty_/n24.i.
         |[12:10..12:14): List => scala/package.List.
         |[12:15..12:19): List => scala/package.List.
         |[13:6..13:7): j <= _empty_/n24.j.
         |[13:11..13:15): List => scala/package.List.
         |[13:19..13:23): List => scala/package.List.
         |[14:6..14:7): k <= _empty_/n24.k.
         |[14:10..14:14): List => scala/package.List.
         |[14:17..14:19): ++ => scala/collection/IterableOps#`++`().
         |[14:20..14:24): List => scala/package.List.
         |""".stripMargin,
    ),
  )

  private val n96 =
    """|object n96 {
       |  import scala.{List => L}
       |  List(1)
       |  List()
       |  List[Int](1)
       |  List[Int]()
       |  List.apply(1)
       |  List.apply()
       |  List.apply[Int](1)
       |  List.apply[Int]()
       |  L(1)
       |  L()
       |}
       |""".stripMargin

  occurrences(
    "empty lists as statements",
    n96,
    """|[0:7..0:10): n96 <= _empty_/n96.
       |[1:9..1:14): scala => scala/
       |[1:16..1:20): List => scala/package.List#
       |[1:16..1:20): List => scala/package.List.
       |[2:2..2:6): List => <List.>
       |[3:2..3:6): List => <List.>
       |[4:2..4:6): List => <List.>
       |[4:7..4:10): Int => scala/Int#
       |[5:2..5:6): List => <List.>
       |[5:7..5:10): Int => scala/Int#
       |[6:2..6:6): List => <List.>
       |[6:7..6:12): apply => <List.apply().>
       |[7:2..7:6): List => <List.>
       |[7:7..7:12): apply => <List.apply().>
       |[8:2..8:6): List => <List.>
       |[8:7..8:12): apply => <List.apply().>
       |[8:13..8:16): Int => scala/Int#
       |[9:2..9:6): List => <List.>
       |[9:7..9:12): apply => <List.apply().>
       |[9:13..9:16): Int => scala/Int#
       |[10:2..10:3): L => <List.>
       |[11:2..11:3): L => <List.>
       |""".stripMargin,
  )

  synthetics(
    "empty lists as statements",
    n96,
    """|[2:2..2:6): List => *.apply[Int]
       |  apply => <List.apply().>
       |  Int => scala/Int#
       |[3:2..3:6): List => *.apply[Nothing]
       |  apply => <List.apply().>
       |  Nothing => scala/Nothing#
       |[4:2..4:6): List => *.apply
       |  apply => <List.apply().>
       |[5:2..5:6): List => *.apply
       |  apply => <List.apply().>
       |[6:2..6:12): List.apply => *[Int]
       |  Int => scala/Int#
       |[7:2..7:12): List.apply => *[Nothing]
       |  Nothing => scala/Nothing#
       |[10:2..10:3): L => *.apply[Int]
       |  apply => <List.apply().>
       |  Int => scala/Int#
       |[11:2..11:3): L => *.apply[Nothing]
       |  apply => <List.apply().>
       |  Nothing => scala/Nothing#
       |""".stripMargin,
  )

  interactiveOccurrences(
    "empty lists as statements",
    n96,
    """|[0:7..0:10): n96 <= _empty_/n96.
       |[1:9..1:14): scala => scala/
       |[1:16..1:20): List => scala/package.List#
       |[1:16..1:20): List => scala/package.List.
       |[2:2..2:6): List => <List.>
       |[3:2..3:6): List => <List.>
       |[4:2..4:6): List => <List.>
       |[4:7..4:10): Int => scala/Int#
       |[5:2..5:6): List => <List.>
       |[5:7..5:10): Int => scala/Int#
       |[6:2..6:6): List => <List.>
       |[6:7..6:12): apply => <List.apply().>
       |[7:2..7:6): List => <List.>
       |[7:7..7:12): apply => <List.apply().>
       |[8:2..8:6): List => <List.>
       |[8:7..8:12): apply => <List.apply().>
       |[8:13..8:16): Int => scala/Int#
       |[9:2..9:6): List => <List.>
       |[9:7..9:12): apply => <List.apply().>
       |[9:13..9:16): Int => scala/Int#
       |[10:2..10:3): L => <List.>
       |[11:2..11:3): L => <List.>
       |""".stripMargin,
  )

  interactiveSynthetics(
    "empty lists as statements",
    n96,
    """|[2:2..2:6): List => *.apply[Int]
       |  apply => <List.apply().>
       |  Int => scala/Int#
       |[3:2..3:6): List => *.apply[Nothing]
       |  apply => <List.apply().>
       |  Nothing => scala/Nothing#
       |[4:2..4:6): List => *.apply
       |  apply => <List.apply().>
       |[5:2..5:6): List => *.apply
       |  apply => <List.apply().>
       |[6:2..6:12): List.apply => *[Int]
       |  Int => scala/Int#
       |[7:2..7:12): List.apply => *[Nothing]
       |  Nothing => scala/Nothing#
       |[10:2..10:3): L => *.apply[Int]
       |  apply => <List.apply().>
       |  Int => scala/Int#
       |[11:2..11:3): L => *.apply[Nothing]
       |  apply => <List.apply().>
       |  Nothing => scala/Nothing#
       |""".stripMargin,
  )

  private val n118 =
    """|object n118 {
       |  val M = List
       |  M(1)
       |  M()
       |  M[Int](1)
       |  M[Int]()
       |  M.apply(1)
       |  M.apply()
       |  M.apply[Int](1)
       |  M.apply[Int]()
       |}
       |""".stripMargin

  occurrences(
    "empty lists through a value as statements",
    n118,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:11): n118 <= _empty_/n118.
             |[1:6..1:7): M <= _empty_/n118.M.
             |[1:10..1:14): List => <List.>
             |[2:2..2:3): M => _empty_/n118.M.
             |[3:2..3:3): M => _empty_/n118.M.
             |[4:2..4:3): M => _empty_/n118.M.
             |[4:4..4:7): Int => scala/Int#
             |[5:2..5:3): M => _empty_/n118.M.
             |[5:4..5:7): Int => scala/Int#
             |[6:2..6:3): M => _empty_/n118.M.
             |[6:4..6:9): apply => <List.apply().>
             |[7:2..7:3): M => _empty_/n118.M.
             |[7:4..7:9): apply => <List.apply().>
             |[8:2..8:3): M => _empty_/n118.M.
             |[8:4..8:9): apply => <List.apply().>
             |[8:10..8:13): Int => scala/Int#
             |[9:2..9:3): M => _empty_/n118.M.
             |[9:4..9:9): apply => <List.apply().>
             |[9:10..9:13): Int => scala/Int#
             |""".stripMargin
      },
      """|[0:7..0:11): n118 <= _empty_/n118.
         |[1:6..1:7): M <= _empty_/n118.M.
         |[1:10..1:14): List => <List.>
         |[2:2..2:3): M => _empty_/n118.M.
         |[3:2..3:3): M => _empty_/n118.M.
         |[4:2..4:3): M => _empty_/n118.M.
         |[4:4..4:7): Int => scala/Int#
         |[5:2..5:3): M => _empty_/n118.M.
         |[5:4..5:7): Int => scala/Int#
         |[6:2..6:3): M => _empty_/n118.M.
         |[6:4..6:9): apply => <List.apply().>
         |[7:2..7:3): M => _empty_/n118.M.
         |[7:4..7:9): apply => <List.apply().>
         |[8:2..8:3): M => _empty_/n118.M.
         |[8:4..8:9): apply => <List.apply().>
         |[8:10..8:13): Int => scala/Int#
         |[9:2..9:3): M => _empty_/n118.M.
         |[9:4..9:9): apply => <List.apply().>
         |[9:10..9:13): Int => scala/Int#
         |""".stripMargin,
    ),
  )

  synthetics(
    "empty lists through a value as statements",
    n118,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[2:2..2:3): M => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[3:2..3:3): M => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[4:2..4:3): M => *.apply
             |  apply => <List.apply().>
             |[5:2..5:3): M => *.apply
             |  apply => <List.apply().>
             |[6:2..6:9): M.apply => *[Int]
             |  Int => scala/Int#
             |[7:2..7:9): M.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |""".stripMargin
      },
      """|[2:2..2:3): M => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[3:2..3:3): M => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[4:2..4:3): M => *.apply
         |  apply => <List.apply().>
         |[5:2..5:3): M => *.apply
         |  apply => <List.apply().>
         |[6:2..6:9): M.apply => *[Int]
         |  Int => scala/Int#
         |[7:2..7:9): M.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |""".stripMargin,
    ),
  )

  interactiveOccurrences(
    "empty lists through a value as statements",
    n118,
    """|[0:7..0:11): n118 <= _empty_/n118.
       |[1:6..1:7): M <= _empty_/n118.M.
       |[1:10..1:14): List => <List.>
       |[2:2..2:3): M => _empty_/n118.M.
       |[3:2..3:3): M => _empty_/n118.M.
       |[4:2..4:3): M => _empty_/n118.M.
       |[4:4..4:7): Int => scala/Int#
       |[5:2..5:3): M => _empty_/n118.M.
       |[5:4..5:7): Int => scala/Int#
       |[6:2..6:3): M => _empty_/n118.M.
       |[6:4..6:9): apply => <List.apply().>
       |[7:2..7:3): M => _empty_/n118.M.
       |[7:4..7:9): apply => <List.apply().>
       |[8:2..8:3): M => _empty_/n118.M.
       |[8:4..8:9): apply => <List.apply().>
       |[8:10..8:13): Int => scala/Int#
       |[9:2..9:3): M => _empty_/n118.M.
       |[9:4..9:9): apply => <List.apply().>
       |[9:10..9:13): Int => scala/Int#
       |""".stripMargin,
  )

  interactiveSynthetics(
    "empty lists through a value as statements",
    n118,
    """|[2:2..2:3): M => *.apply[Int]
       |  apply => <List.apply().>
       |  Int => scala/Int#
       |[3:2..3:3): M => *.apply[Nothing]
       |  apply => <List.apply().>
       |  Nothing => scala/Nothing#
       |[4:2..4:3): M => *.apply
       |  apply => <List.apply().>
       |[5:2..5:3): M => *.apply
       |  apply => <List.apply().>
       |[6:2..6:9): M.apply => *[Int]
       |  Int => scala/Int#
       |[7:2..7:9): M.apply => *[Nothing]
       |  Nothing => scala/Nothing#
       |""".stripMargin,
  )

  private val n117 =
    """|object n117 {
       |  import example._
       |  class K(xs: Any*) { def this() = this(List(1), List(), List.apply(1), List.apply()) }
       |  class N extends K(List(1), List(), List.apply(1), List.apply())
       |  class ann(xs: Any*) extends scala.annotation.StaticAnnotation
       |  case class C(a: Any = List(1), b: Any = List(), c: Any = List.apply(1), d: Any = List.apply(), n: Int = 0)
       |  type P = PartialFunction[Int, Any]
       |  def call(xs: Any*) = xs
       |  def m(a: Any = List(1), b: Any = List(), c: Any = List.apply(1), d: Any = List.apply()) = a
       |  val a = List(1); val b = List(); val c = List.apply(1); val d = List.apply()
       |  call(List(1), List(), List.apply(1), List.apply())
       |  call(List(List(1)), List(List()), List(List.apply(1)), List(List.apply()))
       |  call(List(1): _*); call(List(): _*); call(List.apply(1): _*); call(List.apply(): _*)
       |  (List(1), List(), List.apply(1), List.apply())
       |  List(1) ::: List.apply(1); List() ::: List.apply()
       |  new K(List(1), List(), List.apply(1), List.apply())
       |  val f: P = x => x match { case 0 => List(1); case 1 => List(); case 2 => List.apply(1); case _ => List.apply() }
       |  val g: P = { case 0 => List(1); case 1 => List(); case 2 => List.apply(1); case _ => List.apply() }
       |  @ann(List(1), List(), List.apply(1), List.apply()) def h = 1
       |  ConstantExpansion.one(List(1)); ConstantExpansion.one(List())
       |  ConstantExpansion.one(List.apply(1)); ConstantExpansion.one(List.apply())
       |  ArgumentExpansion.same(List(1)); ArgumentExpansion.same(List())
       |  ArgumentExpansion.same(List.apply(1)); ArgumentExpansion.same(List.apply())
       |  for (x <- List(1)) yield x; for (x <- List()) yield x
       |  for (x <- List.apply(1)) yield x; for (x <- List.apply()) yield x
       |  C().copy(a = List(1), b = List(), c = List.apply(1), d = List.apply())
       |  C(List(1), List(), List.apply(1), List.apply())
       |  (List(1): Seq[Int], List(): Seq[Int], List.apply(1): Seq[Int], List.apply(): Seq[Int])
       |}
       |""".stripMargin

  occurrences(
    "empty lists in each position",
    n117,
    """|[0:7..0:11): n117 <= _empty_/n117.
       |[1:9..1:16): example => example/
       |[2:8..2:9): K <= _empty_/n117.K#
       |[2:9..2:9):  <= _empty_/n117.K#`<init>`().
       |[2:10..2:12): xs <= _empty_/n117.K#`<init>`().(xs)
       |[2:10..2:12): xs <= _empty_/n117.K#xs.
       |[2:14..2:17): Any => scala/Any#
       |[2:26..2:30): this <= _empty_/n117.K#`<init>`(+1).
       |[2:39..2:39):  => _empty_/n117.K#`<init>`().
       |[2:40..2:44): List => <List.>
       |[2:49..2:53): List => <List.>
       |[2:57..2:61): List => <List.>
       |[2:62..2:67): apply => <List.apply().>
       |[2:72..2:76): List => <List.>
       |[2:77..2:82): apply => <List.apply().>
       |[3:8..3:9): N <= _empty_/n117.N#
       |[3:10..3:10):  <= _empty_/n117.N#`<init>`().
       |[3:18..3:19): K => _empty_/n117.K#
       |[3:19..3:19):  => _empty_/n117.K#`<init>`().
       |[3:20..3:24): List => <List.>
       |[3:29..3:33): List => <List.>
       |[3:37..3:41): List => <List.>
       |[3:42..3:47): apply => <List.apply().>
       |[3:52..3:56): List => <List.>
       |[3:57..3:62): apply => <List.apply().>
       |[4:8..4:11): ann <= _empty_/n117.ann#
       |[4:11..4:11):  <= _empty_/n117.ann#`<init>`().
       |[4:12..4:14): xs <= _empty_/n117.ann#`<init>`().(xs)
       |[4:12..4:14): xs <= _empty_/n117.ann#xs.
       |[4:16..4:19): Any => scala/Any#
       |[4:30..4:35): scala => scala/
       |[4:36..4:46): annotation => scala/annotation/
       |[4:47..4:63): StaticAnnotation => scala/annotation/StaticAnnotation#
       |[4:63..4:63):  => scala/annotation/Annotation#`<init>`().
       |[5:13..5:14): C <= _empty_/n117.C#
       |[5:14..5:14):  <= _empty_/n117.C#`<init>`().
       |[5:15..5:16): a <= _empty_/n117.C#`<init>`().(a)
       |[5:15..5:16): a <= _empty_/n117.C#a.
       |[5:18..5:21): Any => scala/Any#
       |[5:24..5:28): List => <List.>
       |[5:33..5:34): b <= _empty_/n117.C#`<init>`().(b)
       |[5:33..5:34): b <= _empty_/n117.C#b.
       |[5:36..5:39): Any => scala/Any#
       |[5:42..5:46): List => <List.>
       |[5:50..5:51): c <= _empty_/n117.C#`<init>`().(c)
       |[5:50..5:51): c <= _empty_/n117.C#c.
       |[5:53..5:56): Any => scala/Any#
       |[5:59..5:63): List => <List.>
       |[5:64..5:69): apply => <List.apply().>
       |[5:74..5:75): d <= _empty_/n117.C#`<init>`().(d)
       |[5:74..5:75): d <= _empty_/n117.C#d.
       |[5:77..5:80): Any => scala/Any#
       |[5:83..5:87): List => <List.>
       |[5:88..5:93): apply => <List.apply().>
       |[5:97..5:98): n <= _empty_/n117.C#`<init>`().(n)
       |[5:97..5:98): n <= _empty_/n117.C#n.
       |[5:100..5:103): Int => scala/Int#
       |[6:7..6:8): P <= _empty_/n117.P#
       |[6:11..6:26): PartialFunction => scala/PartialFunction#
       |[6:27..6:30): Int => scala/Int#
       |[6:32..6:35): Any => scala/Any#
       |[7:6..7:10): call <= _empty_/n117.call().
       |[7:11..7:13): xs <= _empty_/n117.call().(xs)
       |[7:15..7:18): Any => scala/Any#
       |[7:23..7:25): xs => _empty_/n117.call().(xs)
       |[8:6..8:7): m <= _empty_/n117.m().
       |[8:8..8:9): a <= _empty_/n117.m().(a)
       |[8:11..8:14): Any => scala/Any#
       |[8:17..8:21): List => <List.>
       |[8:26..8:27): b <= _empty_/n117.m().(b)
       |[8:29..8:32): Any => scala/Any#
       |[8:35..8:39): List => <List.>
       |[8:43..8:44): c <= _empty_/n117.m().(c)
       |[8:46..8:49): Any => scala/Any#
       |[8:52..8:56): List => <List.>
       |[8:57..8:62): apply => <List.apply().>
       |[8:67..8:68): d <= _empty_/n117.m().(d)
       |[8:70..8:73): Any => scala/Any#
       |[8:76..8:80): List => <List.>
       |[8:81..8:86): apply => <List.apply().>
       |[8:92..8:93): a => _empty_/n117.m().(a)
       |[9:6..9:7): a <= _empty_/n117.a.
       |[9:10..9:14): List => <List.>
       |[9:23..9:24): b <= _empty_/n117.b.
       |[9:27..9:31): List => <List.>
       |[9:39..9:40): c <= _empty_/n117.c.
       |[9:43..9:47): List => <List.>
       |[9:48..9:53): apply => <List.apply().>
       |[9:62..9:63): d <= _empty_/n117.d.
       |[9:66..9:70): List => <List.>
       |[9:71..9:76): apply => <List.apply().>
       |[10:2..10:6): call => _empty_/n117.call().
       |[10:7..10:11): List => <List.>
       |[10:16..10:20): List => <List.>
       |[10:24..10:28): List => <List.>
       |[10:29..10:34): apply => <List.apply().>
       |[10:39..10:43): List => <List.>
       |[10:44..10:49): apply => <List.apply().>
       |[11:2..11:6): call => _empty_/n117.call().
       |[11:7..11:11): List => <List.>
       |[11:12..11:16): List => <List.>
       |[11:22..11:26): List => <List.>
       |[11:27..11:31): List => <List.>
       |[11:36..11:40): List => <List.>
       |[11:41..11:45): List => <List.>
       |[11:46..11:51): apply => <List.apply().>
       |[11:57..11:61): List => <List.>
       |[11:62..11:66): List => <List.>
       |[11:67..11:72): apply => <List.apply().>
       |[12:2..12:6): call => _empty_/n117.call().
       |[12:7..12:11): List => <List.>
       |[12:21..12:25): call => _empty_/n117.call().
       |[12:26..12:30): List => <List.>
       |[12:39..12:43): call => _empty_/n117.call().
       |[12:44..12:48): List => <List.>
       |[12:49..12:54): apply => <List.apply().>
       |[12:64..12:68): call => _empty_/n117.call().
       |[12:69..12:73): List => <List.>
       |[12:74..12:79): apply => <List.apply().>
       |[13:3..13:7): List => <List.>
       |[13:12..13:16): List => <List.>
       |[13:20..13:24): List => <List.>
       |[13:25..13:30): apply => <List.apply().>
       |[13:35..13:39): List => <List.>
       |[13:40..13:45): apply => <List.apply().>
       |[14:2..14:6): List => <List.>
       |[14:10..14:13): ::: => scala/collection/immutable/List#`:::`().
       |[14:14..14:18): List => <List.>
       |[14:19..14:24): apply => <List.apply().>
       |[14:29..14:33): List => <List.>
       |[14:36..14:39): ::: => scala/collection/immutable/List#`:::`().
       |[14:40..14:44): List => <List.>
       |[14:45..14:50): apply => <List.apply().>
       |[15:6..15:7): K => _empty_/n117.K#
       |[15:7..15:7):  => _empty_/n117.K#`<init>`().
       |[15:8..15:12): List => <List.>
       |[15:17..15:21): List => <List.>
       |[15:25..15:29): List => <List.>
       |[15:30..15:35): apply => <List.apply().>
       |[15:40..15:44): List => <List.>
       |[15:45..15:50): apply => <List.apply().>
       |[16:6..16:7): f <= _empty_/n117.f.
       |[16:9..16:10): P => _empty_/n117.P#
       |[16:13..16:14): x <= local7
       |[16:13..16:114): x => x match { case 0 => List(1); case 1 => List(); case 2 => List.apply(1); case _ => List.apply() } <= local0
       |[16:18..16:19): x => local7
       |[16:38..16:42): List => <List.>
       |[16:57..16:61): List => <List.>
       |[16:75..16:79): List => <List.>
       |[16:80..16:85): apply => <List.apply().>
       |[16:100..16:104): List => <List.>
       |[16:105..16:110): apply => <List.apply().>
       |[17:6..17:7): g <= _empty_/n117.g.
       |[17:9..17:10): P => _empty_/n117.P#
       |[17:13..17:13):  <= local8
       |[17:25..17:29): List => <List.>
       |[17:44..17:48): List => <List.>
       |[17:62..17:66): List => <List.>
       |[17:67..17:72): apply => <List.apply().>
       |[17:87..17:91): List => <List.>
       |[17:92..17:97): apply => <List.apply().>
       |[18:3..18:6): ann => _empty_/n117.ann#
       |[18:6..18:6):  => _empty_/n117.ann#`<init>`().
       |[18:7..18:11): List => <List.>
       |[18:16..18:20): List => <List.>
       |[18:24..18:28): List => <List.>
       |[18:29..18:34): apply => <List.apply().>
       |[18:39..18:43): List => <List.>
       |[18:44..18:49): apply => <List.apply().>
       |[18:57..18:58): h <= _empty_/n117.h().
       |[19:2..19:19): ConstantExpansion => example/ConstantExpansion.
       |[19:20..19:23): one => example/ConstantExpansion.one().
       |[19:24..19:28): List => <List.>
       |[19:34..19:51): ConstantExpansion => example/ConstantExpansion.
       |[19:52..19:55): one => example/ConstantExpansion.one().
       |[19:56..19:60): List => <List.>
       |[20:2..20:19): ConstantExpansion => example/ConstantExpansion.
       |[20:20..20:23): one => example/ConstantExpansion.one().
       |[20:24..20:28): List => <List.>
       |[20:29..20:34): apply => <List.apply().>
       |[20:40..20:57): ConstantExpansion => example/ConstantExpansion.
       |[20:58..20:61): one => example/ConstantExpansion.one().
       |[20:62..20:66): List => <List.>
       |[20:67..20:72): apply => <List.apply().>
       |[21:2..21:19): ArgumentExpansion => example/ArgumentExpansion.
       |[21:20..21:24): same => example/ArgumentExpansion.same().
       |[21:25..21:29): List => <List.>
       |[21:35..21:52): ArgumentExpansion => example/ArgumentExpansion.
       |[21:53..21:57): same => example/ArgumentExpansion.same().
       |[21:58..21:62): List => <List.>
       |[22:2..22:19): ArgumentExpansion => example/ArgumentExpansion.
       |[22:20..22:24): same => example/ArgumentExpansion.same().
       |[22:25..22:29): List => <List.>
       |[22:30..22:35): apply => <List.apply().>
       |[22:41..22:58): ArgumentExpansion => example/ArgumentExpansion.
       |[22:59..22:63): same => example/ArgumentExpansion.same().
       |[22:64..22:68): List => <List.>
       |[22:69..22:74): apply => <List.apply().>
       |[23:7..23:8): x <= local16
       |[23:12..23:16): List => <List.>
       |[23:27..23:28): x => local16
       |[23:35..23:36): x <= local17
       |[23:40..23:44): List => <List.>
       |[23:54..23:55): x => local17
       |[24:7..24:8): x <= local18
       |[24:12..24:16): List => <List.>
       |[24:17..24:22): apply => <List.apply().>
       |[24:33..24:34): x => local18
       |[24:41..24:42): x <= local19
       |[24:46..24:50): List => <List.>
       |[24:51..24:56): apply => <List.apply().>
       |[24:66..24:67): x => local19
       |[25:2..25:3): C => _empty_/n117.C.
       |[25:6..25:10): copy => _empty_/n117.C#copy().
       |[25:11..25:12): a => _empty_/n117.C#copy().(a)
       |[25:15..25:19): List => <List.>
       |[25:24..25:25): b => _empty_/n117.C#copy().(b)
       |[25:28..25:32): List => <List.>
       |[25:36..25:37): c => _empty_/n117.C#copy().(c)
       |[25:40..25:44): List => <List.>
       |[25:45..25:50): apply => <List.apply().>
       |[25:55..25:56): d => _empty_/n117.C#copy().(d)
       |[25:59..25:63): List => <List.>
       |[25:64..25:69): apply => <List.apply().>
       |[26:2..26:3): C => _empty_/n117.C.
       |[26:4..26:8): List => <List.>
       |[26:13..26:17): List => <List.>
       |[26:21..26:25): List => <List.>
       |[26:26..26:31): apply => <List.apply().>
       |[26:36..26:40): List => <List.>
       |[26:41..26:46): apply => <List.apply().>
       |[27:3..27:7): List => <List.>
       |[27:12..27:15): Seq => scala/package.Seq#
       |[27:16..27:19): Int => scala/Int#
       |[27:22..27:26): List => <List.>
       |[27:30..27:33): Seq => scala/package.Seq#
       |[27:34..27:37): Int => scala/Int#
       |[27:40..27:44): List => <List.>
       |[27:45..27:50): apply => <List.apply().>
       |[27:55..27:58): Seq => scala/package.Seq#
       |[27:59..27:62): Int => scala/Int#
       |[27:65..27:69): List => <List.>
       |[27:70..27:75): apply => <List.apply().>
       |[27:79..27:82): Seq => scala/package.Seq#
       |[27:83..27:86): Int => scala/Int#
       |""".stripMargin,
  )

  synthetics(
    "empty lists in each position",
    n117,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[2:40..2:44): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[2:49..2:53): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[2:57..2:67): List.apply => *[Int]
             |  Int => scala/Int#
             |[2:72..2:82): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[3:20..3:24): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[3:29..3:33): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[3:37..3:47): List.apply => *[Int]
             |  Int => scala/Int#
             |[3:52..3:62): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[5:24..5:28): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[5:42..5:46): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[5:59..5:69): List.apply => *[Int]
             |  Int => scala/Int#
             |[5:83..5:93): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[8:17..8:21): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[8:35..8:39): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[8:52..8:62): List.apply => *[Int]
             |  Int => scala/Int#
             |[8:76..8:86): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[9:10..9:14): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[9:27..9:31): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[9:43..9:53): List.apply => *[Int]
             |  Int => scala/Int#
             |[9:66..9:76): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[10:7..10:11): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[10:16..10:20): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[10:24..10:34): List.apply => *[Int]
             |  Int => scala/Int#
             |[10:39..10:49): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[11:7..11:11): List => *.apply[List[Int]]
             |  apply => <List.apply().>
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |[11:12..11:16): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[11:22..11:26): List => *.apply[List[Nothing]]
             |  apply => <List.apply().>
             |  List => scala/collection/immutable/List#
             |  Nothing => scala/Nothing#
             |[11:27..11:31): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[11:36..11:40): List => *.apply[List[Int]]
             |  apply => <List.apply().>
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |[11:41..11:51): List.apply => *[Int]
             |  Int => scala/Int#
             |[11:57..11:61): List => *.apply[List[Nothing]]
             |  apply => <List.apply().>
             |  List => scala/collection/immutable/List#
             |  Nothing => scala/Nothing#
             |[11:62..11:72): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[12:7..12:11): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[12:26..12:30): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[12:44..12:54): List.apply => *[Int]
             |  Int => scala/Int#
             |[12:69..12:79): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[13:3..13:7): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[13:12..13:16): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[13:20..13:30): List.apply => *[Int]
             |  Int => scala/Int#
             |[13:35..13:45): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[14:2..14:6): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[14:10..14:27): ::: List.apply(1) => *[Int]
             |  Int => scala/Int#
             |[14:14..14:24): List.apply => *[Int]
             |  Int => scala/Int#
             |[14:29..14:33): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[14:36..14:52): ::: List.apply() => *[Nothing]
             |  Nothing => scala/Nothing#
             |[14:40..14:50): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[15:8..15:12): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[15:17..15:21): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[15:25..15:35): List.apply => *[Int]
             |  Int => scala/Int#
             |[15:40..15:50): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[16:38..16:42): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[16:57..16:61): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[16:75..16:85): List.apply => *[Int]
             |  Int => scala/Int#
             |[16:100..16:110): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[17:13..17:101): { case 0 => List(1); case 1 => List(); case 2 => List.apply(1); case _ => List.apply() } => *.apply
             |  apply => scala/Function1#apply().
             |[17:25..17:29): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[17:44..17:48): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[17:62..17:72): List.apply => *[Int]
             |  Int => scala/Int#
             |[17:87..17:97): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[18:7..18:11): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[18:16..18:20): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[18:24..18:34): List.apply => *[Int]
             |  Int => scala/Int#
             |[18:39..18:49): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[19:2..19:23): ConstantExpansion.one => *[List[Int]]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |[19:24..19:28): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[19:34..19:55): ConstantExpansion.one => *[List[Nothing]]
             |  List => scala/collection/immutable/List#
             |  Nothing => scala/Nothing#
             |[19:56..19:60): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[20:2..20:23): ConstantExpansion.one => *[List[Int]]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |[20:24..20:34): List.apply => *[Int]
             |  Int => scala/Int#
             |[20:40..20:61): ConstantExpansion.one => *[List[Nothing]]
             |  List => scala/collection/immutable/List#
             |  Nothing => scala/Nothing#
             |[20:62..20:72): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[21:25..21:29): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[21:58..21:62): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[22:25..22:35): List.apply => *[Int]
             |  Int => scala/Int#
             |[22:64..22:74): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[23:2..23:28): for (x <- List(1)) yield x => orig(List(1)).map[Int, List[Int]]({(x) => orig(x)})(List.canBuildFrom[Int])
             |  map => scala/collection/immutable/List#map().
             |  Int => scala/Int#
             |  List => scala/collection/immutable/List#
             |  x => local16
             |  List => <List.>
             |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
             |[23:12..23:16): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[23:30..23:55): for (x <- List()) yield x => orig(List()).map[Nothing, List[Nothing]]({(x) => orig(x)})(List.canBuildFrom[Nothing])
             |  map => scala/collection/immutable/List#map().
             |  Nothing => scala/Nothing#
             |  List => scala/collection/immutable/List#
             |  x => local17
             |  List => <List.>
             |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
             |[23:40..23:44): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[24:2..24:34): for (x <- List.apply(1)) yield x => orig(List.apply(1)).map[Int, List[Int]]({(x) => orig(x)})(List.canBuildFrom[Int])
             |  map => scala/collection/immutable/List#map().
             |  Int => scala/Int#
             |  List => scala/collection/immutable/List#
             |  x => local18
             |  List => <List.>
             |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
             |[24:12..24:22): List.apply => *[Int]
             |  Int => scala/Int#
             |[24:36..24:67): for (x <- List.apply()) yield x => orig(List.apply()).map[Nothing, List[Nothing]]({(x) => orig(x)})(List.canBuildFrom[Nothing])
             |  map => scala/collection/immutable/List#map().
             |  Nothing => scala/Nothing#
             |  List => scala/collection/immutable/List#
             |  x => local19
             |  List => <List.>
             |  canBuildFrom => scala/collection/immutable/List.canBuildFrom().
             |[24:46..24:56): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[25:2..25:3): C => *.apply
             |  apply => _empty_/n117.C.apply().
             |[25:15..25:19): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[25:28..25:32): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[25:40..25:50): List.apply => *[Int]
             |  Int => scala/Int#
             |[25:59..25:69): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[26:2..26:3): C => *.apply
             |  apply => _empty_/n117.C.apply().
             |[26:4..26:8): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[26:13..26:17): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[26:21..26:31): List.apply => *[Int]
             |  Int => scala/Int#
             |[26:36..26:46): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |[27:3..27:7): List => *.apply[Int]
             |  apply => <List.apply().>
             |  Int => scala/Int#
             |[27:22..27:26): List => *.apply[Nothing]
             |  apply => <List.apply().>
             |  Nothing => scala/Nothing#
             |[27:40..27:50): List.apply => *[Int]
             |  Int => scala/Int#
             |[27:65..27:75): List.apply => *[Nothing]
             |  Nothing => scala/Nothing#
             |""".stripMargin
      },
      """|[2:40..2:44): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[2:49..2:53): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[2:57..2:67): List.apply => *[Int]
         |  Int => scala/Int#
         |[2:72..2:82): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[3:20..3:24): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[3:29..3:33): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[3:37..3:47): List.apply => *[Int]
         |  Int => scala/Int#
         |[3:52..3:62): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[5:24..5:28): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[5:42..5:46): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[5:59..5:69): List.apply => *[Int]
         |  Int => scala/Int#
         |[5:83..5:93): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[8:17..8:21): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[8:35..8:39): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[8:52..8:62): List.apply => *[Int]
         |  Int => scala/Int#
         |[8:76..8:86): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[9:10..9:14): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[9:27..9:31): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[9:43..9:53): List.apply => *[Int]
         |  Int => scala/Int#
         |[9:66..9:76): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[10:7..10:11): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[10:16..10:20): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[10:24..10:34): List.apply => *[Int]
         |  Int => scala/Int#
         |[10:39..10:49): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[11:7..11:11): List => *.apply[List[Int]]
         |  apply => <List.apply().>
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |[11:12..11:16): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[11:22..11:26): List => *.apply[List[Nothing]]
         |  apply => <List.apply().>
         |  List => scala/collection/immutable/List#
         |  Nothing => scala/Nothing#
         |[11:27..11:31): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[11:36..11:40): List => *.apply[List[Int]]
         |  apply => <List.apply().>
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |[11:41..11:51): List.apply => *[Int]
         |  Int => scala/Int#
         |[11:57..11:61): List => *.apply[List[Nothing]]
         |  apply => <List.apply().>
         |  List => scala/collection/immutable/List#
         |  Nothing => scala/Nothing#
         |[11:62..11:72): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[12:7..12:11): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[12:26..12:30): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[12:44..12:54): List.apply => *[Int]
         |  Int => scala/Int#
         |[12:69..12:79): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[13:3..13:7): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[13:12..13:16): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[13:20..13:30): List.apply => *[Int]
         |  Int => scala/Int#
         |[13:35..13:45): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[14:2..14:6): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[14:10..14:27): ::: List.apply(1) => *[Int]
         |  Int => scala/Int#
         |[14:14..14:24): List.apply => *[Int]
         |  Int => scala/Int#
         |[14:29..14:33): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[14:36..14:52): ::: List.apply() => *[Nothing]
         |  Nothing => scala/Nothing#
         |[14:40..14:50): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[15:8..15:12): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[15:17..15:21): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[15:25..15:35): List.apply => *[Int]
         |  Int => scala/Int#
         |[15:40..15:50): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[16:38..16:42): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[16:57..16:61): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[16:75..16:85): List.apply => *[Int]
         |  Int => scala/Int#
         |[16:100..16:110): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[17:13..17:101): { case 0 => List(1); case 1 => List(); case 2 => List.apply(1); case _ => List.apply() } => *.apply
         |  apply => scala/Function1#apply().
         |[17:25..17:29): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[17:44..17:48): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[17:62..17:72): List.apply => *[Int]
         |  Int => scala/Int#
         |[17:87..17:97): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[18:7..18:11): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[18:16..18:20): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[18:24..18:34): List.apply => *[Int]
         |  Int => scala/Int#
         |[18:39..18:49): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[19:2..19:23): ConstantExpansion.one => *[List[Int]]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |[19:24..19:28): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[19:34..19:55): ConstantExpansion.one => *[List[Nothing]]
         |  List => scala/collection/immutable/List#
         |  Nothing => scala/Nothing#
         |[19:56..19:60): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[20:2..20:23): ConstantExpansion.one => *[List[Int]]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |[20:24..20:34): List.apply => *[Int]
         |  Int => scala/Int#
         |[20:40..20:61): ConstantExpansion.one => *[List[Nothing]]
         |  List => scala/collection/immutable/List#
         |  Nothing => scala/Nothing#
         |[20:62..20:72): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[21:25..21:29): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[21:58..21:62): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[22:25..22:35): List.apply => *[Int]
         |  Int => scala/Int#
         |[22:64..22:74): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[23:2..23:28): for (x <- List(1)) yield x => orig(List(1)).map[Int]({(x) => orig(x)})
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  x => local16
         |[23:12..23:16): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[23:30..23:55): for (x <- List()) yield x => orig(List()).map[Nothing]({(x) => orig(x)})
         |  map => scala/collection/immutable/List#map().
         |  Nothing => scala/Nothing#
         |  x => local17
         |[23:40..23:44): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[24:2..24:34): for (x <- List.apply(1)) yield x => orig(List.apply(1)).map[Int]({(x) => orig(x)})
         |  map => scala/collection/immutable/List#map().
         |  Int => scala/Int#
         |  x => local18
         |[24:12..24:22): List.apply => *[Int]
         |  Int => scala/Int#
         |[24:36..24:67): for (x <- List.apply()) yield x => orig(List.apply()).map[Nothing]({(x) => orig(x)})
         |  map => scala/collection/immutable/List#map().
         |  Nothing => scala/Nothing#
         |  x => local19
         |[24:46..24:56): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[25:2..25:3): C => *.apply
         |  apply => _empty_/n117.C.apply().
         |[25:15..25:19): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[25:28..25:32): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[25:40..25:50): List.apply => *[Int]
         |  Int => scala/Int#
         |[25:59..25:69): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[26:2..26:3): C => *.apply
         |  apply => _empty_/n117.C.apply().
         |[26:4..26:8): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[26:13..26:17): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[26:21..26:31): List.apply => *[Int]
         |  Int => scala/Int#
         |[26:36..26:46): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |[27:3..27:7): List => *.apply[Int]
         |  apply => <List.apply().>
         |  Int => scala/Int#
         |[27:22..27:26): List => *.apply[Nothing]
         |  apply => <List.apply().>
         |  Nothing => scala/Nothing#
         |[27:40..27:50): List.apply => *[Int]
         |  Int => scala/Int#
         |[27:65..27:75): List.apply => *[Nothing]
         |  Nothing => scala/Nothing#
         |""".stripMargin,
    ),
  )

  private val n111 =
    """|object n111 {
       |  val a = List.empty
       |  val b = List.empty[Int]
       |  def c(xs: List[Int]) = xs match { case List() => 0; case _ => 1 }
       |  object o {
       |    object List { def apply() = 0; def apply(i: Int) = i }
       |    val a = List()
       |    val b = List.apply()
       |    val c = List(1)
       |  }
       |}
       |""".stripMargin

  occurrences(
    "empty lists through `List.empty`, a pattern and a local object `List`",
    n111,
    """|[0:7..0:11): n111 <= _empty_/n111.
       |[1:6..1:7): a <= _empty_/n111.a.
       |[1:10..1:14): List => <List.>
       |[1:15..1:20): empty => scala/collection/immutable/List.empty().
       |[2:6..2:7): b <= _empty_/n111.b.
       |[2:10..2:14): List => <List.>
       |[2:15..2:20): empty => scala/collection/immutable/List.empty().
       |[2:21..2:24): Int => scala/Int#
       |[3:6..3:7): c <= _empty_/n111.c().
       |[3:8..3:10): xs <= _empty_/n111.c().(xs)
       |[3:12..3:16): List => scala/package.List#
       |[3:17..3:20): Int => scala/Int#
       |[3:25..3:27): xs => _empty_/n111.c().(xs)
       |[3:41..3:45): List => <List.>
       |[4:9..4:10): o <= _empty_/n111.o.
       |[5:11..5:15): List <= _empty_/n111.o.List.
       |[5:22..5:27): apply <= _empty_/n111.o.List.apply().
       |[5:39..5:44): apply <= _empty_/n111.o.List.apply(+1).
       |[5:45..5:46): i <= _empty_/n111.o.List.apply(+1).(i)
       |[5:48..5:51): Int => scala/Int#
       |[5:55..5:56): i => _empty_/n111.o.List.apply(+1).(i)
       |[6:8..6:9): a <= _empty_/n111.o.a.
       |[6:12..6:16): List => _empty_/n111.o.List.
       |[7:8..7:9): b <= _empty_/n111.o.b.
       |[7:12..7:16): List => _empty_/n111.o.List.
       |[7:17..7:22): apply => _empty_/n111.o.List.apply().
       |[8:8..8:9): c <= _empty_/n111.o.c.
       |[8:12..8:16): List => _empty_/n111.o.List.
       |""".stripMargin,
  )

  synthetics(
    "empty lists through `List.empty`, a pattern and a local object `List`",
    n111,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[1:10..1:20): List.empty => *[Nothing]
             |  Nothing => scala/Nothing#
             |[3:41..3:45): List => *.unapplySeq[Int]
             |  unapplySeq => scala/collection/generic/SeqFactory#unapplySeq().
             |  Int => scala/Int#
             |[6:12..6:16): List => *.apply
             |  apply => _empty_/n111.o.List.apply().
             |[8:12..8:16): List => *.apply
             |  apply => _empty_/n111.o.List.apply(+1).
             |""".stripMargin
      },
      """|[1:10..1:20): List.empty => *[Nothing]
         |  Nothing => scala/Nothing#
         |[3:41..3:45): List => *.unapplySeq[Int]
         |  unapplySeq => scala/collection/SeqFactory#unapplySeq().
         |  Int => scala/Int#
         |[6:12..6:16): List => *.apply
         |  apply => _empty_/n111.o.List.apply().
         |[8:12..8:16): List => *.apply
         |  apply => _empty_/n111.o.List.apply(+1).
         |""".stripMargin,
    ),
  )

  occurrences(
    "constants in arguments of annotations",
    """|object n25 {
       |  final val S = "a"
       |  final val L = 1L
       |  @SuppressWarnings(Array("b", S)) def a = 1
       |  @java.lang.SuppressWarnings(value = Array(S)) def b = 1
       |  @SuppressWarnings(scala.Array(n25.S)) def c = 1
       |  @deprecated(S, S) def d = 1
       |  @SerialVersionUID(L) class X
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n25 <= _empty_/n25.
             |[1:12..1:13): S <= _empty_/n25.S.
             |[2:12..2:13): L <= _empty_/n25.L.
             |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
             |[3:20..3:25): Array => scala/Array.
             |[3:31..3:32): S => _empty_/n25.S.
             |[3:39..3:40): a <= _empty_/n25.a().
             |[4:3..4:7): java => java/
             |[4:8..4:12): lang => java/lang/
             |[4:13..4:29): SuppressWarnings => java/lang/SuppressWarnings#
             |[4:30..4:35): value => java/lang/SuppressWarnings#value().
             |[4:38..4:43): Array => scala/Array.
             |[4:44..4:45): S => _empty_/n25.S.
             |[4:52..4:53): b <= _empty_/n25.b().
             |[5:3..5:19): SuppressWarnings => java/lang/SuppressWarnings#
             |[5:20..5:25): scala => scala/
             |[5:26..5:31): Array => scala/Array.
             |[5:32..5:35): n25 => _empty_/n25.
             |[5:36..5:37): S => _empty_/n25.S.
             |[5:44..5:45): c <= _empty_/n25.c().
             |[6:3..6:13): deprecated => scala/deprecated#
             |[6:13..6:13):  => scala/deprecated#`<init>`().
             |[6:14..6:15): S => _empty_/n25.S.
             |[6:17..6:18): S => _empty_/n25.S.
             |[6:24..6:25): d <= _empty_/n25.d().
             |[7:3..7:19): SerialVersionUID => scala/SerialVersionUID#
             |[7:19..7:19):  => scala/SerialVersionUID#`<init>`().
             |[7:29..7:30): X <= _empty_/n25.X#
             |[7:30..7:30):  <= _empty_/n25.X#`<init>`().
             |""".stripMargin
      },
      """|[0:7..0:10): n25 <= _empty_/n25.
         |[1:12..1:13): S <= _empty_/n25.S.
         |[2:12..2:13): L <= _empty_/n25.L.
         |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
         |[3:20..3:25): Array => scala/Array.
         |[3:31..3:32): S => _empty_/n25.S.
         |[3:39..3:40): a <= _empty_/n25.a().
         |[4:3..4:7): java => java/
         |[4:8..4:12): lang => java/lang/
         |[4:13..4:29): SuppressWarnings => java/lang/SuppressWarnings#
         |[4:30..4:35): value => java/lang/SuppressWarnings#value().
         |[4:38..4:43): Array => scala/Array.
         |[4:44..4:45): S => _empty_/n25.S.
         |[4:52..4:53): b <= _empty_/n25.b().
         |[5:3..5:19): SuppressWarnings => java/lang/SuppressWarnings#
         |[5:20..5:25): scala => scala/
         |[5:26..5:31): Array => scala/Array.
         |[5:32..5:35): n25 => _empty_/n25.
         |[5:36..5:37): S => _empty_/n25.S.
         |[5:44..5:45): c <= _empty_/n25.c().
         |[6:3..6:13): deprecated => scala/deprecated#
         |[6:13..6:13):  => scala/deprecated#`<init>`().
         |[6:14..6:15): S => _empty_/n25.S.
         |[6:17..6:18): S => _empty_/n25.S.
         |[6:24..6:25): d <= _empty_/n25.d().
         |[7:3..7:19): SerialVersionUID => scala/SerialVersionUID#
         |[7:19..7:19):  => scala/SerialVersionUID#`<init>`().
         |[7:20..7:21): L => _empty_/n25.L.
         |[7:29..7:30): X <= _empty_/n25.X#
         |[7:30..7:30):  <= _empty_/n25.X#`<init>`().
         |""".stripMargin,
    ),
  )

  private val n77 =
    """|import issue1672._
       |object n77 {
       |  final val S = "a"
       |  final val I = 1
       |  class Q
       |  @SuppressWarnings(Array(S)) def a = 1
       |  @Shade(Color.RED) def b = 1
       |  @Shade(issue1672.Color.RED) def c = 1
       |  @Colors(Array(Color.RED)) def d = 1
       |  @Outer(new Inner(S)) def e = 1
       |  @Outer(value = new Inner(value = S)) def f = 1
       |  @Num(I + 1) def g = 1
       |  @Num(n77.I + 1) def h = 1
       |  @SuppressWarnings(Array(S + "x")) def i = 1
       |  @example.Issue4505J.AnnotationWithClass(classOf[String]) def j = 1
       |  @example.Issue4505J.AnnotationWithClass(classOf[Q]) def k = 1
       |  val o = (Array(S), Color.RED, I + 1, n77.I + 1, S + "x", classOf[String], classOf[Q])
       |}
       |""".stripMargin

  occurrences(
    "names in arguments of Java annotations",
    n77,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:16): issue1672 => issue1672/
             |[1:7..1:10): n77 <= _empty_/n77.
             |[2:12..2:13): S <= _empty_/n77.S.
             |[3:12..3:13): I <= _empty_/n77.I.
             |[4:8..4:9): Q <= _empty_/n77.Q#
             |[4:9..4:9):  <= _empty_/n77.Q#`<init>`().
             |[5:3..5:19): SuppressWarnings => java/lang/SuppressWarnings#
             |[5:20..5:25): Array => scala/Array.
             |[5:26..5:27): S => _empty_/n77.S.
             |[5:34..5:35): a <= _empty_/n77.a().
             |[6:3..6:8): Shade => issue1672/Shade#
             |[6:9..6:14): Color => issue1672/Color#
             |[6:15..6:18): RED => issue1672/Color#RED.
             |[6:24..6:25): b <= _empty_/n77.b().
             |[7:3..7:8): Shade => issue1672/Shade#
             |[7:9..7:18): issue1672 => issue1672/
             |[7:19..7:24): Color => issue1672/Color#
             |[7:25..7:28): RED => issue1672/Color#RED.
             |[7:34..7:35): c <= _empty_/n77.c().
             |[8:3..8:9): Colors => issue1672/Colors#
             |[8:10..8:15): Array => scala/Array.
             |[8:16..8:21): Color => issue1672/Color#
             |[8:22..8:25): RED => issue1672/Color#RED.
             |[8:32..8:33): d <= _empty_/n77.d().
             |[9:3..9:8): Outer => issue1672/Outer#
             |[9:13..9:18): Inner => issue1672/Inner#
             |[9:19..9:20): S => _empty_/n77.S.
             |[9:27..9:28): e <= _empty_/n77.e().
             |[10:3..10:8): Outer => issue1672/Outer#
             |[10:9..10:14): value => issue1672/Outer#value().
             |[10:21..10:26): Inner => issue1672/Inner#
             |[10:27..10:32): value => issue1672/Inner#value().
             |[10:35..10:36): S => _empty_/n77.S.
             |[10:43..10:44): f <= _empty_/n77.f().
             |[11:3..11:6): Num => issue1672/Num#
             |[11:7..11:8): I => _empty_/n77.I.
             |[11:9..11:10): + => scala/Int#`+`(+4).
             |[11:18..11:19): g <= _empty_/n77.g().
             |[12:3..12:6): Num => issue1672/Num#
             |[12:7..12:10): n77 => _empty_/n77.
             |[12:11..12:12): I => _empty_/n77.I.
             |[12:13..12:14): + => scala/Int#`+`(+4).
             |[12:22..12:23): h <= _empty_/n77.h().
             |[13:3..13:19): SuppressWarnings => java/lang/SuppressWarnings#
             |[13:20..13:25): Array => scala/Array.
             |[13:26..13:27): S => _empty_/n77.S.
             |[13:28..13:29): + => java/lang/String#`+`().
             |[13:40..13:41): i <= _empty_/n77.i().
             |[14:3..14:10): example => example/
             |[14:11..14:21): Issue4505J => example/Issue4505J#
             |[14:22..14:41): AnnotationWithClass => example/Issue4505J#AnnotationWithClass#
             |[14:42..14:49): classOf => scala/Predef.classOf().
             |[14:50..14:56): String => scala/Predef.String#
             |[14:63..14:64): j <= _empty_/n77.j().
             |[15:3..15:10): example => example/
             |[15:11..15:21): Issue4505J => example/Issue4505J#
             |[15:22..15:41): AnnotationWithClass => example/Issue4505J#AnnotationWithClass#
             |[15:42..15:49): classOf => scala/Predef.classOf().
             |[15:50..15:51): Q => _empty_/n77.Q#
             |[15:58..15:59): k <= _empty_/n77.k().
             |[16:6..16:7): o <= _empty_/n77.o.
             |[16:11..16:16): Array => scala/Array.
             |[16:17..16:18): S => _empty_/n77.S.
             |[16:21..16:26): Color => issue1672/Color#
             |[16:27..16:30): RED => issue1672/Color#RED.
             |[16:32..16:33): I => _empty_/n77.I.
             |[16:34..16:35): + => scala/Int#`+`(+4).
             |[16:39..16:42): n77 => _empty_/n77.
             |[16:43..16:44): I => _empty_/n77.I.
             |[16:45..16:46): + => scala/Int#`+`(+4).
             |[16:50..16:51): S => _empty_/n77.S.
             |[16:52..16:53): + => java/lang/String#`+`().
             |[16:59..16:66): classOf => scala/Predef.classOf().
             |[16:67..16:73): String => scala/Predef.String#
             |[16:76..16:83): classOf => scala/Predef.classOf().
             |[16:84..16:85): Q => _empty_/n77.Q#
             |""".stripMargin
      },
      """|[0:7..0:16): issue1672 => issue1672/
         |[1:7..1:10): n77 <= _empty_/n77.
         |[2:12..2:13): S <= _empty_/n77.S.
         |[3:12..3:13): I <= _empty_/n77.I.
         |[4:8..4:9): Q <= _empty_/n77.Q#
         |[4:9..4:9):  <= _empty_/n77.Q#`<init>`().
         |[5:3..5:19): SuppressWarnings => java/lang/SuppressWarnings#
         |[5:20..5:25): Array => scala/Array.
         |[5:26..5:27): S => _empty_/n77.S.
         |[5:34..5:35): a <= _empty_/n77.a().
         |[6:3..6:8): Shade => issue1672/Shade#
         |[6:9..6:14): Color => issue1672/Color#
         |[6:15..6:18): RED => issue1672/Color#RED.
         |[6:24..6:25): b <= _empty_/n77.b().
         |[7:3..7:8): Shade => issue1672/Shade#
         |[7:9..7:18): issue1672 => issue1672/
         |[7:19..7:24): Color => issue1672/Color#
         |[7:25..7:28): RED => issue1672/Color#RED.
         |[7:34..7:35): c <= _empty_/n77.c().
         |[8:3..8:9): Colors => issue1672/Colors#
         |[8:10..8:15): Array => scala/Array.
         |[8:16..8:21): Color => issue1672/Color#
         |[8:22..8:25): RED => issue1672/Color#RED.
         |[8:32..8:33): d <= _empty_/n77.d().
         |[9:3..9:8): Outer => issue1672/Outer#
         |[9:13..9:18): Inner => issue1672/Inner#
         |[9:19..9:20): S => _empty_/n77.S.
         |[9:27..9:28): e <= _empty_/n77.e().
         |[10:3..10:8): Outer => issue1672/Outer#
         |[10:9..10:14): value => issue1672/Outer#value().
         |[10:21..10:26): Inner => issue1672/Inner#
         |[10:27..10:32): value => issue1672/Inner#value().
         |[10:35..10:36): S => _empty_/n77.S.
         |[10:43..10:44): f <= _empty_/n77.f().
         |[11:3..11:6): Num => issue1672/Num#
         |[11:7..11:8): I => _empty_/n77.I.
         |[11:9..11:10): + => scala/Int#`+`(+4).
         |[11:18..11:19): g <= _empty_/n77.g().
         |[12:3..12:6): Num => issue1672/Num#
         |[12:7..12:10): n77 => _empty_/n77.
         |[12:11..12:12): I => _empty_/n77.I.
         |[12:22..12:23): h <= _empty_/n77.h().
         |[13:3..13:19): SuppressWarnings => java/lang/SuppressWarnings#
         |[13:20..13:25): Array => scala/Array.
         |[13:26..13:27): S => _empty_/n77.S.
         |[13:28..13:29): + => java/lang/String#`+`().
         |[13:40..13:41): i <= _empty_/n77.i().
         |[14:3..14:10): example => example/
         |[14:11..14:21): Issue4505J => example/Issue4505J#
         |[14:22..14:41): AnnotationWithClass => example/Issue4505J#AnnotationWithClass#
         |[14:42..14:49): classOf => scala/Predef.classOf().
         |[14:50..14:56): String => scala/Predef.String#
         |[14:63..14:64): j <= _empty_/n77.j().
         |[15:3..15:10): example => example/
         |[15:11..15:21): Issue4505J => example/Issue4505J#
         |[15:22..15:41): AnnotationWithClass => example/Issue4505J#AnnotationWithClass#
         |[15:42..15:49): classOf => scala/Predef.classOf().
         |[15:50..15:51): Q => _empty_/n77.Q#
         |[15:58..15:59): k <= _empty_/n77.k().
         |[16:6..16:7): o <= _empty_/n77.o.
         |[16:11..16:16): Array => scala/Array.
         |[16:17..16:18): S => _empty_/n77.S.
         |[16:21..16:26): Color => issue1672/Color#
         |[16:27..16:30): RED => issue1672/Color#RED.
         |[16:32..16:33): I => _empty_/n77.I.
         |[16:34..16:35): + => scala/Int#`+`(+4).
         |[16:39..16:42): n77 => _empty_/n77.
         |[16:43..16:44): I => _empty_/n77.I.
         |[16:45..16:46): + => scala/Int#`+`(+4).
         |[16:50..16:51): S => _empty_/n77.S.
         |[16:52..16:53): + => java/lang/String#`+`().
         |[16:59..16:66): classOf => scala/Predef.classOf().
         |[16:67..16:73): String => scala/Predef.String#
         |[16:76..16:83): classOf => scala/Predef.classOf().
         |[16:84..16:85): Q => _empty_/n77.Q#
         |""".stripMargin,
    ),
  )

  synthetics(
    "names in arguments of Java annotations",
    n77,
    """|[16:11..16:16): Array => *.apply[String]
       |  apply => scala/Array.apply().
       |  String => java/lang/String#
       |[16:11..16:19): Array(S) => *((`macro-expandee` : ClassTag[String]))
       |  ClassTag => scala/reflect/ClassTag#
       |  String => java/lang/String#
       |""".stripMargin,
  )

  occurrences(
    "places of a Java annotation",
    """|object n78 {
       |  final val S = "a"
       |  @SuppressWarnings(Array(S)) class C(@SuppressWarnings(Array(S)) val p: Int)
       |  @SuppressWarnings(Array(S)) object O
       |  @SuppressWarnings(Array(S)) val v = 1
       |  def m(@SuppressWarnings(Array(S)) x: Int) = x
       |  def t[@SuppressWarnings(Array(S)) T] = 1
       |  def l = { @SuppressWarnings(Array(S)) def k = 1; k }
       |  def u: Int @SuppressWarnings(Array(S)) = 1
       |}
       |""".stripMargin,
    """|[0:7..0:10): n78 <= _empty_/n78.
       |[1:12..1:13): S <= _empty_/n78.S.
       |[2:3..2:19): SuppressWarnings => java/lang/SuppressWarnings#
       |[2:20..2:25): Array => scala/Array.
       |[2:26..2:27): S => _empty_/n78.S.
       |[2:36..2:37): C <= _empty_/n78.C#
       |[2:37..2:37):  <= _empty_/n78.C#`<init>`().
       |[2:39..2:55): SuppressWarnings => java/lang/SuppressWarnings#
       |[2:56..2:61): Array => scala/Array.
       |[2:62..2:63): S => _empty_/n78.S.
       |[2:70..2:71): p <= _empty_/n78.C#`<init>`().(p)
       |[2:70..2:71): p <= _empty_/n78.C#p.
       |[2:73..2:76): Int => scala/Int#
       |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
       |[3:20..3:25): Array => scala/Array.
       |[3:26..3:27): S => _empty_/n78.S.
       |[3:37..3:38): O <= _empty_/n78.O.
       |[4:3..4:19): SuppressWarnings => java/lang/SuppressWarnings#
       |[4:20..4:25): Array => scala/Array.
       |[4:26..4:27): S => _empty_/n78.S.
       |[4:34..4:35): v <= _empty_/n78.v.
       |[5:6..5:7): m <= _empty_/n78.m().
       |[5:9..5:25): SuppressWarnings => java/lang/SuppressWarnings#
       |[5:26..5:31): Array => scala/Array.
       |[5:32..5:33): S => _empty_/n78.S.
       |[5:36..5:37): x <= _empty_/n78.m().(x)
       |[5:39..5:42): Int => scala/Int#
       |[5:46..5:47): x => _empty_/n78.m().(x)
       |[6:6..6:7): t <= _empty_/n78.t().
       |[6:9..6:25): SuppressWarnings => java/lang/SuppressWarnings#
       |[6:26..6:31): Array => scala/Array.
       |[6:32..6:33): S => _empty_/n78.S.
       |[6:36..6:37): T <= _empty_/n78.t().[T]
       |[7:6..7:7): l <= _empty_/n78.l().
       |[7:13..7:29): SuppressWarnings => java/lang/SuppressWarnings#
       |[7:30..7:35): Array => scala/Array.
       |[7:36..7:37): S => _empty_/n78.S.
       |[7:44..7:45): k <= local0
       |[7:51..7:52): k => local0
       |[8:6..8:7): u <= _empty_/n78.u().
       |[8:9..8:12): Int => scala/Int#
       |[8:14..8:30): SuppressWarnings => java/lang/SuppressWarnings#
       |""".stripMargin,
  )

  private val n79 =
    """|object n79a { final val S = "a"; final val T = "b" }
       |object n79 {
       |  import n79a.{S => R, T}
       |  @SuppressWarnings(Array(R, T)) def a = 1
       |  val o = Array(R, T)
       |}
       |""".stripMargin

  occurrences(
    "renamed imports in arguments of Java annotations",
    n79,
    """|[0:7..0:11): n79a <= _empty_/n79a.
       |[0:24..0:25): S <= _empty_/n79a.S.
       |[0:43..0:44): T <= _empty_/n79a.T.
       |[1:7..1:10): n79 <= _empty_/n79.
       |[2:9..2:13): n79a => _empty_/n79a.
       |[2:15..2:16): S => _empty_/n79a.S.
       |[2:23..2:24): T => _empty_/n79a.T.
       |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
       |[3:20..3:25): Array => scala/Array.
       |[3:26..3:27): R => _empty_/n79a.S.
       |[3:29..3:30): T => _empty_/n79a.T.
       |[3:37..3:38): a <= _empty_/n79.a().
       |[4:6..4:7): o <= _empty_/n79.o.
       |[4:10..4:15): Array => scala/Array.
       |[4:16..4:17): R => _empty_/n79a.S.
       |[4:19..4:20): T => _empty_/n79a.T.
       |""".stripMargin,
  )

  synthetics(
    "renamed imports in arguments of Java annotations",
    n79,
    """|[4:10..4:15): Array => *.apply[String]
       |  apply => scala/Array.apply().
       |  String => java/lang/String#
       |[4:10..4:21): Array(R, T) => *((`macro-expandee` : ClassTag[String]))
       |  ClassTag => scala/reflect/ClassTag#
       |  String => java/lang/String#
       |""".stripMargin,
  )

  occurrences(
    "constants in a Scala classfile annotation",
    """|object n80 {
       |  final val L = 1L
       |  @SerialVersionUID(value = L) class X
       |  @SerialVersionUID(n80.L) class Y
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n80 <= _empty_/n80.
             |[1:12..1:13): L <= _empty_/n80.L.
             |[2:3..2:19): SerialVersionUID => scala/SerialVersionUID#
             |[2:19..2:19):  => scala/SerialVersionUID#`<init>`().
             |[2:20..2:25): value => scala/SerialVersionUID#`<init>`().(value)
             |[2:37..2:38): X <= _empty_/n80.X#
             |[2:38..2:38):  <= _empty_/n80.X#`<init>`().
             |[3:3..3:19): SerialVersionUID => scala/SerialVersionUID#
             |[3:19..3:19):  => scala/SerialVersionUID#`<init>`().
             |[3:20..3:23): n80 => _empty_/n80.
             |[3:24..3:25): L => _empty_/n80.L.
             |[3:33..3:34): Y <= _empty_/n80.Y#
             |[3:34..3:34):  <= _empty_/n80.Y#`<init>`().
             |""".stripMargin
      },
      """|[0:7..0:10): n80 <= _empty_/n80.
         |[1:12..1:13): L <= _empty_/n80.L.
         |[2:3..2:19): SerialVersionUID => scala/SerialVersionUID#
         |[2:19..2:19):  => scala/SerialVersionUID#`<init>`().
         |[2:20..2:25): value => scala/SerialVersionUID#`<init>`().(value)
         |[2:28..2:29): L => _empty_/n80.L.
         |[2:37..2:38): X <= _empty_/n80.X#
         |[2:38..2:38):  <= _empty_/n80.X#`<init>`().
         |[3:3..3:19): SerialVersionUID => scala/SerialVersionUID#
         |[3:19..3:19):  => scala/SerialVersionUID#`<init>`().
         |[3:20..3:23): n80 => _empty_/n80.
         |[3:24..3:25): L => _empty_/n80.L.
         |[3:33..3:34): Y <= _empty_/n80.Y#
         |[3:34..3:34):  <= _empty_/n80.Y#`<init>`().
         |""".stripMargin,
    ),
  )

  occurrences(
    "nested Java annotations in an array and references to elements",
    """|import issue1672._
       |object n81 {
       |  final val S = "a"
       |  @Inners(Array(new Inner(S), new Inner(value = "b"))) def a = 1
       |  def b(s: SuppressWarnings) = s.value
       |  def c(o: Outer) = o.value.value()
       |}
       |""".stripMargin,
    """|[0:7..0:16): issue1672 => issue1672/
       |[1:7..1:10): n81 <= _empty_/n81.
       |[2:12..2:13): S <= _empty_/n81.S.
       |[3:3..3:9): Inners => issue1672/Inners#
       |[3:10..3:15): Array => scala/Array.
       |[3:20..3:25): Inner => issue1672/Inner#
       |[3:26..3:27): S => _empty_/n81.S.
       |[3:34..3:39): Inner => issue1672/Inner#
       |[3:40..3:45): value => issue1672/Inner#value().
       |[3:59..3:60): a <= _empty_/n81.a().
       |[4:6..4:7): b <= _empty_/n81.b().
       |[4:8..4:9): s <= _empty_/n81.b().(s)
       |[4:11..4:27): SuppressWarnings => java/lang/SuppressWarnings#
       |[4:31..4:32): s => _empty_/n81.b().(s)
       |[4:33..4:38): value => java/lang/SuppressWarnings#value().
       |[5:6..5:7): c <= _empty_/n81.c().
       |[5:8..5:9): o <= _empty_/n81.c().(o)
       |[5:11..5:16): Outer => issue1672/Outer#
       |[5:20..5:21): o => _empty_/n81.c().(o)
       |[5:22..5:27): value => issue1672/Outer#value().
       |[5:28..5:33): value => issue1672/Inner#value().
       |""".stripMargin,
  )

  occurrences(
    "Java annotations in blocks of a template body",
    """|object n82 {
       |  final val S = "a"
       |  def t(n: String)(b: => Int) = b
       |  locally { @SuppressWarnings(Array(S)) def k = 1; k }
       |  t("x") { @SuppressWarnings(Array(S)) def k = 1; k }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n82 <= _empty_/n82.
       |[1:12..1:13): S <= _empty_/n82.S.
       |[2:6..2:7): t <= _empty_/n82.t().
       |[2:8..2:9): n <= _empty_/n82.t().(n)
       |[2:11..2:17): String => scala/Predef.String#
       |[2:19..2:20): b <= _empty_/n82.t().(b)
       |[2:25..2:28): Int => scala/Int#
       |[2:32..2:33): b => _empty_/n82.t().(b)
       |[3:2..3:9): locally => scala/Predef.locally().
       |[3:13..3:29): SuppressWarnings => java/lang/SuppressWarnings#
       |[3:30..3:35): Array => scala/Array.
       |[3:36..3:37): S => _empty_/n82.S.
       |[3:44..3:45): k <= local0
       |[3:51..3:52): k => local0
       |[4:2..4:3): t => _empty_/n82.t().
       |[4:12..4:28): SuppressWarnings => java/lang/SuppressWarnings#
       |[4:29..4:34): Array => scala/Array.
       |[4:35..4:36): S => _empty_/n82.S.
       |[4:43..4:44): k <= local1
       |[4:50..4:51): k => local1
       |""".stripMargin,
  )

  occurrences(
    "a polymorphic Scala annotation without type arguments",
    """|import java.io.IOException
       |object n83 {
       |  @throws(classOf[IOException]) def a = 1
       |  @throws(classOf[java.io.IOException]) def b = 1
       |}
       |""".stripMargin,
    """|[0:7..0:11): java => java/
       |[0:12..0:14): io => java/io/
       |[0:15..0:26): IOException => java/io/IOException#
       |[1:7..1:10): n83 <= _empty_/n83.
       |[2:3..2:9): throws => scala/throws#
       |[2:9..2:9):  => scala/throws#`<init>`(+1).
       |[2:10..2:17): classOf => scala/Predef.classOf().
       |[2:18..2:29): IOException => java/io/IOException#
       |[2:36..2:37): a <= _empty_/n83.a().
       |[3:3..3:9): throws => scala/throws#
       |[3:9..3:9):  => scala/throws#`<init>`(+1).
       |[3:10..3:17): classOf => scala/Predef.classOf().
       |[3:18..3:22): java => java/
       |[3:23..3:25): io => java/io/
       |[3:26..3:37): IOException => java/io/IOException#
       |[3:44..3:45): b <= _empty_/n83.b().
       |""".stripMargin,
  )

  occurrences(
    "a named argument and a type argument in Java annotations",
    """|object n84 {
       |  final val S = "a"
       |  def u: Int @SuppressWarnings(value = Array(S)) = 1
       |  @SuppressWarnings(Array[String](S)) def a = 1
       |  import issue1672._
       |  def v: Int @Outer(value = new Inner(value = S)) = 1
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n84 <= _empty_/n84.
             |[1:12..1:13): S <= _empty_/n84.S.
             |[2:6..2:7): u <= _empty_/n84.u().
             |[2:9..2:12): Int => scala/Int#
             |[2:14..2:30): SuppressWarnings => java/lang/SuppressWarnings#
             |[2:31..2:36): value => java/lang/SuppressWarnings#value().
             |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
             |[3:20..3:25): Array => scala/Array.
             |[3:26..3:32): String => scala/Predef.String#
             |[3:34..3:35): S => _empty_/n84.S.
             |[3:42..3:43): a <= _empty_/n84.a().
             |[4:9..4:18): issue1672 => issue1672/
             |[5:6..5:7): v <= _empty_/n84.v().
             |[5:9..5:12): Int => scala/Int#
             |[5:14..5:19): Outer => issue1672/Outer#
             |[5:20..5:25): value => issue1672/Outer#value().
             |[5:32..5:37): Inner => issue1672/Inner#
             |[5:38..5:43): value => issue1672/Inner#value().
             |""".stripMargin
      },
      """|[0:7..0:10): n84 <= _empty_/n84.
         |[1:12..1:13): S <= _empty_/n84.S.
         |[2:6..2:7): u <= _empty_/n84.u().
         |[2:9..2:12): Int => scala/Int#
         |[2:14..2:30): SuppressWarnings => java/lang/SuppressWarnings#
         |[2:31..2:36): value => java/lang/SuppressWarnings#value().
         |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
         |[3:20..3:25): Array => scala/Array.
         |[3:34..3:35): S => _empty_/n84.S.
         |[3:42..3:43): a <= _empty_/n84.a().
         |[4:9..4:18): issue1672 => issue1672/
         |[5:6..5:7): v <= _empty_/n84.v().
         |[5:9..5:12): Int => scala/Int#
         |[5:14..5:19): Outer => issue1672/Outer#
         |[5:20..5:25): value => issue1672/Outer#value().
         |[5:32..5:37): Inner => issue1672/Inner#
         |[5:38..5:43): value => issue1672/Inner#value().
         |""".stripMargin,
    ),
  )

  private val n85 =
    """|object n85 {
       |  final val S = "a"
       |  class C[T](x: T)
       |  @SuppressWarnings(Array(S)) def a = new C(new C(new C(1)))
       |  val b = new n85.C(new C[C[Array[String]]](new C(Array(S))))
       |}
       |""".stripMargin

  occurrences(
    "nested constructor calls beside a Java annotation",
    n85,
    """|[0:7..0:10): n85 <= _empty_/n85.
       |[1:12..1:13): S <= _empty_/n85.S.
       |[2:8..2:9): C <= _empty_/n85.C#
       |[2:10..2:11): T <= _empty_/n85.C#[T]
       |[2:12..2:12):  <= _empty_/n85.C#`<init>`().
       |[2:13..2:14): x <= _empty_/n85.C#`<init>`().(x)
       |[2:13..2:14): x <= _empty_/n85.C#x.
       |[2:16..2:17): T => _empty_/n85.C#[T]
       |[3:3..3:19): SuppressWarnings => java/lang/SuppressWarnings#
       |[3:20..3:25): Array => scala/Array.
       |[3:26..3:27): S => _empty_/n85.S.
       |[3:34..3:35): a <= _empty_/n85.a().
       |[3:42..3:43): C => _empty_/n85.C#
       |[3:43..3:43):  => _empty_/n85.C#`<init>`().
       |[3:48..3:49): C => _empty_/n85.C#
       |[3:49..3:49):  => _empty_/n85.C#`<init>`().
       |[3:54..3:55): C => _empty_/n85.C#
       |[3:55..3:55):  => _empty_/n85.C#`<init>`().
       |[4:6..4:7): b <= _empty_/n85.b.
       |[4:14..4:17): n85 => _empty_/n85.
       |[4:18..4:19): C => _empty_/n85.C#
       |[4:19..4:19):  => _empty_/n85.C#`<init>`().
       |[4:24..4:25): C => _empty_/n85.C#
       |[4:26..4:27): C => _empty_/n85.C#
       |[4:28..4:33): Array => scala/Array#
       |[4:34..4:40): String => scala/Predef.String#
       |[4:43..4:43):  => _empty_/n85.C#`<init>`().
       |[4:48..4:49): C => _empty_/n85.C#
       |[4:49..4:49):  => _empty_/n85.C#`<init>`().
       |[4:50..4:55): Array => scala/Array.
       |[4:56..4:57): S => _empty_/n85.S.
       |""".stripMargin,
  )

  synthetics(
    "nested constructor calls beside a Java annotation",
    n85,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[4:50..4:55): Array => *.apply[String]
             |  apply => scala/Array.apply().
             |  String => java/lang/String#
             |[4:50..4:58): Array(S) => *((`macro-expandee` : ClassTag[String]))
             |  ClassTag => scala/reflect/ClassTag#
             |  String => java/lang/String#
             |""".stripMargin
      },
      """|[4:50..4:55): Array => *.apply[String]
         |  apply => scala/Array.apply().
         |  String => scala/Predef.String#
         |[4:50..4:58): Array(S) => *((`macro-expandee` : ClassTag[String]))
         |  ClassTag => scala/reflect/ClassTag#
         |  String => scala/Predef.String#
         |""".stripMargin,
    ),
  )

  occurrences(
    "a Java annotation on a case class parameter",
    """|object n86 {
       |  final val S = "a"
       |  case class K(@SuppressWarnings(Array(S)) p: Int)
       |}
       |""".stripMargin,
    """|[0:7..0:10): n86 <= _empty_/n86.
       |[1:12..1:13): S <= _empty_/n86.S.
       |[2:13..2:14): K <= _empty_/n86.K#
       |[2:14..2:14):  <= _empty_/n86.K#`<init>`().
       |[2:16..2:32): SuppressWarnings => java/lang/SuppressWarnings#
       |[2:33..2:38): Array => scala/Array.
       |[2:39..2:40): S => _empty_/n86.S.
       |[2:43..2:44): p <= _empty_/n86.K#`<init>`().(p)
       |[2:43..2:44): p <= _empty_/n86.K#p.
       |[2:46..2:49): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "string interpolators on constants",
    """|object n26 {
       |  final val K = 1
       |  val a = s"a"
       |  val b = s"$K"
       |  val c = raw"a"
       |  val d = s"${K + 1}"
       |}
       |""".stripMargin,
    """|[0:7..0:10): n26 <= _empty_/n26.
       |[1:12..1:13): K <= _empty_/n26.K.
       |[2:6..2:7): a <= _empty_/n26.a.
       |[2:10..2:11): s => scala/StringContext#s().
       |[3:6..3:7): b <= _empty_/n26.b.
       |[3:10..3:11): s => scala/StringContext#s().
       |[3:13..3:14): K => _empty_/n26.K.
       |[4:6..4:7): c <= _empty_/n26.c.
       |[4:10..4:13): raw => scala/StringContext#raw().
       |[5:6..5:7): d <= _empty_/n26.d.
       |[5:10..5:11): s => scala/StringContext#s().
       |[5:14..5:15): K => _empty_/n26.K.
       |[5:16..5:17): + => scala/Int#`+`(+4).
       |""".stripMargin,
  )

  occurrences(
    "`List`, `Seq` and `Nil` through `_root_` and imports of the scala package",
    """|object n27 {
       |  val a = _root_.scala.List(1)
       |  val b = _root_.scala.Seq(1)
       |  val c = _root_.scala.Nil
       |  val d = _root_.scala.List()
       |  val e = scala.Seq()
       |  val f = scala.`package`.List(1)
       |  val g = scala.`package`.Nil
       |  object i1 { import scala.List; val a = List(1); val b = List }
       |  object i2 { import scala.Seq; val a = Seq(1); val b = Seq }
       |  object i3 { import scala.Nil; val a = Nil }
       |  object i4 { import scala._; val a = List(1); val b = Seq(1); val c = Nil }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n27 <= _empty_/n27.
             |[1:6..1:7): a <= _empty_/n27.a.
             |[1:17..1:22): scala => scala/
             |[1:23..1:27): List => scala/collection/immutable/List.
             |[2:6..2:7): b <= _empty_/n27.b.
             |[2:17..2:22): scala => scala/
             |[2:23..2:26): Seq => scala/collection/Seq.
             |[3:6..3:7): c <= _empty_/n27.c.
             |[3:17..3:22): scala => scala/
             |[3:23..3:26): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): d <= _empty_/n27.d.
             |[4:17..4:22): scala => scala/
             |[4:23..4:27): List => scala/collection/immutable/List.
             |[5:6..5:7): e <= _empty_/n27.e.
             |[5:10..5:15): scala => scala/
             |[5:16..5:19): Seq => scala/collection/Seq.
             |[6:6..6:7): f <= _empty_/n27.f.
             |[6:10..6:15): scala => scala/
             |[6:16..6:25): `package` => scala/package.
             |[6:26..6:30): List => scala/package.List.
             |[7:6..7:7): g <= _empty_/n27.g.
             |[7:10..7:15): scala => scala/
             |[7:16..7:25): `package` => scala/package.
             |[7:26..7:29): Nil => scala/package.Nil.
             |[8:9..8:11): i1 <= _empty_/n27.i1.
             |[8:21..8:26): scala => scala/
             |[8:27..8:31): List => scala/package.List#
             |[8:27..8:31): List => scala/package.List.
             |[8:37..8:38): a <= _empty_/n27.i1.a.
             |[8:41..8:45): List => scala/collection/immutable/List.
             |[8:54..8:55): b <= _empty_/n27.i1.b.
             |[8:58..8:62): List => scala/collection/immutable/List.
             |[9:9..9:11): i2 <= _empty_/n27.i2.
             |[9:21..9:26): scala => scala/
             |[9:27..9:30): Seq => scala/package.Seq#
             |[9:27..9:30): Seq => scala/package.Seq.
             |[9:36..9:37): a <= _empty_/n27.i2.a.
             |[9:40..9:43): Seq => scala/collection/Seq.
             |[9:52..9:53): b <= _empty_/n27.i2.b.
             |[9:56..9:59): Seq => scala/collection/Seq.
             |[10:9..10:11): i3 <= _empty_/n27.i3.
             |[10:21..10:26): scala => scala/
             |[10:27..10:30): Nil => scala/package.Nil.
             |[10:36..10:37): a <= _empty_/n27.i3.a.
             |[10:40..10:43): Nil => scala/collection/immutable/Nil.
             |[11:9..11:11): i4 <= _empty_/n27.i4.
             |[11:21..11:26): scala => scala/
             |[11:34..11:35): a <= _empty_/n27.i4.a.
             |[11:38..11:42): List => scala/collection/immutable/List.
             |[11:51..11:52): b <= _empty_/n27.i4.b.
             |[11:55..11:58): Seq => scala/collection/Seq.
             |[11:67..11:68): c <= _empty_/n27.i4.c.
             |[11:71..11:74): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n27 <= _empty_/n27.
         |[1:6..1:7): a <= _empty_/n27.a.
         |[1:10..1:16): _root_ => _root_/
         |[1:17..1:22): scala => scala/
         |[1:23..1:27): List => scala/package.List.
         |[2:6..2:7): b <= _empty_/n27.b.
         |[2:10..2:16): _root_ => _root_/
         |[2:17..2:22): scala => scala/
         |[2:23..2:26): Seq => scala/package.Seq.
         |[3:6..3:7): c <= _empty_/n27.c.
         |[3:10..3:16): _root_ => _root_/
         |[3:17..3:22): scala => scala/
         |[3:23..3:26): Nil => scala/package.Nil.
         |[4:6..4:7): d <= _empty_/n27.d.
         |[4:10..4:16): _root_ => _root_/
         |[4:17..4:22): scala => scala/
         |[4:23..4:27): List => scala/package.List.
         |[5:6..5:7): e <= _empty_/n27.e.
         |[5:10..5:15): scala => scala/
         |[5:16..5:19): Seq => scala/package.Seq.
         |[6:6..6:7): f <= _empty_/n27.f.
         |[6:10..6:15): scala => scala/
         |[6:16..6:25): `package` => scala/package.
         |[6:26..6:30): List => scala/package.List.
         |[7:6..7:7): g <= _empty_/n27.g.
         |[7:10..7:15): scala => scala/
         |[7:16..7:25): `package` => scala/package.
         |[7:26..7:29): Nil => scala/package.Nil.
         |[8:9..8:11): i1 <= _empty_/n27.i1.
         |[8:21..8:26): scala => scala/
         |[8:27..8:31): List => scala/package.List#
         |[8:27..8:31): List => scala/package.List.
         |[8:37..8:38): a <= _empty_/n27.i1.a.
         |[8:41..8:45): List => scala/package.List.
         |[8:54..8:55): b <= _empty_/n27.i1.b.
         |[8:58..8:62): List => scala/package.List.
         |[9:9..9:11): i2 <= _empty_/n27.i2.
         |[9:21..9:26): scala => scala/
         |[9:27..9:30): Seq => scala/package.Seq#
         |[9:27..9:30): Seq => scala/package.Seq.
         |[9:36..9:37): a <= _empty_/n27.i2.a.
         |[9:40..9:43): Seq => scala/package.Seq.
         |[9:52..9:53): b <= _empty_/n27.i2.b.
         |[9:56..9:59): Seq => scala/package.Seq.
         |[10:9..10:11): i3 <= _empty_/n27.i3.
         |[10:21..10:26): scala => scala/
         |[10:27..10:30): Nil => scala/package.Nil.
         |[10:36..10:37): a <= _empty_/n27.i3.a.
         |[10:40..10:43): Nil => scala/package.Nil.
         |[11:9..11:11): i4 <= _empty_/n27.i4.
         |[11:21..11:26): scala => scala/
         |[11:34..11:35): a <= _empty_/n27.i4.a.
         |[11:38..11:42): List => scala/package.List.
         |[11:51..11:52): b <= _empty_/n27.i4.b.
         |[11:55..11:58): Seq => scala/package.Seq.
         |[11:67..11:68): c <= _empty_/n27.i4.c.
         |[11:71..11:74): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "renamed imports of `List`, `Seq` and `Nil`",
    """|object n28 {
       |  import scala.{List => L, Seq => S, Nil => N}
       |  val a = L(1)
       |  val b = S(1)
       |  val c = N
       |  val d = L
       |  val e = L.empty[Int]
       |  val f = L()
       |  def g(xs: List[Int]) = xs match {
       |    case L(x) => x
       |    case N => 0
       |    case x :: N => x
       |    case _ => 1
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n28 <= _empty_/n28.
             |[1:9..1:14): scala => scala/
             |[1:16..1:20): List => scala/package.List#
             |[1:16..1:20): List => scala/package.List.
             |[1:27..1:30): Seq => scala/package.Seq#
             |[1:27..1:30): Seq => scala/package.Seq.
             |[1:37..1:40): Nil => scala/package.Nil.
             |[2:6..2:7): a <= _empty_/n28.a.
             |[2:10..2:11): L => scala/collection/immutable/List.
             |[3:6..3:7): b <= _empty_/n28.b.
             |[3:10..3:11): S => scala/collection/Seq.
             |[4:6..4:7): c <= _empty_/n28.c.
             |[4:10..4:11): N => scala/collection/immutable/Nil.
             |[5:6..5:7): d <= _empty_/n28.d.
             |[5:10..5:11): L => scala/collection/immutable/List.
             |[6:6..6:7): e <= _empty_/n28.e.
             |[6:10..6:11): L => scala/collection/immutable/List.
             |[6:12..6:17): empty => scala/collection/immutable/List.empty().
             |[6:18..6:21): Int => scala/Int#
             |[7:6..7:7): f <= _empty_/n28.f.
             |[7:10..7:11): L => scala/collection/immutable/List.
             |[8:6..8:7): g <= _empty_/n28.g().
             |[8:8..8:10): xs <= _empty_/n28.g().(xs)
             |[8:12..8:16): List => scala/package.List#
             |[8:17..8:20): Int => scala/Int#
             |[8:25..8:27): xs => _empty_/n28.g().(xs)
             |[9:9..9:10): L => scala/collection/immutable/List.
             |[9:11..9:12): x <= local0
             |[9:17..9:18): x => local0
             |[10:9..10:10): N => scala/collection/immutable/Nil.
             |[11:9..11:10): x <= local1
             |[11:11..11:13): :: => scala/package.`::`.
             |[11:14..11:15): N => scala/collection/immutable/Nil.
             |[11:19..11:20): x => local1
             |""".stripMargin
      },
      """|[0:7..0:10): n28 <= _empty_/n28.
         |[1:9..1:14): scala => scala/
         |[1:16..1:20): List => scala/package.List#
         |[1:16..1:20): List => scala/package.List.
         |[1:27..1:30): Seq => scala/package.Seq#
         |[1:27..1:30): Seq => scala/package.Seq.
         |[1:37..1:40): Nil => scala/package.Nil.
         |[2:6..2:7): a <= _empty_/n28.a.
         |[2:10..2:11): L => scala/package.List.
         |[3:6..3:7): b <= _empty_/n28.b.
         |[3:10..3:11): S => scala/package.Seq.
         |[4:6..4:7): c <= _empty_/n28.c.
         |[4:10..4:11): N => scala/package.Nil.
         |[5:6..5:7): d <= _empty_/n28.d.
         |[5:10..5:11): L => scala/package.List.
         |[6:6..6:7): e <= _empty_/n28.e.
         |[6:10..6:11): L => scala/package.List.
         |[6:12..6:17): empty => scala/collection/immutable/List.empty().
         |[6:18..6:21): Int => scala/Int#
         |[7:6..7:7): f <= _empty_/n28.f.
         |[7:10..7:11): L => scala/package.List.
         |[8:6..8:7): g <= _empty_/n28.g().
         |[8:8..8:10): xs <= _empty_/n28.g().(xs)
         |[8:12..8:16): List => scala/package.List#
         |[8:17..8:20): Int => scala/Int#
         |[8:25..8:27): xs => _empty_/n28.g().(xs)
         |[9:9..9:10): L => scala/package.List.
         |[9:11..9:12): x <= local0
         |[9:17..9:18): x => local0
         |[10:9..10:10): N => scala/package.Nil.
         |[11:9..11:10): x <= local1
         |[11:11..11:13): :: => scala/package.`::`.
         |[11:14..11:15): N => scala/package.Nil.
         |[11:19..11:20): x => local1
         |""".stripMargin,
    ),
  )

  occurrences(
    "`List`, `Seq` and `Nil` through their own objects",
    """|object n29 {
       |  val a = scala.collection.immutable.List(1)
       |  val b = scala.collection.Seq(1)
       |  val c = scala.collection.immutable.List.empty[Int]
       |  object i1 {
       |    import scala.collection.immutable.{List, Nil}
       |    import scala.collection.Seq
       |    val a = List(1)
       |    val b = Seq(1)
       |    val c = Nil
       |    val d = List.empty[Int]
       |    def f(xs: List[Int]) = xs match { case List(x) => x; case Nil => 0; case _ => 1 }
       |  }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n29 <= _empty_/n29.
       |[1:6..1:7): a <= _empty_/n29.a.
       |[1:10..1:15): scala => scala/
       |[1:16..1:26): collection => scala/collection/
       |[1:27..1:36): immutable => scala/collection/immutable/
       |[1:37..1:41): List => scala/collection/immutable/List.
       |[2:6..2:7): b <= _empty_/n29.b.
       |[2:10..2:15): scala => scala/
       |[2:16..2:26): collection => scala/collection/
       |[2:27..2:30): Seq => scala/collection/Seq.
       |[3:6..3:7): c <= _empty_/n29.c.
       |[3:10..3:15): scala => scala/
       |[3:16..3:26): collection => scala/collection/
       |[3:27..3:36): immutable => scala/collection/immutable/
       |[3:37..3:41): List => scala/collection/immutable/List.
       |[3:42..3:47): empty => scala/collection/immutable/List.empty().
       |[3:48..3:51): Int => scala/Int#
       |[4:9..4:11): i1 <= _empty_/n29.i1.
       |[5:11..5:16): scala => scala/
       |[5:17..5:27): collection => scala/collection/
       |[5:28..5:37): immutable => scala/collection/immutable/
       |[5:39..5:43): List => scala/collection/immutable/List#
       |[5:39..5:43): List => scala/collection/immutable/List.
       |[5:45..5:48): Nil => scala/collection/immutable/Nil.
       |[6:11..6:16): scala => scala/
       |[6:17..6:27): collection => scala/collection/
       |[6:28..6:31): Seq => scala/collection/Seq#
       |[6:28..6:31): Seq => scala/collection/Seq.
       |[7:8..7:9): a <= _empty_/n29.i1.a.
       |[7:12..7:16): List => scala/collection/immutable/List.
       |[8:8..8:9): b <= _empty_/n29.i1.b.
       |[8:12..8:15): Seq => scala/collection/Seq.
       |[9:8..9:9): c <= _empty_/n29.i1.c.
       |[9:12..9:15): Nil => scala/collection/immutable/Nil.
       |[10:8..10:9): d <= _empty_/n29.i1.d.
       |[10:12..10:16): List => scala/collection/immutable/List.
       |[10:17..10:22): empty => scala/collection/immutable/List.empty().
       |[10:23..10:26): Int => scala/Int#
       |[11:8..11:9): f <= _empty_/n29.i1.f().
       |[11:10..11:12): xs <= _empty_/n29.i1.f().(xs)
       |[11:14..11:18): List => scala/collection/immutable/List#
       |[11:19..11:22): Int => scala/Int#
       |[11:27..11:29): xs => _empty_/n29.i1.f().(xs)
       |[11:43..11:47): List => scala/collection/immutable/List.
       |[11:48..11:49): x <= local0
       |[11:54..11:55): x => local0
       |[11:62..11:65): Nil => scala/collection/immutable/Nil.
       |""".stripMargin,
  )

  occurrences(
    "user objects named `List`, `Seq` and `Nil`",
    """|object n30 {
       |  object List { def apply(i: Int) = i; def empty = 0; def unapply(i: Int) = Some(i) }
       |  object Seq { def apply(i: Int) = i }
       |  object Nil
       |  val a = List(1)
       |  val b = Seq(1)
       |  val c = Nil
       |  val d = List.empty
       |  val e = List
       |  def f(i: Int) = i match { case List(x) => x }
       |  def g(x: Any) = x match { case Nil => 0; case _ => 1 }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n30 <= _empty_/n30.
       |[1:9..1:13): List <= _empty_/n30.List.
       |[1:20..1:25): apply <= _empty_/n30.List.apply().
       |[1:26..1:27): i <= _empty_/n30.List.apply().(i)
       |[1:29..1:32): Int => scala/Int#
       |[1:36..1:37): i => _empty_/n30.List.apply().(i)
       |[1:43..1:48): empty <= _empty_/n30.List.empty().
       |[1:58..1:65): unapply <= _empty_/n30.List.unapply().
       |[1:66..1:67): i <= _empty_/n30.List.unapply().(i)
       |[1:69..1:72): Int => scala/Int#
       |[1:76..1:80): Some => scala/Some.
       |[1:81..1:82): i => _empty_/n30.List.unapply().(i)
       |[2:9..2:12): Seq <= _empty_/n30.Seq.
       |[2:19..2:24): apply <= _empty_/n30.Seq.apply().
       |[2:25..2:26): i <= _empty_/n30.Seq.apply().(i)
       |[2:28..2:31): Int => scala/Int#
       |[2:35..2:36): i => _empty_/n30.Seq.apply().(i)
       |[3:9..3:12): Nil <= _empty_/n30.Nil.
       |[4:6..4:7): a <= _empty_/n30.a.
       |[4:10..4:14): List => _empty_/n30.List.
       |[5:6..5:7): b <= _empty_/n30.b.
       |[5:10..5:13): Seq => _empty_/n30.Seq.
       |[6:6..6:7): c <= _empty_/n30.c.
       |[6:10..6:13): Nil => _empty_/n30.Nil.
       |[7:6..7:7): d <= _empty_/n30.d.
       |[7:10..7:14): List => _empty_/n30.List.
       |[7:15..7:20): empty => _empty_/n30.List.empty().
       |[8:6..8:7): e <= _empty_/n30.e.
       |[8:10..8:14): List => _empty_/n30.List.
       |[9:6..9:7): f <= _empty_/n30.f().
       |[9:8..9:9): i <= _empty_/n30.f().(i)
       |[9:11..9:14): Int => scala/Int#
       |[9:18..9:19): i => _empty_/n30.f().(i)
       |[9:33..9:37): List => _empty_/n30.List.
       |[9:38..9:39): x <= local0
       |[9:44..9:45): x => local0
       |[10:6..10:7): g <= _empty_/n30.g().
       |[10:8..10:9): x <= _empty_/n30.g().(x)
       |[10:11..10:14): Any => scala/Any#
       |[10:18..10:19): x => _empty_/n30.g().(x)
       |[10:33..10:36): Nil => _empty_/n30.Nil.
       |""".stripMargin,
  )

  occurrences(
    "members of `List`, `Seq` and `Nil`",
    """|object n31 {
       |  val a = Seq.empty[Int]
       |  val b = Nil.length
       |  val c = scala.List.empty[Int]
       |  val d = List.fill(1)(1)
       |  val e = Seq.apply(1)
       |  val f = List.apply(1)
       |  val g = 1 :: Nil
       |  val h = Nil.::(1)
       |  val i = scala.Nil.isEmpty
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n31 <= _empty_/n31.
             |[1:6..1:7): a <= _empty_/n31.a.
             |[1:10..1:13): Seq => scala/collection/Seq.
             |[1:14..1:19): empty => scala/collection/generic/GenericCompanion#empty().
             |[1:20..1:23): Int => scala/Int#
             |[2:6..2:7): b <= _empty_/n31.b.
             |[2:10..2:13): Nil => scala/collection/immutable/Nil.
             |[2:14..2:20): length => scala/collection/LinearSeqOptimized#length().
             |[3:6..3:7): c <= _empty_/n31.c.
             |[3:10..3:15): scala => scala/
             |[3:16..3:20): List => scala/collection/immutable/List.
             |[3:21..3:26): empty => scala/collection/immutable/List.empty().
             |[3:27..3:30): Int => scala/Int#
             |[4:6..4:7): d <= _empty_/n31.d.
             |[4:10..4:14): List => scala/collection/immutable/List.
             |[4:15..4:19): fill => scala/collection/generic/GenTraversableFactory#fill().
             |[5:6..5:7): e <= _empty_/n31.e.
             |[5:10..5:13): Seq => scala/collection/Seq.
             |[5:14..5:19): apply => scala/collection/generic/GenericCompanion#apply().
             |[6:6..6:7): f <= _empty_/n31.f.
             |[6:10..6:14): List => scala/collection/immutable/List.
             |[6:15..6:20): apply => scala/collection/immutable/List.apply().
             |[7:6..7:7): g <= _empty_/n31.g.
             |[7:12..7:14): :: => scala/collection/immutable/List#`::`().
             |[7:15..7:18): Nil => scala/collection/immutable/Nil.
             |[8:6..8:7): h <= _empty_/n31.h.
             |[8:10..8:13): Nil => scala/collection/immutable/Nil.
             |[8:14..8:16): :: => scala/collection/immutable/List#`::`().
             |[9:6..9:7): i <= _empty_/n31.i.
             |[9:10..9:15): scala => scala/
             |[9:16..9:19): Nil => scala/collection/immutable/Nil.
             |[9:20..9:27): isEmpty => scala/collection/immutable/Nil.isEmpty().
             |""".stripMargin
      },
      """|[0:7..0:10): n31 <= _empty_/n31.
         |[1:6..1:7): a <= _empty_/n31.a.
         |[1:10..1:13): Seq => scala/package.Seq.
         |[1:14..1:19): empty => scala/collection/SeqFactory.Delegate#empty().
         |[1:20..1:23): Int => scala/Int#
         |[2:6..2:7): b <= _empty_/n31.b.
         |[2:10..2:13): Nil => scala/package.Nil.
         |[2:14..2:20): length => scala/collection/immutable/List#length().
         |[3:6..3:7): c <= _empty_/n31.c.
         |[3:10..3:15): scala => scala/
         |[3:16..3:20): List => scala/package.List.
         |[3:21..3:26): empty => scala/collection/immutable/List.empty().
         |[3:27..3:30): Int => scala/Int#
         |[4:6..4:7): d <= _empty_/n31.d.
         |[4:10..4:14): List => scala/package.List.
         |[4:15..4:19): fill => scala/collection/StrictOptimizedSeqFactory#fill().
         |[5:6..5:7): e <= _empty_/n31.e.
         |[5:10..5:13): Seq => scala/package.Seq.
         |[5:14..5:19): apply => scala/collection/SeqFactory.Delegate#apply().
         |[6:6..6:7): f <= _empty_/n31.f.
         |[6:10..6:14): List => scala/package.List.
         |[6:15..6:20): apply => scala/collection/IterableFactory#apply().
         |[7:6..7:7): g <= _empty_/n31.g.
         |[7:12..7:14): :: => scala/collection/immutable/List#`::`().
         |[7:15..7:18): Nil => scala/package.Nil.
         |[8:6..8:7): h <= _empty_/n31.h.
         |[8:10..8:13): Nil => scala/package.Nil.
         |[8:14..8:16): :: => scala/collection/immutable/List#`::`().
         |[9:6..9:7): i <= _empty_/n31.i.
         |[9:10..9:15): scala => scala/
         |[9:16..9:19): Nil => scala/package.Nil.
         |[9:20..9:27): isEmpty => scala/collection/immutable/List#isEmpty().
         |""".stripMargin,
    ),
  )

  occurrences(
    "patterns on `List`, `Seq` and `Nil`",
    """|object n32 {
       |  def f(xs: List[Int]) = xs match {
       |    case List(x) => x
       |    case Nil => 0
       |    case h :: Nil => h
       |    case scala.List(x, _) => x
       |    case _ :: scala.Nil => 1
       |    case scala.Nil => 2
       |    case _ => 3
       |  }
       |  def g(xs: Seq[Int]) = xs match {
       |    case Seq(x) => x
       |    case scala.Seq(x, _) => x
       |    case Seq() => 0
       |    case _ => 1
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n32 <= _empty_/n32.
             |[1:6..1:7): f <= _empty_/n32.f().
             |[1:8..1:10): xs <= _empty_/n32.f().(xs)
             |[1:12..1:16): List => scala/package.List#
             |[1:17..1:20): Int => scala/Int#
             |[1:25..1:27): xs => _empty_/n32.f().(xs)
             |[2:9..2:13): List => scala/collection/immutable/List.
             |[2:14..2:15): x <= local0
             |[2:20..2:21): x => local0
             |[3:9..3:12): Nil => scala/collection/immutable/Nil.
             |[4:9..4:10): h <= local1
             |[4:11..4:13): :: => scala/package.`::`.
             |[4:14..4:17): Nil => scala/collection/immutable/Nil.
             |[4:21..4:22): h => local1
             |[5:9..5:14): scala => scala/
             |[5:15..5:19): List => scala/collection/immutable/List.
             |[5:20..5:21): x <= local2
             |[5:29..5:30): x => local2
             |[6:11..6:13): :: => scala/package.`::`.
             |[6:14..6:19): scala => scala/
             |[6:20..6:23): Nil => scala/collection/immutable/Nil.
             |[7:9..7:14): scala => scala/
             |[7:15..7:18): Nil => scala/collection/immutable/Nil.
             |[10:6..10:7): g <= _empty_/n32.g().
             |[10:8..10:10): xs <= _empty_/n32.g().(xs)
             |[10:12..10:15): Seq => scala/package.Seq#
             |[10:16..10:19): Int => scala/Int#
             |[10:24..10:26): xs => _empty_/n32.g().(xs)
             |[11:9..11:12): Seq => scala/collection/Seq.
             |[11:13..11:14): x <= local3
             |[11:19..11:20): x => local3
             |[12:9..12:14): scala => scala/
             |[12:15..12:18): Seq => scala/collection/Seq.
             |[12:19..12:20): x <= local4
             |[12:28..12:29): x => local4
             |[13:9..13:12): Seq => scala/collection/Seq.
             |""".stripMargin
      },
      """|[0:7..0:10): n32 <= _empty_/n32.
         |[1:6..1:7): f <= _empty_/n32.f().
         |[1:8..1:10): xs <= _empty_/n32.f().(xs)
         |[1:12..1:16): List => scala/package.List#
         |[1:17..1:20): Int => scala/Int#
         |[1:25..1:27): xs => _empty_/n32.f().(xs)
         |[2:9..2:13): List => scala/package.List.
         |[2:14..2:15): x <= local0
         |[2:20..2:21): x => local0
         |[3:9..3:12): Nil => scala/package.Nil.
         |[4:9..4:10): h <= local1
         |[4:11..4:13): :: => scala/package.`::`.
         |[4:14..4:17): Nil => scala/package.Nil.
         |[4:21..4:22): h => local1
         |[5:9..5:14): scala => scala/
         |[5:15..5:19): List => scala/package.List.
         |[5:20..5:21): x <= local2
         |[5:29..5:30): x => local2
         |[6:11..6:13): :: => scala/package.`::`.
         |[6:14..6:19): scala => scala/
         |[6:20..6:23): Nil => scala/package.Nil.
         |[7:9..7:14): scala => scala/
         |[7:15..7:18): Nil => scala/package.Nil.
         |[10:6..10:7): g <= _empty_/n32.g().
         |[10:8..10:10): xs <= _empty_/n32.g().(xs)
         |[10:12..10:15): Seq => scala/package.Seq#
         |[10:16..10:19): Int => scala/Int#
         |[10:24..10:26): xs => _empty_/n32.g().(xs)
         |[11:9..11:12): Seq => scala/package.Seq.
         |[11:13..11:14): x <= local3
         |[11:19..11:20): x => local3
         |[12:9..12:14): scala => scala/
         |[12:15..12:18): Seq => scala/package.Seq.
         |[12:19..12:20): x <= local4
         |[12:28..12:29): x => local4
         |[13:9..13:12): Seq => scala/package.Seq.
         |""".stripMargin,
    ),
  )

  occurrences(
    "`List`, `Seq` and `Nil` in types",
    """|object n33 {
       |  val a: List.type = List
       |  val b: Seq.type = Seq
       |  val c: Nil.type = Nil
       |  val d: scala.Nil.type = scala.Nil
       |  val e: List[Nil.type] = Nil :: Nil
       |  val f = classOf[Seq[Nil.type]]
       |  val g = implicitly[List.type =:= List.type]
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n33 <= _empty_/n33.
             |[1:6..1:7): a <= _empty_/n33.a.
             |[1:9..1:13): List => scala/collection/immutable/List.
             |[1:21..1:25): List => scala/collection/immutable/List.
             |[2:6..2:7): b <= _empty_/n33.b.
             |[2:9..2:12): Seq => scala/collection/Seq.
             |[2:20..2:23): Seq => scala/collection/Seq.
             |[3:6..3:7): c <= _empty_/n33.c.
             |[3:9..3:12): Nil => scala/collection/immutable/Nil.
             |[3:20..3:23): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): d <= _empty_/n33.d.
             |[4:9..4:14): scala => scala/
             |[4:15..4:18): Nil => scala/collection/immutable/Nil.
             |[4:26..4:31): scala => scala/
             |[4:32..4:35): Nil => scala/collection/immutable/Nil.
             |[5:6..5:7): e <= _empty_/n33.e.
             |[5:9..5:13): List => scala/package.List#
             |[5:14..5:17): Nil => scala/collection/immutable/Nil.
             |[5:26..5:29): Nil => scala/collection/immutable/Nil.
             |[5:30..5:32): :: => scala/collection/immutable/List#`::`().
             |[5:33..5:36): Nil => scala/collection/immutable/Nil.
             |[6:6..6:7): f <= _empty_/n33.f.
             |[6:10..6:17): classOf => scala/Predef.classOf().
             |[6:18..6:21): Seq => scala/package.Seq#
             |[6:22..6:25): Nil => scala/collection/immutable/Nil.
             |[7:6..7:7): g <= _empty_/n33.g.
             |[7:10..7:20): implicitly => scala/Predef.implicitly().
             |[7:21..7:25): List => scala/collection/immutable/List.
             |[7:31..7:34): =:= => scala/Predef.`=:=`#
             |[7:35..7:39): List => scala/collection/immutable/List.
             |""".stripMargin
      },
      """|[0:7..0:10): n33 <= _empty_/n33.
         |[1:6..1:7): a <= _empty_/n33.a.
         |[1:9..1:13): List => scala/package.List.
         |[1:21..1:25): List => scala/package.List.
         |[2:6..2:7): b <= _empty_/n33.b.
         |[2:9..2:12): Seq => scala/package.Seq.
         |[2:20..2:23): Seq => scala/package.Seq.
         |[3:6..3:7): c <= _empty_/n33.c.
         |[3:9..3:12): Nil => scala/package.Nil.
         |[3:20..3:23): Nil => scala/package.Nil.
         |[4:6..4:7): d <= _empty_/n33.d.
         |[4:9..4:14): scala => scala/
         |[4:15..4:18): Nil => scala/package.Nil.
         |[4:26..4:31): scala => scala/
         |[4:32..4:35): Nil => scala/package.Nil.
         |[5:6..5:7): e <= _empty_/n33.e.
         |[5:9..5:13): List => scala/package.List#
         |[5:14..5:17): Nil => scala/package.Nil.
         |[5:26..5:29): Nil => scala/package.Nil.
         |[5:30..5:32): :: => scala/collection/immutable/List#`::`().
         |[5:33..5:36): Nil => scala/package.Nil.
         |[6:6..6:7): f <= _empty_/n33.f.
         |[6:10..6:17): classOf => scala/Predef.classOf().
         |[6:18..6:21): Seq => scala/package.Seq#
         |[6:22..6:25): Nil => scala/package.Nil.
         |[7:6..7:7): g <= _empty_/n33.g.
         |[7:10..7:20): implicitly => scala/Predef.implicitly().
         |[7:21..7:25): List => scala/package.List.
         |[7:31..7:34): =:= => scala/`=:=`#
         |[7:35..7:39): List => scala/package.List.
         |""".stripMargin,
    ),
  )

  occurrences(
    "`List`, `Seq` and `Nil` in types without a tree",
    """|object n34 {
       |  trait F[A, B]
       |  val a = classOf[Seq[List.type]]
       |  val b = classOf[Seq[scala.Nil.type]]
       |  def c[A: ({ type L[X] = F[Nil.type, X] })#L] = 1
       |  def d[A <: Nil.type] = 1
       |  val e: { def x: Nil.type } = null
       |  trait E { this: Nil.type => }
       |  val f: PartialFunction[Nil.type, Int] = { case n: Nil.type => 1 }
       |  val g = (n: Nil.type) => n
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n34 <= _empty_/n34.
             |[1:8..1:9): F <= _empty_/n34.F#
             |[1:10..1:11): A <= _empty_/n34.F#[A]
             |[1:13..1:14): B <= _empty_/n34.F#[B]
             |[2:6..2:7): a <= _empty_/n34.a.
             |[2:10..2:17): classOf => scala/Predef.classOf().
             |[2:18..2:21): Seq => scala/package.Seq#
             |[2:22..2:26): List => scala/collection/immutable/List.
             |[3:6..3:7): b <= _empty_/n34.b.
             |[3:10..3:17): classOf => scala/Predef.classOf().
             |[3:18..3:21): Seq => scala/package.Seq#
             |[3:22..3:27): scala => scala/
             |[3:28..3:31): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): c <= _empty_/n34.c().
             |[4:8..4:9): A <= _empty_/n34.c().[A]
             |[4:11..4:11):  <= _empty_/n34.c().(evidence$1)
             |[4:19..4:20): L <= local0
             |[4:21..4:22): X <= local1
             |[4:26..4:27): F => _empty_/n34.F#
             |[4:28..4:31): Nil => scala/collection/immutable/Nil.
             |[4:38..4:39): X => local1
             |[4:44..4:45): L => local0
             |[5:6..5:7): d <= _empty_/n34.d().
             |[5:8..5:9): A <= _empty_/n34.d().[A]
             |[5:13..5:16): Nil => scala/collection/immutable/Nil.
             |[6:6..6:7): e <= _empty_/n34.e.
             |[6:15..6:16): x <= local2
             |[6:18..6:21): Nil => scala/collection/immutable/Nil.
             |[7:8..7:9): E <= _empty_/n34.E#
             |[7:18..7:21): Nil => scala/collection/immutable/Nil.
             |[8:6..8:7): f <= _empty_/n34.f.
             |[8:9..8:24): PartialFunction => scala/PartialFunction#
             |[8:25..8:28): Nil => scala/collection/immutable/Nil.
             |[8:35..8:38): Int => scala/Int#
             |[8:42..8:42):  <= local3
             |[8:49..8:50): n <= local10
             |[8:52..8:55): Nil => scala/collection/immutable/Nil.
             |[9:6..9:7): g <= _empty_/n34.g.
             |[9:11..9:12): n <= local12
             |[9:14..9:17): Nil => scala/collection/immutable/Nil.
             |[9:27..9:28): n => local12
             |""".stripMargin
      },
      """|[0:7..0:10): n34 <= _empty_/n34.
         |[1:8..1:9): F <= _empty_/n34.F#
         |[1:10..1:11): A <= _empty_/n34.F#[A]
         |[1:13..1:14): B <= _empty_/n34.F#[B]
         |[2:6..2:7): a <= _empty_/n34.a.
         |[2:10..2:17): classOf => scala/Predef.classOf().
         |[2:18..2:21): Seq => scala/package.Seq#
         |[2:22..2:26): List => scala/package.List.
         |[3:6..3:7): b <= _empty_/n34.b.
         |[3:10..3:17): classOf => scala/Predef.classOf().
         |[3:18..3:21): Seq => scala/package.Seq#
         |[3:22..3:27): scala => scala/
         |[3:28..3:31): Nil => scala/package.Nil.
         |[4:6..4:7): c <= _empty_/n34.c().
         |[4:8..4:9): A <= _empty_/n34.c().[A]
         |[4:11..4:11):  <= _empty_/n34.c().(evidence$1)
         |[4:19..4:20): L <= local0
         |[4:21..4:22): X <= local1
         |[4:26..4:27): F => _empty_/n34.F#
         |[4:28..4:31): Nil => scala/package.Nil.
         |[4:38..4:39): X => local1
         |[4:44..4:45): L => local0
         |[5:6..5:7): d <= _empty_/n34.d().
         |[5:8..5:9): A <= _empty_/n34.d().[A]
         |[5:13..5:16): Nil => scala/package.Nil.
         |[6:6..6:7): e <= _empty_/n34.e.
         |[6:15..6:16): x <= local2
         |[6:18..6:21): Nil => scala/package.Nil.
         |[7:8..7:9): E <= _empty_/n34.E#
         |[7:18..7:21): Nil => scala/package.Nil.
         |[8:6..8:7): f <= _empty_/n34.f.
         |[8:9..8:24): PartialFunction => scala/PartialFunction#
         |[8:25..8:28): Nil => scala/package.Nil.
         |[8:35..8:38): Int => scala/Int#
         |[8:42..8:42):  <= local3
         |[8:49..8:50): n <= local10
         |[8:52..8:55): Nil => scala/package.Nil.
         |[9:6..9:7): g <= _empty_/n34.g.
         |[9:11..9:12): n <= local12
         |[9:14..9:17): Nil => scala/package.Nil.
         |[9:27..9:28): n => local12
         |""".stripMargin,
    ),
  )

  if (!ScalaVersion.is212) occurrences(
    "`List`, `Seq` and `Nil` through a renamed scala package",
    """|object n35 {
       |  import _root_.{scala => s}
       |  val a = s.List(1)
       |  val b = s.Seq(1)
       |  val c = s.Nil
       |  val d = s.List.empty[Int]
       |}
       |""".stripMargin,
    """|[0:7..0:10): n35 <= _empty_/n35.
       |[1:9..1:15): _root_ => _root_/
       |[1:17..1:22): scala => scala/
       |[2:6..2:7): a <= _empty_/n35.a.
       |[2:10..2:11): s => scala/
       |[2:12..2:16): List => scala/package.List.
       |[3:6..3:7): b <= _empty_/n35.b.
       |[3:10..3:11): s => scala/
       |[3:12..3:15): Seq => scala/package.Seq.
       |[4:6..4:7): c <= _empty_/n35.c.
       |[4:10..4:11): s => scala/
       |[4:12..4:15): Nil => scala/package.Nil.
       |[5:6..5:7): d <= _empty_/n35.d.
       |[5:10..5:11): s => scala/
       |[5:12..5:16): List => scala/package.List.
       |[5:17..5:22): empty => scala/collection/immutable/List.empty().
       |[5:23..5:26): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "backquoted `List`, `Seq` and `Nil`",
    """|object n36 {
       |  val a = `List`(1)
       |  val b = `Seq`(1)
       |  val c = `Nil`
       |  val d = scala.`Nil`
       |  val e = scala.`List`(1)
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n36 <= _empty_/n36.
             |[1:6..1:7): a <= _empty_/n36.a.
             |[1:10..1:16): `List` => scala/collection/immutable/List.
             |[2:6..2:7): b <= _empty_/n36.b.
             |[2:10..2:15): `Seq` => scala/collection/Seq.
             |[3:6..3:7): c <= _empty_/n36.c.
             |[3:10..3:15): `Nil` => scala/collection/immutable/Nil.
             |[4:6..4:7): d <= _empty_/n36.d.
             |[4:10..4:15): scala => scala/
             |[4:16..4:21): `Nil` => scala/collection/immutable/Nil.
             |[5:6..5:7): e <= _empty_/n36.e.
             |[5:10..5:15): scala => scala/
             |[5:16..5:22): `List` => scala/collection/immutable/List.
             |""".stripMargin
      },
      """|[0:7..0:10): n36 <= _empty_/n36.
         |[1:6..1:7): a <= _empty_/n36.a.
         |[1:10..1:16): `List` => scala/package.List.
         |[2:6..2:7): b <= _empty_/n36.b.
         |[2:10..2:15): `Seq` => scala/package.Seq.
         |[3:6..3:7): c <= _empty_/n36.c.
         |[3:10..3:15): `Nil` => scala/package.Nil.
         |[4:6..4:7): d <= _empty_/n36.d.
         |[4:10..4:15): scala => scala/
         |[4:16..4:21): `Nil` => scala/package.Nil.
         |[5:6..5:7): e <= _empty_/n36.e.
         |[5:10..5:15): scala => scala/
         |[5:16..5:22): `List` => scala/package.List.
         |""".stripMargin,
    ),
  )

  occurrences(
    "`List`, `Seq` and `Nil` inside package scala",
    """|package scala
       |object n37 {
       |  val a = List(1)
       |  val b = Seq(1)
       |  val c = Nil
       |  val d = scala.List(1)
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:8..0:13): scala <= scala/
             |[1:7..1:10): n37 <= scala/n37.
             |[2:6..2:7): a <= scala/n37.a.
             |[2:10..2:14): List => scala/collection/immutable/List.
             |[3:6..3:7): b <= scala/n37.b.
             |[3:10..3:13): Seq => scala/collection/Seq.
             |[4:6..4:7): c <= scala/n37.c.
             |[4:10..4:13): Nil => scala/collection/immutable/Nil.
             |[5:6..5:7): d <= scala/n37.d.
             |[5:10..5:15): scala => scala/
             |[5:16..5:20): List => scala/collection/immutable/List.
             |""".stripMargin
      },
      """|[0:8..0:13): scala <= scala/
         |[1:7..1:10): n37 <= scala/n37.
         |[2:6..2:7): a <= scala/n37.a.
         |[2:10..2:14): List => scala/package.List.
         |[3:6..3:7): b <= scala/n37.b.
         |[3:10..3:13): Seq => scala/package.Seq.
         |[4:6..4:7): c <= scala/n37.c.
         |[4:10..4:13): Nil => scala/package.Nil.
         |[5:6..5:7): d <= scala/n37.d.
         |[5:10..5:15): scala => scala/
         |[5:16..5:20): List => scala/package.List.
         |""".stripMargin,
    ),
  )

  occurrences(
    "renamed `List`, `Seq` and `Nil` in nested scopes",
    """|object n38 {
       |  import scala.{List => L, Seq => S, Nil => N}
       |  object i1 { val a = L(1); val b = S(1); val c = N }
       |  def f = { val a = L(1); { val b = N; b } }
       |  class C { import scala.{List => M}; def g = { val a = M(1); a } }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n38 <= _empty_/n38.
             |[1:9..1:14): scala => scala/
             |[1:16..1:20): List => scala/package.List#
             |[1:16..1:20): List => scala/package.List.
             |[1:27..1:30): Seq => scala/package.Seq#
             |[1:27..1:30): Seq => scala/package.Seq.
             |[1:37..1:40): Nil => scala/package.Nil.
             |[2:9..2:11): i1 <= _empty_/n38.i1.
             |[2:18..2:19): a <= _empty_/n38.i1.a.
             |[2:22..2:23): L => scala/collection/immutable/List.
             |[2:32..2:33): b <= _empty_/n38.i1.b.
             |[2:36..2:37): S => scala/collection/Seq.
             |[2:46..2:47): c <= _empty_/n38.i1.c.
             |[2:50..2:51): N => scala/collection/immutable/Nil.
             |[3:6..3:7): f <= _empty_/n38.f().
             |[3:16..3:17): a <= local0
             |[3:20..3:21): L => scala/collection/immutable/List.
             |[3:32..3:33): b <= local1
             |[3:36..3:37): N => scala/collection/immutable/Nil.
             |[3:39..3:40): b => local1
             |[4:8..4:9): C <= _empty_/n38.C#
             |[4:10..4:10):  <= _empty_/n38.C#`<init>`().
             |[4:19..4:24): scala => scala/
             |[4:26..4:30): List => scala/package.List#
             |[4:26..4:30): List => scala/package.List.
             |[4:42..4:43): g <= _empty_/n38.C#g().
             |[4:52..4:53): a <= local2
             |[4:56..4:57): M => scala/collection/immutable/List.
             |[4:62..4:63): a => local2
             |""".stripMargin
      },
      """|[0:7..0:10): n38 <= _empty_/n38.
         |[1:9..1:14): scala => scala/
         |[1:16..1:20): List => scala/package.List#
         |[1:16..1:20): List => scala/package.List.
         |[1:27..1:30): Seq => scala/package.Seq#
         |[1:27..1:30): Seq => scala/package.Seq.
         |[1:37..1:40): Nil => scala/package.Nil.
         |[2:9..2:11): i1 <= _empty_/n38.i1.
         |[2:18..2:19): a <= _empty_/n38.i1.a.
         |[2:22..2:23): L => scala/package.List.
         |[2:32..2:33): b <= _empty_/n38.i1.b.
         |[2:36..2:37): S => scala/package.Seq.
         |[2:46..2:47): c <= _empty_/n38.i1.c.
         |[2:50..2:51): N => scala/package.Nil.
         |[3:6..3:7): f <= _empty_/n38.f().
         |[3:16..3:17): a <= local0
         |[3:20..3:21): L => scala/package.List.
         |[3:32..3:33): b <= local1
         |[3:36..3:37): N => scala/package.Nil.
         |[3:39..3:40): b => local1
         |[4:8..4:9): C <= _empty_/n38.C#
         |[4:10..4:10):  <= _empty_/n38.C#`<init>`().
         |[4:19..4:24): scala => scala/
         |[4:26..4:30): List => scala/package.List#
         |[4:26..4:30): List => scala/package.List.
         |[4:42..4:43): g <= _empty_/n38.C#g().
         |[4:52..4:53): a <= local2
         |[4:56..4:57): M => scala/package.List.
         |[4:62..4:63): a => local2
         |""".stripMargin,
    ),
  )

  occurrences(
    "imports from `List`, `Seq` and `Nil`",
    """|object n39 {
       |  object i1 { import List.empty; val a = empty[Int] }
       |  object i2 { import scala.Seq._; val a = fill(1)(0) }
       |  object i3 { import Nil.{isEmpty => e}; val a = e }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n39 <= _empty_/n39.
             |[1:9..1:11): i1 <= _empty_/n39.i1.
             |[1:21..1:25): List => scala/collection/immutable/List.
             |[1:26..1:31): empty => scala/collection/immutable/List.empty().
             |[1:37..1:38): a <= _empty_/n39.i1.a.
             |[1:41..1:46): empty => scala/collection/immutable/List.empty().
             |[1:47..1:50): Int => scala/Int#
             |[2:9..2:11): i2 <= _empty_/n39.i2.
             |[2:21..2:26): scala => scala/
             |[2:27..2:30): Seq => scala/collection/Seq.
             |[2:38..2:39): a <= _empty_/n39.i2.a.
             |[2:42..2:46): fill => scala/collection/generic/GenTraversableFactory#fill().
             |[3:9..3:11): i3 <= _empty_/n39.i3.
             |[3:21..3:24): Nil => scala/collection/immutable/Nil.
             |[3:26..3:33): isEmpty => scala/collection/immutable/Nil.isEmpty().
             |[3:45..3:46): a <= _empty_/n39.i3.a.
             |[3:49..3:50): e => scala/collection/immutable/Nil.isEmpty().
             |""".stripMargin
      },
      """|[0:7..0:10): n39 <= _empty_/n39.
         |[1:9..1:11): i1 <= _empty_/n39.i1.
         |[1:21..1:25): List => scala/package.List.
         |[1:26..1:31): empty => scala/collection/immutable/List.empty().
         |[1:37..1:38): a <= _empty_/n39.i1.a.
         |[1:41..1:46): empty => scala/collection/immutable/List.empty().
         |[1:47..1:50): Int => scala/Int#
         |[2:9..2:11): i2 <= _empty_/n39.i2.
         |[2:21..2:26): scala => scala/
         |[2:27..2:30): Seq => scala/package.Seq.
         |[2:38..2:39): a <= _empty_/n39.i2.a.
         |[2:42..2:46): fill => scala/collection/IterableFactory#fill().
         |[3:9..3:11): i3 <= _empty_/n39.i3.
         |[3:21..3:24): Nil => scala/package.Nil.
         |[3:26..3:33): isEmpty => scala/collection/immutable/List#isEmpty().
         |[3:45..3:46): a <= _empty_/n39.i3.a.
         |[3:49..3:50): e => scala/collection/immutable/List#isEmpty().
         |""".stripMargin,
    ),
  )

  occurrences(
    "renamed and imported `Nil` in types",
    """|object n40 {
       |  object i1 {
       |    import scala.{Nil => N}
       |    val a = classOf[Seq[N.type]]
       |    trait E { this: N.type => }
       |  }
       |  object i2 {
       |    import scala.collection.immutable.{Nil => N}
       |    val a = classOf[Seq[N.type]]
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n40 <= _empty_/n40.
             |[1:9..1:11): i1 <= _empty_/n40.i1.
             |[2:11..2:16): scala => scala/
             |[2:18..2:21): Nil => scala/package.Nil.
             |[3:8..3:9): a <= _empty_/n40.i1.a.
             |[3:12..3:19): classOf => scala/Predef.classOf().
             |[3:20..3:23): Seq => scala/package.Seq#
             |[3:24..3:25): N => scala/collection/immutable/Nil.
             |[4:10..4:11): E <= _empty_/n40.i1.E#
             |[4:20..4:21): N => scala/collection/immutable/Nil.
             |[6:9..6:11): i2 <= _empty_/n40.i2.
             |[7:11..7:16): scala => scala/
             |[7:17..7:27): collection => scala/collection/
             |[7:28..7:37): immutable => scala/collection/immutable/
             |[7:39..7:42): Nil => scala/collection/immutable/Nil.
             |[8:8..8:9): a <= _empty_/n40.i2.a.
             |[8:12..8:19): classOf => scala/Predef.classOf().
             |[8:20..8:23): Seq => scala/package.Seq#
             |[8:24..8:25): N => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n40 <= _empty_/n40.
         |[1:9..1:11): i1 <= _empty_/n40.i1.
         |[2:11..2:16): scala => scala/
         |[2:18..2:21): Nil => scala/package.Nil.
         |[3:8..3:9): a <= _empty_/n40.i1.a.
         |[3:12..3:19): classOf => scala/Predef.classOf().
         |[3:20..3:23): Seq => scala/package.Seq#
         |[3:24..3:25): N => scala/package.Nil.
         |[4:10..4:11): E <= _empty_/n40.i1.E#
         |[4:20..4:21): N => scala/package.Nil.
         |[6:9..6:11): i2 <= _empty_/n40.i2.
         |[7:11..7:16): scala => scala/
         |[7:17..7:27): collection => scala/collection/
         |[7:28..7:37): immutable => scala/collection/immutable/
         |[7:39..7:42): Nil => scala/collection/immutable/Nil.
         |[8:8..8:9): a <= _empty_/n40.i2.a.
         |[8:12..8:19): classOf => scala/Predef.classOf().
         |[8:20..8:23): Seq => scala/package.Seq#
         |[8:24..8:25): N => scala/collection/immutable/Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "qualified `List`, `Seq` and `Nil` in types",
    """|object n41 {
       |  val a = classOf[Seq[scala.List.type]]
       |  val b = classOf[Seq[scala.Seq.type]]
       |  val c = classOf[Seq[_root_.scala.Nil.type]]
       |  val d = classOf[Seq[scala.collection.immutable.Nil.type]]
       |  trait E { this: scala.Nil.type => }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n41 <= _empty_/n41.
             |[1:6..1:7): a <= _empty_/n41.a.
             |[1:10..1:17): classOf => scala/Predef.classOf().
             |[1:18..1:21): Seq => scala/package.Seq#
             |[1:22..1:27): scala => scala/
             |[1:28..1:32): List => scala/collection/immutable/List.
             |[2:6..2:7): b <= _empty_/n41.b.
             |[2:10..2:17): classOf => scala/Predef.classOf().
             |[2:18..2:21): Seq => scala/package.Seq#
             |[2:22..2:27): scala => scala/
             |[2:28..2:31): Seq => scala/collection/Seq.
             |[3:6..3:7): c <= _empty_/n41.c.
             |[3:10..3:17): classOf => scala/Predef.classOf().
             |[3:18..3:21): Seq => scala/package.Seq#
             |[3:22..3:28): _root_ => _root_/
             |[3:29..3:34): scala => scala/
             |[3:35..3:38): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): d <= _empty_/n41.d.
             |[4:10..4:17): classOf => scala/Predef.classOf().
             |[4:18..4:21): Seq => scala/package.Seq#
             |[4:22..4:27): scala => scala/
             |[4:28..4:38): collection => scala/collection/
             |[4:39..4:48): immutable => scala/collection/immutable/
             |[4:49..4:52): Nil => scala/collection/immutable/Nil.
             |[5:8..5:9): E <= _empty_/n41.E#
             |[5:18..5:23): scala => scala/
             |[5:24..5:27): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n41 <= _empty_/n41.
         |[1:6..1:7): a <= _empty_/n41.a.
         |[1:10..1:17): classOf => scala/Predef.classOf().
         |[1:18..1:21): Seq => scala/package.Seq#
         |[1:22..1:27): scala => scala/
         |[1:28..1:32): List => scala/package.List.
         |[2:6..2:7): b <= _empty_/n41.b.
         |[2:10..2:17): classOf => scala/Predef.classOf().
         |[2:18..2:21): Seq => scala/package.Seq#
         |[2:22..2:27): scala => scala/
         |[2:28..2:31): Seq => scala/package.Seq.
         |[3:6..3:7): c <= _empty_/n41.c.
         |[3:10..3:17): classOf => scala/Predef.classOf().
         |[3:18..3:21): Seq => scala/package.Seq#
         |[3:22..3:28): _root_ => _root_/
         |[3:29..3:34): scala => scala/
         |[3:35..3:38): Nil => scala/package.Nil.
         |[4:6..4:7): d <= _empty_/n41.d.
         |[4:10..4:17): classOf => scala/Predef.classOf().
         |[4:18..4:21): Seq => scala/package.Seq#
         |[4:22..4:27): scala => scala/
         |[4:28..4:38): collection => scala/collection/
         |[4:39..4:48): immutable => scala/collection/immutable/
         |[4:49..4:52): Nil => scala/collection/immutable/Nil.
         |[5:8..5:9): E <= _empty_/n41.E#
         |[5:18..5:23): scala => scala/
         |[5:24..5:27): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "`Nil` in an existential bound",
    """|object n42 {
       |  val a: List[T] forSome { type T <: scala.Nil.type } = Nil
       |  val b: List[T] forSome { type T <: Nil.type } = Nil
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n42 <= _empty_/n42.
             |[1:6..1:7): a <= _empty_/n42.a.
             |[1:9..1:13): List => scala/package.List#
             |[1:14..1:15): T => local0
             |[1:32..1:33): T <= local0
             |[1:37..1:42): scala => scala/
             |[1:43..1:46): Nil => scala/collection/immutable/Nil.
             |[1:56..1:59): Nil => scala/collection/immutable/Nil.
             |[2:6..2:7): b <= _empty_/n42.b.
             |[2:9..2:13): List => scala/package.List#
             |[2:14..2:15): T => local1
             |[2:32..2:33): T <= local1
             |[2:37..2:40): Nil => scala/collection/immutable/Nil.
             |[2:50..2:53): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n42 <= _empty_/n42.
         |[1:6..1:7): a <= _empty_/n42.a.
         |[1:9..1:13): List => scala/package.List#
         |[1:14..1:15): T => local0
         |[1:32..1:33): T <= local0
         |[1:37..1:42): scala => scala/
         |[1:43..1:46): Nil => scala/package.Nil.
         |[1:56..1:59): Nil => scala/package.Nil.
         |[2:6..2:7): b <= _empty_/n42.b.
         |[2:9..2:13): List => scala/package.List#
         |[2:14..2:15): T => local1
         |[2:32..2:33): T <= local1
         |[2:37..2:40): Nil => scala/package.Nil.
         |[2:50..2:53): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "`Seq` through a scala package renamed from collection",
    """|object n43 {
       |  import scala.{collection => scala}
       |  val a = classOf[Seq[scala.Seq.type]]
       |}
       |""".stripMargin,
    """|[0:7..0:10): n43 <= _empty_/n43.
       |[1:9..1:14): scala => scala/
       |[1:16..1:26): collection => scala/collection/
       |[2:6..2:7): a <= _empty_/n43.a.
       |[2:10..2:17): classOf => scala/Predef.classOf().
       |[2:18..2:21): Seq => scala/package.Seq#
       |[2:22..2:27): scala => scala/collection/
       |[2:28..2:31): Seq => scala/collection/Seq.
       |""".stripMargin,
  )

  occurrences(
    "renames of `List`, `Seq` and `Nil` to one name in nested scopes",
    """|object n44 {
       |  object o1 {
       |    import scala.collection.immutable.{List => L, Nil => N}
       |    import scala.collection.{Seq => S}
       |    object i {
       |      import scala.{List => L, Seq => S, Nil => N}
       |      val a = classOf[Seq[N.type]]
       |      val b: N.type = N
       |      val c = N
       |      val d = classOf[Seq[L.type]]
       |      val e: L.type = L
       |      val f = L(1)
       |      val g = classOf[Seq[S.type]]
       |      val h: S.type = S
       |      val k = S(1)
       |    }
       |  }
       |  object o2 {
       |    import scala.{List => L, Seq => S, Nil => N}
       |    object i {
       |      import scala.collection.immutable.{List => L, Nil => N}
       |      import scala.collection.{Seq => S}
       |      val a = classOf[Seq[N.type]]
       |      val b: N.type = N
       |      val c = N
       |      val d = classOf[Seq[L.type]]
       |      val e: L.type = L
       |      val f = L(1)
       |      val g = classOf[Seq[S.type]]
       |      val h: S.type = S
       |      val k = S(1)
       |    }
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n44 <= _empty_/n44.
             |[1:9..1:11): o1 <= _empty_/n44.o1.
             |[2:11..2:16): scala => scala/
             |[2:17..2:27): collection => scala/collection/
             |[2:28..2:37): immutable => scala/collection/immutable/
             |[2:39..2:43): List => scala/collection/immutable/List#
             |[2:39..2:43): List => scala/collection/immutable/List.
             |[2:50..2:53): Nil => scala/collection/immutable/Nil.
             |[3:11..3:16): scala => scala/
             |[3:17..3:27): collection => scala/collection/
             |[3:29..3:32): Seq => scala/collection/Seq#
             |[3:29..3:32): Seq => scala/collection/Seq.
             |[4:11..4:12): i <= _empty_/n44.o1.i.
             |[5:13..5:18): scala => scala/
             |[5:20..5:24): List => scala/package.List#
             |[5:20..5:24): List => scala/package.List.
             |[5:31..5:34): Seq => scala/package.Seq#
             |[5:31..5:34): Seq => scala/package.Seq.
             |[5:41..5:44): Nil => scala/package.Nil.
             |[6:10..6:11): a <= _empty_/n44.o1.i.a.
             |[6:14..6:21): classOf => scala/Predef.classOf().
             |[6:22..6:25): Seq => scala/package.Seq#
             |[6:26..6:27): N => scala/collection/immutable/Nil.
             |[7:10..7:11): b <= _empty_/n44.o1.i.b.
             |[7:13..7:14): N => scala/collection/immutable/Nil.
             |[7:22..7:23): N => scala/collection/immutable/Nil.
             |[8:10..8:11): c <= _empty_/n44.o1.i.c.
             |[8:14..8:15): N => scala/collection/immutable/Nil.
             |[9:10..9:11): d <= _empty_/n44.o1.i.d.
             |[9:14..9:21): classOf => scala/Predef.classOf().
             |[9:22..9:25): Seq => scala/package.Seq#
             |[9:26..9:27): L => scala/collection/immutable/List.
             |[10:10..10:11): e <= _empty_/n44.o1.i.e.
             |[10:13..10:14): L => scala/collection/immutable/List.
             |[10:22..10:23): L => scala/collection/immutable/List.
             |[11:10..11:11): f <= _empty_/n44.o1.i.f.
             |[11:14..11:15): L => scala/collection/immutable/List.
             |[12:10..12:11): g <= _empty_/n44.o1.i.g.
             |[12:14..12:21): classOf => scala/Predef.classOf().
             |[12:22..12:25): Seq => scala/package.Seq#
             |[12:26..12:27): S => scala/collection/Seq.
             |[13:10..13:11): h <= _empty_/n44.o1.i.h.
             |[13:13..13:14): S => scala/collection/Seq.
             |[13:22..13:23): S => scala/collection/Seq.
             |[14:10..14:11): k <= _empty_/n44.o1.i.k.
             |[14:14..14:15): S => scala/collection/Seq.
             |[17:9..17:11): o2 <= _empty_/n44.o2.
             |[18:11..18:16): scala => scala/
             |[18:18..18:22): List => scala/package.List#
             |[18:18..18:22): List => scala/package.List.
             |[18:29..18:32): Seq => scala/package.Seq#
             |[18:29..18:32): Seq => scala/package.Seq.
             |[18:39..18:42): Nil => scala/package.Nil.
             |[19:11..19:12): i <= _empty_/n44.o2.i.
             |[20:13..20:18): scala => scala/
             |[20:19..20:29): collection => scala/collection/
             |[20:30..20:39): immutable => scala/collection/immutable/
             |[20:41..20:45): List => scala/collection/immutable/List#
             |[20:41..20:45): List => scala/collection/immutable/List.
             |[20:52..20:55): Nil => scala/collection/immutable/Nil.
             |[21:13..21:18): scala => scala/
             |[21:19..21:29): collection => scala/collection/
             |[21:31..21:34): Seq => scala/collection/Seq#
             |[21:31..21:34): Seq => scala/collection/Seq.
             |[22:10..22:11): a <= _empty_/n44.o2.i.a.
             |[22:14..22:21): classOf => scala/Predef.classOf().
             |[22:22..22:25): Seq => scala/package.Seq#
             |[22:26..22:27): N => scala/collection/immutable/Nil.
             |[23:10..23:11): b <= _empty_/n44.o2.i.b.
             |[23:13..23:14): N => scala/collection/immutable/Nil.
             |[23:22..23:23): N => scala/collection/immutable/Nil.
             |[24:10..24:11): c <= _empty_/n44.o2.i.c.
             |[24:14..24:15): N => scala/collection/immutable/Nil.
             |[25:10..25:11): d <= _empty_/n44.o2.i.d.
             |[25:14..25:21): classOf => scala/Predef.classOf().
             |[25:22..25:25): Seq => scala/package.Seq#
             |[25:26..25:27): L => scala/collection/immutable/List.
             |[26:10..26:11): e <= _empty_/n44.o2.i.e.
             |[26:13..26:14): L => scala/collection/immutable/List.
             |[26:22..26:23): L => scala/collection/immutable/List.
             |[27:10..27:11): f <= _empty_/n44.o2.i.f.
             |[27:14..27:15): L => scala/collection/immutable/List.
             |[28:10..28:11): g <= _empty_/n44.o2.i.g.
             |[28:14..28:21): classOf => scala/Predef.classOf().
             |[28:22..28:25): Seq => scala/package.Seq#
             |[28:26..28:27): S => scala/collection/Seq.
             |[29:10..29:11): h <= _empty_/n44.o2.i.h.
             |[29:13..29:14): S => scala/collection/Seq.
             |[29:22..29:23): S => scala/collection/Seq.
             |[30:10..30:11): k <= _empty_/n44.o2.i.k.
             |[30:14..30:15): S => scala/collection/Seq.
             |""".stripMargin
      },
      """|[0:7..0:10): n44 <= _empty_/n44.
         |[1:9..1:11): o1 <= _empty_/n44.o1.
         |[2:11..2:16): scala => scala/
         |[2:17..2:27): collection => scala/collection/
         |[2:28..2:37): immutable => scala/collection/immutable/
         |[2:39..2:43): List => scala/collection/immutable/List#
         |[2:39..2:43): List => scala/collection/immutable/List.
         |[2:50..2:53): Nil => scala/collection/immutable/Nil.
         |[3:11..3:16): scala => scala/
         |[3:17..3:27): collection => scala/collection/
         |[3:29..3:32): Seq => scala/collection/Seq#
         |[3:29..3:32): Seq => scala/collection/Seq.
         |[4:11..4:12): i <= _empty_/n44.o1.i.
         |[5:13..5:18): scala => scala/
         |[5:20..5:24): List => scala/package.List#
         |[5:20..5:24): List => scala/package.List.
         |[5:31..5:34): Seq => scala/package.Seq#
         |[5:31..5:34): Seq => scala/package.Seq.
         |[5:41..5:44): Nil => scala/package.Nil.
         |[6:10..6:11): a <= _empty_/n44.o1.i.a.
         |[6:14..6:21): classOf => scala/Predef.classOf().
         |[6:22..6:25): Seq => scala/package.Seq#
         |[6:26..6:27): N => scala/package.Nil.
         |[7:10..7:11): b <= _empty_/n44.o1.i.b.
         |[7:13..7:14): N => scala/package.Nil.
         |[7:22..7:23): N => scala/package.Nil.
         |[8:10..8:11): c <= _empty_/n44.o1.i.c.
         |[8:14..8:15): N => scala/package.Nil.
         |[9:10..9:11): d <= _empty_/n44.o1.i.d.
         |[9:14..9:21): classOf => scala/Predef.classOf().
         |[9:22..9:25): Seq => scala/package.Seq#
         |[9:26..9:27): L => scala/package.List.
         |[10:10..10:11): e <= _empty_/n44.o1.i.e.
         |[10:13..10:14): L => scala/package.List.
         |[10:22..10:23): L => scala/package.List.
         |[11:10..11:11): f <= _empty_/n44.o1.i.f.
         |[11:14..11:15): L => scala/package.List.
         |[12:10..12:11): g <= _empty_/n44.o1.i.g.
         |[12:14..12:21): classOf => scala/Predef.classOf().
         |[12:22..12:25): Seq => scala/package.Seq#
         |[12:26..12:27): S => scala/package.Seq.
         |[13:10..13:11): h <= _empty_/n44.o1.i.h.
         |[13:13..13:14): S => scala/package.Seq.
         |[13:22..13:23): S => scala/package.Seq.
         |[14:10..14:11): k <= _empty_/n44.o1.i.k.
         |[14:14..14:15): S => scala/package.Seq.
         |[17:9..17:11): o2 <= _empty_/n44.o2.
         |[18:11..18:16): scala => scala/
         |[18:18..18:22): List => scala/package.List#
         |[18:18..18:22): List => scala/package.List.
         |[18:29..18:32): Seq => scala/package.Seq#
         |[18:29..18:32): Seq => scala/package.Seq.
         |[18:39..18:42): Nil => scala/package.Nil.
         |[19:11..19:12): i <= _empty_/n44.o2.i.
         |[20:13..20:18): scala => scala/
         |[20:19..20:29): collection => scala/collection/
         |[20:30..20:39): immutable => scala/collection/immutable/
         |[20:41..20:45): List => scala/collection/immutable/List#
         |[20:41..20:45): List => scala/collection/immutable/List.
         |[20:52..20:55): Nil => scala/collection/immutable/Nil.
         |[21:13..21:18): scala => scala/
         |[21:19..21:29): collection => scala/collection/
         |[21:31..21:34): Seq => scala/collection/Seq#
         |[21:31..21:34): Seq => scala/collection/Seq.
         |[22:10..22:11): a <= _empty_/n44.o2.i.a.
         |[22:14..22:21): classOf => scala/Predef.classOf().
         |[22:22..22:25): Seq => scala/package.Seq#
         |[22:26..22:27): N => scala/collection/immutable/Nil.
         |[23:10..23:11): b <= _empty_/n44.o2.i.b.
         |[23:13..23:14): N => scala/collection/immutable/Nil.
         |[23:22..23:23): N => scala/collection/immutable/Nil.
         |[24:10..24:11): c <= _empty_/n44.o2.i.c.
         |[24:14..24:15): N => scala/collection/immutable/Nil.
         |[25:10..25:11): d <= _empty_/n44.o2.i.d.
         |[25:14..25:21): classOf => scala/Predef.classOf().
         |[25:22..25:25): Seq => scala/package.Seq#
         |[25:26..25:27): L => scala/collection/immutable/List.
         |[26:10..26:11): e <= _empty_/n44.o2.i.e.
         |[26:13..26:14): L => scala/collection/immutable/List.
         |[26:22..26:23): L => scala/collection/immutable/List.
         |[27:10..27:11): f <= _empty_/n44.o2.i.f.
         |[27:14..27:15): L => scala/collection/immutable/List.
         |[28:10..28:11): g <= _empty_/n44.o2.i.g.
         |[28:14..28:21): classOf => scala/Predef.classOf().
         |[28:22..28:25): Seq => scala/package.Seq#
         |[28:26..28:27): S => scala/collection/Seq.
         |[29:10..29:11): h <= _empty_/n44.o2.i.h.
         |[29:13..29:14): S => scala/collection/Seq.
         |[29:22..29:23): S => scala/collection/Seq.
         |[30:10..30:11): k <= _empty_/n44.o2.i.k.
         |[30:14..30:15): S => scala/collection/Seq.
         |""".stripMargin,
    ),
  )

  if (ScalaVersion.is212) occurrences(
    "type selections through `List` and `Seq`",
    """|object n45 {
       |  val a = classOf[scala.List.GenericCanBuildFrom[Int]]
       |  val b = classOf[List.GenericCanBuildFrom[Int]]
       |  val c = classOf[scala.Seq.GenericCanBuildFrom[Int]]
       |  val d = classOf[Seq.GenericCanBuildFrom[Int]]
       |  val e: scala.List.GenericCanBuildFrom[Int] = null
       |  val f: Seq.GenericCanBuildFrom[Int] = null
       |  type T = List.GenericCanBuildFrom[Int]
       |  val g = classOf[scala.collection.immutable.List.GenericCanBuildFrom[Int]]
       |  object i {
       |    import scala.{List => L, Seq => S}
       |    val a = classOf[L.GenericCanBuildFrom[Int]]
       |    val b: S.GenericCanBuildFrom[Int] = null
       |  }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n45 <= _empty_/n45.
       |[1:6..1:7): a <= _empty_/n45.a.
       |[1:10..1:17): classOf => scala/Predef.classOf().
       |[1:18..1:23): scala => scala/
       |[1:24..1:28): List => scala/collection/immutable/List.
       |[1:29..1:48): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[1:49..1:52): Int => scala/Int#
       |[2:6..2:7): b <= _empty_/n45.b.
       |[2:10..2:17): classOf => scala/Predef.classOf().
       |[2:18..2:22): List => scala/collection/immutable/List.
       |[2:23..2:42): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[2:43..2:46): Int => scala/Int#
       |[3:6..3:7): c <= _empty_/n45.c.
       |[3:10..3:17): classOf => scala/Predef.classOf().
       |[3:18..3:23): scala => scala/
       |[3:24..3:27): Seq => scala/collection/Seq.
       |[3:28..3:47): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[3:48..3:51): Int => scala/Int#
       |[4:6..4:7): d <= _empty_/n45.d.
       |[4:10..4:17): classOf => scala/Predef.classOf().
       |[4:18..4:21): Seq => scala/collection/Seq.
       |[4:22..4:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[4:42..4:45): Int => scala/Int#
       |[5:6..5:7): e <= _empty_/n45.e.
       |[5:9..5:14): scala => scala/
       |[5:15..5:19): List => scala/collection/immutable/List.
       |[5:20..5:39): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[5:40..5:43): Int => scala/Int#
       |[6:6..6:7): f <= _empty_/n45.f.
       |[6:9..6:12): Seq => scala/collection/Seq.
       |[6:13..6:32): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[6:33..6:36): Int => scala/Int#
       |[7:7..7:8): T <= _empty_/n45.T#
       |[7:11..7:15): List => scala/collection/immutable/List.
       |[7:16..7:35): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[7:36..7:39): Int => scala/Int#
       |[8:6..8:7): g <= _empty_/n45.g.
       |[8:10..8:17): classOf => scala/Predef.classOf().
       |[8:18..8:23): scala => scala/
       |[8:24..8:34): collection => scala/collection/
       |[8:35..8:44): immutable => scala/collection/immutable/
       |[8:45..8:49): List => scala/collection/immutable/List.
       |[8:50..8:69): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[8:70..8:73): Int => scala/Int#
       |[9:9..9:10): i <= _empty_/n45.i.
       |[10:11..10:16): scala => scala/
       |[10:18..10:22): List => scala/package.List#
       |[10:18..10:22): List => scala/package.List.
       |[10:29..10:32): Seq => scala/package.Seq#
       |[10:29..10:32): Seq => scala/package.Seq.
       |[11:8..11:9): a <= _empty_/n45.i.a.
       |[11:12..11:19): classOf => scala/Predef.classOf().
       |[11:20..11:21): L => scala/collection/immutable/List.
       |[11:22..11:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[11:42..11:45): Int => scala/Int#
       |[12:8..12:9): b <= _empty_/n45.i.b.
       |[12:11..12:12): S => scala/collection/Seq.
       |[12:13..12:32): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[12:33..12:36): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "a user-defined alias of an object in a package object",
    """|package n46 {
       |  object Foo { val member = 1 }
       |  package object p { val Bar = Foo }
       |  object o1 {
       |    import p.Bar
       |    val a = Bar
       |    val b = Bar.member
       |    val c: Bar.type = Bar
       |    val d = classOf[Seq[Bar.type]]
       |    val e = p.Bar
       |  }
       |  object o2 {
       |    import p.{Bar => B}
       |    val a = B
       |    val b = B.member
       |    val c: B.type = B
       |    val d = classOf[Seq[B.type]]
       |  }
       |}
       |""".stripMargin,
    """|[0:8..0:11): n46 <= n46/
       |[1:9..1:12): Foo <= n46/Foo.
       |[1:19..1:25): member <= n46/Foo.member.
       |[2:17..2:18): p <= n46/p/package.
       |[2:25..2:28): Bar <= n46/p/package.Bar.
       |[2:31..2:34): Foo => n46/Foo.
       |[3:9..3:11): o1 <= n46/o1.
       |[4:11..4:12): p => n46/p/
       |[4:13..4:16): Bar => n46/p/package.Bar.
       |[5:8..5:9): a <= n46/o1.a.
       |[5:12..5:15): Bar => n46/p/package.Bar.
       |[6:8..6:9): b <= n46/o1.b.
       |[6:12..6:15): Bar => n46/p/package.Bar.
       |[6:16..6:22): member => n46/Foo.member.
       |[7:8..7:9): c <= n46/o1.c.
       |[7:11..7:14): Bar => n46/p/package.Bar.
       |[7:22..7:25): Bar => n46/p/package.Bar.
       |[8:8..8:9): d <= n46/o1.d.
       |[8:12..8:19): classOf => scala/Predef.classOf().
       |[8:20..8:23): Seq => scala/package.Seq#
       |[8:24..8:27): Bar => n46/p/package.Bar.
       |[9:8..9:9): e <= n46/o1.e.
       |[9:12..9:13): p => n46/p/
       |[9:14..9:17): Bar => n46/p/package.Bar.
       |[11:9..11:11): o2 <= n46/o2.
       |[12:11..12:12): p => n46/p/
       |[12:14..12:17): Bar => n46/p/package.Bar.
       |[13:8..13:9): a <= n46/o2.a.
       |[13:12..13:13): B => n46/p/package.Bar.
       |[14:8..14:9): b <= n46/o2.b.
       |[14:12..14:13): B => n46/p/package.Bar.
       |[14:14..14:20): member => n46/Foo.member.
       |[15:8..15:9): c <= n46/o2.c.
       |[15:11..15:12): B => n46/p/package.Bar.
       |[15:20..15:21): B => n46/p/package.Bar.
       |[16:8..16:9): d <= n46/o2.d.
       |[16:12..16:19): classOf => scala/Predef.classOf().
       |[16:20..16:23): Seq => scala/package.Seq#
       |[16:24..16:25): B => n46/p/package.Bar.
       |""".stripMargin,
  )

  occurrences(
    "renames of `List`, `Seq` and `Nil` to the name of another alias",
    """|object n47 {
       |  object o1 {
       |    import scala.{Seq => List}
       |    val a = List(1)
       |    val b = List.empty
       |    val c = classOf[Seq[List.type]]
       |    val d: List.type = List
       |    def f(x: Any) = x match { case List(y) => y }
       |  }
       |  object o2 {
       |    import scala.{Nil => List, List => Seq}
       |    val a = List
       |    val b = Seq(1)
       |    val c = classOf[Seq[List.type]]
       |    def f(x: Any) = x match { case List => 1; case Seq(y) => y }
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n47 <= _empty_/n47.
             |[1:9..1:11): o1 <= _empty_/n47.o1.
             |[2:11..2:16): scala => scala/
             |[2:18..2:21): Seq => scala/package.Seq#
             |[2:18..2:21): Seq => scala/package.Seq.
             |[3:8..3:9): a <= _empty_/n47.o1.a.
             |[3:12..3:16): List => scala/collection/Seq.
             |[4:8..4:9): b <= _empty_/n47.o1.b.
             |[4:12..4:16): List => scala/collection/Seq.
             |[4:17..4:22): empty => scala/collection/generic/GenericCompanion#empty().
             |[5:8..5:9): c <= _empty_/n47.o1.c.
             |[5:12..5:19): classOf => scala/Predef.classOf().
             |[5:20..5:23): Seq => scala/package.Seq#
             |[5:24..5:28): List => scala/collection/Seq.
             |[6:8..6:9): d <= _empty_/n47.o1.d.
             |[6:11..6:15): List => scala/collection/Seq.
             |[6:23..6:27): List => scala/collection/Seq.
             |[7:8..7:9): f <= _empty_/n47.o1.f().
             |[7:10..7:11): x <= _empty_/n47.o1.f().(x)
             |[7:13..7:16): Any => scala/Any#
             |[7:20..7:21): x => _empty_/n47.o1.f().(x)
             |[7:35..7:39): List => scala/collection/Seq.
             |[7:40..7:41): y <= local1
             |[7:46..7:47): y => local1
             |[9:9..9:11): o2 <= _empty_/n47.o2.
             |[10:11..10:16): scala => scala/
             |[10:18..10:21): Nil => scala/package.Nil.
             |[10:31..10:35): List => scala/package.List#
             |[10:31..10:35): List => scala/package.List.
             |[11:8..11:9): a <= _empty_/n47.o2.a.
             |[11:12..11:16): List => scala/collection/immutable/Nil.
             |[12:8..12:9): b <= _empty_/n47.o2.b.
             |[12:12..12:15): Seq => scala/collection/immutable/List.
             |[13:8..13:9): c <= _empty_/n47.o2.c.
             |[13:12..13:19): classOf => scala/Predef.classOf().
             |[13:20..13:23): Seq => scala/package.List#
             |[13:24..13:28): List => scala/collection/immutable/Nil.
             |[14:8..14:9): f <= _empty_/n47.o2.f().
             |[14:10..14:11): x <= _empty_/n47.o2.f().(x)
             |[14:13..14:16): Any => scala/Any#
             |[14:20..14:21): x => _empty_/n47.o2.f().(x)
             |[14:35..14:39): List => scala/collection/immutable/Nil.
             |[14:51..14:54): Seq => scala/collection/immutable/List.
             |[14:55..14:56): y <= local3
             |[14:61..14:62): y => local3
             |""".stripMargin
      },
      """|[0:7..0:10): n47 <= _empty_/n47.
         |[1:9..1:11): o1 <= _empty_/n47.o1.
         |[2:11..2:16): scala => scala/
         |[2:18..2:21): Seq => scala/package.Seq#
         |[2:18..2:21): Seq => scala/package.Seq.
         |[3:8..3:9): a <= _empty_/n47.o1.a.
         |[3:12..3:16): List => scala/package.Seq.
         |[4:8..4:9): b <= _empty_/n47.o1.b.
         |[4:12..4:16): List => scala/package.Seq.
         |[4:17..4:22): empty => scala/collection/SeqFactory.Delegate#empty().
         |[5:8..5:9): c <= _empty_/n47.o1.c.
         |[5:12..5:19): classOf => scala/Predef.classOf().
         |[5:20..5:23): Seq => scala/package.Seq#
         |[5:24..5:28): List => scala/package.Seq.
         |[6:8..6:9): d <= _empty_/n47.o1.d.
         |[6:11..6:15): List => scala/package.Seq.
         |[6:23..6:27): List => scala/package.Seq.
         |[7:8..7:9): f <= _empty_/n47.o1.f().
         |[7:10..7:11): x <= _empty_/n47.o1.f().(x)
         |[7:13..7:16): Any => scala/Any#
         |[7:20..7:21): x => _empty_/n47.o1.f().(x)
         |[7:35..7:39): List => scala/package.Seq.
         |[7:40..7:41): y <= local1
         |[7:46..7:47): y => local1
         |[9:9..9:11): o2 <= _empty_/n47.o2.
         |[10:11..10:16): scala => scala/
         |[10:18..10:21): Nil => scala/package.Nil.
         |[10:31..10:35): List => scala/package.List#
         |[10:31..10:35): List => scala/package.List.
         |[11:8..11:9): a <= _empty_/n47.o2.a.
         |[11:12..11:16): List => scala/package.Nil.
         |[12:8..12:9): b <= _empty_/n47.o2.b.
         |[12:12..12:15): Seq => scala/package.List.
         |[13:8..13:9): c <= _empty_/n47.o2.c.
         |[13:12..13:19): classOf => scala/Predef.classOf().
         |[13:20..13:23): Seq => scala/package.List#
         |[13:24..13:28): List => scala/package.Nil.
         |[14:8..14:9): f <= _empty_/n47.o2.f().
         |[14:10..14:11): x <= _empty_/n47.o2.f().(x)
         |[14:13..14:16): Any => scala/Any#
         |[14:20..14:21): x => _empty_/n47.o2.f().(x)
         |[14:35..14:39): List => scala/package.Nil.
         |[14:51..14:54): Seq => scala/package.List.
         |[14:55..14:56): y <= local3
         |[14:61..14:62): y => local3
         |""".stripMargin,
    ),
  )

  occurrences(
    "renamed `List`, `Seq` and `Nil` in a method body and in constructor defaults",
    """|object n48 {
       |  def m = {
       |    import scala.{List => L, Seq => S, Nil => N}
       |    val a = L(1)
       |    val b = S.empty
       |    val c: N.type = N
       |    classOf[Seq[N.type]]
       |  }
       |  import scala.collection.immutable.{List => L, Nil => N}
       |  import scala.collection.{Seq => S}
       |  object i {
       |    object K
       |    import scala.{List => L, Seq => S, Nil => N}
       |    class K(
       |        a: Any = L(1),
       |        b: Any = S.empty,
       |        c: N.type = N,
       |        d: Any = classOf[Seq[L.type]],
       |    )
       |    def f(a: Any = L(1), b: N.type = N) = a
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n48 <= _empty_/n48.
             |[1:6..1:7): m <= _empty_/n48.m().
             |[2:11..2:16): scala => scala/
             |[2:18..2:22): List => scala/package.List#
             |[2:18..2:22): List => scala/package.List.
             |[2:29..2:32): Seq => scala/package.Seq#
             |[2:29..2:32): Seq => scala/package.Seq.
             |[2:39..2:42): Nil => scala/package.Nil.
             |[3:8..3:9): a <= local0
             |[3:12..3:13): L => scala/collection/immutable/List.
             |[4:8..4:9): b <= local1
             |[4:12..4:13): S => scala/collection/Seq.
             |[4:14..4:19): empty => scala/collection/generic/GenericCompanion#empty().
             |[5:8..5:9): c <= local2
             |[5:11..5:12): N => scala/collection/immutable/Nil.
             |[5:20..5:21): N => scala/collection/immutable/Nil.
             |[6:4..6:11): classOf => scala/Predef.classOf().
             |[6:12..6:15): Seq => scala/package.Seq#
             |[6:16..6:17): N => scala/collection/immutable/Nil.
             |[8:9..8:14): scala => scala/
             |[8:15..8:25): collection => scala/collection/
             |[8:26..8:35): immutable => scala/collection/immutable/
             |[8:37..8:41): List => scala/collection/immutable/List#
             |[8:37..8:41): List => scala/collection/immutable/List.
             |[8:48..8:51): Nil => scala/collection/immutable/Nil.
             |[9:9..9:14): scala => scala/
             |[9:15..9:25): collection => scala/collection/
             |[9:27..9:30): Seq => scala/collection/Seq#
             |[9:27..9:30): Seq => scala/collection/Seq.
             |[10:9..10:10): i <= _empty_/n48.i.
             |[11:11..11:12): K <= _empty_/n48.i.K.
             |[12:11..12:16): scala => scala/
             |[12:18..12:22): List => scala/package.List#
             |[12:18..12:22): List => scala/package.List.
             |[12:29..12:32): Seq => scala/package.Seq#
             |[12:29..12:32): Seq => scala/package.Seq.
             |[12:39..12:42): Nil => scala/package.Nil.
             |[13:10..13:11): K <= _empty_/n48.i.K#
             |[13:11..13:11):  <= _empty_/n48.i.K#`<init>`().
             |[14:8..14:9): a <= _empty_/n48.i.K#`<init>`().(a)
             |[14:8..14:9): a <= _empty_/n48.i.K#a.
             |[14:11..14:14): Any => scala/Any#
             |[14:17..14:18): L => scala/collection/immutable/List.
             |[15:8..15:9): b <= _empty_/n48.i.K#`<init>`().(b)
             |[15:8..15:9): b <= _empty_/n48.i.K#b.
             |[15:11..15:14): Any => scala/Any#
             |[15:17..15:18): S => scala/collection/Seq.
             |[15:19..15:24): empty => scala/collection/generic/GenericCompanion#empty().
             |[16:8..16:9): c <= _empty_/n48.i.K#`<init>`().(c)
             |[16:8..16:9): c <= _empty_/n48.i.K#c.
             |[16:11..16:12): N => scala/collection/immutable/Nil.
             |[16:20..16:21): N => scala/collection/immutable/Nil.
             |[17:8..17:9): d <= _empty_/n48.i.K#`<init>`().(d)
             |[17:8..17:9): d <= _empty_/n48.i.K#d.
             |[17:11..17:14): Any => scala/Any#
             |[17:17..17:24): classOf => scala/Predef.classOf().
             |[17:25..17:28): Seq => scala/package.Seq#
             |[17:29..17:30): L => scala/collection/immutable/List.
             |[19:8..19:9): f <= _empty_/n48.i.f().
             |[19:10..19:11): a <= _empty_/n48.i.f().(a)
             |[19:13..19:16): Any => scala/Any#
             |[19:19..19:20): L => scala/collection/immutable/List.
             |[19:25..19:26): b <= _empty_/n48.i.f().(b)
             |[19:28..19:29): N => scala/collection/immutable/Nil.
             |[19:37..19:38): N => scala/collection/immutable/Nil.
             |[19:42..19:43): a => _empty_/n48.i.f().(a)
             |""".stripMargin
      },
      """|[0:7..0:10): n48 <= _empty_/n48.
         |[1:6..1:7): m <= _empty_/n48.m().
         |[2:11..2:16): scala => scala/
         |[2:18..2:22): List => scala/package.List#
         |[2:18..2:22): List => scala/package.List.
         |[2:29..2:32): Seq => scala/package.Seq#
         |[2:29..2:32): Seq => scala/package.Seq.
         |[2:39..2:42): Nil => scala/package.Nil.
         |[3:8..3:9): a <= local0
         |[3:12..3:13): L => scala/package.List.
         |[4:8..4:9): b <= local1
         |[4:12..4:13): S => scala/package.Seq.
         |[4:14..4:19): empty => scala/collection/SeqFactory.Delegate#empty().
         |[5:8..5:9): c <= local2
         |[5:11..5:12): N => scala/package.Nil.
         |[5:20..5:21): N => scala/package.Nil.
         |[6:4..6:11): classOf => scala/Predef.classOf().
         |[6:12..6:15): Seq => scala/package.Seq#
         |[6:16..6:17): N => scala/package.Nil.
         |[8:9..8:14): scala => scala/
         |[8:15..8:25): collection => scala/collection/
         |[8:26..8:35): immutable => scala/collection/immutable/
         |[8:37..8:41): List => scala/collection/immutable/List#
         |[8:37..8:41): List => scala/collection/immutable/List.
         |[8:48..8:51): Nil => scala/collection/immutable/Nil.
         |[9:9..9:14): scala => scala/
         |[9:15..9:25): collection => scala/collection/
         |[9:27..9:30): Seq => scala/collection/Seq#
         |[9:27..9:30): Seq => scala/collection/Seq.
         |[10:9..10:10): i <= _empty_/n48.i.
         |[11:11..11:12): K <= _empty_/n48.i.K.
         |[12:11..12:16): scala => scala/
         |[12:18..12:22): List => scala/package.List#
         |[12:18..12:22): List => scala/package.List.
         |[12:29..12:32): Seq => scala/package.Seq#
         |[12:29..12:32): Seq => scala/package.Seq.
         |[12:39..12:42): Nil => scala/package.Nil.
         |[13:10..13:11): K <= _empty_/n48.i.K#
         |[13:11..13:11):  <= _empty_/n48.i.K#`<init>`().
         |[14:8..14:9): a <= _empty_/n48.i.K#`<init>`().(a)
         |[14:8..14:9): a <= _empty_/n48.i.K#a.
         |[14:11..14:14): Any => scala/Any#
         |[14:17..14:18): L => scala/package.List.
         |[15:8..15:9): b <= _empty_/n48.i.K#`<init>`().(b)
         |[15:8..15:9): b <= _empty_/n48.i.K#b.
         |[15:11..15:14): Any => scala/Any#
         |[15:17..15:18): S => scala/package.Seq.
         |[15:19..15:24): empty => scala/collection/SeqFactory.Delegate#empty().
         |[16:8..16:9): c <= _empty_/n48.i.K#`<init>`().(c)
         |[16:8..16:9): c <= _empty_/n48.i.K#c.
         |[16:11..16:12): N => scala/package.Nil.
         |[16:20..16:21): N => scala/package.Nil.
         |[17:8..17:9): d <= _empty_/n48.i.K#`<init>`().(d)
         |[17:8..17:9): d <= _empty_/n48.i.K#d.
         |[17:11..17:14): Any => scala/Any#
         |[17:17..17:24): classOf => scala/Predef.classOf().
         |[17:25..17:28): Seq => scala/package.Seq#
         |[17:29..17:30): L => scala/package.List.
         |[19:8..19:9): f <= _empty_/n48.i.f().
         |[19:10..19:11): a <= _empty_/n48.i.f().(a)
         |[19:13..19:16): Any => scala/Any#
         |[19:19..19:20): L => scala/package.List.
         |[19:25..19:26): b <= _empty_/n48.i.f().(b)
         |[19:28..19:29): N => scala/package.Nil.
         |[19:37..19:38): N => scala/package.Nil.
         |[19:42..19:43): a => _empty_/n48.i.f().(a)
         |""".stripMargin,
    ),
  )

  occurrences(
    "renamed `List` in a method body and a template body, the inner rename after a use",
    """|object n87 {
       |  import scala.collection.immutable.{List => L}
       |  def j = {
       |    import scala.{List => L}
       |    L(1)
       |  }
       |  object i {
       |    val a = L(1)
       |    import scala.{List => L}
       |    val b = L(1)
       |    val c = L.empty[Int]
       |    val d: L.type = L
       |    def e(s: Any) = s match { case L(x) => x }
       |    def f = { val g = L(2); g }
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n87 <= _empty_/n87.
             |[1:9..1:14): scala => scala/
             |[1:15..1:25): collection => scala/collection/
             |[1:26..1:35): immutable => scala/collection/immutable/
             |[1:37..1:41): List => scala/collection/immutable/List#
             |[1:37..1:41): List => scala/collection/immutable/List.
             |[2:6..2:7): j <= _empty_/n87.j().
             |[3:11..3:16): scala => scala/
             |[3:18..3:22): List => scala/package.List#
             |[3:18..3:22): List => scala/package.List.
             |[4:4..4:5): L => scala/collection/immutable/List.
             |[6:9..6:10): i <= _empty_/n87.i.
             |[7:8..7:9): a <= _empty_/n87.i.a.
             |[7:12..7:13): L => scala/collection/immutable/List.
             |[8:11..8:16): scala => scala/
             |[8:18..8:22): List => scala/package.List#
             |[8:18..8:22): List => scala/package.List.
             |[9:8..9:9): b <= _empty_/n87.i.b.
             |[9:12..9:13): L => scala/collection/immutable/List.
             |[10:8..10:9): c <= _empty_/n87.i.c.
             |[10:12..10:13): L => scala/collection/immutable/List.
             |[10:14..10:19): empty => scala/collection/immutable/List.empty().
             |[10:20..10:23): Int => scala/Int#
             |[11:8..11:9): d <= _empty_/n87.i.d.
             |[11:11..11:12): L => scala/collection/immutable/List.
             |[11:20..11:21): L => scala/collection/immutable/List.
             |[12:8..12:9): e <= _empty_/n87.i.e().
             |[12:10..12:11): s <= _empty_/n87.i.e().(s)
             |[12:13..12:16): Any => scala/Any#
             |[12:20..12:21): s => _empty_/n87.i.e().(s)
             |[12:35..12:36): L => scala/collection/immutable/List.
             |[12:37..12:38): x <= local1
             |[12:43..12:44): x => local1
             |[13:8..13:9): f <= _empty_/n87.i.f().
             |[13:18..13:19): g <= local2
             |[13:22..13:23): L => scala/collection/immutable/List.
             |[13:28..13:29): g => local2
             |""".stripMargin
      },
      """|[0:7..0:10): n87 <= _empty_/n87.
         |[1:9..1:14): scala => scala/
         |[1:15..1:25): collection => scala/collection/
         |[1:26..1:35): immutable => scala/collection/immutable/
         |[1:37..1:41): List => scala/collection/immutable/List#
         |[1:37..1:41): List => scala/collection/immutable/List.
         |[2:6..2:7): j <= _empty_/n87.j().
         |[3:11..3:16): scala => scala/
         |[3:18..3:22): List => scala/package.List#
         |[3:18..3:22): List => scala/package.List.
         |[4:4..4:5): L => scala/package.List.
         |[6:9..6:10): i <= _empty_/n87.i.
         |[7:8..7:9): a <= _empty_/n87.i.a.
         |[7:12..7:13): L => scala/collection/immutable/List.
         |[8:11..8:16): scala => scala/
         |[8:18..8:22): List => scala/package.List#
         |[8:18..8:22): List => scala/package.List.
         |[9:8..9:9): b <= _empty_/n87.i.b.
         |[9:12..9:13): L => scala/package.List.
         |[10:8..10:9): c <= _empty_/n87.i.c.
         |[10:12..10:13): L => scala/package.List.
         |[10:14..10:19): empty => scala/collection/immutable/List.empty().
         |[10:20..10:23): Int => scala/Int#
         |[11:8..11:9): d <= _empty_/n87.i.d.
         |[11:11..11:12): L => scala/package.List.
         |[11:20..11:21): L => scala/package.List.
         |[12:8..12:9): e <= _empty_/n87.i.e().
         |[12:10..12:11): s <= _empty_/n87.i.e().(s)
         |[12:13..12:16): Any => scala/Any#
         |[12:20..12:21): s => _empty_/n87.i.e().(s)
         |[12:35..12:36): L => scala/package.List.
         |[12:37..12:38): x <= local1
         |[12:43..12:44): x => local1
         |[13:8..13:9): f <= _empty_/n87.i.f().
         |[13:18..13:19): g <= local2
         |[13:22..13:23): L => scala/package.List.
         |[13:28..13:29): g => local2
         |""".stripMargin,
    ),
  )

  occurrences(
    "renamed `List` in a case class's parameter, with a companion first and the inner rename between them",
    """|object n88 {
       |  import scala.collection.immutable.{List => L}
       |  object i {
       |    object K
       |    import scala.{List => L}
       |    case class K(a: L[Int])
       |  }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n88 <= _empty_/n88.
       |[1:9..1:14): scala => scala/
       |[1:15..1:25): collection => scala/collection/
       |[1:26..1:35): immutable => scala/collection/immutable/
       |[1:37..1:41): List => scala/collection/immutable/List#
       |[1:37..1:41): List => scala/collection/immutable/List.
       |[2:9..2:10): i <= _empty_/n88.i.
       |[3:11..3:12): K <= _empty_/n88.i.K.
       |[4:11..4:16): scala => scala/
       |[4:18..4:22): List => scala/package.List#
       |[4:18..4:22): List => scala/package.List.
       |[5:15..5:16): K <= _empty_/n88.i.K#
       |[5:16..5:16):  <= _empty_/n88.i.K#`<init>`().
       |[5:17..5:18): a <= _empty_/n88.i.K#`<init>`().(a)
       |[5:17..5:18): a <= _empty_/n88.i.K#a.
       |[5:20..5:21): L => scala/package.List#
       |[5:22..5:25): Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "a renamed user alias of `List`",
    """|object n49 {
       |  object o { val L = scala.collection.immutable.List }
       |  import o.{L => M}
       |  val a: M.type = M
       |  val b = M(1)
       |  val c = M.empty
       |  val d = classOf[Seq[M.type]]
       |}
       |""".stripMargin,
    """|[0:7..0:10): n49 <= _empty_/n49.
       |[1:9..1:10): o <= _empty_/n49.o.
       |[1:17..1:18): L <= _empty_/n49.o.L.
       |[1:21..1:26): scala => scala/
       |[1:27..1:37): collection => scala/collection/
       |[1:38..1:47): immutable => scala/collection/immutable/
       |[1:48..1:52): List => scala/collection/immutable/List.
       |[2:9..2:10): o => _empty_/n49.o.
       |[2:12..2:13): L => _empty_/n49.o.L.
       |[3:6..3:7): a <= _empty_/n49.a.
       |[3:9..3:10): M => _empty_/n49.o.L.
       |[3:18..3:19): M => _empty_/n49.o.L.
       |[4:6..4:7): b <= _empty_/n49.b.
       |[4:10..4:11): M => _empty_/n49.o.L.
       |[5:6..5:7): c <= _empty_/n49.c.
       |[5:10..5:11): M => _empty_/n49.o.L.
       |[5:12..5:17): empty => scala/collection/immutable/List.empty().
       |[6:6..6:7): d <= _empty_/n49.d.
       |[6:10..6:17): classOf => scala/Predef.classOf().
       |[6:18..6:21): Seq => scala/package.Seq#
       |[6:22..6:23): M => _empty_/n49.o.L.
       |""".stripMargin,
  )

  occurrences(
    "a renamed `Nil` in an existential bound",
    """|object n50 {
       |  import scala.{Nil => N}
       |  import scala.collection.immutable.{Nil => M}
       |  val a: List[T] forSome { type T <: N.type } = N
       |  val b: List[T] forSome { type T <: M.type } = M
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n50 <= _empty_/n50.
             |[1:9..1:14): scala => scala/
             |[1:16..1:19): Nil => scala/package.Nil.
             |[2:9..2:14): scala => scala/
             |[2:15..2:25): collection => scala/collection/
             |[2:26..2:35): immutable => scala/collection/immutable/
             |[2:37..2:40): Nil => scala/collection/immutable/Nil.
             |[3:6..3:7): a <= _empty_/n50.a.
             |[3:9..3:13): List => scala/package.List#
             |[3:14..3:15): T => local0
             |[3:32..3:33): T <= local0
             |[3:37..3:38): N => scala/collection/immutable/Nil.
             |[3:48..3:49): N => scala/collection/immutable/Nil.
             |[4:6..4:7): b <= _empty_/n50.b.
             |[4:9..4:13): List => scala/package.List#
             |[4:14..4:15): T => local1
             |[4:32..4:33): T <= local1
             |[4:37..4:38): M => scala/collection/immutable/Nil.
             |[4:48..4:49): M => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n50 <= _empty_/n50.
         |[1:9..1:14): scala => scala/
         |[1:16..1:19): Nil => scala/package.Nil.
         |[2:9..2:14): scala => scala/
         |[2:15..2:25): collection => scala/collection/
         |[2:26..2:35): immutable => scala/collection/immutable/
         |[2:37..2:40): Nil => scala/collection/immutable/Nil.
         |[3:6..3:7): a <= _empty_/n50.a.
         |[3:9..3:13): List => scala/package.List#
         |[3:14..3:15): T => local0
         |[3:32..3:33): T <= local0
         |[3:37..3:38): N => scala/package.Nil.
         |[3:48..3:49): N => scala/package.Nil.
         |[4:6..4:7): b <= _empty_/n50.b.
         |[4:9..4:13): List => scala/package.List#
         |[4:14..4:15): T => local1
         |[4:32..4:33): T <= local1
         |[4:37..4:38): M => scala/collection/immutable/Nil.
         |[4:48..4:49): M => scala/collection/immutable/Nil.
         |""".stripMargin,
    ),
  )

  if (ScalaVersion.is212) occurrences(
    "type selections through `List` and `Seq` in self types and parents",
    """|object n51 {
       |  trait A { this: scala.List.GenericCanBuildFrom[Int] => }
       |  trait B { this: Seq.GenericCanBuildFrom[Int] => }
       |  class C extends scala.List.GenericCanBuildFrom[Int]
       |  class D extends Seq.GenericCanBuildFrom[Int]
       |  val e = new scala.Seq.GenericCanBuildFrom[Int]
       |  object i {
       |    import scala.{List => L}
       |    trait A { this: L.GenericCanBuildFrom[Int] => }
       |    class C extends L.GenericCanBuildFrom[Int]
       |  }
       |  object u {
       |    object o { val L = scala.collection.immutable.List }
       |    import o.{L => M}
       |    val a = classOf[M.GenericCanBuildFrom[Int]]
       |    class C extends M.GenericCanBuildFrom[Int]
       |  }
       |}
       |""".stripMargin,
    """|[0:7..0:10): n51 <= _empty_/n51.
       |[1:8..1:9): A <= _empty_/n51.A#
       |[1:18..1:23): scala => scala/
       |[1:24..1:28): List => scala/collection/immutable/List.
       |[1:29..1:48): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[1:49..1:52): Int => scala/Int#
       |[2:8..2:9): B <= _empty_/n51.B#
       |[2:18..2:21): Seq => scala/collection/Seq.
       |[2:22..2:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[2:42..2:45): Int => scala/Int#
       |[3:8..3:9): C <= _empty_/n51.C#
       |[3:10..3:10):  <= _empty_/n51.C#`<init>`().
       |[3:18..3:23): scala => scala/
       |[3:24..3:28): List => scala/collection/immutable/List.
       |[3:29..3:48): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[3:49..3:52): Int => scala/Int#
       |[3:53..3:53):  => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#`<init>`().
       |[4:8..4:9): D <= _empty_/n51.D#
       |[4:10..4:10):  <= _empty_/n51.D#`<init>`().
       |[4:18..4:21): Seq => scala/collection/Seq.
       |[4:22..4:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[4:42..4:45): Int => scala/Int#
       |[4:46..4:46):  => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#`<init>`().
       |[5:6..5:7): e <= _empty_/n51.e.
       |[5:14..5:19): scala => scala/
       |[5:20..5:23): Seq => scala/collection/Seq.
       |[5:24..5:43): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[5:44..5:47): Int => scala/Int#
       |[5:48..5:48):  => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#`<init>`().
       |[6:9..6:10): i <= _empty_/n51.i.
       |[7:11..7:16): scala => scala/
       |[7:18..7:22): List => scala/package.List#
       |[7:18..7:22): List => scala/package.List.
       |[8:10..8:11): A <= _empty_/n51.i.A#
       |[8:20..8:21): L => scala/collection/immutable/List.
       |[8:22..8:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[8:42..8:45): Int => scala/Int#
       |[9:10..9:11): C <= _empty_/n51.i.C#
       |[9:12..9:12):  <= _empty_/n51.i.C#`<init>`().
       |[9:20..9:21): L => scala/collection/immutable/List.
       |[9:22..9:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[9:42..9:45): Int => scala/Int#
       |[9:46..9:46):  => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#`<init>`().
       |[11:9..11:10): u <= _empty_/n51.u.
       |[12:11..12:12): o <= _empty_/n51.u.o.
       |[12:19..12:20): L <= _empty_/n51.u.o.L.
       |[12:23..12:28): scala => scala/
       |[12:29..12:39): collection => scala/collection/
       |[12:40..12:49): immutable => scala/collection/immutable/
       |[12:50..12:54): List => scala/collection/immutable/List.
       |[13:11..13:12): o => _empty_/n51.u.o.
       |[13:14..13:15): L => _empty_/n51.u.o.L.
       |[14:8..14:9): a <= _empty_/n51.u.a.
       |[14:12..14:19): classOf => scala/Predef.classOf().
       |[14:20..14:21): M => _empty_/n51.u.o.L.
       |[14:22..14:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[14:42..14:45): Int => scala/Int#
       |[15:10..15:11): C <= _empty_/n51.u.C#
       |[15:12..15:12):  <= _empty_/n51.u.C#`<init>`().
       |[15:20..15:21): M => _empty_/n51.u.o.L.
       |[15:22..15:41): GenericCanBuildFrom => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#
       |[15:42..15:45): Int => scala/Int#
       |[15:46..15:46):  => scala/collection/generic/GenTraversableFactory#GenericCanBuildFrom#`<init>`().
       |""".stripMargin,
  )

  occurrences(
    "patterns on `List`, `Seq` and `Nil` through `_root_`",
    """|object n52 {
       |  def f(x: Any) = x match {
       |    case _root_.scala.Nil => 1
       |    case _root_.scala.List(y) => 2
       |    case _ :: _root_.scala.Nil => 3
       |    case _root_.scala.Seq(y, _) => 4
       |    case _root_.scala.collection.immutable.Nil => 5
       |  }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n52 <= _empty_/n52.
             |[1:6..1:7): f <= _empty_/n52.f().
             |[1:8..1:9): x <= _empty_/n52.f().(x)
             |[1:11..1:14): Any => scala/Any#
             |[1:18..1:19): x => _empty_/n52.f().(x)
             |[2:16..2:21): scala => scala/
             |[2:22..2:25): Nil => scala/collection/immutable/Nil.
             |[3:16..3:21): scala => scala/
             |[3:22..3:26): List => scala/collection/immutable/List.
             |[3:27..3:28): y <= local1
             |[4:11..4:13): :: => scala/package.`::`.
             |[4:21..4:26): scala => scala/
             |[4:27..4:30): Nil => scala/collection/immutable/Nil.
             |[5:16..5:21): scala => scala/
             |[5:22..5:25): Seq => scala/collection/Seq.
             |[5:26..5:27): y <= local3
             |[6:9..6:15): _root_ => _root_/
             |[6:16..6:21): scala => scala/
             |[6:22..6:32): collection => scala/collection/
             |[6:33..6:42): immutable => scala/collection/immutable/
             |[6:43..6:46): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n52 <= _empty_/n52.
         |[1:6..1:7): f <= _empty_/n52.f().
         |[1:8..1:9): x <= _empty_/n52.f().(x)
         |[1:11..1:14): Any => scala/Any#
         |[1:18..1:19): x => _empty_/n52.f().(x)
         |[2:9..2:15): _root_ => _root_/
         |[2:16..2:21): scala => scala/
         |[2:22..2:25): Nil => scala/package.Nil.
         |[3:9..3:15): _root_ => _root_/
         |[3:16..3:21): scala => scala/
         |[3:22..3:26): List => scala/package.List.
         |[3:27..3:28): y <= local1
         |[4:11..4:13): :: => scala/package.`::`.
         |[4:14..4:20): _root_ => _root_/
         |[4:21..4:26): scala => scala/
         |[4:27..4:30): Nil => scala/package.Nil.
         |[5:9..5:15): _root_ => _root_/
         |[5:16..5:21): scala => scala/
         |[5:22..5:25): Seq => scala/package.Seq.
         |[5:26..5:27): y <= local3
         |[6:9..6:15): _root_ => _root_/
         |[6:16..6:21): scala => scala/
         |[6:22..6:32): collection => scala/collection/
         |[6:33..6:42): immutable => scala/collection/immutable/
         |[6:43..6:46): Nil => scala/collection/immutable/Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operators on constants of other origins",
    """|object n53 {
       |  object O { final val K = 1; final val S = "a" }
       |  import O.{K => J}
       |  type I = Int
       |  final val A: I = 1
       |  final val K = 1
       |  final val C = 'c'
       |  final val T = true
       |  val a = O.K :: Nil
       |  val b = J :: Nil
       |  val c = A :: Nil
       |  val d = (K) :: Nil
       |  val e = ((K + 1)) :: Nil
       |  val f = classOf[String] :: Nil
       |  val g = java.lang.Integer.MAX_VALUE :: Nil
       |  val h = "a" + K :: Nil
       |  val i = K.toLong :: Nil
       |  val j = O.S +: Seq()
       |  val k = C :: Nil
       |  val l = !T :: Nil
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n53 <= _empty_/n53.
             |[1:9..1:10): O <= _empty_/n53.O.
             |[1:23..1:24): K <= _empty_/n53.O.K.
             |[1:40..1:41): S <= _empty_/n53.O.S.
             |[2:9..2:10): O => _empty_/n53.O.
             |[2:12..2:13): K => _empty_/n53.O.K.
             |[3:7..3:8): I <= _empty_/n53.I#
             |[3:11..3:14): Int => scala/Int#
             |[4:12..4:13): A <= _empty_/n53.A.
             |[4:15..4:16): I => _empty_/n53.I#
             |[5:12..5:13): K <= _empty_/n53.K.
             |[6:12..6:13): C <= _empty_/n53.C.
             |[7:12..7:13): T <= _empty_/n53.T.
             |[8:6..8:7): a <= _empty_/n53.a.
             |[8:10..8:11): O => _empty_/n53.O.
             |[8:12..8:13): K => _empty_/n53.O.K.
             |[8:14..8:16): :: => scala/collection/immutable/List#`::`().
             |[8:17..8:20): Nil => scala/collection/immutable/Nil.
             |[9:6..9:7): b <= _empty_/n53.b.
             |[9:10..9:11): J => _empty_/n53.O.K.
             |[9:12..9:14): :: => scala/collection/immutable/List#`::`().
             |[9:15..9:18): Nil => scala/collection/immutable/Nil.
             |[10:6..10:7): c <= _empty_/n53.c.
             |[10:10..10:11): A => _empty_/n53.A.
             |[10:12..10:14): :: => scala/collection/immutable/List#`::`().
             |[10:15..10:18): Nil => scala/collection/immutable/Nil.
             |[11:6..11:7): d <= _empty_/n53.d.
             |[11:11..11:12): K => _empty_/n53.K.
             |[11:14..11:16): :: => scala/collection/immutable/List#`::`().
             |[11:17..11:20): Nil => scala/collection/immutable/Nil.
             |[12:6..12:7): e <= _empty_/n53.e.
             |[12:12..12:13): K => _empty_/n53.K.
             |[12:14..12:15): + => scala/Int#`+`(+4).
             |[12:20..12:22): :: => scala/collection/immutable/List#`::`().
             |[12:23..12:26): Nil => scala/collection/immutable/Nil.
             |[13:6..13:7): f <= _empty_/n53.f.
             |[13:10..13:17): classOf => scala/Predef.classOf().
             |[13:18..13:24): String => scala/Predef.String#
             |[13:26..13:28): :: => scala/collection/immutable/List#`::`().
             |[13:29..13:32): Nil => scala/collection/immutable/Nil.
             |[14:6..14:7): g <= _empty_/n53.g.
             |[14:10..14:14): java => java/
             |[14:15..14:19): lang => java/lang/
             |[14:20..14:27): Integer => java/lang/Integer#
             |[14:28..14:37): MAX_VALUE => java/lang/Integer#MAX_VALUE.
             |[14:38..14:40): :: => scala/collection/immutable/List#`::`().
             |[14:41..14:44): Nil => scala/collection/immutable/Nil.
             |[15:6..15:7): h <= _empty_/n53.h.
             |[15:14..15:15): + => java/lang/String#`+`().
             |[15:16..15:17): K => _empty_/n53.K.
             |[15:18..15:20): :: => scala/collection/immutable/List#`::`().
             |[15:21..15:24): Nil => scala/collection/immutable/Nil.
             |[16:6..16:7): i <= _empty_/n53.i.
             |[16:10..16:11): K => _empty_/n53.K.
             |[16:12..16:18): toLong => scala/Int#toLong().
             |[16:19..16:21): :: => scala/collection/immutable/List#`::`().
             |[16:22..16:25): Nil => scala/collection/immutable/Nil.
             |[17:6..17:7): j <= _empty_/n53.j.
             |[17:10..17:11): O => _empty_/n53.O.
             |[17:12..17:13): S => _empty_/n53.O.S.
             |[17:14..17:16): +: => scala/collection/SeqLike#`+:`().
             |[17:17..17:20): Seq => scala/collection/Seq.
             |[18:6..18:7): k <= _empty_/n53.k.
             |[18:10..18:11): C => _empty_/n53.C.
             |[18:12..18:14): :: => scala/collection/immutable/List#`::`().
             |[18:15..18:18): Nil => scala/collection/immutable/Nil.
             |[19:6..19:7): l <= _empty_/n53.l.
             |[19:10..19:11): ! => scala/Boolean#`unary_!`().
             |[19:11..19:12): T => _empty_/n53.T.
             |[19:13..19:15): :: => scala/collection/immutable/List#`::`().
             |[19:16..19:19): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n53 <= _empty_/n53.
         |[1:9..1:10): O <= _empty_/n53.O.
         |[1:23..1:24): K <= _empty_/n53.O.K.
         |[1:40..1:41): S <= _empty_/n53.O.S.
         |[2:9..2:10): O => _empty_/n53.O.
         |[2:12..2:13): K => _empty_/n53.O.K.
         |[3:7..3:8): I <= _empty_/n53.I#
         |[3:11..3:14): Int => scala/Int#
         |[4:12..4:13): A <= _empty_/n53.A.
         |[4:15..4:16): I => _empty_/n53.I#
         |[5:12..5:13): K <= _empty_/n53.K.
         |[6:12..6:13): C <= _empty_/n53.C.
         |[7:12..7:13): T <= _empty_/n53.T.
         |[8:6..8:7): a <= _empty_/n53.a.
         |[8:10..8:11): O => _empty_/n53.O.
         |[8:12..8:13): K => _empty_/n53.O.K.
         |[8:14..8:16): :: => scala/collection/immutable/List#`::`().
         |[8:17..8:20): Nil => scala/package.Nil.
         |[9:6..9:7): b <= _empty_/n53.b.
         |[9:10..9:11): J => _empty_/n53.O.K.
         |[9:12..9:14): :: => scala/collection/immutable/List#`::`().
         |[9:15..9:18): Nil => scala/package.Nil.
         |[10:6..10:7): c <= _empty_/n53.c.
         |[10:10..10:11): A => _empty_/n53.A.
         |[10:12..10:14): :: => scala/collection/immutable/List#`::`().
         |[10:15..10:18): Nil => scala/package.Nil.
         |[11:6..11:7): d <= _empty_/n53.d.
         |[11:11..11:12): K => _empty_/n53.K.
         |[11:14..11:16): :: => scala/collection/immutable/List#`::`().
         |[11:17..11:20): Nil => scala/package.Nil.
         |[12:6..12:7): e <= _empty_/n53.e.
         |[12:12..12:13): K => _empty_/n53.K.
         |[12:14..12:15): + => scala/Int#`+`(+4).
         |[12:20..12:22): :: => scala/collection/immutable/List#`::`().
         |[12:23..12:26): Nil => scala/package.Nil.
         |[13:6..13:7): f <= _empty_/n53.f.
         |[13:10..13:17): classOf => scala/Predef.classOf().
         |[13:18..13:24): String => scala/Predef.String#
         |[13:26..13:28): :: => scala/collection/immutable/List#`::`().
         |[13:29..13:32): Nil => scala/package.Nil.
         |[14:6..14:7): g <= _empty_/n53.g.
         |[14:10..14:14): java => java/
         |[14:15..14:19): lang => java/lang/
         |[14:20..14:27): Integer => java/lang/Integer#
         |[14:28..14:37): MAX_VALUE => java/lang/Integer#MAX_VALUE.
         |[14:38..14:40): :: => scala/collection/immutable/List#`::`().
         |[14:41..14:44): Nil => scala/package.Nil.
         |[15:6..15:7): h <= _empty_/n53.h.
         |[15:14..15:15): + => java/lang/String#`+`().
         |[15:16..15:17): K => _empty_/n53.K.
         |[15:18..15:20): :: => scala/collection/immutable/List#`::`().
         |[15:21..15:24): Nil => scala/package.Nil.
         |[16:6..16:7): i <= _empty_/n53.i.
         |[16:10..16:11): K => _empty_/n53.K.
         |[16:12..16:18): toLong => scala/Int#toLong().
         |[16:19..16:21): :: => scala/collection/immutable/List#`::`().
         |[16:22..16:25): Nil => scala/package.Nil.
         |[17:6..17:7): j <= _empty_/n53.j.
         |[17:10..17:11): O => _empty_/n53.O.
         |[17:12..17:13): S => _empty_/n53.O.S.
         |[17:14..17:16): +: => scala/collection/SeqOps#`+:`().
         |[17:17..17:20): Seq => scala/package.Seq.
         |[18:6..18:7): k <= _empty_/n53.k.
         |[18:10..18:11): C => _empty_/n53.C.
         |[18:12..18:14): :: => scala/collection/immutable/List#`::`().
         |[18:15..18:18): Nil => scala/package.Nil.
         |[19:6..19:7): l <= _empty_/n53.l.
         |[19:10..19:11): ! => scala/Boolean#`unary_!`().
         |[19:11..19:12): T => _empty_/n53.T.
         |[19:13..19:15): :: => scala/collection/immutable/List#`::`().
         |[19:16..19:19): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operator kinds on constants",
    """|object n54 {
       |  final val K = 1
       |  class R { def ->:[A](a: A) = this; def *:(i: => Int) = this }
       |  val r = new R
       |  val buf = scala.collection.mutable.ListBuffer.empty[Int]
       |  val a = (K :: Nil) ::: Nil
       |  val b = List(K) ::: Nil
       |  val c = K +=: buf
       |  val d = K ->: r
       |  val e = K ->:[Int] r
       |  val f = K *: r
       |  val g = Nil.::(K)
       |  val h = K ::[Int] Nil
       |  val i = K +: Vector()
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n54 <= _empty_/n54.
             |[1:12..1:13): K <= _empty_/n54.K.
             |[2:8..2:9): R <= _empty_/n54.R#
             |[2:10..2:10):  <= _empty_/n54.R#`<init>`().
             |[2:16..2:19): ->: <= _empty_/n54.R#`->:`().
             |[2:20..2:21): A <= _empty_/n54.R#`->:`().[A]
             |[2:23..2:24): a <= _empty_/n54.R#`->:`().(a)
             |[2:26..2:27): A => _empty_/n54.R#`->:`().[A]
             |[2:41..2:43): *: <= _empty_/n54.R#`*:`().
             |[2:44..2:45): i <= _empty_/n54.R#`*:`().(i)
             |[2:50..2:53): Int => scala/Int#
             |[3:6..3:7): r <= _empty_/n54.r.
             |[3:14..3:15): R => _empty_/n54.R#
             |[3:15..3:15):  => _empty_/n54.R#`<init>`().
             |[4:6..4:9): buf <= _empty_/n54.buf.
             |[4:12..4:17): scala => scala/
             |[4:18..4:28): collection => scala/collection/
             |[4:29..4:36): mutable => scala/collection/mutable/
             |[4:37..4:47): ListBuffer => scala/collection/mutable/ListBuffer.
             |[4:48..4:53): empty => scala/collection/generic/GenericCompanion#empty().
             |[4:54..4:57): Int => scala/Int#
             |[5:6..5:7): a <= _empty_/n54.a.
             |[5:11..5:12): K => _empty_/n54.K.
             |[5:13..5:15): :: => scala/collection/immutable/List#`::`().
             |[5:16..5:19): Nil => scala/collection/immutable/Nil.
             |[5:21..5:24): ::: => scala/collection/immutable/List#`:::`().
             |[5:25..5:28): Nil => scala/collection/immutable/Nil.
             |[6:6..6:7): b <= _empty_/n54.b.
             |[6:10..6:14): List => scala/collection/immutable/List.
             |[6:15..6:16): K => _empty_/n54.K.
             |[6:18..6:21): ::: => scala/collection/immutable/List#`:::`().
             |[6:22..6:25): Nil => scala/collection/immutable/Nil.
             |[7:6..7:7): c <= _empty_/n54.c.
             |[7:10..7:11): K => _empty_/n54.K.
             |[7:12..7:15): +=: => scala/collection/mutable/ListBuffer#`+=:`().
             |[7:16..7:19): buf => _empty_/n54.buf.
             |[8:6..8:7): d <= _empty_/n54.d.
             |[8:10..8:11): K => _empty_/n54.K.
             |[8:12..8:15): ->: => _empty_/n54.R#`->:`().
             |[8:16..8:17): r => _empty_/n54.r.
             |[9:6..9:7): e <= _empty_/n54.e.
             |[9:10..9:11): K => _empty_/n54.K.
             |[9:12..9:15): ->: => _empty_/n54.R#`->:`().
             |[9:16..9:19): Int => scala/Int#
             |[9:21..9:22): r => _empty_/n54.r.
             |[10:6..10:7): f <= _empty_/n54.f.
             |[10:10..10:11): K => _empty_/n54.K.
             |[10:12..10:14): *: => _empty_/n54.R#`*:`().
             |[10:15..10:16): r => _empty_/n54.r.
             |[11:6..11:7): g <= _empty_/n54.g.
             |[11:10..11:13): Nil => scala/collection/immutable/Nil.
             |[11:14..11:16): :: => scala/collection/immutable/List#`::`().
             |[11:17..11:18): K => _empty_/n54.K.
             |[12:6..12:7): h <= _empty_/n54.h.
             |[12:10..12:11): K => _empty_/n54.K.
             |[12:12..12:14): :: => scala/collection/immutable/List#`::`().
             |[12:15..12:18): Int => scala/Int#
             |[12:20..12:23): Nil => scala/collection/immutable/Nil.
             |[13:6..13:7): i <= _empty_/n54.i.
             |[13:10..13:11): K => _empty_/n54.K.
             |[13:12..13:14): +: => scala/collection/immutable/Vector#`+:`().
             |[13:15..13:21): Vector => scala/package.Vector.
             |""".stripMargin
      },
      """|[0:7..0:10): n54 <= _empty_/n54.
         |[1:12..1:13): K <= _empty_/n54.K.
         |[2:8..2:9): R <= _empty_/n54.R#
         |[2:10..2:10):  <= _empty_/n54.R#`<init>`().
         |[2:16..2:19): ->: <= _empty_/n54.R#`->:`().
         |[2:20..2:21): A <= _empty_/n54.R#`->:`().[A]
         |[2:23..2:24): a <= _empty_/n54.R#`->:`().(a)
         |[2:26..2:27): A => _empty_/n54.R#`->:`().[A]
         |[2:41..2:43): *: <= _empty_/n54.R#`*:`().
         |[2:44..2:45): i <= _empty_/n54.R#`*:`().(i)
         |[2:50..2:53): Int => scala/Int#
         |[3:6..3:7): r <= _empty_/n54.r.
         |[3:14..3:15): R => _empty_/n54.R#
         |[3:15..3:15):  => _empty_/n54.R#`<init>`().
         |[4:6..4:9): buf <= _empty_/n54.buf.
         |[4:12..4:17): scala => scala/
         |[4:18..4:28): collection => scala/collection/
         |[4:29..4:36): mutable => scala/collection/mutable/
         |[4:37..4:47): ListBuffer => scala/collection/mutable/ListBuffer.
         |[4:48..4:53): empty => scala/collection/mutable/ListBuffer.empty().
         |[4:54..4:57): Int => scala/Int#
         |[5:6..5:7): a <= _empty_/n54.a.
         |[5:11..5:12): K => _empty_/n54.K.
         |[5:13..5:15): :: => scala/collection/immutable/List#`::`().
         |[5:16..5:19): Nil => scala/package.Nil.
         |[5:21..5:24): ::: => scala/collection/immutable/List#`:::`().
         |[5:25..5:28): Nil => scala/package.Nil.
         |[6:6..6:7): b <= _empty_/n54.b.
         |[6:10..6:14): List => scala/package.List.
         |[6:15..6:16): K => _empty_/n54.K.
         |[6:18..6:21): ::: => scala/collection/immutable/List#`:::`().
         |[6:22..6:25): Nil => scala/package.Nil.
         |[7:6..7:7): c <= _empty_/n54.c.
         |[7:10..7:11): K => _empty_/n54.K.
         |[7:12..7:15): +=: => scala/collection/mutable/Buffer#`+=:`().
         |[7:16..7:19): buf => _empty_/n54.buf.
         |[8:6..8:7): d <= _empty_/n54.d.
         |[8:10..8:11): K => _empty_/n54.K.
         |[8:12..8:15): ->: => _empty_/n54.R#`->:`().
         |[8:16..8:17): r => _empty_/n54.r.
         |[9:6..9:7): e <= _empty_/n54.e.
         |[9:10..9:11): K => _empty_/n54.K.
         |[9:12..9:15): ->: => _empty_/n54.R#`->:`().
         |[9:16..9:19): Int => scala/Int#
         |[9:21..9:22): r => _empty_/n54.r.
         |[10:6..10:7): f <= _empty_/n54.f.
         |[10:10..10:11): K => _empty_/n54.K.
         |[10:12..10:14): *: => _empty_/n54.R#`*:`().
         |[10:15..10:16): r => _empty_/n54.r.
         |[11:6..11:7): g <= _empty_/n54.g.
         |[11:10..11:13): Nil => scala/package.Nil.
         |[11:14..11:16): :: => scala/collection/immutable/List#`::`().
         |[11:17..11:18): K => _empty_/n54.K.
         |[12:6..12:7): h <= _empty_/n54.h.
         |[12:10..12:11): K => _empty_/n54.K.
         |[12:12..12:14): :: => scala/collection/immutable/List#`::`().
         |[12:15..12:18): Int => scala/Int#
         |[12:20..12:23): Nil => scala/package.Nil.
         |[13:6..13:7): i <= _empty_/n54.i.
         |[13:10..13:11): K => _empty_/n54.K.
         |[13:12..13:14): +: => scala/collection/SeqOps#`+:`().
         |[13:15..13:21): Vector => scala/package.Vector.
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operators on constants in other places",
    """|object n55 {
       |  final val K = 1
       |  def f(l: List[Int]) = l
       |  def g = { K :: Nil; K +: Vector(); () }
       |  val a = f(K :: Nil)
       |  val b = f(l = K :: Nil)
       |  var l = List(1)
       |  def h = { l ::= K; l +:= K }
       |  def m(x: Any) = x match { case K :: _ => 1; case _ => 2 }
       |  val c = if (true) K :: Nil else Nil
       |  val d = List(K :: Nil)
       |  def n = K :: Nil
       |  lazy val e = K :: Nil
       |  val o = for (i <- K :: Nil) yield i
       |  class B(l: List[Int])
       |  class D extends B(K :: Nil)
       |  def p(l: List[Int] = K :: Nil) = l
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n55 <= _empty_/n55.
             |[1:12..1:13): K <= _empty_/n55.K.
             |[2:6..2:7): f <= _empty_/n55.f().
             |[2:8..2:9): l <= _empty_/n55.f().(l)
             |[2:11..2:15): List => scala/package.List#
             |[2:16..2:19): Int => scala/Int#
             |[2:24..2:25): l => _empty_/n55.f().(l)
             |[3:6..3:7): g <= _empty_/n55.g().
             |[3:12..3:13): K => _empty_/n55.K.
             |[3:14..3:16): :: => scala/collection/immutable/List#`::`().
             |[3:17..3:20): Nil => scala/collection/immutable/Nil.
             |[3:22..3:23): K => _empty_/n55.K.
             |[3:24..3:26): +: => scala/collection/immutable/Vector#`+:`().
             |[3:27..3:33): Vector => scala/package.Vector.
             |[4:6..4:7): a <= _empty_/n55.a.
             |[4:10..4:11): f => _empty_/n55.f().
             |[4:12..4:13): K => _empty_/n55.K.
             |[4:14..4:16): :: => scala/collection/immutable/List#`::`().
             |[4:17..4:20): Nil => scala/collection/immutable/Nil.
             |[5:6..5:7): b <= _empty_/n55.b.
             |[5:10..5:11): f => _empty_/n55.f().
             |[5:12..5:13): l => _empty_/n55.f().(l)
             |[5:16..5:17): K => _empty_/n55.K.
             |[5:18..5:20): :: => scala/collection/immutable/List#`::`().
             |[5:21..5:24): Nil => scala/collection/immutable/Nil.
             |[6:6..6:7): l <= _empty_/n55.l().
             |[6:10..6:14): List => scala/collection/immutable/List.
             |[7:6..7:7): h <= _empty_/n55.h().
             |[7:12..7:13): l => _empty_/n55.`l_=`().
             |[7:12..7:13): l => _empty_/n55.l().
             |[7:14..7:17): ::= => scala/collection/immutable/List#`::`().
             |[7:18..7:19): K => _empty_/n55.K.
             |[7:21..7:22): l => _empty_/n55.`l_=`().
             |[7:21..7:22): l => _empty_/n55.l().
             |[7:23..7:26): +:= => scala/collection/immutable/List#`+:`().
             |[7:27..7:28): K => _empty_/n55.K.
             |[8:6..8:7): m <= _empty_/n55.m().
             |[8:8..8:9): x <= _empty_/n55.m().(x)
             |[8:11..8:14): Any => scala/Any#
             |[8:18..8:19): x => _empty_/n55.m().(x)
             |[8:33..8:34): K => _empty_/n55.K.
             |[8:35..8:37): :: => scala/package.`::`.
             |[9:6..9:7): c <= _empty_/n55.c.
             |[9:20..9:21): K => _empty_/n55.K.
             |[9:22..9:24): :: => scala/collection/immutable/List#`::`().
             |[9:25..9:28): Nil => scala/collection/immutable/Nil.
             |[9:34..9:37): Nil => scala/collection/immutable/Nil.
             |[10:6..10:7): d <= _empty_/n55.d.
             |[10:10..10:14): List => scala/collection/immutable/List.
             |[10:15..10:16): K => _empty_/n55.K.
             |[10:17..10:19): :: => scala/collection/immutable/List#`::`().
             |[10:20..10:23): Nil => scala/collection/immutable/Nil.
             |[11:6..11:7): n <= _empty_/n55.n().
             |[11:10..11:11): K => _empty_/n55.K.
             |[11:12..11:14): :: => scala/collection/immutable/List#`::`().
             |[11:15..11:18): Nil => scala/collection/immutable/Nil.
             |[12:11..12:12): e <= _empty_/n55.e.
             |[12:15..12:16): K => _empty_/n55.K.
             |[12:17..12:19): :: => scala/collection/immutable/List#`::`().
             |[12:20..12:23): Nil => scala/collection/immutable/Nil.
             |[13:6..13:7): o <= _empty_/n55.o.
             |[13:15..13:16): i <= local0
             |[13:20..13:21): K => _empty_/n55.K.
             |[13:22..13:24): :: => scala/collection/immutable/List#`::`().
             |[13:25..13:28): Nil => scala/collection/immutable/Nil.
             |[13:36..13:37): i => local0
             |[14:8..14:9): B <= _empty_/n55.B#
             |[14:9..14:9):  <= _empty_/n55.B#`<init>`().
             |[14:10..14:11): l <= _empty_/n55.B#`<init>`().(l)
             |[14:10..14:11): l <= _empty_/n55.B#l.
             |[14:13..14:17): List => scala/package.List#
             |[14:18..14:21): Int => scala/Int#
             |[15:8..15:9): D <= _empty_/n55.D#
             |[15:10..15:10):  <= _empty_/n55.D#`<init>`().
             |[15:18..15:19): B => _empty_/n55.B#
             |[15:19..15:19):  => _empty_/n55.B#`<init>`().
             |[15:20..15:21): K => _empty_/n55.K.
             |[15:22..15:24): :: => scala/collection/immutable/List#`::`().
             |[15:25..15:28): Nil => scala/collection/immutable/Nil.
             |[16:6..16:7): p <= _empty_/n55.p().
             |[16:8..16:9): l <= _empty_/n55.p().(l)
             |[16:11..16:15): List => scala/package.List#
             |[16:16..16:19): Int => scala/Int#
             |[16:23..16:24): K => _empty_/n55.K.
             |[16:25..16:27): :: => scala/collection/immutable/List#`::`().
             |[16:28..16:31): Nil => scala/collection/immutable/Nil.
             |[16:35..16:36): l => _empty_/n55.p().(l)
             |""".stripMargin
      },
      """|[0:7..0:10): n55 <= _empty_/n55.
         |[1:12..1:13): K <= _empty_/n55.K.
         |[2:6..2:7): f <= _empty_/n55.f().
         |[2:8..2:9): l <= _empty_/n55.f().(l)
         |[2:11..2:15): List => scala/package.List#
         |[2:16..2:19): Int => scala/Int#
         |[2:24..2:25): l => _empty_/n55.f().(l)
         |[3:6..3:7): g <= _empty_/n55.g().
         |[3:12..3:13): K => _empty_/n55.K.
         |[3:14..3:16): :: => scala/collection/immutable/List#`::`().
         |[3:17..3:20): Nil => scala/package.Nil.
         |[3:22..3:23): K => _empty_/n55.K.
         |[3:24..3:26): +: => scala/collection/SeqOps#`+:`().
         |[3:27..3:33): Vector => scala/package.Vector.
         |[4:6..4:7): a <= _empty_/n55.a.
         |[4:10..4:11): f => _empty_/n55.f().
         |[4:12..4:13): K => _empty_/n55.K.
         |[4:14..4:16): :: => scala/collection/immutable/List#`::`().
         |[4:17..4:20): Nil => scala/package.Nil.
         |[5:6..5:7): b <= _empty_/n55.b.
         |[5:10..5:11): f => _empty_/n55.f().
         |[5:12..5:13): l => _empty_/n55.f().(l)
         |[5:16..5:17): K => _empty_/n55.K.
         |[5:18..5:20): :: => scala/collection/immutable/List#`::`().
         |[5:21..5:24): Nil => scala/package.Nil.
         |[6:6..6:7): l <= _empty_/n55.l().
         |[6:10..6:14): List => scala/package.List.
         |[7:6..7:7): h <= _empty_/n55.h().
         |[7:12..7:13): l => _empty_/n55.`l_=`().
         |[7:12..7:13): l => _empty_/n55.l().
         |[7:14..7:17): ::= => scala/collection/immutable/List#`::`().
         |[7:18..7:19): K => _empty_/n55.K.
         |[7:21..7:22): l => _empty_/n55.`l_=`().
         |[7:21..7:22): l => _empty_/n55.l().
         |[7:23..7:26): +:= => scala/collection/SeqOps#`+:`().
         |[7:27..7:28): K => _empty_/n55.K.
         |[8:6..8:7): m <= _empty_/n55.m().
         |[8:8..8:9): x <= _empty_/n55.m().(x)
         |[8:11..8:14): Any => scala/Any#
         |[8:18..8:19): x => _empty_/n55.m().(x)
         |[8:33..8:34): K => _empty_/n55.K.
         |[8:35..8:37): :: => scala/package.`::`.
         |[9:6..9:7): c <= _empty_/n55.c.
         |[9:20..9:21): K => _empty_/n55.K.
         |[9:22..9:24): :: => scala/collection/immutable/List#`::`().
         |[9:25..9:28): Nil => scala/package.Nil.
         |[9:34..9:37): Nil => scala/package.Nil.
         |[10:6..10:7): d <= _empty_/n55.d.
         |[10:10..10:14): List => scala/package.List.
         |[10:15..10:16): K => _empty_/n55.K.
         |[10:17..10:19): :: => scala/collection/immutable/List#`::`().
         |[10:20..10:23): Nil => scala/package.Nil.
         |[11:6..11:7): n <= _empty_/n55.n().
         |[11:10..11:11): K => _empty_/n55.K.
         |[11:12..11:14): :: => scala/collection/immutable/List#`::`().
         |[11:15..11:18): Nil => scala/package.Nil.
         |[12:11..12:12): e <= _empty_/n55.e.
         |[12:15..12:16): K => _empty_/n55.K.
         |[12:17..12:19): :: => scala/collection/immutable/List#`::`().
         |[12:20..12:23): Nil => scala/package.Nil.
         |[13:6..13:7): o <= _empty_/n55.o.
         |[13:15..13:16): i <= local0
         |[13:20..13:21): K => _empty_/n55.K.
         |[13:22..13:24): :: => scala/collection/immutable/List#`::`().
         |[13:25..13:28): Nil => scala/package.Nil.
         |[13:36..13:37): i => local0
         |[14:8..14:9): B <= _empty_/n55.B#
         |[14:9..14:9):  <= _empty_/n55.B#`<init>`().
         |[14:10..14:11): l <= _empty_/n55.B#`<init>`().(l)
         |[14:10..14:11): l <= _empty_/n55.B#l.
         |[14:13..14:17): List => scala/package.List#
         |[14:18..14:21): Int => scala/Int#
         |[15:8..15:9): D <= _empty_/n55.D#
         |[15:10..15:10):  <= _empty_/n55.D#`<init>`().
         |[15:18..15:19): B => _empty_/n55.B#
         |[15:19..15:19):  => _empty_/n55.B#`<init>`().
         |[15:20..15:21): K => _empty_/n55.K.
         |[15:22..15:24): :: => scala/collection/immutable/List#`::`().
         |[15:25..15:28): Nil => scala/package.Nil.
         |[16:6..16:7): p <= _empty_/n55.p().
         |[16:8..16:9): l <= _empty_/n55.p().(l)
         |[16:11..16:15): List => scala/package.List#
         |[16:16..16:19): Int => scala/Int#
         |[16:23..16:24): K => _empty_/n55.K.
         |[16:25..16:27): :: => scala/collection/immutable/List#`::`().
         |[16:28..16:31): Nil => scala/package.Nil.
         |[16:35..16:36): l => _empty_/n55.p().(l)
         |""".stripMargin,
    ),
  )

  occurrences(
    "named and default arguments with constants",
    """|object n56 {
       |  final val K = 1
       |  val x = 1
       |  def f(a: Int, b: Int) = a
       |  def g(a: Int = K + 1, b: Int = 0) = a
       |  case class P(a: Int, b: Int)
       |  val a = f(b = K + 1, a = x)
       |  val b = f(b = Int.MaxValue, a = -K)
       |  val c = g(b = K)
       |  val d = g()
       |  val e = P(1, 2).copy(b = K + 1)
       |}
       |""".stripMargin,
    """|[0:7..0:10): n56 <= _empty_/n56.
       |[1:12..1:13): K <= _empty_/n56.K.
       |[2:6..2:7): x <= _empty_/n56.x.
       |[3:6..3:7): f <= _empty_/n56.f().
       |[3:8..3:9): a <= _empty_/n56.f().(a)
       |[3:11..3:14): Int => scala/Int#
       |[3:16..3:17): b <= _empty_/n56.f().(b)
       |[3:19..3:22): Int => scala/Int#
       |[3:26..3:27): a => _empty_/n56.f().(a)
       |[4:6..4:7): g <= _empty_/n56.g().
       |[4:8..4:9): a <= _empty_/n56.g().(a)
       |[4:11..4:14): Int => scala/Int#
       |[4:17..4:18): K => _empty_/n56.K.
       |[4:19..4:20): + => scala/Int#`+`(+4).
       |[4:24..4:25): b <= _empty_/n56.g().(b)
       |[4:27..4:30): Int => scala/Int#
       |[4:38..4:39): a => _empty_/n56.g().(a)
       |[5:13..5:14): P <= _empty_/n56.P#
       |[5:14..5:14):  <= _empty_/n56.P#`<init>`().
       |[5:15..5:16): a <= _empty_/n56.P#`<init>`().(a)
       |[5:15..5:16): a <= _empty_/n56.P#a.
       |[5:18..5:21): Int => scala/Int#
       |[5:23..5:24): b <= _empty_/n56.P#`<init>`().(b)
       |[5:23..5:24): b <= _empty_/n56.P#b.
       |[5:26..5:29): Int => scala/Int#
       |[6:6..6:7): a <= _empty_/n56.a.
       |[6:10..6:11): f => _empty_/n56.f().
       |[6:12..6:13): b => _empty_/n56.f().(b)
       |[6:16..6:17): K => _empty_/n56.K.
       |[6:18..6:19): + => scala/Int#`+`(+4).
       |[6:23..6:24): a => _empty_/n56.f().(a)
       |[6:27..6:28): x => _empty_/n56.x.
       |[7:6..7:7): b <= _empty_/n56.b.
       |[7:10..7:11): f => _empty_/n56.f().
       |[7:12..7:13): b => _empty_/n56.f().(b)
       |[7:16..7:19): Int => scala/Int.
       |[7:20..7:28): MaxValue => scala/Int.MaxValue.
       |[7:30..7:31): a => _empty_/n56.f().(a)
       |[7:34..7:35): - => scala/Int#`unary_-`().
       |[7:35..7:36): K => _empty_/n56.K.
       |[8:6..8:7): c <= _empty_/n56.c.
       |[8:10..8:11): g => _empty_/n56.g().
       |[8:12..8:13): b => _empty_/n56.g().(b)
       |[8:16..8:17): K => _empty_/n56.K.
       |[9:6..9:7): d <= _empty_/n56.d.
       |[9:10..9:11): g => _empty_/n56.g().
       |[10:6..10:7): e <= _empty_/n56.e.
       |[10:10..10:11): P => _empty_/n56.P.
       |[10:18..10:22): copy => _empty_/n56.P#copy().
       |[10:23..10:24): b => _empty_/n56.P#copy().(b)
       |[10:27..10:28): K => _empty_/n56.K.
       |[10:29..10:30): + => scala/Int#`+`(+4).
       |""".stripMargin,
  )

  occurrences(
    "interpolators with constants",
    """|object n57 {
       |  final val K = 1
       |  final val S = "a"
       |  val a = s"$K"
       |  val b = s"a${K + 1}b$S"
       |  val c = raw"$S"
       |}
       |""".stripMargin,
    """|[0:7..0:10): n57 <= _empty_/n57.
       |[1:12..1:13): K <= _empty_/n57.K.
       |[2:12..2:13): S <= _empty_/n57.S.
       |[3:6..3:7): a <= _empty_/n57.a.
       |[3:10..3:11): s => scala/StringContext#s().
       |[3:13..3:14): K => _empty_/n57.K.
       |[4:6..4:7): b <= _empty_/n57.b.
       |[4:10..4:11): s => scala/StringContext#s().
       |[4:15..4:16): K => _empty_/n57.K.
       |[4:17..4:18): + => scala/Int#`+`(+4).
       |[4:23..4:24): S => _empty_/n57.S.
       |[5:6..5:7): c <= _empty_/n57.c.
       |[5:10..5:13): raw => scala/StringContext#raw().
       |[5:15..5:16): S => _empty_/n57.S.
       |""".stripMargin,
  )

  occurrences(
    "right-associative operators on folded and adapted constants",
    """|object n58 {
       |  class A(l: List[Any]) extends scala.annotation.StaticAnnotation
       |  final val K = 1
       |  final val S = "a"
       |  val a = "a" + S :: Nil
       |  val b = K + 1L :: Nil
       |  val c = K :: (Nil: List[Long])
       |  val d = { K } :: Nil
       |  val e = 1 + 1 :: Nil
       |  val f = s"${K :: Nil}"
       |  @A(K :: Nil) val g = 1
       |  val h = S + "b" :: Nil
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n58 <= _empty_/n58.
             |[1:8..1:9): A <= _empty_/n58.A#
             |[1:9..1:9):  <= _empty_/n58.A#`<init>`().
             |[1:10..1:11): l <= _empty_/n58.A#`<init>`().(l)
             |[1:10..1:11): l <= _empty_/n58.A#l.
             |[1:13..1:17): List => scala/package.List#
             |[1:18..1:21): Any => scala/Any#
             |[1:32..1:37): scala => scala/
             |[1:38..1:48): annotation => scala/annotation/
             |[1:49..1:65): StaticAnnotation => scala/annotation/StaticAnnotation#
             |[1:65..1:65):  => scala/annotation/Annotation#`<init>`().
             |[2:12..2:13): K <= _empty_/n58.K.
             |[3:12..3:13): S <= _empty_/n58.S.
             |[4:6..4:7): a <= _empty_/n58.a.
             |[4:14..4:15): + => java/lang/String#`+`().
             |[4:16..4:17): S => _empty_/n58.S.
             |[4:18..4:20): :: => scala/collection/immutable/List#`::`().
             |[4:21..4:24): Nil => scala/collection/immutable/Nil.
             |[5:6..5:7): b <= _empty_/n58.b.
             |[5:10..5:11): K => _empty_/n58.K.
             |[5:12..5:13): + => scala/Int#`+`(+5).
             |[5:17..5:19): :: => scala/collection/immutable/List#`::`().
             |[5:20..5:23): Nil => scala/collection/immutable/Nil.
             |[6:6..6:7): c <= _empty_/n58.c.
             |[6:10..6:11): K => _empty_/n58.K.
             |[6:12..6:14): :: => scala/collection/immutable/List#`::`().
             |[6:16..6:19): Nil => scala/collection/immutable/Nil.
             |[6:21..6:25): List => scala/package.List#
             |[6:26..6:30): Long => scala/Long#
             |[7:6..7:7): d <= _empty_/n58.d.
             |[7:12..7:13): K => _empty_/n58.K.
             |[7:16..7:18): :: => scala/collection/immutable/List#`::`().
             |[7:19..7:22): Nil => scala/collection/immutable/Nil.
             |[8:6..8:7): e <= _empty_/n58.e.
             |[8:12..8:13): + => scala/Int#`+`(+4).
             |[8:16..8:18): :: => scala/collection/immutable/List#`::`().
             |[8:19..8:22): Nil => scala/collection/immutable/Nil.
             |[9:6..9:7): f <= _empty_/n58.f.
             |[9:10..9:11): s => scala/StringContext#s().
             |[9:14..9:15): K => _empty_/n58.K.
             |[9:16..9:18): :: => scala/collection/immutable/List#`::`().
             |[9:19..9:22): Nil => scala/collection/immutable/Nil.
             |[10:3..10:4): A => _empty_/n58.A#
             |[10:4..10:4):  => _empty_/n58.A#`<init>`().
             |[10:5..10:6): K => _empty_/n58.K.
             |[10:7..10:9): :: => scala/collection/immutable/List#`::`().
             |[10:10..10:13): Nil => scala/collection/immutable/Nil.
             |[10:19..10:20): g <= _empty_/n58.g.
             |[11:6..11:7): h <= _empty_/n58.h.
             |[11:10..11:11): S => _empty_/n58.S.
             |[11:12..11:13): + => java/lang/String#`+`().
             |[11:18..11:20): :: => scala/collection/immutable/List#`::`().
             |[11:21..11:24): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n58 <= _empty_/n58.
         |[1:8..1:9): A <= _empty_/n58.A#
         |[1:9..1:9):  <= _empty_/n58.A#`<init>`().
         |[1:10..1:11): l <= _empty_/n58.A#`<init>`().(l)
         |[1:10..1:11): l <= _empty_/n58.A#l.
         |[1:13..1:17): List => scala/package.List#
         |[1:18..1:21): Any => scala/Any#
         |[1:32..1:37): scala => scala/
         |[1:38..1:48): annotation => scala/annotation/
         |[1:49..1:65): StaticAnnotation => scala/annotation/StaticAnnotation#
         |[1:65..1:65):  => scala/annotation/Annotation#`<init>`().
         |[2:12..2:13): K <= _empty_/n58.K.
         |[3:12..3:13): S <= _empty_/n58.S.
         |[4:6..4:7): a <= _empty_/n58.a.
         |[4:14..4:15): + => java/lang/String#`+`().
         |[4:16..4:17): S => _empty_/n58.S.
         |[4:18..4:20): :: => scala/collection/immutable/List#`::`().
         |[4:21..4:24): Nil => scala/package.Nil.
         |[5:6..5:7): b <= _empty_/n58.b.
         |[5:10..5:11): K => _empty_/n58.K.
         |[5:12..5:13): + => scala/Int#`+`(+5).
         |[5:17..5:19): :: => scala/collection/immutable/List#`::`().
         |[5:20..5:23): Nil => scala/package.Nil.
         |[6:6..6:7): c <= _empty_/n58.c.
         |[6:10..6:11): K => _empty_/n58.K.
         |[6:12..6:14): :: => scala/collection/immutable/List#`::`().
         |[6:16..6:19): Nil => scala/package.Nil.
         |[6:21..6:25): List => scala/package.List#
         |[6:26..6:30): Long => scala/Long#
         |[7:6..7:7): d <= _empty_/n58.d.
         |[7:12..7:13): K => _empty_/n58.K.
         |[7:16..7:18): :: => scala/collection/immutable/List#`::`().
         |[7:19..7:22): Nil => scala/package.Nil.
         |[8:6..8:7): e <= _empty_/n58.e.
         |[8:12..8:13): + => scala/Int#`+`(+4).
         |[8:16..8:18): :: => scala/collection/immutable/List#`::`().
         |[8:19..8:22): Nil => scala/package.Nil.
         |[9:6..9:7): f <= _empty_/n58.f.
         |[9:10..9:11): s => scala/StringContext#s().
         |[9:14..9:15): K => _empty_/n58.K.
         |[9:16..9:18): :: => scala/collection/immutable/List#`::`().
         |[9:19..9:22): Nil => scala/package.Nil.
         |[10:3..10:4): A => _empty_/n58.A#
         |[10:4..10:4):  => _empty_/n58.A#`<init>`().
         |[10:5..10:6): K => _empty_/n58.K.
         |[10:7..10:9): :: => scala/collection/immutable/List#`::`().
         |[10:10..10:13): Nil => scala/package.Nil.
         |[10:19..10:20): g <= _empty_/n58.g.
         |[11:6..11:7): h <= _empty_/n58.h.
         |[11:10..11:11): S => _empty_/n58.S.
         |[11:12..11:13): + => java/lang/String#`+`().
         |[11:18..11:20): :: => scala/collection/immutable/List#`::`().
         |[11:21..11:24): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  if (ScalaVersion.is213) occurrences(
    "right-associative operators on literal-typed constants",
    """|object n59 {
       |  final val K = 1
       |  final val L: 1 = 1
       |  val a = (K: 1) :: Nil
       |  val b = L :: Nil
       |}
       |""".stripMargin,
    """|[0:7..0:10): n59 <= _empty_/n59.
       |[1:12..1:13): K <= _empty_/n59.K.
       |[2:12..2:13): L <= _empty_/n59.L.
       |[3:6..3:7): a <= _empty_/n59.a.
       |[3:11..3:12): K => _empty_/n59.K.
       |[3:17..3:19): :: => scala/collection/immutable/List#`::`().
       |[3:20..3:23): Nil => scala/package.Nil.
       |[4:6..4:7): b <= _empty_/n59.b.
       |[4:10..4:11): L => _empty_/n59.L.
       |[4:12..4:14): :: => scala/collection/immutable/List#`::`().
       |[4:15..4:18): Nil => scala/package.Nil.
       |""".stripMargin,
  )

  occurrences(
    "pattern definitions with right-associative operators on constants",
    """|object n60 {
       |  final val K = 1
       |  val (p, q) = (K :: Nil, 1)
       |  def m = { val (r, s) = (K :: Nil, 1); r }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n60 <= _empty_/n60.
             |[1:12..1:13): K <= _empty_/n60.K.
             |[2:7..2:8): p <= _empty_/n60.p.
             |[2:10..2:11): q <= _empty_/n60.q.
             |[2:16..2:17): K => _empty_/n60.K.
             |[2:18..2:20): :: => scala/collection/immutable/List#`::`().
             |[2:21..2:24): Nil => scala/collection/immutable/Nil.
             |[3:6..3:7): m <= _empty_/n60.m().
             |[3:17..3:18): r <= local0
             |[3:20..3:21): s <= local1
             |[3:26..3:27): K => _empty_/n60.K.
             |[3:28..3:30): :: => scala/collection/immutable/List#`::`().
             |[3:31..3:34): Nil => scala/collection/immutable/Nil.
             |[3:40..3:41): r => local0
             |""".stripMargin
      },
      """|[0:7..0:10): n60 <= _empty_/n60.
         |[1:12..1:13): K <= _empty_/n60.K.
         |[2:7..2:8): p <= _empty_/n60.p.
         |[2:10..2:11): q <= _empty_/n60.q.
         |[2:16..2:17): K => _empty_/n60.K.
         |[2:18..2:20): :: => scala/collection/immutable/List#`::`().
         |[2:21..2:24): Nil => scala/package.Nil.
         |[3:6..3:7): m <= _empty_/n60.m().
         |[3:17..3:18): r <= local0
         |[3:20..3:21): s <= local1
         |[3:26..3:27): K => _empty_/n60.K.
         |[3:28..3:30): :: => scala/collection/immutable/List#`::`().
         |[3:31..3:34): Nil => scala/package.Nil.
         |[3:40..3:41): r => local0
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operators on constants in named arguments and defaults",
    """|object n62 {
       |  final val K = 1
       |  val x = 2
       |  def f(a: Int, b: List[Int]) = b
       |  val a = f(b = K :: Nil, a = x)
       |  def m = { def p(l: List[Int] = K :: Nil) = l; p() }
       |  class C(l: List[Int] = K :: Nil)
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n62 <= _empty_/n62.
             |[1:12..1:13): K <= _empty_/n62.K.
             |[2:6..2:7): x <= _empty_/n62.x.
             |[3:6..3:7): f <= _empty_/n62.f().
             |[3:8..3:9): a <= _empty_/n62.f().(a)
             |[3:11..3:14): Int => scala/Int#
             |[3:16..3:17): b <= _empty_/n62.f().(b)
             |[3:19..3:23): List => scala/package.List#
             |[3:24..3:27): Int => scala/Int#
             |[3:32..3:33): b => _empty_/n62.f().(b)
             |[4:6..4:7): a <= _empty_/n62.a.
             |[4:10..4:11): f => _empty_/n62.f().
             |[4:12..4:13): b => _empty_/n62.f().(b)
             |[4:16..4:17): K => _empty_/n62.K.
             |[4:18..4:20): :: => scala/collection/immutable/List#`::`().
             |[4:21..4:24): Nil => scala/collection/immutable/Nil.
             |[4:26..4:27): a => _empty_/n62.f().(a)
             |[4:30..4:31): x => _empty_/n62.x.
             |[5:6..5:7): m <= _empty_/n62.m().
             |[5:16..5:17): p <= local0
             |[5:18..5:19): l <= local1
             |[5:21..5:25): List => scala/package.List#
             |[5:26..5:29): Int => scala/Int#
             |[5:33..5:34): K => _empty_/n62.K.
             |[5:35..5:37): :: => scala/collection/immutable/List#`::`().
             |[5:38..5:41): Nil => scala/collection/immutable/Nil.
             |[5:45..5:46): l => local1
             |[5:48..5:49): p => local0
             |[6:8..6:9): C <= _empty_/n62.C#
             |[6:9..6:9):  <= _empty_/n62.C#`<init>`().
             |[6:10..6:11): l <= _empty_/n62.C#`<init>`().(l)
             |[6:10..6:11): l <= _empty_/n62.C#l.
             |[6:13..6:17): List => scala/package.List#
             |[6:18..6:21): Int => scala/Int#
             |[6:25..6:26): K => _empty_/n62.K.
             |[6:27..6:29): :: => scala/collection/immutable/List#`::`().
             |[6:30..6:33): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n62 <= _empty_/n62.
         |[1:12..1:13): K <= _empty_/n62.K.
         |[2:6..2:7): x <= _empty_/n62.x.
         |[3:6..3:7): f <= _empty_/n62.f().
         |[3:8..3:9): a <= _empty_/n62.f().(a)
         |[3:11..3:14): Int => scala/Int#
         |[3:16..3:17): b <= _empty_/n62.f().(b)
         |[3:19..3:23): List => scala/package.List#
         |[3:24..3:27): Int => scala/Int#
         |[3:32..3:33): b => _empty_/n62.f().(b)
         |[4:6..4:7): a <= _empty_/n62.a.
         |[4:10..4:11): f => _empty_/n62.f().
         |[4:12..4:13): b => _empty_/n62.f().(b)
         |[4:16..4:17): K => _empty_/n62.K.
         |[4:18..4:20): :: => scala/collection/immutable/List#`::`().
         |[4:21..4:24): Nil => scala/package.Nil.
         |[4:26..4:27): a => _empty_/n62.f().(a)
         |[4:30..4:31): x => _empty_/n62.x.
         |[5:6..5:7): m <= _empty_/n62.m().
         |[5:16..5:17): p <= local0
         |[5:18..5:19): l <= local1
         |[5:21..5:25): List => scala/package.List#
         |[5:26..5:29): Int => scala/Int#
         |[5:33..5:34): K => _empty_/n62.K.
         |[5:35..5:37): :: => scala/collection/immutable/List#`::`().
         |[5:38..5:41): Nil => scala/package.Nil.
         |[5:45..5:46): l => local1
         |[5:48..5:49): p => local0
         |[6:8..6:9): C <= _empty_/n62.C#
         |[6:9..6:9):  <= _empty_/n62.C#`<init>`().
         |[6:10..6:11): l <= _empty_/n62.C#`<init>`().(l)
         |[6:10..6:11): l <= _empty_/n62.C#l.
         |[6:13..6:17): List => scala/package.List#
         |[6:18..6:21): Int => scala/Int#
         |[6:25..6:26): K => _empty_/n62.K.
         |[6:27..6:29): :: => scala/collection/immutable/List#`::`().
         |[6:30..6:33): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operators on constants in annotations of a class and a method",
    """|object n63 {
       |  final val K = 1
       |  class A(l: List[Any]) extends scala.annotation.StaticAnnotation
       |  @A(K :: Nil) class C
       |  @A(K :: Nil) def m = 1
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n63 <= _empty_/n63.
             |[1:12..1:13): K <= _empty_/n63.K.
             |[2:8..2:9): A <= _empty_/n63.A#
             |[2:9..2:9):  <= _empty_/n63.A#`<init>`().
             |[2:10..2:11): l <= _empty_/n63.A#`<init>`().(l)
             |[2:10..2:11): l <= _empty_/n63.A#l.
             |[2:13..2:17): List => scala/package.List#
             |[2:18..2:21): Any => scala/Any#
             |[2:32..2:37): scala => scala/
             |[2:38..2:48): annotation => scala/annotation/
             |[2:49..2:65): StaticAnnotation => scala/annotation/StaticAnnotation#
             |[2:65..2:65):  => scala/annotation/Annotation#`<init>`().
             |[3:3..3:4): A => _empty_/n63.A#
             |[3:4..3:4):  => _empty_/n63.A#`<init>`().
             |[3:5..3:6): K => _empty_/n63.K.
             |[3:7..3:9): :: => scala/collection/immutable/List#`::`().
             |[3:10..3:13): Nil => scala/collection/immutable/Nil.
             |[3:21..3:22): C <= _empty_/n63.C#
             |[3:22..3:22):  <= _empty_/n63.C#`<init>`().
             |[4:3..4:4): A => _empty_/n63.A#
             |[4:4..4:4):  => _empty_/n63.A#`<init>`().
             |[4:5..4:6): K => _empty_/n63.K.
             |[4:7..4:9): :: => scala/collection/immutable/List#`::`().
             |[4:10..4:13): Nil => scala/collection/immutable/Nil.
             |[4:19..4:20): m <= _empty_/n63.m().
             |""".stripMargin
      },
      """|[0:7..0:10): n63 <= _empty_/n63.
         |[1:12..1:13): K <= _empty_/n63.K.
         |[2:8..2:9): A <= _empty_/n63.A#
         |[2:9..2:9):  <= _empty_/n63.A#`<init>`().
         |[2:10..2:11): l <= _empty_/n63.A#`<init>`().(l)
         |[2:10..2:11): l <= _empty_/n63.A#l.
         |[2:13..2:17): List => scala/package.List#
         |[2:18..2:21): Any => scala/Any#
         |[2:32..2:37): scala => scala/
         |[2:38..2:48): annotation => scala/annotation/
         |[2:49..2:65): StaticAnnotation => scala/annotation/StaticAnnotation#
         |[2:65..2:65):  => scala/annotation/Annotation#`<init>`().
         |[3:3..3:4): A => _empty_/n63.A#
         |[3:4..3:4):  => _empty_/n63.A#`<init>`().
         |[3:5..3:6): K => _empty_/n63.K.
         |[3:7..3:9): :: => scala/collection/immutable/List#`::`().
         |[3:10..3:13): Nil => scala/package.Nil.
         |[3:21..3:22): C <= _empty_/n63.C#
         |[3:22..3:22):  <= _empty_/n63.C#`<init>`().
         |[4:3..4:4): A => _empty_/n63.A#
         |[4:4..4:4):  => _empty_/n63.A#`<init>`().
         |[4:5..4:6): K => _empty_/n63.K.
         |[4:7..4:9): :: => scala/collection/immutable/List#`::`().
         |[4:10..4:13): Nil => scala/package.Nil.
         |[4:19..4:20): m <= _empty_/n63.m().
         |""".stripMargin,
    ),
  )

  private val n64 =
    """|object n64 {
       |  final val K = 1
       |  val a = { val y = K; K } :: Nil
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators on constant blocks with a statement",
    n64,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n64 <= _empty_/n64.
             |[1:12..1:13): K <= _empty_/n64.K.
             |[2:6..2:7): a <= _empty_/n64.a.
             |[2:16..2:17): y <= local0
             |[2:20..2:21): K => _empty_/n64.K.
             |[2:23..2:24): K => _empty_/n64.K.
             |[2:27..2:29): :: => scala/collection/immutable/List#`::`().
             |[2:30..2:33): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n64 <= _empty_/n64.
         |[1:12..1:13): K <= _empty_/n64.K.
         |[2:6..2:7): a <= _empty_/n64.a.
         |[2:16..2:17): y <= local0
         |[2:20..2:21): K => _empty_/n64.K.
         |[2:23..2:24): K => _empty_/n64.K.
         |[2:27..2:29): :: => scala/collection/immutable/List#`::`().
         |[2:30..2:33): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  symbols(
    "right-associative operators on constant blocks with a statement",
    n64,
    """|_empty_/n64. => final object n64 extends AnyRef { +2 decls }
       |  AnyRef => scala/AnyRef#
       |_empty_/n64.K. => final val method K: 1
       |_empty_/n64.a. => val method a: List[Int]
       |  List => scala/collection/immutable/List#
       |  Int => scala/Int#
       |local0 => val local y: Int
       |  Int => scala/Int#
       |""".stripMargin,
  )

  occurrences(
    "right-associative operators on constants under a view, a guard and a lambda",
    """|object n65 {
       |  final val K = 1
       |  class R { def +:(s: String) = this }
       |  implicit def v(i: Int): String = i.toString
       |  val r = new R
       |  val a = K +: r
       |  val b: PartialFunction[Int, Int] = { case x if (K :: Nil).nonEmpty => x }
       |  val c = List(1).map(_ => K :: Nil)
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n65 <= _empty_/n65.
             |[1:12..1:13): K <= _empty_/n65.K.
             |[2:8..2:9): R <= _empty_/n65.R#
             |[2:10..2:10):  <= _empty_/n65.R#`<init>`().
             |[2:16..2:18): +: <= _empty_/n65.R#`+:`().
             |[2:19..2:20): s <= _empty_/n65.R#`+:`().(s)
             |[2:22..2:28): String => scala/Predef.String#
             |[3:15..3:16): v <= _empty_/n65.v().
             |[3:17..3:18): i <= _empty_/n65.v().(i)
             |[3:20..3:23): Int => scala/Int#
             |[3:26..3:32): String => scala/Predef.String#
             |[3:35..3:36): i => _empty_/n65.v().(i)
             |[3:37..3:45): toString => scala/Any#toString().
             |[4:6..4:7): r <= _empty_/n65.r.
             |[4:14..4:15): R => _empty_/n65.R#
             |[4:15..4:15):  => _empty_/n65.R#`<init>`().
             |[5:6..5:7): a <= _empty_/n65.a.
             |[5:10..5:11): K => _empty_/n65.K.
             |[5:12..5:14): +: => _empty_/n65.R#`+:`().
             |[5:15..5:16): r => _empty_/n65.r.
             |[6:6..6:7): b <= _empty_/n65.b.
             |[6:9..6:24): PartialFunction => scala/PartialFunction#
             |[6:25..6:28): Int => scala/Int#
             |[6:30..6:33): Int => scala/Int#
             |[6:37..6:37):  <= local0
             |[6:44..6:45): x <= local7
             |[6:50..6:51): K => _empty_/n65.K.
             |[6:52..6:54): :: => scala/collection/immutable/List#`::`().
             |[6:55..6:58): Nil => scala/collection/immutable/Nil.
             |[6:60..6:68): nonEmpty => scala/collection/TraversableOnce#nonEmpty().
             |[6:72..6:73): x => local7
             |[7:6..7:7): c <= _empty_/n65.c.
             |[7:10..7:14): List => scala/collection/immutable/List.
             |[7:18..7:21): map => scala/collection/immutable/List#map().
             |[7:22..7:23): _ <= local9
             |[7:27..7:28): K => _empty_/n65.K.
             |[7:29..7:31): :: => scala/collection/immutable/List#`::`().
             |[7:32..7:35): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n65 <= _empty_/n65.
         |[1:12..1:13): K <= _empty_/n65.K.
         |[2:8..2:9): R <= _empty_/n65.R#
         |[2:10..2:10):  <= _empty_/n65.R#`<init>`().
         |[2:16..2:18): +: <= _empty_/n65.R#`+:`().
         |[2:19..2:20): s <= _empty_/n65.R#`+:`().(s)
         |[2:22..2:28): String => scala/Predef.String#
         |[3:15..3:16): v <= _empty_/n65.v().
         |[3:17..3:18): i <= _empty_/n65.v().(i)
         |[3:20..3:23): Int => scala/Int#
         |[3:26..3:32): String => scala/Predef.String#
         |[3:35..3:36): i => _empty_/n65.v().(i)
         |[3:37..3:45): toString => scala/Any#toString().
         |[4:6..4:7): r <= _empty_/n65.r.
         |[4:14..4:15): R => _empty_/n65.R#
         |[4:15..4:15):  => _empty_/n65.R#`<init>`().
         |[5:6..5:7): a <= _empty_/n65.a.
         |[5:10..5:11): K => _empty_/n65.K.
         |[5:12..5:14): +: => _empty_/n65.R#`+:`().
         |[5:15..5:16): r => _empty_/n65.r.
         |[6:6..6:7): b <= _empty_/n65.b.
         |[6:9..6:24): PartialFunction => scala/PartialFunction#
         |[6:25..6:28): Int => scala/Int#
         |[6:30..6:33): Int => scala/Int#
         |[6:37..6:37):  <= local0
         |[6:44..6:45): x <= local7
         |[6:50..6:51): K => _empty_/n65.K.
         |[6:52..6:54): :: => scala/collection/immutable/List#`::`().
         |[6:55..6:58): Nil => scala/package.Nil.
         |[6:60..6:68): nonEmpty => scala/collection/IterableOnceOps#nonEmpty().
         |[6:72..6:73): x => local7
         |[7:6..7:7): c <= _empty_/n65.c.
         |[7:10..7:14): List => scala/package.List.
         |[7:18..7:21): map => scala/collection/immutable/List#map().
         |[7:22..7:23): _ <= local9
         |[7:27..7:28): K => _empty_/n65.K.
         |[7:29..7:31): :: => scala/collection/immutable/List#`::`().
         |[7:32..7:35): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operators and patterns on constants in one source",
    """|object n66 {
       |  final val K = 1
       |  def m(l: List[Int]) = { val a = K :: Nil; l match { case K :: _ => a; case _ => Nil } }
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n66 <= _empty_/n66.
             |[1:12..1:13): K <= _empty_/n66.K.
             |[2:6..2:7): m <= _empty_/n66.m().
             |[2:8..2:9): l <= _empty_/n66.m().(l)
             |[2:11..2:15): List => scala/package.List#
             |[2:16..2:19): Int => scala/Int#
             |[2:30..2:31): a <= local0
             |[2:34..2:35): K => _empty_/n66.K.
             |[2:36..2:38): :: => scala/collection/immutable/List#`::`().
             |[2:39..2:42): Nil => scala/collection/immutable/Nil.
             |[2:44..2:45): l => _empty_/n66.m().(l)
             |[2:59..2:60): K => _empty_/n66.K.
             |[2:61..2:63): :: => scala/package.`::`.
             |[2:69..2:70): a => local0
             |[2:82..2:85): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n66 <= _empty_/n66.
         |[1:12..1:13): K <= _empty_/n66.K.
         |[2:6..2:7): m <= _empty_/n66.m().
         |[2:8..2:9): l <= _empty_/n66.m().(l)
         |[2:11..2:15): List => scala/package.List#
         |[2:16..2:19): Int => scala/Int#
         |[2:30..2:31): a <= local0
         |[2:34..2:35): K => _empty_/n66.K.
         |[2:36..2:38): :: => scala/collection/immutable/List#`::`().
         |[2:39..2:42): Nil => scala/package.Nil.
         |[2:44..2:45): l => _empty_/n66.m().(l)
         |[2:59..2:60): K => _empty_/n66.K.
         |[2:61..2:63): :: => scala/package.`::`.
         |[2:69..2:70): a => local0
         |[2:82..2:85): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  occurrences(
    "right-associative operators on a macro that expands to a constant",
    """|object n67 {
       |  final val K = 1
       |  val a = example.ConstantExpansion.one(K) :: Nil
       |}
       |""".stripMargin,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n67 <= _empty_/n67.
             |[1:12..1:13): K <= _empty_/n67.K.
             |[2:6..2:7): a <= _empty_/n67.a.
             |[2:10..2:17): example => example/
             |[2:18..2:35): ConstantExpansion => example/ConstantExpansion.
             |[2:36..2:39): one => example/ConstantExpansion.one().
             |[2:40..2:41): K => _empty_/n67.K.
             |[2:43..2:45): :: => scala/collection/immutable/List#`::`().
             |[2:46..2:49): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n67 <= _empty_/n67.
         |[1:12..1:13): K <= _empty_/n67.K.
         |[2:6..2:7): a <= _empty_/n67.a.
         |[2:10..2:17): example => example/
         |[2:18..2:35): ConstantExpansion => example/ConstantExpansion.
         |[2:36..2:39): one => example/ConstantExpansion.one().
         |[2:40..2:41): K => _empty_/n67.K.
         |[2:43..2:45): :: => scala/collection/immutable/List#`::`().
         |[2:46..2:49): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  private val n68 =
    """|object n68 {
       |  object O { final val J = 1 }
       |  final val K = 1
       |  val a = { def f = 1; K } :: Nil
       |  val b = { import O.J; J } :: Nil
       |  val c = { class C; K } :: Nil
       |  val d = { type T = Int; K } :: Nil
       |  val e = { object P; K } :: Nil
       |  final val g = { def f = 1; K }
       |  val h = identity({ import O.J; J })
       |  val m = example.ConstantExpansion.one(K) :: Nil
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators on constant blocks with definitions and a macro",
    n68,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n68 <= _empty_/n68.
             |[1:9..1:10): O <= _empty_/n68.O.
             |[1:23..1:24): J <= _empty_/n68.O.J.
             |[2:12..2:13): K <= _empty_/n68.K.
             |[3:6..3:7): a <= _empty_/n68.a.
             |[3:16..3:17): f <= local0
             |[3:23..3:24): K => _empty_/n68.K.
             |[3:27..3:29): :: => scala/collection/immutable/List#`::`().
             |[3:30..3:33): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): b <= _empty_/n68.b.
             |[4:19..4:20): O => _empty_/n68.O.
             |[4:21..4:22): J => _empty_/n68.O.J.
             |[4:24..4:25): J => _empty_/n68.O.J.
             |[4:28..4:30): :: => scala/collection/immutable/List#`::`().
             |[4:31..4:34): Nil => scala/collection/immutable/Nil.
             |[5:6..5:7): c <= _empty_/n68.c.
             |[5:18..5:19): C <= local1
             |[5:19..5:19):  <= local2
             |[5:21..5:22): K => _empty_/n68.K.
             |[5:25..5:27): :: => scala/collection/immutable/List#`::`().
             |[5:28..5:31): Nil => scala/collection/immutable/Nil.
             |[6:6..6:7): d <= _empty_/n68.d.
             |[6:17..6:18): T <= local3
             |[6:21..6:24): Int => scala/Int#
             |[6:26..6:27): K => _empty_/n68.K.
             |[6:30..6:32): :: => scala/collection/immutable/List#`::`().
             |[6:33..6:36): Nil => scala/collection/immutable/Nil.
             |[7:6..7:7): e <= _empty_/n68.e.
             |[7:19..7:20): P <= local4
             |[7:22..7:23): K => _empty_/n68.K.
             |[7:26..7:28): :: => scala/collection/immutable/List#`::`().
             |[7:29..7:32): Nil => scala/collection/immutable/Nil.
             |[8:12..8:13): g <= _empty_/n68.g.
             |[8:22..8:23): f <= local5
             |[8:29..8:30): K => _empty_/n68.K.
             |[9:6..9:7): h <= _empty_/n68.h.
             |[9:10..9:18): identity => scala/Predef.identity().
             |[9:28..9:29): O => _empty_/n68.O.
             |[9:30..9:31): J => _empty_/n68.O.J.
             |[9:33..9:34): J => _empty_/n68.O.J.
             |[10:6..10:7): m <= _empty_/n68.m.
             |[10:10..10:17): example => example/
             |[10:18..10:35): ConstantExpansion => example/ConstantExpansion.
             |[10:36..10:39): one => example/ConstantExpansion.one().
             |[10:40..10:41): K => _empty_/n68.K.
             |[10:43..10:45): :: => scala/collection/immutable/List#`::`().
             |[10:46..10:49): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n68 <= _empty_/n68.
         |[1:9..1:10): O <= _empty_/n68.O.
         |[1:23..1:24): J <= _empty_/n68.O.J.
         |[2:12..2:13): K <= _empty_/n68.K.
         |[3:6..3:7): a <= _empty_/n68.a.
         |[3:16..3:17): f <= local0
         |[3:23..3:24): K => _empty_/n68.K.
         |[3:27..3:29): :: => scala/collection/immutable/List#`::`().
         |[3:30..3:33): Nil => scala/package.Nil.
         |[4:6..4:7): b <= _empty_/n68.b.
         |[4:19..4:20): O => _empty_/n68.O.
         |[4:21..4:22): J => _empty_/n68.O.J.
         |[4:24..4:25): J => _empty_/n68.O.J.
         |[4:28..4:30): :: => scala/collection/immutable/List#`::`().
         |[4:31..4:34): Nil => scala/package.Nil.
         |[5:6..5:7): c <= _empty_/n68.c.
         |[5:18..5:19): C <= local1
         |[5:19..5:19):  <= local2
         |[5:21..5:22): K => _empty_/n68.K.
         |[5:25..5:27): :: => scala/collection/immutable/List#`::`().
         |[5:28..5:31): Nil => scala/package.Nil.
         |[6:6..6:7): d <= _empty_/n68.d.
         |[6:17..6:18): T <= local3
         |[6:21..6:24): Int => scala/Int#
         |[6:26..6:27): K => _empty_/n68.K.
         |[6:30..6:32): :: => scala/collection/immutable/List#`::`().
         |[6:33..6:36): Nil => scala/package.Nil.
         |[7:6..7:7): e <= _empty_/n68.e.
         |[7:19..7:20): P <= local4
         |[7:22..7:23): K => _empty_/n68.K.
         |[7:26..7:28): :: => scala/collection/immutable/List#`::`().
         |[7:29..7:32): Nil => scala/package.Nil.
         |[8:12..8:13): g <= _empty_/n68.g.
         |[8:22..8:23): f <= local5
         |[8:29..8:30): K => _empty_/n68.K.
         |[9:6..9:7): h <= _empty_/n68.h.
         |[9:10..9:18): identity => scala/Predef.identity().
         |[9:28..9:29): O => _empty_/n68.O.
         |[9:30..9:31): J => _empty_/n68.O.J.
         |[9:33..9:34): J => _empty_/n68.O.J.
         |[10:6..10:7): m <= _empty_/n68.m.
         |[10:10..10:17): example => example/
         |[10:18..10:35): ConstantExpansion => example/ConstantExpansion.
         |[10:36..10:39): one => example/ConstantExpansion.one().
         |[10:40..10:41): K => _empty_/n68.K.
         |[10:43..10:45): :: => scala/collection/immutable/List#`::`().
         |[10:46..10:49): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  symbols(
    "right-associative operators on constant blocks with definitions and a macro",
    n68,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|_empty_/n68. => final object n68 extends AnyRef { +10 decls }
             |  AnyRef => scala/AnyRef#
             |_empty_/n68.K. => final val method K: 1
             |_empty_/n68.O. => final object O extends AnyRef { +1 decls }
             |  AnyRef => scala/AnyRef#
             |_empty_/n68.O.J. => final val method J: 1
             |_empty_/n68.a. => val method a: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n68.b. => val method b: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n68.c. => val method c: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n68.d. => val method d: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n68.e. => val method e: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n68.g. => final val method g: Int
             |  Int => scala/Int#
             |_empty_/n68.h. => val method h: Int
             |  Int => scala/Int#
             |_empty_/n68.m. => val method m: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |local0 => method f: Int
             |  Int => scala/Int#
             |local1 => class C extends AnyRef { +1 decls }
             |  AnyRef => scala/AnyRef#
             |local2 => primary ctor <init>()
             |local3 => type T = Int
             |  Int => scala/Int#
             |local4 => final object P extends AnyRef
             |  AnyRef => scala/AnyRef#
             |local5 => method f: Int
             |  Int => scala/Int#
             |""".stripMargin
      },
      """|_empty_/n68. => final object n68 extends AnyRef { +10 decls }
         |  AnyRef => scala/AnyRef#
         |_empty_/n68.K. => final val method K: 1
         |_empty_/n68.O. => final object O extends AnyRef { +1 decls }
         |  AnyRef => scala/AnyRef#
         |_empty_/n68.O.J. => final val method J: 1
         |_empty_/n68.a. => val method a: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n68.b. => val method b: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n68.c. => val method c: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n68.d. => val method d: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n68.e. => val method e: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n68.g. => final val method g: 1
         |_empty_/n68.h. => val method h: Int
         |  Int => scala/Int#
         |_empty_/n68.m. => val method m: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |local0 => method f: Int
         |  Int => scala/Int#
         |local1 => class C extends AnyRef { +1 decls }
         |  AnyRef => scala/AnyRef#
         |local2 => primary ctor <init>()
         |local3 => type T = Int
         |  Int => scala/Int#
         |local4 => final object P extends AnyRef
         |  AnyRef => scala/AnyRef#
         |local5 => method f: Int
         |  Int => scala/Int#
         |""".stripMargin,
    ),
  )

  synthetics(
    "right-associative operators on constant blocks with definitions and a macro",
    n68,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[3:27..3:33): :: Nil => *[Int]
             |  Int => scala/Int#
             |[4:28..4:34): :: Nil => *[Int]
             |  Int => scala/Int#
             |[5:25..5:31): :: Nil => *[Int]
             |  Int => scala/Int#
             |[6:30..6:36): :: Nil => *[Int]
             |  Int => scala/Int#
             |[7:26..7:32): :: Nil => *[Int]
             |  Int => scala/Int#
             |[9:10..9:18): identity => *[Int]
             |  Int => scala/Int#
             |[10:10..10:39): example.ConstantExpansion.one => *[Int]
             |  Int => scala/Int#
             |[10:43..10:49): :: Nil => *[Int]
             |  Int => scala/Int#
             |""".stripMargin
      },
      """|[3:27..3:33): :: Nil => *[Int]
         |  Int => scala/Int#
         |[4:28..4:34): :: Nil => *[Int]
         |  Int => scala/Int#
         |[5:25..5:31): :: Nil => *[Int]
         |  Int => scala/Int#
         |[6:30..6:36): :: Nil => *[Int]
         |  Int => scala/Int#
         |[7:26..7:32): :: Nil => *[Int]
         |  Int => scala/Int#
         |[9:10..9:18): identity => *[Int]
         |  Int => scala/Int#
         |[10:10..10:39): example.ConstantExpansion.one => *[Int]
         |  Int => scala/Int#
         |[10:43..10:49): :: Nil => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
    ),
  )

  private val n69 =
    """|object n69 {
       |  final val K = 1
       |  class R { def +:(s: String) = this }
       |  implicit def v(i: Int): String = i.toString
       |  val r = new R
       |  val x = 2
       |  val a = K +: r
       |  val b = x +: r
       |  val c = 3 +: r
       |  val d = r.+:(K)
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators under an implicit view",
    n69,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n69 <= _empty_/n69.
             |[1:12..1:13): K <= _empty_/n69.K.
             |[2:8..2:9): R <= _empty_/n69.R#
             |[2:10..2:10):  <= _empty_/n69.R#`<init>`().
             |[2:16..2:18): +: <= _empty_/n69.R#`+:`().
             |[2:19..2:20): s <= _empty_/n69.R#`+:`().(s)
             |[2:22..2:28): String => scala/Predef.String#
             |[3:15..3:16): v <= _empty_/n69.v().
             |[3:17..3:18): i <= _empty_/n69.v().(i)
             |[3:20..3:23): Int => scala/Int#
             |[3:26..3:32): String => scala/Predef.String#
             |[3:35..3:36): i => _empty_/n69.v().(i)
             |[3:37..3:45): toString => scala/Any#toString().
             |[4:6..4:7): r <= _empty_/n69.r.
             |[4:14..4:15): R => _empty_/n69.R#
             |[4:15..4:15):  => _empty_/n69.R#`<init>`().
             |[5:6..5:7): x <= _empty_/n69.x.
             |[6:6..6:7): a <= _empty_/n69.a.
             |[6:10..6:11): K => _empty_/n69.K.
             |[6:12..6:14): +: => _empty_/n69.R#`+:`().
             |[6:15..6:16): r => _empty_/n69.r.
             |[7:6..7:7): b <= _empty_/n69.b.
             |[7:10..7:11): x => _empty_/n69.x.
             |[7:12..7:14): +: => _empty_/n69.R#`+:`().
             |[7:15..7:16): r => _empty_/n69.r.
             |[8:6..8:7): c <= _empty_/n69.c.
             |[8:12..8:14): +: => _empty_/n69.R#`+:`().
             |[8:15..8:16): r => _empty_/n69.r.
             |[9:6..9:7): d <= _empty_/n69.d.
             |[9:10..9:11): r => _empty_/n69.r.
             |[9:12..9:14): +: => _empty_/n69.R#`+:`().
             |[9:15..9:16): K => _empty_/n69.K.
             |""".stripMargin
      },
      """|[0:7..0:10): n69 <= _empty_/n69.
         |[1:12..1:13): K <= _empty_/n69.K.
         |[2:8..2:9): R <= _empty_/n69.R#
         |[2:10..2:10):  <= _empty_/n69.R#`<init>`().
         |[2:16..2:18): +: <= _empty_/n69.R#`+:`().
         |[2:19..2:20): s <= _empty_/n69.R#`+:`().(s)
         |[2:22..2:28): String => scala/Predef.String#
         |[3:15..3:16): v <= _empty_/n69.v().
         |[3:17..3:18): i <= _empty_/n69.v().(i)
         |[3:20..3:23): Int => scala/Int#
         |[3:26..3:32): String => scala/Predef.String#
         |[3:35..3:36): i => _empty_/n69.v().(i)
         |[3:37..3:45): toString => scala/Any#toString().
         |[4:6..4:7): r <= _empty_/n69.r.
         |[4:14..4:15): R => _empty_/n69.R#
         |[4:15..4:15):  => _empty_/n69.R#`<init>`().
         |[5:6..5:7): x <= _empty_/n69.x.
         |[6:6..6:7): a <= _empty_/n69.a.
         |[6:10..6:11): K => _empty_/n69.K.
         |[6:12..6:14): +: => _empty_/n69.R#`+:`().
         |[6:15..6:16): r => _empty_/n69.r.
         |[7:6..7:7): b <= _empty_/n69.b.
         |[7:10..7:11): x => _empty_/n69.x.
         |[7:12..7:14): +: => _empty_/n69.R#`+:`().
         |[7:15..7:16): r => _empty_/n69.r.
         |[8:6..8:7): c <= _empty_/n69.c.
         |[8:12..8:14): +: => _empty_/n69.R#`+:`().
         |[8:15..8:16): r => _empty_/n69.r.
         |[9:6..9:7): d <= _empty_/n69.d.
         |[9:10..9:11): r => _empty_/n69.r.
         |[9:12..9:14): +: => _empty_/n69.R#`+:`().
         |[9:15..9:16): K => _empty_/n69.K.
         |""".stripMargin,
    ),
  )

  synthetics(
    "right-associative operators under an implicit view",
    n69,
    """|[6:10..6:11): K => v(*)
       |  v => _empty_/n69.v().
       |[7:10..7:11): x => v(*)
       |  v => _empty_/n69.v().
       |[8:10..8:11): 3 => v(*)
       |  v => _empty_/n69.v().
       |[9:15..9:16): K => v(*)
       |  v => _empty_/n69.v().
       |""".stripMargin,
  )

  private val n70 =
    """|object n70 {
       |  object O { final val K = 1 }
       |  val a = example.ConstantExpansion.one({ val q = 2; q }) :: { val w = 1; List(w) }
       |  val b = example.ConstantExpansion.one({ val q = 2; q }) :: Nil
       |  val c = example.ConstantExpansion.one({ import O.{K => J}; J }) :: Nil
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators on a macro with a block argument",
    n70,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n70 <= _empty_/n70.
             |[1:9..1:10): O <= _empty_/n70.O.
             |[1:23..1:24): K <= _empty_/n70.O.K.
             |[2:6..2:7): a <= _empty_/n70.a.
             |[2:10..2:17): example => example/
             |[2:18..2:35): ConstantExpansion => example/ConstantExpansion.
             |[2:36..2:39): one => example/ConstantExpansion.one().
             |[2:46..2:47): q <= local0
             |[2:53..2:54): q => local0
             |[2:58..2:60): :: => scala/collection/immutable/List#`::`().
             |[2:67..2:68): w <= local1
             |[2:74..2:78): List => scala/collection/immutable/List.
             |[2:79..2:80): w => local1
             |[3:6..3:7): b <= _empty_/n70.b.
             |[3:10..3:17): example => example/
             |[3:18..3:35): ConstantExpansion => example/ConstantExpansion.
             |[3:36..3:39): one => example/ConstantExpansion.one().
             |[3:46..3:47): q <= local2
             |[3:53..3:54): q => local2
             |[3:58..3:60): :: => scala/collection/immutable/List#`::`().
             |[3:61..3:64): Nil => scala/collection/immutable/Nil.
             |[4:6..4:7): c <= _empty_/n70.c.
             |[4:10..4:17): example => example/
             |[4:18..4:35): ConstantExpansion => example/ConstantExpansion.
             |[4:36..4:39): one => example/ConstantExpansion.one().
             |[4:49..4:50): O => _empty_/n70.O.
             |[4:52..4:53): K => _empty_/n70.O.K.
             |[4:61..4:62): J => _empty_/n70.O.K.
             |[4:66..4:68): :: => scala/collection/immutable/List#`::`().
             |[4:69..4:72): Nil => scala/collection/immutable/Nil.
             |""".stripMargin
      },
      """|[0:7..0:10): n70 <= _empty_/n70.
         |[1:9..1:10): O <= _empty_/n70.O.
         |[1:23..1:24): K <= _empty_/n70.O.K.
         |[2:6..2:7): a <= _empty_/n70.a.
         |[2:10..2:17): example => example/
         |[2:18..2:35): ConstantExpansion => example/ConstantExpansion.
         |[2:36..2:39): one => example/ConstantExpansion.one().
         |[2:46..2:47): q <= local1
         |[2:53..2:54): q => local1
         |[2:58..2:60): :: => scala/collection/immutable/List#`::`().
         |[2:67..2:68): w <= local0
         |[2:74..2:78): List => scala/package.List.
         |[2:79..2:80): w => local0
         |[3:6..3:7): b <= _empty_/n70.b.
         |[3:10..3:17): example => example/
         |[3:18..3:35): ConstantExpansion => example/ConstantExpansion.
         |[3:36..3:39): one => example/ConstantExpansion.one().
         |[3:46..3:47): q <= local2
         |[3:53..3:54): q => local2
         |[3:58..3:60): :: => scala/collection/immutable/List#`::`().
         |[3:61..3:64): Nil => scala/package.Nil.
         |[4:6..4:7): c <= _empty_/n70.c.
         |[4:10..4:17): example => example/
         |[4:18..4:35): ConstantExpansion => example/ConstantExpansion.
         |[4:36..4:39): one => example/ConstantExpansion.one().
         |[4:49..4:50): O => _empty_/n70.O.
         |[4:52..4:53): K => _empty_/n70.O.K.
         |[4:61..4:62): J => _empty_/n70.O.K.
         |[4:66..4:68): :: => scala/collection/immutable/List#`::`().
         |[4:69..4:72): Nil => scala/package.Nil.
         |""".stripMargin,
    ),
  )

  symbols(
    "right-associative operators on a macro with a block argument",
    n70,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|_empty_/n70. => final object n70 extends AnyRef { +4 decls }
             |  AnyRef => scala/AnyRef#
             |_empty_/n70.O. => final object O extends AnyRef { +1 decls }
             |  AnyRef => scala/AnyRef#
             |_empty_/n70.O.K. => final val method K: 1
             |_empty_/n70.a. => val method a: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n70.b. => val method b: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |_empty_/n70.c. => val method c: List[Int]
             |  List => scala/collection/immutable/List#
             |  Int => scala/Int#
             |local0 => val local q: Int
             |  Int => scala/Int#
             |local1 => val local w: Int
             |  Int => scala/Int#
             |local2 => val local q: Int
             |  Int => scala/Int#
             |""".stripMargin
      },
      """|_empty_/n70. => final object n70 extends AnyRef { +4 decls }
         |  AnyRef => scala/AnyRef#
         |_empty_/n70.O. => final object O extends AnyRef { +1 decls }
         |  AnyRef => scala/AnyRef#
         |_empty_/n70.O.K. => final val method K: 1
         |_empty_/n70.a. => val method a: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n70.b. => val method b: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |_empty_/n70.c. => val method c: List[Int]
         |  List => scala/collection/immutable/List#
         |  Int => scala/Int#
         |local0 => val local w: Int
         |  Int => scala/Int#
         |local1 => val local q: Int
         |  Int => scala/Int#
         |local2 => val local q: Int
         |  Int => scala/Int#
         |""".stripMargin,
    ),
  )

  synthetics(
    "right-associative operators on a macro with a block argument",
    n70,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[2:10..2:39): example.ConstantExpansion.one => *[Int]
             |  Int => scala/Int#
             |[2:58..2:83): :: { val w = 1; List(w) } => *[Int]
             |  Int => scala/Int#
             |[2:74..2:78): List => *.apply[Int]
             |  apply => scala/collection/immutable/List.apply().
             |  Int => scala/Int#
             |[3:10..3:39): example.ConstantExpansion.one => *[Int]
             |  Int => scala/Int#
             |[3:58..3:64): :: Nil => *[Int]
             |  Int => scala/Int#
             |[4:10..4:39): example.ConstantExpansion.one => *[Int]
             |  Int => scala/Int#
             |[4:66..4:72): :: Nil => *[Int]
             |  Int => scala/Int#
             |""".stripMargin
      },
      """|[2:10..2:39): example.ConstantExpansion.one => *[Int]
         |  Int => scala/Int#
         |[2:58..2:83): :: { val w = 1; List(w) } => *[Int]
         |  Int => scala/Int#
         |[2:74..2:78): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[3:10..3:39): example.ConstantExpansion.one => *[Int]
         |  Int => scala/Int#
         |[3:58..3:64): :: Nil => *[Int]
         |  Int => scala/Int#
         |[4:10..4:39): example.ConstantExpansion.one => *[Int]
         |  Int => scala/Int#
         |[4:66..4:72): :: Nil => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
    ),
  )

  private val n71 =
    """|object n71 {
       |  final val K = 1
       |  def m(a: List[Int] = example.ConstantExpansion.one(K) :: Nil) = a
       |  val b: PartialFunction[Int, Int] = {
       |    case x if (example.ConstantExpansion.one(K) :: Nil).nonEmpty => x
       |  }
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators on a macro in a default value and a guard",
    n71,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n71 <= _empty_/n71.
             |[1:12..1:13): K <= _empty_/n71.K.
             |[2:6..2:7): m <= _empty_/n71.m().
             |[2:8..2:9): a <= _empty_/n71.m().(a)
             |[2:11..2:15): List => scala/package.List#
             |[2:16..2:19): Int => scala/Int#
             |[2:23..2:30): example => example/
             |[2:31..2:48): ConstantExpansion => example/ConstantExpansion.
             |[2:49..2:52): one => example/ConstantExpansion.one().
             |[2:53..2:54): K => _empty_/n71.K.
             |[2:56..2:58): :: => scala/collection/immutable/List#`::`().
             |[2:59..2:62): Nil => scala/collection/immutable/Nil.
             |[2:66..2:67): a => _empty_/n71.m().(a)
             |[3:6..3:7): b <= _empty_/n71.b.
             |[3:9..3:24): PartialFunction => scala/PartialFunction#
             |[3:25..3:28): Int => scala/Int#
             |[3:30..3:33): Int => scala/Int#
             |[3:37..3:37):  <= local0
             |[4:9..4:10): x <= local7
             |[4:15..4:22): example => example/
             |[4:23..4:40): ConstantExpansion => example/ConstantExpansion.
             |[4:41..4:44): one => example/ConstantExpansion.one().
             |[4:45..4:46): K => _empty_/n71.K.
             |[4:48..4:50): :: => scala/collection/immutable/List#`::`().
             |[4:51..4:54): Nil => scala/collection/immutable/Nil.
             |[4:56..4:64): nonEmpty => scala/collection/TraversableOnce#nonEmpty().
             |[4:68..4:69): x => local7
             |""".stripMargin
      },
      """|[0:7..0:10): n71 <= _empty_/n71.
         |[1:12..1:13): K <= _empty_/n71.K.
         |[2:6..2:7): m <= _empty_/n71.m().
         |[2:8..2:9): a <= _empty_/n71.m().(a)
         |[2:11..2:15): List => scala/package.List#
         |[2:16..2:19): Int => scala/Int#
         |[2:23..2:30): example => example/
         |[2:31..2:48): ConstantExpansion => example/ConstantExpansion.
         |[2:49..2:52): one => example/ConstantExpansion.one().
         |[2:53..2:54): K => _empty_/n71.K.
         |[2:56..2:58): :: => scala/collection/immutable/List#`::`().
         |[2:59..2:62): Nil => scala/package.Nil.
         |[2:66..2:67): a => _empty_/n71.m().(a)
         |[3:6..3:7): b <= _empty_/n71.b.
         |[3:9..3:24): PartialFunction => scala/PartialFunction#
         |[3:25..3:28): Int => scala/Int#
         |[3:30..3:33): Int => scala/Int#
         |[3:37..3:37):  <= local0
         |[4:9..4:10): x <= local7
         |[4:15..4:22): example => example/
         |[4:23..4:40): ConstantExpansion => example/ConstantExpansion.
         |[4:41..4:44): one => example/ConstantExpansion.one().
         |[4:45..4:46): K => _empty_/n71.K.
         |[4:48..4:50): :: => scala/collection/immutable/List#`::`().
         |[4:51..4:54): Nil => scala/package.Nil.
         |[4:56..4:64): nonEmpty => scala/collection/IterableOnceOps#nonEmpty().
         |[4:68..4:69): x => local7
         |""".stripMargin,
    ),
  )

  synthetics(
    "right-associative operators on a macro in a default value and a guard",
    n71,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[2:23..2:52): example.ConstantExpansion.one => *[Int]
             |  Int => scala/Int#
             |[2:56..2:62): :: Nil => *[Int]
             |  Int => scala/Int#
             |[3:37..5:3): {
             |    case x if (example.ConstantExpansion.one(K) :: Nil).nonEmpty => x
             |  } => *.apply
             |  apply => scala/Function1#apply().
             |[4:15..4:44): example.ConstantExpansion.one => *[Int]
             |  Int => scala/Int#
             |[4:48..4:54): :: Nil => *[Int]
             |  Int => scala/Int#
             |""".stripMargin
      },
      """|[2:23..2:52): example.ConstantExpansion.one => *[Int]
         |  Int => scala/Int#
         |[2:56..2:62): :: Nil => *[Int]
         |  Int => scala/Int#
         |[3:37..5:3): {
         |    case x if (example.ConstantExpansion.one(K) :: Nil).nonEmpty => x
         |  } => *.apply
         |  apply => scala/Function1#apply().
         |[4:15..4:44): example.ConstantExpansion.one => *[Int]
         |  Int => scala/Int#
         |[4:48..4:54): :: Nil => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
    ),
  )

  private val n73 =
    """|object n73 {
       |  class R { def +:(s: String) = this }
       |  implicit def v(i: Int): String = i.toString
       |  object o { val x = 1 }
       |  def f(i: Int) = i
       |  val r = new R
       |  val x = 2
       |  val a = o.x +: r
       |  val b = f(1) +: r
       |  val c = (x + 1) +: r
       |  val d = { x } +: r
       |  val e = 1 +: x +: r
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators on expressions under a view",
    n73,
    """|[0:7..0:10): n73 <= _empty_/n73.
       |[1:8..1:9): R <= _empty_/n73.R#
       |[1:10..1:10):  <= _empty_/n73.R#`<init>`().
       |[1:16..1:18): +: <= _empty_/n73.R#`+:`().
       |[1:19..1:20): s <= _empty_/n73.R#`+:`().(s)
       |[1:22..1:28): String => scala/Predef.String#
       |[2:15..2:16): v <= _empty_/n73.v().
       |[2:17..2:18): i <= _empty_/n73.v().(i)
       |[2:20..2:23): Int => scala/Int#
       |[2:26..2:32): String => scala/Predef.String#
       |[2:35..2:36): i => _empty_/n73.v().(i)
       |[2:37..2:45): toString => scala/Any#toString().
       |[3:9..3:10): o <= _empty_/n73.o.
       |[3:17..3:18): x <= _empty_/n73.o.x.
       |[4:6..4:7): f <= _empty_/n73.f().
       |[4:8..4:9): i <= _empty_/n73.f().(i)
       |[4:11..4:14): Int => scala/Int#
       |[4:18..4:19): i => _empty_/n73.f().(i)
       |[5:6..5:7): r <= _empty_/n73.r.
       |[5:14..5:15): R => _empty_/n73.R#
       |[5:15..5:15):  => _empty_/n73.R#`<init>`().
       |[6:6..6:7): x <= _empty_/n73.x.
       |[7:6..7:7): a <= _empty_/n73.a.
       |[7:10..7:11): o => _empty_/n73.o.
       |[7:12..7:13): x => _empty_/n73.o.x.
       |[7:14..7:16): +: => _empty_/n73.R#`+:`().
       |[7:17..7:18): r => _empty_/n73.r.
       |[8:6..8:7): b <= _empty_/n73.b.
       |[8:10..8:11): f => _empty_/n73.f().
       |[8:15..8:17): +: => _empty_/n73.R#`+:`().
       |[8:18..8:19): r => _empty_/n73.r.
       |[9:6..9:7): c <= _empty_/n73.c.
       |[9:11..9:12): x => _empty_/n73.x.
       |[9:13..9:14): + => scala/Int#`+`(+4).
       |[9:18..9:20): +: => _empty_/n73.R#`+:`().
       |[9:21..9:22): r => _empty_/n73.r.
       |[10:6..10:7): d <= _empty_/n73.d.
       |[10:12..10:13): x => _empty_/n73.x.
       |[10:16..10:18): +: => _empty_/n73.R#`+:`().
       |[10:19..10:20): r => _empty_/n73.r.
       |[11:6..11:7): e <= _empty_/n73.e.
       |[11:12..11:14): +: => _empty_/n73.R#`+:`().
       |[11:15..11:16): x => _empty_/n73.x.
       |[11:17..11:19): +: => _empty_/n73.R#`+:`().
       |[11:20..11:21): r => _empty_/n73.r.
       |""".stripMargin,
  )

  synthetics(
    "right-associative operators on expressions under a view",
    n73,
    """|[7:10..7:13): o.x => v(*)
       |  v => _empty_/n73.v().
       |[8:10..8:14): f(1) => v(*)
       |  v => _empty_/n73.v().
       |[9:10..9:17): (x + 1) => v(*)
       |  v => _empty_/n73.v().
       |[10:12..10:13): x => v(*)
       |  v => _empty_/n73.v().
       |[11:10..11:11): 1 => v(*)
       |  v => _empty_/n73.v().
       |[11:15..11:16): x => v(*)
       |  v => _empty_/n73.v().
       |""".stripMargin,
  )

  private val n74 =
    """|object n74 {
       |  class C
       |  implicit val c: C = new C
       |  class R { def +:(s: String) = this }
       |  implicit def w(i: Int)(implicit c: C): String = i.toString
       |  implicit def l(xs: List[Int]): String = xs.toString
       |  val r = new R
       |  val x = 2
       |  val a = x +: r
       |  val b = List(1) +: r
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators under a view with arguments",
    n74,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n74 <= _empty_/n74.
             |[1:8..1:9): C <= _empty_/n74.C#
             |[1:9..1:9):  <= _empty_/n74.C#`<init>`().
             |[2:15..2:16): c <= _empty_/n74.c.
             |[2:18..2:19): C => _empty_/n74.C#
             |[2:26..2:27): C => _empty_/n74.C#
             |[2:27..2:27):  => _empty_/n74.C#`<init>`().
             |[3:8..3:9): R <= _empty_/n74.R#
             |[3:10..3:10):  <= _empty_/n74.R#`<init>`().
             |[3:16..3:18): +: <= _empty_/n74.R#`+:`().
             |[3:19..3:20): s <= _empty_/n74.R#`+:`().(s)
             |[3:22..3:28): String => scala/Predef.String#
             |[4:15..4:16): w <= _empty_/n74.w().
             |[4:17..4:18): i <= _empty_/n74.w().(i)
             |[4:20..4:23): Int => scala/Int#
             |[4:34..4:35): c <= _empty_/n74.w().(c)
             |[4:37..4:38): C => _empty_/n74.C#
             |[4:41..4:47): String => scala/Predef.String#
             |[4:50..4:51): i => _empty_/n74.w().(i)
             |[4:52..4:60): toString => scala/Any#toString().
             |[5:15..5:16): l <= _empty_/n74.l().
             |[5:17..5:19): xs <= _empty_/n74.l().(xs)
             |[5:21..5:25): List => scala/package.List#
             |[5:26..5:29): Int => scala/Int#
             |[5:33..5:39): String => scala/Predef.String#
             |[5:42..5:44): xs => _empty_/n74.l().(xs)
             |[5:45..5:53): toString => scala/collection/SeqLike#toString().
             |[6:6..6:7): r <= _empty_/n74.r.
             |[6:14..6:15): R => _empty_/n74.R#
             |[6:15..6:15):  => _empty_/n74.R#`<init>`().
             |[7:6..7:7): x <= _empty_/n74.x.
             |[8:6..8:7): a <= _empty_/n74.a.
             |[8:10..8:11): x => _empty_/n74.x.
             |[8:12..8:14): +: => _empty_/n74.R#`+:`().
             |[8:15..8:16): r => _empty_/n74.r.
             |[9:6..9:7): b <= _empty_/n74.b.
             |[9:10..9:14): List => scala/collection/immutable/List.
             |[9:18..9:20): +: => _empty_/n74.R#`+:`().
             |[9:21..9:22): r => _empty_/n74.r.
             |""".stripMargin
      },
      """|[0:7..0:10): n74 <= _empty_/n74.
         |[1:8..1:9): C <= _empty_/n74.C#
         |[1:9..1:9):  <= _empty_/n74.C#`<init>`().
         |[2:15..2:16): c <= _empty_/n74.c.
         |[2:18..2:19): C => _empty_/n74.C#
         |[2:26..2:27): C => _empty_/n74.C#
         |[2:27..2:27):  => _empty_/n74.C#`<init>`().
         |[3:8..3:9): R <= _empty_/n74.R#
         |[3:10..3:10):  <= _empty_/n74.R#`<init>`().
         |[3:16..3:18): +: <= _empty_/n74.R#`+:`().
         |[3:19..3:20): s <= _empty_/n74.R#`+:`().(s)
         |[3:22..3:28): String => scala/Predef.String#
         |[4:15..4:16): w <= _empty_/n74.w().
         |[4:17..4:18): i <= _empty_/n74.w().(i)
         |[4:20..4:23): Int => scala/Int#
         |[4:34..4:35): c <= _empty_/n74.w().(c)
         |[4:37..4:38): C => _empty_/n74.C#
         |[4:41..4:47): String => scala/Predef.String#
         |[4:50..4:51): i => _empty_/n74.w().(i)
         |[4:52..4:60): toString => scala/Any#toString().
         |[5:15..5:16): l <= _empty_/n74.l().
         |[5:17..5:19): xs <= _empty_/n74.l().(xs)
         |[5:21..5:25): List => scala/package.List#
         |[5:26..5:29): Int => scala/Int#
         |[5:33..5:39): String => scala/Predef.String#
         |[5:42..5:44): xs => _empty_/n74.l().(xs)
         |[5:45..5:53): toString => scala/collection/Seq#toString().
         |[6:6..6:7): r <= _empty_/n74.r.
         |[6:14..6:15): R => _empty_/n74.R#
         |[6:15..6:15):  => _empty_/n74.R#`<init>`().
         |[7:6..7:7): x <= _empty_/n74.x.
         |[8:6..8:7): a <= _empty_/n74.a.
         |[8:10..8:11): x => _empty_/n74.x.
         |[8:12..8:14): +: => _empty_/n74.R#`+:`().
         |[8:15..8:16): r => _empty_/n74.r.
         |[9:6..9:7): b <= _empty_/n74.b.
         |[9:10..9:14): List => scala/package.List.
         |[9:18..9:20): +: => _empty_/n74.R#`+:`().
         |[9:21..9:22): r => _empty_/n74.r.
         |""".stripMargin,
    ),
  )

  synthetics(
    "right-associative operators under a view with arguments",
    n74,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[8:10..8:11): x => w(*)(c)
             |  w => _empty_/n74.w().
             |  c => _empty_/n74.c.
             |[9:10..9:14): List => *.apply[Int]
             |  apply => scala/collection/immutable/List.apply().
             |  Int => scala/Int#
             |[9:10..9:17): List(1) => l(*)
             |  l => _empty_/n74.l().
             |""".stripMargin
      },
      """|[8:10..8:11): x => w(*)(c)
         |  w => _empty_/n74.w().
         |  c => _empty_/n74.c.
         |[9:10..9:14): List => *.apply[Int]
         |  apply => scala/collection/IterableFactory#apply().
         |  Int => scala/Int#
         |[9:10..9:17): List(1) => l(*)
         |  l => _empty_/n74.l().
         |""".stripMargin,
    ),
  )

  private val n75 =
    """|object n75 {
       |  class C
       |  implicit val c: C = new C
       |  class R { def +:(s: String)(implicit c: C) = this; def +(s: String) = this }
       |  class Q
       |  implicit class RQ(q: Q) { def +:(s: String) = q }
       |  implicit def v(i: Int): String = i.toString
       |  val r = new R
       |  val q = new Q
       |  val x = 2
       |  var s = new R
       |  val a = "s" +: r
       |  val b = x +: r
       |  val d = "s" +: q
       |  val e = x +: q
       |  val f = r + x
       |  s +:= x
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators beside a view on the left operand",
    n75,
    """|[0:7..0:10): n75 <= _empty_/n75.
       |[1:8..1:9): C <= _empty_/n75.C#
       |[1:9..1:9):  <= _empty_/n75.C#`<init>`().
       |[2:15..2:16): c <= _empty_/n75.c.
       |[2:18..2:19): C => _empty_/n75.C#
       |[2:26..2:27): C => _empty_/n75.C#
       |[2:27..2:27):  => _empty_/n75.C#`<init>`().
       |[3:8..3:9): R <= _empty_/n75.R#
       |[3:10..3:10):  <= _empty_/n75.R#`<init>`().
       |[3:16..3:18): +: <= _empty_/n75.R#`+:`().
       |[3:19..3:20): s <= _empty_/n75.R#`+:`().(s)
       |[3:22..3:28): String => scala/Predef.String#
       |[3:39..3:40): c <= _empty_/n75.R#`+:`().(c)
       |[3:42..3:43): C => _empty_/n75.C#
       |[3:57..3:58): + <= _empty_/n75.R#`+`().
       |[3:59..3:60): s <= _empty_/n75.R#`+`().(s)
       |[3:62..3:68): String => scala/Predef.String#
       |[4:8..4:9): Q <= _empty_/n75.Q#
       |[4:9..4:9):  <= _empty_/n75.Q#`<init>`().
       |[5:17..5:19): RQ <= _empty_/n75.RQ#
       |[5:19..5:19):  <= _empty_/n75.RQ#`<init>`().
       |[5:20..5:21): q <= _empty_/n75.RQ#`<init>`().(q)
       |[5:20..5:21): q <= _empty_/n75.RQ#q.
       |[5:23..5:24): Q => _empty_/n75.Q#
       |[5:32..5:34): +: <= _empty_/n75.RQ#`+:`().
       |[5:35..5:36): s <= _empty_/n75.RQ#`+:`().(s)
       |[5:38..5:44): String => scala/Predef.String#
       |[5:48..5:49): q => _empty_/n75.RQ#q.
       |[6:15..6:16): v <= _empty_/n75.v().
       |[6:17..6:18): i <= _empty_/n75.v().(i)
       |[6:20..6:23): Int => scala/Int#
       |[6:26..6:32): String => scala/Predef.String#
       |[6:35..6:36): i => _empty_/n75.v().(i)
       |[6:37..6:45): toString => scala/Any#toString().
       |[7:6..7:7): r <= _empty_/n75.r.
       |[7:14..7:15): R => _empty_/n75.R#
       |[7:15..7:15):  => _empty_/n75.R#`<init>`().
       |[8:6..8:7): q <= _empty_/n75.q.
       |[8:14..8:15): Q => _empty_/n75.Q#
       |[8:15..8:15):  => _empty_/n75.Q#`<init>`().
       |[9:6..9:7): x <= _empty_/n75.x.
       |[10:6..10:7): s <= _empty_/n75.s().
       |[10:14..10:15): R => _empty_/n75.R#
       |[10:15..10:15):  => _empty_/n75.R#`<init>`().
       |[11:6..11:7): a <= _empty_/n75.a.
       |[11:14..11:16): +: => _empty_/n75.R#`+:`().
       |[11:17..11:18): r => _empty_/n75.r.
       |[12:6..12:7): b <= _empty_/n75.b.
       |[12:10..12:11): x => _empty_/n75.x.
       |[12:12..12:14): +: => _empty_/n75.R#`+:`().
       |[12:15..12:16): r => _empty_/n75.r.
       |[13:6..13:7): d <= _empty_/n75.d.
       |[13:14..13:16): +: => _empty_/n75.RQ#`+:`().
       |[13:17..13:18): q => _empty_/n75.q.
       |[14:6..14:7): e <= _empty_/n75.e.
       |[14:10..14:11): x => _empty_/n75.x.
       |[14:12..14:14): +: => _empty_/n75.RQ#`+:`().
       |[14:15..14:16): q => _empty_/n75.q.
       |[15:6..15:7): f <= _empty_/n75.f.
       |[15:10..15:11): r => _empty_/n75.r.
       |[15:12..15:13): + => _empty_/n75.R#`+`().
       |[15:14..15:15): x => _empty_/n75.x.
       |[16:2..16:3): s => _empty_/n75.`s_=`().
       |[16:2..16:3): s => _empty_/n75.s().
       |[16:4..16:7): +:= => _empty_/n75.R#`+:`().
       |[16:8..16:9): x => _empty_/n75.x.
       |""".stripMargin,
  )

  synthetics(
    "right-associative operators beside a view on the left operand",
    n75,
    """|[11:10..11:18): "s" +: r => *(c)
       |  c => _empty_/n75.c.
       |[12:10..12:11): x => v(*)
       |  v => _empty_/n75.v().
       |[12:10..12:16): x +: r => *(c)
       |  c => _empty_/n75.c.
       |[13:17..13:18): q => RQ(*)
       |  RQ => _empty_/n75.RQ().
       |[14:10..14:11): x => v(*)
       |  v => _empty_/n75.v().
       |[14:15..14:16): q => RQ(*)
       |  RQ => _empty_/n75.RQ().
       |[15:14..15:15): x => v(*)
       |  v => _empty_/n75.v().
       |[16:2..16:9): s +:= x => *(c)
       |  c => _empty_/n75.c.
       |[16:8..16:9): x => v(*)
       |  v => _empty_/n75.v().
       |""".stripMargin,
  )

  private val n76 =
    """|object n76 {
       |  class C
       |  implicit val c: C = new C
       |  class R { def +:(s: String) = this }
       |  class B { def +:(s: => String)(implicit c: C) = this }
       |  implicit def toS(r: R): String = ""
       |  implicit def v(i: Int): String = i.toString
       |  def f(s: String) = s
       |  final val K = 1
       |  val r = new R
       |  val q = new B
       |  val x = 2
       |  val a: String = x +: r
       |  val b: String = K +: r
       |  val d = f(x +: r)
       |  val g: Seq[Int] = 1 +: Array(2)
       |  val h = x +: q
       |  val i = { println(); x } +: r
       |  val j = { println(); x } +: q
       |  class B2 { def +:(i: => Int)(implicit c: C) = this }
       |  val k = x +: new B2
       |  val l = "s" +: q
       |  val m = collection.mutable.Map[String, Int]()
       |  def n() = "a"
       |  m(n()) += 1
       |}
       |""".stripMargin

  occurrences(
    "right-associative operators under a view on the result",
    n76,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[0:7..0:10): n76 <= _empty_/n76.
             |[1:8..1:9): C <= _empty_/n76.C#
             |[1:9..1:9):  <= _empty_/n76.C#`<init>`().
             |[2:15..2:16): c <= _empty_/n76.c.
             |[2:18..2:19): C => _empty_/n76.C#
             |[2:26..2:27): C => _empty_/n76.C#
             |[2:27..2:27):  => _empty_/n76.C#`<init>`().
             |[3:8..3:9): R <= _empty_/n76.R#
             |[3:10..3:10):  <= _empty_/n76.R#`<init>`().
             |[3:16..3:18): +: <= _empty_/n76.R#`+:`().
             |[3:19..3:20): s <= _empty_/n76.R#`+:`().(s)
             |[3:22..3:28): String => scala/Predef.String#
             |[4:8..4:9): B <= _empty_/n76.B#
             |[4:10..4:10):  <= _empty_/n76.B#`<init>`().
             |[4:16..4:18): +: <= _empty_/n76.B#`+:`().
             |[4:19..4:20): s <= _empty_/n76.B#`+:`().(s)
             |[4:25..4:31): String => scala/Predef.String#
             |[4:42..4:43): c <= _empty_/n76.B#`+:`().(c)
             |[4:45..4:46): C => _empty_/n76.C#
             |[5:15..5:18): toS <= _empty_/n76.toS().
             |[5:19..5:20): r <= _empty_/n76.toS().(r)
             |[5:22..5:23): R => _empty_/n76.R#
             |[5:26..5:32): String => scala/Predef.String#
             |[6:15..6:16): v <= _empty_/n76.v().
             |[6:17..6:18): i <= _empty_/n76.v().(i)
             |[6:20..6:23): Int => scala/Int#
             |[6:26..6:32): String => scala/Predef.String#
             |[6:35..6:36): i => _empty_/n76.v().(i)
             |[6:37..6:45): toString => scala/Any#toString().
             |[7:6..7:7): f <= _empty_/n76.f().
             |[7:8..7:9): s <= _empty_/n76.f().(s)
             |[7:11..7:17): String => scala/Predef.String#
             |[7:21..7:22): s => _empty_/n76.f().(s)
             |[8:12..8:13): K <= _empty_/n76.K.
             |[9:6..9:7): r <= _empty_/n76.r.
             |[9:14..9:15): R => _empty_/n76.R#
             |[9:15..9:15):  => _empty_/n76.R#`<init>`().
             |[10:6..10:7): q <= _empty_/n76.q.
             |[10:14..10:15): B => _empty_/n76.B#
             |[10:15..10:15):  => _empty_/n76.B#`<init>`().
             |[11:6..11:7): x <= _empty_/n76.x.
             |[12:6..12:7): a <= _empty_/n76.a.
             |[12:9..12:15): String => scala/Predef.String#
             |[12:18..12:19): x => _empty_/n76.x.
             |[12:20..12:22): +: => _empty_/n76.R#`+:`().
             |[12:23..12:24): r => _empty_/n76.r.
             |[13:6..13:7): b <= _empty_/n76.b.
             |[13:9..13:15): String => scala/Predef.String#
             |[13:18..13:19): K => _empty_/n76.K.
             |[13:20..13:22): +: => _empty_/n76.R#`+:`().
             |[13:23..13:24): r => _empty_/n76.r.
             |[14:6..14:7): d <= _empty_/n76.d.
             |[14:10..14:11): f => _empty_/n76.f().
             |[14:12..14:13): x => _empty_/n76.x.
             |[14:14..14:16): +: => _empty_/n76.R#`+:`().
             |[14:17..14:18): r => _empty_/n76.r.
             |[15:6..15:7): g <= _empty_/n76.g.
             |[15:9..15:12): Seq => scala/package.Seq#
             |[15:13..15:16): Int => scala/Int#
             |[15:22..15:24): +: => scala/collection/SeqLike#`+:`().
             |[15:25..15:30): Array => scala/Array.
             |[16:6..16:7): h <= _empty_/n76.h.
             |[16:10..16:11): x => _empty_/n76.x.
             |[16:12..16:14): +: => _empty_/n76.B#`+:`().
             |[16:15..16:16): q => _empty_/n76.q.
             |[17:6..17:7): i <= _empty_/n76.i.
             |[17:12..17:19): println => scala/Predef.println().
             |[17:23..17:24): x => _empty_/n76.x.
             |[17:27..17:29): +: => _empty_/n76.R#`+:`().
             |[17:30..17:31): r => _empty_/n76.r.
             |[18:6..18:7): j <= _empty_/n76.j.
             |[18:12..18:19): println => scala/Predef.println().
             |[18:23..18:24): x => _empty_/n76.x.
             |[18:27..18:29): +: => _empty_/n76.B#`+:`().
             |[18:30..18:31): q => _empty_/n76.q.
             |[19:8..19:10): B2 <= _empty_/n76.B2#
             |[19:11..19:11):  <= _empty_/n76.B2#`<init>`().
             |[19:17..19:19): +: <= _empty_/n76.B2#`+:`().
             |[19:20..19:21): i <= _empty_/n76.B2#`+:`().(i)
             |[19:26..19:29): Int => scala/Int#
             |[19:40..19:41): c <= _empty_/n76.B2#`+:`().(c)
             |[19:43..19:44): C => _empty_/n76.C#
             |[20:6..20:7): k <= _empty_/n76.k.
             |[20:10..20:11): x => _empty_/n76.x.
             |[20:12..20:14): +: => _empty_/n76.B2#`+:`().
             |[20:19..20:21): B2 => _empty_/n76.B2#
             |[20:21..20:21):  => _empty_/n76.B2#`<init>`().
             |[21:6..21:7): l <= _empty_/n76.l.
             |[21:14..21:16): +: => _empty_/n76.B#`+:`().
             |[21:17..21:18): q => _empty_/n76.q.
             |[22:6..22:7): m <= _empty_/n76.m.
             |[22:10..22:20): collection => scala/collection/
             |[22:21..22:28): mutable => scala/collection/mutable/
             |[22:29..22:32): Map => scala/collection/mutable/Map.
             |[22:33..22:39): String => scala/Predef.String#
             |[22:41..22:44): Int => scala/Int#
             |[23:6..23:7): n <= _empty_/n76.n().
             |[24:2..24:3): m => _empty_/n76.m.
             |[24:4..24:5): n => _empty_/n76.n().
             |[24:9..24:11): += => scala/Int#`+`(+4).
             |""".stripMargin
      },
      """|[0:7..0:10): n76 <= _empty_/n76.
         |[1:8..1:9): C <= _empty_/n76.C#
         |[1:9..1:9):  <= _empty_/n76.C#`<init>`().
         |[2:15..2:16): c <= _empty_/n76.c.
         |[2:18..2:19): C => _empty_/n76.C#
         |[2:26..2:27): C => _empty_/n76.C#
         |[2:27..2:27):  => _empty_/n76.C#`<init>`().
         |[3:8..3:9): R <= _empty_/n76.R#
         |[3:10..3:10):  <= _empty_/n76.R#`<init>`().
         |[3:16..3:18): +: <= _empty_/n76.R#`+:`().
         |[3:19..3:20): s <= _empty_/n76.R#`+:`().(s)
         |[3:22..3:28): String => scala/Predef.String#
         |[4:8..4:9): B <= _empty_/n76.B#
         |[4:10..4:10):  <= _empty_/n76.B#`<init>`().
         |[4:16..4:18): +: <= _empty_/n76.B#`+:`().
         |[4:19..4:20): s <= _empty_/n76.B#`+:`().(s)
         |[4:25..4:31): String => scala/Predef.String#
         |[4:42..4:43): c <= _empty_/n76.B#`+:`().(c)
         |[4:45..4:46): C => _empty_/n76.C#
         |[5:15..5:18): toS <= _empty_/n76.toS().
         |[5:19..5:20): r <= _empty_/n76.toS().(r)
         |[5:22..5:23): R => _empty_/n76.R#
         |[5:26..5:32): String => scala/Predef.String#
         |[6:15..6:16): v <= _empty_/n76.v().
         |[6:17..6:18): i <= _empty_/n76.v().(i)
         |[6:20..6:23): Int => scala/Int#
         |[6:26..6:32): String => scala/Predef.String#
         |[6:35..6:36): i => _empty_/n76.v().(i)
         |[6:37..6:45): toString => scala/Any#toString().
         |[7:6..7:7): f <= _empty_/n76.f().
         |[7:8..7:9): s <= _empty_/n76.f().(s)
         |[7:11..7:17): String => scala/Predef.String#
         |[7:21..7:22): s => _empty_/n76.f().(s)
         |[8:12..8:13): K <= _empty_/n76.K.
         |[9:6..9:7): r <= _empty_/n76.r.
         |[9:14..9:15): R => _empty_/n76.R#
         |[9:15..9:15):  => _empty_/n76.R#`<init>`().
         |[10:6..10:7): q <= _empty_/n76.q.
         |[10:14..10:15): B => _empty_/n76.B#
         |[10:15..10:15):  => _empty_/n76.B#`<init>`().
         |[11:6..11:7): x <= _empty_/n76.x.
         |[12:6..12:7): a <= _empty_/n76.a.
         |[12:9..12:15): String => scala/Predef.String#
         |[12:18..12:19): x => _empty_/n76.x.
         |[12:20..12:22): +: => _empty_/n76.R#`+:`().
         |[12:23..12:24): r => _empty_/n76.r.
         |[13:6..13:7): b <= _empty_/n76.b.
         |[13:9..13:15): String => scala/Predef.String#
         |[13:18..13:19): K => _empty_/n76.K.
         |[13:20..13:22): +: => _empty_/n76.R#`+:`().
         |[13:23..13:24): r => _empty_/n76.r.
         |[14:6..14:7): d <= _empty_/n76.d.
         |[14:10..14:11): f => _empty_/n76.f().
         |[14:12..14:13): x => _empty_/n76.x.
         |[14:14..14:16): +: => _empty_/n76.R#`+:`().
         |[14:17..14:18): r => _empty_/n76.r.
         |[15:6..15:7): g <= _empty_/n76.g.
         |[15:9..15:12): Seq => scala/package.Seq#
         |[15:13..15:16): Int => scala/Int#
         |[15:22..15:24): +: => scala/collection/ArrayOps#`+:`().
         |[15:25..15:30): Array => scala/Array.
         |[16:6..16:7): h <= _empty_/n76.h.
         |[16:10..16:11): x => _empty_/n76.x.
         |[16:12..16:14): +: => _empty_/n76.B#`+:`().
         |[16:15..16:16): q => _empty_/n76.q.
         |[17:6..17:7): i <= _empty_/n76.i.
         |[17:12..17:19): println => scala/Predef.println().
         |[17:23..17:24): x => _empty_/n76.x.
         |[17:27..17:29): +: => _empty_/n76.R#`+:`().
         |[17:30..17:31): r => _empty_/n76.r.
         |[18:6..18:7): j <= _empty_/n76.j.
         |[18:12..18:19): println => scala/Predef.println().
         |[18:23..18:24): x => _empty_/n76.x.
         |[18:27..18:29): +: => _empty_/n76.B#`+:`().
         |[18:30..18:31): q => _empty_/n76.q.
         |[19:8..19:10): B2 <= _empty_/n76.B2#
         |[19:11..19:11):  <= _empty_/n76.B2#`<init>`().
         |[19:17..19:19): +: <= _empty_/n76.B2#`+:`().
         |[19:20..19:21): i <= _empty_/n76.B2#`+:`().(i)
         |[19:26..19:29): Int => scala/Int#
         |[19:40..19:41): c <= _empty_/n76.B2#`+:`().(c)
         |[19:43..19:44): C => _empty_/n76.C#
         |[20:6..20:7): k <= _empty_/n76.k.
         |[20:10..20:11): x => _empty_/n76.x.
         |[20:12..20:14): +: => _empty_/n76.B2#`+:`().
         |[20:19..20:21): B2 => _empty_/n76.B2#
         |[20:21..20:21):  => _empty_/n76.B2#`<init>`().
         |[21:6..21:7): l <= _empty_/n76.l.
         |[21:14..21:16): +: => _empty_/n76.B#`+:`().
         |[21:17..21:18): q => _empty_/n76.q.
         |[22:6..22:7): m <= _empty_/n76.m.
         |[22:10..22:20): collection => scala/collection/
         |[22:21..22:28): mutable => scala/collection/mutable/
         |[22:29..22:32): Map => scala/collection/mutable/Map.
         |[22:33..22:39): String => scala/Predef.String#
         |[22:41..22:44): Int => scala/Int#
         |[23:6..23:7): n <= _empty_/n76.n().
         |[24:2..24:3): m => _empty_/n76.m.
         |[24:4..24:5): n => _empty_/n76.n().
         |[24:9..24:11): += => scala/Int#`+`(+4).
         |""".stripMargin,
    ),
  )

  synthetics(
    "right-associative operators under a view on the result",
    n76,
    ScalaVersion.getExpected(
      List {
        ScalaVersion.Scala212 ->
          """|[12:18..12:19): x => v(*)
             |  v => _empty_/n76.v().
             |[12:18..12:24): x +: r => toS(*)
             |  toS => _empty_/n76.toS().
             |[13:18..13:19): K => v(*)
             |  v => _empty_/n76.v().
             |[13:18..13:24): K +: r => toS(*)
             |  toS => _empty_/n76.toS().
             |[14:12..14:13): x => v(*)
             |  v => _empty_/n76.v().
             |[14:12..14:18): x +: r => toS(*)
             |  toS => _empty_/n76.toS().
             |[15:20..15:33): 1 +: Array(2) => *(fallbackCanBuildFrom(dummyImplicit))
             |  fallbackCanBuildFrom => scala/FallbackArrayBuilding#fallbackCanBuildFrom().
             |  dummyImplicit => scala/Predef.DummyImplicit.dummyImplicit().
             |[15:22..15:33): +: Array(2) => *[Int, Seq[Int]]
             |  Int => scala/Int#
             |  Seq => scala/package.Seq#
             |[15:25..15:30): Array => *.apply
             |  apply => scala/Array.apply(+5).
             |[15:25..15:33): Array(2) => intArrayOps(*)
             |  intArrayOps => scala/Predef.intArrayOps().
             |[16:10..16:11): x => v(*)
             |  v => _empty_/n76.v().
             |[16:10..16:16): x +: q => *(c)
             |  c => _empty_/n76.c.
             |[17:10..17:26): { println(); x } => v(*)
             |  v => _empty_/n76.v().
             |[18:10..18:26): { println(); x } => v(*)
             |  v => _empty_/n76.v().
             |[18:10..18:31): { println(); x } +: q => *(c)
             |  c => _empty_/n76.c.
             |[20:10..20:21): x +: new B2 => *(c)
             |  c => _empty_/n76.c.
             |[21:10..21:18): "s" +: q => *(c)
             |  c => _empty_/n76.c.
             |[22:10..22:32): collection.mutable.Map => *.apply
             |  apply => scala/collection/generic/GenMapFactory#apply().
             |[24:2..24:3): m => *.update
             |  update => scala/collection/mutable/MapLike#update().
             |[24:2..24:3): m => *.apply
             |  apply => scala/collection/MapLike#apply().
             |""".stripMargin
      },
      """|[12:18..12:19): x => v(*)
         |  v => _empty_/n76.v().
         |[12:18..12:24): x +: r => toS(*)
         |  toS => _empty_/n76.toS().
         |[13:18..13:19): K => v(*)
         |  v => _empty_/n76.v().
         |[13:18..13:24): K +: r => toS(*)
         |  toS => _empty_/n76.toS().
         |[14:12..14:13): x => v(*)
         |  v => _empty_/n76.v().
         |[14:12..14:18): x +: r => toS(*)
         |  toS => _empty_/n76.toS().
         |[15:20..15:33): 1 +: Array(2) => Predef.copyArrayToImmutableIndexedSeq[Int](*)
         |  Predef => scala/Predef.
         |  copyArrayToImmutableIndexedSeq => scala/LowPriorityImplicits2#copyArrayToImmutableIndexedSeq().
         |  Int => scala/Int#
         |[15:20..15:33): 1 +: Array(2) => *((`macro-expandee` : ClassTag[Int]))
         |  ClassTag => scala/reflect/ClassTag#
         |  Int => scala/Int#
         |[15:22..15:33): +: Array(2) => *[Int]
         |  Int => scala/Int#
         |[15:25..15:30): Array => *.apply
         |  apply => scala/Array.apply(+5).
         |[15:25..15:33): Array(2) => intArrayOps(*)
         |  intArrayOps => scala/Predef.intArrayOps().
         |[16:10..16:11): x => v(*)
         |  v => _empty_/n76.v().
         |[16:10..16:16): x +: q => *(c)
         |  c => _empty_/n76.c.
         |[17:10..17:26): { println(); x } => v(*)
         |  v => _empty_/n76.v().
         |[18:10..18:26): { println(); x } => v(*)
         |  v => _empty_/n76.v().
         |[18:10..18:31): { println(); x } +: q => *(c)
         |  c => _empty_/n76.c.
         |[20:10..20:21): x +: new B2 => *(c)
         |  c => _empty_/n76.c.
         |[21:10..21:18): "s" +: q => *(c)
         |  c => _empty_/n76.c.
         |[22:10..22:32): collection.mutable.Map => *.apply
         |  apply => scala/collection/MapFactory.Delegate#apply().
         |[24:2..24:3): m => *.update
         |  update => scala/collection/mutable/MapOps#update().
         |[24:2..24:3): m => *.apply
         |  apply => scala/collection/MapOps#apply().
         |""".stripMargin,
    ),
  )

  test("synthetic locals of a match after patmat") {
    computeDatabaseFromSnippet(
      """|object n72 {
         |  def m(x: Any) = x match { case i: Int => i }
         |}
         |""".stripMargin,
    )
    val unit = g.currentRun.units.toList.last
    g.currentRun.phaseNamed("patmat").asInstanceOf[g.GlobalPhase].apply(unit)
    val locals = unit.body.collect { case t: g.ValDef if t.symbol.isSynthetic => t.symbol }
    assertNotEquals(locals, Nil)
    assertEquals(locals.filter(_.attachments.contains[TyperOps#ValDefRhs]), Nil)
  }

  occurrences(
    "aliases in a repeated parameter's type",
    """|package n89a { object o { class C; type A = C } }
       |object n89 {
       |  import n89a.o._
       |  def m(a: String*) = a
       |  def k(a: List[C]*) = a
       |  def l(a: scala.List[Int]*) = a
       |  def p(a: n89a.o.A*) = a
       |  def q(a: A*) = a
       |  def r(a: (Int Either String)*) = a
       |}
       |""".stripMargin,
    """|[0:8..0:12): n89a <= n89a/
       |[0:22..0:23): o <= n89a/o.
       |[0:32..0:33): C <= n89a/o.C#
       |[0:33..0:33):  <= n89a/o.C#`<init>`().
       |[0:40..0:41): A <= n89a/o.A#
       |[0:44..0:45): C => n89a/o.C#
       |[1:7..1:10): n89 <= _empty_/n89.
       |[2:9..2:13): n89a => n89a/
       |[2:14..2:15): o => n89a/o.
       |[3:6..3:7): m <= _empty_/n89.m().
       |[3:8..3:9): a <= _empty_/n89.m().(a)
       |[3:11..3:17): String => scala/Predef.String#
       |[3:22..3:23): a => _empty_/n89.m().(a)
       |[4:6..4:7): k <= _empty_/n89.k().
       |[4:8..4:9): a <= _empty_/n89.k().(a)
       |[4:11..4:15): List => scala/package.List#
       |[4:16..4:17): C => n89a/o.C#
       |[4:23..4:24): a => _empty_/n89.k().(a)
       |[5:6..5:7): l <= _empty_/n89.l().
       |[5:8..5:9): a <= _empty_/n89.l().(a)
       |[5:11..5:16): scala => scala/
       |[5:17..5:21): List => scala/package.List#
       |[5:22..5:25): Int => scala/Int#
       |[5:31..5:32): a => _empty_/n89.l().(a)
       |[6:6..6:7): p <= _empty_/n89.p().
       |[6:8..6:9): a <= _empty_/n89.p().(a)
       |[6:11..6:15): n89a => n89a/
       |[6:16..6:17): o => n89a/o.
       |[6:18..6:19): A => n89a/o.A#
       |[6:24..6:25): a => _empty_/n89.p().(a)
       |[7:6..7:7): q <= _empty_/n89.q().
       |[7:8..7:9): a <= _empty_/n89.q().(a)
       |[7:11..7:12): A => n89a/o.A#
       |[7:17..7:18): a => _empty_/n89.q().(a)
       |[8:6..8:7): r <= _empty_/n89.r().
       |[8:8..8:9): a <= _empty_/n89.r().(a)
       |[8:12..8:15): Int => scala/Int#
       |[8:16..8:22): Either => scala/package.Either#
       |[8:23..8:29): String => scala/Predef.String#
       |[8:35..8:36): a => _empty_/n89.r().(a)
       |""".stripMargin,
  )

  occurrences(
    "the scala package's `Seq` in a repeated parameter's type",
    """|object n90 {
       |  def m(a: Seq[Int]*) = a
       |}
       |""".stripMargin,
    """|[0:7..0:10): n90 <= _empty_/n90.
       |[1:6..1:7): m <= _empty_/n90.m().
       |[1:8..1:9): a <= _empty_/n90.m().(a)
       |[1:11..1:14): Seq => scala/package.Seq#
       |[1:15..1:18): Int => scala/Int#
       |[1:24..1:25): a => _empty_/n90.m().(a)
       |""".stripMargin,
  )

  occurrences(
    "an alias in a repeated parameter of a case class",
    """|object n91 {
       |  case class K(a: String*)
       |  object L
       |  case class L(a: String*)
       |}
       |""".stripMargin,
    """|[0:7..0:10): n91 <= _empty_/n91.
       |[1:13..1:14): K <= _empty_/n91.K#
       |[1:14..1:14):  <= _empty_/n91.K#`<init>`().
       |[1:15..1:16): a <= _empty_/n91.K#`<init>`().(a)
       |[1:15..1:16): a <= _empty_/n91.K#a.
       |[1:18..1:24): String => scala/Predef.String#
       |[2:9..2:10): L <= _empty_/n91.L.
       |[3:13..3:14): L <= _empty_/n91.L#
       |[3:14..3:14):  <= _empty_/n91.L#`<init>`().
       |[3:15..3:16): a <= _empty_/n91.L#`<init>`().(a)
       |[3:15..3:16): a <= _empty_/n91.L#a.
       |[3:18..3:24): String => scala/Predef.String#
       |""".stripMargin,
  )

  occurrences(
    "aliases in a repeated parameter of a case class after its companion",
    """|package n92a { object o { class C; type A = C } }
       |object n92 {
       |  object K
       |  case class K(a: n92a.o.A*)
       |  object L
       |  case class L(a: List[Int]*)
       |  object M
       |  case class M(a: (Int Either String)*)
       |}
       |""".stripMargin,
    """|[0:8..0:12): n92a <= n92a/
       |[0:22..0:23): o <= n92a/o.
       |[0:32..0:33): C <= n92a/o.C#
       |[0:33..0:33):  <= n92a/o.C#`<init>`().
       |[0:40..0:41): A <= n92a/o.A#
       |[0:44..0:45): C => n92a/o.C#
       |[1:7..1:10): n92 <= _empty_/n92.
       |[2:9..2:10): K <= _empty_/n92.K.
       |[3:13..3:14): K <= _empty_/n92.K#
       |[3:14..3:14):  <= _empty_/n92.K#`<init>`().
       |[3:15..3:16): a <= _empty_/n92.K#`<init>`().(a)
       |[3:15..3:16): a <= _empty_/n92.K#a.
       |[3:18..3:22): n92a => n92a/
       |[3:23..3:24): o => n92a/o.
       |[3:25..3:26): A => n92a/o.A#
       |[4:9..4:10): L <= _empty_/n92.L.
       |[5:13..5:14): L <= _empty_/n92.L#
       |[5:14..5:14):  <= _empty_/n92.L#`<init>`().
       |[5:15..5:16): a <= _empty_/n92.L#`<init>`().(a)
       |[5:15..5:16): a <= _empty_/n92.L#a.
       |[5:18..5:22): List => scala/package.List#
       |[5:23..5:26): Int => scala/Int#
       |[6:9..6:10): M <= _empty_/n92.M.
       |[7:13..7:14): M <= _empty_/n92.M#
       |[7:14..7:14):  <= _empty_/n92.M#`<init>`().
       |[7:15..7:16): a <= _empty_/n92.M#`<init>`().(a)
       |[7:15..7:16): a <= _empty_/n92.M#a.
       |[7:19..7:22): Int => scala/Int#
       |[7:23..7:29): Either => scala/package.Either#
       |[7:30..7:36): String => scala/Predef.String#
       |""".stripMargin,
  )

  occurrences(
    "an alias in a repeated parameter before a default argument",
    """|object n93 {
       |  object K
       |  class K(a: String*)(b: Int = 0)
       |  class L(a: String*)(b: Int = 0)
       |  object L
       |}
       |""".stripMargin,
    """|[0:7..0:10): n93 <= _empty_/n93.
       |[1:9..1:10): K <= _empty_/n93.K.
       |[2:8..2:9): K <= _empty_/n93.K#
       |[2:9..2:9):  <= _empty_/n93.K#`<init>`().
       |[2:10..2:11): a <= _empty_/n93.K#`<init>`().(a)
       |[2:10..2:11): a <= _empty_/n93.K#a.
       |[2:13..2:19): String => scala/Predef.String#
       |[2:22..2:23): b <= _empty_/n93.K#`<init>`().(b)
       |[2:22..2:23): b <= _empty_/n93.K#b.
       |[2:25..2:28): Int => scala/Int#
       |[3:8..3:9): L <= _empty_/n93.L#
       |[3:9..3:9):  <= _empty_/n93.L#`<init>`().
       |[3:10..3:11): a <= _empty_/n93.L#`<init>`().(a)
       |[3:10..3:11): a <= _empty_/n93.L#a.
       |[3:13..3:19): String => scala/Predef.String#
       |[3:22..3:23): b <= _empty_/n93.L#`<init>`().(b)
       |[3:22..3:23): b <= _empty_/n93.L#b.
       |[3:25..3:28): Int => scala/Int#
       |[4:9..4:10): L <= _empty_/n93.L.
       |""".stripMargin,
  )

  if (ScalaVersion.is212) occurrences(
    "a repeated parameter of a function type",
    """|object n94 {
       |  def f(g: (String*) => Int) = g
       |  def h(g: (scala.Int*) => Int) = g
       |}
       |""".stripMargin,
    """|[0:7..0:10): n94 <= _empty_/n94.
       |[1:6..1:7): f <= _empty_/n94.f().
       |[1:8..1:9): g <= _empty_/n94.f().(g)
       |[1:12..1:18): String => scala/Predef.String#
       |[1:24..1:27): Int => scala/Int#
       |[1:31..1:32): g => _empty_/n94.f().(g)
       |[2:6..2:7): h <= _empty_/n94.h().
       |[2:8..2:9): g <= _empty_/n94.h().(g)
       |[2:12..2:17): scala => scala/
       |[2:18..2:21): Int => scala/Int#
       |[2:27..2:30): Int => scala/Int#
       |[2:34..2:35): g => _empty_/n94.h().(g)
       |""".stripMargin,
  )

  occurrences(
    "a local alias and a renamed alias in a repeated parameter's type",
    """|object n95 {
       |  import scala.{List => L}
       |  def m = { type A = String; def k(a: A*) = a; k() }
       |  def l(a: L[Int]*) = a
       |}
       |""".stripMargin,
    """|[0:7..0:10): n95 <= _empty_/n95.
       |[1:9..1:14): scala => scala/
       |[1:16..1:20): List => scala/package.List#
       |[1:16..1:20): List => scala/package.List.
       |[2:6..2:7): m <= _empty_/n95.m().
       |[2:17..2:18): A <= local0
       |[2:21..2:27): String => scala/Predef.String#
       |[2:33..2:34): k <= local1
       |[2:35..2:36): a <= local2
       |[2:38..2:39): A => local0
       |[2:44..2:45): a => local2
       |[2:47..2:48): k => local1
       |[3:6..3:7): l <= _empty_/n95.l().
       |[3:8..3:9): a <= _empty_/n95.l().(a)
       |[3:11..3:12): L => scala/package.List#
       |[3:13..3:16): Int => scala/Int#
       |[3:22..3:23): a => _empty_/n95.l().(a)
       |""".stripMargin,
  )

}
