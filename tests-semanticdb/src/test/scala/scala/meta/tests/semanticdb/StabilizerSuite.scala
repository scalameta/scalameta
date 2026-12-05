package scala.meta.tests.semanticdb

class StabilizerSuite extends SemanticdbSuite {

  private def occurrences(name: String, code: String, expected: String)(implicit
      loc: munit.Location,
  ): Unit = checkSection(s"$name: occurrences", code, expected, "Occurrences")

  synthetics(
    "an implicit argument of a qualifier with a dependent method",
    """|package st1
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def m(implicit c: Codec { type T = Int }) = implicitly[Codec { type T = Int }].enc(1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:55..2:89): implicitly[Codec { type T = Int }] => *(c)
         |  c => st1/O.m().(c)
         |""".stripMargin
    else "",
  )

  synthetics(
    "an added apply with an implicit argument in a qualifier with a dependent method",
    """|package st2
       |trait Codec { type T; def enc(t: T): Int }
       |object Codec { def apply[A](implicit c: Codec { type T = A }): Codec { type T = A } = c }
       |object O { def m(implicit c: Codec { type T = Int }) = Codec[Int].enc(1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[3:55..3:60): Codec => *.apply
         |  apply => st2/Codec.apply().
         |[3:55..3:65): Codec[Int] => *(c)
         |  c => st2/O.m().(c)
         |""".stripMargin
    else "",
  )

  synthetics(
    "an inferred type argument in a qualifier with a dependent method",
    """|package st3
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1).enc(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  synthetics(
    "an implicit conversion of a qualifier with a dependent method",
    """|package st4
       |trait Codec { type T; def enc(t: T): Int }
       |object O { implicit def conv(s: String): Codec { type T = Int } = null; def m = "a".enc(1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:80..2:83): "a" => conv(*)
         |  conv => st4/O.conv().
         |""".stripMargin
    else "",
  )

  synthetics(
    "an inferred type argument in the left side of an infix dependent method",
    """|package st5
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1) enc 2 }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  synthetics(
    "an inferred type argument in the qualifier of a qualifier with a dependent method",
    """|package st6
       |trait Codec { type T; def enc(t: T): Int }
       |trait Box[A] { def self: Codec { type T = A } }
       |object O { def mk[A](a: A): Box[A] = null; def m = mk(1).self.enc(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[3:51..3:53): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  synthetics(
    "an added apply that is a dependent method",
    """|package st10
       |trait Codec { type T; def apply(t: T): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1)(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |[2:65..2:70): mk(1) => *.apply
         |  apply => st10/Codec#apply().
         |""".stripMargin
    else "",
  )

  synthetics(
    "an implicit argument of a name that is a qualifier with a dependent method",
    """|package st11
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def codec(implicit c: Codec { type T = Int }): Codec { type T = Int } = c; def m(implicit c: Codec { type T = Int }) = codec.enc(1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:130..2:135): codec => *(c)
         |  c => st11/O.m().(c)
         |""".stripMargin
    else "",
  )

  synthetics(
    "an inferred type argument in a qualifier with a dependent method and named arguments",
    """|package st12
       |trait Codec { type T; def h(a: T, b: Int): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1).h(b = 1, a = 2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  synthetics(
    "an implicit conversion in the argument of a dependent method",
    """|package st7
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1).enc("ab".size) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |[2:75..2:79): "ab" => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin
    else
      """|[2:75..2:79): "ab" => augmentString(*)
         |  augmentString => scala/Predef.augmentString().
         |""".stripMargin,
  )

  synthetics(
    "an added apply with an implicit argument in a qualifier with a method that is not dependent",
    """|package st8
       |trait Codec { type T; def enc(t: T): Int; def len(s: String): Int }
       |object Codec { def apply[A](implicit c: Codec { type T = A }): Codec { type T = A } = c }
       |object O { def m(implicit c: Codec { type T = Int }) = Codec[Int].len("a") }
       |""".stripMargin,
    """|[3:55..3:60): Codec => *.apply
       |  apply => st8/Codec.apply().
       |[3:55..3:65): Codec[Int] => *(c)
       |  c => st8/O.m().(c)
       |""".stripMargin,
  )

  synthetics(
    "an inferred type argument of a dependent method",
    """|package st13
       |trait Codec { type T; def encG[B](t: T, b: B): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1).encG(2, 3) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |[2:65..2:75): mk(1).encG => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else
      """|[2:65..2:75): mk(1).encG => *[Int]
         |  Int => scala/Int#
         |""".stripMargin,
  )

  synthetics(
    "a bare apply as a qualifier with a dependent method",
    """|package st14
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def apply[A](a: A): Codec { type T = A } = null; def m = apply(1).enc(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:68..2:73): apply => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  occurrences(
    "a bare apply as a qualifier with a dependent method",
    """|package st14
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def apply[A](a: A): Codec { type T = A } = null; def m = apply(1).enc(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st14 <= st14/
         |[1:6..1:11): Codec <= st14/Codec#
         |[1:19..1:20): T <= st14/Codec#T#
         |[1:26..1:29): enc <= st14/Codec#enc().
         |[1:30..1:31): t <= st14/Codec#enc().(t)
         |[1:33..1:34): T => st14/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:7..2:8): O <= st14/O.
         |[2:15..2:20): apply <= st14/O.apply().
         |[2:21..2:22): A <= st14/O.apply().[A]
         |[2:24..2:25): a <= st14/O.apply().(a)
         |[2:27..2:28): A => st14/O.apply().[A]
         |[2:31..2:36): Codec => st14/Codec#
         |[2:44..2:45): T <= local0
         |[2:48..2:49): A => st14/O.apply().[A]
         |[2:64..2:65): m <= st14/O.m().
         |[2:68..2:73): apply => st14/O.apply().
         |[2:77..2:80): enc => st14/Codec#enc().
         |""".stripMargin
    else
      """|[0:8..0:12): st14 <= st14/
         |[1:6..1:11): Codec <= st14/Codec#
         |[1:19..1:20): T <= st14/Codec#T#
         |[1:26..1:29): enc <= st14/Codec#enc().
         |[1:30..1:31): t <= st14/Codec#enc().(t)
         |[1:33..1:34): T => st14/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:7..2:8): O <= st14/O.
         |[2:15..2:20): apply <= st14/O.apply().
         |[2:21..2:22): A <= st14/O.apply().[A]
         |[2:24..2:25): a <= st14/O.apply().(a)
         |[2:27..2:28): A => st14/O.apply().[A]
         |[2:31..2:36): Codec => st14/Codec#
         |[2:44..2:45): T <= local0
         |[2:48..2:49): A => st14/O.apply().[A]
         |[2:64..2:65): m <= st14/O.m().
         |[2:77..2:80): enc => st14/Codec#enc().
         |""".stripMargin,
  )

  synthetics(
    "a written apply that is a dependent method",
    """|package st15
       |trait Codec { type T; def apply(t: T): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1).apply(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  synthetics(
    "a written apply with named arguments",
    """|package st16
       |class F2 { def apply(a: Int, b: Int) = a }
       |object O { def g2() = new F2; def t2 = g2().apply(b = 1, a = 2); def t3 = g2() apply (b = 1, a = 2) }
       |""".stripMargin,
    "",
  )

  synthetics(
    "an added apply that is a dependent method with named arguments",
    """|package st17
       |trait Codec { type T; def apply(a: T, b: Int): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1)(b = 1, a = 2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  occurrences(
    "an added apply that is a dependent method with named arguments",
    """|package st17
       |trait Codec { type T; def apply(a: T, b: Int): Int }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1)(b = 1, a = 2) }
       |""".stripMargin,
    """|[0:8..0:12): st17 <= st17/
       |[1:6..1:11): Codec <= st17/Codec#
       |[1:19..1:20): T <= st17/Codec#T#
       |[1:26..1:31): apply <= st17/Codec#apply().
       |[1:32..1:33): a <= st17/Codec#apply().(a)
       |[1:35..1:36): T => st17/Codec#T#
       |[1:38..1:39): b <= st17/Codec#apply().(b)
       |[1:41..1:44): Int => scala/Int#
       |[1:47..1:50): Int => scala/Int#
       |[2:7..2:8): O <= st17/O.
       |[2:15..2:17): mk <= st17/O.mk().
       |[2:18..2:19): A <= st17/O.mk().[A]
       |[2:21..2:22): a <= st17/O.mk().(a)
       |[2:24..2:25): A => st17/O.mk().[A]
       |[2:28..2:33): Codec => st17/Codec#
       |[2:41..2:42): T <= local0
       |[2:45..2:46): A => st17/O.mk().[A]
       |[2:61..2:62): m <= st17/O.m().
       |[2:65..2:67): mk => st17/O.mk().
       |[2:71..2:72): b => st17/Codec#apply().(b)
       |[2:78..2:79): a => st17/Codec#apply().(a)
       |""".stripMargin,
  )

  occurrences(
    "named arguments in a qualifier with a dependent method",
    """|package st19
       |trait Codec { type T; def enc(t: T): Int }
       |class C(a: Int) extends Codec { type T = Int; def enc(t: T) = t }
       |object O { def mk[A](a: A, b: Int): Codec { type T = A } = null; def m = mk(b = 1, a = 2).enc(3) + new C(a = 1).enc(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st19 <= st19/
         |[1:6..1:11): Codec <= st19/Codec#
         |[1:19..1:20): T <= st19/Codec#T#
         |[1:26..1:29): enc <= st19/Codec#enc().
         |[1:30..1:31): t <= st19/Codec#enc().(t)
         |[1:33..1:34): T => st19/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:6..2:7): C <= st19/C#
         |[2:7..2:7):  <= st19/C#`<init>`().
         |[2:8..2:9): a <= st19/C#`<init>`().(a)
         |[2:8..2:9): a <= st19/C#a.
         |[2:11..2:14): Int => scala/Int#
         |[2:24..2:29): Codec => st19/Codec#
         |[2:29..2:29):  => java/lang/Object#`<init>`().
         |[2:37..2:38): T <= st19/C#T#
         |[2:41..2:44): Int => scala/Int#
         |[2:50..2:53): enc <= st19/C#enc().
         |[2:54..2:55): t <= st19/C#enc().(t)
         |[2:57..2:58): T => st19/C#T#
         |[2:62..2:63): t => st19/C#enc().(t)
         |[3:7..3:8): O <= st19/O.
         |[3:15..3:17): mk <= st19/O.mk().
         |[3:18..3:19): A <= st19/O.mk().[A]
         |[3:21..3:22): a <= st19/O.mk().(a)
         |[3:24..3:25): A => st19/O.mk().[A]
         |[3:27..3:28): b <= st19/O.mk().(b)
         |[3:30..3:33): Int => scala/Int#
         |[3:36..3:41): Codec => st19/Codec#
         |[3:49..3:50): T <= local0
         |[3:53..3:54): A => st19/O.mk().[A]
         |[3:69..3:70): m <= st19/O.m().
         |[3:73..3:75): mk => st19/O.mk().
         |[3:76..3:77): b => st19/O.mk().(b)
         |[3:83..3:84): a => st19/O.mk().(a)
         |[3:90..3:93): enc => st19/Codec#enc().
         |[3:97..3:98): + => scala/Int#`+`(+4).
         |[3:103..3:104): C => st19/C#
         |[3:104..3:104):  => st19/C#`<init>`().
         |[3:105..3:106): a => st19/C#`<init>`().(a)
         |[3:112..3:115): enc => st19/C#enc().
         |""".stripMargin
    else
      """|[0:8..0:12): st19 <= st19/
         |[1:6..1:11): Codec <= st19/Codec#
         |[1:19..1:20): T <= st19/Codec#T#
         |[1:26..1:29): enc <= st19/Codec#enc().
         |[1:30..1:31): t <= st19/Codec#enc().(t)
         |[1:33..1:34): T => st19/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:6..2:7): C <= st19/C#
         |[2:7..2:7):  <= st19/C#`<init>`().
         |[2:8..2:9): a <= st19/C#`<init>`().(a)
         |[2:8..2:9): a <= st19/C#a.
         |[2:11..2:14): Int => scala/Int#
         |[2:24..2:29): Codec => st19/Codec#
         |[2:29..2:29):  => java/lang/Object#`<init>`().
         |[2:37..2:38): T <= st19/C#T#
         |[2:41..2:44): Int => scala/Int#
         |[2:50..2:53): enc <= st19/C#enc().
         |[2:54..2:55): t <= st19/C#enc().(t)
         |[2:57..2:58): T => st19/C#T#
         |[2:62..2:63): t => st19/C#enc().(t)
         |[3:7..3:8): O <= st19/O.
         |[3:15..3:17): mk <= st19/O.mk().
         |[3:18..3:19): A <= st19/O.mk().[A]
         |[3:21..3:22): a <= st19/O.mk().(a)
         |[3:24..3:25): A => st19/O.mk().[A]
         |[3:27..3:28): b <= st19/O.mk().(b)
         |[3:30..3:33): Int => scala/Int#
         |[3:36..3:41): Codec => st19/Codec#
         |[3:49..3:50): T <= local0
         |[3:53..3:54): A => st19/O.mk().[A]
         |[3:69..3:70): m <= st19/O.m().
         |[3:73..3:75): mk => st19/O.mk().
         |[3:90..3:93): enc => st19/Codec#enc().
         |[3:97..3:98): + => scala/Int#`+`(+4).
         |[3:103..3:104): C => st19/C#
         |[3:104..3:104):  => st19/C#`<init>`().
         |[3:105..3:106): a => st19/C#`<init>`().(a)
         |[3:112..3:115): enc => st19/C#enc().
         |""".stripMargin,
  )

  occurrences(
    "named constructor arguments in a qualifier with a dependent method",
    """|package st25
       |class C(a: Int) { class I; def enc(i: I): Int = 0 }
       |object O { def m = new C(a = 1).enc(null) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st25 <= st25/
         |[1:6..1:7): C <= st25/C#
         |[1:7..1:7):  <= st25/C#`<init>`().
         |[1:8..1:9): a <= st25/C#`<init>`().(a)
         |[1:8..1:9): a <= st25/C#a.
         |[1:11..1:14): Int => scala/Int#
         |[1:24..1:25): I <= st25/C#I#
         |[1:25..1:25):  <= st25/C#I#`<init>`().
         |[1:31..1:34): enc <= st25/C#enc().
         |[1:35..1:36): i <= st25/C#enc().(i)
         |[1:38..1:39): I => st25/C#I#
         |[1:42..1:45): Int => scala/Int#
         |[2:7..2:8): O <= st25/O.
         |[2:15..2:16): m <= st25/O.m().
         |[2:23..2:24): C => st25/C#
         |[2:24..2:24):  => st25/C#`<init>`().
         |[2:25..2:26): a => st25/C#`<init>`().(a)
         |[2:32..2:35): enc => st25/C#enc().
         |""".stripMargin
    else
      """|[0:8..0:12): st25 <= st25/
         |[1:6..1:7): C <= st25/C#
         |[1:7..1:7):  <= st25/C#`<init>`().
         |[1:8..1:9): a <= st25/C#`<init>`().(a)
         |[1:8..1:9): a <= st25/C#a.
         |[1:11..1:14): Int => scala/Int#
         |[1:24..1:25): I <= st25/C#I#
         |[1:25..1:25):  <= st25/C#I#`<init>`().
         |[1:31..1:34): enc <= st25/C#enc().
         |[1:35..1:36): i <= st25/C#enc().(i)
         |[1:38..1:39): I => st25/C#I#
         |[1:42..1:45): Int => scala/Int#
         |[2:7..2:8): O <= st25/O.
         |[2:15..2:16): m <= st25/O.m().
         |[2:23..2:24): C => st25/C#
         |[2:24..2:24):  => st25/C#`<init>`().
         |[2:32..2:35): enc => st25/C#enc().
         |""".stripMargin,
  )

  synthetics(
    "an inferred type argument in a qualifier with a dependent method and a default argument",
    """|package st20
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def mk[A](a: A, b: Int = 0): Codec { type T = A } = null; def m = mk(1).enc(2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:77..2:79): mk => *[Int]
         |  Int => scala/Int#
         |""".stripMargin
    else "",
  )

  synthetics(
    "a def macro call in a qualifier with a dependent method",
    """|package st21
       |trait Codec { type T; def enc(t: T): Int }
       |object O {
       |  def wrap(x: Any): Codec { type T = Int } = null
       |  def m = wrap(example.ExpansionSynthetics.implicitArg()).enc(1) + wrap(example.ExpansionSynthetics.implicitView()).enc(2)
       |}
       |""".stripMargin,
    "",
  )

  synthetics(
    "a def macro whose expansion holds a qualifier with a dependent method",
    """|package st22
       |object O { def m = example.ExpansionSynthetics.stabilized() }
       |""".stripMargin,
    "",
  )

  synthetics(
    "an added update that is a dependent method",
    """|package st23
       |trait Codec { type T; def update(i: Int, t: T): Unit }
       |object O { def mk[A](a: A): Codec { type T = A } = null; def m = mk(1)(0) = 2 }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:65..2:67): mk => *[Int]
         |  Int => scala/Int#
         |[2:65..2:70): mk(1) => *.update
         |  update => st23/Codec#update().
         |""".stripMargin
    else "",
  )

  synthetics(
    "a for over a dependent foreach",
    """|package st24
       |trait Box { type T; def foreach(f: T => Unit): Unit }
       |object O { def mk[A](a: A): Box { type T = A } = null; def m = for (x <- mk(1)) println(x) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[2:73..2:75): mk => *[Int]
         |  Int => scala/Int#
         |[2:73..2:78): mk(1) => *.foreach
         |  foreach => st24/Box#foreach().
         |""".stripMargin
    else "",
  )

  occurrences(
    "named arguments before a default argument in a qualifier with a dependent method",
    """|package st26
       |trait Codec { type T; def enc(t: T): Int }
       |object O { def mk[A](a: A, b: Int)(c: Int = 0): Codec { type T = A } = null; def m = mk(b = 1, a = 2)().enc(3) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st26 <= st26/
         |[1:6..1:11): Codec <= st26/Codec#
         |[1:19..1:20): T <= st26/Codec#T#
         |[1:26..1:29): enc <= st26/Codec#enc().
         |[1:30..1:31): t <= st26/Codec#enc().(t)
         |[1:33..1:34): T => st26/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:7..2:8): O <= st26/O.
         |[2:15..2:17): mk <= st26/O.mk().
         |[2:18..2:19): A <= st26/O.mk().[A]
         |[2:21..2:22): a <= st26/O.mk().(a)
         |[2:24..2:25): A => st26/O.mk().[A]
         |[2:27..2:28): b <= st26/O.mk().(b)
         |[2:30..2:33): Int => scala/Int#
         |[2:35..2:36): c <= st26/O.mk().(c)
         |[2:38..2:41): Int => scala/Int#
         |[2:48..2:53): Codec => st26/Codec#
         |[2:61..2:62): T <= local0
         |[2:65..2:66): A => st26/O.mk().[A]
         |[2:81..2:82): m <= st26/O.m().
         |[2:85..2:87): mk => st26/O.mk().
         |[2:88..2:89): b => st26/O.mk().(b)
         |[2:95..2:96): a => st26/O.mk().(a)
         |[2:104..2:107): enc => st26/Codec#enc().
         |""".stripMargin
    else
      """|[0:8..0:12): st26 <= st26/
         |[1:6..1:11): Codec <= st26/Codec#
         |[1:19..1:20): T <= st26/Codec#T#
         |[1:26..1:29): enc <= st26/Codec#enc().
         |[1:30..1:31): t <= st26/Codec#enc().(t)
         |[1:33..1:34): T => st26/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:7..2:8): O <= st26/O.
         |[2:15..2:17): mk <= st26/O.mk().
         |[2:18..2:19): A <= st26/O.mk().[A]
         |[2:21..2:22): a <= st26/O.mk().(a)
         |[2:24..2:25): A => st26/O.mk().[A]
         |[2:27..2:28): b <= st26/O.mk().(b)
         |[2:30..2:33): Int => scala/Int#
         |[2:35..2:36): c <= st26/O.mk().(c)
         |[2:38..2:41): Int => scala/Int#
         |[2:48..2:53): Codec => st26/Codec#
         |[2:61..2:62): T <= local0
         |[2:65..2:66): A => st26/O.mk().[A]
         |[2:81..2:82): m <= st26/O.m().
         |[2:85..2:87): mk => st26/O.mk().
         |[2:104..2:107): enc => st26/Codec#enc().
         |""".stripMargin,
  )

  occurrences(
    "a view at a named argument",
    """|package st27
       |import scala.language.implicitConversions
       |trait Codec { type T; def enc(t: T): Int }
       |object M { implicit def conv(s: String): Int = 0; def mk[A](a: A, b: Int): Codec { type T = A } = null }
       |import M._
       |class P { def t = mk(b = "x", a = 2).enc(3); def u = mk(b = "x", a = 2) }
       |@example.KeepClass class B { def u = mk(b = "x", a = 2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st27 <= st27/
         |[1:7..1:12): scala => scala/
         |[1:13..1:21): language => scala/language.
         |[1:22..1:41): implicitConversions => scala/language.implicitConversions.
         |[2:6..2:11): Codec <= st27/Codec#
         |[2:19..2:20): T <= st27/Codec#T#
         |[2:26..2:29): enc <= st27/Codec#enc().
         |[2:30..2:31): t <= st27/Codec#enc().(t)
         |[2:33..2:34): T => st27/Codec#T#
         |[2:37..2:40): Int => scala/Int#
         |[3:7..3:8): M <= st27/M.
         |[3:24..3:28): conv <= st27/M.conv().
         |[3:29..3:30): s <= st27/M.conv().(s)
         |[3:32..3:38): String => scala/Predef.String#
         |[3:41..3:44): Int => scala/Int#
         |[3:54..3:56): mk <= st27/M.mk().
         |[3:57..3:58): A <= st27/M.mk().[A]
         |[3:60..3:61): a <= st27/M.mk().(a)
         |[3:63..3:64): A => st27/M.mk().[A]
         |[3:66..3:67): b <= st27/M.mk().(b)
         |[3:69..3:72): Int => scala/Int#
         |[3:75..3:80): Codec => st27/Codec#
         |[3:88..3:89): T <= local0
         |[3:92..3:93): A => st27/M.mk().[A]
         |[4:7..4:8): M => st27/M.
         |[5:6..5:7): P <= st27/P#
         |[5:8..5:8):  <= st27/P#`<init>`().
         |[5:14..5:15): t <= st27/P#t().
         |[5:18..5:20): mk => st27/M.mk().
         |[5:21..5:22): b => st27/M.mk().(b)
         |[5:30..5:31): a => st27/M.mk().(a)
         |[5:37..5:40): enc => st27/Codec#enc().
         |[5:49..5:50): u <= st27/P#u().
         |[5:53..5:55): mk => st27/M.mk().
         |[5:56..5:57): b => st27/M.mk().(b)
         |[5:65..5:66): a => st27/M.mk().(a)
         |[6:1..6:8): example => example/
         |[6:9..6:18): KeepClass => example/KeepClass#
         |[6:25..6:26): B <= st27/B#
         |[6:27..6:27):  <= st27/B#`<init>`().
         |[6:33..6:34): u <= st27/B#u().
         |[6:37..6:39): mk => st27/M.mk().
         |""".stripMargin
    else
      """|[0:8..0:12): st27 <= st27/
         |[1:7..1:12): scala => scala/
         |[1:13..1:21): language => scala/language.
         |[1:22..1:41): implicitConversions => scala/language.implicitConversions.
         |[2:6..2:11): Codec <= st27/Codec#
         |[2:19..2:20): T <= st27/Codec#T#
         |[2:26..2:29): enc <= st27/Codec#enc().
         |[2:30..2:31): t <= st27/Codec#enc().(t)
         |[2:33..2:34): T => st27/Codec#T#
         |[2:37..2:40): Int => scala/Int#
         |[3:7..3:8): M <= st27/M.
         |[3:24..3:28): conv <= st27/M.conv().
         |[3:29..3:30): s <= st27/M.conv().(s)
         |[3:32..3:38): String => scala/Predef.String#
         |[3:41..3:44): Int => scala/Int#
         |[3:54..3:56): mk <= st27/M.mk().
         |[3:57..3:58): A <= st27/M.mk().[A]
         |[3:60..3:61): a <= st27/M.mk().(a)
         |[3:63..3:64): A => st27/M.mk().[A]
         |[3:66..3:67): b <= st27/M.mk().(b)
         |[3:69..3:72): Int => scala/Int#
         |[3:75..3:80): Codec => st27/Codec#
         |[3:88..3:89): T <= local0
         |[3:92..3:93): A => st27/M.mk().[A]
         |[4:7..4:8): M => st27/M.
         |[5:6..5:7): P <= st27/P#
         |[5:8..5:8):  <= st27/P#`<init>`().
         |[5:14..5:15): t <= st27/P#t().
         |[5:18..5:20): mk => st27/M.mk().
         |[5:37..5:40): enc => st27/Codec#enc().
         |[5:49..5:50): u <= st27/P#u().
         |[5:53..5:55): mk => st27/M.mk().
         |[5:56..5:57): b => st27/M.mk().(b)
         |[5:65..5:66): a => st27/M.mk().(a)
         |[6:1..6:8): example => example/
         |[6:9..6:18): KeepClass => example/KeepClass#
         |[6:25..6:26): B <= st27/B#
         |[6:27..6:27):  <= st27/B#`<init>`().
         |[6:33..6:34): u <= st27/B#u().
         |[6:37..6:39): mk => st27/M.mk().
         |""".stripMargin,
  )

  occurrences(
    "an implicit argument list after named arguments",
    """|package st28
       |trait Codec { type T; def enc(t: T): Int }
       |object M { def mk[A](a: A, b: Int)(implicit o: Ordering[A]): Codec { type T = A } = null }
       |import M._
       |class P { def t = mk(b = 1, a = 2).enc(3); def u = mk(b = 1, a = 2) }
       |@example.KeepClass class B { def u = mk(b = 1, a = 2) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st28 <= st28/
         |[1:6..1:11): Codec <= st28/Codec#
         |[1:19..1:20): T <= st28/Codec#T#
         |[1:26..1:29): enc <= st28/Codec#enc().
         |[1:30..1:31): t <= st28/Codec#enc().(t)
         |[1:33..1:34): T => st28/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:7..2:8): M <= st28/M.
         |[2:15..2:17): mk <= st28/M.mk().
         |[2:18..2:19): A <= st28/M.mk().[A]
         |[2:21..2:22): a <= st28/M.mk().(a)
         |[2:24..2:25): A => st28/M.mk().[A]
         |[2:27..2:28): b <= st28/M.mk().(b)
         |[2:30..2:33): Int => scala/Int#
         |[2:44..2:45): o <= st28/M.mk().(o)
         |[2:47..2:55): Ordering => scala/package.Ordering#
         |[2:56..2:57): A => st28/M.mk().[A]
         |[2:61..2:66): Codec => st28/Codec#
         |[2:74..2:75): T <= local0
         |[2:78..2:79): A => st28/M.mk().[A]
         |[3:7..3:8): M => st28/M.
         |[4:6..4:7): P <= st28/P#
         |[4:8..4:8):  <= st28/P#`<init>`().
         |[4:14..4:15): t <= st28/P#t().
         |[4:18..4:20): mk => st28/M.mk().
         |[4:21..4:22): b => st28/M.mk().(b)
         |[4:28..4:29): a => st28/M.mk().(a)
         |[4:35..4:38): enc => st28/Codec#enc().
         |[4:47..4:48): u <= st28/P#u().
         |[4:51..4:53): mk => st28/M.mk().
         |[4:54..4:55): b => st28/M.mk().(b)
         |[4:61..4:62): a => st28/M.mk().(a)
         |[5:1..5:8): example => example/
         |[5:9..5:18): KeepClass => example/KeepClass#
         |[5:25..5:26): B <= st28/B#
         |[5:27..5:27):  <= st28/B#`<init>`().
         |[5:33..5:34): u <= st28/B#u().
         |[5:37..5:39): mk => st28/M.mk().
         |""".stripMargin
    else
      """|[0:8..0:12): st28 <= st28/
         |[1:6..1:11): Codec <= st28/Codec#
         |[1:19..1:20): T <= st28/Codec#T#
         |[1:26..1:29): enc <= st28/Codec#enc().
         |[1:30..1:31): t <= st28/Codec#enc().(t)
         |[1:33..1:34): T => st28/Codec#T#
         |[1:37..1:40): Int => scala/Int#
         |[2:7..2:8): M <= st28/M.
         |[2:15..2:17): mk <= st28/M.mk().
         |[2:18..2:19): A <= st28/M.mk().[A]
         |[2:21..2:22): a <= st28/M.mk().(a)
         |[2:24..2:25): A => st28/M.mk().[A]
         |[2:27..2:28): b <= st28/M.mk().(b)
         |[2:30..2:33): Int => scala/Int#
         |[2:44..2:45): o <= st28/M.mk().(o)
         |[2:47..2:55): Ordering => scala/package.Ordering#
         |[2:56..2:57): A => st28/M.mk().[A]
         |[2:61..2:66): Codec => st28/Codec#
         |[2:74..2:75): T <= local0
         |[2:78..2:79): A => st28/M.mk().[A]
         |[3:7..3:8): M => st28/M.
         |[4:6..4:7): P <= st28/P#
         |[4:8..4:8):  <= st28/P#`<init>`().
         |[4:14..4:15): t <= st28/P#t().
         |[4:18..4:20): mk => st28/M.mk().
         |[4:35..4:38): enc => st28/Codec#enc().
         |[4:47..4:48): u <= st28/P#u().
         |[4:51..4:53): mk => st28/M.mk().
         |[4:54..4:55): b => st28/M.mk().(b)
         |[4:61..4:62): a => st28/M.mk().(a)
         |[5:1..5:8): example => example/
         |[5:9..5:18): KeepClass => example/KeepClass#
         |[5:25..5:26): B <= st28/B#
         |[5:27..5:27):  <= st28/B#`<init>`().
         |[5:33..5:34): u <= st28/B#u().
         |[5:37..5:39): mk => st28/M.mk().
         |""".stripMargin,
  )

  occurrences(
    "a case class's copy with a named argument",
    """|package st29
       |case class K(a: Int, b: Int) { class I; def enc(i: I): Int = 0 }
       |class P { def t(k: K) = k.copy(b = 1).enc(null); def u(k: K) = k.copy(b = 1) }
       |@example.KeepClass class B { def u(k: K) = k.copy(b = 1) }
       |""".stripMargin,
    if (ScalaVersion.is212)
      """|[0:8..0:12): st29 <= st29/
         |[1:11..1:12): K <= st29/K#
         |[1:12..1:12):  <= st29/K#`<init>`().
         |[1:13..1:14): a <= st29/K#`<init>`().(a)
         |[1:13..1:14): a <= st29/K#a.
         |[1:16..1:19): Int => scala/Int#
         |[1:21..1:22): b <= st29/K#`<init>`().(b)
         |[1:21..1:22): b <= st29/K#b.
         |[1:24..1:27): Int => scala/Int#
         |[1:37..1:38): I <= st29/K#I#
         |[1:38..1:38):  <= st29/K#I#`<init>`().
         |[1:44..1:47): enc <= st29/K#enc().
         |[1:48..1:49): i <= st29/K#enc().(i)
         |[1:51..1:52): I => st29/K#I#
         |[1:55..1:58): Int => scala/Int#
         |[2:6..2:7): P <= st29/P#
         |[2:8..2:8):  <= st29/P#`<init>`().
         |[2:14..2:15): t <= st29/P#t().
         |[2:16..2:17): k <= st29/P#t().(k)
         |[2:19..2:20): K => st29/K#
         |[2:24..2:25): k => st29/P#t().(k)
         |[2:26..2:30): copy => st29/K#copy().
         |[2:31..2:32): b => st29/K#copy().(b)
         |[2:38..2:41): enc => st29/K#enc().
         |[2:53..2:54): u <= st29/P#u().
         |[2:55..2:56): k <= st29/P#u().(k)
         |[2:58..2:59): K => st29/K#
         |[2:63..2:64): k => st29/P#u().(k)
         |[2:65..2:69): copy => st29/K#copy().
         |[2:70..2:71): b => st29/K#copy().(b)
         |[3:1..3:8): example => example/
         |[3:9..3:18): KeepClass => example/KeepClass#
         |[3:25..3:26): B <= st29/B#
         |[3:27..3:27):  <= st29/B#`<init>`().
         |[3:33..3:34): u <= st29/B#u().
         |[3:35..3:36): k <= st29/B#u().(k)
         |[3:38..3:39): K => st29/K#
         |[3:43..3:44): k => st29/B#u().(k)
         |[3:45..3:49): copy => st29/K#copy().
         |""".stripMargin
    else
      """|[0:8..0:12): st29 <= st29/
         |[1:11..1:12): K <= st29/K#
         |[1:12..1:12):  <= st29/K#`<init>`().
         |[1:13..1:14): a <= st29/K#`<init>`().(a)
         |[1:13..1:14): a <= st29/K#a.
         |[1:16..1:19): Int => scala/Int#
         |[1:21..1:22): b <= st29/K#`<init>`().(b)
         |[1:21..1:22): b <= st29/K#b.
         |[1:24..1:27): Int => scala/Int#
         |[1:37..1:38): I <= st29/K#I#
         |[1:38..1:38):  <= st29/K#I#`<init>`().
         |[1:44..1:47): enc <= st29/K#enc().
         |[1:48..1:49): i <= st29/K#enc().(i)
         |[1:51..1:52): I => st29/K#I#
         |[1:55..1:58): Int => scala/Int#
         |[2:6..2:7): P <= st29/P#
         |[2:8..2:8):  <= st29/P#`<init>`().
         |[2:14..2:15): t <= st29/P#t().
         |[2:16..2:17): k <= st29/P#t().(k)
         |[2:19..2:20): K => st29/K#
         |[2:24..2:25): k => st29/P#t().(k)
         |[2:26..2:30): copy => st29/K#copy().
         |[2:38..2:41): enc => st29/K#enc().
         |[2:53..2:54): u <= st29/P#u().
         |[2:55..2:56): k <= st29/P#u().(k)
         |[2:58..2:59): K => st29/K#
         |[2:63..2:64): k => st29/P#u().(k)
         |[2:65..2:69): copy => st29/K#copy().
         |[2:70..2:71): b => st29/K#copy().(b)
         |[3:1..3:8): example => example/
         |[3:9..3:18): KeepClass => example/KeepClass#
         |[3:25..3:26): B <= st29/B#
         |[3:27..3:27):  <= st29/B#`<init>`().
         |[3:33..3:34): u <= st29/B#u().
         |[3:35..3:36): k <= st29/B#u().(k)
         |[3:38..3:39): K => st29/K#
         |[3:43..3:44): k => st29/B#u().(k)
         |[3:45..3:49): copy => st29/K#copy().
         |""".stripMargin,
  )

  occurrences(
    "names in qualifiers with a dependent method",
    """|package st9
       |trait IntCodec { type T >: Int; def enc(t: T): Int }
       |object O { def mk[A](a: A): IntCodec = null; def m(implicit c: IntCodec) = implicitly[IntCodec].enc(1) + mk(1).enc(2) + codec.enc(3); def codec(implicit c: IntCodec): IntCodec = c }
       |""".stripMargin,
    """|[0:8..0:11): st9 <= st9/
       |[1:6..1:14): IntCodec <= st9/IntCodec#
       |[1:22..1:23): T <= st9/IntCodec#T#
       |[1:27..1:30): Int => scala/Int#
       |[1:36..1:39): enc <= st9/IntCodec#enc().
       |[1:40..1:41): t <= st9/IntCodec#enc().(t)
       |[1:43..1:44): T => st9/IntCodec#T#
       |[1:47..1:50): Int => scala/Int#
       |[2:7..2:8): O <= st9/O.
       |[2:15..2:17): mk <= st9/O.mk().
       |[2:18..2:19): A <= st9/O.mk().[A]
       |[2:21..2:22): a <= st9/O.mk().(a)
       |[2:24..2:25): A => st9/O.mk().[A]
       |[2:28..2:36): IntCodec => st9/IntCodec#
       |[2:49..2:50): m <= st9/O.m().
       |[2:60..2:61): c <= st9/O.m().(c)
       |[2:63..2:71): IntCodec => st9/IntCodec#
       |[2:75..2:85): implicitly => scala/Predef.implicitly().
       |[2:86..2:94): IntCodec => st9/IntCodec#
       |[2:96..2:99): enc => st9/IntCodec#enc().
       |[2:103..2:104): + => scala/Int#`+`(+4).
       |[2:105..2:107): mk => st9/O.mk().
       |[2:111..2:114): enc => st9/IntCodec#enc().
       |[2:118..2:119): + => scala/Int#`+`(+4).
       |[2:120..2:125): codec => st9/O.codec().
       |[2:126..2:129): enc => st9/IntCodec#enc().
       |[2:138..2:143): codec <= st9/O.codec().
       |[2:153..2:154): c <= st9/O.codec().(c)
       |[2:156..2:164): IntCodec => st9/IntCodec#
       |[2:167..2:175): IntCodec => st9/IntCodec#
       |[2:178..2:179): c => st9/O.codec().(c)
       |""".stripMargin,
  )

}
