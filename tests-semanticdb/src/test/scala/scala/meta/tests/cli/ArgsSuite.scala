package scala.meta.tests.cli

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.cli.Reporter
import scala.meta.internal.cli.Args
import scala.meta.{metacp, metap}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

class ArgsSuite extends munit.FunSuite {

  /** The `par` and the classpath arguments that metacp parses, and its stderr. */
  private def metacpPar(args: String*): (Option[(Boolean, List[String])], String) = {
    val (settings, _, stderr) = CliTestUtils
      .withReporter(reporter => metacp.Settings.parse(args.toList, reporter))
    (settings.map(settings => (settings.par, settings.classpathArgs)), stderr)
  }

  /** The classpath arguments, `verbose` and `par` that metacp parses, and its stderr. */
  private def metacpParse(args: String*): (Option[(List[String], Boolean, Boolean)], String) = {
    val (settings, _, stderr) = CliTestUtils
      .withReporter(reporter => metacp.Settings.parse(args.toList, reporter))
    (settings.map(settings => (settings.classpathArgs, settings.verbose, settings.par)), stderr)
  }

  test("an argument and an @file of arguments") {
    val file = Files.createTempFile("args", ".txt")
    try {
      Files.write(file, List(" -a ", "", "b").mkString(EOL).getBytes(UTF_8))
      assertEquals(Args.expand(Array("x", s"@$file")), List("x", "-a", "b"))
    } finally Files.delete(file)
  }

  test("metap: -- before a path") {
    val parse = new Thread(() => metap.Settings.parse(List("--", "a.semanticdb"), Reporter()))
    parse.setDaemon(true)
    parse.start()
    parse.join(1000)
    assert(!parse.isAlive)
    val paths = metap.Settings.parse(List("--", "a.semanticdb"), Reporter())
      .map(_.paths.map(_.toString))
    assertEquals(paths, Some(List("a.semanticdb")))
  }

  test("metap: -- before two paths that start with -") {
    val args = List("--", "-a.semanticdb", "-b.semanticdb")
    val parse = new Thread(() => metap.Settings.parse(args, Reporter()))
    parse.setDaemon(true)
    parse.start()
    parse.join(1000)
    assert(!parse.isAlive)
    val paths = metap.Settings.parse(args, Reporter()).map(_.paths.map(_.toString))
    assertEquals(paths, Some(List("-a.semanticdb", "-b.semanticdb")))
  }

  test("metacp: --out then --verbose")(
    assertEquals(metacpParse("--out", "d", "--verbose"), (Some((Nil, true, false)), "")),
  )

  test("metacp: --par then -1")(
    assertEquals(metacpParse("--par", "-1"), (None, s"unsupported flag -1$EOL")),
  )

  test("metacp: -- then a flag")(
    assertEquals(metacpParse("--", "--odd"), (Some((List("--odd"), false, false)), "")),
  )

  test("metacp: --par then 2 and a directory")(
    assertEquals(metacpParse("--par", "2", "dir"), (None, s"unsupported argument dir$EOL")),
  )

  test("metacp: --out alone")(
    assertEquals(metacpParse("--out"), (None, s"unsupported flag --out$EOL")),
  )

  test("metacp: --cache-dir alone") {
    val parsed = metacpParse("--cache-dir")
    assertEquals(parsed, (None, s"--cache-dir is deprecated, use --out instead$EOL"))
  }

  test("metacp: --cache-dir then a directory")(assertEquals(
    metacpParse("--cache-dir", "x"),
    (None, s"--cache-dir is deprecated, use --out instead$EOL"),
  ))

  test("metacp: a directory")(assertEquals(metacpParse("a"), (Some((List("a"), false, false)), "")))
  test("metacp: an unknown flag")(assertEquals(metacpParse("-x"), (None, s"unsupported flag -x$EOL")))
  test("metacp: no arguments")(assertEquals(metacpParse(), (Some((Nil, false, false)), "")))
  test("metacp: -- alone")(assertEquals(metacpParse("--"), (Some((Nil, false, false)), "")))

  test("metacp: -- then two directories")(
    assertEquals(metacpParse("--", "a", "b"), (None, s"unsupported argument b$EOL")),
  )

  test("metacp: two directories")(
    assertEquals(metacpParse("a", "b"), (None, s"unsupported argument b$EOL")),
  )

  test("metacp: --par then -- and 2")(
    assertEquals(metacpParse("--par", "--", "2"), (Some((List("2"), false, true)), "")),
  )

  test("metacp: -- twice then a directory")(
    assertEquals(metacpParse("--", "--", "a"), (Some((List("a"), false, false)), "")),
  )

  test("metacp: --par 2 as the last argument")(
    assertEquals(metacpPar("--par", "2"), (Some((true, List("2"))), "")),
  )

  test("metacp: --par before a directory")(
    assertEquals(metacpPar("--par", "dir"), (Some((true, List("dir"))), "")),
  )

  test("metacp: --par 0 as the last argument")(
    assertEquals(metacpPar("--par", "0"), (Some((true, List("0"))), "")),
  )

}
