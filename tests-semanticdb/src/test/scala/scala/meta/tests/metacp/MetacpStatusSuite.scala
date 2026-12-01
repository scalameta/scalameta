package scala.meta.tests.metacp

import scala.meta.cli.*
import scala.meta.internal.cli.devnull
import scala.meta.internal.io.{InputStreamIO, PathIO}
import scala.meta.io.*
import scala.meta.metacp.{Result, Settings}
import scala.meta.tests.*
import scala.meta.tests.cli.CliTestUtils

import java.io.File.pathSeparator
import java.io.{ByteArrayOutputStream, IOException, PrintStream}
import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.*
import java.util.Locale
import java.util.concurrent.{ConcurrentHashMap, CountDownLatch, TimeUnit}
import java.util.jar.*
import java.util.zip.{ZipException, ZipFile}

import scala.concurrent.Await
import scala.concurrent.duration.Duration
import scala.util.Properties

import munit.{FunSuite, Location}

class MetacpStatusSuite extends FunSuite {

  // inside the checkout, so that a relative path to it exists on Windows too
  private val tmp = Files
    .createTempDirectory(Files.createDirectories(Paths.get(BuildInfo.targetDirectory)), "metacp_")

  private val note = "NOTE. To fix 'missing symbol' errors please provide a complete " +
    "--classpath or --dependency-classpath. The provided classpath or classpaths should " +
    "include the Scala library as well as JDK jars such as rt.jar."

  private def relative(path: Path): String = PathIO.workingDirectory.toNIO.relativize(path).toString

  private def dir(name: String, files: (String, Array[Byte])*): Path = {
    val dir = Files.createDirectories(tmp.resolve(name))
    files.foreach { case (file, bytes) => Files.write(dir.resolve(file), bytes) }
    dir
  }

  private def jar(name: String, files: (String, Array[Byte])*): Path = {
    val jar = tmp.resolve(name)
    val os = new JarOutputStream(Files.newOutputStream(jar))
    try files.foreach { case (file, bytes) =>
        os.putNextEntry(new JarEntry(file))
        os.write(bytes)
      }
    finally os.close()
    jar
  }

  protected def par: Boolean = false
  private def usesPool(inputs: Int) = par &&
    math.min(Runtime.getRuntime.availableProcessors, inputs) >= 2

  private def parse(out: Path, classpath: String, flags: String*): Settings = Settings.parse(
    List("--out", out.toString) ++ flags ++ (if (par) List("--par") else Nil) :+ classpath,
    Reporter(),
  ).get

  private def metacp(implicit settings: Settings): (String, String) = {
    val (_, stdout, stderr) = CliTestUtils.withReporter(reporter => Metacp.process(reporter))
    (stdout, stderr)
  }

  private def stdout(charset: String)(implicit settings: Settings): String = {
    val bytes = new ByteArrayOutputStream
    Metacp.process(Reporter().withOut(new PrintStream(bytes, true, charset)).withSilentErr())
    new String(bytes.toByteArray, charset)
  }

  // an output path uses the separator of the platform
  private def status(entries: (String, String)*): String =
    rawStatus("", entries.map { case (in, out) => in -> s"${Paths.get(out)}" }*)
      .replace("\\", "\\\\")

  private def rawStatus(synthetics: String, entries: (String, String)*): String = entries
    .map { case (in, out) => s"""    "$in": "$out"""" }.mkString(
      "{\n  \"status\": {\n",
      ",\n",
      s"""\n  },\n  "scalaLibrarySynthetics": "$synthetics"\n}\n""",
    )

  private def unix(): Unit = assume(!Properties.isWin, "Windows rejects this file name")

  private def run(implicit settings: Settings): (Result, String, String) = CliTestUtils
    .withReporter(reporter => Metacp.process(reporter))

  private def classfile(name: String): (String, Array[Byte]) = s"com/javacp/$name.class" ->
    Files.readAllBytes(Paths.get(BuildInfo.databaseClasspath).resolve(s"com/javacp/$name.class"))

  private val aclass = Files.readAllBytes(Paths.get(BuildInfo.databaseClasspath).resolve("A.class"))

  private def manifest(classPath: String): (String, Array[Byte]) = {
    val manifest = new Manifest
    manifest.getMainAttributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.put(Attributes.Name.CLASS_PATH, classPath)
    val bytes = new ByteArrayOutputStream
    manifest.write(bytes)
    JarFile.MANIFEST_NAME -> bytes.toByteArray
  }

  private def manifestJars(name: String): Path = {
    val dir = this.dir(name)
    List("manifest.jar", "part0.jar", "part1.jar")
      .foreach(file => Files.copy(Utils.getResourceOpt(file).get, dir.resolve(file)))
    dir
  }

  /** The `Class-Path` of new empty jars in `name`, longer than the 512 bytes of a manifest line. */
  private def longClasspath(name: String): String = {
    dir(name)
    val links = Iterator.from(0).map(i => s"link-$i.jar")
      .scanLeft("")((classPath, jar) => if (classPath.isEmpty) jar else s"$classPath $jar")
      .find(_.length > 512).get
    links.split(' ').foreach(link => jar(s"$name/$link"))
    links
  }

  private def entries(jar: Path): List[String] = {
    val zip = new ZipFile(jar.toFile)
    val names = List.newBuilder[String]
    try {
      val it = zip.entries()
      while (it.hasMoreElements) names += it.nextElement().getName
    } finally zip.close()
    names.result().sorted
  }

  /** The `Class-Path` of the manifest that `JarInputStream` finds, or the message of its error. */
  private def classPath(jar: Path): Either[String, Option[String]] = {
    val in = Files.newInputStream(jar)
    try {
      val manifest = Option(new JarInputStream(in).getManifest)
      Right(manifest.flatMap(manifest => Option(manifest.getMainAttributes.getValue("Class-Path"))))
    } catch {
      // JDK 17 and later append the line number
      case e: IOException => Left(e.getMessage.replaceFirst(" \\(line \\d+\\)$", ""))
    } finally in.close()
  }

  private def errors(stderr: String): List[String] = stderr.linesIterator
    .filter(_.startsWith("error: ")).toList

  private def stderr(charset: String)(implicit settings: Settings): String = {
    val bytes = new ByteArrayOutputStream
    Metacp.process(Reporter().withSilentOut().withErr(new PrintStream(bytes, true, charset)))
    new String(bytes.toByteArray, charset)
  }

  /** The exception that a run throws, and its stderr. */
  private def failing(implicit settings: Settings): (Throwable, String) = {
    val bytes = new ByteArrayOutputStream
    val reporter = Reporter().withSilentOut().withErr(new PrintStream(bytes, true, "UTF-8"))
    val thrown = intercept[Exception](Metacp.process(reporter))
    (thrown, new String(bytes.toByteArray, UTF_8))
  }

  /** The class of the exception that fails `processAsync`. */
  private def failingAsync(implicit settings: Settings): Option[String] = {
    val future = Metacp.processAsync(Reporter().withSilentOut().withSilentErr())
    Await.ready(future, Duration(1, "min")).value.flatMap(_.failed.toOption).map(_.getClass.getName)
  }

  private def metacpThreads(): List[String] = {
    val threads = Thread.getAllStackTraces.keySet.toArray(new Array[Thread](0))
      .filter(_.getName.startsWith("metacp-"))
    // a pool thread may end after the run returned
    threads.foreach(_.join(10000))
    threads.filter(_.isAlive).map(_.getName).toList
  }

  /**
   * The sorted names of the pool threads that write to stderr in a run.
   *
   * @param pool
   *   how many pool threads must write, 0 for no pool
   */
  private def stderrThreads(pool: Int)(implicit settings: Settings): List[String] = {
    val names = ConcurrentHashMap.newKeySet[String]()
    val writers = new CountDownLatch(pool)
    val err = new PrintStream(devnull) {
      override def println(line: String): Unit = {
        if (names.add(Thread.currentThread.getName)) writers.countDown()
        // otherwise, one thread may convert every input
        writers.await(5, TimeUnit.SECONDS)
      }
    }
    Metacp.process(Reporter().withSilentOut().withErr(err))
    names.toArray(new Array[String](0)).filter(_.startsWith("metacp-")).sorted.toList
  }

  /** `stderrThreads` of three directories with a broken classfile after `--par limit`. */
  private def threads(name: String, limit: String, pool: Int): Option[List[String]] = {
    val bad = "Bad.class" -> Array[Byte](1, 2, 3)
    val classpath = (0 until 3).map(i => dir(s"$name-$i", bad)).mkString(pathSeparator)
    val out = tmp.resolve(s"out-$name")
    Settings.parse(List("--out", out.toString, "--par", limit, classpath), Reporter().withSilentErr())
      .map(stderrThreads(pool)(_))
  }

  private def verbose(stderr: String): List[String] = stderr.linesIterator
    .map(_.replaceFirst("^Job finished in .*", "Job finished in")).toList

  /**
   * The lines of `stderr` without stack frames, since frames differ between threads. An exception
   * line has only the class, since the JIT may throw a preallocated exception without a message.
   */
  private def withoutFrames(stderr: String): List[String] = stderr.linesIterator
    .filterNot(_.startsWith("\t")).map(_.replaceFirst("^((?:[\\w$]+\\.)+[\\w$]+): .*", "$1")).toList

  /**
   * Under --par, `lines` sorted, and each missing-symbol line of a `shared` symbol without its
   * classpath entry. That entry is whichever one misses the symbol first.
   */
  private def unordered(lines: List[String], shared: String*): List[String] =
    if (par) lines.map(line =>
      shared.map(symbol => s"missing symbol: $symbol").find(prefix => line.startsWith(s"$prefix in "))
        .getOrElse(line),
    ).sorted
    else lines

  private def assertStderr(obtained: String, expected: String, shared: String*)(implicit
      loc: Location,
  ): Unit =
    if (par) assertEquals(
      unordered(obtained.linesIterator.toList, shared*),
      unordered(expected.linesIterator.toList, shared*),
    )
    else assertNoDiff(obtained, expected)

  private val badThrown = "java.lang.ArrayIndexOutOfBoundsException"

  test("#1791: relative directory") {
    val in = relative(dir("reldir"))
    val out = tmp.resolve("out-reldir")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/reldir"))
    assertNoDiff(stderr, "")
  }

  test("#1791: relative jar") {
    val in = relative(jar("reljar.jar"))
    val out = tmp.resolve("out-reljar")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/reljar.jar"))
    assertNoDiff(stderr, "")
  }

  test("#1791: relative jar with a classfile") {
    val coin = Files
      .readAllBytes(Paths.get(BuildInfo.databaseClasspath).resolve("com/javacp/Coin.class"))
    val in = relative(jar("classjar.jar", "com/javacp/Coin.class" -> coin))
    val out = tmp.resolve("out-classjar")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/classjar.jar"))
    assertNoDiff(stderr, "")
  }

  test("#1791: absolute directory") {
    val in = dir("absdir").toString
    val out = tmp.resolve("out-absdir")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/absdir"))
    assertNoDiff(stderr, "")
  }

  test("#1791: relative classpath of two entries") {
    val a = relative(dir("cp-a"))
    val b = relative(jar("cp-b.jar"))
    val out = tmp.resolve("out-cp")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> s"$out/cp-a", b -> s"$out/cp-b.jar"))
    assertNoDiff(stderr, "")
  }

  test("#1791: relative entry passed twice") {
    val in = relative(dir("twice"))
    val out = tmp.resolve("out-twice")
    val (result, stdout, stderr) = run(parse(out, s"$in$pathSeparator$in"))
    assertNoDiff(stdout, status(in -> s"$out/twice", in -> s"$out/twice"))
    assertNoDiff(stderr, "")
    assertEquals(result.classpath, Some(Classpath(out.resolve("twice"))))
    assertEquals(Files.exists(out.resolve("twice-1")), false)
  }

  test("relative jar passed twice") {
    val in = relative(jar("twice.jar"))
    val out = tmp.resolve("out-twice-jar")
    val (result, stdout, stderr) = run(parse(out, s"$in$pathSeparator$in"))
    assertNoDiff(stdout, status(in -> s"$out/twice.jar", in -> s"$out/twice.jar"))
    assertNoDiff(stderr, "")
    assertEquals(result.classpath, Some(Classpath(out.resolve("twice.jar"))))
    assertEquals(Files.exists(out.resolve("twice-1.jar")), false)
  }

  test("#1791: relative and absolute spelling of one entry") {
    val abs = dir("spelling")
    val in = relative(abs)
    val out = tmp.resolve("out-spelling")
    val (result, stdout, stderr) = run(parse(out, s"$in$pathSeparator$abs"))
    assertNoDiff(stdout, status(in -> s"$out/spelling", s"$abs" -> s"$out/spelling"))
    assertNoDiff(stderr, "")
    assertEquals(result.classpath, Some(Classpath(out.resolve("spelling"))))
  }

  test("#1791: relative directory with a missing symbol") {
    val aclass = Files.readAllBytes(Paths.get(BuildInfo.databaseClasspath).resolve("A.class"))
    val in = relative(dir("missing", "A.class" -> aclass))
    val out = tmp.resolve("out-missing")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $in
          |$note
          |""".stripMargin,
    )
  }

  test("#1791: relative directory with a broken classfile") {
    val in = relative(dir("broken", "Bad.class" -> Array[Byte](1, 2, 3)))
    val out = tmp.resolve("out-broken")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> ""))
    val bad = AbsolutePath(in).resolve("Bad.class")
    assertNoDiff(stderr.linesIterator.next(), s"error: can't convert $bad in $in")
  }

  test("#1791: relative jar with a manifest classpath") {
    val manifestDir = dir("manifest")
    List("manifest.jar", "part0.jar", "part1.jar")
      .foreach(name => Files.copy(Utils.getResourceOpt(name).get, manifestDir.resolve(name)))
    val in = relative(manifestDir.resolve("manifest.jar"))
    val out = tmp.resolve("out-manifest")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $in
          |$note
          |""".stripMargin,
    )
    val jar = out.resolve("manifest.jar")
    assertEquals(entries(jar), List("META-INF/", "META-INF/MANIFEST.MF", "META-INF/semanticdb/"))
    assertEquals(classPath(jar), Right(Some("part0.jar part1.jar")))
    val zip = new ZipFile(jar.toFile)
    val bytes =
      try InputStreamIO.readBytes(zip.getInputStream(zip.getEntry(JarFile.MANIFEST_NAME)))
      finally zip.close()
    assertEquals(
      new String(bytes, UTF_8),
      "Manifest-Version: 1.0\r\nClass-Path: part0.jar part1.jar\r\n\r\n",
    )
  }

  test("#1791: relative classpath replaced with withClasspath") {
    val parsed = relative(dir("parsed"))
    val in = relative(dir("replaced"))
    val out = tmp.resolve("out-replaced")
    val (stdout, stderr) = metacp(parse(out, parsed).withClasspath(Classpath(in)))
    assertNoDiff(stdout, status(s"${AbsolutePath(in)}" -> s"$out/replaced"))
    assertNoDiff(stderr, "")
  }

  test("directory with a single quote and a space in its name") {
    val in = dir("it's here").toString
    val out = tmp.resolve("out-plain")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/it's here"))
    assertNoDiff(stderr, "")
  }

  test("directory with a backslash in its name") {
    assume(!Properties.isWin, "Windows reads a backslash as a separator")
    val in = dir("back\\slash").toString
    val out = tmp.resolve("out-backslash")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, rawStatus("", s"$tmp/back\\\\slash" -> s"$out/back\\\\slash"))
    assertNoDiff(stderr, "")
  }

  test("directory with a double quote in its name") {
    unix()
    val in = dir("double\"quote").toString
    val out = tmp.resolve("out-quote")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, rawStatus("", s"""$tmp/double\\"quote""" -> s"""$out/double\\"quote"""))
    assertNoDiff(stderr, "")
  }

  test("directory with a tab in its name") {
    unix()
    val in = dir("tab\tchar").toString
    val out = tmp.resolve("out-tab")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, rawStatus("", s"$tmp/tab\\tchar" -> s"$out/tab\\tchar"))
    assertNoDiff(stderr, "")
  }

  test("directory with a unit separator in its name") {
    unix()
    val in = dir("unit\u001fsep").toString
    val out = tmp.resolve("out-unitsep")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, rawStatus("", s"$tmp/unit\\u001fsep" -> s"$out/unit\\u001fsep"))
    assertNoDiff(stderr, "")
  }

  test("directory with non-ASCII characters in its name") {
    assume(Properties.isWin || System.getProperty("sun.jnu.encoding") == "UTF-8")
    val in = dir("café € 😀 \u007f").toString
    val out = tmp.resolve("out-nonascii")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(
      stdout,
      status(in -> s"$out/café € 😀 \u007f").replace("é € 😀", "\\u00e9 \\u20ac \\ud83d\\ude00"),
    )
    assertNoDiff(stderr, "")
  }

  private def nonAsciiStdout(charset: String, printed: String): Unit =
    test(s"directory with non-ASCII characters in its name, stdout in $charset") {
      assume(Properties.isWin || System.getProperty("sun.jnu.encoding") == "UTF-8")
      val name = "café € 😀 \u007f"
      val in = dir(name).toString
      val out = tmp.resolve(s"out-$charset")
      val expected = status(in -> s"$out/$name").replace(name, printed)
      assertNoDiff(stdout(charset)(parse(out, in)), expected)
    }

  nonAsciiStdout("US-ASCII", "caf\\u00e9 \\u20ac \\ud83d\\ude00 \u007f")
  nonAsciiStdout("windows-1252", "caf\\u00e9 \\u20ac \\ud83d\\ude00 \u007f")

  test("directory with a lone surrogate in its name") {
    assume(Properties.isWin, "only Windows accepts this file name")
    val in = dir("lone\ud800").toString
    val out = tmp.resolve("out-lone")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/lone\ud800").replace("\ud800", "\\ud800"))
    assertNoDiff(stderr, "")
  }

  test("scala library synthetics in an output directory with a double quote") {
    unix()
    val in = dir("synthetics").toString
    val out = tmp.resolve("out\"synthetics")
    val (stdout, stderr) = metacp(parse(out, in, "--include-scala-library-synthetics"))
    val synthetics = s"""$tmp/out\\"synthetics/scala-library-synthetics.jar"""
    assertNoDiff(stdout, rawStatus(synthetics, in -> s"""$tmp/out\\"synthetics/synthetics"""))
    assertNoDiff(stderr, "")
  }

  test("#1791: two ASCII directories, one with a DEL in its name, stdout bytes") {
    val a = dir("bytes-a").toString
    val b = dir("bytes\u007fb").toString
    val out = tmp.resolve("out-bytes")
    val expected = status(a -> s"$out/bytes-a", b -> s"$out/bytes\u007fb")
    assertEquals(
      stdout("US-ASCII")(parse(out, s"$a$pathSeparator$b")),
      expected.replace("\n", System.lineSeparator()),
    )
  }

  test("#1791: directory with a backspace, form feed, newline and return in its name") {
    unix()
    val in = dir("ctl\b\f\n\rend").toString
    val out = tmp.resolve("out-ctl")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, rawStatus("", s"$tmp/ctl\\b\\f\\n\\rend" -> s"$out/ctl\\b\\f\\n\\rend"))
    assertNoDiff(stderr, "")
  }

  test("#1791: directory with U+0080, U+0085, U+2028 and U+FFFD in its name") {
    assume(Properties.isWin || System.getProperty("sun.jnu.encoding") == "UTF-8")
    val name = "edge\u0080\u0085 �"
    val in = dir(name).toString
    val out = tmp.resolve("out-edge")
    val (stdout, stderr) = metacp(parse(out, in))
    val escaped = "edge\\u0080\\u0085\\u2028\\ufffd"
    assertNoDiff(stdout, status(in -> s"$out/$name").replace(name, escaped))
    assertNoDiff(stderr, "")
  }

  test("jar with a classfile and a manifest classpath") {
    dir("own")
    jar("own/linked.jar", classfile("Logger"))
    val in = jar("own/own.jar", manifest("linked.jar"), classfile("Coin")).toString
    val out = tmp.resolve("out-own")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/own.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("own.jar")),
      List(
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Coin.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("own.jar")), Right(Some("linked.jar")))
    assertEquals(
      entries(out.resolve("linked.jar")),
      List(
        "META-INF/",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Logger.class.semanticdb",
      ),
    )
  }

  test("directory spelled with `..`") {
    val in = dir("dotdot").toString
    val again = Paths.get(in, "..", "dotdot").toString
    val out = tmp.resolve("out-dotdot")
    val (result, stdout, stderr) = run(parse(out, s"$in$pathSeparator$again"))
    assertNoDiff(stdout, status(in -> s"$out/dotdot", again -> s"$out/dotdot"))
    assertNoDiff(stderr, "")
    val outputs = List(out.resolve("dotdot"), out.resolve("dotdot")).map(AbsolutePath(_))
    assertEquals(result.classpath, Some(Classpath(outputs)))
  }

  test("jar spelled in two cases") {
    dir("Spelled")
    val in = jar("Spelled/spelled.jar").toString
    val other = tmp.resolve("spelled").resolve("spelled.jar")
    assume(Files.exists(other), "the file system is case-sensitive")
    val out = tmp.resolve("out-spelled")
    val (stdout, stderr) = metacp(parse(out, s"$in$pathSeparator$other"))
    val second = if (Properties.isWin) "spelled.jar" else "spelled-1.jar"
    assertNoDiff(stdout, status(in -> s"$out/spelled.jar", s"$other" -> s"$out/$second"))
    assertNoDiff(stderr, "")
  }

  test("symlink to a jar on the classpath") {
    assume(!Properties.isWin, "Windows needs a privilege to create a symlink")
    dir("symlink")
    val target = jar("symlink/sym.jar", classfile("Coin"))
    val link = Files.createSymbolicLink(dir("symlink-link").resolve("sym.jar"), target)
    val out = tmp.resolve("out-symlink")
    val (stdout, stderr) = metacp(parse(out, s"$target$pathSeparator$link"))
    assertNoDiff(stdout, status(s"$target" -> s"$out/sym.jar", s"$link" -> s"$out/sym-1.jar"))
    assertNoDiff(stderr, "")
  }

  test("jar on the classpath and linked from an earlier manifest") {
    dir("earlier")
    val linked = jar("earlier/linked.jar", classfile("Logger")).toString
    val own = jar("earlier/own.jar", manifest("linked.jar"), classfile("Coin")).toString
    val out = tmp.resolve("out-earlier")
    val (stdout, stderr) = metacp(parse(out, s"$own$pathSeparator$linked"))
    assertNoDiff(stdout, status(own -> s"$out/own.jar", linked -> s"$out/linked.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("own.jar")),
      List(
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Coin.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("own.jar")), Right(Some("linked.jar")))
  }

  test("jar on the classpath and linked from a later manifest") {
    dir("later")
    val linked = jar("later/linked.jar", classfile("Logger")).toString
    val own = jar("later/own.jar", manifest("linked.jar"), classfile("Coin")).toString
    val out = tmp.resolve("out-later")
    val (stdout, stderr) = metacp(parse(out, s"$linked$pathSeparator$own"))
    assertNoDiff(stdout, status(linked -> s"$out/linked.jar", own -> s"$out/own.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("own.jar")),
      List(
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Coin.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("own.jar")), Right(Some("linked.jar")))
  }

  test("two manifests linking one jar") {
    dir("diamond")
    jar("diamond/c.jar", classfile("Logger"))
    val a = jar("diamond/a.jar", manifest("c.jar")).toString
    val b = jar("diamond/b.jar", manifest("c.jar")).toString
    val out = tmp.resolve("out-diamond")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> s"$out/a.jar", b -> s"$out/b.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("c.jar")))
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("c.jar")))
    assertEquals(Files.exists(out.resolve("c-1.jar")), false)
  }

  test("manifest chain of three jars") {
    dir("chain")
    jar("chain/c.jar", classfile("Logger"))
    jar("chain/b.jar", manifest("c.jar"), classfile("Coin"))
    val in = jar("chain/a.jar", manifest("b.jar")).toString
    val out = tmp.resolve("out-chain")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("c.jar")),
      List(
        "META-INF/",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Logger.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar")))
    assertEquals(
      entries(out.resolve("b.jar")),
      List(
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Coin.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("c.jar")))
  }

  test("manifest cycle of two jars") {
    dir("cycle")
    val in = jar("cycle/a.jar", manifest("b.jar")).toString
    jar("cycle/b.jar", manifest("a.jar"))
    val out = tmp.resolve("out-cycle")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(
      stderr,
      "warning: classpath cycle detected in manifest Class-Path: a.jar <- b.jar <- a.jar",
    )
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar")))
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("a.jar")))
  }

  test("missing symbol in a jar on the classpath and linked") {
    val jars = manifestJars("linked-missing")
    val part0 = jars.resolve("part0.jar").toString
    val manifest = jars.resolve("manifest.jar").toString
    val out = tmp.resolve("out-linked-missing")
    val (stdout, stderr) = metacp(parse(out, s"$part0$pathSeparator$manifest"))
    assertNoDiff(stdout, status(part0 -> "", manifest -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $part0
          |$note
          |""".stripMargin,
    )
  }

  test("jar linked from a manifest and on the classpath") {
    val jars = manifestJars("manifest-then-part0")
    val manifest = jars.resolve("manifest.jar").toString
    val part0 = jars.resolve("part0.jar").toString
    val out = tmp.resolve("out-manifest-then-part0")
    val (stdout, stderr) = metacp(parse(out, s"$manifest$pathSeparator$part0"))
    assertNoDiff(stdout, status(manifest -> "", part0 -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $manifest
          |$note
          |""".stripMargin,
    )
  }

  test("broken classfile in a linked jar") {
    dir("linked-broken")
    jar("linked-broken/bad.jar", "Bad.class" -> Array[Byte](1, 2, 3))
    val in = jar("linked-broken/own.jar", manifest("bad.jar")).toString
    val out = tmp.resolve("out-linked-broken")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> ""))
    assertEquals(errors(stderr), List(s"error: can't convert /Bad.class in $in"))
  }

  test("classpath entry that does not exist") {
    val dir = tmp.resolve("absent").toString
    val jar = tmp.resolve("absent.jar").toString
    val out = tmp.resolve("out-absent")
    val (stdout, stderr) = metacp(parse(out, s"$dir$pathSeparator$jar"))
    assertNoDiff(stdout, status(dir -> s"$out/absent", jar -> s"$out/absent.jar"))
    assertNoDiff(stderr, "")
  }

  test("manifest that links a missing jar and a directory") {
    dir("links/linked")
    val in = jar("links/own.jar", manifest("missing.jar linked")).toString
    val out = tmp.resolve("out-links")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/own.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("own.jar")),
      List("META-INF/", "META-INF/MANIFEST.MF", "META-INF/semanticdb/"),
    )
    assertEquals(classPath(out.resolve("own.jar")), Right(Some("linked")))
  }

  test("missing symbol in two directories") {
    val a = dir("missing2-a", "A.class" -> aclass).toString
    val b = dir("missing2-b", "A.class" -> aclass).toString
    val out = tmp.resolve("out-missing2")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> "", b -> ""))
    assertStderr(
      stderr,
      s"""|missing symbol: scala in $a
          |$note
          |""".stripMargin,
      shared = "scala",
    )
  }

  test("--usejavacp with the Scala library") {
    val a = Paths.get(classOf[Option[?]].getProtectionDomain.getCodeSource.getLocation.toURI)
      .toString
    val out = tmp.resolve("out-usejavacp")
    val (stdout, stderr) = metacp(parse(out, a, "--usejavacp"))
    assertNoDiff(stdout, status(a -> s"$out/${Paths.get(a).getFileName}"))
    assertNoDiff(stderr, "")
  }

  test("missing symbol in a directory and a jar") {
    val a = dir("missing-dir", "A.class" -> aclass).toString
    val b = jar("missing-jar.jar", "A.class" -> aclass).toString
    val out = tmp.resolve("out-missing-dir-jar")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> "", b -> ""))
    assertStderr(
      stderr,
      s"""|missing symbol: scala in $a
          |$note
          |""".stripMargin,
      shared = "scala",
    )
  }

  test("missing symbol in three directories") {
    val a = dir("missing3-a", "A.class" -> aclass).toString
    val b = dir("missing3-b", "A.class" -> aclass).toString
    val c = dir("missing3-c", "A.class" -> aclass).toString
    val out = tmp.resolve("out-missing3")
    val (stdout, stderr) = metacp(parse(out, Seq(a, b, c).mkString(pathSeparator)))
    assertNoDiff(stdout, status(a -> "", b -> "", c -> ""))
    assertStderr(
      stderr,
      s"""|missing symbol: scala in $a
          |$note
          |""".stripMargin,
      shared = "scala",
    )
  }

  test("missing symbol in a directory, then a directory passed twice") {
    val a = dir("missing-then-twice-a", "A.class" -> aclass).toString
    val b = dir("missing-then-twice-b", "A.class" -> aclass).toString
    val out = tmp.resolve("out-missing-then-twice")
    val (stdout, stderr) = metacp(parse(out, Seq(a, b, b).mkString(pathSeparator)))
    assertNoDiff(stdout, status(a -> "", b -> "", b -> ""))
    assertStderr(
      stderr,
      s"""|missing symbol: scala in $a
          |$note
          |""".stripMargin,
      shared = "scala",
    )
  }

  test("missing symbol in a directory and in a jar that a manifest links") {
    val a = dir("missing-linked-a", "A.class" -> aclass).toString
    dir("missing-linked")
    jar("missing-linked/c.jar", "A.class" -> aclass)
    val b = jar("missing-linked/b.jar", manifest("c.jar")).toString
    val out = tmp.resolve("out-missing-linked")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> "", b -> ""))
    assertStderr(
      stderr,
      s"""|missing symbol: scala in $a
          |$note
          |""".stripMargin,
      shared = "scala",
    )
  }

  test("directory and jar that miss different symbols") {
    val a = dir("missing-diff", "A.class" -> aclass).toString
    val b = jar("missing-diff.jar", classfile("ClassSuffix")).toString
    val out = tmp.resolve("out-missing-diff")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> "", b -> ""))
    assertStderr(
      stderr,
      s"""|missing symbol: scala in $a
          |missing symbol: com/javacp/ClassSuffix#Inner# in $b
          |$note
          |""".stripMargin,
    )
  }

  test("directory with two classfiles that miss one symbol") {
    val bclass = Files.readAllBytes(Paths.get(BuildInfo.databaseClasspath).resolve("B.class"))
    val in = dir("missing-two-classes", "A.class" -> aclass, "B.class" -> bclass).toString
    val out = tmp.resolve("out-missing-two-classes")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $in
          |$note
          |""".stripMargin,
    )
  }

  test("directory with a missing symbol passed twice") {
    val in = dir("missing-twice", "A.class" -> aclass).toString
    val out = tmp.resolve("out-missing-twice")
    val (result, stdout, stderr) = run(parse(out, s"$in$pathSeparator$in"))
    assertNoDiff(stdout, status(in -> "", in -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $in
          |$note
          |""".stripMargin,
    )
    assertEquals(result.isSuccess, false)
    assertEquals(result.classpath, None)
  }

  test("jar on the classpath and linked through `..`") {
    dir("updir/lib")
    dir("updir/app")
    val x = jar("updir/lib/x.jar", classfile("Logger")).toString
    val a = jar("updir/app/a.jar", manifest("../lib/x.jar"), classfile("Coin")).toString
    val out = tmp.resolve("out-updir")
    val (stdout, stderr) = metacp(parse(out, s"$x$pathSeparator$a"))
    assertNoDiff(stdout, status(x -> s"$out/x.jar", a -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("a.jar")),
      List(
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Coin.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("x.jar")))
  }

  test("two manifests linking one jar with a missing symbol") {
    dir("diamond-missing")
    jar("diamond-missing/c.jar", "A.class" -> aclass)
    val a = jar("diamond-missing/a.jar", manifest("c.jar")).toString
    val b = jar("diamond-missing/b.jar", manifest("c.jar")).toString
    val out = tmp.resolve("out-diamond-missing")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(a -> "", b -> ""))
    assertNoDiff(
      stderr,
      s"""|missing symbol: scala in $a
          |$note
          |""".stripMargin,
    )
  }

  test("link with the name of a later entry") {
    dir("near/q")
    dir("near/r")
    jar("near/q/x.jar", classfile("Logger"))
    val own = jar("near/own.jar", manifest("q/x.jar")).toString
    val x = jar("near/r/x.jar").toString
    val out = tmp.resolve("out-near")
    val (stdout, stderr) = metacp(parse(out, s"$own$pathSeparator$x"))
    assertNoDiff(stdout, status(own -> s"$out/own.jar", x -> s"$out/x-1.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("own.jar")), Right(Some("x.jar")))
    assertEquals(
      entries(out.resolve("x.jar")),
      List(
        "META-INF/",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Logger.class.semanticdb",
      ),
    )
    assertEquals(entries(out.resolve("x-1.jar")), List("META-INF/", "META-INF/semanticdb/"))
  }

  test("link of a link with the name of a later entry") {
    dir("deep/x")
    dir("deep/y")
    jar("deep/y/c.jar", classfile("Logger"))
    jar("deep/b.jar", manifest("y/c.jar"), classfile("Coin"))
    val a = jar("deep/a.jar", manifest("b.jar")).toString
    val c = jar("deep/x/c.jar").toString
    val out = tmp.resolve("out-deep")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$c"))
    assertNoDiff(stdout, status(a -> s"$out/a.jar", c -> s"$out/c.jar"))
    assertNoDiff(stderr, "")
    assertEquals(entries(out.resolve("c.jar")), List("META-INF/", "META-INF/semanticdb/"))
    assertEquals(
      entries(out.resolve("c-1.jar")),
      List(
        "META-INF/",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Logger.class.semanticdb",
      ),
    )
    assertEquals(
      entries(out.resolve("b.jar")),
      List(
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Coin.class.semanticdb",
      ),
    )
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("c-1.jar")))
  }

  test("jar passed twice, then a jar of the same name") {
    dir("same/y")
    val x = jar("same/x.jar", classfile("Coin")).toString
    val y = jar("same/y/x.jar", classfile("Logger")).toString
    val out = tmp.resolve("out-same")
    val (stdout, stderr) = metacp(parse(out, List(x, x, y).mkString(pathSeparator)))
    assertNoDiff(stdout, status(x -> s"$out/x.jar", x -> s"$out/x.jar", y -> s"$out/x-1.jar"))
    assertNoDiff(stderr, "")
    assertEquals(
      entries(out.resolve("x-1.jar")),
      List(
        "META-INF/",
        "META-INF/semanticdb/",
        "META-INF/semanticdb/com/",
        "META-INF/semanticdb/com/javacp/",
        "META-INF/semanticdb/com/javacp/Logger.class.semanticdb",
      ),
    )
    assertEquals(Files.exists(out.resolve("x-2.jar")), false)
  }

  test("directory with a broken classfile passed twice") {
    val in = dir("broken-twice", "Bad.class" -> Array[Byte](1, 2, 3)).toString
    val out = tmp.resolve("out-broken-twice")
    val (stdout, stderr) = metacp(parse(out, s"$in$pathSeparator$in"))
    assertNoDiff(stdout, status(in -> "", in -> ""))
    val bad = AbsolutePath(in).resolve("Bad.class")
    assertEquals(errors(stderr), List(s"error: can't convert $bad in $in"))
  }

  test("jar with a manifest classpath over 72 bytes") {
    val head = "a-linked-jar-whose-name-is-long-enough-to-wrap-the-manifest-"
    val tail = "line.jar"
    dir("wrap")
    jar(s"wrap/$head$tail")
    val in = jar("wrap/own.jar", manifest(s"$head$tail")).toString
    val out = tmp.resolve("out-wrap")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/own.jar"))
    assertNoDiff(stderr, "")
    val zip = new ZipFile(out.resolve("own.jar").toFile)
    val bytes =
      try InputStreamIO.readBytes(zip.getInputStream(zip.getEntry(JarFile.MANIFEST_NAME)))
      finally zip.close()
    val text = new String(bytes, UTF_8)
    assertEquals(text, s"Manifest-Version: 1.0\r\nClass-Path: $head\r\n $tail\r\n\r\n")
  }

  test("jar with a long manifest classpath") {
    val links = longClasspath("long")
    val in = jar("long/long.jar", manifest(links)).toString
    val out = tmp.resolve("out-long")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/long.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("long.jar")), Right(Some(links)))
  }

  test("linked jar with a long manifest classpath") {
    val links = longClasspath("long-linked")
    jar("long-linked/b.jar", manifest(links))
    val in = jar("long-linked/a.jar", manifest("b.jar")).toString
    val out = tmp.resolve("out-long-linked")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar")))
    assertEquals(classPath(out.resolve("b.jar")), Right(Some(links)))
  }

  test("directory with broken signatures passed twice") {
    val in = dir("signatures", "A.class" -> aclass).toString
    val out = tmp.resolve("out-signatures")
    val flags = List("--stub-broken-signatures", "--log-broken-signatures")
    val (stdout, stderr) = metacp(parse(out, s"$in$pathSeparator$in", flags*))
    assertNoDiff(stdout, status(in -> s"$out/signatures", in -> s"$out/signatures"))
    assertNoDiff(
      stderr,
      """|broken signature for _empty_/A#: missing symbol: scala
         |broken signature for _empty_/A#b().: missing symbol: <empty>.B
         |""".stripMargin,
    )
  }

  test("linked jar with broken signatures") {
    dir("linked-signatures")
    jar("linked-signatures/a.jar", "A.class" -> aclass)
    val in = jar("linked-signatures/own.jar", manifest("a.jar")).toString
    val out = tmp.resolve("out-linked-signatures")
    val flags = List("--stub-broken-signatures", "--log-broken-signatures")
    val (stdout, stderr) = metacp(parse(out, in, flags*))
    assertNoDiff(stdout, status(in -> s"$out/own.jar"))
    assertNoDiff(
      stderr,
      """|broken signature for _empty_/A#: missing symbol: scala
         |broken signature for _empty_/A#b().: missing symbol: <empty>.B
         |""".stripMargin,
    )
  }

  test("jars whose names differ in case") {
    dir("case-x")
    dir("case-y")
    val upper = jar("case-x/Lib.jar")
    val lower = jar("case-y/lib.jar")
    val out = tmp.resolve("out-case")
    val (stdout, stderr) = metacp(parse(out, s"$upper$pathSeparator$lower"))
    assertNoDiff(stdout, status(s"$upper" -> s"$out/Lib.jar", s"$lower" -> s"$out/lib-1.jar"))
    assertNoDiff(stderr, "")
  }

  test("jars whose names differ in the case of an I, in a Turkish locale") {
    dir("turkish-x")
    dir("turkish-y")
    val upper = jar("turkish-x/LIB.jar")
    val lower = jar("turkish-y/lib.jar")
    val out = tmp.resolve("out-turkish")
    val locale = Locale.getDefault
    Locale.setDefault(Locale.forLanguageTag("tr"))
    val (stdout, stderr) =
      try metacp(parse(out, s"$upper$pathSeparator$lower"))
      finally Locale.setDefault(locale)
    assertNoDiff(stdout, status(s"$upper" -> s"$out/LIB.jar", s"$lower" -> s"$out/lib-1.jar"))
    assertNoDiff(stderr, "")
  }

  test("directories whose names differ in case") {
    val upper = dir("dircase-x/Foo")
    val lower = dir("dircase-y/foo")
    val out = tmp.resolve("out-dircase")
    val (stdout, stderr) = metacp(parse(out, s"$upper$pathSeparator$lower"))
    assertNoDiff(stdout, status(s"$upper" -> s"$out/Foo", s"$lower" -> s"$out/foo-1"))
    assertNoDiff(stderr, "")
  }

  test("corrupt jar between two directories") {
    val missing = dir("corrupt-missing", "A.class" -> aclass).toString
    val corrupt = dir("corrupt").resolve("corrupt.jar")
    Files.write(corrupt, Array[Byte](1, 2, 3))
    val last = dir("corrupt-last").toString
    val out = tmp.resolve("out-corrupt")
    val classpath = List(missing, corrupt.toString, last).mkString(pathSeparator)
    val err = new ByteArrayOutputStream
    val reporter = Reporter().withSilentOut().withErr(new PrintStream(err, true, "UTF-8"))
    intercept[ZipException](Metacp.process(parse(out, classpath), reporter))
    assertNoDiff(err.toString("UTF-8"), s"missing symbol: scala in $missing")
    assertEquals(Files.exists(out.resolve("corrupt-last")), usesPool(3))
    assertEquals(metacpThreads(), Nil)
  }

  test("--par 2 as the last argument") {
    val out = tmp.resolve("out-par-last")
    val (stdout, stderr) =
      metacp(Settings.parse(List("--out", out.toString, "--par", "2"), Reporter()).get)
    assertNoDiff(
      stdout,
      """|{
         |  "status": {
         |  },
         |  "scalaLibrarySynthetics": ""
         |}
         |""".stripMargin,
    )
    assertNoDiff(stderr, "")
  }

  test("--par 1 before three directories with a broken classfile")(
    assertEquals(threads("par1", "1", 0), Some(Nil)),
  )

  test("--par 2 before three directories with a broken classfile") {
    val pool = if (Runtime.getRuntime.availableProcessors >= 2) 2 else 0
    val names = threads("par2", "2", pool)
    assertEquals(names, Some(if (pool == 2) List("metacp-1", "metacp-2") else Nil))
  }

  test("output directory of an earlier run") {
    val in = dir("earlier-run").toString
    val out = tmp.resolve("out-earlier-run")
    metacp(parse(out, in))
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/earlier-run-1"))
    assertNoDiff(stderr, "")
  }

  test("jar with a manifest classpath in an output directory of an earlier run") {
    dir("rerun")
    jar("rerun/linked.jar", classfile("Logger"))
    val in = jar("rerun/own.jar", manifest("linked.jar"), classfile("Coin")).toString
    val out = tmp.resolve("out-rerun")
    metacp(parse(out, in))
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/own-1.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("own-1.jar")), Right(Some("linked-1.jar")))
    assertEquals(Files.exists(out.resolve("linked-1.jar")), true)
  }

  test("directories of one name and a directory with its suffixed name") {
    val x = dir("suffix-x/classes").toString
    val y = dir("suffix-y/classes").toString
    val z = dir("suffix-z/classes-1").toString
    val out = tmp.resolve("out-suffix")
    val (stdout, stderr) = metacp(parse(out, List(x, y, z).mkString(pathSeparator)))
    assertNoDiff(
      stdout,
      status(x -> s"$out/classes", y -> s"$out/classes-1", z -> s"$out/classes-1-1"),
    )
    assertNoDiff(stderr, "")
  }

  test("directory with a suffixed name, then two directories of its base name") {
    val z = dir("suffixed-z/classes-1").toString
    val x = dir("suffixed-x/classes").toString
    val y = dir("suffixed-y/classes").toString
    val out = tmp.resolve("out-suffixed")
    val (stdout, stderr) = metacp(parse(out, List(z, x, y).mkString(pathSeparator)))
    assertNoDiff(stdout, status(z -> s"$out/classes-1", x -> s"$out/classes", y -> s"$out/classes-2"))
    assertNoDiff(stderr, "")
  }

  test("output directory that holds the input jars") {
    dir("inside")
    val a = jar("inside/a.jar", classfile("Coin"))
    val b = jar("inside/b.jar", classfile("Logger"))
    val bytes = List(a, b).map(Files.readAllBytes(_).toList)
    val out = tmp.resolve("inside")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b"))
    assertNoDiff(stdout, status(s"$a" -> s"$out/a-1.jar", s"$b" -> s"$out/b-1.jar"))
    assertNoDiff(stderr, "")
    assertEquals(List(a, b).map(Files.readAllBytes(_).toList), bytes)
  }

  test("scala library synthetics in an output directory of an earlier run") {
    val in = dir("synthetics-again").toString
    val out = tmp.resolve("out-synthetics-again")
    metacp(parse(out, in, "--include-scala-library-synthetics"))
    val (result, _, stderr) = run(parse(out, in, "--include-scala-library-synthetics"))
    val synthetics = AbsolutePath(out.resolve("scala-library-synthetics-1.jar"))
    assertEquals(result.scalaLibrarySynthetics, Some(synthetics))
    assertNoDiff(stderr, "")
  }

  test("jars of one name in eight directories") {
    val ins = (0 until 8).map { i =>
      dir(s"eight/$i")
      jar(s"eight/$i/lib.jar", classfile("Coin")).toString
    }
    val outs = "lib.jar" +: (1 until 8).map(i => s"lib-$i.jar")
    val out = tmp.resolve("out-eight")
    val (stdout, stderr) = metacp(parse(out, ins.mkString(pathSeparator)))
    assertNoDiff(stdout, status(ins.zip(outs).map { case (in, o) => in -> s"$out/$o" }*))
    assertNoDiff(stderr, "")
    assertEquals(out.toFile.list().sorted.toList, outs.sorted.toList)
  }

  test("one thousand empty directories") {
    val ins = (0 until 1000).map(i => dir(s"thousand/$i").toString)
    val out = tmp.resolve("out-thousand")
    val (stdout, stderr) = metacp(parse(out, ins.mkString(pathSeparator)))
    assertNoDiff(stdout, status(ins.indices.map(i => ins(i) -> s"$out/$i")*))
    assertNoDiff(stderr, "")
  }

  test("threads after a run of two directories") {
    val classpath = s"${dir("threads-a")}$pathSeparator${dir("threads-b")}"
    metacp(parse(tmp.resolve("out-threads"), classpath))
    assertEquals(metacpThreads(), Nil)
  }

  test("broken classfile, then a missing symbol") {
    val broken = dir("then-broken", "Bad.class" -> Array[Byte](1, 2, 3)).toString
    val missing = dir("then-missing", "A.class" -> aclass).toString
    val out = tmp.resolve("out-then")
    val (stdout, stderr) = metacp(parse(out, s"$broken$pathSeparator$missing"))
    assertNoDiff(stdout, status(broken -> "", missing -> ""))
    val bad = AbsolutePath(broken).resolve("Bad.class")
    assertEquals(
      unordered(withoutFrames(stderr)),
      unordered(List(
        s"error: can't convert $bad in $broken",
        badThrown,
        s"missing symbol: scala in $missing",
        note,
      )),
    )
  }

  test("jar with two broken classfiles and a missing symbol") {
    val bad = Array[Byte](1, 2, 3)
    val in = jar("two-broken.jar", "Bad.class" -> bad, "A.class" -> aclass, "Bad2.class" -> bad)
    val classpath = s"$in$pathSeparator${dir("two-broken-empty")}"
    val (_, stderr) = metacp(parse(tmp.resolve("out-two-broken"), classpath))
    assertEquals(
      withoutFrames(stderr),
      List(
        s"error: can't convert /Bad2.class in $in",
        badThrown,
        s"missing symbol: scala in $in",
        s"error: can't convert /Bad.class in $in",
        badThrown,
        note,
      ),
    )
  }

  test("symbol missing in a directory and in a jar with two broken classfiles") {
    val bad = Array[Byte](1, 2, 3)
    val earlier = dir("two-broken-earlier", "A.class" -> aclass)
    val in =
      jar("two-broken-after.jar", "Bad.class" -> bad, "A.class" -> aclass, "Bad2.class" -> bad)
    val classpath = List(earlier, in, dir("two-broken-after-empty")).mkString(pathSeparator)
    val (_, stderr) = metacp(parse(tmp.resolve("out-two-broken-after"), classpath))
    assertEquals(
      unordered(withoutFrames(stderr), shared = "scala"),
      unordered(
        List(
          s"missing symbol: scala in $earlier",
          s"error: can't convert /Bad2.class in $in",
          badThrown,
          s"error: can't convert /Bad.class in $in",
          badThrown,
          note,
        ),
        shared = "scala",
      ),
    )
  }

  test("missing symbol in a directory with non-ASCII characters, stderr in windows-1252") {
    assume(Properties.isWin || System.getProperty("sun.jnu.encoding") == "UTF-8")
    val in = dir("missing-café", "A.class" -> aclass).toString
    val empty = dir("missing-café-empty").toString
    val out = tmp.resolve("out-missing-café")
    assertNoDiff(
      stderr("windows-1252")(parse(out, s"$in$pathSeparator$empty")),
      s"""|missing symbol: scala in $in
          |$note
          |""".stripMargin,
    )
  }

  test("broken classfile in a directory with non-ASCII characters, stderr in windows-1252") {
    assume(Properties.isWin || System.getProperty("sun.jnu.encoding") == "UTF-8")
    val in = dir("broken-café", "Bad.class" -> Array[Byte](1, 2, 3)).toString
    val empty = dir("broken-café-empty").toString
    val out = tmp.resolve("out-broken-café")
    val bad = AbsolutePath(in).resolve("Bad.class")
    assertEquals(
      stderr("windows-1252")(parse(out, s"$in$pathSeparator$empty")).linesIterator.next(),
      s"error: can't convert $bad in $in",
    )
  }

  test("broken signatures in two directories") {
    val a = dir("signatures-a", "A.class" -> aclass).toString
    val b = dir("signatures-b", "A.class" -> aclass).toString
    val out = tmp.resolve("out-signatures-two")
    val flags = List("--stub-broken-signatures", "--log-broken-signatures")
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b", flags*))
    assertNoDiff(stdout, status(a -> s"$out/signatures-a", b -> s"$out/signatures-b"))
    assertStderr(
      stderr,
      """|broken signature for _empty_/A#: missing symbol: scala
         |broken signature for _empty_/A#b().: missing symbol: <empty>.B
         |broken signature for _empty_/A#: missing symbol: scala
         |broken signature for _empty_/A#b().: missing symbol: <empty>.B
         |""".stripMargin,
    )
  }

  test("scala library synthetics with two directories") {
    val a = dir("synthetics-a").toString
    val b = dir("synthetics-b").toString
    val out = tmp.resolve("out-synthetics-two")
    val synthetics = "--include-scala-library-synthetics"
    val (stdout, stderr) = metacp(parse(out, s"$a$pathSeparator$b", synthetics))
    val expected = rawStatus(
      s"${out.resolve("scala-library-synthetics.jar")}",
      a -> s"${out.resolve("synthetics-a")}",
      b -> s"${out.resolve("synthetics-b")}",
    )
    assertNoDiff(stdout, expected.replace("\\", "\\\\"))
    assertNoDiff(stderr, "")
  }

  test("--verbose with two directories") {
    val classpath = s"${dir("verbose-a")}$pathSeparator${dir("verbose-b")}"
    val (_, stderr) = metacp(parse(tmp.resolve("out-verbose"), classpath, "--verbose"))
    assertEquals(verbose(stderr), List("Job finished in"))
  }

  test("--verbose with a missing symbol in the first of two directories") {
    val a = dir("verbose-missing-a", "A.class" -> aclass).toString
    val b = dir("verbose-missing-b").toString
    val out = tmp.resolve("out-verbose-missing")
    val (_, stderr) = metacp(parse(out, s"$a$pathSeparator$b", "--verbose"))
    assertEquals(verbose(stderr), List(s"missing symbol: scala in $a", "Job finished in", note))
  }

  test("--verbose with a corrupt jar after a directory") {
    val a = dir("verbose-corrupt-a").toString
    val corrupt = Files.write(dir("verbose-corrupt").resolve("corrupt.jar"), Array[Byte](1, 2, 3))
    val out = tmp.resolve("out-verbose-corrupt")
    val (thrown, stderr) = failing(parse(out, s"$a$pathSeparator$corrupt", "--verbose"))
    assertEquals(thrown.getClass.getName, "java.util.zip.ZipException")
    assertNoDiff(stderr, "")
  }

  test("broken classfile after a corrupt jar") {
    val missing = dir("after-corrupt-missing", "A.class" -> aclass).toString
    val corrupt = Files.write(dir("after-corrupt").resolve("corrupt.jar"), Array[Byte](1, 2, 3))
    val broken = dir("after-corrupt-broken", "Bad.class" -> Array[Byte](1, 2, 3)).toString
    val out = tmp.resolve("out-after-corrupt")
    val classpath = List(missing, corrupt.toString, broken).mkString(pathSeparator)
    val (thrown, stderr) = failing(parse(out, classpath))
    assertEquals(thrown.getClass.getName, "java.util.zip.ZipException")
    val bad = AbsolutePath(broken).resolve("Bad.class")
    assertEquals(
      unordered(withoutFrames(stderr)),
      unordered(
        s"missing symbol: scala in $missing" ::
          (if (usesPool(3)) List(s"error: can't convert $bad in $broken", badThrown) else Nil),
      ),
    )
    assertEquals(Files.exists(out.resolve("after-corrupt-broken")), usesPool(3))
  }

  test("empty zip file, then a corrupt jar") {
    val zip = Files.write(dir("zip-first").resolve("x.zip"), Array[Byte]())
    val corrupt = Files.write(tmp.resolve("zip-first/corrupt.jar"), Array[Byte](1, 2, 3))
    val out = tmp.resolve("out-zip-first")
    val (thrown, stderr) = failing(parse(out, s"$zip$pathSeparator$corrupt"))
    assertEquals(thrown.getClass.getName, "java.lang.RuntimeException")
    assertEquals(thrown.getMessage, s"Expected jar file, obtained $zip")
    assertNoDiff(stderr, "")
    assertEquals(Files.exists(out.resolve("corrupt.jar")), usesPool(2))
  }

  test("corrupt jar, then an empty zip file") {
    val zip = Files.write(dir("zip-last").resolve("x.zip"), Array[Byte]())
    val corrupt = Files.write(tmp.resolve("zip-last/corrupt.jar"), Array[Byte](1, 2, 3))
    val out = tmp.resolve("out-zip-last")
    val (thrown, stderr) = failing(parse(out, s"$corrupt$pathSeparator$zip"))
    assertEquals(thrown.getClass.getName, "java.util.zip.ZipException")
    assertNoDiff(stderr, "")
    assertEquals(Files.exists(out.resolve("x.zip")), usesPool(2))
  }

  test("--out that is a file") {
    val out = Files.write(tmp.resolve("out-file"), Array[Byte]())
    val classpath = s"${dir("out-file-a")}$pathSeparator${dir("out-file-b")}"
    val (thrown, stderr) = failing(parse(out, classpath))
    assertEquals(thrown.getClass.getName, "java.nio.file.FileAlreadyExistsException")
    assertNoDiff(stderr, "")
    assertEquals(
      failingAsync(parse(out, classpath)),
      Some("java.nio.file.FileAlreadyExistsException"),
    )
  }

  test("processAsync with a corrupt jar after a directory") {
    val a = dir("async-a").toString
    val corrupt = Files.write(dir("async-corrupt").resolve("corrupt.jar"), Array[Byte](1, 2, 3))
    val async = failingAsync(parse(tmp.resolve("out-async"), s"$a$pathSeparator$corrupt"))
    assertEquals(async, Some("java.util.zip.ZipException"))
  }

  test("jar whose file system the caller opened") {
    val in = jar("caller.jar", classfile("Coin"))
    val fs = FileSystems
      .newFileSystem(URI.create(s"jar:${in.toUri}"), new java.util.HashMap[String, String]())
    try {
      metacp(parse(tmp.resolve("out-caller"), in.toString))
      assertEquals(fs.isOpen, true)
    } finally if (fs.isOpen) fs.close()
  }

  private def cycle(jars: String): String =
    s"warning: classpath cycle detected in manifest Class-Path: $jars\n"

  // if each turn of a cycle adds one of these to a path, that path soon exceeds the system limit
  private val long = "x" * 200
  private val dots = "./" * 100

  test("manifest cycle of two jars spelled with `..`") {
    dir(s"cycle-lib$long")
    dir(s"cycle-app$long")
    val in = jar(s"cycle-lib$long/a.jar", manifest(s"../cycle-app$long/b.jar")).toString
    jar(s"cycle-app$long/b.jar", manifest(s"../cycle-lib$long/a.jar"))
    val out = tmp.resolve("out-cycle-updir")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, cycle("a.jar <- b.jar <- a.jar"))
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar")))
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("a.jar")))
  }

  test("manifest cycle of two jars spelled with `./`") {
    dir("cycle-dots")
    val in = jar("cycle-dots/a.jar", manifest(s"${dots}b.jar")).toString
    jar("cycle-dots/b.jar", manifest(s"${dots}a.jar"))
    val out = tmp.resolve("out-cycle-dots")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, cycle("a.jar <- b.jar <- a.jar"))
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar")))
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("a.jar")))
  }

  test("two spellings of a link to a jar whose manifest links itself") {
    dir("spellings")
    val in = jar("spellings/a.jar", manifest("b.jar ../spellings/c.jar")).toString
    jar("spellings/b.jar", manifest("c.jar"))
    jar("spellings/c.jar", manifest("c.jar"))
    val out = tmp.resolve("out-spellings")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, cycle("c.jar <- c.jar"))
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar c.jar")))
    assertEquals(classPath(out.resolve("b.jar")), Right(Some("c.jar")))
    assertEquals(classPath(out.resolve("c.jar")), Right(Some("c.jar")))
  }

  test("manifest with two spaces between two links") {
    dir("spaces-between")
    val in = jar("spaces-between/a.jar", manifest("b.jar  c.jar")).toString
    jar("spaces-between/b.jar")
    jar("spaces-between/c.jar")
    val out = tmp.resolve("out-spaces-between")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar c.jar")))
    assertEquals(Files.exists(out.resolve("spaces-between")), false)
  }

  test("manifest with an empty Class-Path") {
    dir("spaces-empty")
    val in = jar("spaces-empty/a.jar", manifest("")).toString
    val out = tmp.resolve("out-spaces-empty")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(None))
    assertEquals(Files.exists(out.resolve("spaces-empty")), false)
  }

  test("manifest with two spaces before a link") {
    dir("spaces-before")
    val in = jar("spaces-before/a.jar", manifest("  b.jar")).toString
    jar("spaces-before/b.jar")
    val out = tmp.resolve("out-spaces-before")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    val links = "b.jar"
    assertEquals(classPath(out.resolve("a.jar")), Right(Some(links)))
    assertEquals(Files.exists(out.resolve("spaces-before")), false)
  }

  test("manifest with links `./` and `.`") {
    dir("dots")
    val in = jar("dots/a.jar", manifest("./ .")).toString
    val out = tmp.resolve("out-dots")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("dots dots")))
    assertEquals(Files.exists(out.resolve("dots")), true)
  }

  test("manifest that links a zip file with a link") {
    dir("zip")
    val in = jar("zip/a.jar", manifest("b.zip")).toString
    val zip = jar("zip/b.zip", manifest("c.jar"))
    jar("zip/c.jar")
    val out = tmp.resolve("out-zip")
    val (thrown, stderr) = failing(parse(out, in))
    assertEquals(thrown.getClass.getName, "java.lang.RuntimeException")
    assertEquals(thrown.getMessage, s"Expected jar file, obtained $zip")
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.zip")))
  }

  test("manifest that links an absolute path") {
    dir("absolute-lib")
    dir("absolute-app")
    val linked = jar("absolute-lib/b.jar").toAbsolutePath
    val in = jar("absolute-app/a.jar", manifest(linked.toString)).toString
    val out = tmp.resolve("out-absolute")
    val (stdout, stderr) = metacp(parse(out, in))
    assertNoDiff(stdout, status(in -> s"$out/a.jar"))
    assertNoDiff(stderr, "")
    assertEquals(classPath(out.resolve("a.jar")), Right(Some("b.jar")))
  }

}
