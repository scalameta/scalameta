package scala.meta.tests.metacp

import scala.meta.cli.Reporter
import scala.meta.internal.classpath.*
import scala.meta.internal.io.PathIO
import scala.meta.io.{AbsolutePath, Classpath}
import scala.meta.tests.BuildInfo
import scala.meta.tests.semanticdb.ManifestMetacp

import java.io.{ByteArrayOutputStream, File, IOException, PrintStream}
import java.nio.file.{Files, Path, Paths}
import java.util.Comparator
import java.util.jar.*
import java.util.zip.{ZipEntry, ZipOutputStream}

import scala.util.Properties

import munit.FunSuite

class ClasspathIndexSuite extends FunSuite {

  def classpath(path: AbsolutePath) = Classpath(path :: Library.scalaLibrary.classpath().entries)

  test("manifest") {
    val jar = AbsolutePath(ManifestMetacp.path.getParent.resolve("manifest.jar"))
    val manifest = ClasspathIndex(classpath(jar))
    assert(manifest.getClassfile("A.class").isDefined)
  }

  test("classpath") {
    val dir = AbsolutePath(BuildInfo.databaseClasspath)
    val index = ClasspathIndex(classpath(dir), includeJdk = true)

    // JDK
    assert(index.isClassdir("org/xml/"))
    assert(index.isClassdir("org/xml/sax/"))
    assert(index.isClassdir("javax/net/"))
    assert(index.isClassdir("java/util/"))

    // scala-library
    assert(index.isClassdir("scala/"))
    assert(index.isClassdir("scala/util/"))
    assert(index.isClassdir("scala/collection/"))
    assert(index.getClassfile("scala/Predef$.class").isDefined)
    assert(index.getClassfile("scala/collection/$colon$plus.class").isDefined)

    // semanticdb/integration
    assert(index.isClassdir("com/javacp/"))
    assert(index.isClassdir("flags/"))
    assert(index.isClassdir("flags/p/"))
    assert(index.isClassdir("advanced/"))

    assert(index.getClassfile("com/javacp/MetacJava.class").isDefined)
    assert(index.getClassfile("com/javacp/MetacJava$StaticInner.class").isDefined)
    assert(index.getClassfile("flags/p/package$AA.class").isDefined)
  }

  test("ignore non-existent") {
    val classpath = Classpath(PathIO.workingDirectory.resolve("doesnotexist.jar"))
    ClasspathIndex(classpath)
  }

  test("ignore classpath entry for files that are not jar/zip") {
    val classpath = Classpath(Paths.get(getClass().getResource("/metac.index").toURI()))
    ClasspathIndex(classpath)
  }

  // indexes the given resource jar, returning the index and whatever the
  // reporter emitted on stderr (warnings about cyclic Class-Path references).
  def indexResource(name: String): (ClasspathIndex, String) = {
    val classpath = Classpath(Paths.get(getClass().getResource(name).toURI()))
    val errStream = new ByteArrayOutputStream()
    val reporter = Reporter().withSilentOut().withErr(new PrintStream(errStream))
    val index = ClasspathIndex(classpath, reporter = reporter)
    (index, errStream.toString())
  }

  test("self-referencing jar") {
    // self-ref.jar's manifest lists itself on its Class-Path.
    def load() = indexResource("/self-ref.jar")
    val (index, err) = load()
    assert(index.getClassfile("A.class").isDefined)
    assert(err.startsWith("warning: classpath cycle detected"), err)
    assert(err.endsWith("self-ref.jar <- self-ref.jar\n"), err)
  }

  test("mutually-referencing jars") {
    // cycle-a -> cycle-b -> cycle-c -> cycle-b.
    def load() = indexResource("/cycle-a.jar")
    val (_, err) = load()
    assert(err.startsWith("warning: classpath cycle detected"), err)
    assert(err.endsWith("cycle-b.jar <- cycle-c.jar <- cycle-b.jar\n"), err)
  }

  test("shared (diamond) Class-Path reference") {
    // diamond-a -> {diamond-b, diamond-c}, diamond-b -> diamond-c: diamond-c is
    // shared by two paths but not part of a cycle.
    def load() = indexResource("/diamond-a.jar")
    val (index, err) = load()
    assert(index.getClassfile("A.class").isDefined)
    assert(err.isEmpty, err)
  }

  private val tmp = FunFixture[Path](
    _ => Files.createTempDirectory("classpath-index"),
    Files.walk(_).sorted(Comparator.reverseOrder[Path]()).forEach(x => Files.delete(x)),
  )

  // if each turn of a cycle adds one of these to a path, that path soon exceeds the system limit
  private val long = "x" * 200
  private val dots = "./" * 100

  private def write(path: Path): Path = {
    Files.createDirectories(path.getParent)
    Files.write(path, Array[Byte](1))
  }

  private def jar(path: Path, classPath: String = null)(names: String*): Path = {
    Files.createDirectories(path.getParent)
    val manifest = new Manifest
    val attributes = manifest.getMainAttributes
    attributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    if (null ne classPath) attributes.put(Attributes.Name.CLASS_PATH, classPath)
    val os = new JarOutputStream(Files.newOutputStream(path), manifest)
    try names.foreach(name => os.putNextEntry(new JarEntry(name)))
    finally os.close()
    path
  }

  /** The file of each name in the index, relative to `root`, and the warnings of the index. */
  private def index(root: Path, entries: Path*)(names: String*): (String, String) = {
    val errStream = new ByteArrayOutputStream()
    val reporter = Reporter().withSilentOut().withErr(new PrintStream(errStream))
    val index = ClasspathIndex(Classpath(entries.map(AbsolutePath(_)).toList), reporter = reporter)
    val found = names.map { name =>
      val file = index.getClassfile(name).fold("-") {
        case CompressedClassfile(_, zip) => zip.toString
        case UncompressedClassfile(_, path) => path.toString
      }
      s"$name: ${file.replace(s"$root${File.separator}", "").replace('\\', '/')}"
    }
    (found.mkString("\n"), errStream.toString())
  }

  private def warning(cycle: String): String =
    s"warning: classpath cycle detected in manifest Class-Path: $cycle\n"

  tmp.test("cycle of two jars without a reporter") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar")("A.class")
    jar(root.resolve("b.jar"), "a.jar")("B.class")
    val index = ClasspathIndex(Classpath(a))
    assert(index.getClassfile("A.class").isDefined)
    assert(index.getClassfile("B.class").isDefined)
  }

  tmp.test("cycle of three jars") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar")("A.class")
    jar(root.resolve("b.jar"), "c.jar")("B.class")
    jar(root.resolve("c.jar"), "a.jar")("C.class")
    val (_, err) = index(root, a)()
    assertNoDiff(err, warning("a.jar <- c.jar <- b.jar <- a.jar"))
  }

  tmp.test("jar with two links that each close a cycle") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")("A.class")
    jar(root.resolve("b.jar"), "a.jar")("B.class")
    jar(root.resolve("c.jar"), "a.jar")("C.class")
    val (found, err) = index(root, a)("A.class", "B.class", "C.class")
    assertNoDiff(
      found,
      """|A.class: a.jar
         |B.class: b.jar
         |C.class: c.jar
         |""".stripMargin,
    )
    assertNoDiff(err, warning("a.jar <- b.jar <- a.jar") + warning("a.jar <- c.jar <- a.jar"))
  }

  tmp.test("cycle of two jars spelled with `..`") { root =>
    val a = jar(root.resolve(s"lib$long/a.jar"), s"../app$long/b.jar")("A.class")
    jar(root.resolve(s"app$long/b.jar"), s"../lib$long/a.jar")("B.class")
    val (found, err) = index(root, a)("A.class", "B.class")
    assertNoDiff(
      found,
      s"""|A.class: lib$long/a.jar
          |B.class: lib$long/../app$long/b.jar
          |""".stripMargin,
    )
    assertNoDiff(err, warning("a.jar <- b.jar <- a.jar"))
  }

  tmp.test("links after the ones of a cycle spelled with `..`") { root =>
    val a = jar(root.resolve(s"lib$long/a.jar"), s"../app$long/b.jar c.jar")("A.class")
    jar(root.resolve(s"lib$long/c.jar"))("C.class", "X.class")
    jar(root.resolve(s"app$long/b.jar"), s"../lib$long/a.jar d.jar")("B.class")
    jar(root.resolve(s"app$long/d.jar"))("D.class", "X.class")
    val (found, _) = index(root, a)("C.class", "D.class", "X.class")
    /*
     * If the walk does not stop at the cycle, a path repeats the cycle, up to the system limit.
     * The jar whose X.class is in the index then depends on that limit.
     */
    val Array(c, d, x) = found.replaceAll(s"(lib$long/../app$long/../)+", "cycle/")
      .replaceAll("X.class: cycle/.*", "X.class: cycle/").split('\n')
    assertEquals(c, s"C.class: lib$long/c.jar")
    assertEquals(d, s"D.class: lib$long/../app$long/d.jar")
    assertEquals(x, s"X.class: lib$long/../app$long/d.jar")
  }

  tmp.test("cycle of two jars spelled with `./`") { root =>
    val a = jar(root.resolve("a.jar"), s"${dots}b.jar")("A.class")
    jar(root.resolve("b.jar"), s"${dots}a.jar")("B.class")
    val (found, err) = index(root, a)("A.class", "B.class")
    assertNoDiff(
      found,
      s"""|A.class: a.jar
          |B.class: ${dots}b.jar
          |""".stripMargin,
    )
    assertNoDiff(err, warning("a.jar <- b.jar <- a.jar"))
  }

  tmp.test("jar that links itself with `./`") { root =>
    val a = jar(root.resolve("a.jar"), s"${dots}a.jar")("A.class")
    val (found, err) = index(root, a)("A.class")
    assertNoDiff(found, "A.class: a.jar")
    assertNoDiff(err, warning("a.jar <- a.jar"))
  }

  tmp.test("two spellings of a link to a jar that links itself") { root =>
    val a = jar(root.resolve("lib/a.jar"), "b.jar ../lib/c.jar")("A.class")
    jar(root.resolve("lib/b.jar"), "c.jar")("B.class")
    jar(root.resolve("lib/c.jar"), "c.jar")("C.class")
    val (found, err) = index(root, a)("C.class")
    assertNoDiff(found, "C.class: lib/c.jar")
    assertNoDiff(err, warning("c.jar <- c.jar"))
  }

  tmp.test("two spellings of a jar that links itself") { root =>
    val a = jar(root.resolve("lib/a.jar"), "a.jar")("A.class")
    val (found, err) = index(root, a, root.resolve("lib/../lib/a.jar"))("A.class")
    assertNoDiff(found, "A.class: lib/a.jar")
    assertNoDiff(err, warning("a.jar <- a.jar"))
  }

  tmp.test("jar listed twice") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar")("A.class")
    jar(root.resolve("b.jar"), "b.jar")("B.class")
    val (found, err) = index(root, a, a)("A.class", "B.class")
    assertNoDiff(
      found,
      """|A.class: a.jar
         |B.class: b.jar
         |""".stripMargin,
    )
    assertNoDiff(err, warning("b.jar <- b.jar"))
  }

  tmp.test("symlink to a jar that links it") { root =>
    assume(!Properties.isWin, "Windows needs a privilege to create a symlink")
    val a = jar(root.resolve("lib/a.jar"), "b.jar")("A.class")
    jar(root.resolve("lib/b.jar"), "../app/a.jar")("B.class")
    jar(root.resolve("app/b.jar"))("C.class")
    Files.createSymbolicLink(root.resolve("app/a.jar"), a)
    val (found, err) = index(root, a)("A.class", "B.class", "C.class")
    assertNoDiff(
      found,
      """|A.class: lib/a.jar
         |B.class: lib/b.jar
         |C.class: lib/../app/b.jar
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("link through a symlinked directory and `..`") { root =>
    assume(!Properties.isWin, "Windows needs a privilege to create a symlink")
    val x = jar(root.resolve("app/lib/x.jar"), "../bin/a.jar")("X.class")
    jar(root.resolve("share/lib/x.jar"))("Y.class")
    jar(root.resolve("share/bin/a.jar"), "../lib/x.jar")("A.class")
    Files.createSymbolicLink(root.resolve("app/bin"), root.resolve("share/bin"))
    val (found, err) = index(root, x)("A.class", "X.class", "Y.class")
    assertNoDiff(
      found,
      """|A.class: app/lib/../bin/a.jar
         |X.class: app/lib/x.jar
         |Y.class: app/lib/../bin/../lib/x.jar
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("two links that each have a link, and a later jar") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")("A.class")
    jar(root.resolve("b.jar"), "d.jar")("B.class")
    jar(root.resolve("c.jar"), "e.jar")("X.class", "Y.class")
    jar(root.resolve("d.jar"))("X.class")
    jar(root.resolve("e.jar"))("Y.class", "Z.class")
    val f = jar(root.resolve("f.jar"))("Z.class")
    val (found, err) = index(root, a, f)("X.class", "Y.class", "Z.class")
    assertNoDiff(
      found,
      """|X.class: d.jar
         |Y.class: c.jar
         |Z.class: e.jar
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("two spaces between two links") { root =>
    val a = jar(root.resolve("lib/a.jar"), "b.jar  c.jar")("A.class")
    jar(root.resolve("lib/b.jar"))("B.class")
    jar(root.resolve("lib/c.jar"))("C.class")
    write(root.resolve("lib/D.class"))
    val (found, err) = index(root, a)("A.class", "B.class", "C.class", "D.class")
    assertNoDiff(
      found,
      """|A.class: lib/a.jar
         |B.class: lib/b.jar
         |C.class: lib/c.jar
         |D.class: -
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("empty Class-Path") { root =>
    val a = jar(root.resolve("lib/a.jar"), "")("A.class")
    write(root.resolve("lib/D.class"))
    val (found, err) = index(root, a)("A.class", "D.class")
    assertNoDiff(
      found,
      """|A.class: lib/a.jar
         |D.class: -
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("two spaces before a link") { root =>
    val a = jar(root.resolve("lib/a.jar"), "  b.jar")("A.class")
    jar(root.resolve("lib/b.jar"))("B.class")
    write(root.resolve("lib/D.class"))
    val (found, err) = index(root, a)("A.class", "B.class", "D.class")
    assertNoDiff(
      found,
      """|A.class: lib/a.jar
         |B.class: lib/b.jar
         |D.class: -
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("links `./` and `.`") { root =>
    val a = jar(root.resolve("app/a.jar"), "./")("A.class")
    write(root.resolve("app/C.class"))
    val b = jar(root.resolve("lib/b.jar"), ".")("B.class")
    write(root.resolve("lib/D.class"))
    val (found, err) = index(root, a, b)("C.class", "D.class")
    assertNoDiff(
      found,
      """|C.class: app/./C.class
         |D.class: lib/./D.class
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("link to a directory") { root =>
    val a = jar(root.resolve("a.jar"), "lib/ b.jar")("A.class")
    write(root.resolve("lib/D.class"))
    jar(root.resolve("b.jar"))("B.class")
    val (found, err) = index(root, a)("B.class", "D.class")
    assertNoDiff(
      found,
      """|B.class: b.jar
         |D.class: lib/D.class
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("link to a zip file without the extension .jar") { root =>
    val a = jar(root.resolve("a.jar"), "b.zip")("A.class")
    jar(root.resolve("b.zip"), "c.jar")("B.class")
    jar(root.resolve("c.jar"))("C.class")
    val (found, err) = index(root, a)("B.class", "C.class")
    assertNoDiff(
      found,
      """|B.class: b.zip
         |C.class: c.jar
         |""".stripMargin,
    )
    assertNoDiff(err, "")
  }

  tmp.test("link to a broken jar") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")("A.class")
    write(root.resolve("b.jar"))
    jar(root.resolve("c.jar"))("C.class")
    val (found, err) = index(root, a)("C.class")
    assertNoDiff(found, "C.class: c.jar")
    assertNoDiff(err, "")
  }

  tmp.test("manifest that does not parse") { root =>
    val a = root.resolve("a.jar")
    val os = new ZipOutputStream(Files.newOutputStream(a))
    try {
      os.putNextEntry(new ZipEntry(JarFile.MANIFEST_NAME))
      os.write("no colon\n".getBytes)
    } finally os.close()
    val thrown = intercept[IOException](ClasspathIndex(Classpath(a)))
    assertEquals(thrown.getClass.getName, "java.io.IOException")
  }

}
