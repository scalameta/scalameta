package scala.meta.tests.io

import scala.meta.internal.IoImplicits.*
import scala.meta.internal.io.ClasspathFile
import scala.meta.io.{AbsolutePath, Classpath}

import java.io.{File, IOException}
import java.nio.file.{FileSystem, Files}
import java.util.jar.*
import java.util.zip.{ZipEntry, ZipOutputStream}

import scala.collection.mutable
import scala.util.Properties

import munit.FunSuite

class ClasspathSuite extends FunSuite {

  private val tmp = FunFixture[AbsolutePath](_ => TestTree.mkdtemp(), TestTree.delete)

  private val maxVisits = 5

  private def mkdirs(path: AbsolutePath): AbsolutePath = {
    Files.createDirectories(path.toNIO)
    path
  }

  private def write(path: AbsolutePath, text: String): AbsolutePath = {
    mkdirs(path.parent)
    Files.write(path.toNIO, text.getBytes)
    path
  }

  private def jar(path: AbsolutePath, classPath: String = null): AbsolutePath = {
    mkdirs(path.parent)
    val manifest = new Manifest
    val attributes = manifest.getMainAttributes
    attributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    if (null ne classPath) attributes.put(Attributes.Name.CLASS_PATH, classPath)
    new JarOutputStream(Files.newOutputStream(path.toNIO), manifest).close()
    path
  }

  /** The text, in which each path below `root` is relative to it. */
  private def relative(root: AbsolutePath, text: Any): String = text.toString
    .replace(s"$root${File.separator}", "").replace('\\', '/')

  /** Lists the paths that `foreach` visits, up to the limit, and then the exception, if any. */
  private def visits(root: AbsolutePath, entries: AbsolutePath*): String = {
    val out = mutable.ArrayBuffer.empty[String]
    try Classpath(entries.toList).foreach { file =>
        if (out.length == maxVisits) throw new RuntimeException("too many visits")
        out += relative(root, file.pathOnDisk)
      }
    catch {
      case e: IOException => out += s"throws ${e.getClass.getSimpleName}"
      case e: RuntimeException => out += s"throws ${relative(root, e.getMessage)}"
    }
    out.mkString("\n")
  }

  tmp.test("jar that links itself") { root =>
    val a = jar(root.resolve("a.jar"), "a.jar")
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |a.jar
         |a.jar
         |a.jar
         |a.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("cycle of two jars") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar")
    jar(root.resolve("b.jar"), "a.jar")
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |b.jar
         |a.jar
         |b.jar
         |a.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("jar that links a cycle of two jars") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar")
    jar(root.resolve("b.jar"), "c.jar")
    jar(root.resolve("c.jar"), "b.jar")
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |b.jar
         |c.jar
         |b.jar
         |c.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("jar with two links that each close a cycle") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")
    jar(root.resolve("b.jar"), "a.jar")
    jar(root.resolve("c.jar"), "a.jar")
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |b.jar
         |a.jar
         |b.jar
         |a.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("cycle of two jars spelled with `..`") { root =>
    val a = jar(root.resolve("lib/a.jar"), "../app/b.jar")
    jar(root.resolve("app/b.jar"), "../lib/a.jar")
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib/../app/b.jar
         |lib/../app/../lib/a.jar
         |lib/../app/../lib/../app/b.jar
         |lib/../app/../lib/../app/../lib/a.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("cycle of two jars spelled with `./`") { root =>
    val a = jar(root.resolve("a.jar"), "./b.jar")
    jar(root.resolve("b.jar"), "./a.jar")
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |./b.jar
         |././a.jar
         |./././b.jar
         |././././a.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("jar that links itself with `./`") { root =>
    val a = jar(root.resolve("a.jar"), "./a.jar")
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |./a.jar
         |././a.jar
         |./././a.jar
         |././././a.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("two spellings of a link to a jar that links itself") { root =>
    val a = jar(root.resolve("lib/a.jar"), "b.jar ../lib/c.jar")
    jar(root.resolve("lib/b.jar"), "c.jar")
    jar(root.resolve("lib/c.jar"), "c.jar")
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib/b.jar
         |lib/c.jar
         |lib/c.jar
         |lib/c.jar
         |throws too many visits
         |""".stripMargin,
    )
  }

  tmp.test("jar that two jars link") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")
    jar(root.resolve("b.jar"), "d.jar")
    jar(root.resolve("c.jar"), "d.jar")
    jar(root.resolve("d.jar"))
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |b.jar
         |d.jar
         |c.jar
         |d.jar
         |""".stripMargin,
    )
  }

  tmp.test("jar on the classpath and linked through `..`") { root =>
    val x = jar(root.resolve("lib/x.jar"))
    val a = jar(root.resolve("app/a.jar"), "../lib/x.jar")
    assertNoDiff(
      visits(root, x, a),
      """|lib/x.jar
         |app/a.jar
         |app/../lib/x.jar
         |""".stripMargin,
    )
  }

  tmp.test("symlink to a jar that links it") { root =>
    assume(!Properties.isWin, "Windows needs a privilege to create a symlink")
    val a = jar(root.resolve("lib/a.jar"), "b.jar")
    jar(root.resolve("lib/b.jar"), "../app/a.jar")
    jar(root.resolve("app/b.jar"))
    TestTree.symlink(root.resolve("app/a.jar"), a)
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib/b.jar
         |lib/../app/a.jar
         |lib/../app/b.jar
         |""".stripMargin,
    )
  }

  tmp.test("link through a symlinked directory and `..`") { root =>
    assume(!Properties.isWin, "Windows needs a privilege to create a symlink")
    val x = jar(root.resolve("app/lib/x.jar"), "../bin/a.jar")
    jar(root.resolve("share/lib/x.jar"))
    jar(root.resolve("share/bin/a.jar"), "../lib/x.jar")
    TestTree.symlink(root.resolve("app/bin"), root.resolve("share/bin"))
    assertNoDiff(
      visits(root, x),
      """|app/lib/x.jar
         |app/lib/../bin/a.jar
         |app/lib/../bin/../lib/x.jar
         |""".stripMargin,
    )
  }

  tmp.test("two spaces between two links") { root =>
    val a = jar(root.resolve("lib/a.jar"), "b.jar  c.jar")
    jar(root.resolve("lib/b.jar"))
    jar(root.resolve("lib/c.jar"))
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib/b.jar
         |lib
         |lib/c.jar
         |""".stripMargin,
    )
  }

  tmp.test("empty Class-Path") { root =>
    val a = jar(root.resolve("lib/a.jar"), "")
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib
         |""".stripMargin,
    )
  }

  tmp.test("two spaces before a link") { root =>
    val a = jar(root.resolve("lib/a.jar"), "  b.jar")
    jar(root.resolve("lib/b.jar"))
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib
         |lib
         |lib/b.jar
         |""".stripMargin,
    )
  }

  tmp.test("links `./` and `.`") { root =>
    val a = jar(root.resolve("lib/a.jar"), "./ .")
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib/.
         |lib/.
         |""".stripMargin,
    )
  }

  tmp.test("two spaces after a link") { root =>
    val a = jar(root.resolve("lib/a.jar"), "b.jar  ")
    jar(root.resolve("lib/b.jar"))
    assertNoDiff(
      visits(root, a),
      """|lib/a.jar
         |lib/b.jar
         |""".stripMargin,
    )
  }

  tmp.test("link to a directory") { root =>
    val a = jar(root.resolve("a.jar"), "lib/ b.jar")
    mkdirs(root.resolve("lib"))
    jar(root.resolve("b.jar"))
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |lib
         |b.jar
         |""".stripMargin,
    )
  }

  tmp.test("link that does not exist") { root =>
    val a = jar(root.resolve("a.jar"), "missing.jar b.jar")
    jar(root.resolve("b.jar"))
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |b.jar
         |""".stripMargin,
    )
  }

  tmp.test("link to a zip file without the extension .jar") { root =>
    val a = jar(root.resolve("a.jar"), "b.zip c.jar")
    jar(root.resolve("b.zip"))
    jar(root.resolve("c.jar"))
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |throws Expected jar file, obtained b.zip
         |""".stripMargin,
    )
  }

  tmp.test("link to a broken jar") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")
    write(root.resolve("b.jar"), "not a zip")
    jar(root.resolve("c.jar"))
    assertNoDiff(
      visits(root, a),
      """|a.jar
         |throws ZipException
         |""".stripMargin,
    )
  }

  tmp.test("manifest that does not parse") { root =>
    val a = root.resolve("a.jar")
    val os = new ZipOutputStream(Files.newOutputStream(a.toNIO))
    try {
      os.putNextEntry(new ZipEntry(JarFile.MANIFEST_NAME))
      os.write("no colon\n".getBytes)
    } finally os.close()
    val b = jar(root.resolve("b.jar"))
    assertNoDiff(
      visits(root, a, b),
      """|a.jar
         |throws IOException
         |""".stripMargin,
    )
  }

  tmp.test("link that is an absolute path") { root =>
    val b = jar(root.resolve("lib/b.jar"))
    val a = jar(root.resolve("app/a.jar"), b.toString)
    assertNoDiff(
      visits(root, a),
      """|app/a.jar
         |lib/b.jar
         |""".stripMargin,
    )
  }

  tmp.test("manifests of the linking jars, read in a visit") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar")
    jar(root.resolve("b.jar"), "c.jar lib")
    jar(root.resolve("c.jar"))
    mkdirs(root.resolve("lib"))
    def links(jar: ClasspathFile): String = jar.path.toManifest
      .map(_.getMainAttributes.getValue(Attributes.Name.CLASS_PATH)).orNull
    def show(file: ClasspathFile): String = {
      val jar = file.enclosingJar.fold("-")(relative(root, _))
      val linked = file.enclosingManifestJar.fold("")(x => s", from [${links(x)}] of ${show(x)}")
      s"${relative(root, file.pathOnDisk)} in $jar$linked"
    }
    val out = List.newBuilder[String]
    val systems = mutable.LinkedHashSet.empty[FileSystem]
    Classpath(a).foreach { file =>
      out += show(file)
      systems += file.path.toNIO.getFileSystem
    }
    assertNoDiff(
      out.result().mkString("\n"),
      """|a.jar in a.jar
         |b.jar in b.jar, from [b.jar] of a.jar in a.jar
         |c.jar in c.jar, from [c.jar lib] of b.jar in b.jar, from [b.jar] of a.jar in a.jar
         |lib in -, from [c.jar lib] of b.jar in b.jar, from [b.jar] of a.jar in a.jar
         |""".stripMargin,
    )
    // the last one is the default file system
    assertEquals(systems.toList.map(_.isOpen), List(false, false, false, true))
  }

  tmp.test("visitor that throws in a linked jar") { root =>
    val a = jar(root.resolve("a.jar"), "b.jar c.jar")
    jar(root.resolve("b.jar"))
    jar(root.resolve("c.jar"))
    val systems = List.newBuilder[FileSystem]
    val thrown = new Exception
    val caught = intercept[Exception](Classpath(a).foreach { file =>
      systems += file.path.toNIO.getFileSystem
      if (file.enclosingManifestJar.isDefined) throw thrown
    })
    assert(caught eq thrown)
    assertEquals(systems.result().map(_.isOpen), List(false, false))
  }

}
