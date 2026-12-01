package scala.meta.internal

import scala.meta.internal.io.*
import scala.meta.io.{AbsolutePath, Classpath}

import java.nio.file.{FileVisitor, Files, Path}
import java.util.jar.Manifest

import scala.io.Codec

object IoImplicits {

  implicit class XtensionClasspath(private val cp: Classpath) extends AnyVal {

    def visit(getVisitor: AbsolutePath => FileVisitor[Path]): Unit = cp.foreach { root =>
      val visitor = getVisitor(root.path)
      Files.walkFileTree(root.path.toNIO, visitor)
    }

    def foreach(fn: ClasspathFile => Unit): Unit = {
      val walk = new ClasspathWalk(fn)
      cp.entries.foreach(walk.walk(_, None))
    }

  }

  implicit class XtensionAbsolutePathManifest(private val root: AbsolutePath) extends AnyVal {

    def toManifest: Option[Manifest] = {
      val manifestPath = root.resolve("META-INF/MANIFEST.MF")
      if (manifestPath.isFile) {
        val in = Files.newInputStream(manifestPath.toNIO)
        try Some(new Manifest(in))
        finally in.close()
      } else None
    }

  }

  implicit class XtensionNioPath(private val path: Path) extends AnyVal {

    def exists: Boolean = FileIO.exists(path)
    def isDirectory: Boolean = FileIO.isDirectory(path)
    def isRegularFile: Boolean = FileIO.isRegularFile(path)
    def isRegularFileNoLinks: Boolean = FileIO.isRegularFileNoLinks(path)
    def findFiles: Seq[Path] = FileIO.findFiles(path)
    def readFile(implicit codec: Codec): String = FileIO.readFile(path)
    def writeFile(content: String)(implicit codec: Codec): Unit = FileIO.writeFile(path, content)
    def delete(): Unit = FileIO.delete(path)
    def mkdir(): Unit = FileIO.mkdir(path)
    def mkdirs(): Unit = FileIO.mkdirs(path)

  }

  private final class ClasspathWalk(fn: ClasspathFile => Unit)
      extends ManifestWalk[Option[ClasspathFile]] {

    override protected def visitDir(dir: AbsolutePath, manifestJar: Option[ClasspathFile]): Unit =
      fn(ClasspathFile(dir, None, manifestJar))

    override protected def visitJar(jar: AbsolutePath, manifestJar: Option[ClasspathFile])(
        follow: (Manifest, Option[ClasspathFile]) => Unit,
    ): Unit = PathIO.fileExtension(jar.toNIO) match {
      case PathIO.JarExtension => FileIO
          .withJarFileSystem(jar, create = false, close = true) { root =>
            val classpathFile =
              ClasspathFile(root, enclosingJar = Some(jar), enclosingManifestJar = manifestJar)
            fn(classpathFile)
            root.toManifest.foreach(follow(_, Some(classpathFile)))
          }
      case _ => sys.error(s"Expected jar file, obtained $jar")
    }

  }

}
