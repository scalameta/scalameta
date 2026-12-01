package scala.meta.internal.semanticdb

import org.scalameta.collections.Conversions.*
import scala.meta.internal.io.{FileIO, ManifestLinks, PathIO}
import scala.meta.io.AbsolutePath

import java.io.InputStream
import java.nio.file.*
import java.util.jar.*

import scala.util.Try
import scala.util.control.NonFatal

class Locator(private val fn: Locator.Visitor) extends AnyVal {
  def apply(paths: List[Path]): Unit = paths.foreach(path => apply(path))

  def apply(path: Path): Unit = apply(path, Set.empty)

  // `jars` are the jars whose Class-Path led to `path`
  private def apply(path: Path, jars: Set[Path]): Unit = Try(
    // if missing or inaccessible, will throw
    Files.readAttributes(path, classOf[attribute.BasicFileAttributes]),
  ).foreach(attrs =>
    if (attrs.isDirectory) visitIter( // walk all files
      FileIO.listAllFilesRecursively(AbsolutePath(path)).iterator,
    )(_.toNIO, e => Files.newInputStream(e.toNIO))
    else if (path.toString.endsWith(PathIO.JarExtension)) visitJar(path, jars)
    else if (Locator.isSemantic(path)) visit(path, Files.newInputStream(path)),
  )

  private def visitJar(path: Path, jars: Set[Path]): Unit = {
    val jar =
      try new JarFile(path.toFile)
      catch { case ex if NonFatal(ex) => return }
    val manifest =
      try {
        visitIter(jar.entries().toScala)(x => Paths.get(x.getName), jar.getInputStream)
        try jar.getManifest
        catch { case ex if NonFatal(ex) => null }
      } finally jar.close()
    val jarPath = path.toAbsolutePath
    val links = ManifestLinks(jarPath, manifest)
    if (links.nonEmpty) {
      val ancestors = jars + jarPath.normalize
      links.foreach { link =>
        val resolved = link.normalize
        if (!ancestors.contains(resolved)) apply(resolved, ancestors)
      }
    }
  }

  private def visit(path: Path, stream: => InputStream): Unit = {
    val parse = () => {
      val is = stream
      try TextDocuments.parseFrom(is)
      finally is.close()
    }
    fn(path, parse)
  }

  private def visitIter[A](
      iter: Iterator[A],
  )(getPath: A => Path, getStream: A => InputStream): Unit = {
    val buf = Seq.newBuilder[(A, Path)]
    iter.foreach { elem =>
      val path = getPath(elem)
      if (Locator.isSemantic(path)) buf += elem -> path
    }
    // NOTE: nio.file.Path.compareTo is file system specific,
    // and the behavior is different on windows vs. unix
    buf.result().sortBy(_._2.toString.toLowerCase).foreach { case (elem, path) =>
      visit(path, getStream(elem))
    }
  }

}

object Locator {
  type Visitor = (Path, () => TextDocuments) => Unit

  def apply(paths: List[Path])(fn: Visitor): Unit = new Locator(fn).apply(paths)

  def apply(path: Path)(fn: Visitor): Unit = new Locator(fn).apply(path)

  private def isSemantic(path: Path): Boolean = path.toString.endsWith(".semanticdb")

}
