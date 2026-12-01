package scala.meta.internal.io

import scala.meta.io.AbsolutePath

import java.io.IOException
import java.nio.file.Path
import java.util.jar.Manifest

import scala.annotation.tailrec

/**
 * Visits a jar or a directory, and then, depth first, what the manifest of the jar links.
 *
 * @tparam A
 *   the type of the value that `visitJar` passes to the visits of the links
 */
private[meta] abstract class ManifestWalk[A] {

  import ManifestWalk.Entry

  protected def visitDir(dir: AbsolutePath, from: A): Unit

  /**
   * Visits a jar, and passes its manifest to `follow` while the jar is open. If there is no
   * manifest, the call is optional.
   *
   * @param follow
   *   visits the links of the manifest; the manifest can be null
   */
  protected def visitJar(jar: AbsolutePath, from: A)(follow: (Manifest, A) => Unit): Unit

  /**
   * Returns whether to visit a jar; an override can record the jar.
   *
   * @param path
   *   the path of the jar
   * @param chain
   *   the paths of the jars whose links led to this one, the nearest first
   */
  protected def enter(path: Entry, chain: List[Entry]): Boolean = null eq path.find(chain)

  final def walk(path: AbsolutePath, from: A): Unit = walk(path, from, Nil)

  private def walk(path: AbsolutePath, from: A, chain: List[Entry]): Unit =
    if (path.isFile) {
      val walked = new Entry(path.toNIO)
      if (enter(walked, chain)) visitJar(path, from) { (manifest, jar) =>
        val links = ManifestLinks(path.toNIO, manifest)
        if (links.nonEmpty) {
          val linkChain = walked :: chain
          links.foreach(x => walk(AbsolutePath(x), jar, linkChain))
        }
      }
    } else if (path.isDirectory) visitDir(path, from)

}

private[meta] object ManifestWalk {

  private[meta] class Entry(val path: Path) {

    /**
     * Returns the same path for every spelling of the jar's directory that the system can resolve.
     * A symlink to a jar has a path of its own, because `ManifestLinks` resolves the links beside
     * it.
     */
    private[meta] lazy val key: Path =
      try path.getParent.toRealPath().resolve(path.getFileName)
      catch { case _: IOException => path }

    @tailrec
    final def find(chain: List[Entry]): Entry = chain match {
      case head :: rest => if (key != head.key) find(rest) else head
      case _ => null
    }

  }

}
