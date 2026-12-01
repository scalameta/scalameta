package scala.meta.internal.io

import java.nio.file.Path
import java.util.jar.{Attributes, Manifest}

private[meta] object ManifestLinks {

  /**
   * The paths that the manifest of a jar links, resolved beside the jar.
   *
   * @param manifest
   *   null if the jar does not have one
   */
  def apply(jar: Path, manifest: Manifest): Iterator[Path] = {
    val classPath =
      if (null eq manifest) null else manifest.getMainAttributes.getValue(Attributes.Name.CLASS_PATH)
    if (null eq classPath) Iterator.empty
    else classPath.split(" ").iterator.filter(_.nonEmpty).map(jar.resolveSibling)
  }

}
