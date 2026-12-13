package scala.meta.internal.tokenizers

import scala.meta.Dialect
import scala.meta.internal.tokens.Chars

private[meta] object DialectFeatures {

  /**
   * The names before a feature, or before its sub-category. The path of a language import is a
   * suffix of it.
   */
  val Path: collection.IndexedSeq[String] = Array("_root_", "scala", "language")

  /** Whether `name` is a member of `language` that holds features of its own. */
  def isSubCategory(name: String): Boolean = name == "experimental" || name == "deprecated"

  /**
   * Returns the name of a feature as it follows `language.` in an import.
   * @param category
   *   the sub-category before the feature, or `null` if there is none
   */
  def featureName(category: String, name: String): String =
    if (category eq null) name else category + "." + name

  /** Returns `d` with the flags that `feature` turns on; `d` itself if it has them. */
  def enable(d: Dialect, feature: String): Dialect = feature match {
    case "experimental.pureFunctions" => d.withAllowPureFunctions(true)
    case "experimental.captureChecking" | "experimental.separationChecking" | "experimental.safe" =>
      d.withAllowCaptureChecking(true).withAllowPureFunctions(true)
    case "experimental.modularity" => d.withAllowTrackedParameters(true)
    case "experimental.dedentedStringLiterals" => d.withAllowDedentedStringLiterals(true)
    case "experimental.erasedDefinitions" => d.withAllowErasedDefs(true)
    case "experimental.fewerBraces" => d.withAllowFewerBraces(true)
    case "experimental.namedTuples" => d.withAllowNamedTuples(true)
    case _ => withSourceVersion(d, feature) // check if it refers to a scala version
  }

  /**
   * Returns the source version of `scalaVersion`, such as `3.6` for `3.6.2`; null if it has none.
   */
  def sourceVersion(scalaVersion: String): String = {
    val dot = scalaVersion.indexOf('.', Scala3Prefix.length)
    val end = if (dot < 0) scalaVersion.length else dot
    if (scala3Minor(scalaVersion, end) < 0) null else scalaVersion.substring(0, end)
  }

  private final val Future = "future"
  private final val Scala3Prefix = "3."
  private final val MigrationSuffix = "-migration"

  private def withSourceVersion(d: Dialect, name: String): Dialect = {
    val migration = name.endsWith(MigrationSuffix)
    val minor =
      scala3Minor(name, if (migration) name.length - MigrationSuffix.length else name.length)
    withSourceVersion(d, minor, migration)
  }

  private def withSourceVersion(d: Dialect, minor: Int, migration: Boolean): Dialect =
    if (minor < 3) d else withSourceVersion3(d.withAllowFewerBraces(true), minor, migration)

  private def withSourceVersion3(d: Dialect, minor: Int, migration: Boolean): Dialect =
    if (minor < 6) d
    else {
      val dn = d.withAllowImprovedTypeClassesSyntax(true).withAllowParamClauseInterleaving(true)
      withSourceVersion6(dn, minor, migration)
    }

  private def withSourceVersion6(d: Dialect, minor: Int, migration: Boolean): Dialect =
    if (minor < 7) d else withSourceVersion7(d, migration)

  private def withSourceVersion7(d: Dialect, migration: Boolean): Dialect =
    // a `-migration` version keeps `o g (x = 1)` a named argument in dotty
    if (migration) d else d.withAllowNamedTuples(true)

  private def scala3Minor(name: String, end: Int): Int =
    if (name.startsWith(Scala3Prefix)) parseInt(name, Scala3Prefix.length, end)
    else if (end == Future.length && name.startsWith(Future)) Int.MaxValue
    else -1

  // TODO: Integer.parseInt with range not available in JDK8
  private def parseInt(name: String, beg: Int, end: Int): Int = {
    if (beg >= end) return -1
    var res = 0
    var i = beg
    while (i < end) {
      val digit = Chars.digit2int(name.charAt(i), 10)
      if (digit < 0) return -1
      res = res * 10 + digit
      i += 1
    }
    res
  }

}
