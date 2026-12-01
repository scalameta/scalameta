package scala.meta
package prettyprinters

// TODO: drop with the deprecated implicits
/**
 * The deprecated implicits do not apply where `scala.meta.PrettyprinterImplicits._` is imported.
 */
final class PrettyprinterImplicitsImport private ()

object PrettyprinterImplicitsImport {
  private[meta] val instance = new PrettyprinterImplicitsImport
}
