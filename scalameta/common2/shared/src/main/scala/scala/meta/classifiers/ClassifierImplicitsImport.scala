package scala.meta
package classifiers

// TODO: drop with the deprecated implicits
/**
 * The deprecated implicits do not apply where `scala.meta.ClassifierImplicits._` is imported.
 */
final class ClassifierImplicitsImport private ()

object ClassifierImplicitsImport {
  private[meta] val instance = new ClassifierImplicitsImport
}
