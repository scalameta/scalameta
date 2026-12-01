package scala.meta
package tokens

import scala.annotation.nowarn
import scala.language.implicitConversions

private[meta] trait Api {
  type TokenClassifier[T] = classifiers.Classifier[Token, T]
}

// TODO: drop with the classes of its implicits in a release that breaks binary compatibility
private[meta] trait DeprecatedApi {

  @deprecated("import scala.meta.TokenImplicits._", ">4.17.4") @nowarn("cat=unused-params")
  implicit def StringExtensionsDeprecated(self: String)(implicit
      notImported: internal.NotGiven[TokenImplicitsImport],
  ): tokens.StringExtensions = new tokens.StringExtensions(self)

}

// TODO: drop with the deprecated implicits
/**
 * The deprecated implicit does not apply where `scala.meta.TokenImplicits._` is imported.
 */
final class TokenImplicitsImport private ()

object TokenImplicitsImport {
  private[meta] val instance = new TokenImplicitsImport
}
