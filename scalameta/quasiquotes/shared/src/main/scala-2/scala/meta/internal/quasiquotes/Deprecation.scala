package scala.meta.internal.quasiquotes

// TODO: drop when the package objects do not extend `quasiquotes.Api`
object Deprecation {
  @deprecated("import scala.meta.QuasiquoteImplicits._", ">4.17.4")
  def quasiquoteWithoutImport(): Unit = ()
}
