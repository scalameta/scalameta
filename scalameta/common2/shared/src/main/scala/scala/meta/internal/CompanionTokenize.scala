package scala.meta.internal

// TODO: drop with the deprecated implicits
/** If a companion has the extension `tokenize` of `T`, it also has a `CompanionTokenize[T]`. */
final class CompanionTokenize[T] private ()

object CompanionTokenize {
  private[this] val Instance = new CompanionTokenize[Any]
  private[meta] def apply[T](): CompanionTokenize[T] = Instance.asInstanceOf[CompanionTokenize[T]]
}
