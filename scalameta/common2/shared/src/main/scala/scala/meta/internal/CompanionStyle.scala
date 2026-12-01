package scala.meta.internal

/** If a companion has the extensions that print a `T`, it also has a `CompanionStyle[T]`. */
final class CompanionStyle[T] private ()

object CompanionStyle {
  private[this] val Instance = new CompanionStyle[Any]
  private[meta] def apply[T](): CompanionStyle[T] = Instance.asInstanceOf[CompanionStyle[T]]
}
