package scala.meta.internal

/** If a companion has the extension `is` of `T`, it also has a `CompanionClassifiable[T]`. */
final class CompanionClassifiable[T] private ()

object CompanionClassifiable {
  private[this] val Instance = new CompanionClassifiable[Any]
  private[meta] def apply[T](): CompanionClassifiable[T] = Instance
    .asInstanceOf[CompanionClassifiable[T]]
}
