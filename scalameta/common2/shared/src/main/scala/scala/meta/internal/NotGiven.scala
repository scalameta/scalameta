package scala.meta.internal

import scala.annotation.nowarn

/** The compiler finds an instance only where it does not find an implicit `A`. */
final class NotGiven[A] private ()

object NotGiven {
  private[this] val instance = new NotGiven[Any]

  @nowarn("cat=unused-params")
  implicit def notGiven[A, R](implicit search: Search[A, R], missing: R =:= Missing): NotGiven[A] =
    instance.asInstanceOf[NotGiven[A]]

  sealed trait Found
  sealed trait Missing

  /** `R` is `Found` where the compiler finds an implicit `A`, and `Missing` elsewhere. */
  final class Search[A, R] private ()

  trait SearchLowPriority {
    implicit def missing[A]: Search[A, Missing] = Search.of
  }

  @nowarn("cat=unused-params")
  object Search extends SearchLowPriority {
    private[this] val instance = new Search[Any, Any]
    private[NotGiven] def of[A, R]: Search[A, R] = instance.asInstanceOf[Search[A, R]]

    implicit def found[A](implicit a: A): Search[A, Found] = of
  }

}
