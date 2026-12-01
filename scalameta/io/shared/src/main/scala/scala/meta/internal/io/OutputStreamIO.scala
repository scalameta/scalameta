package scala.meta.internal.io

import java.io.*

trait OutputStreamIO[A] {
  def write(obj: A, os: OutputStream): Unit
}
