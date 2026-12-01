package scala.meta
package internal
package tokens

import scala.collection as sc

object ScalaCompat {
  type IndexedSeqOptimized[+A] = sc.IndexedSeqOptimized[A, sc.immutable.IndexedSeq[A]]
}
