package scala.meta.internal

import java.io.*

package object cli {

  val devnull: PrintStream = {
    val os = new OutputStream {
      override def write(b: Int) = ()
    }
    new PrintStream(os)
  }

}
