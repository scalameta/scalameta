package scala.meta.tests

package quasiquotes

import scala.meta.*
import scala.meta.dialects.Scala3

class Scala2SpecificSuccessSuite extends TreeSuiteBase {

  test("a given: tokens") {
    assertTokensAsStructureLines(
      q"given x: Int = 1".tokens,
      """|BOF [0..0)
         |KwGiven [0..5)
         |Space [5..6)
         |Ident(x) [6..7)
         |Colon [7..8)
         |Space [8..9)
         |Ident(Int) [9..12)
         |Space [12..13)
         |Equals [13..14)
         |Space [14..15)
         |Constant.Int(1) [15..16)
         |EOF [16..16)
         |""".stripMargin,
    )
  }

  test("a given: dialect") {
    val tree = q"given x: Int = 1"
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("a pattern for the annotations of a method") {
    def load(tree: Tree) = tree match {
      case q"..@$annots def f = x" => annots.map(_.syntax)
      case _ => List("no match")
    }
    assertEquals(load(q"@a @b def f = x"), List("@a", "@b"))
    assertEquals(load(q"@a final def f = x"), List("no match"))
  }

}
