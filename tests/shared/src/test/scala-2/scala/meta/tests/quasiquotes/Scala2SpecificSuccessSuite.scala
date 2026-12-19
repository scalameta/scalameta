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

}
