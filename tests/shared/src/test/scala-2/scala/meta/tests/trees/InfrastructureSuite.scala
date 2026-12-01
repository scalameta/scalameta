package scala.meta.tests
package trees

import scala.meta.*

class InfrastructureSuite extends TreeSuiteBase {

  implicit val dialect: Dialect = dialects.Scala211

  test("become for Quasi-0") {
    val dialect = this.dialect.unquoteTerm(multiline = false)
    val q = "$hello".parseWith[Term](dialect).get.asInstanceOf[Term.Quasi]
    assertTree(q.become[Type])(Type.Quasi(0, tname("hello")))
    assertEquals(q.become[Type].pos.toString, """[0,6) in str($hello)""")
  }

  test("become for Quasi-1") {
    val dialect = this.dialect.unquoteTerm(multiline = false)
    val Term.Block(List(q: Stat.Quasi)) = "..$hello".parseWith[Stat](dialect).get
    assertTree(q.become[Type])(Type.Quasi(1, Type.Quasi(0, tname("hello"))))
    assertEquals(q.become[Type].pos.toString, """[0,8) in str(..$hello)""")
  }

  test("copy parent") {
    val tree = "foo.bar".parse[Term].get
    assertTree(tree)(tselect("foo", "bar"))
    val x1 = tree.asInstanceOf[Term.Select].name
    val x2 = x1.copy()
    assert(x1.parent.nonEmpty)
    assert(x2.parent.isEmpty)
  }

  test("copy pos") {
    val x1 = "foo".parse[Term].get.asInstanceOf[Term.Name]
    val x2 = x1.copy()
    assert(x1.pos != Position.None)
    assertEquals(x2.pos, Position.None)
  }

  test("copy tokens") {
    val x1 = "foo".parse[Term].get.asInstanceOf[Term.Name]
    val x2 = x1.copy()
    assertEquals(x1.tokens.nonEmpty, true)
    assertEquals(x2.tokenizeFor(implicitly[Dialect]).nonEmpty, true)
  }

}
