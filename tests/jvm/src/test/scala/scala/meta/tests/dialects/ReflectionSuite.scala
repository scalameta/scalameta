package scala.meta.tests
package dialects

import scala.meta.Dialect

import scala.meta as m

import munit.*

class ReflectionSuite extends FunSuite {

  test("Dialect.standards") {
    val dialects = scala.meta.dialects.`package`
    def isDialectGetter(m: java.lang.reflect.Method) = m.getParameterTypes.isEmpty &&
      m.getReturnType == classOf[Dialect]
    val dialectGetters = dialects.getClass.getDeclaredMethods.filter(isDialectGetter)
    val aliases = Set("Scala" -> m.dialects.Scala, "Sbt" -> m.dialects.Sbt)
    val reflectiveStandards = dialectGetters
      .map(m => (m.getName, m.invoke(dialects).asInstanceOf[Dialect]))
    val mismatch = reflectiveStandards.toSet -- Dialect.standards.toSet -- aliases
    assertEquals(mismatch, Set.empty[(String, Dialect)])
  }

  test("Dialect setters: the value a dialect has") {
    val unimplemented =
      Set("withAllowMultilinePrograms", "withAllowPatUnquotes", "withAllowTermUnquotes")
    val withoutGetter = Set("withAllowTypeParamUnderscore")
    val setters = classOf[Dialect].getMethods.filter(m =>
      m.getName.startsWith("with") && !unimplemented(m.getName) && !withoutGetter(m.getName) &&
        m.getParameterTypes.sameElements(Array[Class[?]](java.lang.Boolean.TYPE)),
    )
    def getterName(setter: String) = {
      val name = setter.stripPrefix("with")
      name.take(1).toLowerCase + name.drop(1)
    }
    val copied = for {
      (name, dialect) <- Dialect.standards.toList
      setter <- setters
      getter = classOf[Dialect].getMethod(getterName(setter.getName))
      if setter.invoke(dialect, getter.invoke(dialect)) ne dialect
    } yield s"$name.${setter.getName}"
    assertNotEquals(setters.toList, Nil)
    assertEquals(copied, Nil)
  }

}
