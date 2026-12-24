package scala.meta.tests

import scala.meta.*
import scala.meta.contrib.Implicits.*

import munit.FunSuite

/**
 * Deeply nested trees must not overflow the stack in any core tree algorithm. See
 * https://github.com/scalameta/scalameta/issues/2509.
 *
 * These cases assert the current behavior -- overflow -- and later commits make each algorithm
 * stack-safe and flip the assertions to expect success. `intercept`/`interceptMessage` use
 * `NonFatal`, which does not catch `StackOverflowError`, so the overflow cases use an explicit
 * `try`/`catch`.
 */
class StackSafetySuite extends FunSuite {

  private val depth = 20000

  test("deeply nested tree - structural equality") {
    val a = TestHelpers.deepTree(depth)
    val b = TestHelpers.deepTree(depth)
    def load() = a.isEqual(b)
    assert(load())
  }

  test("deeply nested tree - transform") {
    val tree = TestHelpers.deepTree(depth)
    // renaming the leaf must rebuild the whole spine without overflowing
    def load() = tree.transform { case Term.Name("x") => Term.Name("y") }
    val renamed = load()
    assert(renamed ne tree) // the spine was actually rebuilt
  }

  test("deeply nested tree - replaceSubtree") {
    val tree = TestHelpers.deepTree(depth)
    val transformer = new Transformer {
      override protected def replaceSubtree(node: Tree): Tree = node match {
        case Term.Name("x") => Term.Name("y")
        case _ => null
      }
    }
    // the leaf stops the walk, and the spine above it must still rebuild
    def load() = transformer.transform(tree)
    val renamed = load()
    assert(renamed ne tree)
  }

  // Unlike the others, this can't be captured upfront: before this fix its
  // failure is an OutOfMemoryError (the O(n^2) reparenting copies exhaust the
  // heap) that isn't cleanly catchable, so it is introduced as a positive test.
  test("deeply nested tree - transform then structural equality") {
    // EqualProps pattern: transform, then compare the outputs. The
    // outputs are lazily materialized; traversing them (as isEqual does) must
    // not overflow or blow up superlinearly.
    val tree = TestHelpers.deepTree(depth)
    val rename: PartialFunction[Tree, Tree] = { case Term.Name("f") => Term.Name("g") }
    def load() = (tree.transform(rename), tree.transform(rename))
    val (a, b) = load()
    assert(a.isEqual(b))
  }

  test("deeply nested tree - structure") {
    // build the structure Result rather than rendering it: a deep tree's
    // `.structure` string is O(depth^2) and would exhaust the heap. This
    // exercises the construction; the render is covered by the syntax case.
    val tree = TestHelpers.deepTree(depth)
    def load() = implicitly[Structure[Tree]].apply(tree)
    assert(!load().isEmpty)
  }

  private def nest(inner: Term => Term): Term = {
    var t: Term = Term.Name("x")
    var i = 0
    while (i < depth) {
      t = inner(t)
      i += 1
    }
    t
  }

  test("deeply nested tree - syntax of an apply chain") {
    val tree = nest(Term.Apply(_, Term.ArgClause(List(Lit.Int(1)))))
    def load() = tree.printSyntaxFor(scala.meta.dialects.Scala213)
    try {
      load()
      fail("expected a stack overflow")
    } catch { case _: StackOverflowError => }
  }

  test("deeply nested tree - syntax of an if in a then branch") {
    val tree = nest(Term.If(Term.Name("c"), _, Lit.Unit()))
    def load() = tree.printSyntaxFor(scala.meta.dialects.Scala213)
    try {
      load()
      fail("expected a stack overflow")
    } catch { case _: StackOverflowError => }
  }

  test("deeply nested tree - syntax of a left-nested infix") {
    val tree =
      nest(Term.ApplyInfix(_, Term.Name("+"), Type.ArgClause(Nil), Term.ArgClause(List(Lit.Int(1)))))
    def load() = tree.printSyntaxFor(scala.meta.dialects.Scala213)
    try {
      load()
      fail("expected a stack overflow")
    } catch { case _: StackOverflowError => }
  }

  test("deeply nested tree - syntax of a right-nested infix") {
    val tree = nest(t =>
      Term.ApplyInfix(Lit.Int(1), Term.Name("::"), Type.ArgClause(Nil), Term.ArgClause(List(t))),
    )
    def load() = tree.printSyntaxFor(scala.meta.dialects.Scala213)
    try {
      load()
      fail("expected a stack overflow")
    } catch { case _: StackOverflowError => }
  }

  test("deeply nested tree - syntax") {
    val tree = TestHelpers.deepTree(depth)
    def load() = tree.printSyntaxFor(scala.meta.dialects.Scala213)
    assert(load().endsWith(".f"))
  }

}
