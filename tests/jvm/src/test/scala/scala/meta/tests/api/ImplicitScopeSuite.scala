package scala.meta.tests.api

import scala.meta.tests.BuildInfo

import scala.concurrent.duration.Duration

import munit.{FunSuite, Location}

/**
 * Pins how a client's call of each extension compiles in each import style. A line of an
 * expectation is `<style> <binary version>: <outcome>`.
 */
class ImplicitScopeSuite extends FunSuite {

  import ImplicitScopeSuite.*

  // the first test compiles every cell
  override val munitTimeout: Duration = Duration(5, "min")

  private val rows = List.newBuilder[Row]

  private lazy val outcomes: Map[Row, List[Outcome]] = {
    val all = rows.result()
    val byStyle = Styles.flatMap(style => compileStyle(style, all))
    byStyle.groupBy(_.row).map { case (row, outcomes) => row -> outcomes.map(_.outcome) }
  }

  private def check(row: Row)(expected: String)(implicit loc: Location): Unit = {
    rows += row
    test(row.title) {
      val obtained = outcomes(row)
      val clue = obtained.flatMap(o => o.messages.map(m => s"${o.style}: $m")).mkString("\n")
      val version = BuildInfo.scalaBinaryVersion
      val lines = expected.linesIterator.flatMap { line =>
        val (key, outcome) = line.splitAt(line.indexOf(": "))
        val (style, keyVersion) = key.splitAt(key.indexOf(' '))
        if (keyVersion.trim == version) Some(style + outcome) else None
      }
      assertEquals(
        obtained.map(o => s"${o.style}: ${o.line}").mkString("\n"),
        lines.mkString("\n"),
        clue,
      )
    }
  }

  check(Row(
    s"(??? : $M.Tree).is[$M.Term]",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok).is[$Tok.Ident]",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok.Ident).is[$Tok.Comma]",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.XtensionClassifiable
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : Option[$M.Tree]).is[$M.Term]",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : Option[$Tok]).is[$Tok.Ident]",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.XtensionOptionClassifiable
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionOptionClassifiable; type Boolean; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).show[$M.prettyprinters.Structure]",
    List("XtensionShow"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.XtensionShow
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionShow; type String; unused scala.meta.PrettyprinterImplicits._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree.Block).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Term.Name).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok.Ident).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.tokens.Tokens).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionSyntax; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.tokens.Tokens).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : Option[$M.Term.Name]).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._"""
      .stripMargin
  }

  check(Row(
    s"(??? : List[$M.Tree]).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._"""
      .stripMargin
  }

  check(Row(
    // with default arguments, scala 3.3 does not report an unused import of the extension class
    s"(??? : $M.Tree).reprint(false, false)",
    List("XtensionReprint"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.XtensionReprint
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionReprint; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.inputs.Input).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._
       |meta_and_sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.inputs.Input).tokenizeWith($M.dialects.Scala213)",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._
       |meta_and_sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.inputs.Input.VirtualFile).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._
       |meta_and_sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.tokens.Tokens).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : List[$Tok]).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : List[$Tok]).parse[$M.Term]",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputLikeDeprecated; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputLikeDeprecated; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : List[$Tok]).tokenize",
    List("XtensionDialectApply", "XtensionTokenizeDialectInput"),
    Some("tokenizers"),
    view = true,
    next = Some("XtensionTokenizeDialectInput"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; prefix XtensionDialectApply, XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub2 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionParsersDialectInput.apply
       |sub2 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionParsersDialectInput.apply
       |sub2 3: error
       |member2 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member2 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member2 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member3 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member3 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member3 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : List[$Tok]).parse[$M.Term]",
    List("XtensionDialectApply", "XtensionParseDialectInput"),
    Some("parsers"),
    view = true,
    next = Some("XtensionParseDialectInput"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionDialectApply, XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |member 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |sub2 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionTokenizersDialectApply.apply
       |sub2 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionTokenizersDialectApply.apply
       |sub2 3: error
       |member2 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member2 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member2 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |member3 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member3 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member3 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse"""
      .stripMargin
  }

  check(Row(
    s"{ implicitly[$M.common.Convert[List[$Tok], $M.inputs.Input]]; () }",
    List("tokens.Tokens.listTokenToInput"),
    Some("tokens"),
  )) {
    """|none 2.12: ok; type Unit
       |none 2.13: ok; type Unit
       |none 3: ok; type Unit
       |meta 2.12: ok; type Unit; unused scala.meta._
       |meta 2.13: ok; type Unit; unused scala.meta._
       |meta 3: ok; type Unit
       |member 2.12: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput
       |member 2.13: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |member 3: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub 2.12: ok; type Unit; unused scala.meta.tokens._
       |sub 2.13: ok; type Unit; unused scala.meta.tokens._
       |sub 3: ok; type Unit; unused scala.meta.tokens._
       |meta_and_tok 2.12: ok; type Unit; unused scala.meta._
       |meta_and_tok 2.13: ok; type Unit; unused scala.meta._
       |meta_and_tok 3: ok; type Unit
       |meta_in_tok 2.12: ok; type Unit; unused scala.meta._
       |meta_in_tok 2.13: ok; type Unit; unused scala.meta._
       |meta_in_tok 3: ok; type Unit
       |member_in_tok 2.12: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput
       |member_in_tok 2.13: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |member_in_tok 3: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput
       |member_and_tok 2.12: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput
       |member_and_tok 2.13: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |member_and_tok 3: ok; type Unit; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_tok 2.12: ok; type Unit; unused scala.meta.tokens._
       |sub_in_tok 2.13: ok; type Unit; unused scala.meta.tokens._
       |sub_in_tok 3: ok; type Unit; unused scala.meta.tokens._
       |meta_and_sub 2.12: ok; type Unit; unused scala.meta._, scala.meta.tokens._
       |meta_and_sub 2.13: ok; type Unit; unused scala.meta._, scala.meta.tokens._
       |meta_and_sub 3: ok; type Unit; unused scala.meta.tokens._""".stripMargin
  }

  check(Row(
    s"(??? : $M.AbsolutePath).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputLikeDeprecated; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; prefix XtensionTokenizeInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; prefix XtensionTokenizeInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike; prefix XtensionTokenizeInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLikeDeprecated; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"{ import $M.tokens.Tokens.listTokenToInput; (??? : List[$Tok]).tokenize }",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.XtensionTokenizeInputLike, scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokens.Tokens.listTokenToInput"""
      .stripMargin
  }

  check(Row(
    s"{ import $M.tokens.Tokens.listTokenToInput; (??? : List[$Tok]).parse[$M.Term] }",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike, scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike, scala.meta.tokens.Tokens.listTokenToInput; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike, scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike, scala.meta.tokens.Tokens.listTokenToInput; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike, scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike, scala.meta.tokens.Tokens.listTokenToInput; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._, scala.meta.tokens.Tokens.listTokenToInput; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._, scala.meta.tokens.Tokens.listTokenToInput; deprecated ?
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.tokens.Tokens.listTokenToInput"""
      .stripMargin
  }

  check(Row(
    s"(??? : java.io.File).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : Array[Char]).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : java.io.FileInputStream).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"(??? : java.nio.file.Path).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s""""".tokenize""",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.Dialect), (??? : $M.inputs.Input)).tokenize",
    List("XtensionTokenizeDialectInput"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |none 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |obj 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |obj 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_and_obj 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_and_meta 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |meta_in_obj 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_in_meta 3: ok; pick scala.meta.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_and_obj 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_and_obj 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_and_obj 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_and_sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_and_sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_in_obj 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_in_obj 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |sub_in_obj 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_in_sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_in_sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize
       |obj_in_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeDialectInput.tokenize"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.inputs.Input), (??? : $M.Dialect)).tokenize",
    List("XtensionTokenizeInputDialect"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputDialect; deprecated XtensionTokenizeInputDialect.tokenize
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputDialect; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |obj 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |obj 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; prefix XtensionTokenizeInputDialect; deprecated XtensionTokenizeInputDialect.tokenize
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_and_obj 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_and_meta 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |meta_in_obj 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_in_meta 3: ok; pick scala.meta.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_and_obj 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_and_obj 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_and_obj 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_and_sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_and_sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_in_obj 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_in_obj 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |sub_in_obj 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_in_sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_in_sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize
       |obj_in_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputDialect; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionTokenizeInputDialect.tokenize"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.Dialect), (??? : $M.tokens.Tokens)).tokenize",
    List("XtensionDialectTokensSyntax"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |none 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_obj 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_and_meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_in_obj 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_in_meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_and_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_and_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.TokenizerImplicits._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_and_obj 3: error
       |obj_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._, scala.meta.tokenizers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_and_sub 3: error
       |sub_in_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_in_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._, scala.meta.TokenizerImplicits._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |sub_in_obj 3: error
       |obj_in_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_in_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.TokenizerImplicits._, scala.meta.tokenizers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize
       |obj_in_sub 3: error""".stripMargin
  }

  check(Row(
    s"""$M.dialects.Scala213("")""",
    List("XtensionDialectApply"),
    Some("tokenizers"),
    view = true,
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); prefix XtensionDialectApply; deprecated XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub2 2.12: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub2 2.13: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub2 3: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |member2 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |member2 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |member2 3: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |member3 2.12: ok; pick scala.meta.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |member3 2.13: ok; pick scala.meta.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |member3 3: ok; pick scala.meta.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); unused scala.meta.tokenizers._; deprecated XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); unused scala.meta.tokenizers._; deprecated XtensionDialectApply.apply"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $M.Tree)",
    List("XtensionDialectApply"),
    Some("parsers"),
    view = true,
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); prefix XtensionDialectApply; deprecated XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |sub2 2.12: error
       |sub2 2.13: error
       |sub2 3: error
       |member2 2.12: error
       |member2 2.13: error
       |member2 3: error
       |member3 2.12: error
       |member3 2.13: error
       |member3 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); deprecated XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); unused scala.meta.parsers._; deprecated XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.Tree); unused scala.meta.parsers._; deprecated XtensionDialectApply.apply"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $M.tokens.Tokens)",
    List("XtensionDialectApply"),
    Some("parsers"),
    view = true,
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); prefix XtensionDialectApply; deprecated XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub 3: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |sub2 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub2 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |sub2 3: ok; pick scala.meta.tokenizers.XtensionTokenizersDialectApply; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionTokenizersDialectApply.apply
       |member2 2.12: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |member2 2.13: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |member2 3: ok; pick scala.meta.parsers.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |member3 2.12: ok; pick scala.meta.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |member3 2.13: ok; pick scala.meta.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |member3 3: ok; pick scala.meta.XtensionParsersDialectInput; type (scala.meta.Dialect, scala.meta.inputs.Input); deprecated XtensionParsersDialectInput.apply
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); deprecated XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); unused scala.meta.parsers._; deprecated XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectApply; type (scala.meta.Dialect, scala.meta.tokens.Tokens); unused scala.meta.parsers._; deprecated XtensionDialectApply.apply"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $M.Tree).syntax",
    List("XtensionDialectApply", "XtensionDialectTreeSyntax"),
    Some("parsers"),
    view = true,
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; prefix XtensionDialectApply, XtensionDialectTreeSyntax; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |member 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |sub2 2.12: error
       |sub2 2.13: error
       |sub2 3: error
       |member2 2.12: error
       |member2 2.13: error
       |member2 3: error
       |member3 2.12: error
       |member3 2.13: error
       |member3 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.parsers._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.parsers._; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |obj 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |obj 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; prefix XtensionDialectApply, XtensionDialectTreeSyntax; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_and_obj 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |obj_and_meta 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |meta_in_obj 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectTreeSyntax.syntax, XtensionDialectApply.apply
       |obj_in_meta 3: ok; pick scala.meta.XtensionDialectTreeSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.PrettyprinterImplicits._; deprecated XtensionDialectApply.apply, XtensionDialectTreeSyntax.syntax
       |sub_and_obj 2.12: error
       |sub_and_obj 2.13: error
       |sub_and_obj 3: error
       |obj_and_sub 2.12: error
       |obj_and_sub 2.13: error
       |obj_and_sub 3: error
       |sub_in_obj 2.12: error
       |sub_in_obj 2.13: error
       |sub_in_obj 3: error
       |obj_in_sub 2.12: error
       |obj_in_sub 2.13: error
       |obj_in_sub 3: error""".stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $Tok).syntax",
    List("XtensionDialectApply", "XtensionDialectTokenSyntax"),
    Some("parsers"),
    view = true,
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; prefix XtensionDialectApply, XtensionDialectTokenSyntax; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax
       |member 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |sub2 2.12: error
       |sub2 2.13: error
       |sub2 3: error
       |member2 2.12: error
       |member2 2.13: error
       |member2 3: error
       |member3 2.12: error
       |member3 2.13: error
       |member3 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.parsers._; deprecated XtensionDialectTokenSyntax.syntax, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokenSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.parsers._; deprecated XtensionDialectApply.apply, XtensionDialectTokenSyntax.syntax"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $M.tokens.Tokens).syntax",
    List("XtensionDialectApply", "XtensionDialectTokensSyntax"),
    Some("parsers"),
    view = true,
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; prefix XtensionDialectApply, XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax
       |member 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |sub2 2.12: error
       |sub2 2.13: error
       |sub2 3: error
       |member2 2.12: error
       |member2 2.13: error
       |member2 3: error
       |member3 2.12: error
       |member3 2.13: error
       |member3 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.parsers._; deprecated XtensionDialectTokensSyntax.syntax, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type String; unused scala.meta.parsers._; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.syntax"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $M.tokens.Tokens).tokenize",
    List("XtensionDialectApply", "XtensionDialectTokensSyntax"),
    Some("tokenizers"),
    view = true,
    next = Some("XtensionTokenizeDialectInput"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; prefix XtensionDialectApply, XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize
       |member 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub2 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionParsersDialectInput.apply
       |sub2 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionParsersDialectInput.apply
       |sub2 3: error
       |member2 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member2 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member2 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member3 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member3 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member3 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; deprecated XtensionDialectTokensSyntax.tokenize, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.tokenize"""
      .stripMargin
  }

  check(Row(
    s"$M.dialects.Scala213(??? : $M.tokens.Tokens).parse[$M.Term]",
    List("XtensionDialectApply", "XtensionDialectTokensSyntax"),
    Some("parsers"),
    view = true,
    next = Some("XtensionParseDialectInput"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionDialectApply, XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse
       |member 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |sub2 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionTokenizersDialectApply.apply
       |sub2 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionTokenizersDialectApply.apply
       |sub2 3: error
       |member2 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member2 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member2 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |member3 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member3 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member3 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated XtensionDialectTokensSyntax.parse, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionDialectTokensSyntax.parse"""
      .stripMargin
  }

  check(Row(
    s"""$M.dialects.Scala213("").tokenize""",
    List("XtensionDialectApply", "XtensionTokenizeDialectInput"),
    Some("tokenizers"),
    view = true,
    next = Some("XtensionTokenizeDialectInput"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; prefix XtensionDialectApply, XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |sub2 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionParsersDialectInput.apply
       |sub2 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionParsersDialectInput.apply
       |sub2 3: error
       |member2 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member2 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member2 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |member3 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member3 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionTokenizersDialectApply.apply
       |member3 3: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionTokenizersDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizersDialectApply.apply, XtensionTokenizeDialectInput.tokenize
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; prefix XtensionTokenizeDialectInput; deprecated XtensionTokenizeDialectInput.tokenize, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeDialectInput, scala.meta.XtensionDialectApply; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectApply.apply, XtensionTokenizeDialectInput.tokenize"""
      .stripMargin
  }

  check(Row(
    s"""$M.dialects.Scala213("").parse[$M.Term]""",
    List("XtensionDialectApply", "XtensionParseDialectInput"),
    Some("parsers"),
    view = true,
    next = Some("XtensionParseDialectInput"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |none 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionDialectApply, XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |member 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_in_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |member_and_tok 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |sub2 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionTokenizersDialectApply.apply
       |sub2 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.tokenizers.XtensionTokenizersDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionTokenizersDialectApply.apply
       |sub2 3: error
       |member2 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member2 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member2 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.parsers.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |member3 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member3 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionParsersDialectInput.apply
       |member3 3: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionParsersDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParsersDialectInput.apply, XtensionParseDialectInput.parse
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse, XtensionDialectApply.apply
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput, scala.meta.XtensionDialectApply; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectApply.apply, XtensionParseDialectInput.parse"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.inputs.Input), (??? : $M.Dialect)).parse[$M.Term]",
    List("XtensionParseInputDialect"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |none 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputDialect; deprecated XtensionParseInputDialect.parse
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_in_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_and_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputDialect; deprecated XtensionParseInputDialect.parse
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |obj 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |obj 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; prefix XtensionParseInputDialect; deprecated XtensionParseInputDialect.parse
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |meta_and_obj 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_meta 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |meta_in_obj 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_meta 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_and_obj 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_and_obj 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_and_obj 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_in_obj 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_obj 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_in_obj 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.Dialect), (??? : $M.inputs.Input)).parse[$M.Term]",
    List("XtensionParseDialectInput"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |none 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member_in_tok 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |member_and_tok 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |obj 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |obj 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; prefix XtensionParseDialectInput; deprecated XtensionParseDialectInput.parse
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |meta_and_obj 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_and_meta 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |meta_in_obj 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_in_meta 3: ok; pick scala.meta.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |sub_and_obj 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub_and_obj 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |sub_and_obj 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_and_sub 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_and_sub 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_and_sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |sub_in_obj 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseDialectInput.parse
       |sub_in_obj 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |sub_in_obj 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_in_sub 2.12: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_in_sub 2.13: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse
       |obj_in_sub 3: ok; pick scala.meta.parsers.XtensionParseDialectInput; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseDialectInput.parse"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.inputs.Input.VirtualFile), (??? : $M.Dialect)).parse[$M.Term]",
    List("XtensionParseInputDialect"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |none 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputDialect; deprecated XtensionParseInputDialect.parse
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_in_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |member_and_tok 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputDialect; deprecated XtensionParseInputDialect.parse
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |obj 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |obj 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; prefix XtensionParseInputDialect; deprecated XtensionParseInputDialect.parse
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |meta_and_obj 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_meta 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |meta_in_obj 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_meta 3: ok; pick scala.meta.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_and_obj 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_and_obj 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_and_obj 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_in_obj 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionParseInputDialect.parse
       |sub_in_obj 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |sub_in_obj 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse
       |obj_in_sub 3: ok; pick scala.meta.parsers.XtensionParseInputDialect; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionParseInputDialect.parse"""
      .stripMargin
  }

  check(Row(
    s"((??? : $M.Dialect), (??? : $M.tokens.Tokens)).parse[$M.Term]",
    List("XtensionDialectTokensSyntax"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |none 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member_in_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member_and_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member_and_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |member_and_tok 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_obj 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |obj_and_meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |meta_in_obj 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |obj_in_meta 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._; deprecated XtensionDialectTokensSyntax.parse
       |sub_and_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |sub_and_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._, scala.meta.ParserImplicits._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |sub_and_obj 3: error
       |obj_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |obj_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._, scala.meta.parsers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |obj_and_sub 3: error
       |sub_in_obj 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |sub_in_obj 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._, scala.meta.ParserImplicits._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |sub_in_obj 3: error
       |obj_in_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |obj_in_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.ParserImplicits._, scala.meta.parsers._; prefix XtensionDialectTokensSyntax; deprecated XtensionDialectTokensSyntax.parse
       |obj_in_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.inputs.Input).parse[$M.Term]",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputLikeDeprecated; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputLikeDeprecated; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s""""".parse[$M.Term]""",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s""""".parseWith[$M.Term]($M.dialects.Scala213)""",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.tokens.Tokens).parse[$M.Term]",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputLikeDeprecated; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.XtensionParseInputLike; prefix XtensionParseInputLikeDeprecated; deprecated ?, DeprecatedApi.XtensionParseInputLikeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputLikeDeprecated; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLikeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated DeprecatedApi.XtensionParseInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionParseInputLikeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Term).maybeParse",
    List("XtensionTreeT"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |none 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |member 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; deprecated meta.XtensionTreeTDeprecated
       |member 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |sub 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; deprecated meta.XtensionTreeTDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; deprecated meta.XtensionTreeTDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |meta_and_sub 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Term).maybeParseWith($M.dialects.Scala213)",
    List("XtensionTreeT"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |none 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |member 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; deprecated meta.XtensionTreeTDeprecated
       |member 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |sub 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeTDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; deprecated meta.XtensionTreeTDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; deprecated meta.XtensionTreeTDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTreeT; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeTDeprecated; deprecated meta.XtensionTreeTDeprecated
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeTDeprecated; type meta.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeTDeprecated
       |meta_and_sub 3: ok; pick scala.meta.XtensionTreeTDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Term).maybeParseAs[$M.Stat]",
    List("XtensionTree"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Stat]; deprecated ?
       |member 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.XtensionTree; deprecated meta.XtensionTreeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.XtensionTree; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |sub 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Stat]; deprecated ?
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; deprecated meta.XtensionTreeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Stat]; deprecated ?
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.XtensionTree; deprecated meta.XtensionTreeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.XtensionTree; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.XtensionTree; deprecated meta.XtensionTreeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.XtensionTree; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Stat]; deprecated ?
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Stat]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).reparseAs[$M.Term]",
    List("XtensionTree"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |none 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |member 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTree; deprecated meta.XtensionTreeDeprecated
       |member 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTree; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |sub 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; deprecated meta.XtensionTreeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTree; deprecated meta.XtensionTreeDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTree; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTree; deprecated meta.XtensionTreeDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.XtensionTree; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeDeprecated; deprecated meta.XtensionTreeDeprecated
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeDeprecated; type meta.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated meta.XtensionTreeDeprecated
       |meta_and_sub 3: ok; pick scala.meta.XtensionTreeDeprecated; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated ?
       |obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_meta 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_and_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_and_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_and_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_and_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_obj 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_obj 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj_in_sub 2.12: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 2.13: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |obj_in_sub 3: ok; pick scala.meta.ParserImplicits.XtensionTreeImplicit; type scala.meta.parsers.Parsed[scala.meta.Term]"""
      .stripMargin
  }

  check(
    Row(s"(??? : $M.Name).isDefinition", List("XtensionTreesName"), Some("trees"), internal = true),
  ) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |meta_and_int 2.12: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_int 2.13: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_int 3: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Term.Name).isDefinition",
    List("XtensionTreesName"),
    Some("trees"),
    internal = true,
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.XtensionTreesName
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._
       |meta_and_int 2.12: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_int 2.13: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_int 3: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreesName; type Boolean; unused scala.meta.trees._"""
      .stripMargin
  }

  check(Row(
    s"{ val c: $M.Term.ArgClause = List.empty[$M.Term]; c }",
    List("termValuesToArgClauseWithDialect"),
    Some("trees"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.trees._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.trees._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause; unused scala.meta.trees._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause; unused scala.meta.termValuesToArgClauseWithDialect
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.trees._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta.trees._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause; unused scala.meta.trees._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause; unused scala.meta.trees._"""
      .stripMargin
  }

  check(Row(
    s"{ val l: List[$M.Term] = (??? : $M.Term.ArgClause); l }",
    List("termArgsToValues"),
    Some("trees"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.termArgsToValues
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.termArgsToValues; type List[scala.meta.Term]; unused scala.meta.trees._"""
      .stripMargin
  }

  check(Row(
    s"{ val c: $M.Term.ParamClause = List.empty[$M.Term.Param]; c }",
    List("termValuesToParamClauseWithDialect"),
    Some("trees"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.trees._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.trees._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause; unused scala.meta.trees._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause; unused scala.meta.termValuesToParamClauseWithDialect
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.trees._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta.trees._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause; unused scala.meta.trees._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._, scala.meta.trees._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause; unused scala.meta.trees._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).collect { case t => t }",
    List("XtensionCollectionLikeUI"),
    Some("transversers"),
    obj = Some("TransverserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |none 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; prefix XtensionCollectionLikeUIDeprecated; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta 3: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta.XtensionCollectionLikeUI; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta.XtensionCollectionLikeUI; prefix XtensionCollectionLikeUIDeprecated; deprecated ?, DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta.XtensionCollectionLikeUI; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta.XtensionCollectionLikeUI; prefix XtensionCollectionLikeUIDeprecated; deprecated ?, DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta.XtensionCollectionLikeUI; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta.XtensionCollectionLikeUI; prefix XtensionCollectionLikeUIDeprecated; deprecated ?, DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub_in_tok 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; unused scala.meta._, scala.meta.transversers._; prefix XtensionCollectionLikeUIDeprecated; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type List[scala.meta.Tree]; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |meta_and_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |meta_and_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj_and_meta 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj_and_meta 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |meta_in_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |meta_in_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj_in_meta 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj_in_meta 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |sub_and_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |sub_and_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |sub_and_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |obj_and_sub 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj_and_sub 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |obj_and_sub 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |sub_in_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |sub_in_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |sub_in_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |obj_in_sub 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]
       |obj_in_sub 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._
       |obj_in_sub 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type List[scala.meta.Tree]; unused scala.meta.transversers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).transform { case t => t }",
    List("XtensionCollectionLikeUI"),
    Some("transversers"),
    obj = Some("TransverserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |none 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; prefix XtensionCollectionLikeUIDeprecated; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta 3: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta.XtensionCollectionLikeUI; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta.XtensionCollectionLikeUI; prefix XtensionCollectionLikeUIDeprecated; deprecated ?, DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta.XtensionCollectionLikeUI; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta.XtensionCollectionLikeUI; prefix XtensionCollectionLikeUIDeprecated; deprecated ?, DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta.XtensionCollectionLikeUI; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta.XtensionCollectionLikeUI; prefix XtensionCollectionLikeUIDeprecated; deprecated ?, DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |sub_in_tok 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; unused scala.meta._, scala.meta.transversers._; prefix XtensionCollectionLikeUIDeprecated; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |meta_and_sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUIDeprecated; type scala.meta.Tree; deprecated DeprecatedApi.XtensionCollectionLikeUIDeprecated
       |obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |meta_and_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |meta_and_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj_and_meta 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj_and_meta 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |meta_in_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |meta_in_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj_in_meta 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj_in_meta 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |sub_and_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |sub_and_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |sub_and_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |obj_and_sub 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj_and_sub 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |obj_and_sub 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |sub_in_obj 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |sub_in_obj 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |sub_in_obj 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |obj_in_sub 2.12: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree
       |obj_in_sub 2.13: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._
       |obj_in_sub 3: ok; pick scala.meta.TransverserImplicits.XtensionCollectionLikeUIImplicit; type scala.meta.Tree; unused scala.meta.transversers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).dfs(_ => ())",
    List("XtensionTreeTraversalOps"),
    Some("transversers"),
    obj = Some("TransverserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.XtensionTreeTraversalOps
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.transversers._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.transversers._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.TransverserImplicits._
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.TransverserImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.TransverserImplicits._
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.TransverserImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._, scala.meta.TransverserImplicits._
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._, scala.meta.TransverserImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._, scala.meta.TransverserImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta.transversers._
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta.transversers._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta.transversers._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._, scala.meta.TransverserImplicits._
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._, scala.meta.TransverserImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.transversers._, scala.meta.TransverserImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta.transversers._
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta.transversers._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeTraversalOps; type Unit; unused scala.meta.TransverserImplicits._, scala.meta.transversers._"""
      .stripMargin
  }

  check(
    Row(s"(??? : $M.Term).withDialectIfRootAndNotSet", List("XtensionTreeLike"), Some("transversers")),
  ) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.XtensionTreeLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._, scala.meta.transversers._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta._, scala.meta.transversers._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionTreeLike; type scala.meta.Term; unused scala.meta.transversers._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok).isBackquoted",
    List("tokens.TokenExtensions"),
    Some("tokens"),
    obj = Some("TokenImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.tokens._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.tokens._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._"""
      .stripMargin
  }

  check(Row(
    s""""x".isBackquoted""",
    List("tokens.StringExtensions"),
    Some("tokens"),
    obj = Some("TokenImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |sub 2.13: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |sub 3: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; unused scala.meta._; deprecated DeprecatedApi.StringExtensionsDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; unused scala.meta._; deprecated DeprecatedApi.StringExtensionsDeprecated
       |meta_and_sub 3: ok; pick scala.meta.tokens.StringExtensionsDeprecated; type Boolean; deprecated DeprecatedApi.StringExtensionsDeprecated
       |obj 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |obj 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |obj 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |meta_and_obj 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |obj_and_meta 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |meta_in_obj 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |obj_in_meta 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |sub_and_obj 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |sub_and_obj 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |sub_and_obj 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |obj_and_sub 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |obj_and_sub 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |obj_and_sub 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |sub_in_obj 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |sub_in_obj 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |sub_in_obj 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |obj_in_sub 2.12: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean
       |obj_in_sub 2.13: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._
       |obj_in_sub 3: ok; pick scala.meta.TokenImplicits.StringExtensionsImplicit; type Boolean; unused scala.meta.tokens._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok.Ident).isBackquoted",
    List("tokens.TokenExtensions"),
    Some("tokens"),
    obj = Some("TokenImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens.TokenExtensions
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.tokens._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.tokens._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta._, scala.meta.TokenImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.tokens._, scala.meta.TokenImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.TokenExtensions; type Boolean; unused scala.meta.TokenImplicits._, scala.meta.tokens._"""
      .stripMargin
  }

  check(Row(
    s"""q"x"""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta 3: ok; type scala.meta.Term.Name; deprecated Api.q
       |member 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member 3: error
       |sub 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub 3: ok; type scala.meta.Term.Name; deprecated Api.q
       |meta_and_tok 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 3: ok; type scala.meta.Term.Name; deprecated Api.q
       |meta_in_tok 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 3: ok; type scala.meta.Term.Name; deprecated Api.q
       |member_in_tok 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 2.13: ok; type meta.Term.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 3: ok; type scala.meta.Term.Name; deprecated Api.q
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; type meta.Term.Name
       |obj 2.13: ok; type meta.Term.Name
       |obj 3: ok; type scala.meta.Term.Name
       |meta_and_obj 2.12: ok; type meta.Term.Name; unused scala.meta._
       |meta_and_obj 2.13: ok; type meta.Term.Name; unused scala.meta._
       |meta_and_obj 3: ok; type scala.meta.Term.Name
       |obj_and_meta 2.12: ok; type meta.Term.Name
       |obj_and_meta 2.13: ok; type meta.Term.Name; unused scala.meta._
       |obj_and_meta 3: ok; type scala.meta.Term.Name
       |meta_in_obj 2.12: ok; type meta.Term.Name; unused scala.meta._
       |meta_in_obj 2.13: ok; type meta.Term.Name; unused scala.meta._
       |meta_in_obj 3: ok; type scala.meta.Term.Name
       |obj_in_meta 2.12: ok; type meta.Term.Name
       |obj_in_meta 2.13: ok; type meta.Term.Name; unused scala.meta._
       |obj_in_meta 3: ok; type scala.meta.Term.Name
       |sub_and_obj 2.12: ok; type meta.Term.Name; unused scala.meta.quasiquotes._
       |sub_and_obj 2.13: ok; type meta.Term.Name; unused scala.meta.quasiquotes._
       |sub_and_obj 3: ok; type scala.meta.Term.Name; unused scala.meta.quasiquotes._
       |obj_and_sub 2.12: ok; type meta.Term.Name
       |obj_and_sub 2.13: ok; type meta.Term.Name; unused scala.meta.quasiquotes._
       |obj_and_sub 3: ok; type scala.meta.Term.Name; unused scala.meta.quasiquotes._
       |sub_in_obj 2.12: ok; type meta.Term.Name; unused scala.meta.quasiquotes._
       |sub_in_obj 2.13: ok; type meta.Term.Name; unused scala.meta.quasiquotes._
       |sub_in_obj 3: ok; type scala.meta.Term.Name; unused scala.meta.quasiquotes._
       |obj_in_sub 2.12: ok; type meta.Term.Name
       |obj_in_sub 2.13: ok; type meta.Term.Name; unused scala.meta.quasiquotes._
       |obj_in_sub 3: ok; type scala.meta.Term.Name; unused scala.meta.quasiquotes._""".stripMargin
  }

  check(Row(
    s"""(??? : $M.Tree) match { case q"x" => 1; case _ => 0 }""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |meta 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |meta 3: ok; type (1 : Int) | (0 : Int); deprecated Api.unapply
       |member 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |member 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |member 3: error
       |sub 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |sub 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |sub 3: ok; type (1 : Int) | (0 : Int); deprecated Api.unapply
       |meta_and_tok 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 3: ok; type (1 : Int) | (0 : Int); deprecated Api.unapply
       |meta_in_tok 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 3: ok; type (1 : Int) | (0 : Int); deprecated Api.unapply
       |member_in_tok 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 2.13: ok; type Int; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 3: ok; type (1 : Int) | (0 : Int); deprecated Api.unapply
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; type Int
       |obj 2.13: ok; type Int
       |obj 3: ok; type (1 : Int) | (0 : Int)
       |meta_and_obj 2.12: ok; type Int; unused scala.meta._
       |meta_and_obj 2.13: ok; type Int; unused scala.meta._
       |meta_and_obj 3: ok; type (1 : Int) | (0 : Int)
       |obj_and_meta 2.12: ok; type Int
       |obj_and_meta 2.13: ok; type Int; unused scala.meta._
       |obj_and_meta 3: ok; type (1 : Int) | (0 : Int)
       |meta_in_obj 2.12: ok; type Int; unused scala.meta._
       |meta_in_obj 2.13: ok; type Int; unused scala.meta._
       |meta_in_obj 3: ok; type (1 : Int) | (0 : Int)
       |obj_in_meta 2.12: ok; type Int
       |obj_in_meta 2.13: ok; type Int; unused scala.meta._
       |obj_in_meta 3: ok; type (1 : Int) | (0 : Int)
       |sub_and_obj 2.12: ok; type Int; unused scala.meta.quasiquotes._
       |sub_and_obj 2.13: ok; type Int; unused scala.meta.quasiquotes._
       |sub_and_obj 3: ok; type (1 : Int) | (0 : Int)
       |obj_and_sub 2.12: ok; type Int
       |obj_and_sub 2.13: ok; type Int; unused scala.meta.quasiquotes._
       |obj_and_sub 3: ok; type (1 : Int) | (0 : Int)
       |sub_in_obj 2.12: ok; type Int; unused scala.meta.quasiquotes._
       |sub_in_obj 2.13: ok; type Int; unused scala.meta.quasiquotes._
       |sub_in_obj 3: ok; type (1 : Int) | (0 : Int)
       |obj_in_sub 2.12: ok; type Int
       |obj_in_sub 2.13: ok; type Int; unused scala.meta.quasiquotes._
       |obj_in_sub 3: ok; type (1 : Int) | (0 : Int)""".stripMargin
  }

  check(Row(
    s"""t"Int"""",
    List("XtensionQuasiquoteType"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta 3: ok; type scala.meta.Type.Name; deprecated Api.t
       |member 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member 3: error
       |sub 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub 3: ok; type scala.meta.Type.Name; deprecated Api.t
       |meta_and_tok 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 3: ok; type scala.meta.Type.Name; deprecated Api.t
       |meta_in_tok 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 3: ok; type scala.meta.Type.Name; deprecated Api.t
       |member_in_tok 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 2.13: ok; type meta.Type.Name; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 3: ok; type scala.meta.Type.Name; deprecated Api.t
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; type meta.Type.Name
       |obj 2.13: ok; type meta.Type.Name
       |obj 3: ok; type scala.meta.Type.Name
       |meta_and_obj 2.12: ok; type meta.Type.Name; unused scala.meta._
       |meta_and_obj 2.13: ok; type meta.Type.Name; unused scala.meta._
       |meta_and_obj 3: ok; type scala.meta.Type.Name
       |obj_and_meta 2.12: ok; type meta.Type.Name
       |obj_and_meta 2.13: ok; type meta.Type.Name; unused scala.meta._
       |obj_and_meta 3: ok; type scala.meta.Type.Name
       |meta_in_obj 2.12: ok; type meta.Type.Name; unused scala.meta._
       |meta_in_obj 2.13: ok; type meta.Type.Name; unused scala.meta._
       |meta_in_obj 3: ok; type scala.meta.Type.Name
       |obj_in_meta 2.12: ok; type meta.Type.Name
       |obj_in_meta 2.13: ok; type meta.Type.Name; unused scala.meta._
       |obj_in_meta 3: ok; type scala.meta.Type.Name
       |sub_and_obj 2.12: ok; type meta.Type.Name; unused scala.meta.quasiquotes._
       |sub_and_obj 2.13: ok; type meta.Type.Name; unused scala.meta.quasiquotes._
       |sub_and_obj 3: ok; type scala.meta.Type.Name; unused scala.meta.quasiquotes._
       |obj_and_sub 2.12: ok; type meta.Type.Name
       |obj_and_sub 2.13: ok; type meta.Type.Name; unused scala.meta.quasiquotes._
       |obj_and_sub 3: ok; type scala.meta.Type.Name; unused scala.meta.quasiquotes._
       |sub_in_obj 2.12: ok; type meta.Type.Name; unused scala.meta.quasiquotes._
       |sub_in_obj 2.13: ok; type meta.Type.Name; unused scala.meta.quasiquotes._
       |sub_in_obj 3: ok; type scala.meta.Type.Name; unused scala.meta.quasiquotes._
       |obj_in_sub 2.12: ok; type meta.Type.Name
       |obj_in_sub 2.13: ok; type meta.Type.Name; unused scala.meta.quasiquotes._
       |obj_in_sub 3: ok; type scala.meta.Type.Name; unused scala.meta.quasiquotes._""".stripMargin
  }

  check(Row(
    s"""(??? : $M.Tree) match { case q"$$a" => a; case _ => ??? }""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |meta 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |meta 3: ok; type scala.meta.Stat; deprecated Api.unapply
       |member 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |member 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |member 3: error
       |sub 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |sub 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |sub 3: ok; type scala.meta.Stat; deprecated Api.unapply
       |meta_and_tok 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |meta_and_tok 3: ok; type scala.meta.Stat; deprecated Api.unapply
       |meta_in_tok 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |meta_in_tok 3: ok; type scala.meta.Stat; deprecated Api.unapply
       |member_in_tok 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 2.13: ok; type scala.meta.Stat; deprecated Deprecation.quasiquoteWithoutImport
       |sub_in_tok 3: ok; type scala.meta.Stat; deprecated Api.unapply
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; type scala.meta.Stat
       |obj 2.13: ok; type scala.meta.Stat
       |obj 3: ok; type scala.meta.Stat
       |meta_and_obj 2.12: ok; type scala.meta.Stat; unused scala.meta._
       |meta_and_obj 2.13: ok; type scala.meta.Stat; unused scala.meta._
       |meta_and_obj 3: ok; type scala.meta.Stat
       |obj_and_meta 2.12: ok; type scala.meta.Stat
       |obj_and_meta 2.13: ok; type scala.meta.Stat; unused scala.meta._
       |obj_and_meta 3: ok; type scala.meta.Stat
       |meta_in_obj 2.12: ok; type scala.meta.Stat; unused scala.meta._
       |meta_in_obj 2.13: ok; type scala.meta.Stat; unused scala.meta._
       |meta_in_obj 3: ok; type scala.meta.Stat
       |obj_in_meta 2.12: ok; type scala.meta.Stat
       |obj_in_meta 2.13: ok; type scala.meta.Stat; unused scala.meta._
       |obj_in_meta 3: ok; type scala.meta.Stat
       |sub_and_obj 2.12: ok; type scala.meta.Stat; unused scala.meta.quasiquotes._
       |sub_and_obj 2.13: ok; type scala.meta.Stat; unused scala.meta.quasiquotes._
       |sub_and_obj 3: ok; type scala.meta.Stat
       |obj_and_sub 2.12: ok; type scala.meta.Stat
       |obj_and_sub 2.13: ok; type scala.meta.Stat; unused scala.meta.quasiquotes._
       |obj_and_sub 3: ok; type scala.meta.Stat
       |sub_in_obj 2.12: ok; type scala.meta.Stat; unused scala.meta.quasiquotes._
       |sub_in_obj 2.13: ok; type scala.meta.Stat; unused scala.meta.quasiquotes._
       |sub_in_obj 3: ok; type scala.meta.Stat
       |obj_in_sub 2.12: ok; type scala.meta.Stat
       |obj_in_sub 2.13: ok; type scala.meta.Stat; unused scala.meta.quasiquotes._
       |obj_in_sub 3: ok; type scala.meta.Stat""".stripMargin
  }

  check(Row(
    s"""(q"x": @scala.annotation.nowarn("cat=deprecation"))""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |meta 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |meta 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |member 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |member 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |member 3: error
       |sub 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |sub 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |sub 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |meta_and_tok 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |meta_and_tok 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |meta_and_tok 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |meta_in_tok 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |meta_in_tok 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |meta_in_tok 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |member_in_tok 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |member_in_tok 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |member_and_tok 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |sub_in_tok 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |sub_in_tok 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |obj 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |obj 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |meta_and_obj 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta._
       |meta_and_obj 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta._
       |meta_and_obj 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |obj_and_meta 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |obj_and_meta 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta._
       |obj_and_meta 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |meta_in_obj 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta._
       |meta_in_obj 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta._
       |meta_in_obj 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |obj_in_meta 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |obj_in_meta 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta._
       |obj_in_meta 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation")
       |sub_and_obj 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta.quasiquotes._
       |sub_and_obj 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta.quasiquotes._
       |sub_and_obj 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation"); unused scala.meta.quasiquotes._
       |obj_and_sub 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |obj_and_sub 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta.quasiquotes._
       |obj_and_sub 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation"); unused scala.meta.quasiquotes._
       |sub_in_obj 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta.quasiquotes._
       |sub_in_obj 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta.quasiquotes._
       |sub_in_obj 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation"); unused scala.meta.quasiquotes._
       |obj_in_sub 2.12: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation")
       |obj_in_sub 2.13: ok; type meta.Term.Name @scala.annotation.nowarn(value = "cat=deprecation"); unused scala.meta.quasiquotes._
       |obj_in_sub 3: ok; type scala.meta.Term.Name @nowarn("cat=deprecation"); unused scala.meta.quasiquotes._"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.inputs.Input).pos(0)",
    List("internal.inputs.XtensionInput"),
    Some("internal.inputs"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |none 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; prefix XtensionInput
       |none 3: error
       |meta 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._; prefix XtensionInput
       |meta 3: error
       |member 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member 3: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |sub 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |sub 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |sub 3: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |meta_and_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._; prefix XtensionInput
       |meta_and_tok 3: error
       |meta_in_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._; prefix XtensionInput
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member_in_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member_in_tok 3: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member_and_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member_and_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |member_and_tok 3: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |sub_in_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |sub_in_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |sub_in_tok 3: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position
       |meta_and_sub 2.12: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position; unused scala.meta._
       |meta_and_sub 3: ok; pick scala.meta.internal.inputs.XtensionInput; type scala.meta.inputs.Position"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Position).lineContent",
    List("internal.inputs.XtensionPosition"),
    Some("internal.inputs"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member 2.13: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member 3: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |sub 2.12: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |sub 2.13: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |sub 3: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member_in_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member_in_tok 3: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member_and_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member_and_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |member_and_tok 3: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |sub_in_tok 2.12: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |sub_in_tok 3: ok; pick scala.meta.internal.inputs.XtensionPosition; type String
       |meta_and_sub 2.12: ok; pick scala.meta.internal.inputs.XtensionPosition; type String; unused scala.meta._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.inputs.XtensionPosition; type String; unused scala.meta._
       |meta_and_sub 3: ok; pick scala.meta.internal.inputs.XtensionPosition; type String"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Name).isUnaryOp",
    List("internal.trees.XtensionTreesName"),
    Some("internal.trees"),
    internal = true,
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |none 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; prefix XtensionTreesName
       |none 3: error
       |meta 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._; prefix XtensionTreesName
       |meta 3: error
       |member 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member 3: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |sub 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |sub 3: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._; prefix XtensionTreesName
       |meta_and_tok 3: error
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._; prefix XtensionTreesName
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member_in_tok 3: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |member_and_tok 3: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |meta_and_int 2.12: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.XtensionTreesName; type Boolean
       |meta_and_int 2.13: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._; prefix XtensionTreesName
       |meta_and_int 3: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.XtensionTreesName; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.internal.trees._; prefix XtensionTreesName
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.XtensionTreesName; type Boolean"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Stat).isTopLevelStat",
    List("internal.trees.XtensionTreesStat"),
    Some("internal.trees"),
    internal = true,
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |none 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; prefix XtensionTreesStat
       |none 3: error
       |meta 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._; prefix XtensionTreesStat
       |meta 3: error
       |member 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member 3: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |sub 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |sub 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |sub 3: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._; prefix XtensionTreesStat
       |meta_and_tok 3: error
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._; prefix XtensionTreesStat
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member_in_tok 3: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |member_and_tok 3: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |meta_and_int 2.12: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta_and_int 2.13: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta_and_int 3: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.internal.trees.XtensionTreesStat; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean; unused scala.meta._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.XtensionTreesStat; type Boolean"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.prettyprinters.Syntax](x: T) = x.syntax; () }",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.prettyprinters.Structure](x: T) = x.structure; () }",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta 3: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.prettyprinters.Reprint](x: T) = x.reprint(); () }",
    List("XtensionReprint"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta 3: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionReprintDeprecated; type Unit; deprecated DeprecatedApi.XtensionReprintDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionReprintImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.classifiers.Classifiable, U](x: T)(implicit c: $M.classifiers.Classifier[T, U]) = x.is[U]; () }",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta 3: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.classifiers.Classifiable, U](x: Option[T])(implicit c: $M.classifiers.Classifier[T, U]) = x.isOpt[U]; () }",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta 3: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.classifiers.Classifiable, U](x: Option[T])(implicit c: $M.classifiers.Classifier[T, U]) = x.is[U]; () }",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta 3: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionOptionClassifiableDeprecated
       |obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionOptionClassifiableImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.prettyprinters.Syntax](x: T) = x.show[$M.prettyprinters.Syntax]; () }",
    List("XtensionShow"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta 3: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionShowDeprecated; type Unit; deprecated DeprecatedApi.XtensionShowDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionShowImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T <: $M.Tree: $M.prettyprinters.Syntax](x: T) = x.syntax; () }",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionSyntax; type Unit; unused scala.meta.PrettyprinterImplicits._"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T <: $Tok: $M.classifiers.Classifiable](x: T) = x.is[$Tok.Ident]; () }",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |none 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |none 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |member 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable
       |member 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable; deprecated ?
       |member 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable
       |sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.classifiers._
       |sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable
       |member_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable
       |member_and_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.XtensionClassifiable
       |sub_in_tok 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.classifiers._
       |sub_in_tok 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta._, scala.meta.classifiers._
       |meta_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta._, scala.meta.ClassifierImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.classifiers._, scala.meta.ClassifierImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._, scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.internal.tokens.InternalToken.XtensionClassifiable; type Unit; unused scala.meta.ClassifierImplicits._"""
      .stripMargin
  }

  check(Row(
    "(??? : ClientOwn).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    "(??? : ClientTypes.Trees).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |none 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |member_and_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.XtensionStructure
       |sub_in_tok 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._
       |sub_in_tok 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |meta_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |meta_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta._, scala.meta.PrettyprinterImplicits._
       |meta_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_meta 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_meta 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_and_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_and_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_and_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_and_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_and_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |sub_in_obj 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |sub_in_obj 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.prettyprinters._, scala.meta.PrettyprinterImplicits._
       |sub_in_obj 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._
       |obj_in_sub 2.12: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String
       |obj_in_sub 2.13: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._, scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.internal.trees.InternalTree.XtensionStructure; type String; unused scala.meta.PrettyprinterImplicits._"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T: $M.prettyprinters.Structure](x: List[T]) = x.structure; () }",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta 3: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructureDeprecated; type Unit; deprecated DeprecatedApi.XtensionStructureDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionStructureImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    "(??? : ClientExt).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick ClientExt.ClientExtOps; type String
       |none 2.13: ok; pick ClientExt.ClientExtOps; type String
       |none 3: ok; pick ClientExt.ClientExtOps; type String
       |meta 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member 2.12: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax
       |member 2.13: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member 3: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member_in_tok 2.12: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax
       |member_in_tok 2.13: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_in_tok 3: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.12: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax
       |member_and_tok 2.13: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax; deprecated ?
       |member_and_tok 3: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta.XtensionSyntax
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_sub 2.12: ok; pick ClientExt.ClientExtOps; type String
       |meta_and_sub 2.13: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type String; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_and_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_and_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |meta_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_in_meta 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_in_meta 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |sub_and_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |sub_and_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |sub_and_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_and_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_and_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_and_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |sub_in_obj 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |sub_in_obj 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |sub_in_obj 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_in_sub 2.12: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String
       |obj_in_sub 2.13: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._
       |obj_in_sub 3: ok; pick scala.meta.PrettyprinterImplicits.XtensionSyntaxImplicit; type String; unused scala.meta.prettyprinters._"""
      .stripMargin
  }

  check(Row(
    s"{ def f[U](implicit c: $M.classifiers.Classifier[ClientBox[$M.Term], U]) = (??? : ClientBox[$M.Term]).is[U]; () }",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |none 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; prefix XtensionClassifiableDeprecated; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta 3: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta.XtensionClassifiable; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta.XtensionClassifiable; prefix XtensionClassifiableDeprecated; deprecated ?, DeprecatedApi.XtensionClassifiableDeprecated
       |member 3: error
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta.XtensionClassifiable; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta.XtensionClassifiable; prefix XtensionClassifiableDeprecated; deprecated ?, DeprecatedApi.XtensionClassifiableDeprecated
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta.XtensionClassifiable; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta.XtensionClassifiable; prefix XtensionClassifiableDeprecated; deprecated ?, DeprecatedApi.XtensionClassifiableDeprecated
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionClassifiableDeprecated; type Unit; unused scala.meta._, scala.meta.classifiers._; prefix XtensionClassifiableDeprecated; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiableDeprecated; type Unit; deprecated DeprecatedApi.XtensionClassifiableDeprecated
       |obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_and_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_and_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |sub_in_obj 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit; unused scala.meta.classifiers._
       |obj_in_sub 3: ok; pick scala.meta.ClassifierImplicits.XtensionClassifiableImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T](x: T)(implicit c: $M.common.Convert[T, $M.inputs.Input]) = x.tokenize; () }",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type Unit; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    "(??? : ClientIn).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLikeDeprecated; type scala.meta.tokenizers.Tokenized; deprecated DeprecatedApi.XtensionTokenizeInputLikeDeprecated
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type scala.meta.tokenizers.Tokenized"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T <: $M.inputs.Input](x: T)(implicit c: $M.common.Convert[T, $M.inputs.Input]) = x.tokenize; () }",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |none 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |none 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta._
       |meta 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |member 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike
       |member 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike
       |sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.tokenizers._
       |sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta._
       |meta_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta._
       |meta_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike
       |member_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike
       |member_and_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike; deprecated ?
       |member_and_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.XtensionTokenizeInputLike
       |sub_in_tok 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta.tokenizers._
       |sub_in_tok 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit; unused scala.meta._, scala.meta.tokenizers._
       |meta_and_sub 3: ok; pick scala.meta.internal.inputs.InternalInput.XtensionTokenizeInputLike; type Unit
       |obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |meta_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_meta 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_meta 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_and_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_and_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |sub_and_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_and_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |obj_and_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_in_obj 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |sub_in_obj 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |sub_in_obj 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_sub 2.12: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit
       |obj_in_sub 2.13: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit; unused scala.meta.tokenizers._
       |obj_in_sub 3: ok; pick scala.meta.TokenizerImplicits.XtensionTokenizeInputLikeImplicit; type Unit"""
      .stripMargin
  }

  check(Row(
    s"{ def f[T <: AnyRef: $M.prettyprinters.Syntax](x: T) = x.syntax; () }",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj 2.12: error
       |obj 2.13: error
       |obj 3: error
       |meta_and_obj 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_obj 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_and_obj 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_and_meta 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_and_meta 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_and_meta 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_obj 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_obj 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |meta_in_obj 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_in_meta 2.12: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_in_meta 2.13: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_in_meta 3: ok; pick scala.meta.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_and_obj 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_and_obj 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_and_obj 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_and_sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_and_sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_obj 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_obj 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |sub_in_obj 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_in_sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_in_sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated
       |obj_in_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntaxDeprecated; type Unit; unused scala.meta.TokenizerImplicits._; deprecated DeprecatedApi.XtensionSyntaxDeprecated"""
      .stripMargin
  }

  check(Row(
    "(??? : ClientShow).show",
    List("XtensionShow"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick ClientShow.ClientShowOps; type String
       |none 2.13: ok; pick ClientShow.ClientShowOps; type String
       |none 3: ok; pick ClientShow.ClientShowOps; type String
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow
       |member 2.13: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow; deprecated ?
       |member 3: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow
       |member_in_tok 2.13: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow; deprecated ?
       |member_in_tok 3: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow
       |member_and_tok 2.12: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow
       |member_and_tok 2.13: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow; deprecated ?
       |member_and_tok 3: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta.XtensionShow
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick ClientShow.ClientShowOps; type String
       |meta_and_sub 2.13: ok; pick ClientShow.ClientShowOps; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: error
       |obj 2.12: error
       |obj 2.13: error
       |obj 3: error
       |meta_and_obj 2.12: error
       |meta_and_obj 2.13: error
       |meta_and_obj 3: error
       |obj_and_meta 2.12: error
       |obj_and_meta 2.13: error
       |obj_and_meta 3: error
       |meta_in_obj 2.12: error
       |meta_in_obj 2.13: error
       |meta_in_obj 3: error
       |obj_in_meta 2.12: error
       |obj_in_meta 2.13: error
       |obj_in_meta 3: error
       |sub_and_obj 2.12: error
       |sub_and_obj 2.13: error
       |sub_and_obj 3: error
       |obj_and_sub 2.12: error
       |obj_and_sub 2.13: error
       |obj_and_sub 3: error
       |sub_in_obj 2.12: error
       |sub_in_obj 2.13: error
       |sub_in_obj 3: error
       |obj_in_sub 2.12: error
       |obj_in_sub 2.13: error
       |obj_in_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).extract[$M.Stat]",
    List("contrib.implicits.ExtractExtensions.XtensionExtractors"),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Stat]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).extract[$M.Defn.Def]",
    List("contrib.implicits.ExtractExtensions.XtensionExtractors"),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]
       |obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Defn.Def]; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Defn.Def]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).extract[$M.Defn.Val]",
    List("contrib.implicits.ExtractExtensions.XtensionExtractors", "contrib.extractClassStats"),
    Some("contrib"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).extract[$M.Defn.Trait]",
    List(
      "contrib.implicits.ExtractExtensions.XtensionExtractors",
      "contrib.instances.ExtractStatSubtypeInstances._",
    ),
    Some("contrib"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).withStats(Nil)",
    List("contrib.implicits.ReplaceExtensions.ExtensionReplacers"),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class
       |obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).hasMod(???)",
    List("contrib.implicits.ExtractExtensions.XtensionExtractors"),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type Boolean"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).extract[$M.Mod.Annot]",
    List("contrib.implicits.ExtractExtensions.XtensionExtractors"),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]
       |obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[meta.Mod.Annot]; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionExtractors; type List[scala.meta.Mod.Annot]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).withMods(Nil)",
    List("contrib.implicits.ReplaceExtensions.ExtensionReplacers"),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class
       |obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type meta.Defn.Class; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.ExtensionReplacers; type scala.meta.Defn.Class"""
      .stripMargin
  }

  check(Row(
    s"implicitly[$M.contrib.Extract[$M.Defn.Class, $M.Stat]]",
    List("contrib.extractClassStats"),
    Some("contrib"),
  )) {
    """|none 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]
       |none 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]
       |none 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]
       |meta 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._
       |meta 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._
       |meta 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta.contrib._
       |sub 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta.contrib._
       |sub 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]
       |meta_and_tok 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._
       |meta_and_tok 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._
       |meta_and_tok 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]
       |meta_in_tok 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._
       |meta_in_tok 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._
       |meta_in_tok 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta.contrib._
       |sub_in_tok 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta.contrib._
       |sub_in_tok 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]
       |meta_and_sub 2.12: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._, scala.meta.contrib._
       |meta_and_sub 2.13: ok; type scala.meta.contrib.Extract[meta.Defn.Class,scala.meta.Stat]; unused scala.meta._, scala.meta.contrib._
       |meta_and_sub 3: ok; type scala.meta.contrib.Extract[scala.meta.Defn.Class, scala.meta.Stat]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Defn.Class).isEqual(???)",
    List(
      "contrib.implicits.Equality.XtensionTreeEquality",
      "contrib.implicits.Equality.treeToContainer",
    ),
    Some("contrib"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |sub 2.12: error
       |sub 2.13: error
       |sub 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean
       |obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |sub_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |sub_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |sub_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |obj_and_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |obj_and_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |obj_and_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |sub_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |sub_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |sub_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean
       |obj_in_sub 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |obj_in_sub 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality; type Boolean; unused scala.meta.contrib._
       |obj_in_sub 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeEquality, scala.meta.contrib.Implicits.treeToContainer; type Boolean"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Name).asTerm",
    List("contrib.implicits.Converters.convertName"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name
       |obj 3: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.convertName; type scala.meta.Term.Name"""
      .stripMargin
  }

  check(Row(
    s"(??? : Set[$M.Term]).structurally",
    List("contrib.implicits.SetExtensions.SetEnrichments"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]
       |obj 3: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.SetEnrichments; type Set[scala.meta.contrib.equality.Structurally[scala.meta.Term]]"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).descendants",
    List("contrib.implicits.TreeExtensions.XtensionTreeOps"),
    obj = Some("contrib.Implicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: error
       |meta 2.13: error
       |meta 3: error
       |member 2.12: error
       |member 2.13: error
       |member 3: error
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: error
       |member_in_tok 2.13: error
       |member_in_tok 3: error
       |member_and_tok 2.12: error
       |member_and_tok 2.13: error
       |member_and_tok 3: error
       |obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]
       |obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]
       |obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]
       |meta_and_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |meta_and_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |meta_and_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]
       |obj_and_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |obj_and_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |obj_and_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]
       |meta_in_obj 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |meta_in_obj 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |meta_in_obj 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]
       |obj_in_meta 2.12: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |obj_in_meta 2.13: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]; unused scala.meta._
       |obj_in_meta 3: ok; pick scala.meta.contrib.Implicits.XtensionTreeOps; type List[scala.meta.Tree]"""
      .stripMargin
  }

  test("quasiquotes with warnings as errors, except deprecations") {
    val code =
      s"""|import $M.dialects.Scala213
          |object Client {
          |  def meta = { import $M._; q"x" }
          |  def metaPattern = { import $M._; (??? : $M.Tree) match { case q"x" => 1; case _ => 0 } }
          |  def sub = { import $M.quasiquotes._; q"x" }
          |  def subPattern = {
          |    import $M.quasiquotes._
          |    (??? : $M.Tree) match { case q"x" => 1; case _ => 0 }
          |  }
          |}
          |""".stripMargin
    // within one option, scalac 2.12 applies the first matching filter, and 2.13 the last
    val options = List("-Wconf:any:error", "-Wconf:cat=deprecation:silent")
    assertEquals(ClientCompiler.compile(code, options).messages, Nil)
  }

  test("quasiquote with a member implicit dialect") {
    val code =
      s"""|object Client {
          |  implicit val d: $M.Dialect = $M.dialects.Scala213
          |  def meta = { import $M._; q"x" }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => s"Client.d $NotSupported"
      case _ => s"Client.this.d $NotSupported"
    }
    assertEquals(errors(code), List(expected))
  }

  test("quasiquote with a local implicit dialect") {
    val code =
      s"""|object Client {
          |  def meta = { import $M._; implicit val d: $M.Dialect = ???; q"x" }
          |}
          |""".stripMargin
    val expected = s"d $NotSupported"
    assertEquals(errors(code), List(expected))
  }

  test("quasiquote with a member implicit dialect method") {
    val code =
      s"""|object Client {
          |  implicit def d: $M.Dialect = $M.dialects.Scala213
          |  def meta = { import $M._; q"x" }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => s"Client.d $NotSupported"
      case _ => s"Client.this.d $NotSupported"
    }
    assertEquals(errors(code), List(expected))
  }

  test("quasiquote with a member implicit dialect method with an implicit parameter") {
    val code =
      s"""|object Client {
          |  implicit val x: Int = 0
          |  implicit def d(implicit x: Int): $M.Dialect = $M.dialects.Scala213
          |  def meta = { import $M._; q"x" }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => s"Client.d(Client.x) $NotSupported"
      case _ => s"Client.this.d(Client.this.x) $NotSupported"
    }
    assertEquals(errors(code), List(expected))
  }

  test("quasiquote with an implicit dialect parameter") {
    val code =
      s"""|object Client {
          |  def meta(implicit d: $M.Dialect) = { import $M._; q"x" }
          |}
          |""".stripMargin
    val expected = s"d $NotSupported"
    assertEquals(errors(code), List(expected))
  }

  test("pattern quasiquote with a member implicit dialect") {
    val code =
      s"""|object Client {
          |  implicit val d: $M.Dialect = $M.dialects.Scala213
          |  def meta = { import $M._; (??? : $M.Tree) match { case q"x" => 1; case _ => 0 } }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => s"Client.d $NotSupported"
      case _ => s"Client.this.d $NotSupported"
    }
    assertEquals(errors(code), List(expected))
  }

  test("pattern quasiquote with ambiguous implicit dialects") {
    val code =
      s"""|object Client {
          |  def meta = {
          |    import $M._; import $M.dialects._
          |    (??? : $M.Tree) match { case q"x" => 1; case _ => 0 }
          |  }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => "ambiguous implicit dialect"
      case _ => "ambiguous implicit values"
    }
    assertEquals(errorHeadlines(code), List(expected))
  }

  test("quasiquote with an imported dialect alias") {
    val code =
      s"""|object Client {
          |  def meta = { import $M._; import $M.dialects.Scala; q"x" }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => s"$M.dialects.Scala $NotSupported"
      case _ => s"$M.dialects.`package`.Scala $NotSupported"
    }
    assertEquals(errors(code), List(expected))
  }

  test("quasiquote with ambiguous implicit dialects") {
    val code =
      s"""|object Client {
          |  def meta = { import $M._; import $M.dialects._; q"x" }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => "ambiguous implicit dialect"
      case _ => "ambiguous implicit values"
    }
    assertEquals(errorHeadlines(code), List(expected))
  }

  test("quasiquote with two imported implicit dialects") {
    val code =
      s"""|object Client {
          |  def meta = { import $M._; import $M.dialects.{Scala212, Scala213}; q"x" }
          |}
          |""".stripMargin
    val expected = BuildInfo.scalaBinaryVersion match {
      case "3" => "ambiguous implicit dialect"
      case _ => "ambiguous implicit values"
    }
    assertEquals(errorHeadlines(code), List(expected))
  }

  test("quasiquote with a member implicit dialect of a singleton type") {
    val code =
      s"""|object Client {
          |  implicit val d: $M.dialects.Scala213.type = $M.dialects.Scala213
          |  def meta = { import $M._; q"x" }
          |}
          |""".stripMargin
    assertEquals(errors(code), Nil)
  }

}

object ImplicitScopeSuite {

  private val M = "scala.meta"
  private val Tok = s"$M.tokens.Token"

  /**
   * One call of a client.
   * @param imports
   *   the explicit imports of style `member`, relative to `scala.meta`
   * @param sub
   *   the sub-package of `scala.meta` whose wildcard import is in each `sub` style
   * @param view
   *   whether the call starts with an `apply` view of `Dialect`
   * @param next
   *   for a `view` row, the extension of `sub` that the call uses after the view
   * @param internal
   *   whether style `meta_and_int` applies to the row
   * @param obj
   *   the object of `scala.meta` whose wildcard import is in each `obj` style
   */
  final case class Row(
      code: String,
      imports: List[String],
      sub: Option[String] = None,
      view: Boolean = false,
      next: Option[String] = None,
      internal: Boolean = false,
      obj: Option[String] = None,
  ) {
    def title: String = code.replace(s"$M.", "")
  }

  private final case class Outcome(style: String, line: String, messages: List[String])

  private final case class Cell(row: Row, name: String, body: String) {
    def line: String = s"  def $name = $body"
  }

  private final case class RowOutcome(row: Row, outcome: Outcome)

  /** The compiler options for every cell, then for the cells that compiled. */
  private final case class Passes(first: List[String], second: List[String])

  private val PassesByVersion = Map(
    "2.12" -> Passes(Nil, List("-Ywarn-unused:imports", "-deprecation")),
    "2.13" -> Passes(
      List("-Xsource:3", "-Wconf:cat=scala3-migration:w"),
      List("-Wunused:imports", "-deprecation"),
    ),
    "3" -> Passes(Nil, List("-Wunused:imports", "-deprecation")),
  )

  // the cells of a style compile together, and their messages can exceed the default limits
  private val MessageLimits = List("-Xmaxerrs", "100000", "-Xmaxwarns", "100000")

  private final class Style(val name: String, val body: Row => Option[String])

  private def members(row: Row) = row.imports.map(x => s"import $M.$x").mkString("; ")

  /** A `Token._` import that the cell uses, so that only the other import can be unused. */
  private val TokenImport = s"import $Tok._; locally[Ident](null)"
  private def nested(row: Row) = s"{ $TokenImport; ${row.code} }"

  private def viewNames(row: Row, sub: String) = {
    val view =
      if (sub == "parsers") "XtensionParsersDialectInput" else "XtensionTokenizersDialectApply"
    view :: row.next.toList
  }

  private val Styles = List(
    new Style("none", r => Some(r.code)),
    new Style("meta", r => Some(s"{ import $M._; ${r.code} }")),
    new Style("member", r => Some(s"{ ${members(r)}; ${r.code} }")),
    new Style("sub", r => r.sub.map(s => s"{ import $M.$s._; ${r.code} }")),
    new Style("meta_and_tok", r => Some(s"{ import $M._; $TokenImport; ${r.code} }")),
    new Style("meta_in_tok", r => Some(s"{ import $M._; ${nested(r)} }")),
    new Style("member_in_tok", r => Some(s"{ ${members(r)}; ${nested(r)} }")),
    new Style("member_and_tok", r => Some(s"{ ${members(r)}; $TokenImport; ${r.code} }")),
    new Style("sub_in_tok", r => r.sub.map(s => s"{ import $M.$s._; ${nested(r)} }")),
    new Style(
      "meta_and_int",
      r =>
        if (r.internal)
          Some(s"""{ import $M._; import $M.internal.trees._; "".isLeftAssoc; ${r.code} }""")
        else None,
    ),
    new Style(
      "sub2",
      r =>
        if (r.view) r.sub.map { s =>
          val other = if (s == "parsers") "tokenizers" else "parsers"
          s"{ import $M.$other._; ${r.code} }"
        }
        else None,
    ),
    new Style(
      "member2",
      r =>
        if (r.view) r.sub
          .map(s => viewNames(r, s).map(n => s"import $M.$s.$n; ").mkString("{ ", "", s"${r.code} }"))
        else None,
    ),
    new Style(
      "member3",
      r =>
        if (r.view) r.sub
          .map(s => viewNames(r, s).map(n => s"import $M.$n; ").mkString("{ ", "", s"${r.code} }"))
        else None,
    ),
    new Style("meta_and_sub", r => r.sub.map(s => s"{ import $M._; import $M.$s._; ${r.code} }")),
    new Style("obj", r => r.obj.map(o => s"{ import $M.$o._; ${r.code} }")),
    new Style("meta_and_obj", r => r.obj.map(o => s"{ import $M._; import $M.$o._; ${r.code} }")),
    new Style("obj_and_meta", r => r.obj.map(o => s"{ import $M.$o._; import $M._; ${r.code} }")),
    new Style("meta_in_obj", r => r.obj.map(o => s"{ import $M._; { import $M.$o._; ${r.code} } }")),
    new Style("obj_in_meta", r => r.obj.map(o => s"{ import $M.$o._; { import $M._; ${r.code} } }")),
    new Style(
      "sub_and_obj",
      r => subObj(r)((s, o) => s"{ import $M.$s._; import $M.$o._; ${r.code} }"),
    ),
    new Style(
      "obj_and_sub",
      r => subObj(r)((s, o) => s"{ import $M.$o._; import $M.$s._; ${r.code} }"),
    ),
    new Style(
      "sub_in_obj",
      r => subObj(r)((s, o) => s"{ import $M.$s._; { import $M.$o._; ${r.code} } }"),
    ),
    new Style(
      "obj_in_sub",
      r => subObj(r)((s, o) => s"{ import $M.$o._; { import $M.$s._; ${r.code} } }"),
    ),
  )

  private def subObj(row: Row)(body: (String, String) => String): Option[String] = for {
    s <- row.sub
    o <- row.obj
  } yield body(s, o)

  // a quasiquote needs an implicit dialect of `dialects`
  private val Header =
    s"""|import $M.dialects.Scala213
        |class ClientOwn
        |object ClientOwn { implicit val style: $M.prettyprinters.Syntax[ClientOwn] = null }
        |class ClientExt
        |object ClientExt {
        |  implicit val style: $M.prettyprinters.Syntax[ClientExt] = null
        |  implicit class ClientExtOps(self: ClientExt) { def syntax: String = "" }
        |}
        |class ClientBox[T]
        |object ClientBox {
        |  implicit def classifiable[T]: $M.classifiers.Classifiable[ClientBox[T]] = null
        |}
        |class ClientIn
        |object ClientIn { implicit val convert: $M.common.Convert[ClientIn, $M.inputs.Input] = null }
        |class ClientShow
        |object ClientShow { implicit class ClientShowOps(self: ClientShow) { def show: String = "" } }
        |// outside the cells: some versions of Scala 3 warn about this wildcard
        |object ClientTypes { type Trees = List[_ <: $M.Tree] }
        |object Client {
        |""".stripMargin

  private val HeaderLines = Header.count(_ == '\n')

  private def compileStyle(style: Style, rows: List[Row]): List[RowOutcome] = {
    val cells = rows.flatMap(r => style.body(r).map(r -> _)).zipWithIndex
      .map { case ((row, body), i) => Cell(row, s"r$i", body) }
    val passes = PassesByVersion(BuildInfo.scalaBinaryVersion)
    val first = compileCells(cells, passes.first)
    // dotc does not run a phase after a typer error, and a macro can fail after typer
    def second(failed: Set[Cell]): (Set[Cell], Compiled) = {
      val compiled = compileCells(cells.filterNot(failed), passes.second)
      val more = compiled.errors
      if (more.isEmpty) (failed, compiled) else second(failed ++ more)
    }
    val (failed, last) = second(first.errors)
    cells.map { cell =>
      val firstMessages = first.messages(cell)
      val lastMessages = last.messages(cell)
      val parts = List.newBuilder[String]
      if (failed(cell)) parts += "error"
      else {
        parts += "ok"
        val views = last.result.views(cell.name)
        if (views.nonEmpty) parts += views.mkString("pick ", ", ", "")
        parts += s"type ${last.result.types(cell.name)}"
      }
      val unused = lastMessages.filter(_.text.toLowerCase.contains("unused import"))
        .map(m => importClause(cell.line, m.column))
      if (unused.nonEmpty) parts += unused.mkString("unused ", ", ", "")
      val prefix = firstMessages.flatMap(m => PrefixMessage.findFirstMatchIn(m.text).map(_.group(1)))
        .distinct
      if (prefix.nonEmpty) parts += prefix.mkString("prefix ", ", ", "")
      val deprecated = lastMessages.collect {
        case m if m.text.toLowerCase.contains("deprecated") =>
          DeprecatedMessage.findFirstMatchIn(m.text).fold("?")(x => s"${x.group(2)}.${x.group(1)}")
      }.distinct
      if (deprecated.nonEmpty) parts += deprecated.mkString("deprecated ", ", ", "")
      val messages = (firstMessages ++ lastMessages)
        .map(m => s"${if (m.isError) "error" else "warning"}: ${m.text}")
      RowOutcome(cell.row, Outcome(style.name, parts.result().mkString("; "), messages))
    }
  }

  private val PrefixMessage = "Implicit \\w+ (\\w+) was found in a package prefix".r
  private val DeprecatedMessage =
    "(\\w+) in (?:package object|package|class|trait|object) (\\w+) is deprecated".r

  /** The import at `column`, with its prefix: `scala.meta._`, not `_`. */
  private def importClause(line: String, column: Int): String =
    line.lastIndexOf("import ", column) match {
      case -1 => line.drop(column).takeWhile(c => c != ';' && c != ' ')
      case i => line.drop(i + 7).takeWhile(_ != ';').trim
    }

  private final case class Compiled(
      result: ClientCompiler.Result,
      byCell: Map[Cell, List[ClientCompiler.Message]],
  ) {
    def messages(cell: Cell): List[ClientCompiler.Message] = byCell.getOrElse(cell, Nil)
    def errors: Set[Cell] = byCell.collect { case (cell, ms) if ms.exists(_.isError) => cell }.toSet
  }

  private def compileCells(cells: List[Cell], options: List[String]): Compiled = {
    val code = cells.map(_.line).mkString(Header, "\n", "\n}\n")
    val result = ClientCompiler.compile(code, MessageLimits ::: options)
    val (inCells, outside) = result.messages.partition { m =>
      val i = m.line - HeaderLines
      0 <= i && i < cells.length
    }
    outside.find(_.isError)
      .foreach(m => throw new AssertionError(s"error outside the cells: ${m.text}"))
    Compiled(result, inCells.groupBy(m => cells(m.line - HeaderLines)))
  }

  private val NotSupported = s"of type $M.Dialect is not supported by quasiquotes " +
    s"(to fix this, import something from $M.dialects, e.g. $M.dialects.${scala.meta.Dialect.current})"

  /** The errors of a client, each as its first two lines, without a crash's stack trace. */
  private def errors(code: String): List[String] = ClientCompiler.compile(code, Nil).messages
    .collect { case m if m.isError => m.text.linesIterator.take(2).mkString(" ") }

  private def errorHeadlines(code: String): List[String] = errors(code).map(_.takeWhile(_ != ':'))

}
