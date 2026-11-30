package scala.meta.tests.api

import scala.meta.tests.BuildInfo

import scala.concurrent.duration.Duration

import munit.{FunSuite, Location}

/**
 * Pins how a client's call of each extension compiles in each import style. A line of an
 * expectation is `<style> <binary version>: <outcome>`.
 */
class ImplicitScopeSuite extends FunSuite {

  import ImplicitScopeSuite._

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
    """|none 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean; prefix XtensionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._; prefix XtensionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionClassifiable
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
    s"(??? : $Tok).is[$Tok.Ident]",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean; prefix XtensionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._; prefix XtensionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionClassifiable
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
    s"(??? : $Tok.Ident).is[$Tok.Comma]",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean; prefix XtensionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._; prefix XtensionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionClassifiable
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
    s"(??? : Option[$M.Tree]).is[$M.Term]",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean; prefix XtensionOptionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._; prefix XtensionOptionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionOptionClassifiable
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
    s"(??? : Option[$Tok]).is[$Tok.Ident]",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean; prefix XtensionOptionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Boolean; unused scala.meta._, scala.meta.classifiers._; prefix XtensionOptionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionOptionClassifiable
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
    s"(??? : $M.Tree).show[$M.prettyprinters.Structure]",
    List("XtensionShow"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionShow; type String
       |none 2.13: ok; pick scala.meta.XtensionShow; type String; prefix XtensionShow
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionShow; type String
       |meta 2.13: ok; pick scala.meta.XtensionShow; type String
       |meta 3: ok; pick scala.meta.XtensionShow; type String
       |member 2.12: ok; pick scala.meta.XtensionShow; type String
       |member 2.13: ok; pick scala.meta.XtensionShow; type String
       |member 3: ok; pick scala.meta.XtensionShow; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionShow; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionShow; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionShow; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionShow; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionShow; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionShow; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionShow; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionShow; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionShow; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionShow; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionShow; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionShow; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionShow; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionShow; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionShow
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionShow; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionShow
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
    s"(??? : $M.Tree).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type String; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"(??? : $M.Tree.Block).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type String; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"(??? : $M.Term.Name).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type String; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"(??? : $Tok).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type String; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"(??? : $Tok.Ident).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type String; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"(??? : $M.tokens.Tokens).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type String; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"(??? : $M.Tree).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.XtensionStructure; type String; prefix XtensionStructure
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta 3: ok; pick scala.meta.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member 3: ok; pick scala.meta.XtensionStructure; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionStructure
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionStructure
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
    s"(??? : $M.tokens.Tokens).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.XtensionStructure; type String; prefix XtensionStructure
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta 3: ok; pick scala.meta.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member 3: ok; pick scala.meta.XtensionStructure; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionStructure
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionStructure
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
    s"(??? : Option[$M.Term.Name]).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.XtensionStructure; type String; prefix XtensionStructure
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta 3: ok; pick scala.meta.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member 3: ok; pick scala.meta.XtensionStructure; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionStructure
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionStructure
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
    s"(??? : List[$M.Tree]).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.XtensionStructure; type String; prefix XtensionStructure
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta 3: ok; pick scala.meta.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member 3: ok; pick scala.meta.XtensionStructure; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionStructure
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionStructure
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
    // with default arguments, scala 3.3 does not report an unused import of the extension class
    s"(??? : $M.Tree).reprint(false, false)",
    List("XtensionReprint"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionReprint; type String
       |none 2.13: ok; pick scala.meta.XtensionReprint; type String; prefix XtensionReprint
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionReprint; type String
       |meta 2.13: ok; pick scala.meta.XtensionReprint; type String
       |meta 3: ok; pick scala.meta.XtensionReprint; type String
       |member 2.12: ok; pick scala.meta.XtensionReprint; type String
       |member 2.13: ok; pick scala.meta.XtensionReprint; type String
       |member 3: ok; pick scala.meta.XtensionReprint; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionReprint; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionReprint; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionReprint; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionReprint; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionReprint; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionReprint; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionReprint; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionReprint; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionReprint; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionReprint; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionReprint; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionReprint; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionReprint; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionReprint; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionReprint
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionReprint; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionReprint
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
    s"(??? : $M.inputs.Input).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputLike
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
    s"(??? : $M.inputs.Input).tokenizeWith($M.dialects.Scala213)",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputLike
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
    s"(??? : $M.inputs.Input.VirtualFile).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputLike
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
    s"(??? : $M.tokens.Tokens).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputLike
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

  check(
    Row(s"(??? : List[$Tok]).tokenize", List("XtensionTokenizeInputLike"), Some("tokenizers")),
  ) {
    """|none 2.12: error
       |none 2.13: error; prefix XtensionTokenizeInputLike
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
       |meta_and_sub 2.13: error; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.AbsolutePath).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; prefix XtensionTokenizeInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputLike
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
    s"(??? : java.io.File).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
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
    s"(??? : Array[Char]).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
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
    s"(??? : java.io.FileInputStream).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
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
    s"(??? : java.nio.file.Path).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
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
    s""""".tokenize""",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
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
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeDialectInput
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
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputDialect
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
       |sub 2.12: error
       |sub 2.13: error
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
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; unused scala.meta.tokenizers._; deprecated XtensionDialectTokensSyntax.tokenize
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.tokenizers.Tokenized; deprecated XtensionDialectTokensSyntax.tokenize
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionDialectTokensSyntax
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
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionDialectApply, XtensionDialectTreeSyntax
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
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionParseInputDialect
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
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionParseDialectInput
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
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionParseInputDialect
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
       |sub 2.12: error
       |sub 2.13: error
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
       |sub_in_tok 2.12: error
       |sub_in_tok 2.13: error
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta.parsers._; deprecated XtensionDialectTokensSyntax.parse
       |meta_and_sub 3: ok; pick scala.meta.XtensionDialectTokensSyntax; type scala.meta.parsers.Parsed[scala.meta.Term]; deprecated XtensionDialectTokensSyntax.parse
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionDialectTokensSyntax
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
    s"(??? : $M.inputs.Input).parse[$M.Term]",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |none 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputLike
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionParseInputLike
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
    s""""".parse[$M.Term]""",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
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
    s""""".parseWith[$M.Term]($M.dialects.Scala213)""",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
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
    s"(??? : $M.tokens.Tokens).parse[$M.Term]",
    List("XtensionParseInputLike"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |none 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]; prefix XtensionParseInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.13: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]; unused scala.meta._, scala.meta.parsers._; prefix XtensionParseInputLike
       |meta_and_sub 3: ok; pick scala.meta.parsers.XtensionParseInputLike; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionParseInputLike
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
    s"(??? : $M.Term).maybeParse",
    List("XtensionTreeT"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |none 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; prefix XtensionTreeT
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |meta 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |member 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeT
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTreeT
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeT; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |meta_and_sub 3: ok; pick scala.meta.XtensionTreeT; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTreeT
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
       |sub_and_obj 2.13: error; prefix XtensionTreeT
       |sub_and_obj 3: error
       |obj_and_sub 2.12: error
       |obj_and_sub 2.13: error; prefix XtensionTreeT
       |obj_and_sub 3: error
       |sub_in_obj 2.12: error
       |sub_in_obj 2.13: error; prefix XtensionTreeT
       |sub_in_obj 3: error
       |obj_in_sub 2.12: error
       |obj_in_sub 2.13: error; prefix XtensionTreeT
       |obj_in_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.Term).maybeParseWith($M.dialects.Scala213)",
    List("XtensionTreeT"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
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
    s"(??? : $M.Term).maybeParseAs[$M.Stat]",
    List("XtensionTree"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |none 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; prefix XtensionTree
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |meta 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |meta 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |member 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |member 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |member 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |sub 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |sub 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; prefix XtensionTree
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |meta_and_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |meta_in_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |member_in_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]
       |member_and_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._; prefix XtensionTree
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Stat]; unused scala.meta.parsers._
       |meta_and_sub 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Stat]
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTree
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
       |sub_and_obj 2.13: error; prefix XtensionTree
       |sub_and_obj 3: error
       |obj_and_sub 2.12: error
       |obj_and_sub 2.13: error; prefix XtensionTree
       |obj_and_sub 3: error
       |sub_in_obj 2.12: error
       |sub_in_obj 2.13: error; prefix XtensionTree
       |sub_in_obj 3: error
       |obj_in_sub 2.12: error
       |obj_in_sub 2.13: error; prefix XtensionTree
       |obj_in_sub 3: error""".stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).reparseAs[$M.Term]",
    List("XtensionTree"),
    Some("parsers"),
    obj = Some("ParserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |none 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; prefix XtensionTree
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |meta 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |member 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTree
       |sub 3: error
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |sub_in_tok 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._; prefix XtensionTree
       |sub_in_tok 3: error
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTree; type scala.meta.package.Parsed[scala.meta.Term]; unused scala.meta.parsers._
       |meta_and_sub 3: ok; pick scala.meta.XtensionTree; type scala.meta.parsers.Parsed[scala.meta.Term]
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTree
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
       |sub_and_obj 2.13: error; prefix XtensionTree
       |sub_and_obj 3: error
       |obj_and_sub 2.12: error
       |obj_and_sub 2.13: error; prefix XtensionTree
       |obj_and_sub 3: error
       |sub_in_obj 2.12: error
       |sub_in_obj 2.13: error; prefix XtensionTree
       |sub_in_obj 3: error
       |obj_in_sub 2.12: error
       |obj_in_sub 2.13: error; prefix XtensionTree
       |obj_in_sub 3: error""".stripMargin
  }

  check(
    Row(s"(??? : $M.Name).isDefinition", List("XtensionTreesName"), Some("trees"), internal = true),
  ) {
    """|none 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean; prefix XtensionTreesName
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |sub 2.12: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub 2.13: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub 3: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |meta_and_int 2.12: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_int 2.13: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.XtensionTreesName; type Boolean; unused scala.meta._; prefix XtensionTreesName
       |meta_and_int 3: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.XtensionTreesName; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.trees._; prefix XtensionTreesName
       |meta_and_sub 3: ok; pick scala.meta.trees.XtensionTreesName; type Boolean""".stripMargin
  }

  check(Row(
    s"(??? : $M.Term.Name).isDefinition",
    List("XtensionTreesName"),
    Some("trees"),
    internal = true,
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |none 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean; prefix XtensionTreesName
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |sub 2.12: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub 2.13: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub 3: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_in_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean
       |member_and_tok 3: ok; pick scala.meta.XtensionTreesName; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.trees.XtensionTreesName; type Boolean
       |meta_and_int 2.12: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.XtensionTreesName; type Boolean; unused scala.meta._
       |meta_and_int 2.13: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.XtensionTreesName; type Boolean; unused scala.meta._; prefix XtensionTreesName
       |meta_and_int 3: ok; pick scala.meta.internal.trees.XtensionTreesString, scala.meta.XtensionTreesName; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreesName; type Boolean
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreesName; type Boolean; unused scala.meta._, scala.meta.trees._; prefix XtensionTreesName
       |meta_and_sub 3: ok; pick scala.meta.trees.XtensionTreesName; type Boolean""".stripMargin
  }

  check(Row(
    s"{ val c: $M.Term.ArgClause = List.empty[$M.Term]; c }",
    List("termValuesToArgClauseWithDialect"),
    Some("trees"),
  )) {
    """|none 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |none 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; prefix termValuesToArgClauseWithDialect
       |none 3: error
       |meta 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta 3: ok; pick scala.meta.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |member 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |member 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |member 3: ok; pick scala.meta.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |sub 2.12: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |sub 2.13: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |sub 3: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |meta_and_tok 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta_and_tok 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta_and_tok 3: ok; pick scala.meta.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |meta_in_tok 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta_in_tok 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta_in_tok 3: ok; pick scala.meta.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |member_in_tok 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |member_in_tok 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |member_in_tok 3: ok; pick scala.meta.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |member_and_tok 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |member_and_tok 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |member_and_tok 3: ok; pick scala.meta.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |sub_in_tok 2.12: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |sub_in_tok 2.13: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |sub_in_tok 3: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause
       |meta_and_sub 2.12: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause
       |meta_and_sub 2.13: ok; pick scala.meta.termValuesToArgClauseWithDialect; type meta.Term.ArgClause; unused scala.meta._, scala.meta.trees._; prefix termValuesToArgClauseWithDialect
       |meta_and_sub 3: ok; pick scala.meta.trees.termValuesToArgClauseWithDialect; type scala.meta.Term.ArgClause"""
      .stripMargin
  }

  check(Row(
    s"{ val l: List[$M.Term] = (??? : $M.Term.ArgClause); l }",
    List("termArgsToValues"),
    Some("trees"),
  )) {
    """|none 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |none 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]; prefix termArgsToValues
       |none 3: error
       |meta 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta 3: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member 3: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |sub 2.12: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]
       |sub 2.13: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]
       |sub 3: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]
       |meta_and_tok 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta_and_tok 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta_and_tok 3: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta_in_tok 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta_in_tok 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta_in_tok 3: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member_in_tok 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member_in_tok 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member_in_tok 3: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member_and_tok 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member_and_tok 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |member_and_tok 3: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |sub_in_tok 2.12: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]
       |sub_in_tok 2.13: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]
       |sub_in_tok 3: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]
       |meta_and_sub 2.12: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]
       |meta_and_sub 2.13: ok; pick scala.meta.termArgsToValues; type List[scala.meta.Term]; unused scala.meta._, scala.meta.trees._; prefix termArgsToValues
       |meta_and_sub 3: ok; pick scala.meta.trees.termArgsToValues; type List[scala.meta.Term]"""
      .stripMargin
  }

  check(Row(
    s"{ val c: $M.Term.ParamClause = List.empty[$M.Term.Param]; c }",
    List("termValuesToParamClauseWithDialect"),
    Some("trees"),
  )) {
    """|none 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |none 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; prefix termValuesToParamClauseWithDialect
       |none 3: error
       |meta 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta 3: ok; pick scala.meta.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |member 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |member 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |member 3: ok; pick scala.meta.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |sub 2.12: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |sub 2.13: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |sub 3: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |meta_and_tok 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta_and_tok 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta_and_tok 3: ok; pick scala.meta.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |meta_in_tok 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta_in_tok 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta_in_tok 3: ok; pick scala.meta.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |member_in_tok 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |member_in_tok 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |member_in_tok 3: ok; pick scala.meta.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |member_and_tok 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |member_and_tok 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |member_and_tok 3: ok; pick scala.meta.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |sub_in_tok 2.12: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |sub_in_tok 2.13: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |sub_in_tok 3: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause
       |meta_and_sub 2.12: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause
       |meta_and_sub 2.13: ok; pick scala.meta.termValuesToParamClauseWithDialect; type meta.Term.ParamClause; unused scala.meta._, scala.meta.trees._; prefix termValuesToParamClauseWithDialect
       |meta_and_sub 3: ok; pick scala.meta.trees.termValuesToParamClauseWithDialect; type scala.meta.Term.ParamClause"""
      .stripMargin
  }

  check(Row(
    s"(??? : $M.Tree).collect { case t => t }",
    List("XtensionCollectionLikeUI"),
    Some("transversers"),
    obj = Some("TransverserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |none 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]; prefix XtensionCollectionLikeUI
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta 3: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member 3: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |sub 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |sub 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_and_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_in_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member_in_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |member_and_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |sub_in_tok 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |sub_in_tok 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |sub_in_tok 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type List[scala.meta.Tree]; unused scala.meta._, scala.meta.transversers._; prefix XtensionCollectionLikeUI
       |meta_and_sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type List[scala.meta.Tree]
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionCollectionLikeUI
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
    s"(??? : $M.Tree).transform { case t => t }",
    List("XtensionCollectionLikeUI"),
    Some("transversers"),
    obj = Some("TransverserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |none 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree; prefix XtensionCollectionLikeUI
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta 3: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member 3: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |sub 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |sub 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_and_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_in_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member_in_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member_in_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member_in_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member_and_tok 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member_and_tok 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |member_and_tok 3: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |sub_in_tok 2.12: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |sub_in_tok 2.13: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |sub_in_tok 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionCollectionLikeUI; type scala.meta.Tree; unused scala.meta._, scala.meta.transversers._; prefix XtensionCollectionLikeUI
       |meta_and_sub 3: ok; pick scala.meta.transversers.XtensionCollectionLikeUI; type scala.meta.Tree
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionCollectionLikeUI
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
    s"(??? : $M.Tree).dfs(_ => ())",
    List("XtensionTreeTraversalOps"),
    Some("transversers"),
    obj = Some("TransverserImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |none 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit; prefix XtensionTreeTraversalOps
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta 3: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member 3: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |sub 2.12: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |sub 2.13: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |sub 3: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |sub_in_tok 3: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeTraversalOps; type Unit; unused scala.meta._, scala.meta.transversers._; prefix XtensionTreeTraversalOps
       |meta_and_sub 3: ok; pick scala.meta.transversers.XtensionTreeTraversalOps; type Unit
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTreeTraversalOps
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

  check(
    Row(s"(??? : $M.Term).withDialectIfRootAndNotSet", List("XtensionTreeLike"), Some("transversers")),
  ) {
    """|none 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |none 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term; prefix XtensionTreeLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta 3: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member 3: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |sub 2.12: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term
       |sub 2.13: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term
       |sub 3: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta_and_tok 3: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta_in_tok 3: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member_in_tok 3: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |member_and_tok 3: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |sub_in_tok 2.12: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term
       |sub_in_tok 2.13: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term
       |sub_in_tok 3: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTreeLike; type scala.meta.Term; unused scala.meta._, scala.meta.transversers._; prefix XtensionTreeLike
       |meta_and_sub 3: ok; pick scala.meta.transversers.XtensionTreeLike; type scala.meta.Term"""
      .stripMargin
  }

  check(Row(
    s"(??? : $Tok).isBackquoted",
    List("tokens.TokenExtensions"),
    Some("tokens"),
    obj = Some("TokenImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |none 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; prefix TokenExtensions
       |none 3: error
       |meta 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._; prefix TokenExtensions
       |meta 3: error
       |member 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._; prefix TokenExtensions
       |meta_and_tok 3: error
       |meta_in_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._; prefix TokenExtensions
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_in_tok 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_and_tok 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_sub 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_sub 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix TokenExtensions
       |obj 3: error
       |meta_and_obj 2.12: error
       |meta_and_obj 2.13: error; prefix TokenExtensions
       |meta_and_obj 3: error
       |obj_and_meta 2.12: error
       |obj_and_meta 2.13: error; prefix TokenExtensions
       |obj_and_meta 3: error
       |meta_in_obj 2.12: error
       |meta_in_obj 2.13: error; prefix TokenExtensions
       |meta_in_obj 3: error
       |obj_in_meta 2.12: error
       |obj_in_meta 2.13: error; prefix TokenExtensions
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
       |member 2.12: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member 2.13: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member 3: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |sub 2.12: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |sub 2.13: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |sub 3: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |meta_and_tok 2.12: error
       |meta_and_tok 2.13: error
       |meta_and_tok 3: error
       |meta_in_tok 2.12: error
       |meta_in_tok 2.13: error
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member_in_tok 3: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |member_and_tok 3: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.tokens.StringExtensions; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.tokens.StringExtensions; type Boolean; unused scala.meta._
       |meta_and_sub 2.13: ok; pick scala.meta.tokens.StringExtensions; type Boolean; unused scala.meta._
       |meta_and_sub 3: ok; pick scala.meta.tokens.StringExtensions; type Boolean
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
    s"(??? : $Tok.Ident).isBackquoted",
    List("tokens.TokenExtensions"),
    Some("tokens"),
    obj = Some("TokenImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |none 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; prefix TokenExtensions
       |none 3: error
       |meta 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._; prefix TokenExtensions
       |meta 3: error
       |member 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |meta_and_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._; prefix TokenExtensions
       |meta_and_tok 3: error
       |meta_in_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_in_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._; prefix TokenExtensions
       |meta_in_tok 3: error
       |member_in_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_in_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_in_tok 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_and_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_and_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |member_and_tok 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub_in_tok 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub_in_tok 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |sub_in_tok 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |meta_and_sub 2.12: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_sub 2.13: ok; pick scala.meta.tokens.TokenExtensions; type Boolean; unused scala.meta._
       |meta_and_sub 3: ok; pick scala.meta.tokens.TokenExtensions; type Boolean
       |obj 2.12: error
       |obj 2.13: error; prefix TokenExtensions
       |obj 3: error
       |meta_and_obj 2.12: error
       |meta_and_obj 2.13: error; prefix TokenExtensions
       |meta_and_obj 3: error
       |obj_and_meta 2.12: error
       |obj_and_meta 2.13: error; prefix TokenExtensions
       |obj_and_meta 3: error
       |meta_in_obj 2.12: error
       |meta_in_obj 2.13: error; prefix TokenExtensions
       |meta_in_obj 3: error
       |obj_in_meta 2.12: error
       |obj_in_meta 2.13: error; prefix TokenExtensions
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
    s"""q"x"""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type meta.Term.Name
       |meta 2.13: ok; type meta.Term.Name
       |meta 3: ok; type scala.meta.Term.Name
       |member 2.12: ok; type meta.Term.Name
       |member 2.13: ok; type meta.Term.Name
       |member 3: error
       |sub 2.12: ok; type meta.Term.Name
       |sub 2.13: ok; type meta.Term.Name
       |sub 3: ok; type scala.meta.Term.Name
       |meta_and_tok 2.12: ok; type meta.Term.Name
       |meta_and_tok 2.13: ok; type meta.Term.Name
       |meta_and_tok 3: ok; type scala.meta.Term.Name
       |meta_in_tok 2.12: ok; type meta.Term.Name
       |meta_in_tok 2.13: ok; type meta.Term.Name
       |meta_in_tok 3: ok; type scala.meta.Term.Name
       |member_in_tok 2.12: ok; type meta.Term.Name
       |member_in_tok 2.13: ok; type meta.Term.Name
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type meta.Term.Name
       |member_and_tok 2.13: ok; type meta.Term.Name
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type meta.Term.Name
       |sub_in_tok 2.13: ok; type meta.Term.Name
       |sub_in_tok 3: ok; type scala.meta.Term.Name
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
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
    s"""(??? : $M.Tree) match { case q"x" => 1; case _ => 0 }""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type Int
       |meta 2.13: ok; type Int
       |meta 3: ok; type (1 : Int) | (0 : Int)
       |member 2.12: ok; type Int
       |member 2.13: ok; type Int
       |member 3: error
       |sub 2.12: ok; type Int
       |sub 2.13: ok; type Int
       |sub 3: ok; type (1 : Int) | (0 : Int)
       |meta_and_tok 2.12: ok; type Int
       |meta_and_tok 2.13: ok; type Int
       |meta_and_tok 3: ok; type (1 : Int) | (0 : Int)
       |meta_in_tok 2.12: ok; type Int
       |meta_in_tok 2.13: ok; type Int
       |meta_in_tok 3: ok; type (1 : Int) | (0 : Int)
       |member_in_tok 2.12: ok; type Int
       |member_in_tok 2.13: ok; type Int
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type Int
       |member_and_tok 2.13: ok; type Int
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type Int
       |sub_in_tok 2.13: ok; type Int
       |sub_in_tok 3: ok; type (1 : Int) | (0 : Int)
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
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
    s"""t"Int"""",
    List("XtensionQuasiquoteType"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type meta.Type.Name
       |meta 2.13: ok; type meta.Type.Name
       |meta 3: ok; type scala.meta.Type.Name
       |member 2.12: ok; type meta.Type.Name
       |member 2.13: ok; type meta.Type.Name
       |member 3: error
       |sub 2.12: ok; type meta.Type.Name
       |sub 2.13: ok; type meta.Type.Name
       |sub 3: ok; type scala.meta.Type.Name
       |meta_and_tok 2.12: ok; type meta.Type.Name
       |meta_and_tok 2.13: ok; type meta.Type.Name
       |meta_and_tok 3: ok; type scala.meta.Type.Name
       |meta_in_tok 2.12: ok; type meta.Type.Name
       |meta_in_tok 2.13: ok; type meta.Type.Name
       |meta_in_tok 3: ok; type scala.meta.Type.Name
       |member_in_tok 2.12: ok; type meta.Type.Name
       |member_in_tok 2.13: ok; type meta.Type.Name
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type meta.Type.Name
       |member_and_tok 2.13: ok; type meta.Type.Name
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type meta.Type.Name
       |sub_in_tok 2.13: ok; type meta.Type.Name
       |sub_in_tok 3: ok; type scala.meta.Type.Name
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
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
    s"""(??? : $M.Tree) match { case q"$$a" => a; case _ => ??? }""",
    List("XtensionQuasiquoteTerm"),
    Some("quasiquotes"),
    obj = Some("QuasiquoteImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; type scala.meta.Stat
       |meta 2.13: ok; type scala.meta.Stat
       |meta 3: ok; type scala.meta.Stat
       |member 2.12: ok; type scala.meta.Stat
       |member 2.13: ok; type scala.meta.Stat
       |member 3: error
       |sub 2.12: ok; type scala.meta.Stat
       |sub 2.13: ok; type scala.meta.Stat
       |sub 3: ok; type scala.meta.Stat
       |meta_and_tok 2.12: ok; type scala.meta.Stat
       |meta_and_tok 2.13: ok; type scala.meta.Stat
       |meta_and_tok 3: ok; type scala.meta.Stat
       |meta_in_tok 2.12: ok; type scala.meta.Stat
       |meta_in_tok 2.13: ok; type scala.meta.Stat
       |meta_in_tok 3: ok; type scala.meta.Stat
       |member_in_tok 2.12: ok; type scala.meta.Stat
       |member_in_tok 2.13: ok; type scala.meta.Stat
       |member_in_tok 3: error
       |member_and_tok 2.12: ok; type scala.meta.Stat
       |member_and_tok 2.13: ok; type scala.meta.Stat
       |member_and_tok 3: error
       |sub_in_tok 2.12: ok; type scala.meta.Stat
       |sub_in_tok 2.13: ok; type scala.meta.Stat
       |sub_in_tok 3: ok; type scala.meta.Stat
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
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
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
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
    s"{ def f[T: $M.prettyprinters.Structure](x: T) = x.structure; () }",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |meta 3: ok; pick scala.meta.XtensionStructure; type Unit
       |member 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |member 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |member 3: ok; pick scala.meta.XtensionStructure; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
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
    s"{ def f[T: $M.prettyprinters.Reprint](x: T) = x.reprint(); () }",
    List("XtensionReprint"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionReprint; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionReprint; type Unit
       |meta 3: ok; pick scala.meta.XtensionReprint; type Unit
       |member 2.12: ok; pick scala.meta.XtensionReprint; type Unit
       |member 2.13: ok; pick scala.meta.XtensionReprint; type Unit
       |member 3: ok; pick scala.meta.XtensionReprint; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionReprint; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionReprint; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionReprint; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionReprint; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionReprint; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionReprint; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionReprint; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionReprint; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionReprint; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionReprint; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionReprint; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionReprint; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionReprint; type Unit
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
    s"{ def f[T: $M.classifiers.Classifiable, U](x: T)(implicit c: $M.classifiers.Classifier[T, U]) = x.is[U]; () }",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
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
    s"{ def f[T: $M.classifiers.Classifiable, U](x: Option[T])(implicit c: $M.classifiers.Classifier[T, U]) = x.isOpt[U]; () }",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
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
    s"{ def f[T: $M.classifiers.Classifiable, U](x: Option[T])(implicit c: $M.classifiers.Classifier[T, U]) = x.is[U]; () }",
    List("XtensionOptionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionOptionClassifiable; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionOptionClassifiable; type Unit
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
    s"{ def f[T: $M.prettyprinters.Syntax](x: T) = x.show[$M.prettyprinters.Syntax]; () }",
    List("XtensionShow"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionShow; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionShow; type Unit
       |meta 3: ok; pick scala.meta.XtensionShow; type Unit
       |member 2.12: ok; pick scala.meta.XtensionShow; type Unit
       |member 2.13: ok; pick scala.meta.XtensionShow; type Unit
       |member 3: ok; pick scala.meta.XtensionShow; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionShow; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionShow; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionShow; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionShow; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionShow; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionShow; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionShow; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionShow; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionShow; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionShow; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionShow; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionShow; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionShow; type Unit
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
    s"{ def f[T <: $M.Tree: $M.prettyprinters.Syntax](x: T) = x.syntax; () }",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |none 2.13: ok; pick scala.meta.XtensionSyntax; type Unit; prefix XtensionSyntax
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionSyntax; type Unit; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionSyntax
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionSyntax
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
    s"{ def f[T <: $Tok: $M.classifiers.Classifiable](x: T) = x.is[$Tok.Ident]; () }",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |none 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit; prefix XtensionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit; unused scala.meta._, scala.meta.classifiers._; prefix XtensionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionClassifiable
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
    "(??? : ClientOwn).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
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
    "(??? : ClientTypes.Trees).structure",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionStructure; type String
       |none 2.13: ok; pick scala.meta.XtensionStructure; type String; prefix XtensionStructure
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta 3: ok; pick scala.meta.XtensionStructure; type String
       |member 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member 3: ok; pick scala.meta.XtensionStructure; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionStructure; type String
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionStructure; type String; unused scala.meta._, scala.meta.prettyprinters._; prefix XtensionStructure
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type String
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionStructure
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
    s"{ def f[T: $M.prettyprinters.Structure](x: List[T]) = x.structure; () }",
    List("XtensionStructure"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |meta 3: ok; pick scala.meta.XtensionStructure; type Unit
       |member 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |member 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |member 3: ok; pick scala.meta.XtensionStructure; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionStructure; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionStructure; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionStructure; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionStructure; type Unit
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
    "(??? : ClientExt).syntax",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("PrettyprinterImplicits"),
  )) {
    """|none 2.12: ok; pick ClientExt.ClientExtOps; type String
       |none 2.13: ok; pick ClientExt.ClientExtOps; type String
       |none 3: ok; pick ClientExt.ClientExtOps; type String
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta 3: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type String
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type String
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
       |meta_and_sub 2.12: ok; pick ClientExt.ClientExtOps; type String
       |meta_and_sub 2.13: ok; pick ClientExt.ClientExtOps; type String; unused scala.meta._, scala.meta.prettyprinters._
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type String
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
    s"{ def f[U](implicit c: $M.classifiers.Classifier[ClientBox[$M.Term], U]) = (??? : ClientBox[$M.Term]).is[U]; () }",
    List("XtensionClassifiable"),
    Some("classifiers"),
    obj = Some("ClassifierImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |none 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit; prefix XtensionClassifiable
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |sub 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionClassifiable; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |sub_in_tok 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionClassifiable; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionClassifiable; type Unit; unused scala.meta._, scala.meta.classifiers._; prefix XtensionClassifiable
       |meta_and_sub 3: ok; pick scala.meta.classifiers.XtensionClassifiable; type Unit
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionClassifiable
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
    s"{ def f[T](x: T)(implicit c: $M.common.Convert[T, $M.inputs.Input]) = x.tokenize; () }",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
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
    "(??? : ClientIn).tokenize",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type scala.meta.tokenizers.Tokenized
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
    s"{ def f[T <: $M.inputs.Input](x: T)(implicit c: $M.common.Convert[T, $M.inputs.Input]) = x.tokenize; () }",
    List("XtensionTokenizeInputLike"),
    Some("tokenizers"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |none 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit; prefix XtensionTokenizeInputLike
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |sub 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |sub_in_tok 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |meta_and_sub 2.12: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit
       |meta_and_sub 2.13: ok; pick scala.meta.XtensionTokenizeInputLike; type Unit; unused scala.meta._, scala.meta.tokenizers._; prefix XtensionTokenizeInputLike
       |meta_and_sub 3: ok; pick scala.meta.tokenizers.XtensionTokenizeInputLike; type Unit
       |obj 2.12: error
       |obj 2.13: error; prefix XtensionTokenizeInputLike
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
    s"{ def f[T <: AnyRef: $M.prettyprinters.Syntax](x: T) = x.syntax; () }",
    List("XtensionSyntax"),
    Some("prettyprinters"),
    obj = Some("TokenizerImplicits"),
  )) {
    """|none 2.12: error
       |none 2.13: error
       |none 3: error
       |meta 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |sub 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |meta_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_and_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |meta_in_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_in_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 2.12: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 2.13: ok; pick scala.meta.XtensionSyntax; type Unit
       |member_and_tok 3: ok; pick scala.meta.XtensionSyntax; type Unit
       |sub_in_tok 2.12: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub_in_tok 2.13: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |sub_in_tok 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
       |meta_and_sub 2.12: error
       |meta_and_sub 2.13: error
       |meta_and_sub 3: ok; pick scala.meta.prettyprinters.XtensionSyntax; type Unit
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

}
