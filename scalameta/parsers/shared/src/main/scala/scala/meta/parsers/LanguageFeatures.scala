package scala.meta
package parsers

import scala.meta.internal.tokenizers.{DialectFeatures, DirectiveReader}

import scala.annotation.tailrec

object LanguageFeatures {

  /** Returns the language features that the tree turns on. */
  def enabled(tree: Tree.WithStats): Set[String] = {
    val names = Set.newBuilder[String]
    tree match {
      case t: Source =>
        val tokens = trees.Origin.parsedTokensOrNull(t.origin)
        if (tokens ne null) names ++= DirectiveReader.read(tokens)
      case _ =>
    }
    // `label` is the name after `language.`, or `null`
    @tailrec
    def addNames(importees: List[Importee], label: String): Unit = importees match {
      case (x: Importee.Name) :: rest =>
        names += DialectFeatures.featureName(label, x.name.value)
        addNames(rest, label)
      case _ :: rest => addNames(rest, label)
      case _ =>
    }
    def add(imp: Importer, label: String): Unit =
      if ((null eq label) || DialectFeatures.isSubCategory(label))
        addNames(imp.clause.importees, label)
    @tailrec
    def processImporters(imps: List[Importer]): Unit = imps match {
      case head :: rest =>
        head.ref match {
          case r if isLanguage(r) => add(head, null)
          case r: Term.Select if isLanguage(r.qual) => add(head, r.name.value)
          case _ =>
        }
        processImporters(rest)
      case _ =>
    }
    def processStat(stat: Stat): Unit = stat match {
      case t: Import => processImporters(t.importers)
      case t: Tree.WithStats => processStats(t.stats)
      case _ =>
    }
    @tailrec
    def processStats(stats: List[Stat]): Unit = stats match {
      case head :: rest =>
        processStat(head)
        processStats(rest)
      case _ =>
    }
    processStats(tree.stats)
    names.result()
  }

  private def isLanguage(ref: Term): Boolean = spellsPath(ref, DialectFeatures.Path.length)

  @tailrec
  private def spellsPath(ref: Term, end: Int): Boolean = ref match {
    case t: Term.Select => end > 1 && t.name.value == DialectFeatures.Path(end - 1) &&
      spellsPath(t.qual, end - 1)
    case t: Term.Name => t.value == DialectFeatures.Path(end - 1)
    case _ => false
  }

}
