package scala.meta.internal.semanticdb.scalac

trait VersionSpecificOps {
  self: SemanticdbOps =>

  object OriginalTreeOf {
    def unapply[T: Attachable](carrier: T): Option[g.Tree] = carrier.attachments
      .get[g.analyzer.OriginalTreeAttachment].map(_.original)
  }

  object AssignOrNamedArg {

    def unapply(gtree: g.Tree): Option[(g.Tree, g.Tree)] = gtree match {
      case gtree: g.NamedArg => Some((gtree.lhs, gtree.rhs))
      case gtree: g.Assign => Some((gtree.lhs, gtree.rhs))
      case _ => None
    }

  }

  /** whether `gsym` is the `val` into which scalac moves a qualifier that it stabilizes */
  def isStabilizer(gsym: g.Symbol): Boolean = gsym.isArtifact &&
    gsym.name.startsWith(g.nme.STABILIZER_PREFIX)

}
