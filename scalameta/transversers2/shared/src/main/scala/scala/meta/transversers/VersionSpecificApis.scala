package scala.meta
package transversers

import scala.annotation.nowarn

// TODO: drop in a release that breaks binary compatibility
private[meta] trait VersionSpecificApis {

  @deprecated("XtensionTreeTransversers does not have methods", ">4.17.4")
  def XtensionTreeTransversers(tree: Tree): XtensionTreeTransversers =
    new XtensionTreeTransversers(tree)

  @nowarn("cat=unused-params")
  class XtensionTreeTransversers(self: Tree)

}
