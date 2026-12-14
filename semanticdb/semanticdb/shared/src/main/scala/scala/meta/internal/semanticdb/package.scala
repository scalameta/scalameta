package scala.meta.internal

package object semanticdb {

  val NoType = Type.Empty
  val NoConstant = Constant.Empty
  val NoSignature = Signature.Empty
  val NoTree = Tree.Empty
  val NoAccess = Access.Empty

  private[meta] val LocalSymbolFlag: Long = 1L << SymbolInformation.Flag.LOCAL_SYMBOL.value

}
