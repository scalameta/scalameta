package scala.meta.internal.parsers

import scala.meta.tokens.Token
import scala.meta.{Dialect, Mod}

import java.util as ju

class SoftKeywords(dialect: Dialect) {

  import Keywords.*

  /** A soft modifier that the scanner found; `mod` builds its tree. */
  trait KwModBase {
    def mod(): Mod.Soft
  }

  abstract class KwMod[+A <: Mod.Soft](val isEnabled: Boolean, newMod: => A)
      extends IsWithName(isEnabled, newMod.kw) with KwModBase {
    def mod(): A = newMod
  }

  object KwUsing extends KwMod(dialect.allowGivenUsing, Mod.Using())
  object KwInline extends KwMod(dialect.allowInlineMods, Mod.Inline())
  object KwOpaque extends KwMod(dialect.allowOpaqueTypes, Mod.Opaque())
  object KwOpen extends KwMod(dialect.allowOpenClass, Mod.Open())
  object KwTransparent extends KwMod(dialect.allowInlineMods, Mod.Transparent())
  object KwInfix extends KwMod(dialect.allowInfixMods, Mod.Infix())
  object KwErased extends KwMod(dialect.allowErasedDefs, Mod.Erased())
  object KwTracked extends KwMod(dialect.allowTrackedParameters, Mod.Tracked())
  object KwInto extends KwMod(dialect.allowParameterTypeConversions, Mod.Into())

  final class KwModUnknown(kw: String) extends KwModBase {
    def mod(): Mod.Soft = Mod.SoftUnknown(kw)
  }

  object KwAs extends IsWithName(dialect.allowAsForImportRename, "as")
  object KwDerives extends IsWithName(dialect.allowDerives, "derives")
  object KwEnd extends IsWithName(dialect.allowEndMarker, "end")
  object KwExtension extends IsWithName(dialect.allowExtensionMethods, "extension")

  object KwPureFunctionArrow extends IsWithName(dialect.allowPureFunctions, Token.pureFunctionArrow)
  object KwPureContextFunctionArrow
      extends IsWithName(dialect.allowPureFunctions, Token.pureContextFunctionArrow)

  object KwPureFunctionLikeArrow
      extends IsWithPred(
        dialect.allowPureFunctions,
        x => x == Token.pureFunctionArrow || x == Token.pureContextFunctionArrow,
      )

  object StarSplice extends IsWithName(dialect.allowPostfixStarVarargSplices, "*")

  object StarAsTypePlaceholder
      extends AsWithFunc(
        dialect.allowStarAsTypePlaceholder,
        {
          case "*" => Some(None)
          case "+*" => Some(Some(Mod.Covariant()))
          case "-*" => Some(Some(Mod.Contravariant()))
          case _ => None
        },
      )

  object QuestionMarkAsTypeWildcard extends IsWithName(dialect.allowQuestionMarkAsTypeWildcard, "?")

  private val kwModMap: ju.HashMap[String, KwMod[Mod.Soft]] = {
    val map = new ju.HashMap[String, KwMod[Mod.Soft]]
    def add(mods: KwMod[Mod.Soft]*): Unit = mods.foreach(x => if (x.isEnabled) map.put(x.name, x))
    add(KwOpen, KwInfix, KwInline, KwOpaque, KwTransparent, KwErased, KwTracked, KwInto, KwUsing)
    map
  }

  /** The soft modifier keyword that `name` spells in this dialect, or null. */
  def asKwMod(name: String): KwMod[Mod.Soft] = kwModMap.get(name)

}
