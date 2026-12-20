package scala.meta
package internal
package trees

import org.scalameta.internal.{AdtHelpers, MacroCompat}

import scala.annotation.{StaticAnnotation, tailrec}
import scala.collection.mutable.ListBuffer
import scala.language.experimental.macros
import scala.math.Ordered.orderingToOrdered
import scala.reflect.macros.whitebox.Context
import scala.util.control.NonFatal

// @ast is a specialized version of @org.scalameta.adt.leaf for scala.meta ASTs.
class ast extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro AstNamerMacros.impl
}

class AstNamerMacros(val c: Context) extends Reflection with CommonNamerMacros {

  import AstNamerMacros.*
  import c.universe.*
  import c.universe.Flag.*

  lazy val u: c.universe.type = c.universe
  lazy val mirror = c.mirror

  private class Mstats(
      val primary: ListBuffer[Tree] = ListBuffer.empty[Tree],
      val lowPrio: ListBuffer[Tree] = ListBuffer.empty[Tree],
  )

  def impl(annottees: Tree*): Tree = annottees.transformAnnottees {
    new ImplTransformer {
      override def transformClass(cdef: ClassDef, mdef: ModuleDef): List[ImplDef] = {
        val owner = c.internal.enclosingOwner
        val fullName = owner.fullName + "." + cdef.name.toString
        val isQuasi = isQuasiClass(cdef)
        // may not return other classes/modules at package level
        val isTopLevel = owner.isPackage
        val q"$imods class $iname[..$tparams] $ctorMods(...$rawparamss) extends { ..$earlydefns } with ..$iparents { $aself => ..$stats }" =
          cdef
        // NOTE: For stack traces, we'd like to have short class names, because stack traces print full names anyway.
        // However debugging macro expansion errors is much-much easier with full names for Api and Impl classes
        // because the typechecker only uses short names in error messages.
        // E.g. compare:
        //  class Impl needs to be abstract, since method withDenot in trait Name
        //  of type (denot: scala.meta.internal.semantic.Denotation)Impl.this.ThisType is not defined
        // and:
        //  class NameAnonymousImpl needs to be abstract, since method withDenot in trait Name
        //  of type (denot: scala.meta.internal.semantic.Denotation)NameAnonymousImpl.this.ThisType is not defined
        val descriptivePrefix = fullName.stripPrefix("scala.meta.").replace(".", "")
        val name = TypeName(descriptivePrefix + "Impl")
        val q"$mmods object $mname extends { ..$mearlydefns } with ..$mparents { $mself => ..$mstats }" =
          mdef
        val ctorParamss = ListBuffer[List[ValDef]]() // payload params
        val iself = noSelfType
        val self = aself
        val istats1 = ListBuffer[Tree]()
        val stats1 = ListBuffer[Tree]()
        val ianns1 = ListBuffer[Tree]() ++ imods.annotations
        def imods1 = imods.mapAnnotations(_ => ianns1.toList)
        def mods1 = Modifiers(FINAL, mname.toTypeName, List(SerialVersionUIDAnnotation(1L)))
        val iparents1 = ListBuffer[Tree]() ++ iparents
        def parents1 = List(tq"$iname")
        val mstats1 = ListBuffer[Tree]() ++ mstats
        val mstatsLatest = ListBuffer[Tree]()
        val mstats1LowPriority = ListBuffer.empty[Tree]
        val mstatsLatestLowPriority = ListBuffer.empty[Tree]
        val manns1 = ListBuffer[Tree]() ++ mmods.annotations
        def mmods1 = mmods.mapAnnotations(_ => manns1.toList)
        val quasiExtraAbstractDefs = ListBuffer[ValOrDefDef]()

        // step 1: validate the shape of the class
        if (imods.hasFlag(SEALED)) c.abort(cdef.pos, "sealed is redundant for @ast classes")
        if (imods.hasFlag(FINAL)) c.abort(cdef.pos, "final is redundant for @ast classes")
        if (imods.hasFlag(CASE)) c.abort(cdef.pos, "case is redundant for @ast classes")
        if (imods.hasFlag(ABSTRACT)) c.abort(cdef.pos, "@ast classes cannot be abstract")
        if (ctorMods.flags != NoFlags) c
          .abort(cdef.pos, "@ast classes must define a public primary constructor")
        if (rawparamss.isEmpty) c
          .abort(cdef.pos, "@leaf classes must define a non-empty parameter list")
        if (rawparamss.lengthCompare(1) > 0) c
          .abort(cdef.pos, "@leaf classes must define a single parameter list")
        val params: List[ValDef] = rawparamss.head

        // step 1a: identify modified fields of the class
        val (versionedParams, paramsVersions, apiParams, apiVersionedParams) =
          if (isQuasi) (Nil, Nil, params, Nil) else getVersionedParams(params, stats)
        val builderOnlyParams = params.filterNot(apiParams.contains)
        val replacedFields = versionedParams.flatMap(_.replaced.flatMap(field =>
          field.oldDefs.map { case (oldDef, _) => field.version -> oldDef },
        ))
        val mstatsPerVersion = paramsVersions.map(ver => (ver, new Mstats()))
        def paramsForVersion(v: Version): List[ValDef] =
          positionVersionedParams(versionedParams.flatMap(_.getApplyDeclDefnBefore(v)._1))

        // step 2: validate the body of the class

        var needCopies = !isQuasi
        val importsBuilder = List.newBuilder[Import]

        stats.foreach {
          case x: Import => importsBuilder += x
          case x: DefDef if !isQuasi && x.name == TermName("copy") =>
            istats1 += x
            needCopies = false
          case x: ValOrDefDef =>
            if (x.mods.hasFlag(Flag.ABSTRACT) || x.rhs.isEmpty) c
              .abort(x.pos, "definition without a value")
            val p = replacedFields.collectFirst { case (version, `x`) =>
              val mods = x.mods.mapAnnotations(getDeprecatedAnno(version) :: _)
              q"$mods def ${x.name}: ${x.tpt} = ${x.rhs}"
            }.getOrElse(x)
            if (x.mods.hasFlag(Flag.FINAL)) istats1 += p else quasiExtraAbstractDefs += p
          case x => c.abort(x.pos, "only definitions are allowed in @ast classes")
        }
        val imports = importsBuilder.result()

        istats1 ++= imports
        mstats1 ++= imports
        stats1 ++= imports
        stats1 ++= quasiExtraAbstractDefs

        def istatsAdd(decl: ValOrDefDef): Unit = {
          istats1 += decl
          if (!isQuasi) quasiExtraAbstractDefs += decl
        }

        // step 4: implement the unimplemented methods in InternalTree (part 1)
        val privateFields = getPrivateFields(iname)
        val privateFieldsList = privateFields.asList
        val privateParams = privateFieldsList.map(_.field)

        val prototypeParam = privateFields.prototype.field
        val parentParam = privateFields.parent.field
        val originParam = privateFields.origin.field
        val begCommentParam = privateFields.begComment.field
        val endCommentParam = privateFields.endComment.field
        val commentParams = List(begCommentParam, endCommentParam)

        val privateApplyParamsBuilder = new ListBuffer[ValOrDefDef] // so we can continue appending
        var privateFieldsVersion: Version = null
        val privateApplyParamssBuilder = IndexedSeq.newBuilder[(Version, List[ValOrDefDef])]
        def flushPrivateApplyParamssBuilder(): Unit = {
          val res = privateApplyParamsBuilder.toList
          if (res.nonEmpty) privateApplyParamssBuilder += privateFieldsVersion -> res
        }
        val privateBodyForCopyBuilder = List.newBuilder[Tree]
        privateFieldsList.foreach { f =>
          val version = f.version
          if (version eq null) require(privateFieldsVersion eq null)
          else {
            if (privateFieldsVersion ne null) {
              val cmp = Version.ordering.compare(version, privateFieldsVersion)
              if (cmp > 0) flushPrivateApplyParamssBuilder() else require(cmp == 0)
            }
            privateFieldsVersion = version

            val p = f.field

            istats1 += declareGetter(p, OVERRIDE | DEFERRED, privateFieldAnnot :: Nil)

            privateApplyParamsBuilder += p

            if (p eq originParam) privateBodyForCopyBuilder +=
              q"val ${p.name} = $OriginModule.PartialProxy(this.${p.name})"
          }
        }
        flushPrivateApplyParamssBuilder()
        val privateApplyParamss = privateApplyParamssBuilder.result()
        val privateBodyForCopy = privateBodyForCopyBuilder.result()

        val internalArgs = params.map(getParamArg)
        // the frozen API passes the default of a later field
        val apiCtorArgs = params
          .map(p => if (builderOnlyParams.contains(p)) p.rhs else getParamArg(p))
        def fullCtorCallFromPartialPrivateParams(
            pp: List[ValOrDefDef],
            fieldArgs: List[Tree] = apiCtorArgs,
        ) = {
          val args = List.newBuilder[Tree]
          privateFieldsList.foreach { pf =>
            val f = pf.field
            val useArg = (pf.version ne null) && pp.exists(_.name == f.name)
            args += (if (useArg) getParamArg(f) else f.rhs)
          }
          args ++= fieldArgs
          q"$mname._ctor(..${args.result()})"
        }
        val applyCall = fullCtorCallFromPartialPrivateParams(Nil)
        val withCommentsCall = fullCtorCallFromPartialPrivateParams(commentParams)

        // step 5: turn all parameters into vars, create getters and setters
        def getCtorParam(p: ValOrDefDef) = {
          val mods1 = p.mods.mkMutable.unPrivate.unOverride.unDefault
          q"$mods1 val ${internalize(p)}: ${p.tpt}"
        }
        ctorParamss += privateParams.map { p =>
          stats1 += q"${p.mods} def ${p.name}: ${p.tpt} = this.${internalize(p)}"
          getCtorParam(p)
        }
        ctorParamss += params.map { p =>
          istats1 += declareGetter(p, DEFERRED, astFieldAnnot :: Nil)
          stats1 += defineGetter(p, if (p.mods.hasFlag(OVERRIDE)) OVERRIDE else NoFlags)
          getCtorParam(p)
        }

        // step 6: implement the unimplemented methods in InternalTree (part 1)
        // The purpose of privateCopy is to provide extremely cheap cloning
        // in the case when a tree changes its parent (because that happens often in our framework,
        // e.g. when we create a quasiquote and then insert it into a bigger quasiquote,
        // or when we parse something and build the trees from the ground up).
        // In such a situation, we copy all private state verbatim (tokens, denotations, etc)
        // and create lazy initializers that will take care of recursively copying the children.
        // Compare this with the `copy` method (described below), which additionally flushes the private state.
        // This method is private[meta] because the state that it's managing is not supposed to be touched
        // by the users of the framework.
        val parentInternal = internalize(parentParam)
        stats1 +=
          q"""
            private[meta] def storeFieldInParent(
                parent: $TreeClass,
                destination: $StringClass
            ): Tree = {
              val tree =
                this.$parentInternal.fold {
                  this.$parentInternal = $SomeModule(parent)
                  this
                } { p =>
                  if (p eq parent) this
                  else privateCopy(parent = $SomeModule(parent))
                }
              tree
            }
          """
        stats1 +=
          q"""
            private[meta] def loadFieldForParent(parent: $TreeClass): $name = {
              if (this.$parentInternal.contains(parent)) this
              else privateCopy(parent = $SomeModule(parent))
            }
          """

        stats1 +=
          q"""
            private[meta] def privateSetOrigin(
                origin: ${originParam.tpt},
                begComment: ${begCommentParam.tpt} = this.${begCommentParam.name},
                endComment: ${endCommentParam.tpt} = this.${endCommentParam.name}
            ): $UnitClass = {
              $DataTyperMacrosModule.nullCheck(origin)
              this.${internalize(originParam)} = origin
              privateSetBegComment(begComment)
              privateSetEndComment(endComment)
            }
          """
        stats1 +=
          q"""
            private[meta] def privateSetBegComment(begComment: ${begCommentParam.tpt}): $UnitClass =
              this.${internalize(begCommentParam)} = begComment
          """
        stats1 +=
          q"""
            private[meta] def privateSetEndComment(endComment: ${endCommentParam.tpt}): $UnitClass =
              this.${internalize(endCommentParam)} = endComment
          """
        stats1 +=
          q"""
            private[meta] def privateCopyOrigin(
                origin: ${originParam.tpt},
                begComment: ${begCommentParam.tpt} = this.${begCommentParam.name},
                endComment: ${endCommentParam.tpt} = this.${endCommentParam.name}
            ): $name = {
              $DataTyperMacrosModule.nullCheck(origin)
              privateCopy(origin = origin, begComment = begComment, endComment = endComment)
            }
          """

        def getPrivateCopyArg(p: ValOrDefDef) =
          if (isShared(p)) q"this.${internalize(p)}"
          else q"$CommonTyperMacrosModule.initField(this.${internalize(p)})"
        def getPrivateCopyPrivateArg(p: ValOrDefDef) = p match {
          case `prototypeParam` => q"this"
          case `parentParam` => q"parent"
          case `originParam` => q"origin"
          case `begCommentParam` => q"begComment"
          case `endCommentParam` => q"endComment"
        }
        stats1 +=
          q"""
            private def privateCopy(
                parent: ${parentParam.tpt} = ${parentParam.name},
                origin: ${originParam.tpt} = ${originParam.name},
                begComment: ${begCommentParam.tpt} = this.${begCommentParam.name},
                endComment: ${endCommentParam.tpt} = this.${endCommentParam.name}
            ): $name = {
              new $name(
                ..${privateParams.map(getPrivateCopyPrivateArg)}
              )(..${params.map(getPrivateCopyArg)})
            }
          """

        // step 7: create the copy method
        // The purpose of this method is to provide a facility to change small parts of the tree
        // without modifying the other parts, much like the standard case class copy works.
        // In such a situation, the tree is going to be recreated.
        // NOTE: Can't generate XXX.Quasi.copy, because XXX.Quasi already inherits XXX.copy,
        // and there can't be multiple overloaded methods with default parameters.
        // Not a big deal though, since XXX.Quasi is an internal class.
        def addCopy(
            paramsToCopy: List[ValOrDefDef],
            withDefault: Boolean,
            version: Option[Version] = None,
        ): Unit = {
          val mods =
            getDeferredModifiers(version.fold(List.empty[Tree])(v => getDeprecatedAnno(v) :: Nil))
          val toCopyParams: ValOrDefDef => ValDef =
            if (withDefault) getCopyParamWithDefault else asValDecl
          val copyParams = paramsToCopy.map(toCopyParams)
          val copyWithCommentsParams =
            if (version.exists(_ <= privateFields.begComment.version)) null
            else (paramsToCopy ++ commentParams).map(toCopyParams)

          istatsAdd(q"$mods def copy(..$copyParams): $iname")
          if (copyWithCommentsParams ne null) {
            val withCommentsMods =
              if (version.isEmpty) getDeferredModifiers(deprecatedWithComments :: Nil) else mods
            istatsAdd(q"$withCommentsMods def copyWithComments(..$copyWithCommentsParams): $iname")
          }

          val privateCopyParams = version.flatMap(v =>
            privateApplyParamss.reverseIterator.collectFirst { case (pv, pp) if pv < v => pp },
          ).getOrElse(privateApplyParamss.last._2)
          val args = (privateCopyParams ++ paramsToCopy).map(getParamArg)

          // a copy of the frozen shape keeps a later field
          val isApiShape = paramsToCopy.map(_.name) == apiParams.map(_.name)
          def getCopyBody(setParams: List[ValOrDefDef]) =
            if (isApiShape) {
              val setters = setParams.map(p => q"builder.${p.name}(${p.name})")
              q"{ val builder = this.toBuilder; ..$setters; builder.result() }"
            } else q"{ ..$privateBodyForCopy; $mname.apply(..$args) }"
          stats1 += q"final override def copy(..$copyParams): $iname = ${getCopyBody(paramsToCopy)}"
          if (copyWithCommentsParams ne null) stats1 +=
            q"""
            final override def copyWithComments(..$copyWithCommentsParams): $iname =
              ${getCopyBody(paramsToCopy ++ commentParams)}
            """
        }
        if (!isQuasi) {
          val fullCopyParams = (params ++ commentParams).map(getCopyParamWithDefault)
          istatsAdd(q"private[meta] def fullCopy(..$fullCopyParams): $iname")
          stats1 +=
            q"""
            private[meta] final override def fullCopy(..$fullCopyParams): $iname = {
              $mname._ctor(..${privateParams.map(getParamArg) ++ internalArgs})
            }
            """
          if (needCopies)
            if (versionedParams.isEmpty) addCopy(apiParams, withDefault = true)
            else {
              // add primary copy with default values
              val defaultCopyParams =
                positionVersionedParams(apiVersionedParams.flatMap(_.getDefaultCopyDef()))
              addCopy(defaultCopyParams, withDefault = true)

              val defaultCopyParamNames = defaultCopyParams.map(_.name.toString).toSet
              def allInDefaults(cp: Iterable[ValDef]): Boolean = cp
                .forall(x => defaultCopyParamNames.contains(x.name.toString))

              // add full copy without defaults
              if (!allInDefaults(apiParams)) addCopy(apiParams, withDefault = false)
              // add secondary copy
              paramsVersions.filterNot(isFrozen).foreach { version =>
                val copyParams = paramsForVersion(version)
                if (copyParams.length != defaultCopyParams.length || !allInDefaults(copyParams))
                  addCopy(copyParams, withDefault = false, version = Some(version))
              }
            }
        }

        // step 7b: generate the builder
        val builderName = TypeName("Builder")
        val requiredParams = params.filter(_.rhs.isEmpty)
        def getSignature(ps: List[ValOrDefDef]) = ps.map(p => (p.name.toString, p.tpt.toString))
        val newBuilderSignatures = scala.collection.mutable.Set(getSignature(requiredParams))
        // an older shape computes the current fields from its own first
        def getNewBuilder(
            required: List[ValOrDefDef],
            body: List[Tree] = Nil,
            annots: List[Tree] = Nil,
            primary: Boolean = false,
        ): Tree = {
          val checks = required.flatMap(p =>
            List(
              q"$DataTyperMacrosModule.nullCheck(${p.name})",
              q"$DataTyperMacrosModule.emptyCheck(${p.name})",
            ),
          )
          // an older shape delegates to the current one: the low-priority trait beside the
          // companion cannot construct the private implementation class
          val create =
            if (primary) {
              val privateArgs = privateParams
                .map(p => if (p eq originParam) q"implicitly[$OriginModule.DialectOnly]" else p.rhs)
              val initialArgs = params.map(p => if (p.rhs.isEmpty) q"${p.name}" else p.rhs)
              q"new $builderName(new $name(..$privateArgs)(..$initialArgs))"
            } else q"$mname.newBuilder(..${requiredParams.map(getParamArg)})"
          val defn =
            q"""
            @..$annots def newBuilder(..${required.map(asValDecl)})(
                implicit dialect: $DialectClass
            ): $mname.$builderName = {
              ..$checks
              ..${bodyReadBy(body, create)}
              $create
            }
            """
          withDoc(defn, "Starts a builder from a fresh tree.")
        }
        if (!isQuasi) {
          val builderType = tq"$mname.$builderName"
          val toBuilderDecl = q"def toBuilder: $builderType"
          istats1 += withDoc(toBuilderDecl, "Starts a builder from a copy of this tree.")
          quasiExtraAbstractDefs += toBuilderDecl
          stats1 +=
            q"""
            final override def toBuilder: $builderType = new $builderType(privateCopy(
              parent = $NoneModule,
              origin = $OriginModule.PartialProxy(this.${originParam.name})
            ))
            """
          def getSetter(p: ValOrDefDef) =
            q"""
            def ${p.name}(${asValDecl(p)}): $builderName = {
              $DataTyperMacrosModule.nullCheck(${p.name})
              $DataTyperMacrosModule.emptyCheck(${p.name})
              node.${internalize(p)} = ${p.name}
              this
            }
            """
          /* a replaced field keeps a setter under its old name: it reads the other old fields
           * of that version from the tree, computes the new field as the versioned apply does,
           * and sets it */
          val oldSetters = versionedParams.flatMap { vp =>
            vp.replaced.flatMap { rfield =>
              rfield.oldDefs.map { case (oldDef, _) =>
                val others = rfield.oldDefs
                  .collect { case (o, _) if o ne oldDef => q"val ${o.name} = node.${o.name}" }
                q"""
                @${getDeprecatedAnno(rfield.version)}
                def ${oldDef.name}(${asValDecl(oldDef)}): $builderName = {
                  ..$others
                  ${rfield.newValDefn}
                  this.${vp.param.name}(${vp.param.name})
                }
                """
              }
            }
          }
          val storeFields = params.map { p =>
            val name = p.name.decodedName.toString
            if (isShared(p)) q"()"
            else q"$CommonTyperMacrosModule.storeFieldIfSet(node.${internalize(p)}, $name)"
          }
          val result =
            q"""
            def result(): $iname = {
              ..$storeFields
              node
            }
            """
          mstats1 +=
            q"""
            final class $builderName private[meta] (private val node: $name) extends AnyVal
                with _root_.scala.meta.trees.TreeBuilder[$iname] {
              ..${params.map(getSetter)}
              ..$oldSetters
              ..${(originParam :: commentParams).map(getSetter)}
              $result
            }
            """
          mstats1 += getNewBuilder(requiredParams, primary = true)
        }

        // step 7a: override the Object and Equals methods
        if (!isQuasi) {
          istats1 +=
            q"final override def canEqual(that: Any): $BooleanClass = that.isInstanceOf[$iname]"
          istats1 +=
            q"""
              final override def equals(that: Any): $BooleanClass =
                this eq that.asInstanceOf[AnyRef]
            """
          istats1 += q"final override def hashCode: $IntClass = System.identityHashCode(this)"
          istats1 +=
            q"""
              final override def toString: $StringClass =
               scala.meta.internal.prettyprinters.TreeToString(this)
            """
        }

        // step 8: implement foreachChild (allocation-free); `children` and
        // `childrenCount` derive from it in the base trait (childrenCount is
        // overridden here to avoid the builder).
        stats1 +=
          q"""
            override def foreachChild(f: $TreeClass => _root_.scala.Unit): _root_.scala.Unit =
              $CommonTyperMacrosModule.foreachChild[$iname, $TreeClass](f)
          """
        stats1 +=
          q"""
            override def childrenCount: $IntClass =
              $CommonTyperMacrosModule.childrenCount[$iname]
          """
        stats1 +=
          q"""
            override private[meta] def findLastChild(
              pred: $TreeClass => _root_.scala.Boolean
            ): $TreeClass =
              $CommonTyperMacrosModule.findLastChild[$iname, $TreeClass](pred)
          """
        stats1 +=
          q"""
            override private[meta] def findChild(
              pred: $TreeClass => _root_.scala.Boolean
            ): $TreeClass =
              $CommonTyperMacrosModule.findChild[$iname, $TreeClass](pred)
          """

        // step 9: generate boilerplate required by the @ast infrastructure
        ianns1 += q"new $AstMetadataModule.astClass"
        ianns1 += q"new $AdtMetadataModule.leafClass"
        manns1 += q"new $AstMetadataModule.astCompanion"
        manns1 += q"new $AdtMetadataModule.leafCompanion"

        // step 10: generate boilerplate required by the classifier infrastructure
        mstats1 ++= mkClassifier(iname)
        mstats1 += mkAstInfo(iname)

        // step 11: implement Product
        iparents1 += tq"$ProductClass"

        stats1 +=
          q"""
            override def productPrefix: $StringClass =
              $CommonTyperMacrosModule.productPrefix[$iname]
          """
        stats1 += q"override def productArity: $IntClass = ${params.length}"

        def patternMatchClauses(fromField: (ValDef, Int) => Tree) = {
          val pelClauses = ListBuffer[Tree]()
          pelClauses ++= params.zipWithIndex.map(fromField.tupled)
          pelClauses += cq"_ => throw new $IndexOutOfBoundsException(n.toString)"
          pelClauses.toList
        }

        val pelClauses = patternMatchClauses((vr, i) => cq"$i => this.${vr.name}")
        stats1 +=
          q"""
            override def productElement(n: $IntClass): Any =
              n match { case ..$pelClauses }
          """
        stats1 +=
          q"""
            override def productIterator: $IteratorClass[$AnyClass] =
              $ScalaRunTimeModule.typedProductIterator(this)
          """
        val productFields = params.map(_.name.toString)
        stats1 +=
          q"""
            override def productFields: $ListClass[$StringClass] =
              _root_.scala.List(..$productFields)
          """

        // step 13a add productElementName for 2.13
        if (MacroCompat.productFieldNamesAvailable) {
          val penClauses = patternMatchClauses { (vr, i) =>
            val lit = Literal(Constant(vr.name.toString()))
            cq"""$i => $lit """
          }
          stats1 +=
            q"""
              override def productElementName(n: $IntClass): java.lang.String =
                n match { case ..$penClauses }
            """
        }

        // step 12: generate serialization logic
        stats1 +=
          q"""
          protected def writeReplace(): $AnyRefClass = {
            ..${params.filterNot(isShared).map(loadField)}
            this
          }
          """

        // step 13: generate Companion.apply
        val internalBody = ListBuffer[Tree]()
        internalBody += q"$CommonTyperMacrosModule.hierarchyCheck[$iname]"
        params.foreach { p =>
          val local = p.name
          internalBody += q"$DataTyperMacrosModule.nullCheck($local)"
          internalBody += q"$DataTyperMacrosModule.emptyCheck($local)"
        }
        internalBody ++= imports
        val paramInits = params.map(p => q"$CommonTyperMacrosModule.initParam(${p.name})")
        privateApplyParamss.last._2
          .foreach(f => internalBody += q"$DataTyperMacrosModule.nullCheck(${f.name})")
        val privateParamCtorArgs = privateParams.map(p =>
          if (p eq originParam)
            q"""
               $OriginModule.first(
                 alternativeOrigin,
                 $OriginModule.DialectOnly.getFromArgs(..$internalArgs)
               )
             """
          else getParamArg(p),
        )
        internalBody +=
          q"""
          val node = new $name(
            ..$privateParamCtorArgs
          )(
            ..$paramInits
          )
          """
        params.foreach(p =>
          internalBody += (if (isShared(p)) q"node.${internalize(p)} = ${p.name}" else storeField(p)),
        )
        internalBody += q"node"
        // a top-level class constructs without a dialect: its applies take one for the signature
        def dialectParam = { // must be def, so each symbol is unique
          val annots =
            if (!isTopLevel || (unusedAnnot eq NoType)) Nil
            else List(q"new ${TypeTree(unusedAnnot)}")
          val mods = Modifiers(IMPLICIT | PARAM, typeNames.EMPTY, annots)
          ValDef(mods, TermName("dialect"), DialectClass, EmptyTree)
        }
        val applyParamDefns = apiParams.map(asValDefn)
        val applyParamDecls = apiParams.map(asValDecl)
        val fullCtorParamDefns = privateParams.map(asValDefn) ++ params.map(asValDefn)
        val commentDefns = commentParams.map(asValDefn)
        val withCommentsDefns = applyParamDefns ++ commentDefns
        val applyWithDialect =
          q"""
          def apply(..$applyParamDefns)($dialectParam): $iname = {
            $applyCall
          }
          """
        val applyWithoutDialect =
          q"""
          @$deprecatedSince_4_9_0 def apply(..$applyParamDecls): $iname = {
            $applyCall
          }
          """
        val createWithComments =
          q"""
          @$deprecatedWithComments
          def createWithComments(..$withCommentsDefns)($dialectParam): $iname = {
            $withCommentsCall
          }
          """
        if (isTopLevel) {
          mstats1 +=
            q"""
            private[meta] def _ctor(..$fullCtorParamDefns): $iname = {
              val alternativeOrigin = ${originParam.name}
              ..$internalBody
            }
            """
          mstats1 +=
            q"""
            def apply(..$applyParamDefns): $iname = {
              $applyCall
            }
            """
          mstats1 +=
            q"""
            @$deprecatedWithComments
            def createWithComments(..$withCommentsDefns): $iname = {
              $withCommentsCall
            }
            """
        } else {
          mstats1 +=
            q"""
            private[meta] def _ctor(..$fullCtorParamDefns)(implicit dialect: $DialectClass): $iname = {
              val alternativeOrigin =
                $OriginModule.first(${originParam.name}, implicitly[$OriginModule.DialectOnly])
              ..$internalBody
            }
            """
          mstats1 += applyWithDialect
          mstats1 += createWithComments
          mstats1LowPriority += applyWithoutDialect
        }
        privateApplyParamss.foreach { case (_, pp) =>
          val partialParamDecls = pp.map(asValDecl) ++ applyParamDecls
          val fullCtorCall = fullCtorCallFromPartialPrivateParams(pp)
          val partialWithDialect =
            q"""
            def apply(..$partialParamDecls)($dialectParam): $iname = {
              $fullCtorCall
            }
            """
          val partialWithoutDialect =
            q"""
            @$deprecatedSince_4_9_0 def apply(..$partialParamDecls): $iname = {
              $fullCtorCall
            }
            """
          if (isTopLevel) mstats1 +=
            q"""
            def apply(..$partialParamDecls): $iname = {
              $fullCtorCall
            }
            """
          else {
            mstats1 += partialWithDialect
            if (partialWithoutDialect ne null) mstats1LowPriority += partialWithoutDialect
          }
          if (builderOnlyParams.isEmpty) {
            mstatsLatest += partialWithDialect
            if (partialWithoutDialect ne null) mstatsLatestLowPriority += partialWithoutDialect
          }
        }
        if (builderOnlyParams.isEmpty) {
          mstatsLatest += createWithComments
          mstatsLatest += applyWithDialect
          mstatsLatestLowPriority += applyWithoutDialect
        }

        // step 13a: generate additional companion apply for added and replaced fields
        // generate new applies for each new field added
        // with field A, B and additional binary compat ones C, D and E, we generate:
        // apply(A, B, C), apply(A, B, C, D), apply(A, B, C, D, E)
        var addApply = true
        mstatsPerVersion.foreach { case (v, verMstats) =>
          val applyParamsBuilder = List.newBuilder[(ValDef, Int)]
          val applyBodyBuilder = List.newBuilder[Tree]
          versionedParams.foreach { vp =>
            val (decl, defn) = vp.getApplyDeclDefnBefore(v)
            decl.foreach(applyParamsBuilder += _)
            defn.foreach(applyBodyBuilder += _)
          }
          val paramDefns = positionVersionedParams(applyParamsBuilder.result())
          val applyBody = bodyReadBy(applyBodyBuilder.result(), applyCall)
          val paramDecls = paramDefns.map(asValDecl)

          val verWithCommentsDefns = paramDefns ++ commentDefns
          val verWithCommentsDecls = verWithCommentsDefns.map(asValDecl)

          val verRequiredParams = paramDefns.filter(_.rhs.isEmpty)
          // a replaced field changes the required fields, and the old set stays callable
          if (newBuilderSignatures.add(getSignature(verRequiredParams)))
            (if (isTopLevel) mstats1 else mstats1LowPriority) +=
              getNewBuilder(verRequiredParams, applyBody, getDeprecatedAnno(v) :: Nil)

          // a shape with a later field has no apply; the companion's own shape needs no copy
          if (addApply) {
            if (isFrozen(v)) addApply = false

            verMstats.lowPrio +=
              q"""
            @$deprecatedSince_4_9_0 def apply(..$paramDecls): $iname = {
              ..$applyBody
              $applyCall
            }
            """
            verMstats.primary +=
              q"""
            def apply(..$paramDefns)($dialectParam): $iname = {
              ..$applyBody
              $applyCall
            }
            """

            val isApiShape = !addApply && paramDefns.map(_.name) == apiParams.map(_.name)
            privateApplyParamss.foreach { case (_, pp) =>
              val partialParamDecls = pp.map(asValDecl) ++ paramDecls
              val fullCtorCall = fullCtorCallFromPartialPrivateParams(pp)
              val partialWithDialect =
                q"""
              def apply(..$partialParamDecls)($dialectParam): $iname = {
                ..$applyBody
                $fullCtorCall
              }
              """
              val partialWithoutDialect =
                q"""
              @$deprecatedSince_4_9_0 def apply(..$partialParamDecls): $iname = {
                ..$applyBody
                $fullCtorCall
              }
              """

              verMstats.primary += partialWithDialect
              if (partialWithoutDialect ne null) verMstats.lowPrio += partialWithoutDialect

              if (isApiShape) {}
              else if (isTopLevel) mstats1 +=
                q"""
              def apply(..$partialParamDecls): $iname = {
                ..$applyBody
                $fullCtorCall
              }
              """
              else {
                mstats1 += partialWithDialect
                if (partialWithoutDialect ne null) mstats1LowPriority += partialWithoutDialect
              }
            }

            verMstats.primary +=
              q"""
            def createWithComments(..$verWithCommentsDefns)($dialectParam): $iname = {
              ..$applyBody
              $withCommentsCall
            }
            """
            if (isApiShape) {}
            else if (isTopLevel) {
              mstats1 +=
                q"""
              @${getDeprecatedAnno(v)} def apply(..$paramDecls): $iname = {
                ..$applyBody
                $applyCall
              }
              """
              mstats1 +=
                q"""
              @${getDeprecatedAnno(v)} def createWithComments(..$verWithCommentsDecls): $iname = {
                ..$applyBody
                $withCommentsCall
              }
              """
            } else {
              mstats1LowPriority +=
                q"""
              @${getDeprecatedAnno(v)} def apply(..$paramDecls): $iname = {
                ..$applyBody
                $applyCall
              }
              """
              mstats1 +=
                q"""
              @${getDeprecatedAnno(v)} def apply(..$paramDecls)(implicit dialect: $DialectClass): $iname = {
                ..$applyBody
                $applyCall
              }
              """
              mstats1 +=
                q"""
              @${getDeprecatedAnno(v)} def createWithComments(..$verWithCommentsDecls)(
                implicit dialect: $DialectClass
              ): $iname = {
                ..$applyBody
                $withCommentsCall
              }
              """
            }
          }
        }

        // step 14: generate Companion.unapply
        val needsUnapply = !mstats.exists {
          case DefDef(_, TermName("unapply"), _, _, _, _) => true
          case _ => false
        }
        if (needsUnapply) {
          def getUnapply(unapplyParams: List[ValDef], annots: Tree*): Tree =
            if (unapplyParams.isEmpty)
              q"""
                @$InlineAnnotation @..$annots final def unapply(x: $iname): $BooleanClass =
                  x != null && x.isInstanceOf[$name]
              """
            else {
              val successTargs = tq"(..${unapplyParams.map(p => p.tpt)})"
              val successArgs = q"(..${unapplyParams.map(p => q"x.${p.name}")})"
              q"""
                @$InlineAnnotation @..$annots final def unapply(x: $iname): $OptionClass[$successTargs] =
                  if (x != null && x.isInstanceOf[$name]) $SomeModule($successArgs) else $NoneModule
              """
            }
          val latestTree = getUnapply(params)
          mstatsPerVersion match {
            case (headVer, headMstats) :: tail =>
              val headParams = paramsForVersion(headVer)
              headMstats.primary += getUnapply(headParams)
              tail.foreach { case (ver, verMstats) =>
                verMstats.primary += getUnapply(paramsForVersion(ver))
              }
              val afterLastVer = getAfterVersion(mstatsPerVersion.last._1)
              val anno = getDeprecatedAnno(headVer, s"use `.$afterLastVer`")
              mstats1 += getUnapply(headParams, anno)
            case Nil => mstats1 += latestTree
          }
          mstatsLatest += latestTree
        }

        // step 15: finish codegen for Quasi
        if (isQuasi) stats1 +=
          q"""
          def become[T <: $TreeClass](implicit ev: $AstInfoClass[T]): T = {
            val res = this match {
              case $mname(0, tree) =>
                ev.quasi(0, tree)
              case $mname(rank, nested @ $mname(0, _)) =>
                ev.quasi(rank, nested.become[T])
              case _ =>
                throw new Exception("complex ellipses are not supported yet")
            }
            res.privateSetOrigin(this)
            res
          }
          """
        else mstats1 +=
          mkQuasi(iname, iparents, params, quasiExtraAbstractDefs)("name", "value", "tpe")

        val latestName = mstatsPerVersion
          .foldLeft(initialName) { case (afterPrevVerName, (ver, verMstats)) =>
            val lowPriority = TypeName(afterPrevVerName + "LowPriority")
            mstats1 += q"private[meta] trait $lowPriority { ..${verMstats.lowPrio} }"
            val afterPrevVer = TermName(afterPrevVerName)
            mstats1 += q"object $afterPrevVer extends $lowPriority { ..${verMstats.primary} }"
            getAfterVersion(ver)
          }
        val latestTermName = TermName(latestName)
        val latestLowPriority = TypeName(latestName + "LowPriority")
        mstats1 += q"private[meta] trait $latestLowPriority { ..$mstatsLatestLowPriority }"
        mstats1 += q"object $latestTermName extends $latestLowPriority { ..$mstatsLatest }"
        // to be ignored by Mima, use "internal"
        mstats1 += q"object internal { final val Latest = $latestTermName }"

        mstats1 +=
          q"$mods1 class $name[..$tparams] $ctorMods(...$ctorParamss) extends { ..$earlydefns } with ..$parents1 { $self => ..$stats1 }"
        mstats1 += q"private[meta] object ${name.toTermName} { }" // TODO: was MiMa, remove in 4.15

        val res = ListBuffer.empty[ImplDef]

        val mparents1 =
          if (isTopLevel) mparents
          else {
            val lowPriority = TypeName(iname.toString() + "LowPriority")
            res += q"private[meta] trait $lowPriority { ..$mstats1LowPriority }"
            mparents :+ tq"$lowPriority"
          }
        val cdef1 = q"$imods1 trait $iname extends ..$iparents1 { $iself => ..$istats1 }"
        res += cdef1
        val mdef1 =
          q"$mmods1 object $mname extends { ..$mearlydefns } with ..$mparents1 { $mself => ..$mstats1 }"
        res += mdef1
        if (c.compilerSettings.contains("-Xprint:typer")) {
          println(cdef1)
          println(mdef1)
        }
        res.result()
      }
    }
  }

  private def internalize(name: String): TermName = TermName(AdtHelpers.privateName(name))
  private def internalize(name: TermName): TermName = internalize(name.toString)
  private def internalize(vr: ValOrDefDef): TermName = internalize(vr.name)
  private def getterName(name: String): TermName = TermName(AdtHelpers.getterName(name))
  private def getterName(name: TermName): TermName = getterName(name.toString)

  // a `@shared` field holds its value as it is: no parent, no lazy copy
  private def isShared(vr: ValOrDefDef): Boolean = vr.mods.annotations.exists {
    case q"new shared" => true
    case _ => false
  }

  private def loadField(vr: ValOrDefDef): Tree = loadField(vr.name)
  private def loadField(name: TermName): Tree = loadField(internalize(name), name)

  private def loadField(internalName: TermName, name: TermName): Tree =
    q"""
      $CommonTyperMacrosModule.loadField(this.$internalName, ${name.decodedName.toString})
    """

  private def storeField(vr: ValOrDefDef): Tree = storeField(vr.name)
  private def storeField(name: TermName): Tree = storeField(internalize(name), name)

  private def storeField(internalName: TermName, name: TermName): Tree =
    q"""
      $CommonTyperMacrosModule.storeField(node.$internalName, $name, ${name.decodedName.toString})
    """

  private def getDeferredModifiers(annots: List[Tree]): Modifiers =
    Modifiers(DEFERRED, typeNames.EMPTY, annots)

  private def getModifiers(p: ValOrDefDef, flags: FlagSet, annots: List[Tree]): Modifiers =
    Modifiers(flags, p.mods.privateWithin, annots ++ p.mods.annotations)

  private val astFieldAnnot = q"new $AstMetadataModule.astField"
  private val privateFieldAnnot = q"new $AdtMetadataModule.privateField"

  private def declareGetter(name: TermName, tpe: Tree, mods: Modifiers): Tree =
    q"$mods def ${getterName(name)}: $tpe"

  private def defineGetter(name: TermName, tpe: Tree, mods: Modifiers): Tree = {
    val internalName = internalize(name)
    q"""
      $mods def ${getterName(name)}: $tpe = {
        ${loadField(internalName, name)}
        this.$internalName
      }
    """
  }

  private def declareGetter(p: ValOrDefDef, flags: FlagSet, annots: List[Tree]): Tree =
    declareGetter(p.name, p.tpt, getModifiers(p, flags, annots))

  private def defineGetter(p: ValOrDefDef, flags: FlagSet, annots: List[Tree] = Nil): Tree =
    defineGetter(p.name, p.tpt, getModifiers(p, flags, annots))

  private class VersionedParam(
      val param: ValDef,
      val appended: Option[Version],
      val replaced: Seq[ReplacedField],
  ) {

    appended.foreach(aver =>
      replaced.headOption.foreach(rfield =>
        if (rfield.version <= aver) {
          val oldDef = rfield.oldDefs.head._1
          c.abort(
            param.pos,
            s"$aver [@newField for ${param.name}] must must precede " +
              s"${rfield.version} [@replacedField for ${oldDef.name}]",
          )
        },
      ),
    )

    def getApplyDeclDefnBefore(version: Version): (List[(ValDef, Int)], Option[ValDef]) = {
      def checkVersion(ver: Version): Boolean = version <= ver
      if (appended.exists(checkVersion)) (Nil, Some(asValDefn(param)))
      else replaced.find(x => checkVersion(x.version)).map { rfield =>
        val decls = rfield.oldDefs.map { case (oldDef, pos) => asValDecl(oldDef) -> pos }
        (decls, Some(rfield.newValDefn))
      }.getOrElse((asValDefn(param) -> -1 :: Nil, None))
    }

    def getDefaultCopyDef(): List[(ValOrDefDef, Int)] = replaced.headOption.map(_.oldDefs)
      .getOrElse((param, -1) :: Nil)
  }

  private def positionVersionedParams[A](params: List[(A, Int)]): List[A] = {
    val res = new ListBuffer[A]
    val paramIter = params.iterator.filter(_._2 < 0)
    @tailrec
    def iter(withPositions: List[(A, Int)]): Unit = withPositions match {
      case (v, pos) :: rest =>
        paramIter.take(pos - res.length).foreach { case (x, _) => res += x }
        res += v
        iter(rest)
      case _ => paramIter.foreach { case (x, _) => res += x }
    }
    iter(params.filter(_._2 >= 0).sortBy(_._2))
    res.toList
  }

  private def getVersionedParams(
      params: List[ValDef],
      stats: List[Tree],
  ): (List[VersionedParam], List[Version], List[ValDef], List[VersionedParam]) = {
    val appendedFields: Map[String, Version] = getNewFieldVersions(params)
    val replacedFields: Map[String, Seq[ReplacedField]] = ReplacedField.getMap(params, stats)
    val versionsBuilder = Set.newBuilder[Version]
    appendedFields.values.foreach(versionsBuilder += _)
    replacedFields.values.foreach(_.foreach(versionsBuilder += _.version))
    val versions = versionsBuilder.result().toList.sorted
    val apiParams = List.newBuilder[ValDef]
    val apiVersionedParams = List.newBuilder[VersionedParam]
    val versionedParams = params.map { p =>
      val pname = p.name.toString
      val appended = appendedFields.get(pname)
      val replaced = replacedFields.getOrElse(pname, Seq.empty)
      val vp = new VersionedParam(p, appended, replaced)
      if (!appended.exists(isFrozen)) {
        apiParams += p
        apiVersionedParams += vp
      }
      vp
    }
    (versionedParams, versions, apiParams.result(), apiVersionedParams.result())
  }

  private def getNewFieldVersions(params: List[ValDef]): Map[String, Version] = {
    val builder = Map.newBuilder[String, Version]
    var prevVersion: Version = null
    params.foreach { x =>
      val sinceOpt = x.mods.annotations.collectFirst { case q"new newField($since)" => since }
      if (sinceOpt.isEmpty && prevVersion != null) c
        .abort(x.pos, "must be marked @newField since previous field is")
      sinceOpt.foreach { since =>
        if (x.mods.hasFlag(Flag.OVERRIDE)) c
          .abort(x.pos, "override fields may not be marked @newField")
        if (x.rhs == EmptyTree) c.abort(x.pos, "@newField fields must provide a default value")
        val version = parseVersionAnnot(since, "newField", "after")
        if (null != prevVersion && version < prevVersion) c
          .abort(x.pos, s"previous field marked with newer version: $prevVersion")
        prevVersion = version
        builder += x.name.toString -> version
      }
    }
    builder.result()
  }

  private class ReplacedField(
      val version: Version,
      val newVal: ValDef,
      ctor: Tree,
      val oldDefs: List[(ValOrDefDef, Int)],
  ) {

    def newValDefn: ValDef = {
      def bodyForSingleOldDef(oldDef: ValOrDefDef) =
        if (ctor eq null) q"${oldDef.name}"
        else
          q"""
            $ctor(${oldDef.name})
          """
      def bodyForMultipleOldDefs = {
        if (ctor eq null) c.abort(newVal.pos, s"${newVal.name} must define a ctor for ver=$version")
        val names = oldDefs.map { case (oldDef, _) =>
          val name = q"${oldDef.name}"
          val arg = AssignOrNamedArg(name, name)
          q"$arg"
        }
        q"$ctor(..$names)"
      }
      val body = oldDefs match {
        case (oldDef, _) :: Nil => bodyForSingleOldDef(oldDef)
        case _ => bodyForMultipleOldDefs
      }
      q"""
        val ${newVal.name}: ${newVal.tpt} = {
          ..$body
        }
      """
    }

  }

  private object ReplacedField {

    def getMap(params: List[ValDef], stats: List[Tree]): Map[String, Seq[ReplacedField]] = {
      val fields: Map[String, (ValDef, Map[Version, Tree])] = params.map { p =>
        val ctorsByVersion = p.mods.annotations
          .collect { case q"new replacesFields($since, $ctor)" =>
            val version = parseVersionAnnot(since, "replacesFields", "after")
            version -> ctor
          }.toMap
        p.name.toString -> (p, ctorsByVersion)
      }.toMap
      val replacedFields = stats.flatMap {
        case p: ValOrDefDef =>
          val anno = p.mods.annotations.collectFirst {
            case q"new replacedField($until)" => (until, -1)
            case q"new replacedField($until, $pos)" => (until, getAnnotAttribute(pos).toInt)
          }
          anno.map { case (until, pos) =>
            if (!p.mods.hasFlag(Flag.FINAL)) c
              .abort(p.pos, "replacedField-annotated fields must be final")
            val version = parseVersionAnnot(until, "replacedField", "until")
            val newField = getNewField(p)
            newField -> (p, version, pos)
          }
        case _ => None
      }
      replacedFields.groupBy(_._1).map { case (k, v) =>
        val (newVal, ctorsByVersion) = fields
          .getOrElse(k, c.abort(v.head._2._1.pos, s"@replacedField: field `$k` is undefined)"))
        val replacements = v.map(_._2).groupBy(_._2).toSeq.map { case (ver, oldFields) =>
          val ctor = ctorsByVersion.get(ver).orNull
          val oldDefs = oldFields.map { case (oldField, _, pos) => (oldField, pos) }
          new ReplacedField(ver, newVal, ctor, oldDefs)
        }
        k -> replacements.sortBy(_.version)
      }
    }

    private def getNewField(oldDef: ValOrDefDef): String = {
      @tailrec
      def iter(tree: Tree): Option[String] = tree match {
        case Ident(TermName(newField)) => Some(newField)
        case Match(x, _) => iter(x)
        case Select(x, _) => iter(x)
        case Apply(x, (_: Function) :: Nil) => iter(x)
        case Apply(_, x :: Nil) => iter(x)
        case _ => None
      }
      iter(oldDef.rhs).getOrElse(
        c.abort(oldDef.pos, s"@replacedField: can't find new field name (${showRaw(oldDef.rhs)})"),
      )
    }

  }

  /** Returns the definitions of `body` that `call` reads, with every other statement. */
  private def bodyReadBy(body: List[Tree], call: Tree): List[Tree] = body.filter {
    case vd: ValDef => call.exists {
        case x: Ident => x.name == vd.name
        case _ => false
      }
    case _ => true
  }

  // `@unused` exists from 2.13 on
  private lazy val unusedAnnot: Type =
    try c.mirror.staticClass("scala.annotation.unused").asType.toType
    catch { case ex: Throwable if NonFatal(ex) => NoType }

  private val deprecatedSince_4_9_0 = getDeprecatedAnno(Version(4, 9, 0))
  private val deprecatedWithComments =
    getDeprecatedAnno(frozenVersion, "use newBuilder and toBuilder")

  private def getDeprecatedAnno(v: Version, why: String = ""): Tree =
    q"new scala.deprecated(message = $why, since = ${v.toString})"

  private def getAfterVersion(v: Version) = afterNamePrefix + v.asString('_')

  // scaladoc reads a DocDef that the expansion carries; quasiquotes drop a comment
  private def withDoc(defn: Tree, text: String): Tree = c.universe match {
    case g: scala.tools.nsc.Global =>
      val comment =
        s"""|/**
            | * $text
            | * @see [[scala.meta.trees.TreeBuilder]]
            | */
            |""".stripMargin
      val tree = defn.asInstanceOf[g.Tree]
      g.DocDef(g.DocComment(comment, tree.pos), tree).asInstanceOf[Tree]
    case _ => defn
  }

  private def asValDecl(p: ValOrDefDef): ValDef =
    q"@..${p.mods.annotations} val ${p.name}: ${p.tpt}"
  private def asValDefn(p: ValOrDefDef): ValDef = asValDefn(p, p.rhs)
  private def asValDefn(p: ValOrDefDef, rhs: Tree): ValDef =
    q"@..${p.mods.annotations} val ${p.name}: ${p.tpt} = $rhs"

  private def getParamArg(p: ValOrDefDef) = q"${p.name}"
  private def getCopyParamWithDefault(p: ValOrDefDef): ValDef = asValDefn(p, q"this.${p.name}")

}

object AstNamerMacros {

  /* the positional API is frozen at this version: apply, copy and the WithComments methods
   * take the fields up to it, and a later field is set through Builder; each version keeps
   * unapply */
  private[trees] val frozenVersion = Version(4, 17, 4)

  val initialName = "Initial"
  val afterNamePrefix = "After_"

  def isFrozen(v: Version): Boolean = v >= frozenVersion

  def getLatestAfterName(moduleNames: Iterable[String]): Option[String] = {
    var maxVersion = Version.zero
    var maxName: Option[String] = None
    moduleNames.foreach { name =>
      if (name == initialName) { if (maxName.isEmpty) maxName = Some(name) }
      else if (name.startsWith(afterNamePrefix)) Version
        .parse(name.substring(afterNamePrefix.length), '_').toOption.foreach(v =>
          if (v > maxVersion) {
            maxName = Some(name)
            maxVersion = v
          },
        )
    }
    maxName
  }

  // the fields that the companion's current newBuilder takes, in its order
  def getRequiredFieldNames(u: scala.reflect.api.Universe)(companion: u.Symbol): List[String] = {
    import u.*
    val deprecatedType = typeOf[scala.deprecated]
    companion.info.member(TermName("newBuilder")).alternatives
      .find(m => !m.annotations.exists(_.tree.tpe <:< deprecatedType))
      .map(_.asMethod.paramLists.head.map(_.name.toString)).getOrElse(Nil)
  }

}
