/*
 * Copyright 2021 Matthew Lutze
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.Kind.WildCaseSet
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.shared.SymUse.AssocTypeSymUse
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.errors.KindError
import ca.uwaterloo.flix.language.phase.unification.KindUnification.unify
import ca.uwaterloo.flix.util.collection.{ListOps, Nel}
import ca.uwaterloo.flix.util.{InternalCompilerException, ParOps}

import java.util.concurrent.ConcurrentLinkedQueue
import scala.collection.immutable.SortedSet
import scala.jdk.CollectionConverters.CollectionHasAsScala

/**
  * Attributes kinds to the types in the AST.
  *
  * For enums, structs, traits, instances, and type aliases:
  * Either:
  *   - type parameters are not annotated and are then assumed all to be Star, or
  *   - type parameters are all annotated with their kinds.
  *
  * For defs:
  * Either:
  *   - type parameters are all annotated with their kinds, or
  *   - type parameters are not annotated and their kinds are inferred from their
  *     use in the formal parameters, return type and effect, and type constraints.
  *     This inference uses the following rules:
  *       - If the type variable is the type of a formal parameter, it is ascribed kind Star.
  *       - If the type variable is the return type of the function, it is ascribed kind Star.
  *       - If the type variable is the purity type of the function, it is ascribed kind Eff.
  *       - If the type variable is an argument to a type constraint, it is ascribed the trait's parameter kind
  *       - If the type variable is an argument to a type constructor, it is ascribed the type constructor's parameter kind.
  *       - If the type variable is used as an type constructor, it is ascribed the kind Star -> Star ... -> Star -> X,
  *         where X is the kind inferred from enacting these rules in the place of the fully-applied type.
  *       - If there is an inconsistency among these kinds, an error is raised.
  *
  * In inferring types, variable type constructors are assumed to have kind * -> * -> * -> ???.
  *
  */
object Kinder {

  def run(root: ResolvedAst.Root, oldRoot: KindedAst.Root, changeSet: ChangeSet)(implicit flix: Flix): (KindedAst.Root, List[KindError]) = flix.phase("Kinder") {
    implicit val sctx: SharedContext = SharedContext.mk()

    // Precompute the kind of every declaration once, so it is not recomputed at each occurrence of the type.
    implicit val declKinds: DeclKinds = DeclKinds.mk(root)

    // Type aliases must be processed first in order to provide a `taenv` for looking up type alias symbols.
    implicit val taenv: TypeAliasEnv = SimpleTypeAliasEnv(visitTypeAliases(root.taOrder, root))

    // We visit other type declarations under the type alias environment
    val enums = ParOps.parMapValues(root.enums)(visitEnum(_, root))
    val structs = ParOps.parMapValues(root.structs)(visitStruct(_, root))
    val restrictableEnums = ParOps.parMapValues(root.restrictableEnums)(visitRestrictableEnum(_, root))

    // We visit def specs to provide a `specEnv` for knowing kinds in type signatures
    val defSpecs = visitDefSpecs(root)
    val sigSpecs = visitSigSpecs(root)

    // Open a new scope so that the richer RootEnv is the implicit used for TypeAliasEnv
    {
      implicit val rootEnv: RootEnv = RootEnv(taenv.aliases, defSpecs, sigSpecs)

      val defs = visitDefs(root, oldRoot, changeSet)

      val vals = visitVals(root)

      val traits = visitTraits(root, oldRoot, changeSet)

      val instances = ParOps.parMapValueList(root.instances)(visitInstance(_, root))

      val effects = ParOps.parMapValues(root.effects)(visitEffect(_, root))

      val modules = root.modules.map {
        case (sym, m) => sym -> KindedAst.Mod(m.doc, m.ann, m.mod, m.sym, m.loc)
      }

      val newRoot = KindedAst.Root(modules, traits, instances, defs, vals, enums, structs, restrictableEnums, effects, taenv.aliases, root.uses, root.mainEntryPoint, root.sources, root.tokens)

      (newRoot, sctx.errors.asScala.toList)
    }
  }

  /**
    * Performs kinding on the given enum.
    */
  private def visitEnum(enum0: ResolvedAst.Declaration.Enum, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Enum = enum0 match {
    case ResolvedAst.Declaration.Enum(doc, ann, mod, sym, tparams0, derives, cases0, loc) =>
      val kenv = getKindEnvFromTypeParams(tparams0)
      val tparams = tparams0.map(visitTypeParam(_, kenv))
      val targs = tparams.map(tparam => Type.Var(tparam.sym, tparam.loc.asSynthetic))
      val t = Type.mkApply(Type.Cst(TypeConstructor.Enum(sym, declKinds.enumKinds(sym)), sym.loc.asSynthetic), targs, sym.loc.asSynthetic)
      val cases = cases0.map(visitCase(_, tparams, t, kenv, root)).map(caze => caze.sym -> caze).toMap
      KindedAst.Enum(doc, ann, mod, sym, tparams, derives, cases, loc)
  }

  /**
    * Performs kinding on the given struct.
    */
  private def visitStruct(struct0: ResolvedAst.Declaration.Struct, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Struct = struct0 match {
    case ResolvedAst.Declaration.Struct(doc, ann, mod, sym, tparams0, fields0, loc) =>
      val isMutable = struct0.mod.isMutable
      // In the case in which the user doesn't supply any type params,
      // the parser will have already notified the user of this error
      // The recovery step here is to simply add a single type param that is never used
      val tparams1 = if (tparams0.isEmpty && isMutable) {
        val regionTparam = ResolvedAst.TypeParam.Unkinded(Name.Ident("$rc", loc), Symbol.freshUnkindedTypeVarSym(VarText.Absent, loc)(RegionScope.Top, flix), loc)
        List(regionTparam)
      } else {
        tparams0
      }
      val kenv0 = getStructParamKenv(struct0)
      val kenv = if (!isMutable) {
        kenv0
      } else {
        // The last add is simply to verify that the last tparam was marked as Eff
        kenv0.+(tparams1.last.sym, Kind.Eff)
      }
      val tparams = tparams1.map(visitTypeParam(_, kenv))
      val fields = fields0.map(visitStructField(_, kenv, root))
      val targs = tparams.map(tparam => Type.Var(tparam.sym, tparam.loc.asSynthetic))
      val sc = Scheme(tparams.map(_.sym), List(), List(), Type.mkStruct(sym, targs, loc))
      KindedAst.Struct(doc, ann, mod, sym, tparams, sc, fields, loc)
  }

  /**
    * Performs kinding on the given restrictable enum.
    */
  private def visitRestrictableEnum(enum0: ResolvedAst.Declaration.RestrictableEnum, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.RestrictableEnum = enum0 match {
    case ResolvedAst.Declaration.RestrictableEnum(doc, ann, mod, sym, index0, tparams0, derives, cases0, loc) =>
      val kenvIndex = getKindEnvFromIndex(index0, sym)
      val kenvTparams = getKindEnvFromTypeParams(tparams0)
      val kenv = KindEnv.disjointAppend(kenvIndex, kenvTparams)
      val index = visitIndex(index0, sym, kenv)
      val tparams = tparams0.map(visitTypeParam(_, kenv))
      val targs = (index :: tparams).map(tparam => Type.Var(tparam.sym, tparam.loc.asSynthetic))
      val t = Type.mkApply(Type.Cst(TypeConstructor.RestrictableEnum(sym, declKinds.restrictableEnumKinds(sym)), sym.loc.asSynthetic), targs, sym.loc.asSynthetic)
      val cases = cases0.map(visitRestrictableCase(_, index, tparams, t, kenv, root)).map(caze => caze.sym -> caze).toMap
      KindedAst.RestrictableEnum(doc, ann, mod, sym, index, tparams, derives, cases, t, loc)
  }

  /**
    * Performs kinding on the given type alias.
    * Returns the kind of the type alias.
    */
  private def visitTypeAlias(alias: ResolvedAst.Declaration.TypeAlias, taenv: Map[Symbol.TypeAliasSym, KindedAst.TypeAlias], root: ResolvedAst.Root)(implicit declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.TypeAlias = alias match {
    case ResolvedAst.Declaration.TypeAlias(doc, ann, mod, sym, tparams0, tpe0, loc) =>
      val kenv = getKindEnvFromTypeParams(tparams0)
      val tparams = tparams0.map(visitTypeParam(_, kenv))
      val t = visitType(tpe0, Kind.Wild, kenv, root)(SimpleTypeAliasEnv(taenv), declKinds, sctx, flix)
      KindedAst.TypeAlias(doc, ann, mod, sym, tparams, t, loc)
  }

  /**
    * Performs kinding on the given type aliases.
    * The aliases must be sorted topologically.
    */
  private def visitTypeAliases(aliases: List[Symbol.TypeAliasSym], root: ResolvedAst.Root)(implicit declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Map[Symbol.TypeAliasSym, KindedAst.TypeAlias] = {
    aliases.foldLeft(Map.empty[Symbol.TypeAliasSym, KindedAst.TypeAlias]) {
      case (taenv, sym) =>
        val alias = root.typeAliases(sym)
        val kind = visitTypeAlias(alias, taenv, root)
        taenv + (sym -> kind)
    }
  }

  /**
    * Performs kinding on the given enum case under the given kind environment.
    */
  private def visitCase(caze0: ResolvedAst.Declaration.Case, tparams: List[KindedAst.TypeParam], resTpe: Type, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Case = caze0 match {
    case ResolvedAst.Declaration.Case(doc, sym, tpes0, loc) =>
      val ts = tpes0.map(visitType(_, Kind.Star, kenv, root))
      val quants = tparams.map(_.sym)
      // A nullary case is not a function, but the enum type itself.
      val schemeBase = ts match {
        case Nil => resTpe
        case t :: tail => Type.mkPureUncurriedArrow(Nel(t, tail), resTpe, sym.loc.asSynthetic)
      }
      val sc = Scheme(quants, Nil, Nil, schemeBase)
      KindedAst.Case(doc, sym, ts, sc, loc)
  }

  /**
    * Performs kinding on the given struct field under the given kind environment.
    */
  private def visitStructField(field0: ResolvedAst.Declaration.StructField, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.StructField = field0 match {
    case ResolvedAst.Declaration.StructField(doc, mod, sym, tpe0, loc) =>
      val t = visitType(tpe0, Kind.Star, kenv, root)
      KindedAst.StructField(doc, mod, sym, t, loc)
  }

  /**
    * Performs kinding on the given enum case under the given kind environment.
    */
  private def visitRestrictableCase(caze0: ResolvedAst.Declaration.RestrictableCase, index: KindedAst.TypeParam, tparams: List[KindedAst.TypeParam], resTpe: Type, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.RestrictableCase = caze0 match {
    case ResolvedAst.Declaration.RestrictableCase(sym, tpes0, loc) =>
      val ts = tpes0.map(visitType(_, Kind.Star, kenv, root))
      val quants = (index :: tparams).map(_.sym)
      // A nullary case is not a function, but the enum type itself.
      val schemeBase = ts match {
        case Nil => resTpe
        case t :: tail => Type.mkPureUncurriedArrow(Nel(t, tail), resTpe, sym.loc.asSynthetic)
      }
      val sc = Scheme(quants, Nil, Nil, schemeBase)
      KindedAst.RestrictableCase(sym, ts, sc, loc) // TODO RESTR-VARS the scheme is different for these. REVISIT
  }

  /**
    * Performs kinding on the all the traits in the given root.
    */
  private def visitTraits(root: ResolvedAst.Root, oldRoot: KindedAst.Root, changeSet: ChangeSet)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Map[Symbol.TraitSym, KindedAst.Trait] = {
    val res = changeSet.updateStaleValues(root.traits, oldRoot.traits)(ParOps.parMapValues(_)(visitTrait(_, root)))
    res
  }

  /**
    * Performs kinding on the given trait.
    */
  private def visitTrait(trt: ResolvedAst.Declaration.Trait, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Trait = trt match {
    case ResolvedAst.Declaration.Trait(doc, ann, mod, sym, tparam0, superTraits0, assocs0, sigs0, loc) =>
      val kenv = getKindEnvFromTypeParam(tparam0)
      val tparam = visitTypeParam(tparam0, kenv)
      val superTraits = superTraits0.map(visitTraitConstraint(_, kenv, root))
      val assocs = assocs0.map(visitAssocTypeSig(_, kenv, root))
      val sigs = sigs0.map {
        case (sigSym, sig0) =>
          val sig = visitSig(sig0, tparam, kenv, root)
          sigSym -> sig
      }
      KindedAst.Trait(doc, ann, mod, sym, tparam, superTraits, assocs, sigs, loc)
  }

  /**
    * Performs kinding on the given instance.
    */
  private def visitInstance(inst: ResolvedAst.Declaration.Instance, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Instance = inst match {
    case ResolvedAst.Declaration.Instance(doc, ann, mod, symUse, tparams0, tpe0, tconstrs0, econstrs0, assocs0, defs0, ns, loc) =>
      val kind = declKinds.traitKinds(symUse.sym)
      val kenv = inferType(tpe0, kind, KindEnv.empty, root)
      val tparams = tparams0.map(visitTypeParam(_, kenv))
      val t = visitType(tpe0, kind, kenv, root)
      val tconstrs = tconstrs0.map(visitTraitConstraint(_, kenv, root))
      val econstrs = econstrs0.collect {
        case ResolvedAst.EqualityConstraint(UnkindedType.AssocType(symUse, arg, _), tpe2, loc) =>
          visitEqualityConstraint(symUse, arg, tpe2, loc, kenv, root)
      }
      val assocs = assocs0.map(visitAssocTypeDef(_, kind, kenv, root))
      val defs = defs0.map(defn => flix.profile(defn.sym, defn.loc)(visitDef(defn, kenv, root)))
      KindedAst.Instance(doc, ann, mod, symUse, tparams, t, tconstrs, econstrs, assocs, defs, ns, loc)
  }

  /**
    * Performs kinding on the given effect declaration.
    */
  private def visitEffect(eff: ResolvedAst.Declaration.Effect, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Effect = eff match {
    case ResolvedAst.Declaration.Effect(doc, ann, mod, sym, tparams0, cases0, ops0, loc) =>
      // The parameter of an effect family is its index.
      val isFamily = cases0.nonEmpty
      if (!isFamily) {
        checkEffectTypeParams(sym, tparams0)
      }
      val kenv = if (isFamily) getKindEnvFromFamilyParams(tparams0, sym) else getKindEnvFromTypeParams(tparams0)
      val cases = cases0.map {
        case ResolvedAst.Declaration.EffectCase(caseSym, tpes, caseLoc) =>
          KindedAst.EffectCase(caseSym, tpes.map(visitType(_, Kind.Star, kenv, root)), caseLoc)
      }
      val tparams = tparams0.map(visitTypeParam(_, kenv))
      val targs = tparams.map(tparam => Type.Var(tparam.sym, tparam.loc.asSynthetic))
      val tpe = Type.mkApply(Type.Cst(TypeConstructor.Effect(sym, declKinds.effectKinds(sym)), sym.loc.asSynthetic), targs, sym.loc.asSynthetic)
      val ops = ops0.map(visitOp(_, tparams, tpe, kenv, root))
      if (isFamily) {
        checkEffectFamilyOperation(sym, tparams, ops)
      }
      KindedAst.Effect(doc, ann, mod, sym, tparams, cases, ops, loc)
  }

  /**
    * Reports an error unless the effect family `sym` has exactly one operation, and that operation takes exactly
    * one argument: a value of the family at the index of the family.
    *
    * A handler of the family dispatches on that value, and the backend lowers a handler to that one operation.
    */
  private def checkEffectFamilyOperation(sym: Symbol.EffSym, tparams: List[KindedAst.TypeParam], ops: List[KindedAst.Op])(implicit sctx: SharedContext): Unit = {
    def isValueAtIndex(tpe: Type): Boolean = (Type.eraseAliases(tpe), tparams) match {
      case (Type.Apply(Type.Cst(TypeConstructor.EffectValue(fam), _), Type.Var(idx, _), _), tparam :: Nil) => fam == sym && idx == tparam.sym
      case _ => false
    }

    ops match {
      case op :: Nil => op.spec.fparams.toList match {
        case fparam :: Nil if isValueAtIndex(fparam.tpe) => // OK
        case _ => sctx.errors.add(KindError.IllegalEffectFamilyOperation(sym, op.sym.loc))
      }
      case _ => sctx.errors.add(KindError.IllegalEffectFamilyOperation(sym, sym.loc))
    }
  }

  /**
    * Reports an error for every type parameter of the effect `sym` that has a kind other than `Type`.
    *
    * The heap effects `Read` and `Write` are the only effects that take a `Region` parameter.
    *
    * The parameter keeps its declared kind, so that the rest of the program is kinded as written.
    */
  private def checkEffectTypeParams(sym: Symbol.EffSym, tparams0: List[ResolvedAst.TypeParam])(implicit sctx: SharedContext): Unit = tparams0.foreach {
    case ResolvedAst.TypeParam.Kinded(_, _, Kind.Region, _) if Symbol.isHeapEff(sym) => // OK: A heap effect.
    case ResolvedAst.TypeParam.Kinded(name, _, kind, loc) if kind != Kind.Star =>
      sctx.errors.add(KindError.IllegalEffectTypeParamKind(sym, name, kind, loc))
    case _ => // OK: The type parameter has kind `Type`, the default for an unkinded type parameter.
  }

  /**
    * Performs kinding on the all the definition specifications in the given root.
    *
    * Returns each spec together with the kind environment inferred for it, so that
    * `visitDef` can reuse the environment instead of recomputing it.
    */
  private def visitDefSpecs(root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Map[Symbol.DefnSym, (KindedAst.Spec, KindEnv)] = {
    ParOps.parMapValues(root.defs) {
      case defn => flix.profile(defn.sym, defn.loc) {
        val kenv = getKindEnvFromSpec(defn.spec, KindEnv.empty, root)
        val spec = visitSpec(defn.spec, Nil, None, kenv, root)
        (spec, kenv)
      }
    }
  }

  /**
    * Performs kinding on the all the signature specifications in the given root.
    */
  private def visitSigSpecs(root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Map[Symbol.SigSym, KindedAst.Spec] = {
    val sigs = root.traits.values.flatMap(_.sigs).toMap
    ParOps.parMapValues(sigs) {
      case sig =>
        val trt = root.traits(sig.sym.trt)
        val kenv0 = getKindEnvFromTypeParam(trt.tparam)
        val kenv = getKindEnvFromSpec(sig.spec, kenv0, root)
        visitSpec(sig.spec, Nil, None, kenv, root)
    }
  }

  /**
    * Performs kinding on the all the definitions in the given root.
    */
  private def visitDefs(root: ResolvedAst.Root, oldRoot: KindedAst.Root, changeSet: ChangeSet)(implicit rootEnv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Map[Symbol.DefnSym, KindedAst.Def] = {
    changeSet.updateStaleValues(root.defs, oldRoot.defs)(ParOps.parMapValues(_)(defn => flix.profile(defn.sym, defn.loc)(visitDef(defn, KindEnv.empty, root))))
  }

  /**
    * Performs kinding on the given def under the given kind environment.
    */
  private def visitDef(def0: ResolvedAst.Declaration.Def, kenv0: KindEnv, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Def = def0 match {
    case ResolvedAst.Declaration.Def(sym, spec0, exp0, loc) =>
      // For a top-level def the spec and its kind environment were already computed
      // in `visitDefSpecs`, so we reuse them. Instance defs are not in
      // `defSpecs`, so we compute them here under the given `kenv0`.
      val (spec, kenv) = renv.defSpecs.getOrElse(sym, {
        val kenv = getKindEnvFromSpec(spec0, kenv0, root)
        (visitSpec(spec0, Nil, None, kenv, root), kenv)
      })
      val exp = visitExp(exp0, kenv, root)(RegionScope.Top, renv, declKinds, sctx, flix)
      KindedAst.Def(sym, spec, exp, loc)
  }

  /**
    * Performs kinding on all the vals in the given root.
    *
    * A val has no type parameters, so there is nothing to bind a free type (or kind)
    * variable against: its declared type is kinded under an empty kind environment,
    * the same way a struct field's type is.
    */
  private def visitVals(root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Map[Symbol.ValSym, KindedAst.Val] = {
    ParOps.parMapValues(root.vals)(visitVal(_, root))
  }

  /**
    * Performs kinding on the given val.
    */
  private def visitVal(val0: ResolvedAst.Declaration.Val, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Val = val0 match {
    case ResolvedAst.Declaration.Val(sym, doc, ann, mod, tpe0, exp0, loc) =>
      val tpe = visitType(tpe0, Kind.Star, KindEnv.empty, root)
      val exp = visitExp(exp0, KindEnv.empty, root)(RegionScope.Top, renv, declKinds, sctx, flix)
      KindedAst.Val(sym, doc, ann, mod, tpe, exp, loc)
  }

  /**
    * Performs kinding on the given sig under the given kind environment.
    */
  private def visitSig(sig0: ResolvedAst.Declaration.Sig, traitTparam: KindedAst.TypeParam, kenv0: KindEnv, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Sig = sig0 match {
    case ResolvedAst.Declaration.Sig(sym, spec0, exp0, loc) =>
      val kenv = getKindEnvFromSpec(spec0, kenv0, root)
      val spec = visitSpec(spec0, List(traitTparam.sym), None, kenv, root)
      val exp = exp0.map(visitExp(_, kenv, root)(RegionScope.Top, renv, declKinds, sctx, flix))
      KindedAst.Sig(sym, spec, exp, loc)
  }

  /**
    * Performs kinding on the given effect operation under the given kind environment.
    */
  private def visitOp(op: ResolvedAst.Declaration.Op, tparams: List[KindedAst.TypeParam], eff: Type, kenv0: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Op = op match {
    case ResolvedAst.Declaration.Op(sym, spec0, loc) =>
      val kenv = inferSpec(spec0, kenv0, root)
      val spec = visitSpec(spec0, tparams.map(_.sym), Some(eff), kenv, root)
      KindedAst.Op(sym, spec, loc)
  }

  /**
    * Performs kinding on the given spec under the given kind environment.
    *
    * Adds `quantifiers` to the generated scheme's quantifier list.
    * Adds `effect` to the generated scheme's effect set
    */
  private def visitSpec(spec0: ResolvedAst.Spec, quantifiers: List[Symbol.KindedTypeVarSym], effect: Option[Type], kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Spec = spec0 match {
    case ResolvedAst.Spec(doc, ann, mod, tparams0, fparams0, tpe0, eff0, tconstrs0, econstrs0) =>
      val tparams = tparams0.map(visitTypeParam(_, kenv))
      val fparams = fparams0.map(visitFormalParam(_, kenv, root))
      val tpe = visitType(tpe0, Kind.Star, kenv, root)
      val declaredEff = eff0.map(visitEff(_, kenv, root))
      // If we're inside an effect, add that effect to the scheme.
      val eff = effect match {
        case None => declaredEff
        case Some(tpe) =>
          Some(
            Type.mkUnion(
              tpe,
              declaredEff.getOrElse(Type.Pure),
              SourceLocation.Unknown
            )
          )
      }
      val tconstrs = tconstrs0.map(visitTraitConstraint(_, kenv, root))
      val econstrs = econstrs0.collect {
        case ResolvedAst.EqualityConstraint(UnkindedType.AssocType(symUse, arg, _), tpe2, loc) =>
          visitEqualityConstraint(symUse, arg, tpe2, loc, kenv, root)
      }
      val allQuantifiers = quantifiers ::: tparams.map(_.sym)
      val base = Type.mkUncurriedArrowWithEffect(fparams.map(_.tpe), eff.getOrElse(Type.Pure), tpe, tpe.loc)
      val sc = Scheme(allQuantifiers, tconstrs, econstrs, base)
      KindedAst.Spec(doc, ann, mod, tparams, fparams, sc, tpe, eff, tconstrs, econstrs)
  }

  /**
    * Performs kinding on the given associated type signature under the given kind environment.
    */
  private def visitAssocTypeSig(s0: ResolvedAst.Declaration.AssocTypeSig, kenv: KindEnv, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.AssocTypeSig = s0 match {
    case ResolvedAst.Declaration.AssocTypeSig(doc, mod, sym, tparam0, kind, tpe0, loc) =>
      val tparam = visitTypeParam(tparam0, kenv)
      val tpe = tpe0.map(visitType(_, kind, kenv, root))
      KindedAst.AssocTypeSig(doc, mod, sym, tparam, kind, tpe, loc)
  }

  /**
    * Performs kinding on the given associated type definition under the given kind environment.
    */
  private def visitAssocTypeDef(d0: ResolvedAst.Declaration.AssocTypeDef, trtKind: Kind, kenv: KindEnv, root: ResolvedAst.Root)(implicit renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.AssocTypeDef = d0 match {
    case ResolvedAst.Declaration.AssocTypeDef(doc, mod, symUse, arg0, tpe0, loc) =>
      val trt = root.traits(symUse.sym.trt)
      val assocSig = trt.assocs.find(assoc => assoc.sym == symUse.sym).get
      val tpeKind = assocSig.kind
      val args = visitType(arg0, trtKind, kenv, root)
      val tpe = visitType(tpe0, tpeKind, kenv, root)
      KindedAst.AssocTypeDef(doc, mod, symUse, args, tpe, loc)
  }

  /**
    * Performs kinding on the given expression under the given kind environment.
    */
  private def visitExp(exp00: ResolvedAst.Expr, kenv0: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Expr = {
    exp00 match {
      case ResolvedAst.Expr.Var(sym, loc) =>
        KindedAst.Expr.Var(sym, loc)

      case ResolvedAst.Expr.Val(symUse, loc) =>
        val tvar = Type.freshVar(Kind.Star, loc)
        KindedAst.Expr.Val(symUse, tvar, loc)

      case ResolvedAst.Expr.Hole(sym, env, loc) =>
        KindedAst.Expr.Hole(sym, env, loc)

      case ResolvedAst.Expr.HoleWithExp(exp0, env, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.HoleWithExp(exp, env, loc)

      case ResolvedAst.Expr.OpenAs(symUse, exp0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.OpenAs(symUse, exp, loc)

      case ResolvedAst.Expr.Use(sym, alias, exp0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.Use(sym, alias, exp, loc)

      case ResolvedAst.Expr.Cst(cst, loc) =>
        KindedAst.Expr.Cst(cst, loc)

      case e: ResolvedAst.Expr.ApplyExpr => visitApplyExpr(e, kenv0, root)

      case ResolvedAst.Expr.Lambda(fparam0, exp0, loc) =>
        val fparam = visitFormalParam(fparam0, kenv0, root)
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.Lambda(fparam, exp, loc)

      case ResolvedAst.Expr.Unary(sop, exp0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.Unary(sop, exp, loc)

      case ResolvedAst.Expr.Binary(sop, exp10, exp20, loc) =>
        val exp1 = visitExp(exp10, kenv0, root)
        val exp2 = visitExp(exp20, kenv0, root)
        KindedAst.Expr.Binary(sop, exp1, exp2, loc)

      case ResolvedAst.Expr.IfThenElse(exp10, exp20, exp30, loc) =>
        val exp1 = visitExp(exp10, kenv0, root)
        val exp2 = visitExp(exp20, kenv0, root)
        val exp3 = visitExp(exp30, kenv0, root)
        KindedAst.Expr.IfThenElse(exp1, exp2, exp3, loc)

      case ResolvedAst.Expr.Stm(exps0, exp0, loc) =>
        val exps = exps0.map(visitExp(_, kenv0, root))
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.Stm(exps, exp, loc)

      case ResolvedAst.Expr.Discard(exp0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.Discard(exp, loc)

      case ResolvedAst.Expr.Let(sym, exp10, exp20, loc) =>
        val exp1 = visitExp(exp10, kenv0, root)
        val exp2 = visitExp(exp20, kenv0, root)
        KindedAst.Expr.Let(sym, exp1, exp2, loc)

      case ResolvedAst.Expr.LocalDef(ann, sym, fparams0, exp10, exp20, loc) =>
        // we must infer the formal parameters because the may contain wildcard types
        // which would not appear in the function's kenv
        val fparamKenvs = fparams0.toList.map(inferFormalParam(_, kenv0, root))
        val kenv1 = KindEnv.merge(kenv0 :: fparamKenvs)
        val fparams = fparams0.map(visitFormalParam(_, kenv1, root))
        val exp1 = visitExp(exp10, kenv1, root)
        // We visit exp2 outside the new kenv since it's not in the def's scope
        val exp2 = visitExp(exp20, kenv0, root)
        KindedAst.Expr.LocalDef(ann, sym, fparams, exp1, exp2, loc)

      case ResolvedAst.Expr.Region(sym, regSym, exp0, loc) =>
        // Record that we enter the new scope.
        val newScope = scope.enter(regSym)
        val exp = visitExp(exp0, kenv0, root)(newScope, renv, declKinds, sctx, flix)
        KindedAst.Expr.Region(sym, regSym, exp, loc)

      case ResolvedAst.Expr.Match(exp0, rules0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        val rules = rules0.map(visitMatchRule(_, kenv0, root))
        KindedAst.Expr.Match(exp, rules, loc)

      case ResolvedAst.Expr.RestrictableChoose(star, exp0, rules0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        val rules = rules0.map(visitRestrictableChooseRule(_, kenv0, root))
        KindedAst.Expr.RestrictableChoose(star, exp, rules, loc)

      case ResolvedAst.Expr.ExtMatch(exp, rules, loc) =>
        val e = visitExp(exp, kenv0, root)
        val rs = rules.map(visitExtMatchRule(_, kenv0, root))

        KindedAst.Expr.ExtMatch(e, rs, loc)

      case e: ResolvedAst.Expr.DataExpr => visitDataExpr(e, kenv0, root)

      case ResolvedAst.Expr.Ascribe(exp0, expectedType0, expectedEff0, loc) =>
        val exp = visitExp(exp0, kenv0, root)

        // We must infer for the ascriptions because they may have wildcard types,
        // which won't be found in the kenv of the function
        val kenvTpe = expectedType0.map(inferType(_, Kind.Star, kenv0, root)).getOrElse(KindEnv.empty)
        val kenvEff = expectedEff0.map(inferType(_, Kind.Eff, kenv0, root)).getOrElse(KindEnv.empty)
        val kenv = KindEnv.merge(kenv0, kenvTpe, kenvEff)
        val expectedType = expectedType0.map(visitType(_, Kind.Star, kenv, root))
        val expectedEff = expectedEff0.map(visitType(_, Kind.Eff, kenv, root))
        KindedAst.Expr.Ascribe(exp, expectedType, expectedEff, loc)

      case ResolvedAst.Expr.InstanceOf(exp0, clazz, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.InstanceOf(exp, clazz, loc)

      case ResolvedAst.Expr.CheckedCast(cast, exp0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.CheckedCast(cast, exp, loc)

      case ResolvedAst.Expr.UncheckedCast(exp0, declaredType0, declaredEff0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        val declaredType = declaredType0.map(visitType(_, Kind.Star, kenv0, root))
        val declaredEff = declaredEff0.map(visitType(_, Kind.Eff, kenv0, root))
        KindedAst.Expr.UncheckedCast(exp, declaredType, declaredEff, loc)

      case ResolvedAst.Expr.Unsafe(exp0, eff0, asEff0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        val eff = visitType(eff0, Kind.Eff, kenv0, root)
        val asEff = asEff0.map(visitType(_, Kind.Eff, kenv0, root))
        KindedAst.Expr.Unsafe(exp, eff, asEff, loc)

      case ResolvedAst.Expr.TryCatch(exp0, rules0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        val rules = rules0.map(visitCatchRule(_, kenv0, root))
        KindedAst.Expr.TryCatch(exp, rules, loc)

      case ResolvedAst.Expr.Throw(exp0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        KindedAst.Expr.Throw(exp, loc)

      case ResolvedAst.Expr.Handler(symUse, rules0, loc) =>
        val rules = rules0.map(visitHandlerRule(_, kenv0, root))
        KindedAst.Expr.Handler(symUse, rules, loc)

      case ResolvedAst.Expr.Intercept(exp0, symUse, rules0, loc) =>
        val exp = visitExp(exp0, kenv0, root)
        val rules = rules0.map {
          case ResolvedAst.InterceptRule(pat0, resumption, body0, l) =>
            val pat = pat0 match {
              case ResolvedAst.InterceptPattern.Case(alias, caseUse, pats, l1) => KindedAst.InterceptPattern.Case(alias, caseUse, pats, l1)
              case ResolvedAst.InterceptPattern.Wild(alias, l1) => KindedAst.InterceptPattern.Wild(alias, l1)
            }
            KindedAst.InterceptRule(pat, resumption, visitExp(body0, kenv0, root), l)
        }
        KindedAst.Expr.Intercept(exp, symUse, rules, loc)

      case ResolvedAst.Expr.RunWith(exp10, exp20, loc) =>
        val exp1 = visitExp(exp10, kenv0, root)
        val exp2 = visitExp(exp20, kenv0, root)
        KindedAst.Expr.RunWith(exp1, exp2, loc)

      case e: ResolvedAst.Expr.JvmExpr => visitJvmExpr(e, kenv0, root)

      case e: ResolvedAst.Expr.ChannelExpr => visitChannelExpr(e, kenv0, root)

      case e: ResolvedAst.Expr.FixpointExpr => visitFixpointExpr(e, kenv0, root)

      case ResolvedAst.Expr.Error(m) =>
        KindedAst.Expr.Error(m)
    }
  }

  /** Performs kinding on the application `exp0` under the kind environment `kenv0`. */
  private def visitApplyExpr(exp0: ResolvedAst.Expr.ApplyExpr, kenv0: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Expr = exp0 match {
    case ResolvedAst.Expr.ApplyClo(exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.ApplyClo(exp1, exp2, loc)

    case ResolvedAst.Expr.ApplyDef(symUse, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.ApplyDef(symUse, exps, loc)

    case ResolvedAst.Expr.ApplyLocalDef(symUse, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.ApplyLocalDef(symUse, exps, loc)

    case ResolvedAst.Expr.ApplyOp(symUse, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.ApplyOp(symUse, exps, loc)

    case ResolvedAst.Expr.ApplySig(symUse, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.ApplySig(symUse, exps, loc)
  }

  /** Performs kinding on the data expression `exp0` under the kind environment `kenv0`: tags, tuples, records, arrays, structs, vectors and lazy values. */
  private def visitDataExpr(exp0: ResolvedAst.Expr.DataExpr, kenv0: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Expr = exp0 match {
    case ResolvedAst.Expr.Tag(symUse, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.Tag(symUse, exps, loc)

    case ResolvedAst.Expr.EffectCase(symUse, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.EffectCase(symUse, exps, loc)

    case ResolvedAst.Expr.RestrictableTag(symUse, exps0, isOpen, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.RestrictableTag(symUse, exps, isOpen, loc)

    case ResolvedAst.Expr.ExtTag(label, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.ExtTag(label, exps, loc)

    case ResolvedAst.Expr.Tuple(exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.Tuple(exps, loc)

    case ResolvedAst.Expr.RecordSelect(exp0, label, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.RecordSelect(exp, label, loc)

    case ResolvedAst.Expr.RecordExtend(label, exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.RecordExtend(label, exp1, exp2, loc)

    case ResolvedAst.Expr.RecordRestrict(label, exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.RecordRestrict(label, exp, loc)

    case ResolvedAst.Expr.ArrayLit(exps0, exp0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.ArrayLit(exps, exp, loc)

    case ResolvedAst.Expr.ArrayNew(exp10, exp20, exp30, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      val exp3 = visitExp(exp30, kenv0, root)
      KindedAst.Expr.ArrayNew(exp1, exp2, exp3, loc)

    case ResolvedAst.Expr.ArrayLoad(exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.ArrayLoad(exp1, exp2, loc)

    case ResolvedAst.Expr.ArrayStore(exp10, exp20, exp30, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      val exp3 = visitExp(exp30, kenv0, root)
      KindedAst.Expr.ArrayStore(exp1, exp2, exp3, loc)

    case ResolvedAst.Expr.ArrayLength(exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.ArrayLength(exp, loc)

    case ResolvedAst.Expr.ArraySlice(exp10, exp20, exp30, exp40, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      val exp3 = visitExp(exp30, kenv0, root)
      val exp4 = visitExp(exp40, kenv0, root)
      KindedAst.Expr.ArraySlice(exp1, exp2, exp3, exp4, loc)

    case ResolvedAst.Expr.StructNew(sym, exps0, region0, loc) =>
      val fields = exps0.map {
        case (symUse, fieldExp0) =>
          val exp = visitExp(fieldExp0, kenv0, root)
          (symUse, exp)
      }
      val region = region0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.StructNew(sym, fields, region, loc)

    case ResolvedAst.Expr.StructGet(exp0, symUse, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.StructGet(exp, symUse, loc)

    case ResolvedAst.Expr.StructPut(exp10, symUse, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.StructPut(exp1, symUse, exp2, loc)

    case ResolvedAst.Expr.VectorLit(exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.VectorLit(exps, loc)

    case ResolvedAst.Expr.VectorLoad(exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.VectorLoad(exp1, exp2, loc)

    case ResolvedAst.Expr.VectorLength(exp, loc) =>
      val e = visitExp(exp, kenv0, root)
      KindedAst.Expr.VectorLength(e, loc)

    case ResolvedAst.Expr.Lazy(exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.Lazy(exp, loc)

    case ResolvedAst.Expr.Force(exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.Force(exp, loc)
  }

  /** Performs kinding on the Java interop expression `exp0` under the kind environment `kenv0`. */
  private def visitJvmExpr(exp0: ResolvedAst.Expr.JvmExpr, kenv0: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Expr = exp0 match {
    case ResolvedAst.Expr.InvokeConstructor(clazz, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.InvokeConstructor(clazz, exps, loc)

    case ResolvedAst.Expr.InvokeSuperConstructor(clazz, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.InvokeSuperConstructor(clazz, exps, loc)

    case ResolvedAst.Expr.InvokeMethod(exp0, methodName, exps0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.InvokeMethod(exp, methodName, exps, loc)

    case ResolvedAst.Expr.InvokeSuperMethod(clazz, methodName, exps0, targs0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      val targs = targs0.map(visitType(_, Kind.Star, kenv0, root))
      KindedAst.Expr.InvokeSuperMethod(clazz, methodName, exps, targs, loc)

    case ResolvedAst.Expr.InvokeStaticMethod(clazz, methodName, exps0, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.InvokeStaticMethod(clazz, methodName, exps, loc)

    case ResolvedAst.Expr.GetField(exp0, fieldName, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.GetField(exp, fieldName, loc)

    case ResolvedAst.Expr.PutField(field, clazz, exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.PutField(field, clazz, exp1, exp2, loc)

    case ResolvedAst.Expr.GetStaticField(field, loc) =>
      KindedAst.Expr.GetStaticField(field, loc)

    case ResolvedAst.Expr.PutStaticField(field, exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.PutStaticField(field, exp, loc)

    case ResolvedAst.Expr.NewObject(sym, clazz, targs0, constructors0, methods0, loc) =>
      val targs = targs0.map(visitType(_, Kind.Star, kenv0, root))
      val constructors = constructors0.map(visitJvmConstructor(_, kenv0, root))
      val methods = methods0.map(visitJvmMethod(_, kenv0, root))
      KindedAst.Expr.NewObject(sym, clazz, targs, constructors, methods, loc)
  }

  /** Performs kinding on the channel or concurrency expression `exp0` under the kind environment `kenv0`. */
  private def visitChannelExpr(exp0: ResolvedAst.Expr.ChannelExpr, kenv0: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Expr = exp0 match {
    case ResolvedAst.Expr.NewChannel(exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.NewChannel(exp, loc)

    case ResolvedAst.Expr.GetChannel(exp0, loc) =>
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.GetChannel(exp, loc)

    case ResolvedAst.Expr.PutChannel(exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.PutChannel(exp1, exp2, loc)

    case ResolvedAst.Expr.SelectChannel(rules0, exp0, loc) =>
      val rules = rules0.map(visitSelectChannelRule(_, kenv0, root))
      val exp = exp0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.SelectChannel(rules, exp, loc)

    case ResolvedAst.Expr.Spawn(exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.Spawn(exp1, exp2, loc)

    case ResolvedAst.Expr.ParYield(frags0, exp0, loc) =>
      val frags = frags0.map {
        case ResolvedAst.ParYieldFragment(pat1, exp1, l0) =>
          val pat = visitPattern(pat1, kenv0, root)
          val exp = visitExp(exp1, kenv0, root)
          KindedAst.ParYieldFragment(pat, exp, l0)
      }
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.ParYield(frags, exp, loc)
  }

  /** Performs kinding on the Datalog expression `exp0` under the kind environment `kenv0`. */
  private def visitFixpointExpr(exp0: ResolvedAst.Expr.FixpointExpr, kenv0: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Expr = exp0 match {
    case ResolvedAst.Expr.FixpointConstraintSet(cs0, loc) =>
      val cs = cs0.map(visitConstraint(_, kenv0, root))
      KindedAst.Expr.FixpointConstraintSet(cs, loc)

    case ResolvedAst.Expr.FixpointLambda(pparams0, exp0, loc) =>
      val pparams = pparams0.map(visitPredicateParam(_, kenv0, root))
      val exp = visitExp(exp0, kenv0, root)
      KindedAst.Expr.FixpointLambda(pparams, exp, loc)

    case ResolvedAst.Expr.FixpointMerge(exp10, exp20, loc) =>
      val exp1 = visitExp(exp10, kenv0, root)
      val exp2 = visitExp(exp20, kenv0, root)
      KindedAst.Expr.FixpointMerge(exp1, exp2, loc)

    case ResolvedAst.Expr.FixpointQueryWithProvenance(exps, select, withh, loc) =>
      val es = exps.map(visitExp(_, kenv0, root))
      val s = visitHeadPredicate(select, kenv0, root)
      KindedAst.Expr.FixpointQueryWithProvenance(es, s, withh, loc)

    case ResolvedAst.Expr.FixpointQueryWithSelect(exps, queryExp, selects, from, where, pred, loc) =>
      val es = exps.map(visitExp(_, kenv0, root))
      val qe = visitExp(queryExp, kenv0, root)
      val ss = selects.map(visitExp(_, kenv0, root))
      val f = from.map(visitBodyPredicate(_, kenv0, root))
      val w = where.map(visitExp(_, kenv0, root))
      KindedAst.Expr.FixpointQueryWithSelect(es, qe, ss, f, w, pred, loc)

    case ResolvedAst.Expr.FixpointSolveWithProject(exps, optPreds, mode, loc) =>
      val es = exps.map(visitExp(_, kenv0, root))
      KindedAst.Expr.FixpointSolveWithProject(es, optPreds, mode, loc)

    case ResolvedAst.Expr.FixpointInjectInto(exps0, predsAndArities, loc) =>
      val exps = exps0.map(visitExp(_, kenv0, root))
      KindedAst.Expr.FixpointInjectInto(exps, predsAndArities, loc)
  }

  /**
    * Performs kinding on the given match rule under the given kind environment.
    */
  private def visitMatchRule(rule0: ResolvedAst.MatchRule, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.MatchRule = rule0 match {
    case ResolvedAst.MatchRule(pat0, guard0, exp0, loc) =>
      val pat = visitPattern(pat0, kenv, root)
      val guard = guard0.map(visitExp(_, kenv, root))
      val exp = visitExp(exp0, kenv, root)
      KindedAst.MatchRule(pat, guard, exp, loc)
  }

  /**
    * Performs kinding on the given ext match rule under the given kind environment.
    */
  private def visitExtMatchRule(rule0: ResolvedAst.ExtMatchRule, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.ExtMatchRule = rule0 match {
    case ResolvedAst.ExtMatchRule(pat0, exp0, loc) =>
      val pat = visitExtPattern(pat0)
      val exp = visitExp(exp0, kenv, root)
      KindedAst.ExtMatchRule(pat, exp, loc)
  }

  /**
    * Performs kinding on the given relational choice rule under the given kind environment.
    */
  private def visitRestrictableChooseRule(rule0: ResolvedAst.RestrictableChooseRule, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.RestrictableChooseRule = rule0 match {
    case ResolvedAst.RestrictableChooseRule(pat0, exp0) =>
      val pat = visitRestrictableChoosePattern(pat0)
      val exp = visitExp(exp0, kenv, root)
      KindedAst.RestrictableChooseRule(pat, exp)
  }

  /**
    * Performs kinding on the given catch rule under the given kind environment.
    */
  private def visitCatchRule(rule0: ResolvedAst.CatchRule, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.CatchRule = rule0 match {
    case ResolvedAst.CatchRule(sym, clazz, exp0, loc) =>
      val exp = visitExp(exp0, kenv, root)
      KindedAst.CatchRule(sym, clazz, exp, loc)
  }

  /**
    * Performs kinding on the given handler rule under the given kind environment.
    */
  private def visitHandlerRule(rule0: ResolvedAst.HandlerRule, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.HandlerRule = rule0 match {
    case ResolvedAst.HandlerRule(symUse, fparams0, exp0, loc) =>
      val fparams = fparams0.map(visitFormalParam(_, kenv, root))
      val exp = visitExp(exp0, kenv, root)
      KindedAst.HandlerRule(symUse, fparams, exp, loc)
  }

  /**
    * Performs kinding on the given select channel rule under the given kind environment.
    */
  private def visitSelectChannelRule(rule0: ResolvedAst.SelectChannelRule, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.SelectChannelRule = rule0 match {
    case ResolvedAst.SelectChannelRule(sym, chan0, exp0, loc) =>
      val chan = visitExp(chan0, kenv, root)
      val exp = visitExp(exp0, kenv, root)
      KindedAst.SelectChannelRule(sym, chan, exp, loc)
  }

  /**
    * Performs kinding on the given pattern under the given kind environment.
    */
  private def visitPattern(pat00: ResolvedAst.Pattern, kenv: KindEnv, root: ResolvedAst.Root): KindedAst.Pattern = pat00 match {
    case ResolvedAst.Pattern.Wild(loc) =>
      KindedAst.Pattern.Wild(loc)

    case ResolvedAst.Pattern.Var(sym, loc) =>
      KindedAst.Pattern.Var(sym, loc)

    case ResolvedAst.Pattern.Cst(cst, loc) => KindedAst.Pattern.Cst(cst, loc)
    case ResolvedAst.Pattern.Tag(symUse, pats0, loc) =>
      val pats = pats0.map(visitPattern(_, kenv, root))
      KindedAst.Pattern.Tag(symUse, pats, loc)

    case ResolvedAst.Pattern.Tuple(pats0, loc) =>
      val pats = pats0.map(visitPattern(_, kenv, root))
      KindedAst.Pattern.Tuple(pats, loc)

    case ResolvedAst.Pattern.Record(pats0, pat0, loc) =>
      val pats = pats0.map {
        case ResolvedAst.Pattern.Record.RecordLabelPattern(label, pat1, loc1) =>
          val pat = visitPattern(pat1, kenv, root)
          KindedAst.Pattern.Record.RecordLabelPattern(label, pat, loc1)
      }
      val pat = visitPattern(pat0, kenv, root)
      KindedAst.Pattern.Record(pats, pat, loc)

    case ResolvedAst.Pattern.Error(loc) =>
      KindedAst.Pattern.Error(loc)
  }

  /**
    * Performs kinding on the given ext pattern under the given kind environment.
    */
  private def visitExtPattern(pat0: ResolvedAst.ExtPattern): KindedAst.ExtPattern = pat0 match {
    case ResolvedAst.ExtPattern.Default(loc) =>
      KindedAst.ExtPattern.Default(loc)

    case ResolvedAst.ExtPattern.Tag(label, pats, loc) =>
      val ps = pats.map(visitExtTagPattern)
      KindedAst.ExtPattern.Tag(label, ps, loc)

    case ResolvedAst.ExtPattern.Error(loc) =>
      KindedAst.ExtPattern.Error(loc)
  }

  /**
    * Performs kinding on the given ext tag pattern under the given kind environment.
    */
  private def visitExtTagPattern(pat0: ResolvedAst.ExtTagPattern): KindedAst.ExtTagPattern = pat0 match {
    case ResolvedAst.ExtTagPattern.Wild(loc) =>
      KindedAst.ExtTagPattern.Wild(loc)

    case ResolvedAst.ExtTagPattern.Var(sym, loc) =>
      KindedAst.ExtTagPattern.Var(sym, loc)

    case ResolvedAst.ExtTagPattern.Unit(loc) =>
      KindedAst.ExtTagPattern.Unit(loc)

    case ResolvedAst.ExtTagPattern.Error(loc) =>
      KindedAst.ExtTagPattern.Error(loc)
  }

  /**
    * Performs kinding on the given restrictable choice pattern under the given kind environment.
    */
  private def visitRestrictableChoosePattern(pat00: ResolvedAst.RestrictableChoosePattern): KindedAst.RestrictableChoosePattern = pat00 match {
    case ResolvedAst.RestrictableChoosePattern.Tag(symUse, pats0, loc) =>
      val pats = pats0.map(visitRestrictableChoosePatternVarOrWild)
      KindedAst.RestrictableChoosePattern.Tag(symUse, pats, loc)

    case ResolvedAst.RestrictableChoosePattern.Error(loc) =>
      KindedAst.RestrictableChoosePattern.Error(loc)
  }

  /**
    * Performs kinding on the given restrictable choice pattern under the given kind environment.
    */
  private def visitRestrictableChoosePatternVarOrWild(pat0: ResolvedAst.RestrictableChoosePattern.VarOrWild): KindedAst.RestrictableChoosePattern.VarOrWild = pat0 match {
    case ResolvedAst.RestrictableChoosePattern.Wild(loc) =>
      KindedAst.RestrictableChoosePattern.Wild(loc)

    case ResolvedAst.RestrictableChoosePattern.Var(sym, loc) =>
      KindedAst.RestrictableChoosePattern.Var(sym, loc)

    case ResolvedAst.RestrictableChoosePattern.Error(loc) =>
      KindedAst.RestrictableChoosePattern.Error(loc)
  }

  /**
    * Performs kinding on the given constraint under the given kind environment.
    */
  private def visitConstraint(constraint0: ResolvedAst.Constraint, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Constraint = constraint0 match {
    case ResolvedAst.Constraint(cparams0, head0, body0, loc) =>
      val cparams = cparams0.map(visitConstraintParam)
      val head = visitHeadPredicate(head0, kenv, root)
      val body = body0.map(visitBodyPredicate(_, kenv, root))
      KindedAst.Constraint(cparams, head, body, loc)
  }

  /**
    * Performs kinding on the given constraint param under the given kind environment.
    */
  private def visitConstraintParam(cparam0: ResolvedAst.ConstraintParam): KindedAst.ConstraintParam = cparam0 match {
    case ResolvedAst.ConstraintParam(sym, loc) => KindedAst.ConstraintParam(sym, loc)
  }

  /**
    * Performs kinding on the given head predicate under the given kind environment.
    */
  private def visitHeadPredicate(pred0: ResolvedAst.Predicate.Head, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Predicate.Head = pred0 match {
    case ResolvedAst.Predicate.Head.Atom(pred, den, terms0, loc) =>
      val terms = terms0.map(visitExp(_, kenv, root))
      KindedAst.Predicate.Head.Atom(pred, den, terms, loc)
  }

  /**
    * Performs kinding on the given body predicate under the given kind environment.
    */
  private def visitBodyPredicate(pred0: ResolvedAst.Predicate.Body, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.Predicate.Body = pred0 match {
    case ResolvedAst.Predicate.Body.Atom(pred, den, polarity, fixity, terms0, loc) =>
      val terms = terms0.map(visitPattern(_, kenv, root))
      KindedAst.Predicate.Body.Atom(pred, den, polarity, fixity, terms, loc)

    case ResolvedAst.Predicate.Body.Functional(syms, exp0, loc) =>
      val exp = visitExp(exp0, kenv, root)
      KindedAst.Predicate.Body.Functional(syms, exp, loc)

    case ResolvedAst.Predicate.Body.Guard(exp0, loc) =>
      val exp = visitExp(exp0, kenv, root)
      KindedAst.Predicate.Body.Guard(exp, loc)
  }

  /**
    * Performs kinding on the given type variable under the given kind environment, with `expectedKind` expected from context.
    */
  private def visitTypeVar(tvar: UnkindedType.Var, expectedKind: Kind, kenv: KindEnv)(implicit sctx: SharedContext): Type.Var = tvar match {
    case UnkindedType.Var(sym0, loc) =>
      val sym = visitTypeVarSym(sym0, expectedKind, kenv, loc)
      Type.Var(sym, loc)
  }

  /**
    * Performs kinding on the given type variable symbol under the given kind environment, with `expectedKind` expected from context.
    */
  private def visitTypeVarSym(sym: Symbol.UnkindedTypeVarSym, expectedKind: Kind, kenv: KindEnv, loc: SourceLocation)(implicit sctx: SharedContext): Symbol.KindedTypeVarSym = {
    kenv.map.get(sym) match {
      // Case 1: we don't know about this kind, just ascribe it with what the context expects
      case None => sym.withKind(expectedKind)
      // Case 2: we know about this kind, make sure it's behaving as we expect
      case Some(actualKind) =>
        unify(expectedKind, actualKind) match {
          case Some(kind) => sym.withKind(kind)
          case None =>
            val e = mkUnexpectedKindError(expectedKind, actualKind, loc)
            sctx.errors.add(e)
            sym.withKind(Kind.Error)
        }
    }
  }


  /**
    * Performs kinding on the given type under the given kind environment, with `expectedKind` expected from context.
    * This is roughly analogous to the reassembly of expressions under a type environment, except that:
    *   - Kind errors may be discovered here as they may not have been found during inference (or inference may not have happened at all).
    */
  private def visitType(tpe0: UnkindedType, expectedKind: Kind, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Type = tpe0 match {
    case tvar: UnkindedType.Var => visitTypeVar(tvar, expectedKind, kenv)

    // An index of an effect family is written with the operators of effects.
    case _ if expectedKind.isInstanceOf[Kind.Index] =>
      visitIndexTerm(tpe0, expectedKind.asInstanceOf[Kind.Index].sym, kenv, root)

    case UnkindedType.EffectValue(sym, loc) =>
      val kind = Kind.Index(sym) ->: Kind.Star
      unify(kind, expectedKind) match {
        case Some(_) => Type.Cst(TypeConstructor.EffectValue(sym), loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, kind, loc))
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.EffectCase(sym, loc) =>
      val kind = Kind.Index(sym.eff)
      unify(kind, expectedKind) match {
        case Some(_) => Type.Cst(TypeConstructor.IndexCase(sym), loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, kind, loc))
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.Cst(cst, loc) =>
      val kind = cst.kind
      unify(expectedKind, kind) match {
        case Some(_) => Type.Cst(cst, loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, kind, loc))
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.Apply(t10, t20, loc) =>
      val base = tpe0.baseType
      // Visit the argument with the kind demanded by the head constructor (if known),
      // so that an ill-kinded argument is reported at the argument rather than at the head.
      val t2 = visitType(t20, getExpectedArgKind(base, tpe0), kenv, root)
      val k1 = Kind.mkArrow(t2.kind, expectedKind)
      val t1 = visitType(t10, k1, kenv, root)
      val app = mkApply(t1, t2, loc)
      (base, app.kind) match {
        case (UnkindedType.Var(sym, _), Kind.Eff) =>
          sctx.errors.add(KindError.IllegalPolymorphicEffectConstructor(sym, loc))
          // Keep the illegal application underneath the error so later phases can still see
          // its type variables and avoid reporting them as unused.
          Type.Apply(Type.freshError(Kind.mkArrow(app.kind, Kind.Error), loc), app, loc)
        case _ => app
      }

    case UnkindedType.Ascribe(t, k, loc) =>
      unify(k, expectedKind) match {
        case Some(kind) => visitType(t, kind, kenv, root)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, k, loc))
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.Alias(cst, args0, t0, loc) =>
      taenv.aliases(cst.sym) match {
        case KindedAst.TypeAlias(_, _, _, _, tparams, tpe, _) =>
          // tparams.length == args0.length because Resolver checks for full application
          val args = ListOps.zip(tparams, args0).map { case (tparam, arg) => visitType(arg, tparam.sym.kind, kenv, root) }
          val t = visitType(t0, tpe.kind, kenv, root)
          unify(t.kind, expectedKind) match {
            case Some(_) => Type.Alias(cst, args, t, loc)
            case None =>
              sctx.errors.add(mkUnexpectedKindError(expectedKind, t.kind, loc))
              Type.freshError(Kind.Error, loc)
          }
      }

    case UnkindedType.AssocType(cst, arg0, loc) =>
      val trt = root.traits(cst.sym.trt)
      // TODO ASSOC-TYPES maybe have dedicated field in root for assoc types
      trt.assocs.find(_.sym == cst.sym).get match {
        case ResolvedAst.Declaration.AssocTypeSig(_, _, _, _, k0, _, _) =>
          // TODO ASSOC-TYPES for now assuming just one type parameter
          // check that the assoc type kind matches the expected
          unify(k0, expectedKind) match {
            case Some(kind) =>
              val innerExpectedKind = declKinds.traitKinds(trt.sym)
              val arg = visitType(arg0, innerExpectedKind, kenv, root)
              Type.AssocType(cst, arg, kind, loc)
            case None =>
              sctx.errors.add(mkUnexpectedKindError(expectedKind, k0, loc))
              Type.freshError(Kind.Error, loc)
          }
      }

    case UnkindedType.Arrow(eff0, arity, loc) =>
      val kind = Kind.mkArrow(arity)
      unify(kind, expectedKind) match {
        case Some(_) =>
          val eff = eff0.map(visitEff(_, kenv, root)).getOrElse(Type.Pure)
          Type.mkApply(Type.Cst(TypeConstructor.Arrow(arity), loc), List(eff), loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, kind, loc))
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.Enum(sym, loc) =>
      val kind = declKinds.enumKinds(sym)
      unify(kind, expectedKind) match {
        case Some(k) => Type.Cst(TypeConstructor.Enum(sym, k), loc)
        case None =>
          val expectedArity = Kind.kindArgs(kind).length
          val actualArity = Kind.kindArgs(expectedKind).length
          val error = if (expectedArity != actualArity) {
            KindError.MismatchedArityOfEnum(sym, expectedArity, actualArity, loc)
          } else {
            mkUnexpectedKindError(expectedKind, kind, loc)
          }
          sctx.errors.add(error)
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.Effect(sym, loc) =>
      val kind = declKinds.effectKinds(sym)
      unify(kind, expectedKind) match {
        case Some(k) => Type.Cst(TypeConstructor.Effect(sym, k), loc)
        // A bare effect family, where an effect is expected, denotes the whole family.
        case None if kind == (Kind.Index(sym) ->: Kind.Eff) && unify(Kind.Eff, expectedKind).isDefined =>
          Type.mkIndexedEffect(sym, Type.mkIndexAll(sym, loc), loc)
        case None =>
          val expectedArity = Kind.kindArgs(kind).length
          val actualArity = Kind.kindArgs(expectedKind).length
          val error = if (expectedArity != actualArity) {
            KindError.MismatchedArityOfEffect(sym, expectedArity, actualArity, loc)
          } else {
            mkUnexpectedKindError(expectedKind, kind, loc)
          }
          sctx.errors.add(error)
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.Struct(sym, loc) =>
      val kind = declKinds.structKinds(sym)
      unify(kind, expectedKind) match {
        case Some(k) => Type.Cst(TypeConstructor.Struct(sym, k), loc)
        case None =>
          val expectedArity = Kind.kindArgs(kind).length
          val actualArity = Kind.kindArgs(expectedKind).length
          val error = if (expectedArity != actualArity) {
            KindError.MismatchedArityOfStruct(sym, expectedArity, actualArity, loc)
          } else {
            mkUnexpectedKindError(expectedKind, kind, loc)
          }
          sctx.errors.add(error)
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.RestrictableEnum(sym, loc) =>
      val kind = declKinds.restrictableEnumKinds(sym)
      unify(kind, expectedKind) match {
        case Some(k) => Type.Cst(TypeConstructor.RestrictableEnum(sym, k), loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, kind, loc))
          Type.freshError(Kind.Error, loc)
      }

    case UnkindedType.CaseSet(cases, loc) =>
      // Infer the kind from the cases.
      val actualKind: Kind = cases.foldLeft(Kind.WildCaseSet: Kind) {
        case (kindAcc, sym) =>
          val symKind = Kind.CaseSet(sym.enumSym)
          unify(kindAcc, symKind) match {
            // Case 1: The kinds unify. Update the kind.
            case Some(k) => k
            // Case 2: The kinds do not unify. Error.
            case None =>
              sctx.errors.add(KindError.MismatchedKinds(kindAcc, symKind, loc))
              Kind.Error
          }
      }

      // Check against the expected kind.
      unify(actualKind, expectedKind) match {
        // Case 1:  We have an explicit case kind.
        case Some(Kind.CaseSet(sym)) => Type.Cst(TypeConstructor.CaseSet(cases.to(SortedSet), sym), loc)
        // Case 2: We have a generic case kind. Error.
        case Some(Kind.WildCaseSet) =>
          sctx.errors.add(KindError.UninferrableKind(loc))
          Type.freshError(Kind.Error, loc)
        // Case 3: Unexpected kind. Error.
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, actualKind, loc))
          Type.freshError(Kind.Error, loc)

        case Some(k) if Kind.hasError(k) =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, actualKind, loc))
          Type.freshError(Kind.Error, loc)

        case Some(_) => throw InternalCompilerException("unexpected non-case set kind", loc)
      }


    case UnkindedType.CaseComplement(t0, loc) =>
      val t = visitType(t0, Kind.WildCaseSet, kenv, root)
      unify(t.kind, expectedKind) match {
        case Some(Kind.CaseSet(enumSym)) => Type.mkCaseComplement(t, enumSym, loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, t.kind, loc))
          Type.freshError(Kind.Error, loc)
        case Some(_) => throw InternalCompilerException("unexpected failed kind unification", loc)
      }

    case UnkindedType.CaseUnion(t10, t20, loc) =>
      // Get the component types.
      val t1 = visitType(t10, Kind.WildCaseSet, kenv, root)
      val t2 = visitType(t20, Kind.WildCaseSet, kenv, root)

      val actualKind: Kind = unify(t1.kind, t2.kind) match {
        // Case 1: The kinds unify.
        case Some(k) => k
        // Case 2: The kinds do not unify. Error.
        case None =>
          sctx.errors.add(KindError.MismatchedKinds(t1.kind, t2.kind, loc))
          Kind.Error
      }

      unify(actualKind, expectedKind) match {
        case Some(Kind.CaseSet(enumSym)) => Type.mkCaseUnion(t1, t2, enumSym, loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, actualKind, loc))
          Type.freshError(Kind.Error, loc)
        case Some(_) => throw InternalCompilerException("unexpected failed kind unification", loc)
      }


    case UnkindedType.CaseIntersection(t10, t20, loc) =>
      // Get the component types.
      val t1 = visitType(t10, Kind.WildCaseSet, kenv, root)
      val t2 = visitType(t20, Kind.WildCaseSet, kenv, root)

      val actualKind: Kind = unify(t1.kind, t2.kind) match {
        // Case 1: The kinds unify.
        case Some(k) => k
        // Case 2: The kinds do not unify. Error.
        case None =>
          sctx.errors.add(KindError.MismatchedKinds(t1.kind, t2.kind, loc))
          Kind.Error
      }

      unify(actualKind, expectedKind) match {
        case Some(Kind.CaseSet(enumSym)) => Type.mkCaseIntersection(t1, t2, enumSym, loc)
        case None =>
          sctx.errors.add(mkUnexpectedKindError(expectedKind, actualKind, loc))
          Type.freshError(Kind.Error, loc)
        case Some(_) => throw InternalCompilerException("unexpected failed kind unification", loc)
      }


    case UnkindedType.Error(loc) => Type.freshError(expectedKind, loc)

    case _: UnkindedType.UnappliedAlias => throw InternalCompilerException("unexpected unapplied alias", tpe0.loc)
    case _: UnkindedType.UnappliedAssocType => throw InternalCompilerException("unexpected unapplied associated type", tpe0.loc)
    case _: UnkindedType.UnappliedNative => throw InternalCompilerException("unexpected unapplied native type", tpe0.loc)


  }

  /**
    * Returns the kind expected of the last argument of the type application `app` whose base type is `base`.
    *
    * For example, in `E + IO`, i.e. `Apply(Apply(Union, E), IO)`, the argument `IO` is expected
    * to have kind `Eff` because `Union` has kind `Eff -> Eff -> Eff`.
    *
    * Returns [[Kind.Wild]] if the kind of `base` is not statically known (e.g. it is a type variable)
    * or if `app` applies more arguments than the kind of `base` accepts.
    */
  private def getExpectedArgKind(base: UnkindedType, app: UnkindedType)(implicit declKinds: DeclKinds): Kind = {
    val baseKind = base match {
      case UnkindedType.Cst(cst, _) => Some(cst.kind)
      case UnkindedType.Enum(sym, _) => Some(declKinds.enumKinds(sym))
      case UnkindedType.Effect(sym, _) => Some(declKinds.effectKinds(sym))
      case UnkindedType.Struct(sym, _) => Some(declKinds.structKinds(sym))
      case UnkindedType.RestrictableEnum(sym, _) => Some(declKinds.restrictableEnumKinds(sym))
      case UnkindedType.EffectValue(sym, _) => Some(Kind.Index(sym) ->: Kind.Star)
      case UnkindedType.Arrow(_, arity, _) => Some(Kind.mkArrow(arity))
      case _ => None
    }
    baseKind match {
      case Some(k) =>
        // The argument of `app` is its last type argument, i.e. it is at index `numArgs - 1`.
        Kind.kindArgs(k).lift(app.typeArguments.length - 1).getOrElse(Kind.Wild)
      case None => Kind.Wild
    }
  }

  /**
    * Performs kinding on the index `tpe0` of the effect family `fam`.
    *
    * An index is written with the operators of effects. Here they are turned into index terms.
    */
  private def visitIndexTerm(tpe0: UnkindedType, fam: Symbol.EffSym, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Type = {
    val kind = Kind.Index(fam)

    def visit(t: UnkindedType): Type = visitType(t, kind, kenv, root)

    def complement(t: Type, loc: SourceLocation): Type =
      Type.Apply(Type.Cst(TypeConstructor.IndexComplement(fam), loc), t, loc)

    def intersection(t1: Type, t2: Type, loc: SourceLocation): Type =
      Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexIntersection(fam), loc), t1, loc), t2, loc)

    tpe0 match {
      case UnkindedType.EffectCase(sym, loc) =>
        if (sym.eff == fam) {
          Type.Cst(TypeConstructor.IndexCase(sym), loc)
        } else {
          sctx.errors.add(KindError.UnexpectedKind(expectedKind = kind, actualKind = Kind.Index(sym.eff), loc))
          Type.freshError(Kind.Error, loc)
        }

      case UnkindedType.Cst(TypeConstructor.Pure, loc) =>
        Type.mkIndexEmpty(fam, loc)

      // A declared index is kept as written: it is not simplified.
      case UnkindedType.Apply(UnkindedType.Cst(TypeConstructor.Complement, _), t, loc) =>
        complement(visit(t), loc)

      case UnkindedType.Apply(UnkindedType.Apply(UnkindedType.Cst(TypeConstructor.Union, _), t1, _), t2, loc) =>
        Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexUnion(fam), loc), visit(t1), loc), visit(t2), loc)

      case UnkindedType.Apply(UnkindedType.Apply(UnkindedType.Cst(TypeConstructor.Intersection, _), t1, _), t2, loc) =>
        intersection(visit(t1), visit(t2), loc)

      case UnkindedType.Apply(UnkindedType.Apply(UnkindedType.Cst(TypeConstructor.Difference, _), t1, _), t2, loc) =>
        intersection(visit(t1), complement(visit(t2), loc), loc)

      case _ =>
        // Anything else is not an index, e.g. an effect or a type. Its own kind is the kind it has without an expectation.
        val actualKind = visitType(tpe0, Kind.Wild, kenv, root).kind
        sctx.errors.add(KindError.UnexpectedKind(expectedKind = kind, actualKind = actualKind, tpe0.loc))
        Type.freshError(Kind.Error, tpe0.loc)
    }
  }

  /**
    * Creates the appropriate kind error for an unexpected kind.
    * Returns specialized errors for Type/Eff mismatches.
    */
  private def mkUnexpectedKindError(expectedKind: Kind, actualKind: Kind, loc: SourceLocation): KindError = {
    (expectedKind, actualKind) match {
      case (Kind.Star, Kind.Eff) => KindError.UnexpectedEffect(loc)
      case (Kind.Eff, Kind.Star) => KindError.UnexpectedType(loc)
      case _ => KindError.UnexpectedKind(expectedKind, actualKind, loc)
    }
  }

  /**
    * Performs kinding on the given effect, returning None if it is absent.
    */
  private def visitEff(tpe: UnkindedType, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): Type = {
    visitType(tpe, Kind.Eff, kenv, root)
  }

  /**
    * Performs kinding on the given trait constraint under the given kind environment.
    */
  private def visitTraitConstraint(tconstr: ResolvedAst.TraitConstraint, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): TraitConstraint = tconstr match {
    case ResolvedAst.TraitConstraint(head, tpe0, loc) =>
      val traitKind = declKinds.traitKinds(head.sym)
      val t = visitType(tpe0, traitKind, kenv, root)
      TraitConstraint(head, t, loc)
  }

  /**
    * Performs kinding on the given (well-formed) equality constraint under the given kind environment.
    *
    * The caller is responsible for filtering out ill-shaped constraints before invoking this helper.
    */
  private def visitEqualityConstraint(symUse: AssocTypeSymUse, arg: UnkindedType, tpe2: UnkindedType, loc: SourceLocation, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): EqualityConstraint = {
    val t1 = visitType(arg, Kind.Wild, kenv, root)
    val t2 = visitType(tpe2, Kind.Wild, kenv, root)
    EqualityConstraint(symUse, t1, t2, loc)
  }

  /**
    * Performs kinding on the given type parameter under the given kind environment.
    */
  private def visitTypeParam(tparam: ResolvedAst.TypeParam, kenv: KindEnv)(implicit sctx: SharedContext): KindedAst.TypeParam = {
    val (name, sym0, loc) = tparam match {
      case ResolvedAst.TypeParam.Kinded(kName, kSym, _, kLoc) => (kName, kSym, kLoc)
      case ResolvedAst.TypeParam.Unkinded(uName, uSym, uLoc) => (uName, uSym, uLoc)
      case ResolvedAst.TypeParam.Implicit(iName, iSym, iLoc) => (iName, iSym, iLoc)
    }
    val sym = visitTypeVarSym(sym0, Kind.Wild, kenv, loc)
    KindedAst.TypeParam(name, sym, loc)
  }

  /**
    * Performs kinding on the given index parameter of the given enum sym under the given kind environment.
    */
  private def visitIndex(index: ResolvedAst.TypeParam, `enum`: Symbol.RestrictableEnumSym, kenv: KindEnv)(implicit sctx: SharedContext): KindedAst.TypeParam = {
    val (name, sym0, loc) = index match {
      case ResolvedAst.TypeParam.Kinded(kName, kSym, _, kLoc) => (kName, kSym, kLoc)
      case ResolvedAst.TypeParam.Unkinded(uName, uSym, uLoc) => (uName, uSym, uLoc)
      case ResolvedAst.TypeParam.Implicit(iName, iSym, iLoc) => (iName, iSym, iLoc)
    }

    val sym = visitTypeVarSym(sym0, Kind.CaseSet(`enum`), kenv, loc)
    KindedAst.TypeParam(name, sym, loc)
  }

  /**
    * Performs kinding on the given formal param under the given kind environment.
    */
  private def visitFormalParam(fparam0: ResolvedAst.FormalParam, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.FormalParam = fparam0 match {
    case ResolvedAst.FormalParam(sym, tpe0, loc) =>
      val (t, src) = tpe0 match {
        case None => (sym.tvar, TypeSource.Inferred)
        case Some(tpe) => (visitType(tpe, Kind.Star, kenv, root), TypeSource.Ascribed)
      }
      KindedAst.FormalParam(sym, t, src, loc)
  }

  /**
    * Performs kinding on the given predicate param under the given kind environment.
    */
  private def visitPredicateParam(pparam0: ResolvedAst.PredicateParam, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.PredicateParam = pparam0 match {
    case ResolvedAst.PredicateParam.PredicateParamUntyped(pred, loc) =>
      val t = Type.freshVar(Kind.Predicate, loc)
      KindedAst.PredicateParam(pred, t, loc)

    case ResolvedAst.PredicateParam.PredicateParamWithType(pred, den, tpes, loc) =>
      val ts = tpes.map(visitType(_, Kind.Star, kenv, root))
      val t = den match {
        case Denotation.Relational => Type.mkRelation(ts, pred.loc.asSynthetic)
        case Denotation.Latticenal => Type.mkLattice(ts, pred.loc.asSynthetic)
      }
      KindedAst.PredicateParam(pred, t, loc)
  }

  /**
    * Performs kinding on the given JVM method.
    */
  private def visitJvmMethod(method: ResolvedAst.JvmMethod, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.JvmMethod = method match {
    case ResolvedAst.JvmMethod(ann0, _, fparams0, exp0, tpe0, eff0, loc) =>
      val fparams = fparams0.map(visitFormalParam(_, kenv, root))
      val exp = visitExp(exp0, kenv, root)
      val eff = eff0.map(visitEff(_, kenv, root)).getOrElse(Type.Pure)
      val tpe = visitType(tpe0, Kind.Wild, kenv, root)
      KindedAst.JvmMethod(ann0, method.ident, fparams, exp, tpe, eff, loc)
  }

  /**
    * Performs kinding on the given JVM constructor.
    */
  private def visitJvmConstructor(constructor: ResolvedAst.JvmConstructor, kenv: KindEnv, root: ResolvedAst.Root)(implicit scope: RegionScope, renv: RootEnv, declKinds: DeclKinds, sctx: SharedContext, flix: Flix): KindedAst.JvmConstructor = constructor match {
    case ResolvedAst.JvmConstructor(exp0, tpe0, eff0, loc) =>
      val exp = visitExp(exp0, kenv, root)
      val eff = eff0.map(visitEff(_, kenv, root)).getOrElse(Type.Pure)
      val tpe = visitType(tpe0, Kind.Wild, kenv, root)
      KindedAst.JvmConstructor(exp, tpe, eff, loc)
  }

  /**
    * Infers a kind environment from the given spec.
    * A KindEnvironment is provided in case some subset of of kinds have been declared (and therefore should not be inferred),
    * as in the case of a trait type parameter used in a sig or law.
    */
  private def inferSpec(spec0: ResolvedAst.Spec, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext): KindEnv = spec0 match {
    case ResolvedAst.Spec(_, _, _, _, fparams, tpe, eff0, tconstrs, econstrs) =>
      val fparamKenv = KindEnv.merge(fparams.toList.map(inferFormalParam(_, kenv, root)))
      val tpeKenv = inferType(tpe, Kind.Star, kenv, root)
      val effKenv = eff0.map(inferType(_, Kind.Eff, kenv, root)).getOrElse(KindEnv.empty)
      val tconstrsKenv = KindEnv.merge(tconstrs.map(inferTraitConstraint(_, kenv, root)))
      val econstrsKenv = KindEnv.merge(econstrs.map(inferEqualityConstraint(_, kenv, root)))
      KindEnv.merge(fparamKenv, tpeKenv, effKenv, tconstrsKenv, econstrsKenv)
  }

  /**
    * Infers a kind environment from the given formal param.
    */
  private def inferFormalParam(fparam0: ResolvedAst.FormalParam, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext): KindEnv = fparam0 match {
    case ResolvedAst.FormalParam(_, tpe0, _) => tpe0 match {
      case None => KindEnv.empty
      case Some(tpe) => inferType(tpe, Kind.Star, kenv, root)
    }
  }

  /**
    * Infers a kind environment from the given type constraint.
    */
  private def inferTraitConstraint(tconstr: ResolvedAst.TraitConstraint, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext): KindEnv = tconstr match {
    case ResolvedAst.TraitConstraint(head, tpe, _) =>
      val kind = declKinds.traitKinds(head.sym)
      inferType(tpe, kind, kenv: KindEnv, root)
  }

  /**
    * Infers a kind environment from the given equality constraint.
    */
  private def inferEqualityConstraint(econstr: ResolvedAst.EqualityConstraint, kenv: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext): KindEnv = econstr match {
    case ResolvedAst.EqualityConstraint(tpe1, tpe2, _) =>
      tpe1 match {
        case UnkindedType.AssocType(AssocTypeSymUse(sym, _), arg, _) =>
          val trt = root.traits(sym.trt)
          val kind1 = declKinds.traitKinds(trt.sym)
          val kind2 = trt.assocs.find(_.sym == sym).get.kind
          val kenv1 = inferType(arg, kind1, kenv, root)
          val kenv2 = inferType(tpe2, kind2, kenv, root)
          kenv1 ++ kenv2
        case _ =>
          // Ill-shaped or error constraint; still infer kinds from the parts we can resolve.
          inferType(tpe2, Kind.Wild, kenv, root)
      }
  }

  /**
    * Infers a kind environment from the index `tpe`: every type variable in it has the index kind `kind`.
    */
  private def inferIndex(tpe: UnkindedType, kind: Kind)(implicit sctx: SharedContext): KindEnv = tpe.baseType match {
    case tvar: UnkindedType.Var => KindEnv.singleton(tvar.sym -> kind)
    case _ => tpe.typeArguments.foldLeft(KindEnv.empty) {
      case (acc, targ) => acc ++ inferIndex(targ, kind)
    }
  }

  /**
    * Infers a kind environment from the given type, with an expectation from context.
    * The inference is roughly analogous to the inference of types for expressions.
    * The primary differences are:
    *   - There are no kind variables; kinds that cannot be determined are instead marked with [[Kind.Wild]].
    *   - Subkinding may allow a variable to be ascribed with two different kinds; the most specific is used in the returned environment.
    */
  private def inferType(tpe: UnkindedType, expectedKind: Kind, kenv0: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext): KindEnv = tpe.baseType match {
    // An index of an effect family: every type variable in it is an index variable of that family.
    case _ if expectedKind.isInstanceOf[Kind.Index] => inferIndex(tpe, expectedKind)

    case UnkindedType.EffectValue(sym, _) =>
      tpe.typeArguments.foldLeft(KindEnv.empty) {
        case (acc, targ) => acc ++ inferType(targ, Kind.Index(sym), kenv0, root)
      }

    case UnkindedType.EffectCase(_, _) => KindEnv.empty

    // Case 1: the type constructor is a variable: all args are * and the constructor is * -> * -> * ... -> expectedType
    case tvar: UnkindedType.Var =>
      val tyconKind = kenv0.map.get(tvar.sym) match {
        // Case 1.1: the type is not in the kenv: guess that it is Star -> Star -> ... -> ???.
        case None =>
          tpe.typeArguments.foldLeft(expectedKind) {
            case (acc, _) => Kind.Star ->: acc
          }
        // Case 1.2: the type is in the kenv: use it.
        case Some(k) => k
      }
      val args = Kind.kindArgs(tyconKind)
      // We zipTruncate because partial application is allowed here
      ListOps.zipTruncate(tpe.typeArguments, args).foldLeft(KindEnv.singleton(tvar.sym -> tyconKind)) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.Cst(cst, _) =>
      val args = Kind.kindArgs(cst.kind)
      // We zipTruncate because partial application is allowed here
      ListOps.zipTruncate(tpe.typeArguments, args).foldLeft(KindEnv.empty) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.Ascribe(t, k, _) => inferType(t, k, kenv0, root)

    case UnkindedType.Alias(cst, args, _, _) =>
      val alias = taenv.aliases(cst.sym)
      val tparamKinds = alias.tparams.map(_.sym.kind)
      // We do not truncate because partial application is not allowed for here
      ListOps.zip(args, tparamKinds).foldLeft(KindEnv.empty) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.AssocType(cst, arg, _) =>
      val trt = root.traits(cst.sym.trt)
      val kind = declKinds.traitKinds(trt.sym)
      inferType(arg, kind, kenv0, root)

    case UnkindedType.Arrow(eff, _, _) =>
      val effKenv = eff.map(inferType(_, Kind.Eff, kenv0, root)).getOrElse(KindEnv.empty)
      val argKenv = tpe.typeArguments.foldLeft(KindEnv.empty) {
        case (acc, targ) => acc ++ inferType(targ, Kind.Star, kenv0, root)
      }
      KindEnv.merge(effKenv, argKenv)

    case UnkindedType.Enum(sym, _) =>
      val tyconKind = declKinds.enumKinds(sym)
      val args = Kind.kindArgs(tyconKind)
      // We zipTruncate because partial application is allowed here
      ListOps.zipTruncate(tpe.typeArguments, args).foldLeft(KindEnv.empty) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.Effect(sym, _) =>
      val tyconKind = declKinds.effectKinds(sym)
      val args = Kind.kindArgs(tyconKind)
      // We zipTruncate because the number of arguments may not match (the mismatch is reported in visitType).
      ListOps.zipTruncate(tpe.typeArguments, args).foldLeft(KindEnv.empty) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.Struct(sym, _) =>
      val tyconKind = declKinds.structKinds(sym)
      val args = Kind.kindArgs(tyconKind)
      // We zipTruncate because partial application is allowed here
      ListOps.zipTruncate(tpe.typeArguments, args).foldLeft(KindEnv.empty) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.RestrictableEnum(sym, _) =>
      val tyconKind = declKinds.restrictableEnumKinds(sym)
      val args = Kind.kindArgs(tyconKind)
      // We zipTruncate because partial application is allowed here
      ListOps.zipTruncate(tpe.typeArguments, args).foldLeft(KindEnv.empty) {
        case (acc, (targ, kind)) => acc ++ inferType(targ, kind, kenv0, root)
      }

    case UnkindedType.CaseSet(_, _) => KindEnv.empty

    case UnkindedType.CaseComplement(t, _) =>
      // Expected kind for t is GenericCaseSet, but if we have a more specific kind we use that.
      val expected = unify(expectedKind, WildCaseSet) match {
        case Some(k) => k
        // This case will be an error in visitType
        case None => WildCaseSet
      }
      inferType(t, expected, kenv0, root)

    case UnkindedType.CaseUnion(t1, t2, _) =>
      // Expected kind for t1 and t2 is GenericCaseSet, but if we have a more specific kind we use that.
      val expected = unify(expectedKind, WildCaseSet) match {
        case Some(k) => k
        // This case will be an error in visitType
        case None => WildCaseSet
      }

      val kenv1 = inferType(t1, expected, kenv0, root)
      val kenv2 = inferType(t2, expected, kenv0, root)
      kenv1 ++ kenv2

    case UnkindedType.CaseIntersection(t1, t2, _) =>
      // Expected kind for t1 and t2 is GenericCaseSet, but if we have a more specific kind we use that.
      val expected = unify(expectedKind, WildCaseSet) match {
        case Some(k) => k
        // This case will be an error in visitType
        case None => WildCaseSet
      }
      val kenv1 = inferType(t1, expected, kenv0, root)
      val kenv2 = inferType(t2, expected, kenv0, root)
      kenv1 ++ kenv2

    case UnkindedType.Error(_) => KindEnv.empty

    case _: UnkindedType.Apply => throw InternalCompilerException("unexpected type application", tpe.loc)
    case _: UnkindedType.UnappliedAlias => throw InternalCompilerException("unexpected unapplied alias", tpe.loc)
    case _: UnkindedType.UnappliedAssocType => throw InternalCompilerException("unexpected unapplied associated type", tpe.loc)
    case _: UnkindedType.UnappliedNative => throw InternalCompilerException("unexpected unapplied native type", tpe.loc)
  }

  /**
    * Gets a kind environment from the type params, defaulting to Star kind if they are unkinded.
    */
  private def getKindEnvFromTypeParams(tparams0: List[ResolvedAst.TypeParam]): KindEnv = {
    val kenvs = tparams0.map(getKindEnvFromTypeParam)
    KindEnv.disjointMerge(kenvs)
  }

  /**
    * Gets a kind environment from the type param, defaulting to Star kind if it is unkinded.
    */
  private def getKindEnvFromTypeParam(tparam0: ResolvedAst.TypeParam): KindEnv = tparam0 match {
    case ResolvedAst.TypeParam.Kinded(_, sym, kind, _) => KindEnv.singleton(sym -> kind)
    case ResolvedAst.TypeParam.Unkinded(_, sym, _) => KindEnv.singleton(sym -> Kind.Star)
    case ResolvedAst.TypeParam.Implicit(_, _, _) => KindEnv.empty
  }

  /**
    * Gets a kind environment from the parameters of the effect family `fam`: each parameter is an index of `fam`.
    */
  private def getKindEnvFromFamilyParams(tparams0: List[ResolvedAst.TypeParam], fam: Symbol.EffSym): KindEnv = {
    val kenvs = tparams0.map {
      case ResolvedAst.TypeParam.Kinded(_, sym, _, _) => KindEnv.singleton(sym -> Kind.Index(fam))
      case ResolvedAst.TypeParam.Unkinded(_, sym, _) => KindEnv.singleton(sym -> Kind.Index(fam))
      case ResolvedAst.TypeParam.Implicit(_, _, _) => KindEnv.empty
    }
    KindEnv.disjointMerge(kenvs)
  }

  /**
    * Gets a kind environment from the type param, defaulting the to kind of the given enum's tags if it is unkinded.
    */
  private def getKindEnvFromIndex(index0: ResolvedAst.TypeParam, sym: Symbol.RestrictableEnumSym): KindEnv = index0 match {
    case ResolvedAst.TypeParam.Kinded(_, kSym, kind, _) => KindEnv.singleton(kSym -> kind)
    case ResolvedAst.TypeParam.Unkinded(_, uSym, _) => KindEnv.singleton(uSym -> Kind.CaseSet(sym))
    case ResolvedAst.TypeParam.Implicit(_, _, _) => KindEnv.empty
  }

  /**
    * Gets a kind environment from the type param, defaulting to `Kind.Eff` if it is unspecified
    */
  private def getKindEnvFromRegion(tparam0: ResolvedAst.TypeParam): KindEnv = tparam0 match {
    case ResolvedAst.TypeParam.Kinded(_, sym, kind, _) => KindEnv.singleton(sym -> kind)
    case ResolvedAst.TypeParam.Unkinded(_, sym, _) => KindEnv.singleton(sym -> Kind.Eff)
    case ResolvedAst.TypeParam.Implicit(_, sym, _) => KindEnv.singleton(sym -> Kind.Eff)
  }

  /**
    * Gets a kind environment from the spec.
    */
  private def getKindEnvFromSpec(spec0: ResolvedAst.Spec, kenv0: KindEnv, root: ResolvedAst.Root)(implicit taenv: TypeAliasEnv, declKinds: DeclKinds, sctx: SharedContext): KindEnv = spec0 match {
    case ResolvedAst.Spec(_, _, _, tparams0, _, _, _, _, _) =>
      // first get the kenv from the declared tparams
      val kenv1 = getKindEnvFromTypeParams(tparams0)

      // merge it from the kenv from the context
      val kenv2 = kenv0 ++ kenv1

      // Finally do inference on the spec under the new kenv
      inferSpec(spec0, kenv2, root)
  }

  /**
    * Gets the kenv of the struct.
    */
  private def getStructParamKenv(struct0: ResolvedAst.Declaration.Struct): KindEnv = struct0 match {
    case ResolvedAst.Declaration.Struct(_, _, _, _, tparams0, _, _) =>
      if (!struct0.mod.isMutable) {
        getKindEnvFromTypeParams(tparams0)
      } else {
        // tparams default to zero except for the region param
        tparams0 match {
          case tparams@(_ :: _) =>
            val kenv1 = getKindEnvFromTypeParams(tparams.init)
            val kenv2 = getKindEnvFromRegion(tparams.last)
            KindEnv.disjointAppend(kenv1, kenv2)
          case Nil => KindEnv.empty
        }
      }
  }

  /**
    * Return true if the struct has no modifiable fields.
    */
  private def isStructMutable(struct0: ResolvedAst.Declaration.Struct): Boolean = struct0 match {
    case ResolvedAst.Declaration.Struct(_, _, _, _, _, fields0, _) => fields0.exists(_.mod.isMutable)
  }

  /**
    * Creates the type application `t1[t2]`, while simplifying trivial boolean formulas.
    */
  private def mkApply(t1: Type, t2: Type, loc: SourceLocation): Type = t1 match {
    case Type.Apply(Type.Cst(TypeConstructor.Union, _), arg, _) => Type.mkUnion(arg, t2, loc)
    case Type.Apply(Type.Cst(TypeConstructor.Intersection, _), arg, _) => Type.mkIntersection(arg, t2, loc)
    case Type.Apply(Type.Cst(TypeConstructor.Difference, _), arg, _) => Type.mkDifference(arg, t2, loc)
    case Type.Apply(Type.Cst(TypeConstructor.SymmetricDiff, _), arg, _) => Type.mkSymmetricDiff(arg, t2, loc)
    case Type.Cst(TypeConstructor.Complement, _) => Type.mkComplement(t2, loc)

    case t => Type.Apply(t, t2, loc)
  }

  /**
    * A mapping from type variables to kinds.
    */
  private object KindEnv {
    /**
      * The empty kind environment.
      */
    val empty: KindEnv = KindEnv(Map.empty)

    /**
      * Returns a kind environment consisting of a single mapping.
      */
    def singleton(pair: (Symbol.UnkindedTypeVarSym, Kind)): KindEnv = KindEnv(Map(pair))

    /**
      * Merges all the given kind environments.
      */
    def merge(kenvs: List[KindEnv])(implicit sctx: SharedContext): KindEnv = {
      kenvs.foldLeft(KindEnv.empty)(_ ++ _)
    }

    /**
      * Merges the given kind environments.
      */
    def merge(kenv1: KindEnv, kenvs: KindEnv*)(implicit sctx: SharedContext): KindEnv = {
      kenvs.foldLeft(kenv1)(_ ++ _)
    }

    /**
      * Merges the given kind environments.
      *
      * The environments must be disjoint.
      */
    def disjointAppend(kenv1: KindEnv, kenv2: KindEnv): KindEnv = {
      if (kenv1.map.isEmpty) {
        kenv2
      } else if (kenv2.map.isEmpty) {
        kenv1
      } else {
        KindEnv(kenv1.map ++ kenv2.map)
      }
    }

    /**
      * Merges all the given kind environments.
      *
      * The environments must be disjoint.
      */
    def disjointMerge(kenvs: List[KindEnv]): KindEnv = {
      kenvs.fold(KindEnv.empty)(disjointAppend)
    }
  }

  private case class KindEnv(map: Map[Symbol.UnkindedTypeVarSym, Kind]) {
    /**
      * Adds the given mapping to the kind environment.
      */
    def +(tvar: Symbol.UnkindedTypeVarSym, kind: Kind)(implicit sctx: SharedContext): KindEnv = {
      map.get(tvar) match {
        case Some(kind0) => unify(kind0, kind) match {
          // The kind is unchanged: reuse this environment rather than rebuilding the map.
          case Some(minKind) if minKind == kind0 => this
          case Some(minKind) => KindEnv(map + (tvar -> minKind))
          case None =>
            val e = KindError.MismatchedKinds(kind0, kind, tvar.loc)
            sctx.errors.add(e)
            // We keep the existing kind0 mapping, so the environment is unchanged.
            this
        }
        case None => KindEnv(map + (tvar -> kind))
      }
    }

    /**
      * Merges the given kind environment into this kind environment.
      */
    def ++(that: KindEnv)(implicit sctx: SharedContext): KindEnv = {
      if (this.map.isEmpty) {
        that
      } else if (that.map.isEmpty) {
        this
      } else {
        // Performance: `foreachEntry` avoids a tuple allocation per binding.
        var acc = this
        that.map.foreachEntry {
          (tvar, kind) => acc = acc.+(tvar, kind)
        }
        acc
      }
    }
  }

  /**
    * Companion object for [[SharedContext]]
    */
  private object SharedContext {

    /**
      * Returns a fresh shared context.
      */
    def mk(): SharedContext = new SharedContext(new ConcurrentLinkedQueue())
  }

  /**
    * A global shared context. Must be thread-safe.
    *
    * @param errors the [[KindError]]s in the AST, if any.
    */
  private case class SharedContext(errors: ConcurrentLinkedQueue[KindError])


  /**
    * Companion object for [[DeclKinds]].
    */
  private object DeclKinds {
    /**
      * Precomputes the kind of every declaration (enum, struct, effect, restrictable enum, and trait) in the given root.
      *
      * The kind of a declaration is a pure function of its type parameters, so we compute it once here instead of
      * recomputing it at every occurrence of the type in [[visitType]] and [[inferType]].
      */
    def mk(root: ResolvedAst.Root)(implicit flix: Flix): DeclKinds = DeclKinds(
      ParOps.parMapValues(root.enums)(getEnumKind),
      ParOps.parMapValues(root.structs)(getStructKind),
      ParOps.parMapValues(root.effects)(getEffectKind),
      ParOps.parMapValues(root.restrictableEnums)(getRestrictableEnumKind),
      ParOps.parMapValues(root.traits)(getTraitKind)
    )

    /**
      * Gets the kind of the enum.
      */
    private def getEnumKind(enum0: ResolvedAst.Declaration.Enum): Kind = enum0 match {
      case ResolvedAst.Declaration.Enum(_, _, _, _, tparams, _, _, _) =>
        val kenv = getKindEnvFromTypeParams(tparams)
        tparams.foldRight(Kind.Star: Kind) {
          case (tparam, acc) => kenv.map(tparam.sym) ->: acc
        }
    }

    /**
      * Gets the kind of the effect.
      */
    private def getEffectKind(eff0: ResolvedAst.Declaration.Effect): Kind = eff0 match {
      case ResolvedAst.Declaration.Effect(_, _, _, sym, tparams, cases, _, _) =>
        if (cases.nonEmpty) {
          // An effect family takes one index.
          Kind.Index(sym) ->: Kind.Eff
        } else {
          val kenv = getKindEnvFromTypeParams(tparams)
          Kind.mkArrowTo(tparams.map(tparam => kenv.map(tparam.sym)), Kind.Eff)
        }
    }

    /**
      * Gets the kind of the struct.
      */
    private def getStructKind(struct0: ResolvedAst.Declaration.Struct): Kind = struct0 match {
      case ResolvedAst.Declaration.Struct(_, _, _, _, tparams0, _, _) =>
        // tparams default to zero except for the region param
        val kenv = getStructParamKenv(struct0)
        tparams0.foldRight(Kind.Star: Kind) {
          case (tparam, acc) => kenv.map(tparam.sym) ->: acc
        }
    }

    /**
      * Gets the kind of the restrictable enum.
      */
    private def getRestrictableEnumKind(enum0: ResolvedAst.Declaration.RestrictableEnum): Kind = enum0 match {
      case ResolvedAst.Declaration.RestrictableEnum(_, _, _, sym, index, tparams, _, _, _) =>
        val kenvIndex = getKindEnvFromIndex(index, sym)
        val kenvTparams = getKindEnvFromTypeParams(tparams)

        val kenv = KindEnv.disjointAppend(kenvIndex, kenvTparams)

        (index :: tparams).foldRight(Kind.Star: Kind) {
          case (tparam, acc) => kenv.map(tparam.sym) ->: acc
        }
    }

    /**
      * Gets the kind of the trait.
      */
    private def getTraitKind(trt: ResolvedAst.Declaration.Trait): Kind = trt.tparam match {
      case ResolvedAst.TypeParam.Kinded(_, _, kind, _) => kind
      case _: ResolvedAst.TypeParam.Unkinded => Kind.Star
      case ResolvedAst.TypeParam.Implicit(_, _, loc) => throw InternalCompilerException("unexpected implicit type parameter for trait", loc)
    }
  }

  /**
    * The precomputed kind of every declaration in the program.
    *
    * @param enumKinds             the kind of each enum.
    * @param structKinds           the kind of each struct.
    * @param effectKinds           the kind of each effect.
    * @param restrictableEnumKinds the kind of each restrictable enum.
    * @param traitKinds            the kind of each trait.
    */
  private case class DeclKinds(
                                enumKinds: Map[Symbol.EnumSym, Kind],
                                structKinds: Map[Symbol.StructSym, Kind],
                                effectKinds: Map[Symbol.EffSym, Kind],
                                restrictableEnumKinds: Map[Symbol.RestrictableEnumSym, Kind],
                                traitKinds: Map[Symbol.TraitSym, Kind]
                              )


  /**
    * Contains kind information necessary for kinding types in the program.
    *
    * We use a trait here so that RootEnv can implement it as well.
    * (Avoids having extra implicit arguments.)
    */
  private trait TypeAliasEnv {
    def aliases: Map[Symbol.TypeAliasSym, KindedAst.TypeAlias]
  }

  /**
    * Contains kind information necessary for only for kinding types in the program.
    */
  private case class SimpleTypeAliasEnv(aliases: Map[Symbol.TypeAliasSym, KindedAst.TypeAlias]) extends TypeAliasEnv

  /**
    * Contains kind information necessary for kinding the entire program.
    */
  private case class RootEnv(
                              aliases: Map[Symbol.TypeAliasSym, KindedAst.TypeAlias],
                              defSpecs: Map[Symbol.DefnSym, (KindedAst.Spec, KindEnv)],
                              sigSpecs: Map[Symbol.SigSym, KindedAst.Spec]
                            ) extends TypeAliasEnv


}
