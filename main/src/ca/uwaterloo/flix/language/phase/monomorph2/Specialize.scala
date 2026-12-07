/*
 * Copyright 2026 Flix Authors
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.monomorph2

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.TypedAst.{Binder, Instance}
import ca.uwaterloo.flix.language.ast.shared.{Doc, RegionScope}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.phase.typer.ConstraintSolver2
import ca.uwaterloo.flix.language.phase.unification.Substitution
import ca.uwaterloo.flix.util.collection.{ListOps, MapOps, Nel}
import ca.uwaterloo.flix.util.{InternalCompilerException, ParOps}

/**
  * Solution-driven specialization uses [[ConstraintSolver]]'s solution to specialize every def/enum/
  * struct/restrictable-enum in a single parallel pass.
  *
  * `run` builds the [[SpecializationTables]].
  *
  * [[SpecializeAndLower.visitDef]] does the actual per-def specialize+lower walk, resolving each
  * call/tag/struct site via `lookupSym`/`lookupCaseSym`/`lookupRestrictableCaseSym`/
  * `lookupStructSym`/`resolveSigSym`.
  */
private[monomorph2] object Specialize {
  /**
    * Lookup tables mapping each parametric def/enum/struct/restrictable-enum's original sym,
    * at a given ground instantiation, to its fresh specialized sym.
    *
    * @param defTable              Fresh syms for parametric defs, keyed by their ground arrow types.
    * @param defArgTable           Fresh syms for root defs, keyed by their explicit ground type arguments.
    * @param enumTable             Fresh syms for parametric enums only.
    * @param structTable           Fresh syms for parametric structs only.
    * @param restrictableEnumTable Fresh syms for (parametric) restrictable enums. (Restrictable enums always carry the case-set index as an implicit tparam.)
    * @param instances             Every instance in `root`, keyed by trait and the type constructor it is defined for.
    */
  private[monomorph2] case class SpecializationTables(
    defTable: Map[(Symbol.DefnSym, Type), Symbol.DefnSym],
    defArgTable: Map[(Symbol.DefnSym, List[Type]), Symbol.DefnSym],
    enumTable: Map[(Symbol.EnumSym, List[Type]), Symbol.EnumSym],
    structTable: Map[(Symbol.StructSym, List[Type]), Symbol.StructSym],
    restrictableEnumTable: Map[(Symbol.RestrictableEnumSym, List[Type]), Symbol.EnumSym],
    instances: Map[(Symbol.TraitSym, TypeConstructor), Instance]
  )

  /**
    * Returns the sym to use for a call to `sym` at ground arrow type `groundArrowTpe` and,
    * when available, explicit ground type arguments `groundTypeArgs`.
    */
  private[monomorph2] def lookupSym(sym: Symbol.DefnSym, groundArrowTpe: Type, groundTypeArgs: List[Type] = Nil)
                       (implicit tables: SpecializationTables, root: TypedAst.Root): Symbol.DefnSym =
    tables.defArgTable.get((sym, groundTypeArgs)).orElse(tables.defTable.get((sym, groundArrowTpe))) match {
      case Some(specializedSym) => specializedSym

      case None =>
        if (root.defs(sym).spec.tparams.isEmpty) {
          sym
        } else {
          throw InternalCompilerException(s"No specialization for $sym at type $groundArrowTpe.", sym.loc)
        }
    }

  /**
    * Returns the case sym to use for a `Tag`/`Pattern.Tag` at ground enum type `groundEnumTpe`.
    */
  private[monomorph2] def lookupCaseSym(caseSym: Symbol.CaseSym, groundEnumTpe: Type)(implicit tables: SpecializationTables): Symbol.CaseSym = {
    val argTypes = groundEnumTpe.typeArguments
    tables.enumTable.get((caseSym.enumSym, argTypes)) match {
      case Some(freshEnumSym) => new Symbol.CaseSym(freshEnumSym, caseSym.name, caseSym.ordinal, caseSym.loc)

      case None  =>
        if (argTypes.isEmpty) {
          caseSym
        } else {
          throw InternalCompilerException(s"No enum specialization for ${caseSym.enumSym} at $argTypes. ", caseSym.loc)
        }
    }
  }

  /**
    * Returns the (regular) case sym for a restrictable tag/pattern at ground restrictable-enum
    * type `groundRestrictableEnumTpe`.
    */
  private[monomorph2] def lookupRestrictableCaseSym(caseSym: Symbol.RestrictableCaseSym, groundRestrictableEnumTpe: Type)(implicit tables: SpecializationTables): Symbol.CaseSym = {
    val argTypes = groundRestrictableEnumTpe.typeArguments
    tables.restrictableEnumTable.get((caseSym.enumSym, argTypes)) match {
      case Some(freshEnumSym) => new Symbol.CaseSym(freshEnumSym, caseSym.name, Symbol.CaseSym.NoOrdinal, caseSym.loc)

      case None =>
        throw InternalCompilerException(s"No restrictable enum specialization for ${caseSym.enumSym} at $argTypes. ", caseSym.loc)
    }
  }

  /**
    * Returns the struct sym for a `StructNew`/`StructGet`/`StructPut` at ground type
    * `groundStructTpe`.
    */
  private[monomorph2] def lookupStructSym(sym: Symbol.StructSym, groundStructTpe: Type)(implicit tables: SpecializationTables): Symbol.StructSym = {
    val argTypes = groundStructTpe.typeArguments
    tables.structTable.get((sym, argTypes)) match {
      case Some(freshStructSym) => freshStructSym

      case None =>
        if (argTypes.isEmpty) {
          sym
        } else {
          throw InternalCompilerException(s"No struct specialization for $sym at $argTypes.", groundStructTpe.loc)
        }
    }
  }

  private[monomorph2] object StrictSubstitution {
    /** The empty substitution. */
    val empty: StrictSubstitution = StrictSubstitution(Substitution.empty)

    /** Returns `s` as a [[StrictSubstitution]], with every type in its image simplified and grounded. */
    def mk(s: Substitution)(implicit root: TypedAst.Root, flix: Flix): StrictSubstitution = {
      val m = s.m.map {
        case (sym, tpe) => sym -> Canonicalization.simplify(tpe.map(Canonicalization.default), isGround = true)
      }
      StrictSubstitution(Substitution(m))
    }
  }

  private[monomorph2] case class StrictSubstitution(s: Substitution) {
    /** Applies this substitution to `tpe0`, defaulting any free type variable to its kind's default type. */
    def apply(tpe0: Type)(implicit root: TypedAst.Root, flix: Flix): Type = applySubst(MonomorphHelpers.rewriteRegionToIO(tpe0))

    /** N.B. `tpe0` must already have every `Region` rewritten to `IO`. */
    private def applySubst(tpe0: Type)(implicit root: TypedAst.Root, flix: Flix): Type = tpe0 match {
      case Type.Var(sym, _)                         => s.m.get(sym) match {
        case None    => Canonicalization.default(tpe0)
        case Some(t) => t
      }

      case Type.Cst(TypeConstructor.Region(_), loc) => throw InternalCompilerException("unexpected Region: should have been rewritten to IO already", loc)
      case Type.Cst(_, _)                           => tpe0
      case app@Type.Apply(_, _, _)                  => Canonicalization.normalizeApply(applySubst, app, isGround = true)
      case Type.Alias(_, _, t, _)                   => applySubst(t)

      case Type.AssocType(symUse, arg0, kind, loc)  =>
        val arg = applySubst(arg0)
        val assoc = Type.AssocType(symUse, arg, kind, loc)
        val reducedType = Canonicalization.reduceAssocType(assoc)
        Canonicalization.simplify(reducedType, isGround = true)

      case Type.JvmToType(_, loc)                   => throw InternalCompilerException("unexpected JVM type", loc)
      case Type.JvmToEff(_, loc)                    => throw InternalCompilerException("unexpected JVM eff", loc)
      case Type.UnresolvedJvmType(_, loc)           => throw InternalCompilerException("unexpected JVM type", loc)
    }
  }

  /** Simplifies the types embedded in `op`. */
  private def visitEffectOp(op: TypedAst.Op)(implicit root: TypedAst.Root, flix: Flix): TypedAst.Op =
    op match {
      case TypedAst.Op(sym, TypedAst.Spec(doc, ann, mod, tparams, fparams0, declaredScheme, retTpe, eff, tconstrs, econstrs), loc) =>
        val fparams = fparams0.map {
          case TypedAst.FormalParam(varSym, tpe, src, decreasing, fpLoc) =>
            TypedAst.FormalParam(varSym, MonomorphHelpers.groundType(tpe), src, decreasing, fpLoc)
        }
        // declaredScheme.base needs the same canonicalization as fparams/retTpe/eff because
        // enumTable/structTable lookups are keyed on canonicalized types.
        val canonScheme = declaredScheme.copy(base = MonomorphHelpers.groundType(declaredScheme.base))
        // The operation of an effect family has the family as its effect: the index is erased with the parameters.
        val opEff = if (sym.eff.isFamily) Type.Cst(TypeConstructor.Effect(sym.eff, Kind.Eff), eff.loc) else MonomorphHelpers.groundType(eff)
        val spec = TypedAst.Spec(doc, ann, mod, tparams, fparams, canonScheme, MonomorphHelpers.groundType(retTpe), opEff, tconstrs, econstrs)
        TypedAst.Op(sym, spec, loc)
    }

  /**
    * Returns the def that a call to signature `sym` resolves to at ground arrow type `groundArrowTpe`, i.e. the
    * instance implementation or the trait-level default, together with the sym to use for the call.
    */
  private[monomorph2] def resolveSigSym(sym: Symbol.SigSym, groundArrowTpe: Type)
                            (implicit tables: SpecializationTables, root: TypedAst.Root, flix: Flix): (TypedAst.Def, Symbol.DefnSym) = {
    val sig = root.sigs(sym)
    val trt = root.traits(sym.trt)
    val subst = ConstraintSolver2.fullyUnify(Type.eraseHeapEffects(sig.spec.declaredScheme.base), groundArrowTpe, RegionScope.Top, RigidityEnv.empty)(root.eqEnv, flix).get
    val traitType = subst.m(trt.tparam.sym)
    // traitType is ground (groundArrowTpe has no free vars), so it always has a type constructor.
    val tyCon = traitType.typeConstructor.get
    val instance = tables.instances((sym.trt, tyCon))
    val defns = instance.defs.filter(_.sym.text == sig.sym.name)
    val (resolvedDef, isParametric) = (sig.exp, defns) match {
      // An instance implementation exists. Use it.
      case (_, defn :: Nil) => (defn, defn.spec.tparams.nonEmpty || instance.tparams.nonEmpty)

      // No instance implementation, but a default implementation exists. Use it.
      case (Some(exp), Nil) => (TypedAst.Def(MonomorphHelpers.defaultSigImplSym(sig), sig.spec, exp, sig.sym.loc), true)

      // Multiple matching defs. Should have been caught previously.
      case (_, _ :: _ :: _) => throw InternalCompilerException(s"Expected at most one matching definition for '$sym', but found ${defns.size} signatures.", sym.loc)

      // No matching defs and no default. Should have been caught previously.
      case (None, Nil)      => throw InternalCompilerException(s"No default or matching definition found for '$sym'.", sym.loc)
    }
    val resolvedSym = resolvedDef.sym
    tables.defTable.get((resolvedSym, groundArrowTpe)) match {
      case Some(specializedSym) => (resolvedDef, specializedSym)
      case None if !isParametric => (resolvedDef, resolvedSym)
      case None => throw InternalCompilerException(s"No specialization for $resolvedSym at type $groundArrowTpe.", sym.loc)
    }
  }

  /** Specializes `fparams0` under `subst0`, returning the fresh params and the old-to-fresh var-sym renaming. */
  private[monomorph2] def specializeFormalParams(fparams0: Nel[TypedAst.FormalParam], subst0: StrictSubstitution)
                                     (implicit root: TypedAst.Root, flix: Flix): (Nel[TypedAst.FormalParam], Map[Symbol.VarSym, Symbol.VarSym]) = {
    val (params, pairs) = fparams0.map(specializeFormalParam(_, subst0)).unzip
    (params, pairs.toMap)
  }

  /** Specializes `fparam0` under `subst0`, returning the fresh param and its old-to-fresh var-sym binding. */
  private[monomorph2] def specializeFormalParam(fparam0: TypedAst.FormalParam, subst0: StrictSubstitution)
                                    (implicit root: TypedAst.Root, flix: Flix): (TypedAst.FormalParam, (Symbol.VarSym, Symbol.VarSym)) = {
    val TypedAst.FormalParam(bnd, tpe, src, decreasing, loc) = fparam0
    val freshSym = Symbol.freshVarSym(bnd.sym)
    (TypedAst.FormalParam(Binder(freshSym, subst0(bnd.tpe)), subst0(tpe), src, decreasing, loc), bnd.sym -> freshSym)
  }

  /**
    * Rewrites any specialized `Enum`/`Struct`/`RestrictableEnum` reference in `tpe` to its fresh sym.
    * `tpe` must already be substituted and lowered (i.e. only ever called via `visitType`/`visitTypeSubstituted`).
    */
  private[monomorph2] def rewriteEnumStructType(tpe: Type)(implicit tables: SpecializationTables): Type = tpe match {
    case Type.Cst(_, _)                    => tpe

    case Type.Apply(_, _, loc)             =>
      val args = tpe.typeArguments
      tpe.baseType match {
        case Type.Cst(TypeConstructor.Enum(sym, _), _) =>
          Type.mkEnum(tables.enumTable((sym, args)), Nil, loc)

        case Type.Cst(TypeConstructor.RestrictableEnum(sym, _), _) =>
          Type.mkEnum(tables.restrictableEnumTable((sym, args)), Nil, loc)

        case Type.Cst(TypeConstructor.Struct(sym, _), _) =>
          Type.mkStruct(tables.structTable((sym, args)), Nil, loc)

        case _ => Type.mkApply(rewriteEnumStructType(tpe.baseType), args.map(rewriteEnumStructType), loc)
      }

    case Type.Alias(sym, args, inner, loc) =>
      Type.Alias(sym, args.map(rewriteEnumStructType), rewriteEnumStructType(inner), loc)

    case Type.Var(_, loc)                  => throw InternalCompilerException("Unexpected type variable", loc)
    case Type.AssocType(_, _, _, loc)      => throw InternalCompilerException("Unexpected associated type", loc)
    case Type.JvmToType(_, loc)            => throw InternalCompilerException("Unexpected JVM type", loc)
    case Type.JvmToEff(_, loc)             => throw InternalCompilerException("Unexpected JVM eff", loc)
    case Type.UnresolvedJvmType(_, loc)    => throw InternalCompilerException("Unexpected JVM type", loc)
  }

  /** Applies [[rewriteEnumStructType]] to `fp`'s type. */
  private[monomorph2] def rewriteFormalParam(fp: MonoAst.FormalParam)(implicit tables: SpecializationTables): MonoAst.FormalParam =
    fp.copy(tpe = rewriteEnumStructType(fp.tpe))

  /** Every def reachable from `root`: top-level, instance, default-sig-impl,
    * and the tables [[mkDefEntries]] needs for each one's declared type parameters.
    */
  private case class AllDefs(
    allDefs: Map[Symbol.DefnSym, TypedAst.Def],
    defToInst: Map[Symbol.DefnSym, TypedAst.Instance],
    defaultSigDefs: Map[Symbol.DefnSym, TypedAst.Def],
    prefixTparams: Map[Symbol.DefnSym, List[TypedAst.TypeParam]]
  )

  /** Returns every def reachable from `root`. */
  private def mkAllDefs(root: TypedAst.Root): AllDefs = {
    val instanceDefPairs = for {
      inst <- root.instances.values
      d    <- inst.defs
    } yield d.sym -> d
    val allInstanceDefs = instanceDefPairs.toMap

    val defToInstPairs = for {
      inst <- root.instances.values
      d    <- inst.defs
    } yield d.sym -> inst
    val defToInst = defToInstPairs.toMap

    val defaultSigDefPairs = for {
      sig <- root.sigs.values
      exp <- sig.exp
    } yield {
      val defnSym = MonomorphHelpers.defaultSigImplSym(sig)
      defnSym -> TypedAst.Def(defnSym, sig.spec, exp, sig.sym.loc)
    }
    val defaultSigDefs = defaultSigDefPairs.toMap

    val defaultSigTraitTparamPairs = for {
      sig <- root.sigs.values
      _   <- sig.exp // Filters out sigs without a default impl.
    } yield {
      val defnSym = MonomorphHelpers.defaultSigImplSym(sig)
      defnSym -> List(root.traits(sig.sym.trt).tparam)
    }
    val defaultSigTraitTparams = defaultSigTraitTparamPairs.toMap

    val prefixTparams: Map[Symbol.DefnSym, List[TypedAst.TypeParam]] =
      MapOps.mapValues(defToInst)(_.tparams) ++ defaultSigTraitTparams

    AllDefs(root.defs ++ allInstanceDefs ++ defaultSigDefs, defToInst, defaultSigDefs, prefixTparams)
  }

  /**
    * Returns one `(freshSym, defn, subst, instantiatedType)` entry per solved `GroundInstantiation`
    * of a parametric def. Instance/default-sig args are `[inst.tparams..., sig-own tparams...]`.
    */
  private def mkDefEntries(
    solution: Solution,
    allDefs: Map[Symbol.DefnSym, TypedAst.Def],
    prefixTparamsMap: Map[Symbol.DefnSym, List[TypedAst.TypeParam]]
  )(implicit root: TypedAst.Root, flix: Flix): List[(Symbol.DefnSym, TypedAst.Def, StrictSubstitution, Type)] =
    for {
      (sym, instantiations)  <- solution.defs.toList
      defn                   <- allDefs.get(sym).toList
      args                   <- instantiations.map(_.args)
      prefixTparams           = prefixTparamsMap.getOrElse(sym, Nil)
      if defn.spec.tparams.nonEmpty || prefixTparams.nonEmpty
    } yield {
      val substMap = (ListOps.zip(prefixTparams, args.take(prefixTparams.length)) ++ ListOps.zip(defn.spec.tparams, args.drop(prefixTparams.length)))
        .map { case (tp, ty) => tp.sym -> ty }.toMap
      val freshSym = Symbol.freshDefnSym(defn.sym)
      val subst = StrictSubstitution.mk(Substitution(substMap))
      (freshSym, defn, subst, subst(defn.spec.declaredScheme.base))
    }

  /**
    * Returns one `(sym, args, freshSym, newEnum)` entry per solved `GroundInstantiation` of a
    * parametric enum.
    */
  private def mkEnumEntries(solution: Solution)(implicit root: TypedAst.Root, flix: Flix): List[(Symbol.EnumSym, List[Type], Symbol.EnumSym, TypedAst.Enum)] =
    for {
      (sym, instantiations) <- solution.enums.toList
      enm                   <- root.enums.get(sym).toList
      if enm.tparams.nonEmpty
      args                  <- instantiations.map(_.args)
    } yield {
      val substMap = ListOps.zip(enm.tparams, args).map { case (tp, ty) => tp.sym -> ty }.toMap
      val freshSym = Symbol.freshEnumSym(enm.sym)
      val subst = StrictSubstitution.mk(Substitution(substMap))
      val newCases = enm.cases.map {
        case (caseSym, TypedAst.Case(doc, _, tpes, sc, cloc)) =>
          val newCaseSym = new Symbol.CaseSym(freshSym, caseSym.name, caseSym.ordinal, caseSym.loc)
          newCaseSym -> TypedAst.Case(doc, newCaseSym, tpes.map(subst.apply), sc, cloc)
      }
      val newEnum = TypedAst.Enum(enm.doc, enm.ann, enm.mod, freshSym, Nil, enm.derives, newCases, enm.loc)
      (sym, args, freshSym, newEnum)
    }

  /**
    * Returns one `(sym, args, freshSym, newEnum)` entry per solved `GroundInstantiation` of a
    * restrictable enum. Restrictable enums lower to regular enums, so the result is a plain
    * `TypedAst.Enum`.
    */
  private def mkRestrictableEnumEntries(solution: Solution)(implicit root: TypedAst.Root, flix: Flix): List[(Symbol.RestrictableEnumSym, List[Type], Symbol.EnumSym, TypedAst.Enum)] =
    for {
      (sym, instantiations) <- solution.restrictableEnums.toList
      enm                   <- root.restrictableEnums.get(sym).toList
      args                  <- instantiations.map(_.args)
    } yield {
      val substMap = ListOps.zip(enm.index :: enm.tparams, args).map { case (tp, ty) => tp.sym -> ty }.toMap
      val freshSym = Symbol.freshEnumSym(SpecializeAndLower.lowerRestrictableEnumSym(sym))
      val subst = StrictSubstitution.mk(Substitution(substMap))
      val newCases = enm.cases.map {
        case (caseSym, TypedAst.RestrictableCase(_, tpes, sc, cloc)) =>
          val newCaseSym = new Symbol.CaseSym(freshSym, caseSym.name, Symbol.CaseSym.NoOrdinal, caseSym.loc)
          newCaseSym -> TypedAst.Case(Doc(Nil, cloc), newCaseSym, tpes.map(subst.apply), sc, cloc)
      }
      val newEnum = TypedAst.Enum(enm.doc, enm.ann, enm.mod, freshSym, Nil, enm.derives, newCases, enm.loc)
      (sym, args, freshSym, newEnum)
    }

  /**
    * Returns one `(sym, args, freshSym, newEnum)` entry per solved `GroundInstantiation` of a
    * parametric struct.
    */
  private def mkStructEntries(solution: Solution)(implicit root: TypedAst.Root, flix: Flix): List[(Symbol.StructSym, List[Type], Symbol.StructSym, TypedAst.Struct)] =
    for {
      (sym, instantiations) <- solution.structs.toList
      struct                <- root.structs.get(sym).toList
      if struct.tparams.nonEmpty
      args                  <- instantiations.map(_.args)
    } yield {
      val substMap = ListOps.zip(struct.tparams, args).map { case (tp, ty) => tp.sym -> ty }.toMap
      val freshSym = Symbol.freshStructSym(struct.sym)
      val subst = StrictSubstitution.mk(Substitution(substMap))
      val newFields = struct.fields.map {
        case (fieldSym, TypedAst.StructField(doc, _, mod, tpe, floc)) =>
          val newFieldSym = new Symbol.StructFieldSym(freshSym, fieldSym.name, fieldSym.loc)
          newFieldSym -> TypedAst.StructField(doc, newFieldSym, mod, subst(tpe), floc)
      }
      val newStruct = TypedAst.Struct(struct.doc, struct.ann, struct.mod, freshSym, Nil, struct.sc, newFields, struct.loc)
      (sym, args, freshSym, newStruct)
    }

  /** Specializes `root` per [[ConstraintSolver]]'s [[Solution]]. */
  private[monomorph2] def run(root: TypedAst.Root, solution: Solution)(implicit flix: Flix): MonoAst.Root = {
    implicit val r: TypedAst.Root = root
    // Prepare [[SpecializationTables]]
    val AllDefs(allDefs, defToInst, defaultSigDefs, prefixTparams) = mkAllDefs(root)

    val entries = mkDefEntries(solution, allDefs, prefixTparams)
    val defTableMap =
      entries.map { case (freshSym, defn, _, it) => (defn.sym, it) -> freshSym }.toMap

    // Calls to root definitions are normally resolved from their ground arrow type. If a type
    // parameter occurs only in an effect, however, effect erasure gives different instantiations
    // the same arrow type. For example, `f[Int32]` and `f[String]` are indistinguishable after
    // erasing `E[Int32]` and `E[String]`. Keying by the explicit arguments keeps their specialized
    // symbols distinct.
    val defArgTableMap =
      entries.collect {
        case (freshSym, defn, subst, _) if root.defs.contains(defn.sym) =>
          val args = defn.spec.tparams.map(tparam => subst(Type.Var(tparam.sym, tparam.loc)))
          (defn.sym, args) -> freshSym
      }.toMap

    val enumEntries = mkEnumEntries(solution)
    val enumTableMap =
      enumEntries.map { case (sym, args, freshSym, _) => (sym, args) -> freshSym }.toMap

    val structEntries = mkStructEntries(solution)
    val structTableMap =
      structEntries.map { case (sym, args, freshSym, _) => (sym, args) -> freshSym }.toMap

    val restrictableEnumEntries = mkRestrictableEnumEntries(solution)
    val restrictableEnumTableMap =
      restrictableEnumEntries.map { case (sym, args, freshSym, _) => (sym, args) -> freshSym }.toMap

    val is: Map[(Symbol.TraitSym, TypeConstructor), Instance] = MonomorphHelpers.mkInstanceMap(root.instances)

    implicit val tables: SpecializationTables = SpecializationTables(defTableMap, defArgTableMap, enumTableMap, structTableMap, restrictableEnumTableMap, is)

    // Create specialized and lowered versions of the different families of declarations

    // Biggest-first scheduling to preload long-tailed jobs
    def negativeLineCount(defn: TypedAst.Def): Int = defn.loc.startLine - defn.loc.endLine

    val nonParametricDefEntries = allDefs.filter {
      case (sym, defn) =>
        defn.spec.tparams.isEmpty &&
          defToInst.get(sym).forall(_.tparams.isEmpty) &&
          !defaultSigDefs.contains(sym)
    }
    val nonParametricDefs =
      ParOps.parMapWithPriority(nonParametricDefEntries, priorityOf = ({ case (_, defn) => negativeLineCount(defn) }: ((Symbol.DefnSym, TypedAst.Def)) => Int)) {

        case (sym, defn) => sym -> flix.profile(defn.sym, defn.loc) {
          SpecializeAndLower.visitDef(sym, defn, StrictSubstitution.empty)
        }
      }.toMap

    val specializedDefs =
      ParOps.parMapWithPriority(entries, priorityOf = ({ case (_, defn, _, _) => negativeLineCount(defn) }: ((Symbol.DefnSym, TypedAst.Def, StrictSubstitution, Type)) => Int)) {
        case (freshSym, defn, subst, _) => freshSym -> flix.profile(defn.sym, defn.loc) {
          SpecializeAndLower.visitDef(freshSym, defn, subst)
        }
      }.toMap

    val nonParametricEnums =
      ParOps.parMapValues(root.enums.filter { case (_, e) => e.tparams.isEmpty })(SpecializeAndLower.lowerEnum)

    val specializedEnums: Map[Symbol.EnumSym, MonoAst.Enum] =
      ParOps.parMap(enumEntries) {
        case (_, _, freshSym, newEnum) => freshSym -> SpecializeAndLower.lowerEnum(newEnum)
      }.toMap

    val specializedRestrictableEnums: Map[Symbol.EnumSym, MonoAst.Enum] =
      ParOps.parMap(restrictableEnumEntries) {
        case (_, _, freshSym, newEnum) => freshSym -> SpecializeAndLower.lowerEnum(newEnum)
      }.toMap

    val nonParametricStructs =
      ParOps.parMapValues(root.structs.filter { case (_, s) => s.tparams.isEmpty })(SpecializeAndLower.lowerStruct)

    val specializedStructs: Map[Symbol.StructSym, MonoAst.Struct] =
      ParOps.parMap(structEntries) {
        case (_, _, freshSym, newStruct) => freshSym -> SpecializeAndLower.lowerStruct(newStruct)
      }.toMap

    val effects = ParOps.parMapValues(root.effects) {
      case TypedAst.Effect(doc, ann, mod, sym, targs, cases, ops0, loc) =>
        val ops = ops0.map(visitEffectOp)
        SpecializeAndLower.lowerEffect(TypedAst.Effect(doc, ann, mod, sym, targs, cases, ops, loc))
    }

    // The value type of an effect family is an enum from here on.
    val effectValueEnums = root.effects.collect {
      case (sym, effect) if sym.isFamily =>
        val enum0 = SpecializeAndLower.lowerEffectValue(effect)
        enum0.sym -> enum0
    }

    MonoAst.Root(
      nonParametricDefs ++ specializedDefs,
      nonParametricEnums ++ specializedEnums ++ specializedRestrictableEnums ++ effectValueEnums,
      nonParametricStructs ++ specializedStructs,
      effects,
      root.mainEntryPoint,
      root.entryPoints,
      root.sources
    )
  }
}
