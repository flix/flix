/*
 * Copyright 2023 Matthew Lutze
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.{Flix, FlixEvent}
import ca.uwaterloo.flix.language.CompilationMessage
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.shared.SymUse.{AssocTypeSymUse, TraitSymUse}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.errors.TypeError
import ca.uwaterloo.flix.language.phase.typer.*
import ca.uwaterloo.flix.language.phase.unification.{EqualityEnv, Substitution, TraitEnv}
import ca.uwaterloo.flix.util.*
import ca.uwaterloo.flix.util.collection.{ListMap, MapOps}

import java.util.concurrent.ConcurrentLinkedQueue
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

object Typer {

  /**
    * Type checks the given AST root.
    */
  def run(root: KindedAst.Root, oldRoot: TypedAst.Root, changeSet: ChangeSet)(implicit flix: Flix): (TypedAst.Root, List[CompilationMessage]) = flix.phase("Typer") {
    implicit val sctx: SharedContext = SharedContext.mk()

    val traitEnv = mkTraitEnv(root.traits, root.instances)
    val eqEnv = mkEqualityEnv(root.traits, root.instances)

    val traits = visitTraits(root, traitEnv, eqEnv, oldRoot, changeSet)
    val instances = visitInstances(root, traitEnv, eqEnv)
    val defs = visitDefs(root, oldRoot, changeSet, traitEnv, eqEnv)
    val vals = visitVals(root, traitEnv, eqEnv)
    val enums = visitEnums(root)
    val structs = visitStructs(root)
    val restrictableEnums = visitRestrictableEnums(root)
    val effs = visitEffs(root)
    val typeAliases = visitTypeAliases(root)
    val precedenceGraph = LabelledPrecedenceGraph.empty
    val sigs = traits.values.flatMap(_.sigs).map(sig => sig.sym -> sig).toMap
    val modules = collectModules(root)
    val (defaultHandlers, defaultHandlerErrors) = DefaultHandlers.visitDefaultHandlers(root)(eqEnv, flix)
    val result = TypedAst.Root(modules, traits, instances, sigs, defs, vals, enums, structs, restrictableEnums, effs, typeAliases, root.uses, root.mainEntryPoint, Set.empty, defaultHandlers, root.sources, traitEnv, eqEnv, precedenceGraph, DependencyGraph.empty, root.tokens)

    (result, sctx.errors.asScala.toList ++ defaultHandlerErrors)

  }

  /**
    * Collects the symbols in the given root into a map of typed `Mod` declarations.
    *
    * For each module symbol (declared explicitly via `mod` or synthesized from a leaf
    * symbol's namespace), we attach its children and any documentation/annotations/modifiers
    * carried over from the kinded root. Synthesized modules with no declaration site receive
    * empty defaults.
    */
  private def collectModules(root: KindedAst.Root): Map[Symbol.ModuleSym, TypedAst.Mod] = root match {
    case KindedAst.Root(modules, traits, _, defs, vals, enums, structs, _, effects, typeAliases, _, _, _, _) =>
      // Performance: We build the set of symbols with a single builder. Concatenating the key sets
      // of the maps one at a time inserts every symbol into a persistent set, which is slow
      // for the thousands of symbols in a program.
      val symsBuilder = Set.newBuilder[Symbol]

      // The namespaces of the symbols. Most symbols share their namespace with many others,
      // so we collect the distinct namespaces (in order of first occurrence) before we compute their prefixes.
      val fullNamespaces = mutable.LinkedHashSet.empty[List[String]]

      traits.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }
      defs.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }
      vals.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }
      enums.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }
      structs.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }
      effects.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }
      typeAliases.keysIterator.foreach { sym => symsBuilder += sym; fullNamespaces += sym.namespace }

      // Signatures and operations belong to the module of their trait or effect, which is not a namespace.
      traits.valuesIterator.foreach { trt => trt.sigs.valuesIterator.foreach(sig => symsBuilder += sig.sym) }
      effects.valuesIterator.foreach { eff => eff.ops.foreach(op => symsBuilder += op.sym) }

      // collect namespaces from prefixes of other symbols
      // TODO this should be done in resolver once the duplicate namespace issue is managed
      for (fullNs <- fullNamespaces; ns <- fullNs.inits) {
        if (ns.nonEmpty) {
          symsBuilder += new Symbol.ModuleSym(ns, ModuleKind.Standalone)
        }
      }
      val syms = symsBuilder.result()

      val groups = syms.groupBy {
        case sym: Symbol.DefnSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.ValSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.EnumSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.StructSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.StructFieldSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.RestrictableEnumSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.TraitSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.TypeAliasSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)
        case sym: Symbol.EffSym => new Symbol.ModuleSym(sym.namespace, ModuleKind.Standalone)

        case sym: Symbol.SigSym => new Symbol.ModuleSym(sym.trt.namespace :+ sym.trt.name, ModuleKind.Standalone)
        case sym: Symbol.OpSym => new Symbol.ModuleSym(sym.eff.namespace :+ sym.eff.name, ModuleKind.Standalone)
        case sym: Symbol.AssocTypeSym => new Symbol.ModuleSym(sym.trt.namespace :+ sym.trt.name, ModuleKind.Standalone)

        case sym: Symbol.ModuleSym => new Symbol.ModuleSym(sym.ns.init, ModuleKind.Standalone)

        case sym: Symbol.CaseSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.RestrictableCaseSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.EffCaseSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.VarSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.RegionSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.KindedTypeVarSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.UnkindedTypeVarSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.LabelSym => throw InternalCompilerException(s"unexpected symbol: $sym", SourceLocation.Unknown)
        case sym: Symbol.HoleSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
        case sym: Symbol.AnonClassSym => throw InternalCompilerException(s"unexpected symbol: $sym", sym.loc)
      }

      // Every module symbol that either appears as a key (has children) or has an
      // explicit declaration must have an entry in the result.
      val allModuleSyms = groups.keySet ++ modules.keySet

      allModuleSyms.iterator.map { sym =>
        val children = groups.getOrElse(sym, Set.empty).toList
        val mod = modules.get(sym) match {
          case Some(m) => TypedAst.Mod(m.doc, m.ann, m.mod, sym, children, m.loc)
          case None => TypedAst.Mod(Doc(Nil, SourceLocation.Unknown), Annotations.Empty, Modifiers.Empty, sym, children, SourceLocation.Unknown)
        }
        sym -> mod
      }.toMap
  }

  /**
    * Creates a trait environment from the traits and instances in the root.
    */
  private def mkTraitEnv(traits0: Map[Symbol.TraitSym, KindedAst.Trait], instances0: ListMap[Symbol.TraitSym, KindedAst.Instance]): TraitEnv = {
    val m = traits0.map {
      case (traitSym, trt) =>
        val instances = instances0.get(traitSym)
        val envInsts = instances.flatMap {
          case KindedAst.Instance(_, _, _, _, tparams, tpe, tconstrs, econstrs, _, _, _, _) =>
            tpe.typeConstructor.map {
              tc => TypeHead.Cst(tc) -> Instance(tparams.map(_.sym), tpe, tconstrs, econstrs)
            }
        }.toMap[TypeHead, Instance]
        // ignore the super trait parameters since they should all be the same as the trait param
        val superTraits = trt.superTraits.map(_.symUse.sym)
        (traitSym, TraitContext(superTraits, envInsts))
    }
    TraitEnv(m)
  }

  /**
    * Creates an equality environment from the traits and instances in the root.
    */
  private def mkEqualityEnv(traits0: Map[Symbol.TraitSym, KindedAst.Trait], instances0: ListMap[Symbol.TraitSym, KindedAst.Instance]): EqualityEnv = {
    val assocs = for {
      (traitSym, trt) <- traits0.iterator
      inst <- instances0.get(traitSym)
      assocSig <- trt.assocs
      head <- TypeHead.fromType(inst.tpe)
      assocDefOpt = inst.assocs.find(_.symUse.sym == assocSig.sym)
      tparams = inst.tparams.map(_.sym)
      assocDef = assocDefOpt match {
        // If there's no definition, then we fall back to the default
        case None =>
          val subst = Substitution.singleton(trt.tparam.sym, inst.tpe)
          val tpe = subst(assocSig.tpe.get)
          AssocTypeDef(tparams, inst.tpe, tpe)
        case Some(KindedAst.AssocTypeDef(_, _, _, arg, tpe, _)) =>
          AssocTypeDef(tparams, arg, tpe)
      }
    } yield {
      ((assocSig.sym, head), assocDef)
    }

    EqualityEnv(assocs.toMap)
  }

  /**
    * Reconstructs types in the given defs.
    */
  private def visitDefs(root: KindedAst.Root, oldRoot: TypedAst.Root, changeSet: ChangeSet, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): Map[Symbol.DefnSym, TypedAst.Def] = {
    // Schedule the biggest defs first to increase throughput.
    def priorityOf(defn: KindedAst.Def): Int = defn.loc.startLine - defn.loc.endLine

    changeSet.updateStaleValues(root.defs, oldRoot.defs)(ParOps.parMapValuesWithPriority(_, priorityOf) {
      case defn => flix.profile(defn.sym, defn.loc) {
        visitDef(defn, tconstrs0 = Nil, econstrs0 = Nil, RigidityEnv.empty, root, traitEnv, eqEnv)
      }
    })
  }

  /**
    * Reconstructs types in the given def.
    */
  private def visitDef(defn: KindedAst.Def, tconstrs0: List[TraitConstraint], econstrs0: List[EqualityConstraint], renv0: RigidityEnv, root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): TypedAst.Def = {
    implicit val scope: RegionScope = RegionScope.Top
    implicit val r: KindedAst.Root = root
    implicit val context: TypeContext = new TypeContext(subEffecting = !defn.spec.ann.isNoSubEff)
    val exp = ConstraintGen.visitExp(defn.exp)
    val tpe = exp.tpe
    val eff0 = exp.eff
    val infTconstrs = context.getTypeConstraints

    flix.emitEvent(FlixEvent.NewConstraintsDef(defn.sym, infTconstrs))

    val infResult = InfResult(infTconstrs, tpe, eff0)
    val (subst, constraintErrors) = ConstraintSolverInterface.visitDef(defn, infResult, renv0, tconstrs0, econstrs0, traitEnv, eqEnv, root)
    constraintErrors.foreach(sctx.errors.add)
    checkSpecAssocTypes(defn.spec, tconstrs0, traitEnv)
    TypeReconstruction.visitDef(defn, exp, subst)
  }

  /**
    * Reconstructs types in the given vals.
    */
  private def visitVals(root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): Map[Symbol.ValSym, TypedAst.Val] = {
    ParOps.parMapValues(root.vals)(visitVal(_, root, traitEnv, eqEnv))
  }

  /**
    * Reconstructs types in the given val.
    *
    * A val has no type parameters: its body is type-checked against its declared (monomorphic)
    * type, the same way a def's body is checked against its declared return type, but with
    * nothing left to generalize into a scheme afterwards.
    */
  private def visitVal(v: KindedAst.Val, root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): TypedAst.Val = {
    implicit val scope: RegionScope = RegionScope.Top
    implicit val r: KindedAst.Root = root
    implicit val context: TypeContext = new TypeContext
    val exp = ConstraintGen.visitExp(v.exp)
    val infTpe = exp.tpe
    val infEff = exp.eff
    val infTconstrs = context.getTypeConstraints

    val infResult = InfResult(infTconstrs, infTpe, infEff)
    val (subst, constraintErrors) = ConstraintSolverInterface.visitVal(v, infResult, traitEnv, eqEnv, root)
    constraintErrors.foreach(sctx.errors.add)
    TypeReconstruction.visitVal(v, exp, subst)
  }

  /**
    * Performs type inference and reassembly on all traits in the given AST root.
    */
  private def visitTraits(root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv, oldRoot: TypedAst.Root, changeSet: ChangeSet)(implicit sctx: SharedContext, flix: Flix): Map[Symbol.TraitSym, TypedAst.Trait] = {
    changeSet.updateStaleValues(root.traits, oldRoot.traits) { staleTraits =>
      // Performance: We check the signatures of all the traits in parallel and then reassemble the
      // traits. If we checked the traits in parallel, the signatures of each trait would be checked
      // one after another, and we would wait for the trait with the most default implementations
      // while the other threads are idle.
      val sigs = staleTraits.values.flatMap(trt => trt.sigs.values.map(sig => (trt, sig)))

      // Schedule the biggest signatures first to increase throughput.
      def priorityOf(p: (KindedAst.Trait, KindedAst.Sig)): Int = p._2.loc.startLine - p._2.loc.endLine

      val typedSigs = ParOps.parMapWithPriority(sigs, priorityOf) {
        case (trt, sig) => sig.sym -> visitTraitSig(trt, sig, root, traitEnv, eqEnv)
      }.toMap

      MapOps.mapValues(staleTraits)(visitTrait(_, typedSigs))
    }
  }

  /**
    * Reassembles a single trait from its signatures in `typedSigs`.
    */
  private def visitTrait(trt: KindedAst.Trait, typedSigs: Map[Symbol.SigSym, TypedAst.Sig]): TypedAst.Trait = trt match {
    case KindedAst.Trait(doc, ann, mod, sym, tparam0, superTraits0, assocs0, sigs0, loc) =>
      val tparam = visitTypeParam(tparam0)
      val superTraits = superTraits0 // no subst to be done
      val assocs = assocs0.map {
        case KindedAst.AssocTypeSig(sigDoc, sigMod, sigSym, tp0, kind, tpe, sigLoc) =>
          val tp = visitTypeParam(tp0)
          TypedAst.AssocTypeSig(sigDoc, sigMod, sigSym, tp, kind, tpe, sigLoc)
      }
      val sigs = sigs0.values.map(sig => typedSigs(sig.sym)).toList
      TypedAst.Trait(doc, ann, mod, sym, tparam, superTraits, assocs, sigs, loc)
  }

  /**
    * Performs type inference and reassembly on the signature `sig` of the trait `trt`.
    */
  private def visitTraitSig(trt: KindedAst.Trait, sig: KindedAst.Sig, root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): TypedAst.Sig = {
    val renv = RigidityEnv.empty.markRigid(trt.tparam.sym)
    val tconstr = TraitConstraint(TraitSymUse(trt.sym, trt.sym.loc), Type.Var(trt.tparam.sym, trt.tparam.loc), trt.sym.loc)
    visitSig(sig, renv, List(tconstr), root, traitEnv, eqEnv)
  }

  /**
    * Performs type inference and reassembly on the given signature `sig`.
    */
  private def visitSig(sig: KindedAst.Sig, renv0: RigidityEnv, tconstrs0: List[TraitConstraint], root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): TypedAst.Sig = {
    implicit val scope: RegionScope = RegionScope.Top
    implicit val r: KindedAst.Root = root
    implicit val context: TypeContext = new TypeContext(subEffecting = !sig.spec.ann.isNoSubEff)
    sig.exp match {
      case None => TypeReconstruction.visitSig(sig, None, SubstitutionTree.empty)
      case Some(exp0) =>
        val exp = ConstraintGen.visitExp(exp0)
        val tpe = exp.tpe
        val eff0 = exp.eff
        val constrs = context.getTypeConstraints

        val infResult = InfResult(constrs, tpe, eff0)
        val (subst, constraintErrors) = ConstraintSolverInterface.visitSig(sig, infResult, renv0, tconstrs0, traitEnv, eqEnv, root)
        constraintErrors.foreach(sctx.errors.add)
        TypeReconstruction.visitSig(sig, Some(exp), subst)
    }
  }

  /**
    * Performs type inference and reassembly on all instances in the given AST root.
    */
  private def visitInstances(root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): ListMap[Symbol.TraitSym, TypedAst.Instance] = {
    val instances0 = root.instances.values

    // Schedule the biggest instances first to increase throughput.
    def priorityOf(inst: KindedAst.Instance): Int = inst.loc.startLine - inst.loc.endLine

    val instances = ParOps.parMapWithPriority(instances0, priorityOf)(visitInstance(_, root, traitEnv, eqEnv))
    val mapping = instances.map {
      case instance => instance.trt.sym -> instance
    }
    ListMap.from(mapping)
  }

  /**
    * Reassembles a single instance.
    */
  private def visitInstance(inst: KindedAst.Instance, root: KindedAst.Root, traitEnv: TraitEnv, eqEnv: EqualityEnv)(implicit sctx: SharedContext, flix: Flix): TypedAst.Instance = inst match {
    case KindedAst.Instance(doc, ann, mod, symUse, tparams0, tpe, tconstrs0, econstrs0, assocs0, defs0, ns, loc) =>
      val renv = tparams0.map(_.sym).foldLeft(RigidityEnv.empty)(_.markRigid(_))
      val tparams = tparams0.map(visitTypeParam)
      val tconstrs = tconstrs0 // no subst to be done
      val econstrs = econstrs0 // no subst to be done
      checkInstAssocTypes(inst, traitEnv)
      val assocs = assocs0.map {
        case KindedAst.AssocTypeDef(defDoc, defMod, defSymUse, args, defTpe, defLoc) =>
          TypedAst.AssocTypeDef(defDoc, defMod, defSymUse, args, defTpe, defLoc)
      }

      val defs = defs0.map {
        defn =>
          flix.profile(defn.sym, defn.loc) {
            visitDef(defn, tconstrs, econstrs, renv, root, traitEnv, eqEnv)
          }
      }
      val typedEconstrs = econstrs.map(ec => TypedAst.EqualityConstraint(Type.AssocType(ec.symUse, ec.tpe1, ec.tpe2.kind, ec.loc), ec.tpe2, ec.loc))
      TypedAst.Instance(doc, ann, mod, symUse, tparams, tpe, tconstrs, typedEconstrs, assocs, defs, ns, loc)
  }

  /**
    * Reconstructs types in the given enums.
    */
  private def visitEnums(root: KindedAst.Root)(implicit sctx: SharedContext): Map[Symbol.EnumSym, TypedAst.Enum] = {
    MapOps.mapValues(root.enums)(visitEnum)
  }

  /**
    * Reconstructs types in the given enum.
    */
  private def visitEnum(enum0: KindedAst.Enum)(implicit sctx: SharedContext): TypedAst.Enum = enum0 match {
    case KindedAst.Enum(doc, ann, mod, enumSym, tparams0, derives, cases0, loc) =>
      val tparams = tparams0.map(visitTypeParam)
      val cases = MapOps.mapValues(cases0)(visitCase)

      TypedAst.Enum(doc, ann, mod, enumSym, tparams, derives, cases, loc)
  }

  /**
    * Reconstructs types in the given case.
    */
  private def visitCase(caze: KindedAst.Case)(implicit sctx: SharedContext): TypedAst.Case = caze match {
    case KindedAst.Case(doc, caseSym, tagTypes, sc, caseLoc) =>
      tagTypes.foreach(checkNoAssocTypes)
      TypedAst.Case(doc, caseSym, tagTypes, sc, caseLoc)
  }

  /**
    * Reconstructs types in the given structs.
    */
  private def visitStructs(root: KindedAst.Root)(implicit sctx: SharedContext): Map[Symbol.StructSym, TypedAst.Struct] = {
    MapOps.mapValues(root.structs)(visitStruct)
  }

  /**
    * Reconstructs types in the given struct.
    */
  private def visitStruct(struct0: KindedAst.Struct)(implicit sctx: SharedContext): TypedAst.Struct = struct0 match {
    case KindedAst.Struct(doc, ann, mod, sym, tparams0, sc, fields0, loc) =>
      val tparams = tparams0.map(visitTypeParam)
      val fields = fields0.map(field => field.sym -> visitStructField(field))

      TypedAst.Struct(doc, ann, mod, sym, tparams, sc, fields.toMap, loc)
  }

  /**
    * Reconstructs types in the given struct field.
    */
  private def visitStructField(field: KindedAst.StructField)(implicit sctx: SharedContext): TypedAst.StructField = field match {
    case KindedAst.StructField(doc, mod, sym, tpe, loc) =>
      checkNoAssocTypes(tpe)
      TypedAst.StructField(doc, sym, mod, tpe, loc)
  }

  /**
    * Reconstructs types in the given restrictable enums.
    */
  private def visitRestrictableEnums(root: KindedAst.Root)(implicit sctx: SharedContext): Map[Symbol.RestrictableEnumSym, TypedAst.RestrictableEnum] = {
    MapOps.mapValues(root.restrictableEnums)(visitRestrictableEnum)
  }

  /**
    * Reconstructs types in the given restrictable enum.
    */
  private def visitRestrictableEnum(enum0: KindedAst.RestrictableEnum)(implicit sctx: SharedContext): TypedAst.RestrictableEnum = enum0 match {
    case KindedAst.RestrictableEnum(doc, ann, mod, enumSym, index0, tparams0, derives, cases0, _, loc) =>
      val index = TypedAst.TypeParam(index0.name, index0.sym, index0.loc)
      val tparams = tparams0.map(visitTypeParam)
      val cases = MapOps.mapValues(cases0)(visitRestrictableCase)

      TypedAst.RestrictableEnum(doc, ann, mod, enumSym, index, tparams, derives, cases, loc)
  }

  /**
    * Reconstructs types in the given restrictable case.
    */
  private def visitRestrictableCase(caze: KindedAst.RestrictableCase)(implicit sctx: SharedContext): TypedAst.RestrictableCase = caze match {
    case KindedAst.RestrictableCase(caseSym, tagTypes, sc, caseLoc) =>
      tagTypes.foreach(checkNoAssocTypes)
      TypedAst.RestrictableCase(caseSym, tagTypes, sc, caseLoc)
  }

  /**
    * Reconstructs types in the given effects.
    */
  private def visitEffs(root: KindedAst.Root): Map[Symbol.EffSym, TypedAst.Effect] = {
    MapOps.mapValues(root.effects)(visitEff)
  }

  /**
    * Reconstructs types in the given effect.
    */
  private def visitEff(eff: KindedAst.Effect): TypedAst.Effect = eff match {
    case KindedAst.Effect(doc, ann, mod, sym, tparams0, cases0, ops0, loc) =>
      val tparams = tparams0.map(visitTypeParam)
      val cases = cases0.map {
        case KindedAst.EffectCase(caseSym, tpes, caseLoc) => TypedAst.EffectCase(caseSym, tpes, caseLoc)
      }
      val ops = ops0.map(TypeReconstruction.visitOp)
      TypedAst.Effect(doc, ann, mod, sym, tparams, cases, ops, loc)
  }

  /**
    * Reconstructs types in the given type aliases.
    */
  private def visitTypeAliases(root: KindedAst.Root)(implicit sctx: SharedContext): Map[Symbol.TypeAliasSym, TypedAst.TypeAlias] = {
    MapOps.mapValues(root.typeAliases)(visitTypeAlias)
  }

  /**
    * Reconstructs types in the given type alias.
    */
  private def visitTypeAlias(alias: KindedAst.TypeAlias)(implicit sctx: SharedContext): TypedAst.TypeAlias = alias match {
    case KindedAst.TypeAlias(doc, ann, mod, sym, tparams0, tpe, loc) =>
      checkNoAssocTypes(tpe)
      val tparams = tparams0.map(visitTypeParam)
      TypedAst.TypeAlias(doc, ann, mod, sym, tparams, tpe, loc)
  }

  /**
    * Reconstructs types in the given tparams.
    */
  private def visitTypeParam(tparam: KindedAst.TypeParam): TypedAst.TypeParam = tparam match {
    case KindedAst.TypeParam(name, sym, loc) => TypedAst.TypeParam(name, sym, loc)
  }


  /**
    * Verifies that all the associated types in the spec are resolvable, according to the declared type constraints.
    */
  private def checkSpecAssocTypes(spec0: KindedAst.Spec, extraTconstrs: List[TraitConstraint], tenv: TraitEnv)(implicit sctx: SharedContext): Unit = spec0 match {
    case KindedAst.Spec(_, _, _, _, fparams, _, tpe, eff, tconstrs, econstrs) =>
      // get all the associated types in the spec
      val tpes = fparams.toList.map(_.tpe) ::: tpe :: eff.getOrElse(Type.Pure) :: econstrs.flatMap(getTypes)

      // check that they are all covered by the type constraints
      for {
        t <- tpes
        assoc <- getAssocTypes(t)
      } {
        checkAssocType(assoc, extraTconstrs ::: tconstrs, tenv)
      }
  }

  /**
    * Verifies that all the associated types in the instance are resolvable, according to the declared type constraints.
    */
  private def checkInstAssocTypes(inst: KindedAst.Instance, tenv: TraitEnv)(implicit sctx: SharedContext): Unit = inst match {
    case KindedAst.Instance(_, _, _, _, _, tpe, tconstrs, econstrs, _, _, _, _) =>
      // get all the associated types in the instance
      val tpes = tpe :: econstrs.flatMap(getTypes)

      // check that they are all covered by the type constraints
      for {
        t <- tpes
        assoc <- getAssocTypes(t)
      } {
        checkAssocType(assoc, tconstrs, tenv)
      }
  }

  /**
    * Issues an error for each associated type found in the given type.
    */
  private def checkNoAssocTypes(tpe: Type)(implicit sctx: SharedContext): Unit = {
    for (assoc <- getAssocTypes(tpe)) {
      sctx.errors.add(TypeError.IllegalAssocType(assoc.symUse.sym, assoc.loc))
    }
  }

  /**
    * Collects all associated types from the type.
    */
  private def getAssocTypes(t: Type): List[Type.AssocType] = t match {
    case Type.Var(_, _) => Nil
    case Type.Cst(_, _) => Nil
    case Type.Apply(tpe1, tpe2, _) => getAssocTypes(tpe1) ::: getAssocTypes(tpe2)
    case Type.Alias(_, args, _, _) => args.flatMap(getAssocTypes)
    case assoc: Type.AssocType => List(assoc)
    case Type.JvmToType(tpe, _) => getAssocTypes(tpe)
    case Type.JvmToEff(tpe, _) => getAssocTypes(tpe)
    case Type.UnresolvedJvmType(member, _) => member.getTypeArguments.flatMap(getAssocTypes)
  }

  /**
    * Returns a list containing both types in the constraint.
    */
  private def getTypes(econstr: EqualityConstraint): List[Type] = econstr match {
    case EqualityConstraint(cst, tpe1, tpe2, _) =>
      // Kind is irrelevant for our purposes
      List(Type.AssocType(cst, tpe1, Kind.Wild, tpe1.loc), tpe2) // TODO ASSOC-TYPES better location for left
  }

  /**
    * Verifies that the associated type is resolvable, according to the declared type constraints.
    */
  private def checkAssocType(assocType: Type.AssocType, tconstrs: List[TraitConstraint], tenv: TraitEnv)(implicit sctx: SharedContext): Unit = assocType match {
    case Type.AssocType(AssocTypeSymUse(assocSym, _), arg@Type.Var(tvarSym1, _), _, loc) =>
      val trtSym = assocSym.trt
      val matches = tconstrs.flatMap(withSupers(_, tenv)).exists {
        case TraitConstraint(TraitSymUse(tconstrSym, _), Type.Var(tvarSym2, _), _) =>
          trtSym == tconstrSym && tvarSym1 == tvarSym2
        case _ => false
      }
      if (matches) {
        ()
      } else {
        val error = TypeError.MissingTraitConstraint(trtSym, arg, loc)
        sctx.errors.add(error)
        ()
      }

    // Resiliency: If the associated type is ill-formed, then we ignore it.
    case _ => ()
  }

  /**
    * Gets the list of type constraints implied by this type constraint due to a supertrait relationship,
    * including the type constraint itself.
    *
    * For example, `Order[a]` implies `Order[a]` and `Eq[a]`
    */
  private def withSupers(tconstr: TraitConstraint, tenv: TraitEnv): List[TraitConstraint] = {
    val superSyms = tenv.getSuperTraits(tconstr.symUse.sym)
    val directSupers = superSyms.map {
      case sym => TraitConstraint(TraitSymUse(sym, SourceLocation.Unknown), tconstr.arg, tconstr.loc)
    }
    val allSupers = directSupers.flatMap(withSupers(_, tenv))
    tconstr :: allSupers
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
    * @param errors the [[TypeError]]s in the AST, if any.
    */
  case class SharedContext(errors: ConcurrentLinkedQueue[TypeError])

}
