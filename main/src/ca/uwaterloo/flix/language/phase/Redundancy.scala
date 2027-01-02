/*
 *  Copyright 2019, 2023 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.TypedAst.*
import ca.uwaterloo.flix.language.ast.TypedAst.Predicate.{Body, Head}
import ca.uwaterloo.flix.language.ast.ops.TypedAstOps
import ca.uwaterloo.flix.language.ast.shared.SymUse.{CaseSymUse, DefSymUse, LocalDefSymUse, SigSymUse}
import ca.uwaterloo.flix.language.ast.shared.{Annotation, Annotations, CheckedCastType, TraitConstraint, Wildness}
import ca.uwaterloo.flix.language.ast.{Name, SourceLocation, Symbol, Type, TypeConstructor}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.errors.RedundancyError
import ca.uwaterloo.flix.language.errors.RedundancyError.*
import ca.uwaterloo.flix.language.phase.unification.TraitEnvironment
import ca.uwaterloo.flix.util.ParOps
import ca.uwaterloo.flix.util.collection.ListOps
import ca.uwaterloo.flix.util.collection.Nel
import ca.uwaterloo.flix.util.collection.SeqOps

import java.util.concurrent.ConcurrentHashMap
import scala.annotation.tailrec
import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

/**
  * The Redundancy phase checks that declarations and expressions within the AST are used in a meaningful way.
  *
  * For example, the redundancy phase ensures that there are no:
  *
  *   - unused local variables.
  *   - unused enums, definitions, ...
  *   - useless expressions.
  *
  * and so on.
  *
  * The phase performs no AST rewrites; it can be disabled without affecting the runtime semantics.
  */
object Redundancy {

  /**
    * Checks the given AST `root` for redundancies.
    */
  def run(root: Root)(implicit flix: Flix): (Root, List[RedundancyError]) = flix.phase("Redundancy") {
    implicit val sctx: SharedContext = SharedContext.mk()

    val errorsFromDefs = ParOps.parAgg(root.defs.values, Used.empty)({
      case (acc, decl) => acc ++ flix.profile(decl.sym, decl.loc)(visitDef(decl)(sctx, root, flix))
    }, _ ++ _).errors.toList

    val errorsFromSigs = ParOps.parAgg(root.sigs.values, Used.empty)({
      case (acc, decl) => acc ++ visitSig(decl)(sctx, root, flix)
    }, _ ++ _).errors.toList

    val errorsFromVals = ParOps.parAgg(root.vals.values, Used.empty)({
      case (acc, decl) => acc ++ visitVal(decl)(sctx, root, flix)
    }, _ ++ _).errors.toList

    val errorsFromInst = ParOps.parAgg(TypedAstOps.instanceDefsOf(root), Used.empty)({
      case (acc, decl) => acc ++ visitDef(decl)(sctx, root, flix)
    }, _ ++ _).errors.toList

    val errorsFromTraits = root.traits.values.foldLeft(Used.empty)({
      case (acc, t) => acc ++ findShadowedTraitTypeParams(t)
    }).errors.toList

    // Check for unused symbols.
    val errors = errorsFromDefs ++
      errorsFromInst ++
      errorsFromSigs ++
      errorsFromVals ++
      errorsFromTraits ++
      checkUnusedDefs()(sctx, root) ++
      checkUnusedVals()(sctx, root) ++
      checkUnusedEffects()(sctx, root) ++
      checkUnusedTypeParamsEffects()(root) ++
      checkUnusedEnumsAndTags()(sctx, root) ++
      checkUnusedTypeParamsEnums()(root) ++
      checkUnusedStructsAndFields()(sctx, root) ++
      checkUnusedTypeParamsStructs()(root) ++
      checkUnusedTypeParamsTypeAliases()(root) ++
      checkRedundantTraitConstraints()(root, flix)

    (root, errors)
  }

  /**
    * Checks for unused definition symbols.
    */
  private def checkUnusedDefs()(implicit sctx: SharedContext, root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (defn <- root.defs.values) {
      if (defn.spec.ann.isUnused) {
        if (!deadDef(defn)) {
          result ++= redundantUnusedAnnotations(defn.sym.name, defn.spec.ann)
        }
      } else if (deadDef(defn)) {
        result += UnusedDefSym(defn.sym)
      }
    }
    result.toList
  }

  /**
    * Checks for unused val symbols.
    */
  private def checkUnusedVals()(implicit sctx: SharedContext, root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (vl <- root.vals.values) {
      if (vl.ann.isUnused) {
        if (!deadVal(vl)) {
          result ++= redundantUnusedAnnotations(vl.sym.name, vl.ann)
        }
      } else if (deadVal(vl)) {
        result += UnusedValSym(vl.sym)
      }
    }
    result.toList
  }

  /**
    * Checks for unused effect symbols.
    */
  private def checkUnusedEffects()(implicit sctx: SharedContext, root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (eff <- root.effects.values) {
      if (eff.ann.isUnused) {
        if (!deadEffect(eff)) {
          result ++= redundantUnusedAnnotations(eff.sym.name, eff.ann)
        }
      } else if (deadEffect(eff)) {
        result += UnusedEffSym(eff.sym)
      }
    }
    result.toList
  }

  /**
    * Checks for unused type parameters in effects.
    *
    * A type parameter is used if it occurs in the parameters, result type, or constraints of some operation.
    * The effect of an operation is not consulted: the Kinder adds the effect itself (applied to all its
    * type parameters) to every operation, so every type parameter would otherwise count as used.
    */
  private def checkUnusedTypeParamsEffects()(implicit root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    // A heap effect, i.e. `Read` or `Write`, has no operations: its region parameter is used by the type checker.
    for (decl <- root.effects.values if !Symbol.isHeapEff(decl.sym)) {
      val usedTypeVars = Set.newBuilder[Symbol.KindedTypeVarSym]
      def addTypeVars(tpe: Type): Unit = tpe.typeVars.foreach(tvar => usedTypeVars += tvar.sym)
      for (op <- decl.ops) {
        val spec = op.spec
        spec.fparams.foreach(fparam => addTypeVars(fparam.tpe))
        addTypeVars(spec.retTpe)
        spec.tconstrs.foreach(tconstr => addTypeVars(tconstr.arg))
        spec.econstrs.foreach { econstr =>
          addTypeVars(econstr.tpe1)
          addTypeVars(econstr.tpe2)
        }
      }
      val used = usedTypeVars.result()
      result ++= decl.tparams.collect {
        case tparam if deadTypeVar(tparam.sym, used) => UnusedTypeParam(tparam.name, tparam.loc)
      }
    }
    result.toList
  }

  /**
    * Checks for unused enum symbols and tags.
    */
  private def checkUnusedEnumsAndTags()(implicit sctx: SharedContext, root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (enm <- root.enums.values) {
      val deadTags = enm.cases.keys.toList.filter(tag => deadTag(enm, tag))
      if (enm.ann.isUnused) {
        // The annotation covers the enum and its cases: it is redundant if neither is unused.
        if (!deadEnum(enm) && deadTags.isEmpty) {
          result ++= redundantUnusedAnnotations(enm.sym.name, enm.ann)
        }
      } else {
        if (deadEnum(enm)) {
          result += UnusedEnumSym(enm.sym)
        }
        for (tag <- deadTags) {
          result += UnusedEnumTag(enm.sym, tag)
        }
      }
    }
    result.toList
  }

  /**
    * Checks for unused type parameters in enums.
    */
  private def checkUnusedTypeParamsEnums()(implicit root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (decl <- root.enums.values) {
      val usedTypeVars = decl.cases.foldLeft(Set.empty[Symbol.KindedTypeVarSym]) {
        case (sacc, (_, Case(_, _, tpes, _, _))) => sacc ++ tpes.flatMap(_.typeVars.map(_.sym))
      }
      val unusedTypeParams = decl.tparams.filter {
        tparam =>
          !usedTypeVars.contains(tparam.sym) &&
            !tparam.sym.isWild
      }
      result ++= unusedTypeParams.map(tparam => UnusedTypeParam(tparam.name, tparam.loc))
    }
    result.toList
  }

  /**
    * Checks for unused type parameters in enums.
    */
  private def checkUnusedTypeParamsTypeAliases()(implicit root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (decl <- root.typeAliases.values) {
      val usedTypeVars = decl.tpe.typeVars.map(_.sym)
      val unusedTypeParams = decl.tparams.filter {
        tparam =>
          !usedTypeVars.contains(tparam.sym) &&
            !tparam.sym.isWild
      }
      result ++= unusedTypeParams.map(tparam => UnusedTypeParam(tparam.name, tparam.loc))
    }
    result.toList
  }

  /**
    * Checks for unused struct symbols and tags.
    */
  private def checkUnusedStructsAndFields()(implicit sctx: SharedContext, root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (struct <- root.structs.values) {
      if (struct.ann.isUnused) {
        if (!deadStruct(struct)) {
          result ++= redundantUnusedAnnotations(struct.sym.name, struct.ann)
        }
      } else if (deadStruct(struct)) {
        result += UnusedStructSym(struct.sym)
      }
    }

    result.toList
  }

  /**
    * Checks for unused type parameters in structs.
    */
  private def checkUnusedTypeParamsStructs()(implicit root: Root): List[RedundancyError] = {
    val result = new ArrayBuffer[RedundancyError]
    for (decl <- root.structs.values) {
      val usedTypeVars = decl.fields.foldLeft(Set.empty[Symbol.KindedTypeVarSym]) {
        case (acc, (_, field)) =>
          acc ++ field.tpe.typeVars.map(_.sym)
      }
      val mustBeUsed = if (decl.tparams.nonEmpty && decl.mod.isMutable) {
        // The struct is mutable: All type parameters except the region parameter must be used.
        decl.tparams.init
      } else {
        // The struct is immutable (or have 0 type parameters): All type parameters must be used.
        decl.tparams
      }
      val unusedTypeParams = mustBeUsed.filter { // the last tparam is implicitly used for the region
        tparam =>
          !usedTypeVars.contains(tparam.sym) &&
            !tparam.sym.isWild
      }
      result ++= unusedTypeParams.map(tparam => UnusedTypeParam(tparam.name, tparam.loc))
    }
    result.toList
  }

  /**
    * Checks for redundant type constraints in the given `root`.
    */
  private def checkRedundantTraitConstraints()(implicit root: Root, flix: Flix): List[RedundancyError] = {
    val defErrors = ParOps.parMap(root.defs.values)(defn => redundantTraitConstraints(defn.spec.declaredScheme.tconstrs))
    val classErrors = ParOps.parMap(root.traits.values)(trt => redundantTraitConstraints(trt.superTraits))
    val instErrors = ParOps.parMap(root.instances.values)(inst => redundantTraitConstraints(inst.tconstrs))
    val sigErrors = ParOps.parMap(root.sigs.values)(sig => redundantTraitConstraints(sig.spec.declaredScheme.tconstrs))

    (defErrors.flatten ++ classErrors.flatten ++ instErrors.flatten ++ sigErrors.flatten).toList
  }

  /**
    * Finds redundant trait constraints in `tconstrs`.
    */
  private def redundantTraitConstraints(tconstrs: List[TraitConstraint])(implicit root: Root): List[RedundancyError] = {
    for {
      (tconstr1, i1) <- tconstrs.zipWithIndex
      (tconstr2, i2) <- tconstrs.zipWithIndex
      // don't compare a constraint against itself
      if i1 != i2 && TraitEnvironment.entails(tconstr1, tconstr2, root.traitEnv)
    } yield RedundancyError.RedundantTraitConstraint(tconstr1, tconstr2, tconstr2.loc)
  }

  /**
    * Checks for unused symbols in the given definition and returns all used symbols.
    */
  private def visitDef(defn: Def)(implicit sctx: SharedContext, root: Root, flix: Flix): Used = {
    // Create fresh local context.
    implicit val lctx: LocalContext = LocalContext.mk()

    // Compute the used symbols inside the definition.
    val usedExp = visitExp(defn.exp, Env.empty ++ defn.spec.fparams.map(_.bnd.sym), RecursionContext.ofDef(defn.sym))

    val unusedFormalParams = findUnusedFormalParameters(defn.spec.fparams, usedExp)
    val unusedTypeParams = findUnusedTypeParameters(defn.spec)

    // Check for unused parameters and remove all variable symbols.
    val usedAll = (usedExp ++
      unusedFormalParams ++
      unusedTypeParams).copy(varSyms = Set.empty)

    // If the expression has no holes nor errors then we return usedAll.
    // Otherwise, we discard all unused variable errors.
    if (lctx.holeSyms.isEmpty && lctx.errorLocs.isEmpty)
      usedAll
    else
      usedAll.withoutUnusedVars
  }

  /**
    * Checks for unused symbols in the given signature and returns all used symbols.
    */
  private def visitSig(sig: Sig)(implicit sctx: SharedContext, root: Root, flix: Flix): Used = {
    // Create fresh local context.
    implicit val lctx: LocalContext = LocalContext.mk()

    // Compute the used symbols inside the signature.
    val usedExp = sig.exp match {
      case None => Used.empty
      case Some(exp) =>
        visitExp(exp, Env.empty ++ sig.spec.fparams.map(_.bnd.sym), RecursionContext.ofSig(sig.sym))
    }

    // Check for unused parameters and remove all variable symbols.
    val unusedFormalParams = sig.exp.toList.flatMap(_ => findUnusedFormalParameters(sig.spec.fparams, usedExp))
    val unusedTypeParams = findUnusedTypeParameters(sig.spec)

    val usedAll = (usedExp ++
      unusedFormalParams ++
      unusedTypeParams).copy(varSyms = Set.empty)

    // If the expression has no holes nor errors then we return usedAll.
    // Otherwise, we discard all unused variable errors.
    if (lctx.holeSyms.isEmpty && lctx.errorLocs.isEmpty)
      usedAll
    else
      usedAll.withoutUnusedVars
  }

  /**
    * Checks for unused symbols in the given val and returns all used symbols.
    */
  private def visitVal(vl: Val)(implicit sctx: SharedContext, root: Root, flix: Flix): Used = {
    // Create fresh local context.
    implicit val lctx: LocalContext = LocalContext.mk()

    // Compute the used symbols inside the val. A val has no formal or type parameters, so there is
    // nothing to seed the environment with, and nothing to report as an unused parameter.
    val usedExp = visitExp(vl.exp, Env.empty, RecursionContext.ofVal)

    // Remove all variable symbols.
    val usedAll = usedExp.copy(varSyms = Set.empty)

    // If the expression has no holes nor errors then we return usedAll.
    // Otherwise, we discard all unused variable errors.
    if (lctx.holeSyms.isEmpty && lctx.errorLocs.isEmpty)
      usedAll
    else
      usedAll.withoutUnusedVars
  }

  /**
    * Finds unused formal parameters.
    */
  private def findUnusedFormalParameters(fparams: Nel[FormalParam], used: Used): List[UnusedFormalParam] = {
    fparams.collect {
      case fparam if deadVarSym(fparam.bnd.sym, used) => UnusedFormalParam(fparam.bnd.sym)
    }
  }

  /**
    * Finds unused type parameters.
    */
  private def findUnusedTypeParameters(spec: Spec): List[UnusedTypeParamSignature] = spec match {
    case Spec(_, _, _, tparams, fparams, _, tpe, eff, tconstrs, econstrs) =>
      val tpes = fparams.toList.map(_.tpe) ::: tpe :: eff :: tconstrs.map(_.arg) ::: econstrs.map(_.tpe1) ::: econstrs.map(_.tpe2)
      val used = tpes.flatMap { t => t.typeVars.map(_.sym) }.toSet
      tparams.collect {
        case tparam if deadTypeVar(tparam.sym, used) => UnusedTypeParamSignature(tparam.name, tparam.loc)
      }
  }

  /**
    * Finds shadowed type parameters in traits.
    */
  private def findShadowedTraitTypeParams(traitt: Trait): Used = {
    val traitParam = traitt.tparam
    val traitParamName = traitParam.name.name
    val env = Env.empty + (traitParamName, traitParam.loc)
    traitt.sigs.flatMap(_.spec.tparams).foldLeft(Used.empty)({
      case (acc, tparam) => acc ++ shadowing(tparam.name.name, tparam.sym.isWild, tparam.name.loc, env)
    })
  }

  /**
    * Returns the symbols used in the given expression `e0` under the given environment `env0`.
    */
  private def visitExp(e0: Expr, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = e0 match {
    case Expr.Cst(_, _, _) => Used.empty

    case Expr.Var(sym, _, _) =>
      if (rc.vars.contains(sym)) {
        // A recursive use of sym does not count as a use.
        Used.empty
      } else {
        Used.of(sym)
      }

    case Expr.Val(symUse, _, _) =>
      sctx.valSyms.put(symUse.sym, ())
      Used.empty

    case Expr.Hole(sym, _, _, _, _) =>
      lctx.holeSyms += sym
      Used.empty

    case Expr.HoleWithExp(exp, _, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.OpenAs(_, exp, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.Use(_, alias, exp, _) =>
      // Check if the alias is shadowing
      val isWild = Wildness.mk(alias.name) match {
        case Wildness.NotWild => false
        case Wildness.Wild => true
        case Wildness.LabelledWild(_) => true
      }
      val shadowedName = shadowing(alias.name, isWild, alias.loc, env0)

      // Add the name to the environment
      val env = env0 + (alias.name -> alias.loc)

      // Visit the expression with the extended environment
      val innerUsed = visitExp(exp, env, rc)

      // TODO NS-REFACTOR check for unused syms
      innerUsed ++ shadowedName

    case Expr.Lambda(fparam, exp, _, _) =>
      // Extend the environment with the variable symbol.
      val env1 = env0 + fparam.bnd.sym

      // Visit the expression with the extended environment.
      val innerUsed = visitExp(exp, env1, rc)

      // Check if the formal parameter is shadowing.
      val shadowedVar = shadowing(fparam.bnd.sym.text, fparam.bnd.sym.isWild, fparam.bnd.sym.loc, env0)

      // Check if the lambda parameter symbol is dead.
      if (deadVarSym(fparam.bnd.sym, innerUsed))
        innerUsed ++ shadowedVar - fparam.bnd.sym + UnusedFormalParam(fparam.bnd.sym)
      else
        innerUsed ++ shadowedVar - fparam.bnd.sym

    case e: Expr.ApplyExpr => visitApplyExpr(e, env0, rc)

    case Expr.Unary(_, exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.Binary(_, exp1, exp2, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      us1 ++ us2

    case Expr.Let(Binder(sym, _), exp1, exp2, _, _, _) =>
      // Extend the environment with the variable symbol.
      val env1 = env0 + sym

      // Visit the two expressions one under the original environment and one under the extended environment.
      val innerUsed1 = visitExp(exp1, env0, rc)
      val innerUsed2 = visitExp(exp2, env1, rc)

      // Check for shadowing.
      val shadowedVar = shadowing(sym.text, sym.isWild, sym.loc, env0)

      // Check if the let-bound variable symbol is dead in exp2.
      if (deadVarSym(sym, innerUsed2))
        (innerUsed1 ++ innerUsed2 ++ shadowedVar) - sym + UnusedVarSym(sym)
      else
        (innerUsed1 ++ innerUsed2 ++ shadowedVar) - sym

    case Expr.LocalDef(_, Binder(sym, _), fparams, exp1, exp2, _, _, _) =>
      // Extend the environment with the variable symbol.
      val env1 = env0 + sym

      // Visit the two expressions under the extended environment.
      // Also add fparams to env1 in the first expression.
      // Add the variable to the recursion context only in the first expression.
      val innerUsed1 = visitExp(exp1, env1 ++ fparams.map(_.bnd.sym), rc.withVar(sym))
      val innerUsed2 = visitExp(exp2, env1, rc)
      val used = innerUsed1 ++ innerUsed2

      // Check for shadowing.
      // Check if the LocalDef variable symbol is dead in exp1 + exp2.
      val shadowedVar = shadowing(sym.text, sym.isWild, sym.loc, env0)
      val res1 = if (deadVarSym(sym, used))
        (used ++ shadowedVar) - sym + UnusedVarSym(sym)
      else
        (used ++ shadowedVar) - sym

      // Check if the fparams are dead in exp1
      val fparamVars = fparams.toList.map(_.bnd.sym)
      val shadowedFparamVars = fparamVars.map(s => shadowing(s.text, s.isWild, s.loc, env0))

      ListOps.zip(fparamVars, shadowedFparamVars).foldLeft(res1) {
        case (acc, (s, shadow)) if deadVarSym(s, innerUsed1) => (acc ++ shadow) - s + UnusedVarSym(s)
        case (acc, (s, shadow)) => (acc ++ shadow) - s
      }

    case Expr.Region(Binder(sym, _), _, exp, _, _, _) =>
      // Extend the environment with the variable symbol.
      val env1 = env0 + sym

      // Visit the expression under the extended environment.
      val innerUsed = visitExp(exp, env1, rc)

      // Check for shadowing.
      val shadowedVar = shadowing(sym.text, sym.isWild, sym.loc, env0)

      // Check if the let-bound variable symbol is dead in exp.
      if (deadVarSym(sym, innerUsed))
        (innerUsed ++ shadowedVar) - sym + UnusedVarSym(sym)
      else
        (innerUsed ++ shadowedVar) - sym

    case Expr.IfThenElse(exp1, exp2, exp3, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      val us3 = visitExp(exp3, env0, rc)
      us1 ++ us2 ++ us3

    case Expr.Stm(exps, exp, _, _, _) =>
      val us1 = exps.foldLeft(Used.empty)((acc, e) => acc ++ visitExp(e, env0, rc))
      val us2 = visitExp(exp, env0, rc)

      // Check for useless pure expressions.
      val useless = exps.filter(isUselessExpression).foldLeft(Used.empty)((acc, e) => acc + UselessExpression(e.loc))
      us1 ++ us2 ++ useless

    case Expr.Discard(exp, _, _) =>
      val us = visitExp(exp, env0, rc)

      if (isPure(exp))
        us + DiscardedPureExpression(exp.loc)
      else if (exp.tpe == Type.Unit)
        us + RedundantDiscard(exp.loc)
      else
        us

    case Expr.Match(exp, rules, _, _, _) =>
      // Visit the match expression.
      val usedMatch = visitExp(exp, env0, rc)

      // Visit each match rule.
      val usedRules = rules map {
        case MatchRule(pat, guard, body, _) =>
          // Compute the free variables in the pattern.
          val fvs = freeVars(pat)

          // Extend the environment with the free variables.
          val extendedEnv = env0 ++ fvs

          // Visit the pattern, guard and body.
          val usedPat = visitPat(pat)
          val usedGuard = guard.map(visitExp(_, extendedEnv, rc)).getOrElse(Used.empty)
          val usedBody = visitExp(body, extendedEnv, rc)
          val usedPatGuardAndBody = usedPat ++ usedGuard ++ usedBody

          // Check for unused variable symbols.
          val unusedVarSyms = findUnusedVarSyms(fvs, usedPatGuardAndBody)

          // Check for shadowed variable symbols.
          val shadowedVarSyms = findShadowedVarSyms(fvs, env0)

          // Combine everything together.
          (usedPatGuardAndBody -- fvs) ++ unusedVarSyms ++ shadowedVarSyms
      }

      usedMatch ++ usedRules.reduceLeft(_ ++ _)

    case Expr.RestrictableChoose(_, exp, rules, _, _, _) =>
      // Visit the match expression.
      val usedMatch = visitExp(exp, env0, rc)

      // Visit each match rule.
      val usedRules = rules map {
        case RestrictableChooseRule(pat, body) =>
          // Compute the free variables in the pattern.
          val fvs = freeVars(pat)

          // Extend the environment with the free variables.
          val extendedEnv = env0 ++ fvs

          // Visit the pattern, guard and body.
          val usedPat = Used.empty
          val usedBody = visitExp(body, extendedEnv, rc)
          val usedPatAndBody = usedPat ++ usedBody

          // Check for unused variable symbols.
          val unusedVarSyms = findUnusedVarSyms(fvs, usedPatAndBody)

          // Check for shadowed variable symbols.
          val shadowedVarSyms = findShadowedVarSyms(fvs, env0)

          // Combine everything together.
          (usedPatAndBody -- fvs) ++ unusedVarSyms ++ shadowedVarSyms
      }

      usedMatch ++ usedRules.reduceLeft(_ ++ _)

    case Expr.ExtMatch(exp, rules, _, _, _) =>
      val usedMatch = visitExp(exp, env0, rc)

      // Visit each match rule.
      val usedRules = rules.map {
        case ExtMatchRule(pat, exp1, _) =>
          // Compute the free variables in the pattern.
          val fvs = freeVars(pat)

          // Extend the environment with the free variables.
          val extendedEnv = env0 ++ fvs

          // Visit the body.
          val usedBody = visitExp(exp1, extendedEnv, rc)

          // Check for unused variable symbols.
          val unusedVarSyms = findUnusedVarSyms(fvs, usedBody)

          // Check for shadowed variable symbols.
          val shadowedVarSyms = findShadowedVarSyms(fvs, env0)

          // Combine everything together.
          (usedBody -- fvs) ++ unusedVarSyms ++ shadowedVarSyms
      }
      val tagPatterns = rules.collect {
        case ExtMatchRule(pat: ExtPattern.Tag, _, _) => pat
      }

      // We drop match rules until we find the first default rule (if it exists).
      val unreachableCases = rules.dropWhile {
        case ExtMatchRule(_: ExtPattern.Default, _, _) => false
        case _ => true
      } match {
        case Nil =>
          // No default case, so nothing unreachable
          List.empty
        case _ :: Nil =>
          // One default case, and it is the last one, so nothing is unreachable
          List.empty

        case defaultCase :: unreachableRules =>
          // One default case followed by 0 or more unreachable rules
          unreachableRules.map(rule => RedundancyError.UnreachableExtMatchCase(defaultCase.loc, rule.loc))
      }

      val duplicatePatterns: List[RedundancyError] =
        SeqOps.getDuplicates(tagPatterns, (pat: ExtPattern.Tag) => pat.label).map {
          case (pat1, pat2) =>
            RedundancyError.DuplicateExtPattern(pat1.label, pat1.label.loc, pat2.label.loc)
        }

      Used(Set.empty, duplicatePatterns.toSet ++ unreachableCases) ++ usedMatch ++ usedRules.reduceLeft(_ ++ _)

    case e: Expr.DataExpr => visitDataExpr(e, env0, rc)

    case Expr.Ascribe(exp, _, _, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.InstanceOf(exp, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.CheckedCast(cast, exp, tpe, _, loc) =>
      cast match {
        case CheckedCastType.TypeCast =>
          if (exp.tpe == tpe)
            visitExp(exp, env0, rc) + RedundantCheckedTypeCast(exp.tpe, loc)
          else
            visitExp(exp, env0, rc)
        case CheckedCastType.EffectCast =>
          visitExp(exp, env0, rc)
      }

    case Expr.UncheckedCast(exp, declaredType, declaredEff, tpe, eff, loc) =>
      val usedExp = visitExp(exp, env0, rc)
      val typeError = declaredType match {
        case Some(_) if exp.tpe == tpe => Used.empty + RedundantUncheckedTypeCast(exp.tpe, loc)
        case _ => Used.empty
      }
      val effError = declaredEff match {
        case Some(_) if exp.eff == eff => Used.empty + RedundantUncheckedEffectCast(exp.eff, loc)
        case _ => Used.empty
      }
      usedExp ++ typeError ++ effError

    case Expr.Unsafe(exp, runEff, _, _, _, loc) =>
      (runEff, exp.eff) match {
        case (Type.Pure, _) => visitExp(exp, env0, rc) + UselessUnsafe(loc)
        case (_, Type.Pure) => visitExp(exp, env0, rc) + RedundantUnsafe(runEff, loc)
        case _ => visitExp(exp, env0, rc)
      }

    case Expr.TryCatch(exp, rules, _, _, _) =>
      val usedExp = visitExp(exp, env0, rc)
      val usedRules = rules.foldLeft(Used.empty) {
        case (acc, CatchRule(bnd, _, body, _)) =>
          val usedBody = visitExp(body, env0, rc)
          if (deadVarSym(bnd.sym, usedBody))
            acc ++ usedBody + UnusedVarSym(bnd.sym)
          else
            acc ++ usedBody
      }
      usedExp ++ usedRules

    case Expr.Throw(exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.Handler(symUse, rules, _, _, _, _, _) =>
      sctx.effSyms.put(symUse.sym, ())
      rules.foldLeft(Used.empty) {
        case (acc, HandlerRule(_, fparams, body, _)) =>
          val syms = fparams.toList.map(_.bnd.sym)
          val shadowedFparamVars = syms.map(s => shadowing(s.text, s.isWild, s.loc, env0))
          val env1 = env0 ++ syms
          val usedBody = visitExp(body, env1, rc)
          ListOps.zip(syms, shadowedFparamVars).foldLeft(acc ++ usedBody) {
            case (acc1, (s, shadow)) =>
              if (deadVarSym(s, usedBody)) {
                acc1 ++ shadow + UnusedVarSym(s)
              } else {
                acc1 ++ shadow
              }
          }
      }

    case Expr.RunWith(exp1, exp2, _, _, _) =>
      visitExp(exp1, env0, rc) ++ visitExp(exp2, env0, rc)

    case e: Expr.JvmExpr => visitJvmExpr(e, env0, rc)

    case e: Expr.ChannelExpr => visitChannelExpr(e, env0, rc)

    case e: Expr.FixpointExpr => visitFixpointExpr(e, env0, rc)

    case Expr.Error(_, _, _) =>
      lctx.errorLocs += e0.loc
      Used.empty

  }

  /** Returns the symbols used in the application `e0` under the given environment `env0`. */
  private def visitApplyExpr(e0: Expr.ApplyExpr, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = e0 match {
    case Expr.ApplyClo(exp1, exp2, _, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      us1 ++ us2

    case Expr.ApplyDef(DefSymUse(sym, _), exps, _, _, _, _, _, _) =>
      // Recursive calls do not count as uses.
      if (!rc.defn.contains(sym)) {
        sctx.defSyms.put(sym, ())
      }
      visitExps(exps, env0, rc)

    case Expr.ApplyLocalDef(LocalDefSymUse(sym, _), exps, _, _, _, _, _) =>
      if (rc.vars.contains(sym)) {
        visitExps(exps, env0, rc)
      } else {
        Used.of(sym) ++ visitExps(exps, env0, rc)
      }

    case Expr.ApplyOp(opUse, exps, _, _, _, _) =>
      sctx.effSyms.put(opUse.sym.eff, ())
      visitExps(exps, env0, rc)

    case Expr.ApplySig(SigSymUse(sym, _), exps, _, _, _, _, _, _, _) =>
      // Recursive calls do not count as uses.
      if (!rc.sig.contains(sym)) {
        sctx.sigSyms.put(sym, ())
      }
      visitExps(exps, env0, rc)
  }

  /** Returns the symbols used in the data expression `e0` under the given environment `env0`: tags, tuples, records, arrays, structs, vectors and lazy values. */
  private def visitDataExpr(e0: Expr.DataExpr, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = e0 match {
    case Expr.Tag(CaseSymUse(sym, _), exps, _, _, _) =>
      val us = visitExps(exps, env0, rc)
      sctx.enumSyms.put(sym.enumSym, ())
      sctx.caseSyms.put(sym, ())
      us

    case Expr.RestrictableTag(_, exps, _, _, _) =>
      visitExps(exps, env0, rc)

    case Expr.ExtTag(_, exps, _, _, _) =>
      visitExps(exps, env0, rc)

    case Expr.Tuple(elms, _, _, _) =>
      visitExps(elms, env0, rc)

    case Expr.RecordSelect(exp, _, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.RecordExtend(_, value, rest, _, _, _) =>
      val us1 = visitExp(value, env0, rc)
      val us2 = visitExp(rest, env0, rc)
      us1 ++ us2

    case Expr.RecordRestrict(_, rest, _, _, _) =>
      visitExp(rest, env0, rc)

    case Expr.ArrayLit(exps, exp, _, _, _) =>
      visitExps(exps, env0, rc) ++ visitExp(exp, env0, rc)

    case Expr.ArrayNew(exp1, exp2, exp3, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      val us3 = visitExp(exp3, env0, rc)
      us1 ++ us2 ++ us3

    case Expr.ArrayLoad(base, index, _, _, _) =>
      val us1 = visitExp(base, env0, rc)
      val us2 = visitExp(index, env0, rc)
      us1 ++ us2

    case Expr.ArrayLength(base, _, _) =>
      visitExp(base, env0, rc)

    case Expr.ArrayStore(base, index, elm, _, _) =>
      val us1 = visitExp(base, env0, rc)
      val us2 = visitExp(index, env0, rc)
      val us3 = visitExp(elm, env0, rc)
      us1 ++ us2 ++ us3

    case Expr.ArraySlice(exp1, exp2, exp3, exp4, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      val us3 = visitExp(exp3, env0, rc)
      val us4 = visitExp(exp4, env0, rc)
      us1 ++ us2 ++ us3 ++ us4

    case Expr.StructNew(sym, fields, region, _, _, _) =>
      sctx.structSyms.put(sym, ())
      visitExps(fields.map { case (_, v) => v }, env0, rc) ++ region.map(visitExp(_, env0, rc)).getOrElse(Used.empty)

    case Expr.StructGet(e, field, _, _, _) =>
      sctx.structFieldSyms.put(field.sym, ())
      visitExp(e, env0, rc)

    case Expr.StructPut(e1, field, e2, _, _, _) =>
      sctx.structFieldSyms.put(field.sym, ())
      visitExp(e1, env0, rc) ++ visitExp(e2, env0, rc)

    case Expr.VectorLit(exps, _, _, _) =>
      visitExps(exps, env0, rc)

    case Expr.VectorLoad(exp1, exp2, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      us1 ++ us2

    case Expr.VectorLength(exp, _) =>
      visitExp(exp, env0, rc)

    case Expr.Lazy(exp, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.Force(exp, _, _, _) => visitExp(exp, env0, rc)
  }

  /** Returns the symbols used in the Java interop expression `e0` under the given environment `env0`. */
  private def visitJvmExpr(e0: Expr.JvmExpr, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = e0 match {
    case Expr.InvokeConstructor(_, args, _, _, _) =>
      visitExps(args, env0, rc)

    case Expr.InvokeSuperConstructor(_, args, _, _, _) =>
      visitExps(args, env0, rc)

    case Expr.InvokeMethod(_, exp, args, _, _, _) =>
      visitExp(exp, env0, rc) ++ visitExps(args, env0, rc)

    case Expr.InvokeSuperMethod(_, args, _, _, _) =>
      visitExps(args, env0, rc)

    case Expr.InvokeStaticMethod(_, args, _, _, _) =>
      visitExps(args, env0, rc)

    case Expr.GetField(_, exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.PutField(_, exp1, exp2, _, _, _) =>
      visitExp(exp1, env0, rc) ++ visitExp(exp2, env0, rc)

    case Expr.GetStaticField(_, _, _, _) =>
      Used.empty

    case Expr.PutStaticField(_, exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.NewObject(_, _, _, _, constructors, methods, _) =>
      val usedConstructors = constructors.foldLeft(Used.empty) {
        case (acc, JvmConstructor(exp, _, _, _)) =>
          acc ++ visitExp(exp, env0, rc)
      }
      val usedMethods = methods.foldLeft(Used.empty) {
        case (acc, JvmMethod(_, _, fparams, exp, _, _, _)) =>
          // Extend the environment with the formal parameter symbols
          val env1 = env0 ++ fparams.map(_.bnd.sym)
          val used = visitExp(exp, env1, rc)
          val unusedFParams = findUnusedFormalParameters(fparams, used)
          acc ++ used ++ unusedFParams
      }
      usedConstructors ++ usedMethods
  }

  /** Returns the symbols used in the channel or concurrency expression `e0` under the given environment `env0`. */
  private def visitChannelExpr(e0: Expr.ChannelExpr, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = e0 match {
    case Expr.NewChannel(exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.GetChannel(exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.PutChannel(exp1, exp2, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      us1 ++ us2

    case Expr.SelectChannel(rules, defaultOpt, _, _, _) =>
      val defaultUsed = defaultOpt match {
        case None => Used.empty
        case Some(default) => visitExp(default, env0, rc)
      }

      val rulesUsed = rules map {
        case SelectChannelRule(Binder(sym, _), chan, body, _) =>
          // Extend the environment with the symbol.
          val env1 = env0 + sym

          // Check for shadowing.
          val shadowedVar = shadowing(sym.text, sym.isWild, sym.loc, env0)

          // Visit the channel and body expressions.
          val chanUsed = visitExp(chan, env1, rc)
          val bodyUsed = visitExp(body, env1, rc)

          // Check if the variable symbol is dead in the body.
          if (deadVarSym(sym, bodyUsed))
            (chanUsed ++ bodyUsed ++ shadowedVar) - sym + UnusedVarSym(sym)
          else
            (chanUsed ++ bodyUsed ++ shadowedVar) - sym
      }

      rulesUsed.foldLeft(defaultUsed) {
        case (acc, used) => acc ++ used
      }

    case Expr.Spawn(exp1, exp2, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      us1 ++ us2

    case Expr.ParYield(frags, exp, _, _, _) =>
      val (used, env1, fvs) = visitParYieldFragments(frags, env0, rc)
      val usedYield = visitExp(exp, env1, rc)
      val unusedVarSyms = findUnusedVarSyms(fvs, usedYield)
      (usedYield -- fvs) ++ unusedVarSyms ++ used
  }

  /** Returns the symbols used in the Datalog expression `e0` under the given environment `env0`. */
  private def visitFixpointExpr(e0: Expr.FixpointExpr, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = e0 match {
    case Expr.FixpointConstraintSet(cs, _, _) =>
      cs.foldLeft(Used.empty) {
        case (used, con) => used ++ visitConstraint(con, env0, rc: RecursionContext)
      }

    case Expr.FixpointLambda(_, exp, _, _, _) =>
      visitExp(exp, env0, rc)

    case Expr.FixpointMerge(exp1, exp2, _, _, _) =>
      val us1 = visitExp(exp1, env0, rc)
      val us2 = visitExp(exp2, env0, rc)
      us1 ++ us2

    case Expr.FixpointQueryWithProvenance(exps, Head.Atom(_, _, terms, _, _), _, _, _, _) =>
      val us1 = visitExps(exps, env0, rc)
      val us2 = visitExps(terms, env0, rc)
      us1 ++ us2

    case Expr.FixpointSolveWithProject(exps, _, _, _, _, _) =>
      visitExps(exps, env0, rc)

    case Expr.FixpointQueryWithSelect(exps, queryExp, selects, from, where, _, _, _, _) =>
      val us1 = visitExps(exps, env0, rc)
      val us2 = visitExp(queryExp, env0, rc)
      val us3 = visitExps(selects, env0, rc)
      val us4 = from.foldLeft(Used.empty) {
        case (acc, b) => acc ++ visitBodyPred(b, env0, rc)
      }
      val us5 = visitExps(where, env0, rc)
      us1 ++ us2 ++ us3 ++ us4 ++ us5

    case Expr.FixpointInjectInto(exps, _, _, _, _) =>
      visitExps(exps, env0, rc)
  }

  /**
    * Visits the [[ParYieldFragment]]s `frags`.
    *
    * Returns a tuple of three entries:
    *   1. The used variables
    *   1. An updated environment with the free variables
    *   1. All the free variables.
    */
  private def visitParYieldFragments(frags: List[ParYieldFragment], env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): (Used, Env, Set[Symbol.VarSym]) = {
    frags.foldLeft((Used.empty, env0, Set.empty[Symbol.VarSym])) {
      case ((usedAcc, envAcc, fvsAcc), ParYieldFragment(p, e, _)) =>
        // Find free vars in pattern
        val fvs = freeVars(p)

        // Check that the free vars don't shadow any previous par yield vars or anything else
        val shadowedVars = findShadowedVarSyms(fvs, envAcc)

        // Extend env
        val extendedEnv = envAcc ++ fvs

        // Visit pattern
        val usedPat = visitPat(p)

        // Visit exp under env0 since each exp should be independent
        val usedExp = visitExp(e, env0, rc)

        // Combine everything
        val allUsed = usedAcc ++ usedPat ++ usedExp ++ shadowedVars

        (allUsed, extendedEnv, fvsAcc ++ fvs)
    }
  }

  /**
    * Returns the symbols that the free variables shadow in env0.
    */
  private def findShadowedVarSyms(freeVars: Set[Symbol.VarSym], env0: Env): Used = {
    freeVars.map(sym => shadowing(sym.text, sym.isWild, sym.loc, env0)).foldLeft(Used.empty)(_ ++ _)
  }

  /**
    * Returns the set of unused vars from `freeVars` in `usedSyms`.
    * I.e. if an element in `freeVars` is **not** used in `usedSyms` then
    * it is a member of the returned set.
    */
  private def findUnusedVarSyms(freeVars: Set[Symbol.VarSym], usedSyms: Used): Set[UnusedVarSym] = {
    freeVars.filter(sym => deadVarSym(sym, usedSyms)).map(UnusedVarSym.apply)
  }

  /**
    * Returns the symbols used in the given list of expressions `es` under the given environment `env0`.
    */
  private def visitExps(es: List[Expr], env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used =
    es.foldLeft(Used.empty) {
      case (acc, exp) => acc ++ visitExp(exp, env0, rc)
    }

  /**
    * Returns the symbols used in the given pattern `pat`.
    */
  private def visitPat(pat0: Pattern)(implicit sctx: SharedContext): Used = pat0 match {
    case Pattern.Wild(_, _) => Used.empty
    case Pattern.Var(_, _, _) => Used.empty
    case Pattern.Cst(_, _, _) => Used.empty
    case Pattern.Tag(CaseSymUse(sym, _), _, _, _) =>
      sctx.enumSyms.put(sym.enumSym, ())
      sctx.caseSyms.put(sym, ())
      Used.empty
    case Pattern.Tuple(elms, _, _) => visitPats(elms)
    case Pattern.Record(pats, pat, _, _) =>
      visitPats(pats.map(_.pat)) ++ visitPat(pat)
    case Pattern.Error(_, _) => Used.empty
  }

  /**
    * Returns the symbols used in the given list of pattern `ps`.
    */
  private def visitPats(ps: Iterable[Pattern])(implicit sctx: SharedContext): Used = ps.foldLeft(Used.empty) {
    case (acc, pat) => acc ++ visitPat(pat)
  }

  /**
    * Returns the symbols used in the given constraint `c0` under the given environment `env0`.
    */
  private def visitConstraint(c0: Constraint, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = {
    val head = visitHeadPred(c0.head, env0, rc: RecursionContext)
    val body = c0.body.foldLeft(Used.empty) {
      case (acc, b) => acc ++ visitBodyPred(b, env0, rc: RecursionContext)
    }
    val total = head ++ body

    total -- c0.cparams.map(_.bnd.sym)
  }

  /**
    * Returns the symbols used in the given head predicate `h0` under the given environment `env0`.
    */
  private def visitHeadPred(h0: Predicate.Head, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = h0 match {
    case Head.Atom(_, _, terms, _, _) =>
      visitExps(terms, env0, rc)
  }

  /**
    * Returns the symbols used in the given body predicate `h0` under the given environment `env0`.
    */
  private def visitBodyPred(b0: Predicate.Body, env0: Env, rc: RecursionContext)(implicit lctx: LocalContext, sctx: SharedContext, root: Root, flix: Flix): Used = b0 match {
    case Body.Atom(_, _, _, _, terms, _, _) =>
      terms.foldLeft(Used.empty) {
        case (acc, term) => acc ++ Used.of(freeVars(term))
      }

    case Body.Functional(outBnds, exp, _) =>
      outBnds.foldLeft(visitExp(exp, env0, rc: RecursionContext)) {
        case (acc, bnd) => acc ++ Used.of(bnd.sym)
      }

    case Body.Guard(exp, _) =>
      visitExp(exp, env0, rc)

  }

  /**
    * Returns true if the expression is pure.
    */
  private def isPure(exp: Expr): Boolean =
    exp.eff == Type.Pure

  /**
    * Returns true if the expression is pure.
    */
  private def isUselessExpression(exp: Expr): Boolean =
    isPure(exp)

  /**
    * Returns true if the expression is a hole.
    */
  private def isHole(exp: Expr): Boolean = exp match {
    case Expr.Hole(_, _, _, _, _) => true
    case Expr.HoleWithExp(_, _, _, _, _) => true
    case _ => false
  }

  /**
    * Returns the free variables in the pattern `p0`.
    */
  private def freeVars(p0: Pattern): Set[Symbol.VarSym] = p0 match {
    case Pattern.Wild(_, _) => Set.empty
    case Pattern.Var(Binder(sym, _), _, _) => Set(sym)
    case Pattern.Cst(_, _, _) => Set.empty
    case Pattern.Tag(_, pats, _, _) => pats.foldLeft(Set.empty[Symbol.VarSym]) {
      case (acc, pat) => acc ++ freeVars(pat)
    }
    case Pattern.Tuple(pats, _, _) => pats.foldLeft(Set.empty[Symbol.VarSym]) {
      case (acc, pat) => acc ++ freeVars(pat)
    }
    case Pattern.Record(pats, pat, _, _) =>
      val patsVal = pats.foldLeft(Set.empty[Symbol.VarSym]) {
        case (acc, rfp) => acc ++ freeVars(rfp.pat)
      }
      val patVal = freeVars(pat)
      patsVal ++ patVal
    case Pattern.Error(_, _) => Set.empty
  }

  /**
    * Returns the free variables in the restrictable pattern `p`.
    */
  private def freeVars(p: RestrictableChoosePattern): Set[Symbol.VarSym] = p match {
    case RestrictableChoosePattern.Tag(_, pat, _, _) => pat.flatMap(freeVars).toSet
    case RestrictableChoosePattern.Error(_, _) => Set.empty
  }

  /**
    * Returns the free variables in the VarOrWild.
    */
  private def freeVars(v: RestrictableChoosePattern.VarOrWild): Option[Symbol.VarSym] = v match {
    case RestrictableChoosePattern.Wild(_, _) => None
    case RestrictableChoosePattern.Var(Binder(sym, _), _, _) => Some(sym)
    case RestrictableChoosePattern.Error(_, _) => None
  }

  /**
    * Returns the free variables in the ext pattern `pat0`.
    */
  private def freeVars(pat0: ExtPattern): Set[Symbol.VarSym] = pat0 match {
    case ExtPattern.Default(_) => Set.empty
    case ExtPattern.Tag(_, pats, _) => pats.toSet.flatMap((v: ExtTagPattern) => freeVars(v))
    case ExtPattern.Error(_) => Set.empty
  }

  /**
    * Returns the free variables in the ext pattern `pat0`.
    */
  private def freeVars(pat0: ExtTagPattern): Set[Symbol.VarSym] = pat0 match {
    case ExtTagPattern.Wild(_, _) => Set.empty
    case ExtTagPattern.Var(Binder(sym, _), _, _) => Set(sym)
    case ExtTagPattern.Unit(_, _) => Set.empty
    case ExtTagPattern.Error(_, _) => Set.empty
  }

  /**
    * Checks whether the given `name` shadows another name in the environment `env`.
    *
    * A wildcard shadows nothing.
    */
  private def shadowing(name: String, isWild: Boolean, loc: SourceLocation, env: Env): Used =
    env.names.get(name) match {
      case None =>
        Used.empty
      case Some(shadowed) =>
        if (isWild)
          Used.empty
        else
          Used.empty +
            ShadowedName(name, shadowing = loc, shadowed = shadowed) +
            ShadowingName(name, shadowing = loc, shadowed = shadowed)
    }

  /**
    * Returns a [[RedundantUnusedAnnotation]] error for every `@Unused` annotation in `ann`.
    *
    * Called for a declaration named `name` that is not reported as unused without the annotation.
    */
  private def redundantUnusedAnnotations(name: String, ann: Annotations): List[RedundancyError] = {
    ann.annotations.collect {
      case Annotation.Unused(loc) => RedundantUnusedAnnotation(name, loc)
    }
  }

  /**
    * Returns `true` if the given definition `decl` is unused according to `used`.
    *
    * A lowering target is never unused: the calls to it are introduced by the compiler after this phase.
    */
  private def deadDef(decl: Def)(implicit sctx: SharedContext, root: Root): Boolean =
    !decl.spec.ann.isCompileTest &&
      !TypedAstOps.isEntryPoint(decl) &&
      !decl.spec.mod.isPublic &&
      !decl.spec.ann.isDefaultHandler &&
      !decl.spec.ann.isLoweringTargetChannel &&
      !decl.spec.ann.isLoweringTargetDatalog &&
      !decl.sym.name.startsWith("_") &&
      !sctx.defSyms.containsKey(decl.sym)

  /**
    * Returns `true` if the given val `decl` is unused according to `used`.
    */
  private def deadVal(decl: Val)(implicit sctx: SharedContext): Boolean =
    !decl.mod.isPublic &&
      !decl.sym.name.startsWith("_") &&
      !sctx.valSyms.containsKey(decl.sym)

  /**
    * Returns `true` if the given definition `decl` is unused according to `used`.
    */
  private def deadEffect(decl: Effect)(implicit ctx: SharedContext): Boolean =
    !decl.mod.isPublic &&
      !decl.sym.name.startsWith("_") &&
      !ctx.effSyms.containsKey(decl.sym)

  /**
    * Returns `true` if the given `enm` is unused according to `used`.
    */
  private def deadEnum(enm: Enum)(implicit sctx: SharedContext): Boolean =
    !enm.sym.name.startsWith("_") &&
      !enm.mod.isPublic &&
      !sctx.enumSyms.containsKey(enm.sym)

  /**
    * Returns `true` if the given `struct` is unused according to `used`.
    */
  private def deadStruct(struct: Struct)(implicit sctx: SharedContext): Boolean =
    !struct.sym.name.startsWith("_") &&
      !struct.mod.isPublic &&
      !sctx.structSyms.containsKey(struct.sym)

  /**
    * Returns `true` if the given `tag` of the given `enm` is unused according to `used`.
    */
  private def deadTag(enm: Enum, tag: Symbol.CaseSym)(implicit ctx: SharedContext): Boolean =
    !enm.sym.name.startsWith("_") &&
      !enm.mod.isPublic &&
      !tag.name.startsWith("_") &&
      !ctx.caseSyms.containsKey(tag)

  /**
    * Returns `true` if the type variable `tvar` is unused according to the argument `used`.
    */
  private def deadTypeVar(tvar: Symbol.KindedTypeVarSym, used: Set[Symbol.KindedTypeVarSym]): Boolean = {
    !tvar.isWild &&
      !used.contains(tvar)
  }

  /**
    * Returns `true` if the local variable `tvar` is unused according to the argument `used`.
    */
  private def deadVarSym(sym: Symbol.VarSym, used: Used): Boolean =
    !sym.isWild &&
      !used.varSyms.contains(sym)

  /**
    * Companion object for the [[Env]] class.
    */
  private object Env {
    /**
      * Represents the empty environment.
      */
    val empty: Env = Env(Map.empty)
  }

  /**
    * Represents a name environment.
    */
  private case class Env(names: Map[String, SourceLocation]) {
    /**
      * Updates `this` environment with a new variable symbol `sym`.
      */
    def +(sym: Symbol.VarSym): Env = {
      copy(names = names + (sym.text -> sym.loc))
    }

    /**
      * Updates `this` environment with a set of new variable symbols `varSyms`.
      */
    def ++(vs: Iterable[Symbol.VarSym]): Env = vs.foldLeft(this) {
      case (acc, sym) => acc + sym
    }

    /**
      * Updates `this` environment with a new `name`.
      */
    def +(nameAndLoc: (String, SourceLocation)): Env = {
      copy(names = names + nameAndLoc)
    }
  }

  /**
    * Companion object for the [[Used]] class.
    */
  private object Used {

    /**
      * Represents the empty set of used symbols.
      */
    val empty: Used = Used(Set.empty, Set.empty)

    /**
      * Returns an object where the given variable symbol `sym` is marked as used.
      */
    def of(sym: Symbol.VarSym): Used = empty.copy(varSyms = Set(sym))

    /**
      * Returns an object where the given variable symbols `syms` are marked as used.
      */
    def of(syms: Set[Symbol.VarSym]): Used = empty.copy(varSyms = syms)

  }

  /**
    * A representation of used symbols.
    */
  private case class Used(varSyms: Set[Symbol.VarSym], errors: Set[RedundancyError]) {

    /**
      * Merges `this` and `that` where one of the two branches is executed
      */
    def ++(that: Used): Used =
      if (this eq that) {
        this
      } else if (this eq Used.empty) {
        that
      } else if (that eq Used.empty) {
        this
      } else {
        Used(
          this.varSyms ++ that.varSyms,
          this.errors ++ that.errors
        )
      }

    /**
      * Adds the given redundancy error `e` to `this` object.
      */
    def +(e: RedundancyError): Used = copy(errors = errors + e)

    /**
      * Adds the given traversable of redundancy errors `es` to `this` object.
      */
    def ++(es: Iterable[RedundancyError]): Used =
      if (es.isEmpty) this else copy(errors = errors ++ es)

    /**
      * Marks the given variable symbol `sym` as used.
      */
    def -(sym: Symbol.VarSym): Used = copy(varSyms = varSyms - sym)

    /**
      * Marks all the given variable symbols `syms` as used.
      */
    def --(syms: Iterable[Symbol.VarSym]): Used =
      if (syms.isEmpty)
        this
      else
        copy(varSyms = varSyms -- syms)

    /**
      * Returns `this` without any unused variable errors.
      */
    def withoutUnusedVars: Used = copy(errors = errors.filter {
      case _: RedundancyError.UnusedFormalParam => false
      case _: RedundancyError.UnusedVarSym => false
      case _ => true
    })

  }

  /**
    * Companion object for [[LocalContext]].
    */
  private object LocalContext {
    def mk(): LocalContext = new LocalContext(mutable.Set.empty, mutable.Set.empty)
  }

  /**
    * A local non-shared context. Does not need to be thread-safe.
    *
    * @param holeSyms  the hole symbols in the def or sig.
    * @param errorLocs the source locations of the error expressions.
    */
  private case class LocalContext(holeSyms: mutable.Set[Symbol.HoleSym], errorLocs: mutable.Set[SourceLocation])

  /**
    * Companion object for [[SharedContext]]
    */
  private object SharedContext {
    /**
      * Returns a fresh shared context.
      */
    def mk(): SharedContext = new SharedContext(
      new ConcurrentHashMap(),
      new ConcurrentHashMap(),
      new ConcurrentHashMap(),
      new ConcurrentHashMap(),
      new ConcurrentHashMap(),
      new ConcurrentHashMap(),
      new ConcurrentHashMap(),
      new ConcurrentHashMap())
  }

  /**
    * A global shared context. Must be thread-safe.
    *
    * @param defSyms  the def symbols used anywhere in the program.
    * @param valSyms  the val symbols used anywhere in the program.
    * @param sigSyms  the sig symbols used anywhere in the program.
    * @param effSyms  the eff symbols used anywhere in the program.
    * @param enumSyms the enum symbols used anywhere in the program.
    * @param caseSyms the case symbols used anywhere in the program.
    */
  private case class SharedContext(defSyms: ConcurrentHashMap[Symbol.DefnSym, Unit],
                                   valSyms: ConcurrentHashMap[Symbol.ValSym, Unit],
                                   sigSyms: ConcurrentHashMap[Symbol.SigSym, Unit],
                                   effSyms: ConcurrentHashMap[Symbol.EffSym, Unit],
                                   structSyms: ConcurrentHashMap[Symbol.StructSym, Unit],
                                   structFieldSyms: ConcurrentHashMap[Symbol.StructFieldSym, Unit],
                                   enumSyms: ConcurrentHashMap[Symbol.EnumSym, Unit],
                                   caseSyms: ConcurrentHashMap[Symbol.CaseSym, Unit])

  /**
    * Companion object for [[RecursionContext]].
    */
  private object RecursionContext {
    /**
      * Initializes a context under the given definition.
      */
    def ofDef(defn: Symbol.DefnSym): RecursionContext = RecursionContext(defn = Some(defn), sig = None, vars = Set.empty)

    /**
      * Initializes a context under the given signature.
      */
    def ofSig(sig: Symbol.SigSym): RecursionContext = RecursionContext(defn = None, sig = Some(sig), vars = Set.empty)

    /**
      * Initializes a context under a val. A val cannot be recursive, so there is no enclosing
      * symbol whose uses must be discounted.
      */
    def ofVal: RecursionContext = RecursionContext(defn = None, sig = None, vars = Set.empty)
  }

  /**
    * Tracks the context of the explored expression, recalling the definition, signature,
    * or recursive variable under which it is defined.
    */
  private case class RecursionContext(defn: Option[Symbol.DefnSym], sig: Option[Symbol.SigSym], vars: Set[Symbol.VarSym]) {
    /**
      * Adds the given variable to the context.
      */
    def withVar(v: Symbol.VarSym): RecursionContext = this.copy(vars = this.vars + v)
  }
}
