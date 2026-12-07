/*
 * Copyright 2015-2023 Magnus Madsen, Matthew Lutze
 * Copyright 2024 Alexander Dybdahl Troelsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.typer

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.KindedAst.{Expr, ExtPattern, ExtTagPattern}
import ca.uwaterloo.flix.language.ast.jvm.JavaField
import ca.uwaterloo.flix.language.ast.shared.{CheckedCastType, RegionScope, VarText}
import ca.uwaterloo.flix.language.ast.{InferredAst, Kind, KindedAst, Name, Scheme, SemanticOp, SourceLocation, Symbol, Type, TypeConstructor}
import ca.uwaterloo.flix.language.phase.typer.jvm.JavaTypes
import ca.uwaterloo.flix.language.phase.unification.Substitution
import ca.uwaterloo.flix.util.collection.{ListOps, Nel}
import ca.uwaterloo.flix.util.InternalCompilerException

import scala.annotation.tailrec


/**
  * This phase generates a list of type constraints, which include
  *   - equality constraints `tpe1 ~ tpe2`
  *   - trait constraints `C[tpe1]`
  *   - purification constraints `eff1 ~ eff2[sym ↦ Pure]`
  *
  * We gather constraints as we traverse each def.
  * Constraints are later resolved in ConstraintResolution.
  */
object ConstraintGen {

  /**
    * Generates constraints for the given expression `exp0`, adding them to the type context `c`.
    *
    * Returns the expression annotated with its type and effect.
    *
    * The annotated types and effects, on the returned node and on every node below it, are generally
    * not fully resolved: they may be, or may contain, type variables. That is the point of inference:
    * this function only records the constraints on those variables in `c`, and it is the constraint
    * solver that later determines what they stand for. The tree is then reconstructed with the solution.
    */
  def visitExp(exp0: KindedAst.Expr)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.Expr = {
    implicit val scope: RegionScope = c.getScope
    exp0 match {
      case Expr.Var(sym, loc) =>
        val resTpe = sym.tvar
        InferredAst.Expr.Var(sym, resTpe, loc)

      case Expr.Val(_, _, loc) =>
        // Not yet implemented: real constraint generation for val references is deferred to a
        // follow-up PR (this PR only adds the `TypedAst`/`InferredAst` plumbing, per review).
        throw InternalCompilerException("val type-checking is not yet implemented", loc)

      case Expr.Hole(sym, scp, loc) =>
        val tvar = freshVar(Kind.Star, loc)
        val evar = freshVar(Kind.Eff, loc)
        val resTpe = tvar
        val resEff = evar
        InferredAst.Expr.Hole(sym, scp, resTpe, resEff, loc)

      case Expr.HoleWithExp(exp, scp, loc) =>
        // We ignore exp's type and allow the hole to have any type.
        // The effect of the hole may be any effect that includes the effect of exp.
        val tvar = freshVar(Kind.Star, loc)
        val evar = freshVar(Kind.Eff, loc)
        val e = visitExp(exp)
        c.subEff(e.eff, evar, loc)
        val resTpe = tvar
        val resEff = evar
        InferredAst.Expr.HoleWithExp(e, scp, resTpe, resEff, loc)

      case e: Expr.OpenAs => RestrictableChooseConstraintGen.visitOpenAs(e)

      case Expr.Use(sym, alias, exp, loc) =>
        val e = visitExp(exp)
        InferredAst.Expr.Use(sym, alias, e, loc)

      case Expr.Cst(cst, loc) =>
        val resTpe = Type.constantType(cst)
        InferredAst.Expr.Cst(cst, resTpe, loc)

      case e: Expr.ApplyExpr => visitApplyExpr(e)

      case Expr.Lambda(fparam, exp, loc) =>
        c.unifyType(fparam.sym.tvar, fparam.tpe, loc)
        val e = visitExp(exp)
        // Sub-effecting: the lambda is given a fresh effect variable with the effect of its body as a lower bound.
        // Hence the lambda can be used where a larger effect is expected, e.g. a pure lambda where IO is required.
        // A lambda whose body is itself a lambda has the exact effect Pure: the bound Pure ⊑ x would hold trivially
        // and a curried lambda would otherwise introduce a useless effect variable for every inner lambda.
        val bound = if (isCurriedLambdaBody(exp)) EffectBound.Exact else EffectBound.Upper
        val eff = mkBoundedEff(bound, e.eff, loc)
        val fp = visitFormalParam(fparam)
        val resTpe = Type.mkArrowWithEffect(fparam.tpe, eff, e.tpe, loc)
        InferredAst.Expr.Lambda(fp, e, resTpe, loc)

      case KindedAst.Expr.Unary(sop, exp, loc) => visitUnary(sop, exp, loc)

      case KindedAst.Expr.Binary(sop, exp1, exp2, loc) => visitBinary(sop, exp1, exp2, loc)

      case Expr.IfThenElse(exp1, exp2, exp3, loc) =>
        val e1 = visitExp(exp1)
        val e2 = visitExp(exp2)
        val e3 = visitExp(exp3)
        c.expectType(expected = Type.Bool, actual = e1.tpe, exp1.loc)
        c.unifyType(e2.tpe, e3.tpe, loc)
        val resTpe = e3.tpe
        val resEff = Type.mkUnion(e1.eff, e2.eff, e3.eff, loc)
        InferredAst.Expr.IfThenElse(e1, e2, e3, resTpe, resEff, loc)

      case Expr.Stm(exps, exp, loc) =>
        val es = exps.map(visitExp)
        val tpes = es.map(_.tpe)
        val effs = es.map(_.eff)
        val e2 = visitExp(exp)

        // JVM invocations may return non-Unit; don't require Unit for those.
        exps.zip(tpes).foreach { case (e, tpe1) =>
          if (!isJvmInvoke(e)) {
            c.expectStmt(actual = tpe1, e.loc)
          }
        }

        val resTpe = e2.tpe
        val resEff = Type.mkUnion(e2.eff, effs, loc)
        InferredAst.Expr.Stm(es, e2, resTpe, resEff, loc)

      case Expr.Discard(exp, loc) =>
        val e = visitExp(exp)
        val resEff = e.eff
        InferredAst.Expr.Discard(e, resEff, loc)

      case Expr.Let(sym, exp1, exp2, loc) =>
        val e1 = visitExp(exp1)
        c.unifyType(sym.tvar, e1.tpe, exp1.loc)
        val e2 = visitExp(exp2)
        val bnd = InferredAst.Binder(sym, e1.tpe)
        val resTpe = e2.tpe
        val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
        InferredAst.Expr.Let(bnd, e1, e2, resTpe, resEff, loc)

      case Expr.LocalDef(ann, sym, fparams, exp1, exp2, loc) =>
        val e1 = visitExp(exp1)
        fparams.foreach(fp => c.unifyType(fp.sym.tvar, fp.tpe, loc))
        // Sub-effecting: the local def is given a fresh effect variable with the effect of its body as a lower bound.
        // Hence the local def can be used where a larger effect is expected, e.g. a pure def where IO is required.
        // A recursive call has the effect of the local def itself, so the effect variable may occur in its own bound.
        val defEff = mkBoundedEff(EffectBound.Upper, e1.eff, loc)
        val defTpe = Type.mkUncurriedArrowWithEffect(fparams.map(_.tpe), defEff, e1.tpe, sym.loc)
        c.unifyType(sym.tvar, defTpe, sym.loc)
        val e2 = visitExp(exp2)
        val bnd = InferredAst.Binder(sym, defTpe)
        val fps = fparams.map(visitFormalParam)
        val resTpe = e2.tpe
        val resEff = e2.eff
        InferredAst.Expr.LocalDef(ann, bnd, fps, e1, e2, resTpe, resEff, loc)

      case Expr.Region(sym, regSym, exp, loc) =>
        // We must visit exp INSIDE the region
        // (i.e. between `enter` and `exit`)
        // because we need to resolve local constraints
        // BEFORE purifying the region as we exit,
        // and we need to be sure that we don't "learn" anything
        // about the outside of the region while inside.
        //
        // We must unify sym.tvar and the region var INSIDE the region
        // because we need to ensure that references to the region are
        // resolved BEFORE purifying the region as we exit.
        val tvar = freshVar(Kind.Star, loc)
        val evar = freshVar(Kind.Eff, loc)
        c.enterRegion(regSym)
        c.unifyType(sym.tvar, Type.mkRegionToStar(Type.mkRegion(regSym, loc), loc), loc)
        val e = visitExp(exp)
        c.unifyType(tvar, e.tpe, loc)
        c.exitRegion(evar, e.eff, loc)
        val bnd = InferredAst.Binder(sym, evar)
        val resTpe = tvar
        val resEff = evar
        InferredAst.Expr.Region(bnd, regSym, e, resTpe, resEff, loc)

      case Expr.Match(exp, rules, loc) =>
        val e = visitExp(exp)
        val rs = rules.map(visitMatchRule)
        val patTpes = rs.map(_.pat.tpe)
        val tpes = rs.map(_.exp.tpe)
        val effs = rs.map(_.exp.eff)
        c.unifyAllTypes(e.tpe :: patTpes, loc)
        c.unifyAllTypes(tpes, loc)
        val resTpe = tpes.headOption.getOrElse(freshVar(Kind.Star, loc))
        val resEff = Type.mkUnion(e.eff, effs, loc)
        InferredAst.Expr.Match(e, rs, resTpe, resEff, loc)

      case e: Expr.RestrictableChoose => RestrictableChooseConstraintGen.visitRestrictableChoose(e)

      case Expr.ExtMatch(exp, rules, loc) =>
        // Note that x_i_m mean last variable term `x` of tag `i`. Think of `m` as shorthand for `max` or `last`.
        // Thus, it may be the case that `|x_i_1, ..., x_i_m| != |x_j_1, ..., x_j_m|` but equality may occur.
        // This also means `t_i_k != t_j_k` can happen and that equality can also occur.
        //
        // Gamma |- x_i_j : t_i_j
        // Gamma, x_i_1 : t_i_1, ..., x_i_m : t_i_m |- exp_i : t // This is the result type
        // Gamma |- exp_0 : #| Tag_1(t_1_1, ..., t_1_m), ..., Tag_n(t_n_1, ..., t_n_m) |#
        // ef = Union(effs(exp_0), effs(exp_1), ..., effs(exp_n))
        // -----------------------------------------------
        // Gamma |- ematch exp_0 {
        //              case Tag_1(x_1_1, ..., x_1_m) => exp_1
        //              ...
        //              case Tag_n(x_n_1, ..., x_n_m) => exp_n
        //           } : t \ ef
        //
        // Lastly, if `case _ => exp_default` occurs (or an error pattern), then
        //   Gamma |- exp_default : t                // This is just a special case of the second rule from the top.
        // and the type of exp_0 is updated to have a fresh row variable, i.e., for fresh variable `r`:
        //   Gamma |- exp_0 : #| Tag_1(t_1_1, ..., t_1_m), ..., Tag_n(t_n_1, ..., t_n_m) | r |#
        //
        val e = visitExp(exp)
        val (rs, patTypes) = rules.map(visitExtMatchRule).unzip
        val ruleBodyTypes = rs.map(_.exp.tpe)
        val ruleBodyEffs = rs.map(_.exp.eff)
        val tagPatTypes = patTypes.collect { case Left(tag) => tag }
        val defaultPatternTvars = patTypes.collect { case Right(tvar) => tvar }.map { tvar => Type.mkExtensible(tvar, tvar.loc) }
        val defaultSchemaRow = // Note: An empty list of patterns cannot occur and errors are treated as default cases.
          if (defaultPatternTvars.isEmpty) // Implies that Tag pattern is present
            Type.mkSchemaRowEmpty(loc.asSynthetic)
          else
            freshVar(Kind.SchemaRow, loc.asSynthetic)
        val expectedRowType =
          if (tagPatTypes.isEmpty) // Implies that error or default case is present
            freshVar(Kind.SchemaRow, loc.asSynthetic)
          else
            tagPatTypes
              .foldRight(defaultSchemaRow) {
                case ((pred, tpes), acc) =>
                  val relation = Type.mkRelation(tpes, pred.loc.asSynthetic)
                  Type.mkSchemaRowExtend(pred, relation, acc, pred.loc.asSynthetic)
              }
        val expectedExtensibleType = Type.mkExtensible(expectedRowType, loc.asSynthetic)
        c.unifyAllTypes(e.tpe :: expectedExtensibleType :: defaultPatternTvars, loc)
        c.unifyAllTypes(ruleBodyTypes, loc)
        val resTpe = ruleBodyTypes.head // Note: We are guaranteed to have one rule.
        val resEff = Type.mkUnion(e.eff, ruleBodyEffs, loc)
        InferredAst.Expr.ExtMatch(e, rs, resTpe, resEff, loc)

      case e: Expr.DataExpr => visitDataExpr(e)

      case Expr.Ascribe(exp, expectedTpe, expectedEff, loc) =>
        // An ascribe expression is sound; the type system checks that the declared type matches the inferred type.
        val e = visitExp(exp)
        expectedTpe.foreach { tpe => c.expectType(expected = tpe, actual = e.tpe, loc) }
        expectedEff.foreach { eff => c.expectType(expected = eff, actual = e.eff, loc) }
        val resTpe = e.tpe
        val resEff = e.eff
        InferredAst.Expr.Ascribe(e, expectedTpe, expectedEff, resTpe, resEff, loc)

      case Expr.InstanceOf(exp, clazz, loc) =>
        val e = visitExp(exp)
        InferredAst.Expr.InstanceOf(e, clazz, loc)

      case Expr.CheckedCast(cast, exp, loc) =>
        // A cast expression is sound; the type system ensures the declared type is correct.
        cast match {
          case CheckedCastType.TypeCast =>
            // We replace the type with a fresh variable to allow any type.
            // The validity of this cast is checked in the Safety phase.
            val e = visitExp(exp)
            val resTpe = Type.freshVar(Kind.Star, loc)
            val resEff = e.eff
            InferredAst.Expr.CheckedCast(cast, e, resTpe, resEff, loc)

          case CheckedCastType.EffectCast =>
            // A checked effect cast is an explicit use of subeffecting: the effect of the cast may
            // be any effect that includes the effect of exp.
            val e = visitExp(exp)
            val evar = Type.freshVar(Kind.Eff, loc)
            c.subEff(e.eff, evar, loc)
            val resTpe = e.tpe
            val resEff = evar
            InferredAst.Expr.CheckedCast(cast, e, resTpe, resEff, loc)
        }

      case Expr.UncheckedCast(exp, declaredTpe, declaredEff, loc) =>
        // An unchecked cast expression is unsound; the type system assumes the declared type and effect are correct.
        val e = visitExp(exp)
        val resTpe = declaredTpe.getOrElse(e.tpe)
        val resEff = declaredEff.getOrElse(e.eff)
        InferredAst.Expr.UncheckedCast(e, declaredTpe, declaredEff, resTpe, resEff, loc)

      case Expr.Unsafe(exp, eff0, asEff0, loc) =>
        val e = visitExp(exp)
        val resTpe = e.tpe
        val resEff = Type.mkUnion(Type.mkDifference(e.eff, eff0, loc), asEff0.getOrElse(Type.Pure), loc)
        InferredAst.Expr.Unsafe(e, eff0, asEff0, resTpe, resEff, loc)

      case Expr.TryCatch(exp, rules, loc) =>
        val e = visitExp(exp)
        val rs = rules.map(visitCatchRule)
        val tpes = rs.map(_.exp.tpe)
        val effs = rs.map(_.exp.eff)
        c.unifyAllTypes(tpes, loc)
        val ruleTpe = tpes.headOption.getOrElse(freshVar(Kind.Star, loc))
        c.unifyType(e.tpe, ruleTpe, loc)
        val resTpe = e.tpe
        val resEff = Type.mkUnion(e.eff, effs, loc)
        InferredAst.Expr.TryCatch(e, rs, resTpe, resEff, loc)

      case KindedAst.Expr.Throw(exp, loc) =>
        val e = visitExp(exp)
        val resultTpe = Type.freshVar(Kind.Star, loc)
        val resultEff = Type.mkUnion(e.eff, Type.IO, loc)
        InferredAst.Expr.Throw(e, resultTpe, resultEff, loc)

      case Expr.Handler(symUse, rules, loc) =>
        //
        // β̄ fresh
        // ∀i. Γ, opix1: opit1[ᾱ ↦ β̄], .., ki: opit[ᾱ ↦ β̄] -> t \ k_ef ⊢ ei: t \ ei_ef
        //     k_ef = (ef - Eff[β̄]) ∪ (∪_i ei_ef)
        // ---------------------------------------------------------------------
        // Γ ⊢ handler Eff {
        //   def op1(op1x1, .., k1) = e1
        //   def op2(op2x1, .., k2) = e2
        //   ..
        // }: (Unit -> t \ ef) -> t \ k_ef
        //
        // where:
        // eff Eff[ᾱ] {
        //  def op1(op1x1: op1t1, ..): op1t
        //  def op2(op2x1: op2t2, ..): op2t
        //  ..
        // }
        //
        val tvar = Type.freshVar(Kind.Star, loc)
        val evar1 = Type.freshVar(Kind.Eff, loc)
        val evar2 = Type.freshVar(Kind.Eff, loc)
        val effect = root.effects(symUse.sym)
        val effectArgs = effect.tparams.map(tparam => freshVar(tparam.sym.kind, loc))
        val effectSubst = Substitution(ListOps.zip(effect.tparams.map(_.sym), effectArgs).toMap)
        val effectKind = Kind.mkArrowTo(effect.tparams.map(_.sym.kind), Kind.Eff)

        val rs = rules.map(visitHandlerRule(_, tvar, evar2, effectSubst))
        val tpes = rs.map(_.exp.tpe)
        val effs = rs.map(_.exp.eff)
        c.unifyAllTypes(tvar :: tpes, loc)

        val handledEffectConstructor = Type.Cst(TypeConstructor.Effect(symUse.sym, effectKind), symUse.qname.loc)
        val handledEffect = Type.mkApply(handledEffectConstructor, effectArgs, symUse.qname.loc)
        // Subtract the effect from the body effect and add the handler effects.
        val continuationEffect = Type.mkUnion(Type.mkDifference(evar1, handledEffect, symUse.qname.loc), effs, loc)
        c.unifyType(evar2, continuationEffect, loc)
        val resultTpe = Type.mkArrowWithEffect(Type.mkArrowWithEffect(Type.Unit, evar1, tvar, loc), evar2, tvar, loc)
        InferredAst.Expr.Handler(symUse, rs, tvar, evar1, evar2, resultTpe, loc)

      case Expr.Intercept(exp, symUse, rules, loc) =>
        //
        // Γ ⊢ e : t \ ef       ι = the F-part of ef       J = the cases of the named clauses       ef' fresh
        //
        // named clause L:   Γ, x : F.Value[ι ∩ L], payload : types of L, k : ρ -> t \ ef'  ⊢  eL : t \ efL
        // wildcard clause:  Γ, x : F.Value[ι ∩ ¬J],                      k : ρ -> t \ ef'  ⊢  ew : t \ efw
        //
        // H = F[⊤] if there is a wildcard clause, otherwise F[J]
        // ef' ~ (ef - H) ∪ efL1 ∪ .. ∪ efLn ∪ efw
        // -----------------------------------------------------------------------------
        // Γ ⊢ intercept e with F { .. } : t \ ef'
        //
        // where ρ is the result type of the operation of F.
        //
        val fam = symUse.sym
        val effect = root.effects(fam)
        val e = visitExp(exp)
        val resTpe = e.tpe
        val bodyEff = e.eff
        val resEff = freshVar(Kind.Eff, loc)

        // The result type of the operation of the family. A family without an operation cannot be resumed.
        val opResTpe = effect.ops.headOption.map(_.spec.tpe).getOrElse(Type.mkUnit(loc))

        // ι: the index of the cases of F that the body may raise. It is the projection of the body effect onto F.
        val iota = Type.mkIndexProjection(fam, bodyEff, loc)

        // J: the cases handled by the named clauses.
        val named = rules.collect {
          case KindedAst.InterceptRule(KindedAst.InterceptPattern.Case(_, caseUse, _, _), _, _, _) => caseUse.sym
        }.distinct
        val handledIdx = Type.mkIndexCases(named, fam, loc)
        val hasWildcard = rules.exists(_.pat.isInstanceOf[KindedAst.InterceptPattern.Wild])

        val rs = rules.map {
          case KindedAst.InterceptRule(pat0, resumption, body, l) =>
            // The resumption takes the result of the operation and continues under the same handler.
            resumption.foreach {
              case k => c.unifyType(k.tvar, Type.mkArrowWithEffect(opResTpe, resEff, resTpe, l.asSynthetic), l)
            }
            val pat = pat0 match {
              case KindedAst.InterceptPattern.Case(alias, caseUse, pats, l1) =>
                val caze = lookupEffectCase(caseUse.sym, l1)
                // The payload binders have the declared payload types of the case.
                pats.zip(caze.tpes).foreach {
                  case (Some(sym), tpe) => c.unifyType(sym.tvar, tpe, l1)
                  case (None, _) => ()
                }
                // The caught value has the index ι ∩ L.
                val idx = Type.mkIndexIntersection(iota, Type.Cst(TypeConstructor.IndexCase(caseUse.sym), l1), fam, l1)
                alias.foreach(a => c.unifyType(a.tvar, Type.mkEffectValue(fam, idx, l1), l1))
                InferredAst.InterceptPattern.Case(alias.map(a => InferredAst.Binder(a, a.tvar)), caseUse, pats.map(_.map(s => InferredAst.Binder(s, s.tvar))), l1)

              case KindedAst.InterceptPattern.Wild(alias, l1) =>
                // The caught value has the residual index ι ∩ ¬J.
                val idx = Type.mkIndexDifference(iota, handledIdx, fam, l1)
                alias.foreach(a => c.unifyType(a.tvar, Type.mkEffectValue(fam, idx, l1), l1))
                InferredAst.InterceptPattern.Wild(alias.map(a => InferredAst.Binder(a, a.tvar)), l1)
            }
            val b = visitExp(body)
            c.unifyType(resTpe, b.tpe, l)
            InferredAst.InterceptRule(pat, resumption.map(k => InferredAst.Binder(k, k.tvar)), b, l)
        }

        // H: what the handler removes from the body effect.
        val handledEff = if (hasWildcard) Type.mkIndexedEffect(fam, Type.mkIndexAll(fam, loc), loc) else Type.mkIndexedEffect(fam, handledIdx, loc)
        val continuationEff = Type.mkUnion(Type.mkDifference(bodyEff, handledEff, loc), rs.map(_.exp.eff), loc)
        c.unifyType(resEff, continuationEff, loc)
        InferredAst.Expr.Intercept(e, symUse, rs, resTpe, resEff, loc)

      case Expr.RunWith(exp1, exp2, loc) =>
        val tvar = Type.freshVar(Kind.Star, loc)
        val evar = Type.freshVar(Kind.Eff, loc)
        val e1 = visitExp(exp1)
        val e2 = visitExp(exp2)
        val handlerArg = Type.mkArrowWithEffect(Type.Unit, e1.eff, e1.tpe, loc.asSynthetic)
        c.unifyType(Type.mkArrowWithEffect(handlerArg, evar, tvar, loc.asSynthetic), e2.tpe, loc)
        val resultTpe = tvar
        val resultEff = Type.mkUnion(evar, e2.eff, loc.asSynthetic)
        InferredAst.Expr.RunWith(e1, e2, resultTpe, resultEff, loc)

      case e: Expr.JvmExpr => visitJvmExpr(e)

      case e: Expr.ChannelExpr => visitChannelExpr(e)

      case e: Expr.FixpointExpr => visitFixpointExpr(e)

      case Expr.Error(m) =>
        // The error expression has whatever type and effect it needs to have.
        val tvar = Type.freshVar(Kind.Star, m.loc)
        val evar = Type.freshVar(Kind.Eff, m.loc)
        val resTpe = tvar
        val resEff = evar
        InferredAst.Expr.Error(m, resTpe, resEff)
    }
  }

  /** Generates constraints for the application `exp0`. */
  private def visitApplyExpr(exp0: Expr.ApplyExpr)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = exp0 match {
    case Expr.ApplyClo(exp1, exp2, loc) =>
      val lambdaBodyType = freshVar(Kind.Star, loc)
      val lambdaBodyEff = freshVar(Kind.Eff, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(Type.mkArrowWithEffect(e2.tpe, lambdaBodyEff, lambdaBodyType, loc), e1.tpe, loc)
      val resTpe = lambdaBodyType
      val resEff = Type.mkUnion(lambdaBodyEff, e1.eff, e2.eff, loc)
      InferredAst.Expr.ApplyClo(e1, e2, resTpe, resEff, loc)

    case Expr.ApplyDef(symUse, exps, loc) =>
      val defn = root.defs(symUse.sym)

      val tparams = defn.spec.tparams.map(_.sym)
      val targs = tparams.map(sym => Type.freshVar(sym.kind, sym.loc))
      val subst = Substitution(tparams.zip(targs).toMap)

      val tconstrs = defn.spec.tconstrs.map(subst.apply)
      val econstrs = defn.spec.econstrs.map(subst.apply)

      // If no effect specified, we assume the function is pure
      val declaredEff = subst(defn.spec.eff.getOrElse(Type.Pure))
      val declaredResultType = generalizeVoid(subst(defn.spec.tpe))
      val declaredArgumentTypes = defn.spec.fparams.map(_.tpe).map(subst.apply)
      val declaredType = Type.mkUncurriedArrowWithEffect(declaredArgumentTypes, declaredEff, declaredResultType, loc)

      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)

      val itpe = mkResolvable(declaredType, loc)
      c.expectTypeArguments(symUse.sym, declaredArgumentTypes.toList, tpes, exps.map(_.loc))
      c.addClassConstraints(tconstrs, loc)
      c.addEqualityConstraints(econstrs, loc)
      // The declared effect is relocated to the call for effect provenance.
      val resEff = mkResolvableEff(relocate(declaredEff, loc), effs, loc)
      val resTpe = mkResolvable(declaredResultType, loc)
      InferredAst.Expr.ApplyDef(symUse, es, targs, itpe, resTpe, resEff, loc)

    case Expr.ApplyLocalDef(symUse, exps, loc) =>
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      val defTpe = freshVar(Kind.Star, loc)
      val defEff = freshVar(Kind.Eff, symUse.loc)
      val actualDefTpe = Type.mkUncurriedArrowWithEffect(Nel.unsafeFrom(tpes), defEff, defTpe, symUse.loc)
      c.expectType(symUse.sym.tvar, actualDefTpe, symUse.loc)
      val resTpe = defTpe
      val resEff = Type.mkUnion(defEff, effs, loc)
      InferredAst.Expr.ApplyLocalDef(symUse, es, actualDefTpe, resTpe, resEff, loc)

    case Expr.ApplyOp(symUse, exps, loc) =>
      val op = lookupOp(symUse.sym, symUse.loc)
      val (tconstrs, econstrs, declaredType, _) = Scheme.instantiate(op.spec.sc, symUse.loc.asSynthetic)
      val declaredEff = declaredType.arrowEffectType
      val declaredArgumentTypes = declaredType.arrowArgTypes
      val declaredResultType = generalizeVoid(declaredType.arrowResultType)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.expectTypeArguments(symUse.sym, declaredArgumentTypes, tpes, exps.map(_.loc))
      c.addClassConstraints(tconstrs, loc)
      c.addEqualityConstraints(econstrs, loc)
      val resTpe = mkResolvable(declaredResultType, loc)
      // The declared effect applies the effect of the operation to its type parameters, e.g. `Emit[t]`, so the solver
      // must canonicalize it, which it does only through a constraint: written into the tree directly, `Emit[Int32]`
      // is never checked against `Emit[String]`. The union is therefore put behind a fresh variable in that case, and
      // likewise if the operation itself declares an associated effect, which the solver must reduce.
      // The declared effect is relocated to the call for effect provenance.
      val resEff = mkResolvableEff(relocate(declaredEff, loc), effs, loc)
      InferredAst.Expr.ApplyOp(symUse, es, resTpe, resEff, loc)

    case Expr.ApplySig(symUse, exps, loc) =>
      val trt = root.traits(symUse.sym.trt)
      val sig = trt.sigs(symUse.sym)
      val targ = freshVar(trt.tparam.sym.kind, symUse.loc)
      val targs = sig.spec.tparams.map(tparam => Type.freshVar(tparam.sym.kind, tparam.sym.loc))

      val mapping = (trt.tparam.sym -> targ) :: sig.spec.tparams.map(_.sym).zip(targs)
      val subst = Substitution(mapping.toMap)
      val tconstrs = sig.spec.tconstrs.map(subst.apply)
      val econstrs = sig.spec.econstrs.map(subst.apply)

      val declaredEff = subst(sig.spec.eff.getOrElse(Type.Pure))
      val declaredResultType = subst(sig.spec.tpe)
      val declaredArgumentTypes = sig.spec.fparams.map(_.tpe).map(subst.apply)
      val declaredType = Type.mkUncurriedArrowWithEffect(declaredArgumentTypes, declaredEff, declaredResultType, symUse.loc)

      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.expectTypeArguments(symUse.sym, declaredArgumentTypes.toList, tpes, exps.map(_.loc))
      c.addClassConstraints(tconstrs, loc)
      c.addEqualityConstraints(econstrs, loc)
      val itpe = mkResolvable(declaredType, loc)
      val resTpe = mkResolvable(declaredResultType, loc)
      // The declared effect may contain an associated effect, e.g. `Collectable.Aef[t]`, which the solver must reduce,
      // or apply a polymorphic effect, which it must canonicalize. Both happen only through a constraint: written into
      // the tree directly, a region is purified before the associated effect inside it is reduced, and `Emit[Int32]`
      // is never checked against `Emit[String]`. The union is therefore put behind a fresh variable in either case.
      // The declared effect is relocated to the call for effect provenance.
      val resEff = mkResolvableEff(relocate(declaredEff, loc), effs, loc)
      InferredAst.Expr.ApplySig(symUse, es, targ, targs, itpe, resTpe, resEff, loc)
  }

  /** Generates constraints for the unary operation `sop` applied to `exp`. */
  private def visitUnary(sop: SemanticOp.UnaryOp, exp: Expr, loc: SourceLocation)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = sop match {
    case SemanticOp.BoolOp.Not =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Bool, actual = e.tpe, exp.loc)
      val resTpe = Type.Bool
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.Float32Op.Neg =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Float32, actual = e.tpe, exp.loc)
      val resTpe = Type.Float32
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.Float64Op.Neg =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Float64, actual = e.tpe, exp.loc)
      val resTpe = Type.Float64
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.Int8Op.Neg | SemanticOp.Int8Op.Not =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Int8, actual = e.tpe, exp.loc)
      val resTpe = Type.Int8
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.Int16Op.Neg | SemanticOp.Int16Op.Not =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Int16, actual = e.tpe, exp.loc)
      val resTpe = Type.Int16
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.Int32Op.Neg | SemanticOp.Int32Op.Not =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Int32, actual = e.tpe, exp.loc)
      val resTpe = Type.Int32
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.Int64Op.Neg | SemanticOp.Int64Op.Not =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Int64, actual = e.tpe, exp.loc)
      val resTpe = Type.Int64
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.ReflectOp.ReflectEff =>
      val effVar = freshVar(Kind.Eff, exp.loc)
      val e = visitExp(exp)
      val proxyEffSym = Symbol.mkEnumSym("ProxyEff")
      val proxyEffType = Type.mkEnum(proxyEffSym, List(effVar), exp.loc)
      c.expectType(expected = proxyEffType, actual = e.tpe, exp.loc)
      val puritySym = Symbol.mkEnumSym("Reflect.Purity")
      val purityType = Type.mkEnum(puritySym, Nil, exp.loc)
      val resTpe = purityType
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.ReflectOp.ReflectType =>
      val elmVar = freshVar(Kind.Star, exp.loc)
      val e = visitExp(exp)
      val proxySym = Symbol.mkEnumSym("Proxy")
      val proxyType = Type.mkEnum(proxySym, List(elmVar), exp.loc)
      c.expectType(expected = proxyType, actual = e.tpe, exp.loc)
      val jvmTypeSym = Symbol.mkEnumSym("Reflect.JvmType")
      val jvmTypeType = Type.mkEnum(jvmTypeSym, Nil, exp.loc)
      val resTpe = jvmTypeType
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.ReflectOp.ReflectValue =>
      val e = visitExp(exp)
      val jvmValueSym = Symbol.mkEnumSym("Reflect.JvmValue")
      val jvmValueType = Type.mkEnum(jvmValueSym, Nil, exp.loc)
      val resTpe = jvmValueType
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)

    case SemanticOp.ObjectOp.Ordinal =>
      val e = visitExp(exp)
      val resTpe = Type.Int32
      val resEff = e.eff
      InferredAst.Expr.Unary(sop, e, resTpe, resEff, loc)
  }

  /** Generates constraints for the binary operation `sop` applied to `exp1` and `exp2`. */
  private def visitBinary(sop: SemanticOp.BinaryOp, exp1: Expr, exp2: Expr, loc: SourceLocation)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = sop match {
    case SemanticOp.BoolOp.And | SemanticOp.BoolOp.Or =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Bool, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Bool, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Bool
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Float32Op.Add | SemanticOp.Float32Op.Sub | SemanticOp.Float32Op.Mul | SemanticOp.Float32Op.Div
         | SemanticOp.Float32Op.Exp =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Float32, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Float32, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Float32
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Float64Op.Add | SemanticOp.Float64Op.Sub | SemanticOp.Float64Op.Mul | SemanticOp.Float64Op.Div
         | SemanticOp.Float64Op.Exp =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Float64, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Float64, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Float64
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Int8Op.Add | SemanticOp.Int8Op.Sub | SemanticOp.Int8Op.Mul | SemanticOp.Int8Op.Div
         | SemanticOp.Int8Op.Rem | SemanticOp.Int8Op.Exp
         | SemanticOp.Int8Op.And | SemanticOp.Int8Op.Or | SemanticOp.Int8Op.Xor =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Int8, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int8, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Int8
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Int16Op.Add | SemanticOp.Int16Op.Sub | SemanticOp.Int16Op.Mul | SemanticOp.Int16Op.Div
         | SemanticOp.Int16Op.Rem | SemanticOp.Int16Op.Exp
         | SemanticOp.Int16Op.And | SemanticOp.Int16Op.Or | SemanticOp.Int16Op.Xor =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Int16, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int16, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Int16
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Int32Op.Add | SemanticOp.Int32Op.Sub | SemanticOp.Int32Op.Mul | SemanticOp.Int32Op.Div
         | SemanticOp.Int32Op.Rem | SemanticOp.Int32Op.Exp
         | SemanticOp.Int32Op.And | SemanticOp.Int32Op.Or | SemanticOp.Int32Op.Xor =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Int32, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int32, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Int32
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Int64Op.Add | SemanticOp.Int64Op.Sub | SemanticOp.Int64Op.Mul | SemanticOp.Int64Op.Div
         | SemanticOp.Int64Op.Rem | SemanticOp.Int64Op.Exp
         | SemanticOp.Int64Op.And | SemanticOp.Int64Op.Or | SemanticOp.Int64Op.Xor =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Int64, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int64, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Int64
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.Int8Op.Shl | SemanticOp.Int8Op.Shr
         | SemanticOp.Int16Op.Shl | SemanticOp.Int16Op.Shr
         | SemanticOp.Int32Op.Shl | SemanticOp.Int32Op.Shr
         | SemanticOp.Int64Op.Shl | SemanticOp.Int64Op.Shr =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Int32, actual = e2.tpe, exp2.loc)
      val resTpe = e1.tpe
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.BoolOp.Eq | SemanticOp.BoolOp.Neq
         | SemanticOp.CharOp.Eq | SemanticOp.CharOp.Neq
         | SemanticOp.Float32Op.Eq | SemanticOp.Float32Op.Neq
         | SemanticOp.Float64Op.Eq | SemanticOp.Float64Op.Neq
         | SemanticOp.Int8Op.Eq | SemanticOp.Int8Op.Neq
         | SemanticOp.Int16Op.Eq | SemanticOp.Int16Op.Neq
         | SemanticOp.Int32Op.Eq | SemanticOp.Int32Op.Neq
         | SemanticOp.Int64Op.Eq | SemanticOp.Int64Op.Neq =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.unifyType(e1.tpe, e2.tpe, loc)
      val resTpe = Type.Bool
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.CharOp.Lt | SemanticOp.CharOp.Le | SemanticOp.CharOp.Gt | SemanticOp.CharOp.Ge
         | SemanticOp.Float32Op.Lt | SemanticOp.Float32Op.Le | SemanticOp.Float32Op.Gt | SemanticOp.Float32Op.Ge
         | SemanticOp.Float64Op.Lt | SemanticOp.Float64Op.Le | SemanticOp.Float64Op.Gt | SemanticOp.Float64Op.Ge
         | SemanticOp.Int8Op.Lt | SemanticOp.Int8Op.Le | SemanticOp.Int8Op.Gt | SemanticOp.Int8Op.Ge
         | SemanticOp.Int16Op.Lt | SemanticOp.Int16Op.Le | SemanticOp.Int16Op.Gt | SemanticOp.Int16Op.Ge
         | SemanticOp.Int32Op.Lt | SemanticOp.Int32Op.Le | SemanticOp.Int32Op.Gt | SemanticOp.Int32Op.Ge
         | SemanticOp.Int64Op.Lt | SemanticOp.Int64Op.Le | SemanticOp.Int64Op.Gt | SemanticOp.Int64Op.Ge =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.unifyType(e1.tpe, e2.tpe, loc)
      val resTpe = Type.Bool
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.StringOp.Concat =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.Str, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Str, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Str
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)

    case SemanticOp.ObjectOp.RefEq =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.unifyType(e1.tpe, e2.tpe, loc)
      val resTpe = Type.Bool
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Binary(sop, e1, e2, resTpe, resEff, loc)
  }

  /** Generates constraints for the data expression `exp0`: tags, tuples, records, arrays, structs, vectors and lazy values. */
  private def visitDataExpr(exp0: Expr.DataExpr)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = exp0 match {
    case KindedAst.Expr.EffectCase(symUse, exps, loc) =>
      //
      // Γ ⊢ ei : ti \ efi      L(t1, .., tn) is a case of the family F
      // ----------------------------------------------------------
      // Γ ⊢ L(e1, .., en) : F.Value[L] \ ef1 ∪ .. ∪ efn
      //
      // A case constructor has exactly its own case as index.
      //
      val fam = symUse.sym.eff
      val caze = lookupEffectCase(symUse.sym, loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.expectTypeArguments(symUse.sym, caze.tpes, tpes, exps.map(_.loc))
      val resTpe = Type.mkEffectValue(fam, Type.Cst(TypeConstructor.IndexCase(symUse.sym), loc), loc)
      val resEff = Type.mkUnion(effs, loc)
      InferredAst.Expr.EffectCase(symUse, es, resTpe, resEff, loc)

    case KindedAst.Expr.Tag(symUse, exps, loc) =>
      val decl = root.enums(symUse.sym.enumSym)
      val caze = decl.cases(symUse.sym)
      // We ignore constraints as tag schemes do not have them
      val (_, _, tagType, _) = Scheme.instantiate(caze.sc, loc.asSynthetic)

      // The tag type is a function from the types of terms to the type of the enum.
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      val resTpe = unifyTagType(tagType, tpes, loc)
      val resEff = Type.mkUnion(effs, loc)
      InferredAst.Expr.Tag(symUse, es, resTpe, resEff, loc)

    case e: Expr.RestrictableTag => RestrictableChooseConstraintGen.visitApplyRestrictableTag(e)

    case KindedAst.Expr.ExtTag(label, exps, loc) =>
      val pred = Name.Pred(label.name, label.loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      val rest = Type.freshVar(Kind.SchemaRow, loc)
      val tpe = Type.mkRelation(tpes, loc)
      val row = Type.mkSchemaRowExtend(pred, tpe, rest, loc)
      val tagType = Type.mkExtensible(row, loc)
      val resTpe = tagType
      val resEff = Type.mkUnion(effs, loc)
      InferredAst.Expr.ExtTag(label, es, resTpe, resEff, loc)

    case Expr.Tuple(exps, loc) =>
      val es = exps.map(visitExp)
      val resTpe = Type.mkTuple(es.map(_.tpe), loc)
      val resEff = Type.mkUnion(es.map(_.eff), loc)
      InferredAst.Expr.Tuple(es, resTpe, resEff, loc)

    case Expr.RecordSelect(exp, label, loc) =>
      //
      // r : { label = tpe | row }
      // -------------------------
      //       r.label : tpe
      //
      val tvar = freshVar(Kind.Star, loc)
      val freshRowVar = freshVar(Kind.RecordRow, loc)
      val expectedRowType = Type.mkRecordRowExtend(label, tvar, freshRowVar, loc)
      val expectedRecordType = Type.mkRecord(expectedRowType, loc)
      val e = visitExp(exp)
      c.unifyType(e.tpe, expectedRecordType, loc)
      val resTpe = tvar
      val resEff = e.eff
      InferredAst.Expr.RecordSelect(e, label, resTpe, resEff, loc)

    case Expr.RecordExtend(label, exp1, exp2, loc) =>
      //
      //       exp1 : tpe        exp2 : {| r }
      // ---------------------------------------------
      // { label = exp1 | exp2 } : { label  :: tpe | r }
      //
      val freshRowVar = freshVar(Kind.RecordRow, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.unifyType(e2.tpe, Type.mkRecord(freshRowVar, loc), loc)
      val resTpe = Type.mkRecord(Type.mkRecordRowExtend(label, e1.tpe, freshRowVar, loc), loc)
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.RecordExtend(label, e1, e2, resTpe, resEff, loc)

    case Expr.RecordRestrict(label, exp, loc) =>
      //
      //  exp : { label  :: t | r }
      // -------------------------
      // { -label | exp } : {| r }
      //
      val freshLabelType = freshVar(Kind.Star, loc)
      val freshRowVar = freshVar(Kind.RecordRow, loc)
      val e = visitExp(exp)
      c.unifyType(e.tpe, Type.mkRecord(Type.mkRecordRowExtend(label, freshLabelType, freshRowVar, loc), loc), loc)
      val resTpe = Type.mkRecord(freshRowVar, loc)
      val resEff = e.eff
      InferredAst.Expr.RecordRestrict(label, e, resTpe, resEff, loc)

    case Expr.ArrayLit(exps, exp, loc) =>
      val regionVar = freshVar(Kind.Eff, loc)
      val regionType = Type.mkRegionToStar(regionVar, loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      val e = visitExp(exp)
      c.expectType(expected = regionType, actual = e.tpe, exp.loc)
      c.unifyAllTypes(tpes, loc)
      val elmTpe = tpes.headOption.getOrElse(freshVar(Kind.Star, loc))
      val resTpe = Type.mkArray(elmTpe, regionVar, loc)
      val resEff = Type.mkUnion(e.eff, Type.mkWrite(regionVar, loc) :: effs, loc)
      InferredAst.Expr.ArrayLit(es, e, resTpe, resEff, loc)

    case Expr.ArrayNew(exp1, exp2, exp3, loc) =>
      val regionVar = freshVar(Kind.Eff, loc)
      val regionType = Type.mkRegionToStar(regionVar, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      c.expectType(expected = regionType, actual = e1.tpe, loc)
      c.expectType(expected = Type.Int32, actual = e3.tpe, exp3.loc)
      val resTpe = Type.mkArray(e2.tpe, regionVar, loc)
      val resEff = Type.mkUnion(e1.eff, e2.eff, e3.eff, Type.mkWrite(regionVar, loc), loc)
      InferredAst.Expr.ArrayNew(e1, e2, e3, resTpe, resEff, loc)

    case Expr.ArrayLoad(exp1, exp2, loc) =>
      val elmVar = freshVar(Kind.Star, loc)
      val regionVar = freshVar(Kind.Eff, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.mkArray(elmVar, regionVar, loc), actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int32, actual = e2.tpe, exp2.loc)
      val resTpe = elmVar
      val resEff = Type.mkUnion(Type.mkRead(regionVar, loc), e1.eff, e2.eff, loc)
      InferredAst.Expr.ArrayLoad(e1, e2, resTpe, resEff, loc)

    case Expr.ArrayStore(exp1, exp2, exp3, loc) =>
      val elmVar = freshVar(Kind.Star, loc)
      val regionVar = freshVar(Kind.Eff, loc)
      val arrayType = Type.mkArray(elmVar, regionVar, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      c.expectType(expected = arrayType, actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int32, actual = e2.tpe, exp2.loc)
      c.expectType(expected = elmVar, actual = e3.tpe, exp3.loc)
      val resEff = Type.mkUnion(Type.mkWrite(regionVar, loc), e1.eff, e2.eff, e3.eff, loc)
      InferredAst.Expr.ArrayStore(e1, e2, e3, resEff, loc)

    case Expr.ArrayLength(exp, loc) =>
      val elmVar = freshVar(Kind.Star, loc)
      val regionVar = freshVar(Kind.Eff, loc)
      val e = visitExp(exp)
      c.expectType(Type.mkArray(elmVar, regionVar, loc), e.tpe, exp.loc)
      val resEff = e.eff
      InferredAst.Expr.ArrayLength(e, resEff, loc)

    case Expr.ArraySlice(exp1, exp2, exp3, exp4, loc) =>
      val elmVar = freshVar(Kind.Star, loc)
      val srcRegionVar = freshVar(Kind.Eff, loc)
      val dstRegionVar = freshVar(Kind.Eff, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      val e4 = visitExp(exp4)
      c.expectType(expected = Type.mkRegionToStar(dstRegionVar, loc), actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.mkArray(elmVar, srcRegionVar, loc), actual = e2.tpe, exp2.loc)
      c.expectType(expected = Type.Int32, actual = e3.tpe, exp3.loc)
      c.expectType(expected = Type.Int32, actual = e4.tpe, exp4.loc)
      val resTpe = Type.mkArray(elmVar, dstRegionVar, loc)
      val resEff = Type.mkUnion(List(Type.mkRead(srcRegionVar, loc), Type.mkWrite(dstRegionVar, loc), e1.eff, e2.eff, e3.eff, e4.eff), loc)
      InferredAst.Expr.ArraySlice(e1, e2, e3, e4, resTpe, resEff, loc)

    case Expr.StructNew(sym, fields, regionOpt, loc) =>
      // This case needs to handle expressions like `new S { f = rhs } @ r` where `f` was not present in the struct declaration
      // Here, we check that `rhs` is itself valid by visiting it but make sure not to unify it with anything
      val (instantiatedFieldTpes, structTpe, regionVar) = instantiateStruct(sym, root.structs)
      val fs = fields.map { case (k, v) => (k, visitExp(v)) }
      val fieldTpes = fs.map { case (_, e) => e.tpe }
      val fieldEffs = fs.map { case (_, e) => e.eff }
      for {
        ((fieldSymUse, expr), fieldTpe1) <- ListOps.zip(fields, fieldTpes)
      } {
        instantiatedFieldTpes.get(fieldSymUse.sym) match {
          case None => () // if not an actual field, there is nothing to unify
          case Some((_, fieldTpe2)) => c.unifyType(fieldTpe1, fieldTpe2, expr.loc)
        }
      }
      val (r, resEff) = regionOpt match {
        case Some(region) =>
          val e = visitExp(region)
          c.unifyType(Type.mkRegionToStar(regionVar, loc), e.tpe, region.loc)
          (Some(e), Type.mkUnion(e.eff, Type.mkWrite(regionVar, loc) :: fieldEffs, loc))
        case None =>
          // There is no region expression, so the effect is unconstrained.
          (None, freshVar(Kind.Eff, loc))
      }
      val resTpe = structTpe
      InferredAst.Expr.StructNew(sym, fs, r, resTpe, resEff, loc)

    case Expr.StructGet(exp, symUse, loc) =>
      val (instantiatedFieldTpes, structTpe, regionVar) = instantiateStruct(symUse.sym.structSym, root.structs)
      val e = visitExp(exp)
      c.expectType(structTpe, e.tpe, exp.loc)
      val (mutable, fieldTpe) = instantiatedFieldTpes(symUse.sym)
      // If the field is mutable, then it emits a read effect, otherwise not.
      val accessEffect = if (mutable) Type.mkRead(regionVar, loc) else Type.mkPure(loc)
      val resTpe = fieldTpe
      val resEff = Type.mkUnion(e.eff, accessEffect, loc)
      InferredAst.Expr.StructGet(e, symUse, resTpe, resEff, loc)

    case Expr.StructPut(exp1, symUse, exp2, loc) =>
      val (instantiatedFieldTpes, structTpe, regionVar) = instantiateStruct(symUse.sym.structSym, root.structs)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(structTpe, e1.tpe, exp1.loc)
      val (_, fieldTpe) = instantiatedFieldTpes(symUse.sym)
      c.expectType(fieldTpe, e2.tpe, exp2.loc)
      val resTpe = Type.mkUnit(loc)
      val resEff = Type.mkUnion(e1.eff, e2.eff, Type.mkWrite(regionVar, loc), loc)
      InferredAst.Expr.StructPut(e1, symUse, e2, resTpe, resEff, loc)

    case Expr.VectorLit(exps, loc) =>
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.unifyAllTypes(tpes, loc)
      val tpe = tpes.headOption.getOrElse(freshVar(Kind.Star, loc))
      val resTpe = Type.mkVector(tpe, loc)
      val resEff = Type.mkUnion(effs, loc)
      InferredAst.Expr.VectorLit(es, resTpe, resEff, loc)

    case Expr.VectorLoad(exp1, exp2, loc) =>
      val elmVar = freshVar(Kind.Star, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = Type.mkVector(elmVar, loc), actual = e1.tpe, exp1.loc)
      c.expectType(expected = Type.Int32, actual = e2.tpe, exp2.loc)
      val resTpe = elmVar
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.VectorLoad(e1, e2, resTpe, resEff, loc)

    case Expr.VectorLength(exp, loc) =>
      val elmVar = freshVar(Kind.Star, loc)
      val e = visitExp(exp)
      c.expectType(Type.mkVector(elmVar, loc), e.tpe, exp.loc)
      InferredAst.Expr.VectorLength(e, loc)

    case Expr.Lazy(exp, loc) =>
      val e = visitExp(exp)
      c.expectType(expected = Type.Pure, actual = e.eff, exp.loc)
      val resTpe = Type.mkLazy(e.tpe, loc)
      InferredAst.Expr.Lazy(e, resTpe, loc)

    case Expr.Force(exp, loc) =>
      val tvar = freshVar(Kind.Star, loc)
      val e = visitExp(exp)
      c.expectType(expected = Type.mkLazy(tvar, loc), actual = e.tpe, exp.loc)
      val resTpe = tvar
      val resEff = e.eff
      InferredAst.Expr.Force(e, resTpe, resEff, loc)
  }

  /** Generates constraints for the Java interop expression `exp0`. */
  private def visitJvmExpr(exp0: Expr.JvmExpr)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = exp0 match {
    case Expr.InvokeConstructor(clazz, exps, loc) =>
      // Γ ⊢ eᵢ ... : τ₁ ...    Γ ⊢ ι ~ JvmConstructor(k, eᵢ ...)
      // --------------------------------------------------------
      // Γ ⊢ new k(e₁ ...) : k \ JvmToEff[ι]
      val jvar = freshVar(Kind.Jvm, loc)
      val evar = freshVar(Kind.Eff, loc)
      val baseEff = Type.JvmToEff(jvar, loc)
      val clazzTpe = JavaTypes.instantiateWithFreshVars(clazz, scope, loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.unifyType(jvar, Type.UnresolvedJvmType(Type.JvmMember.JvmConstructor(clazz, tpes), loc), loc)
      c.unifyType(evar, Type.mkUnion(baseEff, effs, loc), loc)
      val resTpe = clazzTpe
      val resEff = evar
      InferredAst.Expr.InvokeConstructor(es, jvar, resTpe, resEff, loc)

    case Expr.InvokeSuperConstructor(clazz, exps, loc) =>
      // Γ ⊢ eᵢ ... : τ₁ ...    Γ ⊢ ι ~ JvmConstructor(k, eᵢ ...)
      // --------------------------------------------------------
      // Γ ⊢ super(e₁ ...) : k \ JvmToEff[ι]
      val jvar = freshVar(Kind.Jvm, loc)
      val evar = freshVar(Kind.Eff, loc)
      val baseEff = Type.JvmToEff(jvar, loc)
      val clazzTpe = JavaTypes.instantiateWithFreshVars(clazz, scope, loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.unifyType(jvar, Type.UnresolvedJvmType(Type.JvmMember.JvmConstructor(clazz, tpes), loc), loc)
      c.unifyType(evar, Type.mkUnion(baseEff, effs, loc), loc)
      val resTpe = clazzTpe
      val resEff = evar
      InferredAst.Expr.InvokeSuperConstructor(es, jvar, resTpe, resEff, loc)

    case Expr.InvokeMethod(exp, methodName, exps, loc) =>
      // Γ ⊢ e : τ    Γ ⊢ eᵢ ... : τ₁ ...    Γ ⊢ ι ~ JvmMethod(τ, m, τᵢ ...)
      // ---------------------------------------------------------------
      // Γ ⊢ e.m(eᵢ ...) : JvmToType[ι] \ JvmToEff[ι]
      val jvar = freshVar(Kind.Jvm, loc)
      val tvar = freshVar(Kind.Star, loc)
      val evar = freshVar(Kind.Eff, loc)
      val baseEff = Type.JvmToEff(jvar, loc)
      val e = visitExp(exp)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.unifyType(jvar, Type.UnresolvedJvmType(Type.JvmMember.JvmMethod(e.tpe, methodName, tpes), loc), loc)
      c.unifyType(tvar, Type.JvmToType(jvar, loc), loc)
      c.unifyType(evar, Type.mkUnion(baseEff, e.eff :: effs, loc), loc)
      val resTpe = tvar
      val resEff = evar
      InferredAst.Expr.InvokeMethod(e, es, jvar, resTpe, resEff, loc)

    case Expr.InvokeSuperMethod(clazz, methodName, exps, targs, loc) =>
      val jvar = freshVar(Kind.Jvm, loc)
      val tvar = freshVar(Kind.Star, loc)
      val evar = freshVar(Kind.Eff, loc)
      val baseEff = Type.JvmToEff(jvar, loc)
      val clazzTpe = if (targs.nonEmpty) Type.mkApply(JavaTypes.flixTypeOf(clazz, loc), targs, loc)
                     else JavaTypes.instantiateWithObjectArgs(clazz, loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.unifyType(jvar, Type.UnresolvedJvmType(Type.JvmMember.JvmMethod(clazzTpe, methodName, tpes), loc), loc)
      c.unifyType(tvar, Type.JvmToType(jvar, loc), loc)
      c.unifyType(evar, Type.mkUnion(baseEff, effs, loc), loc)
      val resTpe = tvar
      val resEff = evar
      InferredAst.Expr.InvokeSuperMethod(es, jvar, resTpe, resEff, loc)

    case Expr.InvokeStaticMethod(clazz, methodName, exps, loc) =>
      // Γ ⊢ eᵢ ... : τ₁ ...    Γ ⊢ ι ~ JvmStaticMethod(m, τᵢ ...)
      // ---------------------------------------------------------------
      // Γ ⊢ m(eᵢ ...) : JvmToType[ι] \ JvmToEff[ι]
      val jvar = freshVar(Kind.Jvm, loc)
      val tvar = freshVar(Kind.Star, loc)
      val evar = freshVar(Kind.Eff, loc)
      val baseEff = Type.JvmToEff(jvar, loc)
      val es = exps.map(visitExp)
      val tpes = es.map(_.tpe)
      val effs = es.map(_.eff)
      c.unifyType(jvar, Type.UnresolvedJvmType(Type.JvmMember.JvmStaticMethod(clazz, methodName, tpes), loc), loc)
      c.unifyType(tvar, Type.JvmToType(jvar, loc), loc)
      c.unifyType(evar, Type.mkUnion(baseEff, effs, loc), loc)
      val resTpe = tvar
      val resEff = evar
      InferredAst.Expr.InvokeStaticMethod(es, jvar, resTpe, resEff, loc)

    case Expr.GetField(exp, fieldName, loc) =>
      // Γ ⊢ e : τ    Γ ⊢ ι ~ JvmFieldMethod(τ, m)
      // ---------------------------------------------------------------
      // Γ ⊢ e.f : JvmToType[ι]
      val jvar = freshVar(Kind.Jvm, loc)
      val tvar = freshVar(Kind.Star, loc)
      val evar = freshVar(Kind.Eff, loc)
      val e = visitExp(exp)
      c.unifyType(jvar, Type.UnresolvedJvmType(Type.JvmMember.JvmField(exp.loc, e.tpe, fieldName), loc), loc)
      c.unifyType(tvar, Type.JvmToType(jvar, loc), loc) // unify field type
      c.unifyType(evar, Type.mkUnion(Type.IO, e.eff, loc), loc) // unify effects
      val resTpe = tvar
      val resEff = evar
      InferredAst.Expr.GetField(e, jvar, resTpe, resEff, loc)

    case Expr.PutField(field, clazz, exp1, exp2, loc) =>
      val fieldType = JavaTypes.instantiateWithObjectArgs(field.ref.descriptor, loc)
      val classType = JavaTypes.instantiateWithObjectArgs(clazz, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = classType, actual = e1.tpe, exp1.loc)
      c.expectType(expected = fieldType, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Unit
      val resEff = Type.mkUnion(e1.eff, e2.eff, Type.IO, loc)
      InferredAst.Expr.PutField(field, e1, e2, resTpe, resEff, loc)

    case Expr.GetStaticField(field, loc) =>
      val isFinal = field.isFinal
      val fieldType = JavaTypes.instantiateWithObjectArgs(field.ref.descriptor, loc)
      val fieldReadEff = if (isFinal) Type.Pure else Type.IO
      val resTpe = fieldType
      val resEff = fieldReadEff
      InferredAst.Expr.GetStaticField(field, resTpe, resEff, loc)

    case Expr.PutStaticField(field, exp, loc) =>
      val e = visitExp(exp)
      c.expectType(expected = JavaTypes.instantiateWithObjectArgs(field.ref.descriptor, loc), actual = e.tpe, exp.loc)
      val resTpe = Type.Unit
      val resEff = Type.mkUnion(e.eff, Type.IO, loc)
      InferredAst.Expr.PutStaticField(field, e, resTpe, resEff, loc)

    case Expr.NewObject(sym, clazz, targs, constructors, methods, loc) =>
      val cs = constructors.map(visitJvmConstructor)
      val resTpe = Type.mkApply(JavaTypes.flixTypeOf(clazz.desc, loc), targs, loc)

      val ms = methods.map(visitJvmMethod)

      val resEff = Type.IO
      InferredAst.Expr.NewObject(sym, clazz, resTpe, resEff, cs, ms, loc)
  }

  /** Generates constraints for the channel or concurrency expression `exp0`. */
  private def visitChannelExpr(exp0: Expr.ChannelExpr)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = exp0 match {
    case Expr.NewChannel(exp, loc) =>
      val elmTpe = freshVar(Kind.Star, loc)
      val e = visitExp(exp)
      c.expectType(expected = Type.Int32, actual = e.tpe, exp.loc)
      val resTpe = Type.mkTuple(List(Type.mkSender(elmTpe, loc), Type.mkReceiver(elmTpe, loc)), loc)
      val resEff = Type.mkUnion(e.eff, Type.Chan, loc)
      InferredAst.Expr.NewChannel(e, resTpe, resEff, loc)

    case Expr.GetChannel(exp, loc) =>
      val elmTpe = freshVar(Kind.Star, loc)
      val receiverTpe = Type.mkReceiver(elmTpe, loc)
      val e = visitExp(exp)
      c.expectType(expected = receiverTpe, actual = e.tpe, exp.loc)
      val resTpe = elmTpe
      val resEff = Type.mkUnion(e.eff, Type.Chan, Type.NonDet, loc)
      InferredAst.Expr.GetChannel(e, resTpe, resEff, loc)

    case Expr.PutChannel(exp1, exp2, loc) =>
      val elmTpe = freshVar(Kind.Star, loc)
      val senderTpe = Type.mkSender(elmTpe, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      c.expectType(expected = senderTpe, actual = e1.tpe, exp1.loc)
      c.expectType(expected = elmTpe, actual = e2.tpe, exp2.loc)
      val resTpe = Type.mkUnit(loc)
      val resEff = Type.mkUnion(e1.eff, e2.eff, Type.Chan, loc)
      InferredAst.Expr.PutChannel(e1, e2, resTpe, resEff, loc)

    case Expr.SelectChannel(rules, default, loc) =>
      val rs = rules.map(visitSelectRule)
      val ruleTypes = rs.map(_.exp.tpe)
      val ruleEffs = rs.map(r => Type.mkUnion(r.chan.eff, r.exp.eff, Type.Chan, Type.NonDet, r.exp.loc))
      val d = default.map(visitExp)
      val (defaultType, defaultEff) = d match {
        case None => (freshVar(Kind.Star, loc), Type.Pure)
        case Some(e) => (e.tpe, e.eff)
      }
      c.unifyAllTypes(defaultType :: ruleTypes, loc)
      val resTpe = defaultType
      val resEff = Type.mkUnion(defaultEff, ruleEffs, loc)
      InferredAst.Expr.SelectChannel(rs, d, resTpe, resEff, loc)

    case Expr.Spawn(exp1, exp2, loc) =>
      // Γ ⊢ e1 : τ \ ef1 ∩ allowed      Γ ⊢ e2 : Region[r] \ ef2
      // -----------------------------------------------------------
      // Γ ⊢ spawn e1 @ e2 : Unit \ (ef1 ∩ allowed) ∪ ef2
      //
      // where allowed = prims ∪ Read[Global] ∪ Write[Global]
      val regionVar = freshVar(Kind.Eff, loc)
      val regionType = Type.mkRegionToStar(regionVar, loc)
      val anyEff = freshVar(Kind.Eff, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      // A spawned thread may also read and write the global region, but no other region.
      val allowedEffs = Type.mkUnion(Type.PrimitiveEffs, Type.mkRead(Type.Global, loc), Type.mkWrite(Type.Global, loc), loc)
      c.unifyType(e1.eff, Type.mkIntersection(anyEff, allowedEffs, loc), exp1.loc)
      c.expectType(expected = regionType, actual = e2.tpe, exp2.loc)
      val resTpe = Type.Unit
      // `regionVar` should be included but is omitted to allow spawn nesting.
      val resEff = Type.mkUnion(e1.eff, e2.eff, loc)
      InferredAst.Expr.Spawn(e1, e2, resTpe, resEff, loc)

    case Expr.ParYield(frags, exp, loc) =>
      // We don't need to keep the types of the fragments
      // since they are all bound to the patterns

      // The result effect is only the effect of exp
      // because the fragments must all be pure.
      val fs = frags.map(visitParYieldFragment)
      val e = visitExp(exp)
      val resTpe = e.tpe
      val resEff = e.eff
      InferredAst.Expr.ParYield(fs, e, resTpe, resEff, loc)
  }

  /** Generates constraints for the Datalog expression `exp0`. */
  private def visitFixpointExpr(exp0: Expr.FixpointExpr)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): InferredAst.Expr = exp0 match {
    case e: Expr.FixpointConstraintSet => SchemaConstraintGen.visitFixpointConstraintSet(e)
    case e: Expr.FixpointLambda => SchemaConstraintGen.visitFixpointLambda(e)
    case e: Expr.FixpointMerge => SchemaConstraintGen.visitFixpointMerge(e)
    case e: Expr.FixpointQueryWithProvenance => SchemaConstraintGen.visitFixpointQueryWithProvenance(e)
    case e: Expr.FixpointQueryWithSelect => SchemaConstraintGen.visitFixpointQueryWithSelect(e)
    case e: Expr.FixpointSolveWithProject => SchemaConstraintGen.visitFixpointSolveWithProject(e)
    case e: Expr.FixpointInjectInto => SchemaConstraintGen.visitFixpointInjectInto(e)
  }

  /**
    * Returns the given expression `exp0` annotated with its type and effect, but discards its constraints.
    *
    * The expression is visited with a fresh `TypeContext` that is simply thrown away afterwards. None of
    * the constraints generated for `exp0` or its sub-expressions ever reach the solver, so the returned
    * node is *not type checked*: its types and effects are left as the unsolved variables that `visitExp`
    * assigns, and a type error inside `exp0` goes unreported.
    *
    * DANGER: This function silently disables type checking for `exp0`. It must only be used for an
    * expression that is type checked elsewhere, or that cannot be type checked because of an earlier
    * error. Do not use it unless you know exactly why that holds for your expression.
    *
    * Current uses:
    *   - The `select` and `where` clauses of a fixpoint query, in `visitFixpointQueryWithSelect`. The
    *     desugarer copies them into the pseudo-constraint of the query expression, where they are type
    *     checked.
    *   - The scrutinee and the rule bodies of a restrictable choose whose pattern is a
    *     `RestrictableChoosePattern.Error`, in `visitRestrictableChoose` and
    *     `visitRestrictableChooseRuleUnchecked`. The expression is already an error, so it is given fresh
    *     error types instead.
    */
  def visitExpUnchecked(exp0: KindedAst.Expr)(implicit root: KindedAst.Root, flix: Flix): InferredAst.Expr =
    visitExp(exp0)(new TypeContext, root, flix)

  /**
    * Generates constraints for the pattern.
    *
    * Returns the pattern annotated with its type. The type may be a variable which must later be resolved.
    */
  def visitPattern(pat0: KindedAst.Pattern)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.Pattern = {
    implicit val scope: RegionScope = c.getScope
    pat0 match {
      case KindedAst.Pattern.Wild(loc) =>
        val tvar = freshVar(Kind.Star, loc)
        InferredAst.Pattern.Wild(tvar, loc)

      case KindedAst.Pattern.Var(sym, loc) =>
        val resTpe = sym.tvar
        val bnd = InferredAst.Binder(sym, resTpe)
        InferredAst.Pattern.Var(bnd, resTpe, loc)

      case KindedAst.Pattern.Cst(cst, loc) =>
        InferredAst.Pattern.Cst(cst, Type.constantType(cst), loc)

      case KindedAst.Pattern.Tag(symUse, pats, loc) =>
        val decl = root.enums(symUse.sym.enumSym)
        val caze = decl.cases(symUse.sym)
        // We ignore constraints as tag schemes do not have them
        val (_, _, tagType, _) = Scheme.instantiate(caze.sc, loc.asSynthetic)

        // The tag type is a function from the type of variant to the type of the enum.
        val ps = pats.map(visitPattern)
        val tpes = ps.map(_.tpe)
        val resTpe = unifyTagType(tagType, tpes, loc)
        InferredAst.Pattern.Tag(symUse, ps, resTpe, loc)

      case KindedAst.Pattern.Tuple(elms, loc) =>
        val ps = elms.map(visitPattern)
        val resTpe = Type.mkTuple(ps.map(_.tpe), loc)
        InferredAst.Pattern.Tuple(ps, resTpe, loc)

      case KindedAst.Pattern.Record(pats, pat, loc) =>
        val freshRowVar = freshVar(Kind.RecordRow, loc)
        val freshRecord = Type.mkRecord(freshRowVar, loc.asSynthetic)

        val p = visitPattern(pat)
        c.unifyType(freshRecord, p.tpe, loc.asSynthetic)
        val ps = pats.map(visitRecordLabelPattern)
        val patTpes = ps.map(p => (p.label, p.pat.tpe, p.loc))
        val resTpe = mkRecordType(patTpes, freshRowVar, loc)
        InferredAst.Pattern.Record(ps, p, resTpe, loc)

      case KindedAst.Pattern.Error(loc) =>
        val tvar = freshVar(Kind.Star, loc)
        InferredAst.Pattern.Error(tvar, loc)

    }
  }

  /**
    * Unifies the given instantiated tag type `tagType` with the types `tpes` of its terms and returns the type of the enum.
    *
    * The tag type is a function from the types of the terms to the type of the enum.
    * A nullary tag is not a function, but the enum type itself.
    */
  def unifyTagType(tagType: Type, tpes: List[Type], loc: SourceLocation)(implicit c: TypeContext): Type = tpes match {
    case Nil =>
      tagType
    case t :: ts =>
      val enumTpe = tagType.typeConstructor match {
        case Some(TypeConstructor.Arrow(_)) => tagType.arrowResultType
        case _ =>
          // The tag has no terms, but was given some. The constraint below reports the mismatch.
          tagType
      }
      c.unifyType(tagType, Type.mkPureUncurriedArrow(Nel(t, ts), enumTpe, loc), loc)
      enumTpe
  }

  /**
    * Generates constraints for the given extensible match rule.
    *
    * Returns the rule together with the type information of its pattern.
    *
    * See [[visitExtPattern]] for more information on the return type.
    */
  private def visitExtMatchRule(rule: KindedAst.ExtMatchRule)(implicit c: TypeContext, scope: RegionScope, root: KindedAst.Root, flix: Flix): (InferredAst.ExtMatchRule, Either[(Name.Pred, List[Type]), Type.Var]) = rule match {
    case KindedAst.ExtMatchRule(pat, exp, loc) =>
      val (p, patTpe) = visitExtPattern(pat)
      val e = visitExp(exp)
      (InferredAst.ExtMatchRule(p, e, loc), patTpe)
  }

  /**
    * Generates constraints for the patterns inside the ext pattern.
    *
    * Returns the pattern together with either the tag name along with the types of its term patterns or the type
    * variable of the pattern.
    *
    * The [[Either]] type is required since the caller must eventually separate non-tag patterns from tag patterns
    * to build schema rows.
    */
  private def visitExtPattern(pat0: KindedAst.ExtPattern)(implicit c: TypeContext, scope: RegionScope, flix: Flix): (InferredAst.ExtPattern, Either[(Name.Pred, List[Type]), Type.Var]) = pat0 match {
    case ExtPattern.Default(loc) =>
      val tvar = freshVar(Kind.SchemaRow, loc)
      (InferredAst.ExtPattern.Default(loc), Right(tvar))

    case ExtPattern.Tag(label, pats, loc) =>
      val name = Name.Pred(label.name, label.loc)
      val ps = pats.map(visitExtTagPattern)
      (InferredAst.ExtPattern.Tag(label, ps, loc), Left((name, ps.map(_.tpe))))

    case ExtPattern.Error(loc) =>
      val tvar = freshVar(Kind.SchemaRow, loc)
      (InferredAst.ExtPattern.Error(loc), Right(tvar))
  }

  /**
    * Generates constraints for the patterns inside the ext tag pattern.
    *
    * Returns the pattern annotated with its type.
    */
  private def visitExtTagPattern(pat0: KindedAst.ExtTagPattern)(implicit scope: RegionScope, flix: Flix): InferredAst.ExtTagPattern = pat0 match {
    case ExtTagPattern.Wild(loc) =>
      val tvar = freshVar(Kind.Star, loc)
      InferredAst.ExtTagPattern.Wild(tvar, loc)

    case ExtTagPattern.Var(sym, loc) =>
      val resTpe = sym.tvar
      val bnd = InferredAst.Binder(sym, resTpe)
      InferredAst.ExtTagPattern.Var(bnd, resTpe, loc)

    case ExtTagPattern.Unit(loc) =>
      InferredAst.ExtTagPattern.Unit(Type.Unit, loc)

    case ExtTagPattern.Error(loc) =>
      val tvar = freshVar(Kind.Star, loc)
      InferredAst.ExtTagPattern.Error(tvar, loc)
  }

  /**
    * Generates constraints for the patterns inside the record label pattern.
    *
    * Returns the record label pattern annotated with its type.
    */
  private def visitRecordLabelPattern(pat: KindedAst.Pattern.Record.RecordLabelPattern)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.Pattern.Record.RecordLabelPattern = pat match {
    case KindedAst.Pattern.Record.RecordLabelPattern(label, pat1, loc) =>
      // { Label = Pattern ... }
      val p = visitPattern(pat1)
      InferredAst.Pattern.Record.RecordLabelPattern(label, p, p.tpe, loc)
  }

  /**
    * Generates constraints for the given match rule.
    *
    * Returns the rule with its pattern, guard, and body annotated with their types and effects.
    */
  private def visitMatchRule(rule: KindedAst.MatchRule)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.MatchRule = rule match {
    case KindedAst.MatchRule(pat, guard, exp, loc) =>
      val p = visitPattern(pat)
      val g = guard.map {
        case guardExp =>
          val ge = visitExp(guardExp)
          c.expectType(expected = Type.Bool, actual = ge.tpe, guardExp.loc)
          c.expectType(expected = Type.Pure, actual = ge.eff, guardExp.loc)
          ge
      }

      val e = visitExp(exp)
      InferredAst.MatchRule(p, g, e, loc)
  }

  /**
    * Generates constraints for the given catch rule.
    *
    * Returns the rule with its body annotated with its type and effect.
    */
  private def visitCatchRule(rule: KindedAst.CatchRule)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.CatchRule = rule match {
    case KindedAst.CatchRule(sym, clazz, exp, loc) =>
      c.expectType(expected = JavaTypes.flixTypeOf(clazz, sym.loc), sym.tvar, sym.loc)
      val e = visitExp(exp)
      val bnd = InferredAst.Binder(sym, JavaTypes.flixTypeOf(clazz, loc))
      InferredAst.CatchRule(bnd, clazz, e, loc)
  }

  /**
    * Generates constraints unifying the given expected and actual formal parameters.
    */
  private def unifyFormalParams(op: Symbol.OpSym, expected: List[Type], actual: List[KindedAst.FormalParam])(implicit c: TypeContext): Unit = {
    // length check done in Resolver
    c.expectTypeArguments(op, expectedTypes = expected, actualTypes = actual.map(_.tpe), actual.map(_.loc))
  }

  /**
    * Generates constraints for the given handler rule.
    *
    * Returns the body's type and the body's effect.
    *
    * @param tryBlockTpe        the type of the try-block associated with the handler
    * @param continuationEffect the effect of the continuation
    * @param effectSubst        the shared instantiation of the effect's type parameters
    */
  private def visitHandlerRule(rule: KindedAst.HandlerRule, tryBlockTpe: Type, continuationEffect: Type, effectSubst: Substitution)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.HandlerRule = rule match {
    case KindedAst.HandlerRule(symUse, actualFparams0, body, loc) =>
      val effect = root.effects(symUse.sym.eff)
      val ops = effect.ops.map(op => op.sym -> op).toMap
      // The effect parameters have already been instantiated once for the enclosing handler.
      // Don't need to handle unknown op because resolver would have caught this
      // The last formal parameter is the resumption, the rest correspond to the operation's parameters.
      val actualFparams = actualFparams0.init
      val resumptionFparam = actualFparams0.last
      ops(symUse.sym) match {
        case KindedAst.Op(_, KindedAst.Spec(_, _, _, _, expectedFparams, _, opTpe, _, _, _), _) =>
          val expectedParamTypes = expectedFparams.toList.map(fparam => effectSubst(fparam.tpe))
          val resumptionArgType = effectSubst(opTpe)
          val resumptionResType = tryBlockTpe
          val resumptionEff = continuationEffect
          val expectedResumptionType = Type.mkArrowWithEffect(resumptionArgType, resumptionEff, resumptionResType, loc.asSynthetic)
          unifyFormalParams(symUse.sym, expected = expectedParamTypes, actual = actualFparams)
          c.expectType(expected = expectedResumptionType, actual = resumptionFparam.tpe, resumptionFparam.loc)
          val e = visitExp(body)
          val fps = actualFparams0.map(visitFormalParam)
          InferredAst.HandlerRule(symUse, fps, e, loc)
      }
  }

  /**
    * Returns the given formal parameter `fparam0` annotated with the type of its binder.
    */
  private def visitFormalParam(fparam0: KindedAst.FormalParam): InferredAst.FormalParam = fparam0 match {
    case KindedAst.FormalParam(sym, tpe, src, loc) =>
      val bnd = InferredAst.Binder(sym, tpe)
      InferredAst.FormalParam(bnd, tpe, src, loc)
  }

  /**
    * Generates constraints for the JVM constructor.
    */
  private def visitJvmConstructor(constructor: KindedAst.JvmConstructor)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.JvmConstructor = constructor match {
    case KindedAst.JvmConstructor(exp, returnTpe, eff, loc) =>
      val e = visitExp(exp)
      c.expectType(expected = returnTpe, actual = e.tpe, exp.loc)
      c.expectType(expected = eff, actual = e.eff, exp.loc)
      InferredAst.JvmConstructor(e, returnTpe, eff, loc)
  }

  /**
    * Generates constraints for the JVM method.
    */
  private def visitJvmMethod(method: KindedAst.JvmMethod)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.JvmMethod = method match {
    case KindedAst.JvmMethod(ann, ident, fparams, exp, returnTpe, eff, loc) =>
      // Constrain each formal parameter to its declared type.
      fparams.foreach(fp => c.unifyType(fp.sym.tvar, fp.tpe, fp.loc))
      val fps = fparams.map(visitFormalParam)
      val e = visitExp(exp)
      c.expectType(expected = returnTpe, actual = e.tpe, exp.loc)
      c.expectType(expected = eff, actual = e.eff, exp.loc)
      InferredAst.JvmMethod(ann, ident, fps, e, returnTpe, eff, loc)
  }

  /**
    * Generates constraints for the SelectChannelRule.
    *
    * Returns the rule with its channel and body annotated with their types and effects.
    */
  private def visitSelectRule(sr0: KindedAst.SelectChannelRule)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.SelectChannelRule = {
    sr0 match {
      case KindedAst.SelectChannelRule(sym, chan, body, loc) =>
        val e1 = visitExp(chan)
        val e2 = visitExp(body)
        c.unifyType(e1.tpe, Type.mkReceiver(sym.tvar, sym.loc), sym.loc)
        val bnd = InferredAst.Binder(sym, e1.tpe)
        InferredAst.SelectChannelRule(bnd, e1, e2, loc)
    }
  }

  /**
    * Generates constraints for the given ParYieldFragment.
    */
  private def visitParYieldFragment(frag: KindedAst.ParYieldFragment)(implicit c: TypeContext, root: KindedAst.Root, flix: Flix): InferredAst.ParYieldFragment = frag match {
    case KindedAst.ParYieldFragment(pat, exp, loc) =>
      val p = visitPattern(pat)
      val e = visitExp(exp)
      c.unifyType(p.tpe, e.tpe, loc)
      c.expectType(expected = Type.Pure, actual = e.eff, exp.loc)
      InferredAst.ParYieldFragment(p, e, loc)
  }

  /**
    * Builds a record type from the given fields and rest type.
    *
    * The rest type represents the "tail" of the record.
    */
  private def mkRecordType(patTypes: List[(Name.Label, Type, SourceLocation)], rest: Type, loc: SourceLocation): Type = {
    val ps = patTypes.foldRight(rest) {
      case ((lbl, t, l), acc) => Type.mkRecordRowExtend(
        lbl, t, acc, l)
    }
    Type.mkRecord(ps, loc)
  }

  /**
    * Returns the case of an effect family corresponding to the given symbol.
    */
  private def lookupEffectCase(sym: Symbol.EffCaseSym, loc: SourceLocation)(implicit root: KindedAst.Root): KindedAst.EffectCase = {
    root.effects(sym.eff).cases.find(_.sym == sym)
      .getOrElse(throw InternalCompilerException(s"Unexpected missing case $sym in effect ${sym.eff}", loc))
  }

  /**
    * Returns the operation corresponding to the given symbol.
    */
  private def lookupOp(sym: Symbol.OpSym, loc: SourceLocation)(implicit root: KindedAst.Root): KindedAst.Op = {
    val eff = root.effects(sym.eff)
    eff.ops.find(_.sym == sym)
      .getOrElse(throw InternalCompilerException(s"Unexpected missing operation $sym in effect ${sym.eff}", loc))
  }

  /**
    * Converts the given type to a free variable if it is `Void`.
    *
    * Otherwise, returns the given type.
    *
    * This is used for operation return types, which cannot be polymorphic.
    */
  private def generalizeVoid(t: Type)(implicit c: TypeContext, flix: Flix): Type = {
    implicit val scope: RegionScope = c.getScope
    t.typeConstructor match {
      case Some(TypeConstructor.Void) =>
        // The operation type is `Void`. Flix does not have subtyping, but here we want something close to it.
        // Hence, we treat `Void` as a fresh type variable.
        // An alternative would be to allow empty pattern matches, but that is cumbersome.
        Type.freshVar(Kind.Star, t.loc, VarText.Absent)
      case _ => t
    }
  }

  /**
    * Instantiates the scheme of the struct corresponding to `sym` in `structs`.
    *
    * Returns a map from each field symbol to its mutability and instantiated type, the type of the
    * instantiated struct, and the instantiated region variable of the struct.
    *
    * For example, for the struct `struct S[v, r] { a: v, b: Int32 }` where `v` instantiates to `v'` and `r` instantiates to `r'`:
    *   - The first element of the return tuple is a map with entries `a -> (false, v')` and `b -> (false, Int32)`.
    *   - The second element of the return tuple is (locations omitted) `Apply(Apply(Cst(Struct(S)), v'), r')`.
    *   - The third element of the return tuple is `r'`.
    *
    * Every struct has a region parameter and it is always the last type parameter: the parser requires
    * at least one type parameter, and the kinder adds a synthetic region parameter if the user left them out.
    */
  private def instantiateStruct(sym: Symbol.StructSym, structs: Map[Symbol.StructSym, KindedAst.Struct])(implicit c: TypeContext, flix: Flix): (Map[Symbol.StructFieldSym, (Boolean, Type)], Type, Type.Var) = {
    implicit val scope: RegionScope = c.getScope
    val struct = structs(sym)
    val regionTparam = struct.tparams.lastOption match {
      case Some(tparam) => tparam
      case None => throw InternalCompilerException(s"Unexpected struct '$sym' without a region parameter", struct.loc)
    }
    if (regionTparam.sym.kind != Kind.Eff) {
      throw InternalCompilerException(s"Unexpected kind ${regionTparam.sym.kind} of the region parameter of struct '$sym'. Expected `${Kind.Eff}`", struct.loc)
    }
    val (_, _, tpe, substMap) = Scheme.instantiate(struct.sc, struct.loc)
    val subst = Substitution(substMap)
    val instantiatedFields = struct.fields.map {
      case KindedAst.StructField(_, mod, fieldSym, fieldTpe, _) =>
        fieldSym -> (mod.isMutable, subst(fieldTpe))
    }
    val regionVar = substMap(regionTparam.sym)
    (instantiatedFields.toMap, tpe, regionVar)
  }

  /**
    * Returns `true` if `exp` is the body of a curried lambda, i.e. if `exp` is itself a lambda.
    *
    * A match-lambda `match p -> e` desugars to `x -> match x { case p => e }`, so a match on a variable
    * whose only rule has no guard is looked through to the body `e` of that rule.
    */
  @tailrec
  private def isCurriedLambdaBody(exp: KindedAst.Expr): Boolean = exp match {
    case Expr.Lambda(_, _, _) => true
    case Expr.Match(Expr.Var(_, _), List(KindedAst.MatchRule(_, None, body, _)), _) => isCurriedLambdaBody(body)
    case _ => false
  }

  /** Returns `true` if `exp` is a JVM interop invocation (constructor, method, or static method). */
  private def isJvmInvoke(exp: KindedAst.Expr): Boolean = exp match {
    case _: Expr.InvokeConstructor => true
    case _: Expr.InvokeSuperConstructor => true
    case _: Expr.InvokeMethod => true
    case _: Expr.InvokeSuperMethod => true
    case _: Expr.InvokeStaticMethod => true
    case _ => false
  }

  /** Returns a fresh variable with a synthetic location. */
  /**
    * Returns the effect of a lambda or local def whose body has the effect `eff`, according to `bound`.
    *
    * With [[EffectBound.Exact]] the function has exactly the effect of its body. With [[EffectBound.Upper]]
    * the function has a fresh effect variable of which the effect of the body must be a subeffect, so the
    * function may be given a larger effect than its body. An upper bound is treated as exact if the
    * context has sub-effecting disabled, i.e. inside a def annotated `@NoSubEff`.
    */
  private def mkBoundedEff(bound: EffectBound, eff: Type, loc: SourceLocation)(implicit c: TypeContext, scope: RegionScope, flix: Flix): Type = bound match {
    case EffectBound.Exact => eff
    case EffectBound.Upper if !c.subEffecting => eff
    case EffectBound.Upper =>
      val evar = freshVar(Kind.Eff, loc)
      c.subEff(eff, evar, loc)
      evar
  }

  private def freshVar(k: Kind, loc: SourceLocation)(implicit scope: RegionScope, flix: Flix): Type.Var =
    Type.freshVar(k, loc.asSynthetic)

  /**
    * Returns the given type `tpe` if it requires neither reduction nor canonicalization.
    *
    * Otherwise returns a fresh type variable that is constrained to be equal to `tpe`.
    */
  private def mkResolvable(tpe: Type, loc: SourceLocation)(implicit c: TypeContext, scope: RegionScope, flix: Flix): Type = {
    if (requiresReductionOrCanonicalization(tpe)) {
      val tvar = freshVar(tpe.kind, loc)
      c.unifyType(tvar, tpe, loc)
      tvar
    } else {
      tpe
    }
  }

  /**
    * Returns the union of the effect `eff` and the effects `effs` of the sub-expressions.
    *
    * If `eff` requires reduction or canonicalization then the union is instead the solution to a fresh effect variable.
    *
    * The effects `effs` require neither, by construction.
    */
  private def mkResolvableEff(eff: Type, effs: List[Type], loc: SourceLocation)(implicit c: TypeContext, scope: RegionScope, flix: Flix): Type = {
    val union = Type.mkUnion(eff, effs, loc)
    if (requiresReductionOrCanonicalization(eff)) {
      val evar = freshVar(Kind.Eff, loc)
      c.unifyType(evar, union, loc)
      evar
    } else {
      union
    }
  }

  /**
    * Returns the effect `eff` with every type constant located at `loc`.
    *
    * The declared effect of a def, signature or operation is located at its declaration. A call moves it to the call, like its
    * trait constraints, so that effect provenance can point at the call where the effect enters the program.
    */
  private def relocate(eff: Type, loc: SourceLocation): Type = eff match {
    case Type.Cst(tc, _) => Type.Cst(tc, loc)
    case Type.Apply(tpe1, tpe2, l) => Type.Apply(relocate(tpe1, loc), relocate(tpe2, loc), l)
    case Type.Alias(symUse, args, tpe, l) => Type.Alias(symUse, args, relocate(tpe, loc), l)
    case _ => eff
  }

  /**
    * Returns `true` if the constraint solver must reduce or canonicalize the given type `tpe`.
    *
    * That is the case if `tpe` contains:
    *
    *   - an associated type or a Java type, which the constraint solver must reduce, or
    *   - an application of a polymorphic effect, which the constraint solver must canonicalize.
    */
  private def requiresReductionOrCanonicalization(tpe: Type): Boolean = tpe match {
    case Type.Var(_, _) => false
    case Type.Cst(_, _) => false
    case Type.Apply(Type.Cst(TypeConstructor.Effect(_, _), _), _, _) => true
    case Type.Apply(tpe1, tpe2, _) => requiresReductionOrCanonicalization(tpe1) || requiresReductionOrCanonicalization(tpe2)
    case Type.Alias(_, _, t, _) => requiresReductionOrCanonicalization(t)
    case Type.AssocType(_, _, _, _) => true
    case Type.JvmToType(_, _) => true
    case Type.JvmToEff(_, _) => true
    case Type.UnresolvedJvmType(_, _) => true
  }
}
