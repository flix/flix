/*
 *  Copyright 2017 Magnus Madsen and Jason Mittertreiner
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.TypedAst.*
import ca.uwaterloo.flix.language.ast.TypedAst.Predicate.Head
import ca.uwaterloo.flix.language.ast.shared.LabelledPrecedenceGraph.{Label, LabelledEdge}
import ca.uwaterloo.flix.language.ast.shared.{Fixity, LabelledPrecedenceGraph, Polarity, RegionScope}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.errors.StratificationError
import ca.uwaterloo.flix.language.phase.PredDeps.termTypesAndDenotation
import ca.uwaterloo.flix.language.phase.typer.ConstraintSolver2
import ca.uwaterloo.flix.util.collection.{ListOps, OptionOps}
import ca.uwaterloo.flix.util.{ParOps, Result}

import java.util.concurrent.ConcurrentLinkedQueue
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*

/**
  * The stratification phase breaks constraints into strata.
  *
  * "Formally, rules are stratified if whenever there is a rule with
  * head predicate p and a negated subgoal with predicate q, there is
  * no path in the dependency graph from p to q" -- Ullman 132
  *
  * A negated subgoal is generalized here to a subgoal that is negated
  * or fixed, collectively called a strong dependency.
  *
  * Reports a [[StratificationError]] if the constraints cannot be stratified.
  */
object Stratifier {
  /**
    * Returns a stratified version of the given AST `root`.
    */
  def run(root: Root)(implicit flix: Flix): (Root, List[StratificationError]) = flix.phase("Stratifier") {
    // Construct a new shared context.
    implicit val sctx: SharedContext = SharedContext.mk()

    implicit val g: LabelledPrecedenceGraph = root.precedenceGraph
    implicit val r: Root = root

    // Compute the stratification at every datalog expression in the ast.
    val ds = ParOps.parMapValues(root.defs)(defn => flix.profile(defn.sym, defn.loc)(visitDef(defn)))
    val is = ParOps.parMapValueList(root.instances)(visitInstance)
    val ts = ParOps.parMapValues(root.traits)(visitTrait)

    (root.copy(defs = ds, instances = is, traits = ts), sctx.errors.asScala.toList)
  }

  /**
    * Performs Stratification of the given trait `t0`.
    */
  private def visitTrait(t0: TypedAst.Trait)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): TypedAst.Trait = {
    val ns = t0.sigs.map(visitSig)
    t0.copy(sigs = ns)
  }

  /**
    * Performs Stratification of the given sig `s0`.
    */
  private def visitSig(s0: TypedAst.Sig)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): TypedAst.Sig = {
    val newExp = s0.exp.map(visitExp)
    s0.copy(exp = newExp)
  }

  /**
    * Performs Stratification of the given instance `i0`.
    */
  private def visitInstance(i0: TypedAst.Instance)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): TypedAst.Instance = {
    val ds = i0.defs.map(visitDef)
    i0.copy(defs = ds)
  }

  /**
    * Performs stratification of the given definition `def0`.
    */
  private def visitDef(def0: Def)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Def = {
    val e = visitExp(def0.exp)
    def0.copy(exp = e)
  }

  /**
    * Performs stratification of the given expression `exp0`.
    */
  private def visitExp(exp0: Expr)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Expr = exp0 match {
    case Expr.Cst(_, _, _) => exp0

    case Expr.Var(_, _, _) => exp0

    case Expr.Val(_, _, _) => exp0

    case Expr.Hole(_, _, _, _, _) => exp0

    case Expr.HoleWithExp(exp, env, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.HoleWithExp(e, env, tpe, eff, loc)

    case Expr.OpenAs(sym, exp, tpe, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.OpenAs(sym, e, tpe, loc)

    case Expr.Use(sym, alias, exp, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Use(sym, alias, e, loc)

    case Expr.Lambda(fparam, exp, tpe, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Lambda(fparam, e, tpe, loc)

    case e: Expr.ApplyExpr => visitApplyExpr(e)

    case Expr.Unary(sop, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Unary(sop, e, tpe, eff, loc)

    case Expr.Binary(sop, exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.Binary(sop, e1, e2, tpe, eff, loc)

    case Expr.Let(sym, exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.Let(sym, e1, e2, tpe, eff, loc)

    case Expr.LocalDef(ann, sym, fparams, exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.LocalDef(ann, sym, fparams, e1, e2, tpe, eff, loc)

    case Expr.Region(sym, regionVar, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Region(sym, regionVar, e, tpe, eff, loc)

    case Expr.IfThenElse(exp1, exp2, exp3, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      if ((e1 eq exp1) && (e2 eq exp2) && (e3 eq exp3)) exp0 else Expr.IfThenElse(e1, e2, e3, tpe, eff, loc)

    case Expr.Stm(exps, exp, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      val e = visitExp(exp)
      if ((es eq exps) && (e eq exp)) exp0 else Expr.Stm(es, e, tpe, eff, loc)

    case Expr.Discard(exp, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Discard(e, eff, loc)

    case Expr.Match(exp, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = ListOps.mapWithReuse(rules)(visitMatchRule)
      if ((e eq exp) && (rs eq rules)) exp0 else Expr.Match(e, rs, tpe, eff, loc)

    case Expr.RestrictableChoose(star, exp, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitRestrictableChooseRule)
      Expr.RestrictableChoose(star, e, rs, tpe, eff, loc)

    case Expr.ExtMatch(exp, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitExtMatchRule)
      Expr.ExtMatch(e, rs, tpe, eff, loc)

    case e: Expr.DataExpr => visitDataExpr(e)

    case Expr.Ascribe(exp, expectedType, expectedEff, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Ascribe(e, expectedType, expectedEff, tpe, eff, loc)

    case Expr.InstanceOf(exp, clazz, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.InstanceOf(e, clazz, loc)

    case Expr.CheckedCast(cast, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.CheckedCast(cast, e, tpe, eff, loc)

    case Expr.UncheckedCast(exp, declaredType, declaredEff, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.UncheckedCast(e, declaredType, declaredEff, tpe, eff, loc)

    case Expr.Unsafe(exp, runEff, asEff, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Unsafe(e, runEff, asEff, tpe, eff, loc)

    case Expr.TryCatch(exp, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitTryCatchRule)
      Expr.TryCatch(e, rs, tpe, eff, loc)

    case Expr.Throw(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Throw(e, tpe, eff, loc)

    case Expr.Handler(symUse, rules, bodyTpe, bodyEff, handledEff, tpe, loc) =>
      val rs = rules.map(visitRunWithRule)
      Expr.Handler(symUse, rs, bodyTpe, bodyEff, handledEff, tpe, loc)

    case Expr.Intercept(exp, symUse, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = ListOps.mapWithReuse(rules) {
        case rule =>
          val body = visitExp(rule.exp)
          if (body eq rule.exp) rule else rule.copy(exp = body)
      }
      if ((e eq exp) && (rs eq rules)) exp0 else Expr.Intercept(e, symUse, rs, tpe, eff, loc)

    case Expr.RunWith(exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.RunWith(e1, e2, tpe, eff, loc)

    case e: Expr.JvmExpr => visitJvmExpr(e)

    case e: Expr.ChannelExpr => visitChannelExpr(e)

    case e: Expr.FixpointExpr => visitFixpointExpr(e)

    case Expr.Error(_, _, _) =>
      exp0
  }

  /** Performs stratification of the application `exp0`. */
  private def visitApplyExpr(exp0: Expr.ApplyExpr)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Expr = exp0 match {
    case Expr.ApplyClo(exp1, exp2, tpe, eff, pos, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.ApplyClo(e1, e2, tpe, eff, pos, loc)

    case Expr.ApplyDef(symUse, exps, targs, itpe, tpe, eff, pos, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.ApplyDef(symUse, es, targs, itpe, tpe, eff, pos, loc)

    case Expr.ApplyLocalDef(symUse, exps, arrowTpe, tpe, eff, pos, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.ApplyLocalDef(symUse, es, arrowTpe, tpe, eff, pos, loc)

    case Expr.ApplyOp(sym, exps, tpe, eff, pos, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.ApplyOp(sym, es, tpe, eff, pos, loc)

    case Expr.ApplySig(symUse, exps, targ, targs, itpe, tpe, eff, pos, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.ApplySig(symUse, es, targ, targs, itpe, tpe, eff, pos, loc)
  }

  /** Performs stratification of the data expression `exp0`: tags, tuples, records, arrays, structs, vectors and lazy values. */
  private def visitDataExpr(exp0: Expr.DataExpr)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Expr = exp0 match {
    case Expr.Tag(symUse, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.Tag(symUse, es, tpe, eff, loc)

    case Expr.EffectCase(symUse, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.EffectCase(symUse, es, tpe, eff, loc)

    case Expr.RestrictableTag(symUse, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.RestrictableTag(symUse, es, tpe, eff, loc)

    case Expr.ExtTag(label, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.ExtTag(label, es, tpe, eff, loc)

    case Expr.Tuple(exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.Tuple(es, tpe, eff, loc)

    case Expr.RecordSelect(exp, label, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.RecordSelect(e, label, tpe, eff, loc)

    case Expr.RecordExtend(label, exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.RecordExtend(label, e1, e2, tpe, eff, loc)

    case Expr.RecordRestrict(label, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.RecordRestrict(label, e, tpe, eff, loc)

    case Expr.ArrayLit(exps, exp, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      val e = visitExp(exp)
      if ((es eq exps) && (e eq exp)) exp0 else Expr.ArrayLit(es, e, tpe, eff, loc)

    case Expr.ArrayNew(exp1, exp2, exp3, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      if ((e1 eq exp1) && (e2 eq exp2) && (e3 eq exp3)) exp0 else Expr.ArrayNew(e1, e2, e3, tpe, eff, loc)

    case Expr.ArrayLoad(exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.ArrayLoad(e1, e2, tpe, eff, loc)

    case Expr.ArrayLength(exp, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.ArrayLength(e, eff, loc)

    case Expr.ArrayStore(exp1, exp2, exp3, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      if ((e1 eq exp1) && (e2 eq exp2) && (e3 eq exp3)) exp0 else Expr.ArrayStore(e1, e2, e3, eff, loc)

    case Expr.ArraySlice(exp1, exp2, exp3, exp4, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      val e4 = visitExp(exp4)
      if ((e1 eq exp1) && (e2 eq exp2) && (e3 eq exp3) && (e4 eq exp4)) exp0 else Expr.ArraySlice(e1, e2, e3, e4, tpe, eff, loc)

    case Expr.StructNew(sym, fields0, region0, tpe, eff, loc) =>
      val fields = ListOps.mapWithReuse(fields0) { case p@(name, e0) =>
        val e = visitExp(e0)
        if (e eq e0) p else name -> e
      }
      val region = OptionOps.mapWithReuse(region0)(visitExp)
      if ((fields eq fields0) && (region eq region0)) exp0 else Expr.StructNew(sym, fields, region, tpe, eff, loc)

    case Expr.StructGet(e0, field, tpe, eff, loc) =>
      val e = visitExp(e0)
      if (e eq e0) exp0 else Expr.StructGet(e, field, tpe, eff, loc)

    case Expr.StructPut(exp1, field, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.StructPut(e1, field, e2, tpe, eff, loc)

    case Expr.VectorLit(exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.VectorLit(es, tpe, eff, loc)

    case Expr.VectorLoad(exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.VectorLoad(e1, e2, tpe, eff, loc)

    case Expr.VectorLength(exp, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.VectorLength(e, loc)

    case Expr.Lazy(exp, tpe, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Lazy(e, tpe, loc)

    case Expr.Force(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.Force(e, tpe, eff, loc)
  }

  /** Performs stratification of the Java interop expression `exp0`. */
  private def visitJvmExpr(exp0: Expr.JvmExpr)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Expr = exp0 match {
    case Expr.InvokeConstructor(constructor, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.InvokeConstructor(constructor, es, tpe, eff, loc)

    case Expr.InvokeSuperConstructor(constructor, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.InvokeSuperConstructor(constructor, es, tpe, eff, loc)

    case Expr.InvokeMethod(method, exp, exps, tpe, eff, loc) =>
      val e = visitExp(exp)
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if ((e eq exp) && (es eq exps)) exp0 else Expr.InvokeMethod(method, e, es, tpe, eff, loc)

    case Expr.InvokeSuperMethod(method, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.InvokeSuperMethod(method, es, tpe, eff, loc)

    case Expr.InvokeStaticMethod(method, exps, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.InvokeStaticMethod(method, es, tpe, eff, loc)

    case Expr.GetField(field, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.GetField(field, e, tpe, eff, loc)

    case Expr.PutField(field, exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.PutField(field, e1, e2, tpe, eff, loc)

    case Expr.GetStaticField(_, _, _, _) =>
      exp0

    case Expr.PutStaticField(field, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.PutStaticField(field, e, tpe, eff, loc)

    case Expr.NewObject(sym, clazz, tpe, eff, constructors, methods, loc) =>
      val cs = constructors.map(visitJvmConstructor)
      val ms = methods.map(visitJvmMethod)
      Expr.NewObject(sym, clazz, tpe, eff, cs, ms, loc)
  }

  /** Performs stratification of the channel or concurrency expression `exp0`. */
  private def visitChannelExpr(exp0: Expr.ChannelExpr)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Expr = exp0 match {
    case Expr.NewChannel(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.NewChannel(e, tpe, eff, loc)

    case Expr.GetChannel(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      if (e eq exp) exp0 else Expr.GetChannel(e, tpe, eff, loc)

    case Expr.PutChannel(exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.PutChannel(e1, e2, tpe, eff, loc)

    case Expr.SelectChannel(rules, exp, tpe, eff, loc) =>
      val e = exp.map(visitExp)
      val rs = rules.map(visitSelectChannelRule)
      Expr.SelectChannel(rs, e, tpe, eff, loc)

    case Expr.Spawn(exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.Spawn(e1, e2, tpe, eff, loc)

    case Expr.ParYield(frags, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      val fs = frags.map(visitParYieldFragment)
      Expr.ParYield(fs, e, tpe, eff, loc)
  }

  /** Performs stratification of the Datalog expression `exp0`. Constraint sets, lambdas, merges and solves are stratified here. */
  private def visitFixpointExpr(exp0: Expr.FixpointExpr)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): Expr = exp0 match {
    case Expr.FixpointConstraintSet(cs0, tpe, loc) =>
      // Compute the stratification.
      stratify(g, tpe, loc)
      val cs = cs0.map(reorder)
      Expr.FixpointConstraintSet(cs, tpe, loc)

    case Expr.FixpointLambda(_, _, tpe, _, loc) =>
      // Compute the stratification.
      stratify(g, tpe, loc)
      exp0

    case Expr.FixpointMerge(exp1, exp2, tpe, eff, loc) =>
      // Compute the stratification.
      stratify(g, tpe, loc)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) exp0 else Expr.FixpointMerge(e1, e2, tpe, eff, loc)

    case Expr.FixpointQueryWithProvenance(exps, Head.Atom(pred, den, terms, tpe2, loc2), withh, tpe1, eff1, loc1) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      val ts = ListOps.mapWithReuse(terms)(visitExp)
      if ((es eq exps) && (ts eq terms)) exp0
      else Expr.FixpointQueryWithProvenance(es, Head.Atom(pred, den, ts, tpe2, loc2), withh, tpe1, eff1, loc1)

    case Expr.FixpointQueryWithSelect(exps, queryExp, selects, from, where, pred, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      val qe = visitExp(queryExp)
      val ss = ListOps.mapWithReuse(selects)(visitExp)
      val w = ListOps.mapWithReuse(where)(visitExp)
      if ((es eq exps) && (qe eq queryExp) && (ss eq selects) && (w eq where)) exp0
      else Expr.FixpointQueryWithSelect(es, qe, ss, from, w, pred, tpe, eff, loc)

    case Expr.FixpointSolveWithProject(exps, optPreds, mode, tpe, eff, loc) =>
      // Compute the stratification.
      stratify(g, tpe, loc)
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.FixpointSolveWithProject(es, optPreds, mode, tpe, eff, loc)

    case Expr.FixpointInjectInto(exps, predsAndArities, tpe, eff, loc) =>
      val es = ListOps.mapWithReuse(exps)(visitExp)
      if (es eq exps) exp0 else Expr.FixpointInjectInto(es, predsAndArities, tpe, eff, loc)
  }

  private def visitMatchRule(rule: MatchRule)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): MatchRule = rule match {
    case MatchRule(pat, exp1, exp2, loc) =>
      val e1 = OptionOps.mapWithReuse(exp1)(visitExp)
      val e2 = visitExp(exp2)
      if ((e1 eq exp1) && (e2 eq exp2)) rule else MatchRule(pat, e1, e2, loc)
  }

  private def visitRestrictableChooseRule(rule: RestrictableChooseRule)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): RestrictableChooseRule = rule match {
    case RestrictableChooseRule(pat, exp1) =>
      val e1 = visitExp(exp1)
      RestrictableChooseRule(pat, e1)
  }

  private def visitExtMatchRule(rule: ExtMatchRule)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): ExtMatchRule = rule match {
    case ExtMatchRule(pat, exp, loc) =>
      val e1 = visitExp(exp)
      ExtMatchRule(pat, e1, loc)
  }

  private def visitTryCatchRule(rule: CatchRule)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): CatchRule = rule match {
    case CatchRule(sym, clazz, exp1, loc) =>
      val e1 = visitExp(exp1)
      CatchRule(sym, clazz, e1, loc)
  }

  private def visitRunWithRule(rule: HandlerRule)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): HandlerRule = rule match {
    case HandlerRule(op, fparams, exp1, loc) =>
      val e1 = visitExp(exp1)
      HandlerRule(op, fparams, e1, loc)
  }

  private def visitJvmConstructor(constructor: JvmConstructor)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): JvmConstructor = constructor match {
    case JvmConstructor(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      JvmConstructor(e, tpe, eff, loc)
  }

  private def visitJvmMethod(method: JvmMethod)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): JvmMethod = method match {
    case JvmMethod(ann, ident, fparams, exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      JvmMethod(ann, ident, fparams, e, tpe, eff, loc)
  }

  private def visitSelectChannelRule(rule: SelectChannelRule)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): SelectChannelRule = rule match {
    case SelectChannelRule(sym, exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      SelectChannelRule(sym, e1, e2, loc)
  }

  private def visitParYieldFragment(frag: ParYieldFragment)(implicit g: LabelledPrecedenceGraph, sctx: SharedContext, root: Root, flix: Flix): ParYieldFragment = frag match {
    case ParYieldFragment(pat, exp1, loc1) =>
      val e1 = visitExp(exp1)
      ParYieldFragment(pat, e1, loc1)
  }

  /**
    * Reorders a constraint such that its negated atoms and loop predicates occur last.
    */
  private def reorder(c0: Constraint): Constraint = {
    /**
      * Returns `true` if the body predicate is negated.
      */
    def isNegativeOrLoop(p: Predicate.Body): Boolean = p match {
      case Predicate.Body.Atom(_, _, Polarity.Negative, _, _, _, _) => true
      case Predicate.Body.Functional(_, _, _) => true
      case _ => false
    }

    // Order the predicates from first to last.
    val last = c0.body filter isNegativeOrLoop
    val first = c0.body filterNot isNegativeOrLoop

    // Reassemble the constraint.
    c0.copy(body = first ::: last)
  }

  /**
    * Computes the stratification of the given labelled graph `g` for the given row type `tpe` at the given source location `loc`.
    */
  private def stratify(g: LabelledPrecedenceGraph, tpe: Type, loc: SourceLocation)(implicit sctx: SharedContext, root: Root, flix: Flix): Unit = {
    // The key is the set of predicates that occur in the row type.
    val key = predicateSymbolsOf(tpe)

    // Compute the restricted labelled graph.
    val rg = g.restrict(key, labelEq(_, _))

    // Compute the stratification.
    UllmansAlgorithm.stratify(labelledGraphToDependencyGraph(rg), tpe, loc) match {
      case Result.Ok(_) => ()
      case Result.Err(e) =>
        sctx.errors.add(e)
        ()
    }
  }

  /**
    * Returns the map of predicates that appears in the given Schema `tpe`.
    */
  private def predicateSymbolsOf(tpe: Type): Map[Name.Pred, Label] = {
    @tailrec
    def visitType(tpe: Type, acc: Map[Name.Pred, Label]): Map[Name.Pred, Label] = tpe match {
      case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.SchemaRowExtend(pred), _), predType, _), rest, _) =>
        val (terms, labelDen) = termTypesAndDenotation(predType)
        val label = Label(pred, labelDen, terms.length, terms)
        visitType(rest, acc + (pred -> label))
      case _ => acc
    }

    Type.eraseAliases(tpe) match {
      case Type.Apply(Type.Cst(TypeConstructor.Schema, _), schemaRow, _) => visitType(schemaRow, Map.empty)
      case _ =>
        // We would like to assume that `tpe` must be a schema type. However, because type inference is resilient it is
        // possible that the stratifier is run on an expression where type inference was only partially successful.
        // Hence we may arrive here. If that happens there is nothing to be done.
        Map.empty
    }
  }

  /**
    * Returns `true` if the two given labels `l1` and `l2` are considered equal.
    */
  private def labelEq(l1: Label, l2: Label)(implicit root: Root, flix: Flix): Boolean = {
    l1.pred == l2.pred &&
      l1.den == l2.den &&
      l1.arity == l2.arity &&
      unifiableTermTypes(l1, l2)
  }

  /**
    * Returns `true` if `l1` and `l2` have unifiable term types.
    *
    * N.B.: The two must have the same number of terms.
    */
  private def unifiableTermTypes(l1: Label, l2: Label)(implicit root: Root, flix: Flix): Boolean = {
    l1.terms.zip(l2.terms).forall {
      case (t1, t2) => ConstraintSolver2.fullyUnify(t1, t2, RegionScope.Top, RigidityEnv.empty)(root.eqEnv, flix).isDefined // TODO ASSOC-TYPES empty right? // TODO LEVELS top OK?
    }
  }

  /**
    * Computes the dependency graph from the labelled graph, throwing the labels away.
    * If a labelled edge is either negative or fixed it is transformed to a strong edge.
    */
  private def labelledGraphToDependencyGraph(g: LabelledPrecedenceGraph): UllmansAlgorithm.DependencyGraph =
    g.edges.map {
      case LabelledEdge(head, Polarity.Positive, Fixity.Loose, _, body, loc) =>
        // Positive, loose edges require that the strata of the head is equal to,
        // or below, the strata of the body hence a weak edge.
        UllmansAlgorithm.DependencyEdge.Weak(head, body, loc)
      case LabelledEdge(head, _, _, _, body, loc) =>
        // Edges that are either negatively bound or fixed are strong since they require
        // that the strata of the head is strictly higher than the strata of the body.
        UllmansAlgorithm.DependencyEdge.Strong(head, body, loc)
    }.toSet

  private object SharedContext {
    /**
      * Returns a fresh shared context.
      */
    def mk(): SharedContext = new SharedContext(new ConcurrentLinkedQueue())
  }

  /**
    * A global shared context. Must be thread-safe.
    *
    * @param errors the errors in the AST, if any.
    */
  private case class SharedContext(errors: ConcurrentLinkedQueue[StratificationError])

}
