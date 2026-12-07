/*
 * Copyright 2025 Chenhao Gao
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.TypedAst.Pattern.Record
import ca.uwaterloo.flix.language.ast.TypedAst.Predicate.Body
import ca.uwaterloo.flix.language.ast.TypedAst.{Expr, ExtMatchRule, ExtPattern, ExtTagPattern, Pattern, RestrictableChoosePattern, Root}
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.util.ParOps
import ca.uwaterloo.flix.util.collection.MultiMap

import java.util.concurrent.{ConcurrentHashMap, ConcurrentMap}

object Dependencies {
  /**
    * Computes the dependency graph of the given `root`.
    *
    * Most of the time we just recursively visit the sub-nodes. We only add dependencies for three base cases:
    *   - Type
    *   - SymUse
    *   - Instance
    */
  def run(root: Root, oldRoot: Root, changeSet: ChangeSet)(implicit flix: Flix): (Root, Unit) = flix.phase("Dependencies") {
    implicit val sctx: SharedContext = SharedContext(new ConcurrentHashMap[(SourceName, SourceName), Unit]())
    val defs = changeSet.updateStaleValues(root.defs, oldRoot.defs)(ParOps.parMapValues(_)(defn => flix.profile(defn.sym, defn.loc)(visitDef(defn))))
    val effects = changeSet.updateStaleValues(root.effects, oldRoot.effects)(ParOps.parMapValues(_)(visitEff))
    val enums = changeSet.updateStaleValues(root.enums, oldRoot.enums)(ParOps.parMapValues(_)(visitEnum))
    val instances = changeSet.updateStaleValueLists(root.instances, oldRoot.instances, (i1: TypedAst.Instance, i2: TypedAst.Instance) => i1.tpe.typeConstructor == i2.tpe.typeConstructor)(ParOps.parMapValueList(_)(visitInstance))
    val structs = changeSet.updateStaleValues(root.structs, oldRoot.structs)(ParOps.parMapValues(_)(visitStruct))
    val traits = changeSet.updateStaleValues(root.traits, oldRoot.traits)(ParOps.parMapValues(_)(visitTrait))
    val typeAliases = changeSet.updateStaleValues(root.typeAliases, oldRoot.typeAliases)(ParOps.parMapValues(_)(visitTypeAlias))

    // The edges recorded above come only from the entries that were revisited. The fresh entries
    // were not revisited, and their edges are still valid: keep them from the old graph. An edge
    // `src -> dst` was recorded when visiting the entries of `dst`, so it is kept exactly when `dst`
    // is not dirty; the edges into a dirty source have just been recomputed, or the source is gone.
    var deps = changeSet match {
      case ChangeSet.Everything => MultiMap.empty[SourceName, SourceName]
      case ChangeSet.Dirty(dirty) =>
        MultiMap(oldRoot.dependencyGraph.deps.m.map {
          case (src, dsts) => src -> dsts.filterNot(dirty.contains)
        }.filter { case (_, dsts) => dsts.nonEmpty })
    }
    sctx.deps.forEach { case (k, _) => deps = deps + k }
    val dg = DependencyGraph(deps)
    (root.copy(
      dependencyGraph = dg,
      defs = defs,
      effects = effects,
      enums = enums,
      instances = instances,
      structs = structs,
      traits = traits,
      typeAliases = typeAliases
    ), ())
  }

  /**
    * Adds a dependency between the source and destination locations.
    * The value is fixed to () since it doesn't matter.
    */
  private def addDependency(src: SourceLocation, dst: SourceLocation)(implicit sctx: SharedContext): Unit = {
    sctx.deps.put((src.source.sourceName, dst.source.sourceName), ())
  }

  private def visitDef(defn: TypedAst.Def)(implicit sctx: SharedContext): TypedAst.Def =  {
    visitExp(defn.exp)
    visitSpec(defn.spec)
    defn
  }

  private def visitEff(eff: TypedAst.Effect)(implicit sctx: SharedContext): TypedAst.Effect = {
    eff.ops.foreach(visitOp)
    eff
  }

  private def visitEnum(enm: TypedAst.Enum)(implicit sctx: SharedContext): TypedAst.Enum = {
    enm.cases.values.foreach(visitCase)
    enm
  }

  private def visitInstance(instance: TypedAst.Instance)(implicit sctx: SharedContext): TypedAst.Instance = {
    addDependency(instance.trt.sym.loc, instance.loc)
    instance
  }

  private def visitStruct(struct: TypedAst.Struct)(implicit sctx: SharedContext): TypedAst.Struct = {
    visitScheme(struct.sc)
    struct.fields.values.foreach(visitStructField)
    struct
  }

  private def visitTrait(trt: TypedAst.Trait)(implicit sctx: SharedContext): TypedAst.Trait = {
    trt.superTraits.foreach(visitTraitConstraint)
    trt.assocs.foreach(visitAssocTypeSig)
    trt.sigs.foreach(visitSig)
    trt
  }

  private def visitTypeAlias(typeAlias: TypedAst.TypeAlias)(implicit sctx: SharedContext): TypedAst.TypeAlias = {
    visitType(typeAlias.tpe)
    typeAlias
  }

  private def visitExp(exp0: Expr)(implicit sctx: SharedContext): Unit = exp0 match {
    case Expr.Cst(_, tpe, _) =>
      visitType(tpe)

    case Expr.Var(_, tpe, _) =>
      visitType(tpe)

    case Expr.Val(symUse, tpe, _) =>
      visitSymUse(symUse)
      visitType(tpe)

    case Expr.Hole(_, _, tpe, eff, _) =>
      visitType(tpe)
      visitType(eff)

    case Expr.HoleWithExp(exp, _, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.OpenAs(symUse, exp, tpe, _) =>
      visitSymUse(symUse)
      visitExp(exp)
      visitType(tpe)

    case Expr.Use(_, _, exp, _) =>
      visitExp(exp)

    case Expr.Lambda(fparam, exp, tpe, _) =>
      visitFormalParam(fparam)
      visitExp(exp)
      visitType(tpe)

    case e: Expr.ApplyExpr => visitApplyExpr(e)

    case Expr.Unary(_, exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.Binary(_, exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.Let(bnd, exp1, exp2, tpe, eff, _) =>
      visitBinder(bnd)
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.LocalDef(_, bnd, fparams, exp1, exp2, tpe, eff, _) =>
      visitBinder(bnd)
      fparams.foreach(visitFormalParam)
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.Region(bnd, _, exp, tpe, eff, _) =>
      visitBinder(bnd)
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.IfThenElse(exp1, exp2, exp3, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitExp(exp3)
      visitType(tpe)
      visitType(eff)

    case Expr.Stm(exps, exp, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.Discard(exp, eff, _) =>
      visitExp(exp)
      visitType(eff)

    case Expr.Match(exp, rules, tpe, eff, _) =>
      visitExp(exp)
      rules.foreach(visitMatchRule)
      visitType(tpe)
      visitType(eff)

    case Expr.RestrictableChoose(_, exp, rules, tpe, eff, _) =>
      visitExp(exp)
      rules.foreach(visitRestrictableChooseRule)
      visitType(tpe)
      visitType(eff)

    case Expr.ExtMatch(exp, rules, tpe, eff, _) =>
      visitExp(exp)
      rules.foreach(visitExtMatchRule)
      visitType(tpe)
      visitType(eff)

    case e: Expr.DataExpr => visitDataExpr(e)

    case Expr.Ascribe(exp, _, _, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.InstanceOf(exp, _, _) =>
      visitExp(exp)

    case Expr.CheckedCast(_, exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.UncheckedCast(exp, declaredType, declaredEff, tpe, eff, _) =>
      visitExp(exp)
      declaredType.toList.foreach(visitType)
      declaredEff.toList.foreach(visitType)
      visitType(tpe)
      visitType(eff)

    case Expr.Unsafe(exp, runEff, asEff, tpe, eff, _) =>
      visitExp(exp)
      visitType(runEff)
      asEff.foreach(visitType)
      visitType(tpe)
      visitType(eff)

    case Expr.TryCatch(exp, rules, tpe, eff, _) =>
      visitExp(exp)
      rules.foreach(visitCatchRule)
      visitType(tpe)
      visitType(eff)

    case Expr.Throw(exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.Handler(symUse, rules, bodyType, bodyEff, handledEff, tpe, _) =>
      visitSymUse(symUse)
      rules.foreach(visitHandlerRule)
      visitType(bodyType)
      visitType(bodyEff)
      visitType(handledEff)
      visitType(tpe)

    case Expr.Intercept(exp, symUse, rules, tpe, eff, _) =>
      visitExp(exp)
      visitSymUse(symUse)
      rules.foreach {
        case TypedAst.InterceptRule(pat, _, body, _) =>
          pat match {
            case TypedAst.InterceptPattern.Case(_, caseUse, _, _) => visitSymUse(caseUse)
            case TypedAst.InterceptPattern.Wild(_, _) => ()
          }
          visitExp(body)
      }
      visitType(tpe)
      visitType(eff)

    case Expr.RunWith(exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case e: Expr.JvmExpr => visitJvmExpr(e)

    case e: Expr.ChannelExpr => visitChannelExpr(e)

    case e: Expr.FixpointExpr => visitFixpointExpr(e)

    case Expr.Error(_, tpe, eff) =>
      visitType(tpe)
      visitType(eff)
  }

  /** Visits the application `exp0`, recording its dependencies. */
  private def visitApplyExpr(exp0: Expr.ApplyExpr)(implicit sctx: SharedContext): Unit = exp0 match {
    case Expr.ApplyClo(exp1, exp2, tpe, eff, _, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.ApplyDef(symUse, exps, _, itpe, tpe, eff, _, _) =>
      visitSymUse(symUse)
      exps.foreach(visitExp)
      visitType(itpe)
      visitType(tpe)
      visitType(eff)

    case Expr.ApplyLocalDef(symUse, exps, arrowTpe, tpe, eff, _, _) =>
      visitSymUse(symUse)
      exps.foreach(visitExp)
      visitType(arrowTpe)
      visitType(tpe)
      visitType(eff)

    case Expr.ApplyOp(op, exps, tpe, eff, _, _) =>
      visitSymUse(op)
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.ApplySig(symUse, exps, _, _, itpe, tpe, eff, _, _) =>
      visitSymUse(symUse)
      exps.foreach(visitExp)
      visitType(itpe)
      visitType(tpe)
      visitType(eff)
  }

  /** Visits the data expression `exp0`, recording its dependencies: tags, tuples, records, arrays, structs, vectors and lazy values. */
  private def visitDataExpr(exp0: Expr.DataExpr)(implicit sctx: SharedContext): Unit = exp0 match {
    case Expr.EffectCase(symUse, exps, tpe, eff, _) =>
      visitSymUse(symUse)
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.Tag(symUse, exps, tpe, eff, _) =>
      visitSymUse(symUse)
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.RestrictableTag(symUse, exps, tpe, eff, _) =>
      visitSymUse(symUse)
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.ExtTag(_, exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.Tuple(exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.RecordSelect(exp, _, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.RecordExtend(_, exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.RecordRestrict(_, exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.ArrayLit(exps, exp, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.ArrayNew(exp1, exp2, exp3, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitExp(exp3)
      visitType(tpe)
      visitType(eff)

    case Expr.ArrayLoad(exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.ArrayLength(exp, eff, _) =>
      visitExp(exp)
      visitType(eff)

    case Expr.ArrayStore(exp1, exp2, exp3, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitExp(exp3)
      visitType(eff)

    case Expr.ArraySlice(exp1, exp2, exp3, exp4, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitExp(exp3)
      visitExp(exp4)
      visitType(tpe)
      visitType(eff)

    case Expr.StructNew(_, fields, region, tpe, eff, _) =>
      fields.foreach{ field =>
        visitSymUse(field._1)
        visitExp(field._2)
      }
      region.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.StructGet(exp, symUse, tpe, eff, _) =>
      visitExp(exp)
      visitSymUse(symUse)
      visitType(tpe)
      visitType(eff)

    case Expr.StructPut(exp1, symUse, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitSymUse(symUse)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.VectorLit(exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.VectorLoad(exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.VectorLength(exp, _) =>
      visitExp(exp)

    case Expr.Lazy(exp, tpe, _) =>
      visitExp(exp)
      visitType(tpe)

    case Expr.Force(exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)
  }

  /** Visits the Java interop expression `exp0`, recording its dependencies. */
  private def visitJvmExpr(exp0: Expr.JvmExpr)(implicit sctx: SharedContext): Unit = exp0 match {
    case Expr.InvokeConstructor(_, exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.InvokeSuperConstructor(_, exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.InvokeMethod(_, exp, exps, tpe, eff, _) =>
      visitExp(exp)
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.InvokeSuperMethod(_, exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.InvokeStaticMethod(_, exps, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.GetField(_, exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.PutField(_, exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.GetStaticField(_, tpe, eff, _) =>
      visitType(tpe)
      visitType(eff)

    case Expr.PutStaticField(_, exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.NewObject(_, _, tpe, eff, constructors, methods, _) =>
      visitType(tpe)
      visitType(eff)
      constructors.foreach(visitJvmConstructor)
      methods.foreach(visitJvmMethod)
  }

  /** Visits the channel or concurrency expression `exp0`, recording its dependencies. */
  private def visitChannelExpr(exp0: Expr.ChannelExpr)(implicit sctx: SharedContext): Unit = exp0 match {
    case Expr.NewChannel(exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.GetChannel(exp, tpe, eff, _) =>
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.PutChannel(exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.SelectChannel(rules, default, tpe, eff, _) =>
      rules.foreach(visitSelectChannelRule)
      default.toList.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.Spawn(exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.ParYield(frags, exp, tpe, eff, _) =>
      frags.foreach(visitParYieldFragment)
      visitExp(exp)
      visitType(tpe)
      visitType(eff)
  }

  /** Visits the Datalog expression `exp0`, recording its dependencies. */
  private def visitFixpointExpr(exp0: Expr.FixpointExpr)(implicit sctx: SharedContext): Unit = exp0 match {
    case Expr.FixpointConstraintSet(cs, tpe, _) =>
      cs.foreach(visitConstrait)
      visitType(tpe)

    case Expr.FixpointLambda(pparams, exp, tpe, eff, _) =>
      pparams.foreach(visitPParam)
      visitExp(exp)
      visitType(tpe)
      visitType(eff)

    case Expr.FixpointMerge(exp1, exp2, tpe, eff, _) =>
      visitExp(exp1)
      visitExp(exp2)
      visitType(tpe)
      visitType(eff)

    case Expr.FixpointQueryWithProvenance(exps, select, _, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitHead(select)
      visitType(tpe)
      visitType(eff)

    case Expr.FixpointQueryWithSelect(exps, queryExp, selects, from, where, _, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitExp(queryExp)
      selects.foreach(visitExp)
      from.foreach(visitConstraintBody)
      where.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.FixpointSolveWithProject(exps, _, _, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)

    case Expr.FixpointInjectInto(exps, _, tpe, eff, _) =>
      exps.foreach(visitExp)
      visitType(tpe)
      visitType(eff)
  }

  private def visitType(tpe: Type)(implicit sctx: SharedContext): Unit = tpe match {
    case Type.Apply(tpe1, tpe2, _) =>
      visitType(tpe1)
      visitType(tpe2)
    case Type.Alias(cst, args, _, loc) =>
      addDependency(cst.loc, loc)
      args.foreach(visitType)
    case Type.AssocType(_, arg, _, _) => visitType(arg)
    case Type.JvmToType(t, _) => visitType(t)
    case Type.JvmToEff(t, _) => visitType(t)
    case Type.UnresolvedJvmType(_, _) => ()
    case Type.Cst(TypeConstructor.Enum(sym, _), loc) => addDependency(sym.loc, loc)
    case Type.Cst(TypeConstructor.Struct(sym, _), loc) => addDependency(sym.loc, loc)
    case Type.Cst(_, _) => ()
    case Type.Var(_, _) => ()
  }

  private def visitSymUse(symUse: SymUse)(implicit sctx: SharedContext): Unit = symUse match {
    case SymUse.AssocTypeSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.CaseSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.DefSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.EffSymUse(sym, qname) => addDependency(sym.loc, qname.loc)
    case SymUse.OpSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.EffCaseSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.SigSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.StructFieldSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.TraitSymUse(sym, loc) => addDependency(sym.loc, loc)
    case SymUse.ValSymUse(sym, loc) => addDependency(sym.loc, loc)
    case _ => ()
  }


  private def visitSpec(spec: TypedAst.Spec)(implicit sctx: SharedContext): Unit = spec match {
    case TypedAst.Spec(_, _, _, _, fparams, declaredScheme, retTpe, eff, tconstrs, econstrs) =>
      fparams.foreach(visitFormalParam)
      visitScheme(declaredScheme)
      visitType(retTpe)
      visitType(eff)
      tconstrs.foreach(visitTraitConstraint)
      econstrs.foreach(visitEqualityConstraint)
  }

  private def visitScheme(scheme: Scheme)(implicit sctx: SharedContext): Unit = scheme match {
    case Scheme(_, tconstrs, econstrs, base) =>
      visitType(base)
      tconstrs.foreach(visitTraitConstraint)
      econstrs.foreach(visitEqualityConstraint)
  }

  private def visitTraitConstraint(tc: TraitConstraint)(implicit sctx: SharedContext): Unit =
    visitType(tc.arg)

  private def visitEqualityConstraint(ec: EqualityConstraint)(implicit sctx: SharedContext): Unit = {
    visitType(ec.tpe1)
    visitType(ec.tpe2)
  }

  private def visitEqualityConstraint(ec: TypedAst.EqualityConstraint)(implicit sctx: SharedContext): Unit = {
    visitType(ec.tpe1)
    visitType(ec.tpe2)
  }

  private def visitBinder(bnd: TypedAst.Binder)(implicit sctx: SharedContext): Unit =
    visitType(bnd.tpe)

  private def visitFormalParam(fparam: TypedAst.FormalParam)(implicit sctx: SharedContext): Unit = {
    visitBinder(fparam.bnd)
    visitType(fparam.tpe)
  }

  private def visitMatchRule(r: TypedAst.MatchRule)(implicit sctx: SharedContext): Unit = {
    visitPattern(r.pat)
    visitExp(r.exp)
    r.guard.toList.foreach(visitExp)
  }

  private def visitExtMatchRule(r: TypedAst.ExtMatchRule)(implicit sctx: SharedContext): Unit = r match {
    case ExtMatchRule(pat, exp, _) =>
      visitExtPattern(pat)
      visitExp(exp)
  }

  private def visitPattern(p: TypedAst.Pattern)(implicit sctx: SharedContext): Unit = p match {
    case Pattern.Var(bnd, tpe, _) =>
      visitBinder(bnd)
      visitType(tpe)
    case Pattern.Tag(symUse, pats, tpe, _) =>
      visitSymUse(symUse)
      pats.foreach(visitPattern)
      visitType(tpe)
    case Pattern.Tuple(pats, tpe, _) =>
      pats.foreach(visitPattern)
      visitType(tpe)
    case Pattern.Record(pats, pat, tpe, _) =>
      pats.foreach(visitRecordLabelPattern)
      visitPattern(pat)
      visitType(tpe)
    case pat =>
      visitType(pat.tpe)
  }

  private def visitExtPattern(p: TypedAst.ExtPattern)(implicit sctx: SharedContext): Unit = p match {
    case ExtPattern.Default(_) =>
      ()

    case ExtPattern.Tag(_, pats, _) =>
      pats.foreach(visitExtTagPattern)

    case ExtPattern.Error(_) =>
      ()
  }

  private def visitExtTagPattern(v: TypedAst.ExtTagPattern)(implicit sctx: SharedContext): Unit = v match {
    case ExtTagPattern.Wild(tpe, _) =>
      visitType(tpe)

    case ExtTagPattern.Var(bnd, tpe, _) =>
      visitBinder(bnd)
      visitType(tpe)

    case ExtTagPattern.Unit(tpe, _) =>
      visitType(tpe)

    case ExtTagPattern.Error(tpe, _) =>
      visitType(tpe)
  }

  private def visitRecordLabelPattern(pattern: Record.RecordLabelPattern)(implicit sctx: SharedContext): Unit = {
    visitPattern(pattern.pat)
    visitType(pattern.tpe)
  }

  private def visitRestrictableChooseRule(rule: TypedAst.RestrictableChooseRule)(implicit sctx: SharedContext): Unit = {
    visitExp(rule.exp)
    visitRestrictableChoosePattern(rule.pat)
  }

  private def visitRestrictableChoosePattern(pattern: TypedAst.RestrictableChoosePattern)(implicit sctx: SharedContext): Unit = pattern match {
    case RestrictableChoosePattern.Tag(symUse, pats, tpe, _) =>
      visitSymUse(symUse)
      pats.foreach(visitVarOrWild)
      visitType(tpe)
    case RestrictableChoosePattern.Error(tpe, _) =>
      visitType(tpe)
  }

  private def visitVarOrWild(pattern: TypedAst.RestrictableChoosePattern.VarOrWild)(implicit sctx: SharedContext): Unit = pattern match {
    case RestrictableChoosePattern.Var(bnd, tpe, _) =>
      visitBinder(bnd)
      visitType(tpe)
    case RestrictableChoosePattern.Wild(tpe, _) =>
      visitType(tpe)
    case RestrictableChoosePattern.Error(tpe, _) =>
      visitType(tpe)
  }

  private def visitCatchRule(catchRule: TypedAst.CatchRule)(implicit sctx: SharedContext): Unit = {
    visitBinder(catchRule.bnd)
    visitExp(catchRule.exp)
  }

  private def visitHandlerRule(handlerRule: TypedAst.HandlerRule)(implicit sctx: SharedContext): Unit = {
    visitSymUse(handlerRule.op)
    visitExp(handlerRule.exp)
    handlerRule.fparams.foreach(visitFormalParam)
  }

  private def visitJvmConstructor(constructor: TypedAst.JvmConstructor)(implicit sctx: SharedContext): Unit = {
    visitType(constructor.retTpe)
    visitType(constructor.eff)
    visitExp(constructor.exp)
  }

  private def visitJvmMethod(method: TypedAst.JvmMethod)(implicit sctx: SharedContext): Unit = {
    visitType(method.retTpe)
    visitType(method.eff)
    visitExp(method.exp)
    method.fparams.foreach(visitFormalParam)
  }

  private def visitSelectChannelRule(rule: TypedAst.SelectChannelRule)(implicit sctx: SharedContext): Unit = {
    visitBinder(rule.bnd)
    visitExp(rule.chan)
    visitExp(rule.exp)
  }

  private def visitParYieldFragment(fragment: TypedAst.ParYieldFragment)(implicit sctx: SharedContext): Unit = {
    visitExp(fragment.exp)
    visitPattern(fragment.pat)
  }

  private def visitConstrait(constraint: TypedAst.Constraint)(implicit sctx: SharedContext): Unit = {
    visitHead(constraint.head)
    constraint.cparams.foreach(visitContraintParam)
    constraint.body.foreach(visitConstraintBody)
  }

  private def visitHead(head: TypedAst.Predicate.Head)(implicit sctx: SharedContext): Unit = head match {
    case TypedAst.Predicate.Head.Atom(_, _, terms, tpe, _) => visitType(tpe)
      terms.foreach(visitExp)
  }

  private def visitContraintParam(cp: TypedAst.ConstraintParam)(implicit sctx: SharedContext): Unit = {
    visitType(cp.tpe)
    visitBinder(cp.bnd)
  }

  private def visitConstraintBody(cb: Body)(implicit sctx: SharedContext): Unit = cb match {
    case Body.Atom(_, _, _, _, terms, tpe, _) =>
      terms.foreach(visitPattern)
      visitType(tpe)
    case Body.Functional(outBnds, exp, _) =>
      outBnds.foreach(visitBinder)
      visitExp(exp)
    case Body.Guard(exp, _) => visitExp(exp)
  }

  private def visitPParam(pparam: TypedAst.PredicateParam)(implicit sctx: SharedContext): Unit =
    visitType(pparam.tpe)

  private def visitOp(Op: TypedAst.Op)(implicit sctx: SharedContext): Unit =
    visitSpec(Op.spec)

  private def visitCase(cas: TypedAst.Case)(implicit sctx: SharedContext): Unit = {
    visitScheme(cas.sc)
    cas.tpes.foreach(visitType)
  }

  private def visitStructField(structField: TypedAst.StructField)(implicit sctx: SharedContext): Unit =
    visitType(structField.tpe)

  private def visitAssocTypeSig(assoc: TypedAst.AssocTypeSig)(implicit sctx: SharedContext): Unit =
    assoc.tpe.toList.foreach(visitType)

  private def visitSig(sig: TypedAst.Sig)(implicit sctx: SharedContext): Unit = {
    visitSpec(sig.spec)
    sig.exp.toList.foreach(visitExp)
  }

  /**
    * We want to compute a set of dependency edges from a source to its dependencies.
    * In other words, we want to compute `Map[SourceName, Set[SourceName]]`.
    * However, since we are in a concurrent setting, we prefer to simply compute the set of edges `Set[(SourceName, SourceName)]`.
    * However, since Java has no `ConcurrentSet[t]` we instead use  `ConcurrentMap[(SourceName, SourceName), Unit]` to record the edges.
    */
  private case class SharedContext(deps: ConcurrentMap[(SourceName, SourceName), Unit])
}
