/*
 * Copyright 2023 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.Symbol.VarSym
import ca.uwaterloo.flix.language.ast.shared.{BoundBy, ExpPosition, RegionScope}
import ca.uwaterloo.flix.language.ast.{AtomicOp, LiftedAst, Purity, ReducedAst, SemanticOp, SourceLocation, Symbol}
import ca.uwaterloo.flix.language.dbg.AstPrinter.DebugReducedAst
import ca.uwaterloo.flix.language.phase.jvm.GenExpression
import ca.uwaterloo.flix.util.ParOps
import ca.uwaterloo.flix.util.collection.MapOps

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * This phase transforms the AST such that all effect operations will happen on
  * an empty operand stack in [[GenExpression]].
  *
  * The number of "pc points" must be counted, which is the number of points
  * where a continuation will be used. This includes do operations, all calls
  * except tail recursive self-calls, and try-with expressions.
  *
  * An effect operation is either a Do or an application with a control effect,
  * i.e. an effect that is not only primitive effects such as IO. For now all
  * calls are considered to have an effect.
  *
  * Currently, this phase let-binds everything maximally, simplifying the
  * algorithm.
  */
object EffectBinder {

  // We are safe to use the top scope everywhere because we do not use unification in this or future phases.
  private implicit val S: RegionScope = RegionScope.Top

  /**
    * Transforms the AST such that effect operations will be run without an
    * operand stack.
    */
  def run(root: LiftedAst.Root)(implicit flix: Flix): ReducedAst.Root = flix.phase("EffectBinder") {
    val newDefs = ParOps.parMapValues(root.defs)(defn => flix.profile(defn.sym, defn.loc)(visitDef(defn)))
    val newClos = ParOps.parMapValues(root.clos)(clo => flix.profile(clo.sym, clo.loc)(visitClo(clo)))
    val newEnums = ParOps.parMapValues(root.enums)(visitEnum)
    val newStructs = ParOps.parMapValues(root.structs)(visitStruct)
    val newEffects = ParOps.parMapValues(root.effects)(visitEffect)
    ReducedAst.Root(newDefs, newClos, newEnums, newStructs, newEffects, root.mainEntryPoint, root.sources)
  }

  private sealed trait Binder

  private case class LetBinder(sym: VarSym, exp: ReducedAst.Expr, loc: SourceLocation) extends Binder

  private case class NonBinder(exp: ReducedAst.Expr, loc: SourceLocation) extends Binder

  /**
    * Transforms the [[LiftedAst.Def]] such that effect operations will be run without an
    * operand stack.
    */
  private def visitDef(defn: LiftedAst.Def)(implicit flix: Flix): ReducedAst.Def = defn match {
    case LiftedAst.Def(ann, mod, sym, fparams0, exp0, tpe, loc) =>
      val fparams = fparams0.map(visitParam)
      val exp = visitExpr(exp0)
      ReducedAst.Def(ann, mod, sym, fparams, exp, tpe, ReducedAst.UnboxedType(tpe), loc)
  }

  /**
    * Transforms the [[LiftedAst.Clo]] such that effect operations will be run without an
    * operand stack.
    */
  private def visitClo(clo: LiftedAst.Clo)(implicit flix: Flix): ReducedAst.Clo = clo match {
    case LiftedAst.Clo(sym, cparams0, fparams0, exp0, tpe, loc) =>
      val cparams = cparams0.map(visitParam)
      val fparams = fparams0.map(visitParam)
      val exp = visitExpr(exp0)
      ReducedAst.Clo(sym, cparams, fparams, exp, tpe, loc)
  }

  private def visitEnum(enm: LiftedAst.Enum): ReducedAst.Enum = enm match {
    case LiftedAst.Enum(ann, mod, sym, tparams0, cases0, loc) =>
      val tparams = tparams0.map(param => ReducedAst.TypeParam(param.name, param.sym))
      val cases = MapOps.mapValues(cases0)(visitEnumCase)
      ReducedAst.Enum(ann, mod, sym, tparams, cases, loc)
  }

  private def visitEnumCase(caze: LiftedAst.Case): ReducedAst.Case = caze match {
    case LiftedAst.Case(sym, tpes, loc) => ReducedAst.Case(sym, tpes, loc)
  }

  private def visitStruct(struct: LiftedAst.Struct): ReducedAst.Struct = struct match {
    case LiftedAst.Struct(ann, mod, sym, tparams0, fields0, loc) =>
      val tparams = tparams0.map(param => ReducedAst.TypeParam(param.name, param.sym))
      val fields = fields0.map(visitStructField)
      ReducedAst.Struct(ann, mod, sym, tparams, fields, loc)
  }

  private def visitStructField(field: LiftedAst.StructField): ReducedAst.StructField = field match {
    case LiftedAst.StructField(sym, tpe, loc) => ReducedAst.StructField(sym, tpe, loc)
  }

  private def visitEffect(e: LiftedAst.Effect): ReducedAst.Effect = e match {
    case LiftedAst.Effect(ann, mod, sym, ops0, loc) =>
      val ops = ops0.map(visitOp)
      ReducedAst.Effect(ann, mod, sym, ops, loc)
  }

  private def visitOp(op: LiftedAst.Op): ReducedAst.Op = op match {
    case LiftedAst.Op(sym, ann, mod, fparams0, tpe, purity, loc) =>
      val fparams = fparams0.map(visitParam)
      ReducedAst.Op(sym, ann, mod, fparams, tpe, purity, loc)
  }

  private def visitParam(p: LiftedAst.FormalParam): ReducedAst.FormalParam = p match {
    case LiftedAst.FormalParam(sym, tpe, _) =>
      ReducedAst.FormalParam(sym, tpe)
  }

  private def visitJvmConstructor(constructor: LiftedAst.JvmConstructor)(implicit flix: Flix): ReducedAst.JvmConstructor = constructor match {
    case LiftedAst.JvmConstructor(clo0, retTpe, purity, loc) =>
      // JvmConstructors are generated as their own functions so let-binding do not
      // span across
      val clo = visitExpr(clo0)
      ReducedAst.JvmConstructor(clo, retTpe, purity, loc)
  }

  private def visitJvmMethod(method: LiftedAst.JvmMethod)(implicit flix: Flix): ReducedAst.JvmMethod = method match {
    case LiftedAst.JvmMethod(ann, ident, fparams0, clo0, retTpe, purity, javaSig, loc) =>
      // JvmMethods are generated as their own functions so let-binding do not
      // span across
      val fparams = fparams0.map(visitParam)
      val clo = visitExpr(clo0)
      ReducedAst.JvmMethod(ann, ident, fparams, clo, retTpe, purity, javaSig, loc)
  }

  /**
    * Transforms the [[LiftedAst.Expr]] such that effect operations will be run without an
    * operand stack - binding necessary expressions in the returned [[ReducedAst.Expr]].
    */
  private def visitExpr(exp0: LiftedAst.Expr)(implicit flix: Flix): ReducedAst.Expr = exp0 match {
    case LiftedAst.Expr.Cst(_, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.Var(_, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.ApplyAtomic(_, _, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.ApplyClo(_, _, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.ApplyDef(_, _, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.ApplyOp(_, _, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.IfThenElse(_, _, _, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.Branch(exp, branches0, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val branches = MapOps.mapValues(branches0)(visitExpr)
      ReducedAst.Expr.Branch(e, branches, tpe, purity, loc)

    case LiftedAst.Expr.JumpTo(_, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)

    case LiftedAst.Expr.Switch(exp, enumSym, cases, defaultExp, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val cs = cases.map { case (sym, body) => (sym, visitExpr(body)) }
      val d = visitExpr(defaultExp)
      ReducedAst.Expr.Switch(e, enumSym, cs, d, tpe, purity, loc)

    case LiftedAst.Expr.Let(sym, exp1, exp2, _, _, loc) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e1 = visitExprInnerWithBinders(binders)(exp1)
      val e2 = visitExpr(exp2)
      val e = ReducedAst.Expr.Let(sym, e1, e2, loc)
      bindBinders(binders, e)

    case LiftedAst.Expr.Stm(exps, exp, _, _, loc) =>
      // Each exp is processed with visitExpr (its own binder scope) to preserve
      // evaluation order. Shared binders would hoist bindings from later exps
      // before earlier ones execute.
      val es = exps.map(visitExpr)
      val e2 = visitExpr(exp)
      ReducedAst.Expr.Stm(es, e2, loc)

    case LiftedAst.Expr.Region(sym, exp, tpe, purity, loc) =>
      val e = visitExpr(exp)
      ReducedAst.Expr.Region(sym, e, tpe, purity, loc)

    case LiftedAst.Expr.TryCatch(exp, rules, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val rules1 = rules.map {
        case cr => ReducedAst.CatchRule(cr.sym, cr.clazz, visitExpr(cr.exp))
      }
      ReducedAst.Expr.TryCatch(e, rules1, tpe, purity, loc)

    case LiftedAst.Expr.RunWith(exp, effUse, rules, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val rules1 = rules.map {
        case LiftedAst.HandlerRule(symUse, fparams0, body) =>
          val fparams = fparams0.map(visitParam)
          val b = visitExpr(body)
          ReducedAst.HandlerRule(symUse, fparams, b)
      }
      ReducedAst.Expr.RunWith(e, effUse, rules1, ExpPosition.NonTail, tpe, purity, loc)

    case LiftedAst.Expr.NewObject(_, _, _, _, _, _, _) =>
      val binders = mutable.ArrayBuffer.empty[Binder]
      val e = visitExprInnerWithBinders(binders)(exp0)
      bindBinders(binders, e)
  }

  /**
    * Transforms the [[LiftedAst.Expr]] such that effect operations will be run without an
    * operand stack. The outer-most expression IS NOT let-bound but all
    * sub-expressions will be. `do E(x, y, z)` might be returned.
    *
    * Necessary bindings are added to binders, where the first binder is the
    * outermost one.
    */
  private def visitExprInnerWithBinders(binders: mutable.ArrayBuffer[Binder])(exp0: LiftedAst.Expr)(implicit flix: Flix): ReducedAst.Expr = exp0 match {
    case LiftedAst.Expr.Cst(cst, tpe, loc) =>
      ReducedAst.Expr.Cst(cst, loc)

    case LiftedAst.Expr.Var(sym, tpe, loc) =>
      ReducedAst.Expr.Var(sym, tpe, loc)

    case LiftedAst.Expr.ApplyAtomic(op@AtomicOp.Binary(SemanticOp.BoolOp.And | SemanticOp.BoolOp.Or), exps, tpe, purity, loc) =>
      // And and Or does not leave the first argument on the stack in genExpression.
      val List(exp1, exp2) = exps
      val e1 = visitExprWithBinders(binders)(exp1)
      val e2 = visitExpr(exp2)
      ReducedAst.Expr.ApplyAtomic(op, List(e1, e2), tpe, purity, loc)

    case LiftedAst.Expr.ApplyAtomic(op, exps, tpe, purity, loc) =>
      val es = visitOperandsWithBinders(binders)(exps)
      ReducedAst.Expr.ApplyAtomic(op, es, tpe, purity, loc)

    case LiftedAst.Expr.ApplyClo(exp1, exp2, tpe, purity, loc) =>
      val List(e1, e2) = visitOperandsWithBinders(binders)(List(exp1, exp2))
      ReducedAst.Expr.ApplyClo(e1, e2, ExpPosition.NonTail, tpe, purity, loc)

    case LiftedAst.Expr.ApplyDef(sym, exps, tpe, purity, loc) =>
      val es = visitOperandsWithBinders(binders)(exps)
      ReducedAst.Expr.ApplyDef(sym, es, ExpPosition.NonTail, tpe, purity, loc)

    case LiftedAst.Expr.ApplyOp(sym, exps, tpe, purity, loc) =>
      val es = visitOperandsWithBinders(binders)(exps)
      ReducedAst.Expr.ApplyOp(sym, es, tpe, purity, loc)

    case LiftedAst.Expr.IfThenElse(exp1, exp2, exp3, tpe, purity, loc) =>
      val e1 = visitExprInnerWithBinders(binders)(exp1)
      val e2 = visitExpr(exp2)
      val e3 = visitExpr(exp3)
      ReducedAst.Expr.IfThenElse(e1, e2, e3, tpe, purity, loc)

    case LiftedAst.Expr.Branch(exp, branches, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val bs = branches.map {
        case (sym, branchExp) => (sym, visitExpr(branchExp))
      }
      ReducedAst.Expr.Branch(e, bs, tpe, purity, loc)

    case LiftedAst.Expr.JumpTo(sym, tpe, purity, loc) =>
      ReducedAst.Expr.JumpTo(sym, tpe, purity, loc)

    case LiftedAst.Expr.Switch(exp, enumSym, cases, defaultExp, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val cs = cases.map { case (sym, body) => (sym, visitExpr(body)) }
      val d = visitExpr(defaultExp)
      ReducedAst.Expr.Switch(e, enumSym, cs, d, tpe, purity, loc)

    case LiftedAst.Expr.Let(sym, exp1, exp2, _, _, loc) =>
      val e1 = visitExprInnerWithBinders(binders)(exp1)
      binders.addOne(LetBinder(sym, e1, loc))
      visitExprInnerWithBinders(binders)(exp2)

    case LiftedAst.Expr.Stm(exps, exp, _, _, loc) =>
      exps.foreach { e =>
        val e1 = visitExprInnerWithBinders(binders)(e)
        binders.addOne(NonBinder(e1, loc))
      }
      visitExprInnerWithBinders(binders)(exp)

    case LiftedAst.Expr.Region(sym, exp, tpe, purity, loc) =>
      val e = visitExpr(exp)
      ReducedAst.Expr.Region(sym, e, tpe, purity, loc)

    case LiftedAst.Expr.TryCatch(exp, rules0, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val rules = rules0.map {
        case LiftedAst.CatchRule(sym, clazz, body) =>
          // assumes that catch rule is control pure
          val b = visitExpr(body)
          ReducedAst.CatchRule(sym, clazz, b)
      }
      ReducedAst.Expr.TryCatch(e, rules, tpe, purity, loc)

    case LiftedAst.Expr.RunWith(exp, effUse, rules, tpe, purity, loc) =>
      val e = visitExpr(exp)
      val rs = rules.map {
        case LiftedAst.HandlerRule(symUse, fparams0, body) =>
          val fparams = fparams0.map(visitParam)
          val b = visitExpr(body)
          ReducedAst.HandlerRule(symUse, fparams, b)
      }
      ReducedAst.Expr.RunWith(e, effUse, rs, ExpPosition.NonTail, tpe, purity, loc)

    case LiftedAst.Expr.NewObject(sym, clazz, tpe, purity, constructors, methods, loc) =>
      val cs = constructors.map(visitJvmConstructor)
      val ms = methods.map(visitJvmMethod)
      ReducedAst.Expr.NewObject(sym, clazz, tpe, purity, cs, ms, loc)
  }

  /**
    * Transforms the [[LiftedAst.Expr]] such that effect operations will be run without an
    * operand stack. The outer-most expression IS let-bound along with all
    * sub-expressions, except if it is an atomic operation. A variable, a constant, a jump, or
    * an atomic operation is always returned.
    *
    * An atomic operation that is returned is evaluated after all the binders. Use
    * [[visitOperandsWithBinders]] for the operands of an expression.
    *
    * Necessary bindings are added to binders, where the first binder is the
    * outermost one.
    */
  private def visitExprWithBinders(binders: mutable.ArrayBuffer[Binder])(exp: LiftedAst.Expr)(implicit flix: Flix): ReducedAst.Expr = {
    /**
      * Let-binds the given expression, unless its a variable or constant.
      * If the given argument is a binder, then the structure is flattened.
      */
    @tailrec
    def bind(e: ReducedAst.Expr): ReducedAst.Expr = e match {
      // trivial expressions
      case ReducedAst.Expr.Cst(_, _) => e
      case ReducedAst.Expr.Var(_, _, _) => e
      case ReducedAst.Expr.JumpTo(_, _, _, _) => e
      // An `and` or an `or` evaluates its second operand in place, and that operand may perform an effect
      // operation, which must be run without an operand stack. Hence it cannot stay in place as an operand.
      case ReducedAst.Expr.ApplyAtomic(AtomicOp.Binary(SemanticOp.BoolOp.And | SemanticOp.BoolOp.Or), _, _, purity, _) if Purity.isControlImpure(purity) =>
        letBindExpr(binders)(e)
      case ReducedAst.Expr.ApplyAtomic(_, _, _, _, _) => e
      // non-trivial expressions
      case ReducedAst.Expr.ApplyClo(_, _, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.ApplyDef(_, _, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.ApplyOp(_, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.ApplySelfTail(_, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.IfThenElse(_, _, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.Branch(_, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.Switch(_, _, _, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.Let(sym, exp1, exp2, loc) =>
        binders.addOne(LetBinder(sym, exp1, loc))
        bind(exp2)
      case ReducedAst.Expr.Stm(exps, exp, loc) =>
        exps.foreach(e1 => binders.addOne(NonBinder(e1, loc)))
        bind(exp)
      case ReducedAst.Expr.Region(_, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.TryCatch(_, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.RunWith(_, _, _, _, _, _, _) => letBindExpr(binders)(e)
      case ReducedAst.Expr.NewObject(_, _, _, _, _, _, _) => letBindExpr(binders)(e)
    }

    bind(visitExprInnerWithBinders(binders)(exp))
  }

  /**
    * Transforms `exps`, the operands of an expression, which are evaluated from left to right.
    *
    * Each operand is transformed by [[visitExprWithBinders]], which leaves an atomic operation in
    * place. Such an operand is evaluated when the expression itself is evaluated, i.e. after the
    * binders of the operands that follow it. This changes the order of evaluation if the
    * operation is impure. For example, in `(s->x, f(s))` the read of `s->x` would happen after
    * the call to `f`, which may write to `s->x`.
    *
    * Hence an operand that is an impure atomic operation is let-bound if an operand that follows
    * it has a binder. A pure atomic operation can stay in place: its value does not depend on
    * when it is evaluated.
    *
    * Necessary bindings are added to binders, where the first binder is the
    * outermost one.
    */
  private def visitOperandsWithBinders(binders: mutable.ArrayBuffer[Binder])(exps: List[LiftedAst.Expr])(implicit flix: Flix): List[ReducedAst.Expr] = exps match {
    case Nil => Nil

    case exp :: Nil =>
      // A single operand is not followed by any binders.
      visitExprWithBinders(binders)(exp) :: Nil

    case _ =>
      // Transform each operand with its own binders.
      val operands = exps.map {
        exp =>
          val bs = mutable.ArrayBuffer.empty[Binder]
          val e = visitExprWithBinders(bs)(exp)
          (e, bs)
      }

      // Traverse the operands from right to left to know if an operand is followed by a binder.
      val (es, _) = operands.foldRight((List.empty[ReducedAst.Expr], false)) {
        case ((e, bs), (acc, isFollowedByBinder)) =>
          val e1 = e match {
            case ReducedAst.Expr.ApplyAtomic(_, _, _, purity, _) if isFollowedByBinder && !Purity.isPure(purity) =>
              // The binder of `e` is evaluated after the binders of the operand itself.
              letBindExpr(bs)(e)
            case _ => e
          }
          (e1 :: acc, isFollowedByBinder || bs.nonEmpty)
      }

      // The binders of the operands are evaluated from left to right.
      operands.foreach {
        case (_, bs) => binders.addAll(bs)
      }
      es
  }

  /**
    * Simply let-binds the given expression, adding a [[ReducedAst.Expr.Let]] to binders.
    * The local params of [[LocalContext]] is updated with this new binder.
    */
  private def letBindExpr(binders: mutable.ArrayBuffer[Binder])(e: ReducedAst.Expr)(implicit flix: Flix): ReducedAst.Expr.Var = {
    val loc = e.loc.asSynthetic
    val sym = Symbol.freshVarSym("anf", BoundBy.Let, loc)
    binders.addOne(LetBinder(sym, e, loc))
    ReducedAst.Expr.Var(sym, e.tpe, loc)
  }

  /**
    * Returns an [[ReducedAst.Expr]] where the given binders is a chained [[ReducedAst.Expr.Let]]
    * expression. The first binder will be the outer-most one.
    */
  private def bindBinders(binders: mutable.ArrayBuffer[Binder], exp: ReducedAst.Expr): ReducedAst.Expr = {
    binders.foldRight(exp) {
      case (LetBinder(sym, exp1, loc), acc) =>
        ReducedAst.Expr.Let(sym, exp1, acc, loc)
      case (NonBinder(exp1, loc), acc) =>
        ReducedAst.Expr.Stm(List(exp1), acc, loc)
    }
  }

}
