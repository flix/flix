/*
 * Copyright 2026 Flix Authors
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.monomorph2

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.TypedAst.Expr
import ca.uwaterloo.flix.language.ast.ops.TypedAstOps
import ca.uwaterloo.flix.language.ast.{Kind, Symbol, Type, TypeConstructor, TypedAst}
import ca.uwaterloo.flix.util.collection.ListMap

/**
  * Generic helpers shared across the constraint-based monomorphization pipeline.
  */
private[monomorph2] object MonomorphHelpers {

  /** Returns `true` if `sym` is a quantified (i.e. not lexically bound) variable in `cparams0`. */
  private[monomorph2] def isQuantifiedVar(sym: Symbol.VarSym, cparams0: List[TypedAst.ConstraintParam]): Boolean =
    cparams0.exists(p => p.bnd.sym == sym)

  /** Returns the synthesized `DefnSym` for `sig`'s default (trait-level) implementation. */
  private[monomorph2] def defaultSigImplSym(sig: TypedAst.Sig): Symbol.DefnSym = {
    val ns = sig.sym.trt.namespace :+ sig.sym.trt.name
    new Symbol.DefnSym(None, ns, sig.sym.name, sig.sym.loc)
  }

  /** Returns the free variables of `exp0` that are quantified (bound by `cparams0`). */
  private[monomorph2] def quantifiedVars(cparams0: List[TypedAst.ConstraintParam], exp0: Expr): List[(Symbol.VarSym, Type)] =
    TypedAstOps.freeVars(exp0).toList.filter { case (sym, _) => isQuantifiedVar(sym, cparams0) }

  /** Returns a table for fast lookup of instances. */
  private[monomorph2] def mkInstanceMap(instances: ListMap[Symbol.TraitSym, TypedAst.Instance]): Map[(Symbol.TraitSym, TypeConstructor), TypedAst.Instance] =
    instances.map { case (sym, inst) => ((sym, inst.tpe.typeConstructor.get), inst) }.toMap

  /**
    * Mirrors [[SpecializeAndLower.lowerType]]'s Sender/Receiver case. (Only for `@LoweringTargetChannel` types)
    */
  private[monomorph2] def lowerChannelType(tpe: Type): Type = tpe match {
    case Type.Apply(Type.Cst(TypeConstructor.Sender, loc), elm, _) =>
      Type.Apply(Type.Apply(Symbols.Types.Concurrent.Channel.Mpmc, lowerChannelType(elm), loc), Type.Global, loc)

    case Type.Apply(Type.Cst(TypeConstructor.Receiver, loc), elm, _) =>
      Type.Apply(Type.Apply(Symbols.Types.Concurrent.Channel.Mpmc, lowerChannelType(elm), loc), Type.Global, loc)

    case Type.Apply(t1, t2, loc) =>
      Type.Apply(lowerChannelType(t1), lowerChannelType(t2), loc)

    case Type.Alias(sym, args, inner, loc) =>
      Type.Alias(sym, args.map(lowerChannelType), lowerChannelType(inner), loc)

    case other => other
  }

  /** Rewrites every `Region` constant in `t` to `Global` and every heap effect, i.e. `Read[r]` and `Write[r]`, to `IO`. */
  private[monomorph2] def eraseRegionsAndHeapEffects(t: Type): Type = t match {
    case Type.Cst(TypeConstructor.Region(_), loc) => Type.Cst(TypeConstructor.Global, loc)
    case Type.Apply(Type.Cst(TypeConstructor.Effect(sym, _), loc), _, _) if Symbol.isHeapEff(sym) => Type.Cst(TypeConstructor.Effect(Symbol.IO, Kind.Eff), loc)
    case Type.Cst(_, _)                           => t
    case Type.Var(_, _)                           => t
    case Type.Apply(t1, t2, loc)                  => Type.Apply(eraseRegionsAndHeapEffects(t1), eraseRegionsAndHeapEffects(t2), loc)
    case Type.Alias(sym, args, inner, loc)        => Type.Alias(sym, args.map(eraseRegionsAndHeapEffects), eraseRegionsAndHeapEffects(inner), loc)
    case Type.AssocType(sym, arg, kind, loc)      => Type.AssocType(sym, eraseRegionsAndHeapEffects(arg), kind, loc)
    case Type.JvmToType(tpe, loc)                 => Type.JvmToType(eraseRegionsAndHeapEffects(tpe), loc)
    case Type.JvmToEff(tpe, loc)                  => Type.JvmToEff(eraseRegionsAndHeapEffects(tpe), loc)
    case Type.UnresolvedJvmType(_, _)             => t
  }

  /** Rewrites `tpe`'s regions to `Global` and its heap effects to `IO`, defaults its free vars, and reduces/normalizes the result. */
  private[monomorph2] def groundType(tpe: Type)(implicit root: TypedAst.Root, flix: Flix): Type =
    Canonicalization.simplify(eraseRegionsAndHeapEffects(tpe).map(Canonicalization.default), isGround = true)
}
