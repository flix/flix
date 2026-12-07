/*
 *  Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.unification

import ca.uwaterloo.flix.language.ast.shared.RegionScope
import ca.uwaterloo.flix.language.ast.shared.SymUse.AssocTypeSymUse
import ca.uwaterloo.flix.language.ast.{Kind, RigidityEnv, SourceLocation, Symbol, Type, TypeConstructor}
import ca.uwaterloo.flix.language.phase.typer.TypeConstraint
import ca.uwaterloo.flix.util.collection.Nel

import scala.collection.mutable

private object AtomBimap {

  /**
    * Returns an [[AtomBimap]] numbering the [[EffAtom]]s of `eqs` and `subs` using [[EffAtom.collectAtoms]].
    * The map also records the type arguments of each polymorphic effect constructor so that the
    * effect applications can be reconstructed after set unification.
    *
    * The atoms are sorted before numbering: the assignment must be deterministic across
    * runs since it determines the solving order in
    * [[ca.uwaterloo.flix.language.phase.unification.set.SetUnification]].
    */
  def fromConstraints(eqs: List[TypeConstraint.Equality], subs: List[TypeConstraint.SubEff])(implicit scope: RegionScope, renv: RigidityEnv): AtomBimap = {
    // The distinct effect atoms that occur in the constraints.
    val buf = mutable.HashSet.empty[EffAtom]

    // The arguments used to reconstruct each polymorphic effect after set unification.
    val effectArgs = mutable.Map.empty[Symbol.EffSym, Nel[Type]]
    for (eq <- eqs) {
      EffAtom.collectAtoms(eq.tpe1, buf, effectArgs)
      EffAtom.collectAtoms(eq.tpe2, buf, effectArgs)
    }
    for (sub <- subs) {
      EffAtom.collectAtoms(sub.eff1, buf, effectArgs)
      EffAtom.collectAtoms(sub.eff2, buf, effectArgs)
    }
    fromAtoms(buf, effectArgs.toMap)
  }

  /**
    * Returns an [[AtomBimap]] numbering `atoms` from `0` to `n - 1` in sorted order.
    * `effectArgs` maps each polymorphic effect constructor to its non-empty type argument list.
    */
  private def fromAtoms(atoms: mutable.HashSet[EffAtom], effectArgs: Map[Symbol.EffSym, Nel[Type]]): AtomBimap = {
    val arr = atoms.toArray
    java.util.Arrays.sort(arr, implicitly[Ordering[EffAtom]])
    var forward = Map.empty[EffAtom, Int]
    var i = 0
    while (i < arr.length) {
      forward = forward.updated(arr(i), i)
      i += 1
    }
    new AtomBimap(forward, arr, effectArgs)
  }
}

/**
  * A bidirectional mapping between [[EffAtom]]s and dense indices `0..n-1`.
  *
  * Performance: The forward map is hash-based and the backward map is an array, avoiding
  * the ordered-comparison cost of sorted maps on the hot path of effect unification. The
  * index assignment itself must be deterministic; it is always derived from atoms in
  * sorted order.
  */
private final class AtomBimap(forward: Map[EffAtom, Int], backward: Array[EffAtom], effectArgs: Map[Symbol.EffSym, Nel[Type]]) {

  /** Returns the index of `a`, or -1 if absent (allocation-free). */
  def getForwardIndex(a: EffAtom): Int = forward.getOrElse(a, -1)

  /**
    * Optionally returns the atom at index `i`.
    *
    * Callers probe indices outside `0..n-1` (e.g. fresh variables introduced during
    * solving) and rely on `None` for those — the bounds check is load-bearing.
    */
  def getBackward(i: Int): Option[EffAtom] =
    if (i >= 0 && i < backward.length) Some(backward(i)) else None

  /** Returns the variable `sym` as an effect: itself, or `F[sym]` if it is an index variable of the family `F`. */
  private def indexedIfIndex(sym: Symbol.KindedTypeVarSym, loc: SourceLocation): Type = sym.kind match {
    case Kind.Index(fam) => Type.mkIndexedEffect(fam, Type.Var(sym, loc), loc)
    case _ => Type.Var(sym, loc)
  }

  /**
    * Returns the index of the effect family `fam` that `atom` denotes when it is read under the mask of `fam`.
    *
    * A case of `fam` is itself and an index variable of `fam` is itself. A case or an index variable of another
    * family, a plain effect and a region have no part in `fam`. An effect variable or an associated effect is
    * read through the projection onto `fam`.
    */
  def toIndexType(atom: EffAtom, fam: Symbol.EffSym, loc: SourceLocation): Type = atom match {
    case EffAtom.Case(sym) =>
      if (sym.eff == fam) Type.Cst(TypeConstructor.IndexCase(sym), loc) else Type.mkIndexEmpty(fam, loc)
    case EffAtom.VarRigid(sym) => indexOfVar(sym, fam, loc)
    case EffAtom.VarFlex(sym) => indexOfVar(sym, fam, loc)
    case EffAtom.Eff(_) => Type.mkIndexEmpty(fam, loc)
    case EffAtom.Region(_) => Type.mkIndexEmpty(fam, loc)
    case EffAtom.Assoc(_, _) => Type.mkIndexProjection(fam, toType(atom, loc), loc)
    case EffAtom.Error(id) => Type.Cst(TypeConstructor.Error(id, Kind.Index(fam)), loc)
  }

  /** Returns the variable `sym` as an index of the family `fam`. */
  private def indexOfVar(sym: Symbol.KindedTypeVarSym, fam: Symbol.EffSym, loc: SourceLocation): Type = sym.kind match {
    case Kind.Index(f) => if (f == fam) Type.Var(sym, loc) else Type.mkIndexEmpty(fam, loc)
    case _ => Type.mkIndexProjection(fam, Type.Var(sym, loc), loc)
  }

  /** Returns the [[Type]] represented by `atom` with location `loc`. */
  def toType(atom: EffAtom, loc: SourceLocation): Type = atom match {
    case EffAtom.Eff(sym) =>
      effectArgs.get(sym) match {
        case None => Type.Cst(TypeConstructor.Effect(sym, Kind.Eff), loc)
        case Some(args) =>
          val ts = args.toList
          val kind = Kind.mkArrowTo(ts.map(_.kind), Kind.Eff)
          Type.mkApply(Type.Cst(TypeConstructor.Effect(sym, kind), loc), ts, loc)
      }
    case EffAtom.Region(sym) => Type.Cst(TypeConstructor.Region(sym), loc)
    // As an effect, a case `L` of the family `F` is `F[L]`, and an index variable `i` of `F` is `F[i]`.
    case EffAtom.Case(sym) => Type.mkIndexedEffect(sym.eff, Type.Cst(TypeConstructor.IndexCase(sym), loc), loc)
    case EffAtom.VarRigid(sym) => indexedIfIndex(sym, loc)
    case EffAtom.VarFlex(sym) => indexedIfIndex(sym, loc)
    case EffAtom.Assoc(sym, arg0) =>
      Type.AssocType(AssocTypeSymUse(sym, loc), toType(arg0, loc), Kind.Eff, loc)
    case EffAtom.Error(id) => Type.Cst(TypeConstructor.Error(id, Kind.Eff), loc)
  }
}
