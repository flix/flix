/*
 *  Copyright 2024 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.unification

import ca.uwaterloo.flix.language.ast.shared.RegionScope
import ca.uwaterloo.flix.language.ast.shared.SymUse.AssocTypeSymUse
import ca.uwaterloo.flix.language.ast.{Kind, RigidityEnv, SourceLocation, Symbol, Type, TypeConstructor}
import ca.uwaterloo.flix.util.collection.Nel

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * Atomic effects that can be represented as atoms in
  * [[ca.uwaterloo.flix.language.phase.unification.set.SetFormula]]. Atomic effects are
  * variables, effects, heap effects, errors, or simple associated effects, described in the grammar below.
  *
  * atom ::= VarFlex | VarRigid | Eff | Heap region | Error | atomAssoc
  * atomAssoc ::= Assoc atomAssoc | VarRigid
  * region ::= VarRigid | RegionCst | Global
  *
  * An effect with `Type` parameters is identified by its symbol alone. A heap effect (`Read` or `Write`)
  * is identified by its symbol and its region argument, so `Read[r1]` and `Read[r2]` are two atoms.
  * A heap effect of a flexible region variable is not an atom: `Read[x] + e ~ Read[r1] + Read[r2]`
  * has the incomparable solutions `x = r1` and `x = r2`, so there is no most general unifier.
  */
private sealed trait EffAtom extends Ordered[EffAtom] {
  override def compare(that: EffAtom): Int = (this, that) match {
    case (EffAtom.VarFlex(sym1), EffAtom.VarFlex(sym2)) => sym1.id - sym2.id
    case (EffAtom.VarRigid(sym1), EffAtom.VarRigid(sym2)) => sym1.id - sym2.id
    case (EffAtom.Eff(sym1), EffAtom.Eff(sym2)) => sym1.compare(sym2)
    case (EffAtom.Heap(sym1, reg1), EffAtom.Heap(sym2, reg2)) =>
      val symCmp = sym1.compare(sym2)
      if (symCmp != 0) symCmp else reg1.compare(reg2)
    case (EffAtom.Assoc(sym1, arg1), EffAtom.Assoc(sym2, arg2)) =>
      val symCmp = sym1.compare(sym2)
      if (symCmp != 0) symCmp else arg1.compare(arg2)
    case (EffAtom.Error(id1), EffAtom.Error(id2)) => id1 - id2
    case _ =>
      def ordinal(a: EffAtom): Int = a match {
        case EffAtom.VarFlex(_) => 0
        case EffAtom.VarRigid(_) => 1
        case EffAtom.Heap(_, _) => 2
        case EffAtom.Eff(_) => 3
        case EffAtom.Assoc(_, _) => 4
        case EffAtom.Error(_) => 5
      }

      ordinal(this) - ordinal(that)
  }
}

private object EffAtom {
  /** Representing a flexible variable. */
  case class VarFlex(sym: Symbol.KindedTypeVarSym) extends EffAtom

  /** Representing a rigid variable. */
  case class VarRigid(sym: Symbol.KindedTypeVarSym) extends EffAtom

  /** Represents an effect constructor. */
  case class Eff(sym: Symbol.EffSym) extends EffAtom

  /** Represents an associated effect. */
  case class Assoc(sym: Symbol.AssocTypeSym, arg: EffAtom) extends EffAtom

  /** Represents a heap effect, i.e. `Read` or `Write`, of a region. */
  case class Heap(sym: Symbol.EffSym, region: RegionAtom) extends EffAtom

  /** Represents an error type. */
  case class Error(id: Int) extends EffAtom

  /** Returns the [[EffAtom]] representation of `t` or throws [[InvalidType]]. */
  @tailrec
  def fromType(t: Type)(implicit scope: RegionScope, renv: RigidityEnv): EffAtom = t match {
    case Type.Var(sym, _) if renv.isRigid(sym) => EffAtom.VarRigid(sym)
    case Type.Var(sym, _) => EffAtom.VarFlex(sym)
    case Type.Cst(TypeConstructor.Effect(sym, Kind.Eff), _) => EffAtom.Eff(sym)
    case Type.Apply(Type.Cst(TypeConstructor.Effect(sym, _), _), r, _) if Symbol.isHeapEff(sym) =>
      RegionAtom.fromType(r) match {
        case Some(region) => EffAtom.Heap(sym, region)
        case None => throw InvalidType(t)
      }
    case app@Type.Apply(_, _, _) if app.kind == Kind.Eff => app.baseType match {
      case Type.Cst(TypeConstructor.Effect(sym, _), _) => EffAtom.Eff(sym)
      case _ => throw InvalidType(t)
    }
    case assoc@Type.AssocType(_, _, _, _) => assocFromType(assoc)
    case Type.Cst(TypeConstructor.Error(id, _), _) => EffAtom.Error(id)
    case Type.Alias(_, _, tpe, _) => fromType(tpe)
    case _ => throw InvalidType(t)
  }

  /** Returns the [[EffAtom]] representation of `t` or throws [[InvalidType]]. */
  private def assocFromType(t: Type)(implicit scope: RegionScope, renv: RigidityEnv): EffAtom = t match {
    case Type.Var(sym, _) if renv.isRigid(sym) => EffAtom.VarRigid(sym)
    case Type.AssocType(AssocTypeSymUse(sym, _), arg, _, _) => EffAtom.Assoc(sym, assocFromType(arg))
    case Type.Alias(_, _, tpe, _) => assocFromType(tpe)
    case _ => throw InvalidType(t)
  }

  /**
    * Adds the valid [[EffAtom]]s that occur in `t` (according to [[EffAtom.fromType]]) to `acc`.
    * Invalid or unrelated types are ignored.
    *
    * The validity of atoms are checked top-down, so even though `MyTrait.MyType[x]` is a valid
    * atom where `x` is rigid, `collectAtoms(MyTrait.MyType[MyTrait.MyType[x] ∪ IO], acc)` will
    * add nothing since the outermost associated type is not valid. This behaviour aligns with
    * the needs of [[EffUnification3.toSetFormula]].
    *
    * Examples:
    *   - `collectAtoms(F[Int32] ∪ ef, acc, effectArgs)` adds `Eff(F)` and `VarFlex(ef)`
    *     to `acc`, and records `F -> Nel(Int32)` in `effectArgs`
    *   - `collectAtoms(Indexable.Aef[Error], acc, effectArgs)` adds nothing
    *
    * @param t the type whose effect atoms are collected.
    * @param acc the set to which the collected atoms are added.
    * @param effectArgs the map from polymorphic effect constructors to their non-empty argument lists.
    */
  def collectAtoms(t: Type, acc: mutable.HashSet[EffAtom], effectArgs: mutable.Map[Symbol.EffSym, Nel[Type]])(implicit scope: RegionScope, renv: RigidityEnv): Unit = t match {
    case Type.Var(sym, _) if renv.isRigid(sym) => acc += EffAtom.VarRigid(sym)
    case Type.Var(sym, _) => acc += EffAtom.VarFlex(sym)
    case Type.Cst(TypeConstructor.Effect(sym, Kind.Eff), _) => acc += EffAtom.Eff(sym)
    case Type.Apply(Type.Cst(TypeConstructor.Effect(sym, _), _), r, _) if Symbol.isHeapEff(sym) =>
      RegionAtom.fromType(r).foreach(region => acc += EffAtom.Heap(sym, region))
    case app@Type.Apply(tpe1, tpe2, _) => app.baseType match {
      case Type.Cst(TypeConstructor.Effect(sym, _), _) if app.kind == Kind.Eff =>
        acc += EffAtom.Eff(sym)
        effectArgs.getOrElseUpdate(sym, Nel.unsafeFrom(app.typeArguments))
      case _ =>
        collectAtoms(tpe1, acc, effectArgs)
        collectAtoms(tpe2, acc, effectArgs)
    }
    case Type.Cst(TypeConstructor.Error(id, _), _) => acc += EffAtom.Error(id)
    case Type.Alias(_, _, tpe, _) => collectAtoms(tpe, acc, effectArgs)
    case assoc@Type.AssocType(_, _, _, _) => getAssocAtoms(assoc).foreach(acc += _)
    case _ => ()
  }

  /**
    * Returns the [[EffAtom]] of `t` if it is a valid associated [[EffAtom]] (according to
    * [[EffAtom.assocFromType]]). Invalid or unrelated types return [[None]].
    */
  private def getAssocAtoms(t: Type)(implicit scope: RegionScope, renv: RigidityEnv): Option[EffAtom] = t match {
    case Type.Var(sym, _) if renv.isRigid(sym) => Some(EffAtom.VarRigid(sym))
    case Type.AssocType(AssocTypeSymUse(sym, _), arg, _, _) =>
      getAssocAtoms(arg).map(EffAtom.Assoc(sym, _))
    case Type.Alias(_, _, tpe, _) => getAssocAtoms(tpe)
    case _ => None
  }

}

/**
  * The region of a heap effect atom: a rigid region variable, the constant of a `region` scope, or the global region.
  */
private sealed trait RegionAtom extends Ordered[RegionAtom] {
  override def compare(that: RegionAtom): Int = (this, that) match {
    case (RegionAtom.Var(sym1), RegionAtom.Var(sym2)) => sym1.id - sym2.id
    case (RegionAtom.Cst(sym1), RegionAtom.Cst(sym2)) => sym1.compare(sym2)
    case (RegionAtom.Global, RegionAtom.Global) => 0
    case _ =>
      def ordinal(r: RegionAtom): Int = r match {
        case RegionAtom.Var(_) => 0
        case RegionAtom.Cst(_) => 1
        case RegionAtom.Global => 2
      }

      ordinal(this) - ordinal(that)
  }
}

private object RegionAtom {
  /** Represents a rigid region variable. */
  case class Var(sym: Symbol.KindedTypeVarSym) extends RegionAtom

  /** Represents the constant of a `region` scope. */
  case class Cst(sym: Symbol.RegionSym) extends RegionAtom

  /** Represents the global region. */
  case object Global extends RegionAtom

  /**
    * Optionally returns the [[RegionAtom]] representation of the region `t`.
    *
    * Returns `None` if `t` is a flexible region variable (or not a region at all).
    */
  @tailrec
  def fromType(t: Type)(implicit scope: RegionScope, renv: RigidityEnv): Option[RegionAtom] = t match {
    case Type.Var(sym, _) => if (renv.isRigid(sym)) Some(RegionAtom.Var(sym)) else None
    case Type.Cst(TypeConstructor.Region(sym), _) => Some(RegionAtom.Cst(sym))
    case Type.Cst(TypeConstructor.Global, _) => Some(RegionAtom.Global)
    case Type.Alias(_, _, tpe, _) => fromType(tpe)
    case _ => None
  }

  /** Returns the [[Type]] represented by `region` with location `loc`. */
  def toType(region: RegionAtom, loc: SourceLocation): Type = region match {
    case RegionAtom.Var(sym) => Type.Var(sym, loc)
    case RegionAtom.Cst(sym) => Type.Cst(TypeConstructor.Region(sym), loc)
    case RegionAtom.Global => Type.Cst(TypeConstructor.Global, loc)
  }
}

/**
  * An exception used for partial functions that convert [[Type]] into [[EffAtom]].
  *
  * This exception should not leak outside this phase - it should always be caught. It is used to
  * avoid having [[Option]] types on recursive functions.
  */
private case class InvalidType(tpe: Type) extends RuntimeException
