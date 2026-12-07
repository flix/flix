/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.unification

import ca.uwaterloo.flix.language.ast.shared.RegionScope
import ca.uwaterloo.flix.language.ast.{RigidityEnv, SourceLocation, Symbol, Type, TypeConstructor}

import scala.annotation.tailrec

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
