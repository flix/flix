/*
 *  Copyright 2024 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.unification

import ca.uwaterloo.flix.api.{Flix, FlixEvent}
import ca.uwaterloo.flix.language.ast.shared.RegionScope
import ca.uwaterloo.flix.language.ast.{Kind, RigidityEnv, SourceLocation, Symbol, Type, TypeConstructor}
import ca.uwaterloo.flix.language.phase.typer.TypeConstraint
import ca.uwaterloo.flix.language.phase.typer.TypeConstraint.Provenance
import ca.uwaterloo.flix.language.phase.unification.set.Equation.Status
import ca.uwaterloo.flix.language.phase.unification.set.{Equation, SetFormula, SetSubstitution, SetUnification}
import ca.uwaterloo.flix.language.phase.unification.shared.CofiniteIntSet
import ca.uwaterloo.flix.language.phase.unification.zhegalkin.ZhegalkinAlgebra
import ca.uwaterloo.flix.util.{ChaosMonkey, InternalCompilerException, Result}

import scala.collection.immutable.SortedSet

object EffUnification3 {

  /**
    * The Global Zhegalkin Algebra used for effects.
    */
  val Algebra: ZhegalkinAlgebra[CofiniteIntSet] = new ZhegalkinAlgebra[CofiniteIntSet](CofiniteIntSet.LatticeOps)

  /**
    * Controls whether to enable solve-and-retry for subeffecting: the strict reading of subeffect
    * constraints is tried before the lax reading.
    */
  var EnableSmartSubeffecting: Boolean = true

  /**
    * Computes an MGU for **ALL* equations in `eqs0` and subeffect constraints in `subs0`.
    *
    * Returns `Result.Ok(s)` if *ALL* constraints were solvable.
    * The returned substitution `s` is an MGU for `eqs0` that also satisfies `subs0`.
    *
    * Returns `Result.Err(l)` if *a single constraint* is unsolvable.
    * The returned list `l` is a non-empty list of equations that were unsolvable (i.e. in conflict).
    * The equations in `l` are derived from the constraints but are not a strict subset of them.
    * That is, an equation in `l` may not directly correspond to any input constraint. However, their source locations are valid.
    *
    * Returns `Result.Err(eqs0 ++ subs0)` if a constraint is ill-kinded. Hence, it is better to handle ill-kinded constraints elsewhere.
    *
    * Note: Treats `Type.Error` as a constant, i.e. only equal to itself. Hence, it is better to drop constraints that contain `Type.Error`.
    *
    * An equation that the rewrite rules leave with more than `maxVars` variables is too complex
    * to solve: it is returned as a conflict whose provenance is a timeout.
    *
    * A subeffect constraint `s ⊑ t` is read in one of two ways:
    *   - strictly, as the equation `t ~ s`, whose solution is the minimal solution of the
    *     constraint (a solution of the equation is always a solution of the constraint), or
    *   - laxly, as the equation `s ∩ ¬t ~ ∅`, which is the constraint itself.
    *
    * The strict reading is only used when the upper bound `t` is a flexible variable, e.g. for a
    * lambda whose effect must be at least that of its body: it binds the variable to the smallest
    * effect. When the upper bound is not a variable, e.g. the declared effect of a def, the strict
    * reading would instead force the variables of `s` to absorb every effect of `t` that `s` does
    * not use, so such constraints are always read laxly.
    *
    * The strict reading is tried first (phase 1), but only at the top level of a def. A nested region
    * solve sees the constraints of the region alone, so committing to the minimal solution there would
    * decide a constraint whose upper bound the enclosing def forces, such as a checked cast inside a
    * region of a def declared `IO`, before that force is in view. The lax reading is used for every
    * constraint (phase 2) if the first system has no solution, and in every nested solve.
    *
    * Invariant: For every polymorphic effect constructor in the constraints, all saturated
    * occurrences must have identical type arguments. The caller must first equate and
    * solve these arguments, and apply the resulting substitution to the constraints. For example,
    * `F[a]` and `F[b]` may reach this function only after `a` and `b` have become equal;
    * `F[Int32]` and `F[String]` must be rejected by ordinary type unification beforehand.
    */
  def unifyAll(eqs0: List[TypeConstraint.Equality], subs0: List[TypeConstraint.SubEff], scope: RegionScope, renv: RigidityEnv, maxVars: Int)(implicit flix: Flix): Result[Substitution, List[TypeConstraint]] = {
    // Performance: Nothing to do if there are no constraints.
    if (eqs0.isEmpty && subs0.isEmpty) {
      return Result.Ok(Substitution.empty)
    }

    // Randomly reorder the constraints using the chaos monkey.
    val eqs = ChaosMonkey.chaos(eqs0)
    val subs = ChaosMonkey.chaos(subs0)

    // Add to implicit context.
    implicit val scopeImplicit: RegionScope = scope
    implicit val renvImplicit: RigidityEnv = renv

    // Choose a unique number for each atom. Use the original constraint order so the effect
    // argument representative stored in the bimap is independent of the chaos monkey.
    implicit val bimap: AtomBimap = AtomBimap.fromConstraints(eqs0, subs0)

    //
    // Phase 1: Try to solve without subeffecting: subeffect constraints with a flexible upper bound
    // are read strictly. Only at the top level, where the whole system is in view.
    //
    if (EnableSmartSubeffecting && scope == RegionScope.Top) {
      try {
        val equations = toEquations(eqs) ::: subs.map(toStrictEquation)
        val (unsolvedEqns, resultSubst) = SetUnification.solve(equations, flix.options.xsve, maxVars)
        if (unsolvedEqns.isEmpty) {
          // We have found a valid solution without subeffecting. Return it immediately.
          return Result.Ok(fromSetSubst(resultSubst))
        }
        // Otherwise we fall through.
      } catch {
        case InvalidType(_) => // We fall through.
      }
    }

    //
    // Phase 2: With subeffecting: every subeffect constraint is read laxly.
    //
    try {
      val equations = toEquations(eqs) ::: subs.map(toLaxEquation)
      flix.emitEvent(FlixEvent.SolveEffEquations(equations))
      val (unsolvedEqns, resultSubst) = SetUnification.solve(equations, flix.options.xsve, maxVars)
      if (unsolvedEqns.isEmpty) {
        Result.Ok(fromSetSubst(resultSubst))
      } else {
        Result.Err(fromSetEquations(unsolvedEqns))
      }
    } catch {
      case InvalidType(_) =>
        // The effect constraints are invalid.
        // We don't call these conflicted because TypeReduction may make these valid later.
        val constrs: List[TypeConstraint] = eqs ::: subs
        Result.Err(constrs)
    }
  }

  /**
    * Returns the given list of type equations as a list of set equations.
    */
  private def toEquations(l: List[TypeConstraint.Equality])(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): List[Equation] =
    l.map(toEquation)

  /**
    * Translates `eq` into a equation of [[SetFormula]].
    *
    * Throws [[InvalidType]] for types not convertible to [[SetFormula]].
    */
  private def toEquation(eq: TypeConstraint.Equality)(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): Equation = {
    val TypeConstraint.Equality(tpe1, tpe2, prov) = eq
    Equation.mk(toFormula(tpe1), toFormula(tpe2), prov.loc)
  }

  /**
    * Returns `t` as a [[SetFormula]]: `t` is an effect or an index of an effect family.
    */
  private def toFormula(t: Type)(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): SetFormula = t.kind match {
    case Kind.Index(fam) => toIndexFormula(t, fam)
    case _ => toSetFormula(t)
  }

  /**
    * Returns the mask of the (closed) effect family `fam`: the set of all its cases.
    */
  private def mask(fam: Symbol.EffSym)(implicit m: AtomBimap): SetFormula = {
    val elms = fam.universe.foldLeft(SortedSet.empty[Int]) {
      case (acc, c) =>
        // Note: A case is unbound only for a program with two effects of one name, which the Namer reports.
        val x = m.getForwardIndex(EffAtom.Case(c))
        if (x < 0) acc else acc + x
    }
    SetFormula.mkElemSet(elms)
  }

  /**
    * Returns the index `t` of the effect family `fam` as a [[SetFormula]]: a subset of the mask of `fam`.
    *
    * Throws [[InvalidType]] if `t` is not valid.
    */
  private def toIndexFormula(t: Type, fam: Symbol.EffSym)(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): SetFormula = t match {
    case tpe@Type.Var(_, _) =>
      val atom = EffAtom.fromType(tpe)
      val x = m.getForwardIndex(atom)
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound index variable: '$tpe'.", tpe.loc)
      val v = atom match {
        case EffAtom.VarFlex(_) => SetFormula.Var(x)
        case EffAtom.VarRigid(_) => SetFormula.Cst(x)
        case _ => throw InternalCompilerException(s"Unexpected atom representation ($atom) of variable ($tpe)", tpe.loc)
      }
      SetFormula.mkInter(v, mask(fam))

    case Type.Cst(TypeConstructor.IndexCase(sym), _) =>
      val x = m.getForwardIndex(EffAtom.Case(sym))
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound case: '$sym'.", sym.loc)
      SetFormula.mkElemSet(x)

    case Type.Cst(TypeConstructor.IndexEmpty(_), _) => SetFormula.Empty

    case Type.Cst(TypeConstructor.Error(_, _), _) => toSetFormula(t)

    case Type.Apply(Type.Cst(TypeConstructor.IndexComplement(_), _), tpe1, _) =>
      SetFormula.mkDiff2(mask(fam), toIndexFormula(tpe1, fam))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexUnion(_), _), tpe1, _), tpe2, _) =>
      SetFormula.mkUnion2(toIndexFormula(tpe1, fam), toIndexFormula(tpe2, fam))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexIntersection(_), _), tpe1, _), tpe2, _) =>
      SetFormula.mkInter(toIndexFormula(tpe1, fam), toIndexFormula(tpe2, fam))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexSymmetricDiff(_), _), tpe1, _), tpe2, _) =>
      SetFormula.mkXor2(toIndexFormula(tpe1, fam), toIndexFormula(tpe2, fam))

    // The projection of an effect onto the family: the effect under the mask.
    case Type.Apply(Type.Cst(TypeConstructor.IndexProjection(_), _), eff, _) =>
      SetFormula.mkInter(toSetFormula(eff), mask(fam))

    case Type.Alias(_, _, tpe, _) => toIndexFormula(tpe, fam)

    case _ => throw InvalidType(t)
  }

  /**
    * Translates `sub` into an equation of [[SetFormula]] for the strict phase: a constraint whose
    * upper bound is a flexible variable is read strictly, i.e. solved by its minimal solution rather
    * than its most general one, so `s ⊑ x` becomes `x ~ s`, and every other constraint is read
    * laxly (see [[toLaxEquation]]).
    *
    * Throws [[InvalidType]] for types not convertible to [[SetFormula]].
    */
  private def toStrictEquation(sub: TypeConstraint.SubEff)(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): Equation = sub match {
    case TypeConstraint.SubEff(eff1, eff2, prov) =>
      if (hasFlexibleUpperBound(sub)) {
        // The expected effect is kept on the left, as in the equality `declared ~ inferred`.
        Equation.mk(toSetFormula(eff2), toSetFormula(eff1), prov.loc)
      } else {
        toLaxEquation(sub)
      }
  }

  /**
    * Translates `sub` into an equation of [[SetFormula]] under the lax reading:
    * `s ⊑ t` becomes `s ∩ ¬t ~ ∅`.
    *
    * Throws [[InvalidType]] for types not convertible to [[SetFormula]].
    */
  private def toLaxEquation(sub: TypeConstraint.SubEff)(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): Equation = sub match {
    case TypeConstraint.SubEff(eff1, eff2, prov) =>
      val f1 = toSetFormula(eff1)
      val f2 = toSetFormula(eff2)
      Equation.mk(SetFormula.mkDiff2(f1, f2), SetFormula.Empty, prov.loc)
  }

  /**
    * Returns `true` if the upper bound of the subeffect constraint `sub` is a flexible variable.
    */
  private def hasFlexibleUpperBound(sub: TypeConstraint.SubEff)(implicit scope: RegionScope, renv: RigidityEnv): Boolean = sub.eff2 match {
    case Type.Var(sym, _) => renv.isFlexible(sym)
    case _ => false
  }

  /**
    * Returns `t` as a [[SetFormula]].
    *
    * Throws [[InvalidType]] if `t` is not valid.
    */
  private def toSetFormula(t: Type)(implicit scope: RegionScope, renv: RigidityEnv, m: AtomBimap): SetFormula = t match {
    case Type.Univ => SetFormula.Univ
    case Type.Pure => SetFormula.Empty

    case tpe@Type.Var(_, _) =>
      val atom = EffAtom.fromType(tpe)
      val x = m.getForwardIndex(atom)
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound type variable: '$tpe'.", tpe.loc)
      atom match {
        case EffAtom.VarFlex(_) => SetFormula.Var(x) // A flexible variable is a set variable.
        case EffAtom.VarRigid(_) => SetFormula.Cst(x) // A rigid variable is a constant.
        case _ => throw InternalCompilerException(s"Unexpected atom representation ($atom) of variable ($tpe)", tpe.loc)
      }

    case tpe@Type.Cst(TypeConstructor.Effect(_, _), _) =>
      val x = m.getForwardIndex(EffAtom.fromType(tpe))
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound effect: '$tpe'.", tpe.loc)
      SetFormula.mkElemSet(x)

    // An effect family at an index: the index, read as a subset of the mask of the family.
    case Type.Apply(Type.Cst(TypeConstructor.Effect(fam, Kind.Arrow(Kind.Index(_), Kind.Eff)), _), idx, _) =>
      toIndexFormula(idx, fam)

    case tpe@Type.Apply(_, _, _) if isSaturatedEffect(tpe) =>
      val x = m.getForwardIndex(EffAtom.fromType(tpe))
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound effect: '$tpe'.", tpe.loc)
      SetFormula.mkElemSet(x)

    case tpe@Type.Cst(TypeConstructor.Region(_), _) =>
      val x = m.getForwardIndex(EffAtom.fromType(tpe))
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound effect: '$tpe'.", tpe.loc)
      SetFormula.mkElemSet(x)

    case tpe@Type.AssocType(_, _, _, _) =>
      val x = m.getForwardIndex(EffAtom.fromType(tpe))
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound associated type: '$tpe'.", tpe.loc)
      SetFormula.Cst(x)

    case tpe@Type.Cst(TypeConstructor.Error(_, _), _) =>
      val x = m.getForwardIndex(EffAtom.fromType(tpe))
      if (x < 0) throw InternalCompilerException(s"Unexpected unbound error type: '$tpe'.", tpe.loc)
      SetFormula.Var(x)

    case Type.Apply(Type.Cst(TypeConstructor.Complement, _), tpe1, _) =>
      SetFormula.mkCompl(toSetFormula(tpe1))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Union, _), tpe1, _), tpe2, _) =>
      SetFormula.mkUnion2(toSetFormula(tpe1), toSetFormula(tpe2))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Intersection, _), tpe1, _), tpe2, _) =>
      SetFormula.mkInter(toSetFormula(tpe1), toSetFormula(tpe2))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Difference, _), tpe1, _), tpe2, _) =>
      SetFormula.mkDiff2(toSetFormula(tpe1), toSetFormula(tpe2))

    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.SymmetricDiff, _), tpe1, _), tpe2, _) =>
      val f1 = toSetFormula(tpe1)
      val f2 = toSetFormula(tpe2)
      SetFormula.mkXor2(f1, f2)

    case Type.Alias(_, _, tpe, _) => toSetFormula(tpe)

    case _ => throw InvalidType(t)
  }

  /**
    * Returns whether `tpe` is a saturated application of an effect constructor.
    *
    * For example, if a declared effect `F` has kind `Type -> Eff`, then `F[Int32]` is saturated while `F` is not.
    */
  private def isSaturatedEffect(tpe: Type): Boolean = {
    if (tpe.kind != Kind.Eff) {
      false
    } else {
      tpe.baseType match {
        case Type.Cst(TypeConstructor.Effect(_, _), _) => true
        case _ => false
      }
    }
  }

  /** Returns [[Substitution]] where each mapping in `s` is converted to [[Type]]. */
  private def fromSetSubst(s: SetSubstitution)(implicit m: AtomBimap): Substitution = {
    Substitution(s.m.foldLeft(Map.empty[Symbol.KindedTypeVarSym, Type]) {
      case (macc, (k, SetFormula.Var(x))) if k == x => macc
      case (macc, (k, v)) =>
        m.getBackward(k) match {
          case Some(EffAtom.VarFlex(sym)) =>
            // A proper var. Add it to the substitution: an index variable is bound to an index, any other variable to an effect.
            sym.kind match {
              case Kind.Index(fam) => macc + (sym -> fromIndexFormula(v, fam, sym.loc))
              case _ => macc + (sym -> fromSetFormula(v, sym.loc))
            }

          case Some(EffAtom.Error(_)) =>
            // An error type. Don't add it to the substitution.
            macc

          case Some(a) =>
            // An invalid atom. Crash.
            throw InternalCompilerException(s"Unexpected atom '$a' for key '$k'.", SourceLocation.Unknown)

          case None =>
            // An unbound identifier. Crash.
            throw InternalCompilerException(s"Unexpected unbound variable '$k'.", SourceLocation.Unknown)
        }
    })
  }

  /**
    * Returns the given list of equations as a list of type equalities.
    */
  private def fromSetEquations(l: List[Equation])(implicit m: AtomBimap): List[TypeConstraint] =
    l.map {
      case Equation(f1, f2, status, loc) =>
        val t1 = fromSetFormula(f1, loc)
        val t2 = fromSetFormula(f2, loc)
        val prov = status match {
          case Status.Pending => Provenance.Match(t1, t2, loc)
          case Status.Unsolvable => Provenance.Match(t1, t2, loc)
          case Status.Timeout(msg) => Provenance.Timeout(msg, loc)
        }
        TypeConstraint.Conflicted(t1, t2, prov)
    }

  /**
    * Returns `f`, read under the mask of the effect family `fam`, as an index of `fam` with location `loc`.
    */
  private def fromIndexFormula(f: SetFormula, fam: Symbol.EffSym, loc: SourceLocation)(implicit m: AtomBimap): Type = {
    def atomAt(i: Int): Type = m.getBackward(i) match {
      case Some(atom) => m.toIndexType(atom, fam, loc)
      case None => throw InternalCompilerException(s"Unexpected unbound identifier '$i'", loc)
    }

    /** Returns the cases of `fam` among the elements `s`. An element that is not a case of `fam` has no part in the family. */
    def casesOf(s: SortedSet[Int]): SortedSet[Symbol.EffCaseSym] = s.foldLeft(SortedSet.empty[Symbol.EffCaseSym]) {
      case (acc, i) => m.getBackward(i) match {
        case Some(EffAtom.Case(sym)) if sym.eff == fam => acc + sym
        case Some(_) => acc
        case None => throw InternalCompilerException(s"Unexpected unbound identifier '$i'", loc)
      }
    }

    f match {
      case SetFormula.Univ => Type.mkIndexAll(fam, loc)
      case SetFormula.Empty => Type.mkIndexEmpty(fam, loc)
      case SetFormula.Cst(c) => atomAt(c)
      case SetFormula.Var(x) => atomAt(x)
      case SetFormula.ElemSet(s) => Type.mkIndexCases(casesOf(s).toList, fam, loc)
      case SetFormula.Compl(SetFormula.ElemSet(s)) =>
        // The complement is taken within the family. It is written with the fewest cases.
        val in = casesOf(s)
        val out = fam.universe -- in
        if (in.isEmpty) Type.mkIndexAll(fam, loc)
        else if (in.size <= out.size) Type.mkIndexComplement(Type.mkIndexCases(in.toList, fam, loc), fam, loc)
        else Type.mkIndexCases(out.toList, fam, loc)
      case SetFormula.Compl(f1) => Type.mkIndexComplement(fromIndexFormula(f1, fam, loc), fam, loc)
      case SetFormula.Inter(l) =>
        l.toList.map(fromIndexFormula(_, fam, loc)).reduce(Type.mkIndexIntersection(_, _, fam, loc))
      case SetFormula.Union(l) =>
        l.toList.map(fromIndexFormula(_, fam, loc)).reduce(Type.mkIndexUnion(_, _, fam, loc))
      case SetFormula.Xor(other) =>
        other.map(fromIndexFormula(_, fam, loc)).reduce(Type.mkIndexSymmetricDiff(_, _, fam, loc))
    }
  }

  /**
    * Returns `f` as a type with location `loc`.
    *
    * Both constants and variables are mapped back to generic type variables. The rigidity
    * environment, in the type world, distinguishes their rigidity or flexibility.
    */
  private def fromSetFormula(f: SetFormula, loc: SourceLocation)(implicit m: AtomBimap): Type = f match {
    case SetFormula.Univ => Type.Univ
    case SetFormula.Empty => Type.Pure
    case SetFormula.Cst(c) => m.getBackward(c) match {
      case Some(atom) => m.toType(atom, loc)
      case None => throw InternalCompilerException(s"Unexpected unbound constant identifier '$c'", loc)
    }
    case SetFormula.Var(x) => m.getBackward(x) match {
      case Some(atom) => m.toType(atom, loc)
      case None => throw InternalCompilerException(s"Unexpected unbound variable identifier '$x'", loc)
    }
    case SetFormula.ElemSet(s) =>
      val atoms = s.toList.map(e => m.getBackward(e) match {
        case Some(atom) => atom
        case None => throw InternalCompilerException(s"Unexpected unbound element identifier '$e'", loc)
      })
      // The cases of one effect family are one effect: the family at the index of those cases.
      val families = atoms.collect { case EffAtom.Case(sym) => sym }.groupBy(_.eff).toList.sortBy(_._1).map {
        case (fam, cases) =>
          val idx = if (cases.to(SortedSet) == fam.universe) Type.mkIndexAll(fam, loc) else Type.mkIndexCases(cases.sorted, fam, loc)
          Type.mkIndexedEffect(fam, idx, loc)
      }
      val others = atoms.filterNot(_.isInstanceOf[EffAtom.Case]).map(m.toType(_, loc))
      Type.mkUnion(others ::: families, loc)
    case SetFormula.Compl(f1) => Type.mkComplement(fromSetFormula(f1, loc), loc)

    case SetFormula.Inter(l) =>
      // An index of a family is within the family: `F[i] & F[all]` is `F[i]`.
      val ts = l.toList.map(fromSetFormula(_, loc))
      val indexed = ts.collect { case Type.Apply(Type.Cst(TypeConstructor.Effect(fam, Kind.Arrow(Kind.Index(_), Kind.Eff)), _), idx, _) if !Type.IndexAll.unapply(idx) => fam }.toSet
      val kept = ts.filter {
        case Type.Apply(Type.Cst(TypeConstructor.Effect(fam, Kind.Arrow(Kind.Index(_), Kind.Eff)), _), Type.IndexAll(), _) => !indexed.contains(fam)
        case _ => true
      }
      Type.mkIntersection(kept, loc)

    case SetFormula.Union(l) =>
      Type.mkUnion(l.toList.map(fromSetFormula(_, loc)), loc)

    case SetFormula.Xor(other) =>
      Type.mkSymmetricDiff(other.map(fromSetFormula(_, loc)), loc)
  }
}
