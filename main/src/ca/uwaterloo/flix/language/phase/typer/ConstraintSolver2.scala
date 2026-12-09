/*
 * Copyright 2024 Matthew Lutze
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.typer

import ca.uwaterloo.flix.api.{CompilerConstants, Flix}
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.{Kind, RigidityEnv, SourceLocation, Symbol, Type, TypeConstructor}
import ca.uwaterloo.flix.language.errors.TypeError
import ca.uwaterloo.flix.language.phase.typer.TypeConstraint.Provenance
import ca.uwaterloo.flix.language.phase.typer.TypeReduction2.reduce
import ca.uwaterloo.flix.language.phase.unification.*
import ca.uwaterloo.flix.util.collection.ListOps
import ca.uwaterloo.flix.util.{ChaosMonkey, Result}

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * The constraint solver reduces a collection of constraints by iteratively applying reduction rules.
  * The result of constraint solving is a substitution and a list of constraints that could not be resolved.
  */
object ConstraintSolver2 {

  /**
    * A container for a constraint set and a substitution tree.
    *
    * This class provides several methods for manipulating the constraints.
    */
  // Invariant: the constraints always have the tree applied
  final class Soup(private val constrs: List[TypeConstraint], private val tree: SubstitutionTree) {

    /**
      * Transforms the constraint set by applying a one-to-many constraint function.
      */
    def flatMap(f: TypeConstraint => List[TypeConstraint]): Soup = {
      val newConstrs = ListOps.flatMapWithReuse(constrs)(f)
      renew(newConstrs, tree)
    }

    /**
      * Transforms the constraint set by applying a one-to-one constraint function.
      */
    def map(f: TypeConstraint => TypeConstraint): Soup = {
      val newConstrs = ListOps.mapWithReuse(constrs)(f)
      renew(newConstrs, tree)
    }

    /**
      * Transforms the constraint set by applying a one-to-many constraint function,
      * composing the result with the substitution tree.
      */
    def flatMapSubst(f: TypeConstraint => (List[TypeConstraint], SubstitutionTree)): Soup = {
      val (newConstrs, moreTree) = foldSubstitution(constrs)(f)
      renew(newConstrs, moreTree @@ tree)
    }

    /**
      * Transforms the entire set of constraints with the given many-to-many constraint function.
      */
    def blockApply(f: List[TypeConstraint] => (List[TypeConstraint], SubstitutionTree)): Soup = {
      val (newConstrs, moreTree) = f(constrs)
      renew(newConstrs, moreTree @@ tree)
    }

    /**
      * Returns the constraints and substitution tree.
      */
    def get: (List[TypeConstraint], SubstitutionTree) = (constrs, tree)

    /**
      * Performs the function `f` on the constraints until no progress is made.
      */
    @tailrec
    def exhaustively(progress: Progress)(f: (Soup, Progress) => Soup): Soup = {
      val innerProgress = Progress()
      val res = f(this, innerProgress)
      // Performance: If all constraints are solved there is nothing left to iterate on.
      if (innerProgress.query() && res.constrs.nonEmpty) {
        progress.markProgress()
        res.exhaustively(progress)(f)
      } else {
        res
      }
    }

    /**
      * Creates a new [[Soup]], but reuses this one if the arguments are the same.
      */
    private def renew(newConstrs: List[TypeConstraint], newTree: SubstitutionTree): Soup = {
      if ((constrs eq newConstrs) && (tree eq newTree)) {
        this
      } else {
        new Soup(newConstrs, newTree)
      }
    }

  }

  /**
    * Unifies the given type fully, reducing all generated constraints.
    *
    * Returns None if the type are not unifiable.
    */
  def fullyUnify(tpe1: Type, tpe2: Type, scope: RegionScope, renv: RigidityEnv)(implicit eqenv: EqualityEnv, flix: Flix): Option[Substitution] = {
    // unification is now defined as taking a single constraint and applying rules until it's done
    val constr = TypeConstraint.Equality(tpe1, tpe2, Provenance.Match(tpe1, tpe2, SourceLocation.Unknown))
    implicit val r: RigidityEnv = renv
    implicit val s: RegionScope = scope
    solveAllTypes(List(constr)) match {
      // Case 1: No constraints left. Success.
      case (Nil, subst) => Some(subst)

      // Case 2: Leftover constraints. Failure
      case (_ :: _, _) => None
    }
  }

  /**
    * Returns `true` if `tpe1` and `tpe2` are equivalent types.
    */
  def isEquivalent(tpe1: Type, tpe2: Type)(implicit eqenv: EqualityEnv, flix: Flix): Boolean = {
    // Mark everything as rigid.
    val renv = RigidityEnv.ofRigidVars(tpe1.typeVars.map(_.sym) ++ tpe2.typeVars.map(_.sym))
    ConstraintSolver2.fullyUnify(tpe1, tpe2, RegionScope.Top, renv)(eqenv, flix).isDefined
  }

  /**
    * Solves the given constraint set as far as possible.
    *
    * An effect equation with more than `maxEffVars` variables is considered too complex to solve.
    */
  def solveAll(constrs0: List[TypeConstraint], initialSubst: SubstitutionTree, maxEffVars: Int = CompilerConstants.MaxEffUnificationVars)(implicit scope: RegionScope, renv: RigidityEnv, trenv: TraitEnv, eqenv: EqualityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = {
    val (leftovers, tree) = solveToFixpoint(constrs0, initialSubst, maxEffVars)
    (reportUndeterminedRegions(leftovers), tree)
  }

  /**
    * Solves the given constraint set until no rule makes progress.
    *
    * A block of effect constraints that is still deferred is returned as it is.
    */
  private def solveToFixpoint(constrs0: List[TypeConstraint], initialSubst: SubstitutionTree, maxEffVars: Int)(implicit scope: RegionScope, renv: RigidityEnv, trenv: TraitEnv, eqenv: EqualityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = {
    // Apply the initial substitution to the constraints.
    val constrs = ListOps.mapWithReuse(constrs0)(initialSubst.apply)
    val soup = new Soup(constrs, initialSubst)
    val progress = Progress()
    soup.exhaustively(progress)(solveOne(_, _, maxEffVars)).get
  }

  /**
    * Canonicalizes the saturated applications of every polymorphic effect in `soup`.
    *
    * Within one constraint system every application of a polymorphic effect must carry the same type
    * arguments: [[EffUnification3.unifyAll]] identifies an effect atom by its constructor symbol alone
    * and reconstructs the application from a single argument list, so `F[Int32]` and `F[String]` would
    * silently unify as one atom. An application is saturated when all the constructor's type parameters
    * are supplied and the result has kind `Eff`; for a declared effect `F: Type -> Eff`, `F[Int32]` is
    * saturated while `F` is not.
    *
    * This pass establishes the invariant syntactically. It picks a representative application per effect
    * symbol (the first one found, in the constraints and then in the substitution tree), rewrites every
    * other application in the constraints and in the tree to the representative, and emits the pointwise
    * equalities between the original and the representative arguments so that ordinary type unification
    * either solves them or reports a [[ca.uwaterloo.flix.language.errors.TypeError.MismatchedEffectArgument]].
    *
    * For example, given the declarations:
    * {{{
    * eff F[t] {
    *     def op(x: t): Unit
    * }
    * def f(): Unit \ F[Int32] + F[String] = ()
    * }}}
    * the effect of `f` becomes `F[Int32] + F[Int32]` and the equality `Int32 ~ String` is added, making
    * `f` ill-typed.
    *
    * The pass runs after the inner loop of every round and immediately before effect unification, which
    * is the consumer of the invariant. New applications enter the system in two ways, and both are covered
    * by that placement: type reduction in the inner loop (an associated effect `T.E[String]` reduces to
    * `F[String]` once its argument is known), and context reduction at the end of a round, which
    * instantiates an instance's equality constraints; the latter reach effect unification only in the
    * next round, after this pass has run again. The pass is idempotent, so running it every round costs
    * a single read-only traversal once the applications agree, and an application whose argument equality
    * failed has been rewritten and is not reported again.
    *
    * Returns `soup` itself if nothing was rewritten.
    */
  private def canonicalizeEffectApplications(soup: Soup, progress: Progress): Soup = {
    val (constrs, tree) = soup.get

    // The representative application of each polymorphic effect: the first one encountered.
    // N.B.: A substitution is a hash map, so for an effect that occurs only in the tree the choice
    // depends on iteration order. That only affects which application an error message lists first.
    var representatives = Map.empty[Symbol.EffSym, Type]

    // The emitted argument equalities, in emission order.
    var equalities: List[TypeConstraint] = Nil

    def visitType(tpe: Type): Type = tpe match {
      case app0@Type.Apply(tpe1, tpe2, loc) =>
        // Canonicalize the arguments first, so nested applications are covered and the
        // representative is stored in canonical form.
        val app = app0.renew(visitType(tpe1), visitType(tpe2), loc)
        app.baseType match {
          // A heap effect is identified by its region too, so `Read[r1]` and `Read[r2]` may both occur.
          case Type.Cst(TypeConstructor.Effect(sym, _), _) if Symbol.isHeapEff(sym) => app
          case Type.Cst(tc@TypeConstructor.Effect(sym, _), _) if app.kind == Kind.Eff =>
            representatives.get(sym) match {
              case None =>
                representatives = representatives + (sym -> app)
                app
              case Some(representative) =>
                if (app == representative) {
                  // Already canonical: return the same object. The pass reaches its fixed point by reference
                  // equality, so rebuilding it would count as progress every round and the solver would not terminate.
                  app
                } else {
                  // Not canonical: equate its arguments with the representative's and replace it by the representative.
                  for ((representativeArg, arg, i) <- ListOps.zipWithIndex(representative.typeArguments, app.typeArguments)) {
                    equalities = TypeConstraint.Equality(representativeArg, arg, Provenance.PolyEffEq(sym, i + 1, representative, app, loc)) :: equalities
                  }
                  // Keep the location of the occurrence.
                  Type.mkApply(Type.Cst(tc, loc), representative.typeArguments, loc)
                }
            }
          case _ => app
        }
      case Type.Alias(cst, args, inner, loc) =>
        val i = visitType(inner)
        if (i eq inner) tpe else Type.Alias(cst, args, i, loc)
      case Type.AssocType(cst, arg, kind, loc) =>
        val a = visitType(arg)
        if (a eq arg) tpe else Type.AssocType(cst, a, kind, loc)
      case Type.JvmToType(inner, loc) =>
        val i = visitType(inner)
        if (i eq inner) tpe else Type.JvmToType(i, loc)
      case Type.JvmToEff(inner, loc) =>
        val i = visitType(inner)
        if (i eq inner) tpe else Type.JvmToEff(i, loc)
      case Type.UnresolvedJvmType(_, _) => tpe
      case Type.Var(_, _) => tpe
      case Type.Cst(_, _) => tpe
    }

    def visitConstraint(constr: TypeConstraint): TypeConstraint = constr match {
      case TypeConstraint.Equality(tpe1, tpe2, prov) =>
        val t1 = visitType(tpe1)
        val t2 = visitType(tpe2)
        if ((t1 eq tpe1) && (t2 eq tpe2)) constr else TypeConstraint.Equality(t1, t2, prov)
      case TypeConstraint.SubEff(eff1, eff2, prov) =>
        val e1 = visitType(eff1)
        val e2 = visitType(eff2)
        if ((e1 eq eff1) && (e2 eq eff2)) constr else TypeConstraint.SubEff(e1, e2, prov)
      case TypeConstraint.Trait(sym, tpe, loc) =>
        val t = visitType(tpe)
        if (t eq tpe) constr else TypeConstraint.Trait(sym, t, loc)
      case TypeConstraint.Purification(sym, eff1, eff2, prov, nested) =>
        val e1 = visitType(eff1)
        val e2 = visitType(eff2)
        val ns = ListOps.mapWithReuse(nested)(visitConstraint)
        if ((e1 eq eff1) && (e2 eq eff2) && (ns eq nested)) constr else TypeConstraint.Purification(sym, e1, e2, prov, ns)
      case TypeConstraint.Conflicted(tpe1, tpe2, prov) =>
        val t1 = visitType(tpe1)
        val t2 = visitType(tpe2)
        if ((t1 eq tpe1) && (t2 eq tpe2)) constr else TypeConstraint.Conflicted(t1, t2, prov)
      case TypeConstraint.EffConflicted(_) => constr
    }

    // Constraints first, then the tree: bindings made before this pass may contain applications
    // that disagree with those in the constraints.
    val newConstrs = ListOps.mapWithReuse(constrs)(visitConstraint)
    val newTree = tree.mapTypes(visitType)
    if ((newTree eq tree) && (newConstrs eq constrs)) {
      soup
    } else {
      progress.markProgress()
      new Soup(equalities.reverse ::: newConstrs, newTree)
    }
  }

  /**
    * Solves the given constraint set as far as possible.
    *
    * The constraint set must contain only equality constraints.
    *
    * A region that nothing determines is not an error here, unlike in [[solveAll]]: the caller asks
    * whether types unify. When the solver has reached its fixed point, no rule can bind a region that
    * is still flexible. The regions of the deferred effect constraints are then held fixed, and the
    * constraints are solved by effect unification. For example, `ef ~ Read[x]` is solved by
    * `ef ↦ Read[x]`, where `x` stays free.
    */
  def solveAllTypes(constrs0: List[TypeConstraint])(implicit scope: RegionScope, renv: RigidityEnv, eqenv: EqualityEnv, flix: Flix): (List[TypeConstraint], Substitution) = {
    val trenv = TraitEnv(Map.empty)

    @tailrec
    def loop(constrs: List[TypeConstraint], tree0: SubstitutionTree, renv0: RigidityEnv): (List[TypeConstraint], Substitution) = {
      val (leftovers, tree) = solveToFixpoint(constrs, tree0, CompilerConstants.MaxEffUnificationVars)(scope, renv0, trenv, eqenv, flix)
      val undetermined = undeterminedRegionVars(leftovers)(scope, renv0)
      if (undetermined.isEmpty)
        (leftovers, tree.root)
      else
        loop(leftovers, tree, undetermined.foldLeft(renv0)(_.markRigid(_)))
    }

    loop(constrs0, SubstitutionTree.empty, renv)
  }

  /**
    * Iterates once over all reduction rules to apply them to the constraint set.
    */
  private def solveOne(soup: Soup, progress: Progress, maxEffVars: Int)(implicit scope: RegionScope, renv: RigidityEnv, trenv: TraitEnv, eqenv: EqualityEnv, flix: Flix): Soup = {
    val reduced = soup
      .exhaustively(progress) {
        (soup, progress) =>
          simplifyAndSubstitute(soup, progress)
            .flatMapSubst(recordUnification(_, progress))
            .flatMapSubst(schemaUnification(_, progress))
            .map(purifyEmptyRegion(_, progress))
      }
    // Effect unification requires all applications of a polymorphic effect to agree; see the pass.
    canonicalizeEffectApplications(reduced, progress)
      .blockApply(blockEffectUnification(_, progress, maxEffVars))
      .flatMapSubst(caseSetUnification(_, progress))
      .flatMapSubst(booleanUnification(_, progress))
      .flatMap(contextReduction(_, progress))
  }

  /**
    * Simplifies the constraints in the soup and resolves `var ~ type` constraints
    * into substitutions.
    *
    * Specifically:
    *
    *   1. Applies [[simplify]] to every constraint.
    *   1. Applies [[makeSubstitution]], which turns `var ~ type` constraints into
    *      substitutions and applies them to the remaining constraints.
    *   1. Applies [[simplify]] up to two more times, since the substitution may
    *      expose new simplification opportunities (e.g. a substituted type may now
    *      be an application that can be broken down).
    *
    * Performance: Simplification is deterministic, so if the soup is unchanged
    * (object identity), repeating it is a no-op and can be skipped.
    * N.B.: We cannot use `progress` to detect this, since alias unwrapping in
    * type reduction changes constraints without marking progress.
    */
  private def simplifyAndSubstitute(soup: Soup, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv, eqenv: EqualityEnv, flix: Flix): Soup = {
    val s1 = soup
      .flatMap(simplify(_, progress))
      .flatMapSubst(makeSubstitution(_, progress))
    if (s1 eq soup)
      s1
    else {
      // We have heuristically determined that applying simplify twice is the
      // optimal choice (if the first simplify made changes).
      val s2 = s1.flatMap(simplify(_, progress))
      if (s2 eq s1) s2 else s2.flatMap(simplify(_, progress))
    }
  }

  /**
    * Simplifies the given constraint by applying the local rules in a single traversal:
    *
    *   - (appU): breaks down equalities over syntactic types: `τ₁[τ₂] ~ τ₃[τ₄]` becomes `τ₁ ~ τ₃, τ₂ ~ τ₄`
    *   - (reflU): eliminates trivial equalities: `τ ~ τ` becomes `∅`
    *   - eliminates constraints containing unrecoverable errors (see [[isEliminable]])
    *   - (redU): reduces the types in the constraint
    *   - (trivU): eliminates subeffect constraints that hold syntactically without losing information about flexible variables (see [[isTrivialSubEff]]): `Pure ⊑ IO` becomes `∅`
    *   - (pureU): turns a subeffect constraint with an empty upper bound into the equality it is: `φ ⊑ Pure` becomes `Pure ~ φ`
    *
    * The rules are applied in the listed order to each constraint:
    * applications are broken down exhaustively, and then the remaining
    * rules are applied to each resulting constraint.
    *
    * This fuses what would otherwise be one traversal per rule into a single traversal,
    * preserving the order in which rules are applied to any given constraint.
    */
  private def simplify(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv, eqenv: EqualityEnv, flix: Flix): List[TypeConstraint] = constr match {
    case TypeConstraint.Equality(tpe1, tpe2, prov) => (tpe1, tpe2) match {
      // (appU)
      // We only decompose an application when the head type constructors can unify. Two types with
      // distinct, known constructors (e.g. `Map[k, v]` against `a -> b`) can never be unified, and
      // decomposing them structurally aligns unrelated components, producing a cascade of misleading
      // positional errors. Leaving the constraint intact lets a single, clear error be reported.
      case (Type.Apply(t11, t12, _), Type.Apply(t21, t22, _)) if isSyntactic(tpe1.kind) && isSyntactic(tpe2.kind) && constructorsMayUnify(tpe1, tpe2) =>
        progress.markProgress()
        simplify(TypeConstraint.Equality(t11, t21, prov), progress) ::: simplify(TypeConstraint.Equality(t12, t22, prov), progress)

      case _ =>
        // (reflU)
        if (tpe1 == tpe2) {
          progress.markProgress()
          Nil
        } else if (isEliminable(tpe1) || isEliminable(tpe2)) {
          Nil
        } else {
          // (redU)
          val (r1, cs1) = reduce(tpe1)(scope, renv, progress, eqenv, flix)
          val (r2, cs2) = reduce(tpe2)(scope, renv, progress, eqenv, flix)
          // Performance: Reuse this, if possible.
          if ((r1 eq tpe1) && (r2 eq tpe2) && cs1.isEmpty && cs2.isEmpty)
            constr :: Nil
          else
            TypeConstraint.Equality(r1, r2, prov) :: cs1 ::: cs2
        }
    }

    case TypeConstraint.SubEff(eff1, eff2, prov) =>
      if (isEliminable(eff1) || isEliminable(eff2)) {
        Nil
      } else {
        // (redU)
        val (r1, cs1) = reduce(eff1)(scope, renv, progress, eqenv, flix)
        val (r2, cs2) = reduce(eff2)(scope, renv, progress, eqenv, flix)
        if (isTrivialSubEff(r1, r2)) {
          // (trivU): the constraint holds syntactically and dropping it loses no information about flexible variables.
          progress.markProgress()
          cs1 ::: cs2
        } else if (r2 == Type.Pure) {
          // (pureU): `φ ⊑ Pure` holds exactly when `φ ~ Pure`.
          progress.markProgress()
          TypeConstraint.Equality(r2, r1, prov) :: cs1 ::: cs2
        } else if ((r1 eq eff1) && (r2 eq eff2) && cs1.isEmpty && cs2.isEmpty) {
          // Performance: Reuse this, if possible.
          constr :: Nil
        } else {
          TypeConstraint.SubEff(r1, r2, prov) :: cs1 ::: cs2
        }
      }

    case TypeConstraint.Trait(sym, tpe, loc) =>
      if (isEliminable(tpe)) {
        Nil
      } else {
        // (redU)
        val (r, cs) = reduce(tpe)(scope, renv, progress, eqenv, flix)
        // Performance: Reuse this, if possible.
        if ((r eq tpe) && cs.isEmpty)
          constr :: Nil
        else
          TypeConstraint.Trait(sym, r, loc) :: cs
      }

    case TypeConstraint.Purification(sym, eff1, eff2, prov, nested0) =>
      // (redU)
      val (r1, cs1) = reduce(eff1)(scope, renv, progress, eqenv, flix)
      val (r2, cs2) = reduce(eff2)(scope, renv, progress, eqenv, flix)
      val nested = ListOps.flatMapWithReuse(nested0)(simplify(_, progress)(scope.enter(sym), renv, eqenv, flix))
      // Performance: Reuse this, if possible.
      if ((r1 eq eff1) && (r2 eq eff2) && (nested eq nested0) && cs1.isEmpty && cs2.isEmpty)
        constr :: Nil
      else
        TypeConstraint.Purification(sym, r1, r2, prov, nested) :: cs1 ::: cs2

    case TypeConstraint.Conflicted(tpe1, tpe2, prov) =>
      if (isEliminable(tpe1) || isEliminable(tpe2)) {
        Nil
      } else {
        // (redU)
        val (r1, cs1) = reduce(tpe1)(scope, renv, progress, eqenv, flix)
        val (r2, cs2) = reduce(tpe2)(scope, renv, progress, eqenv, flix)
        // Performance: Reuse this, if possible.
        if ((r1 eq tpe1) && (r2 eq tpe2) && cs1.isEmpty && cs2.isEmpty)
          constr :: Nil
        else
          TypeConstraint.Conflicted(r1, r2, prov) :: cs1 ::: cs2
      }

    case TypeConstraint.EffConflicted(_) => constr :: Nil
  }

  /**
    * Returns `true` if `eff1 ⊑ eff2` holds syntactically, i.e. without consulting the effect solver,
    * and can be dropped without losing information about flexible variables: the two are the same
    * effect, `eff1` is `Pure` and `eff2` has no flexible variables, or `eff2` is `Univ` and `eff1`
    * has no flexible variables.
    *
    * The idea is that a region must not learn information about its flexible variables from outside
    * the region. If a constraint on a flexible variable were dropped, a nested region could be the
    * only place that variable occurs, and the region would then have to decide it on its own.
    *
    * The check is sound but not complete: a subeffect constraint that holds, but not syntactically,
    * is left to the effect solver. The check never concludes that a constraint fails.
    */
  private def isTrivialSubEff(eff1: Type, eff2: Type)(implicit scope: RegionScope, renv: RigidityEnv): Boolean =
    (eff1 == eff2) || (eff1 == Type.Pure && hasNoFlexibleVars(eff2)) || (eff2 == Type.Univ && hasNoFlexibleVars(eff1))

  /**
    * Returns `true` if `eff` has no flexible variables.
    */
  private def hasNoFlexibleVars(eff: Type)(implicit scope: RegionScope, renv: RigidityEnv): Boolean =
    eff.typeVars.forall(tvar => renv.isRigid(tvar.sym))

  /**
    * Purifies empty regions in the constraint set.
    *
    * {{{
    *   φ₁ ~ φ₂[r ↦ Pure] ∧ ∅
    * }}}
    *
    * becomes
    *
    * {{{
    *   φ₁ ~ φ₃{r ↦ Pure}
    * }}}
    *
    * where `{ }` represents actual substitution
    */
  private def purifyEmptyRegion(constr: TypeConstraint, progress: Progress): TypeConstraint = constr match {
    case TypeConstraint.Purification(sym, eff1, eff2, prov, Nil) =>
      progress.markProgress()
      val purified = Type.purifyRegion(eff2, sym)
      TypeConstraint.Equality(eff1, purified, prov)
    case c@TypeConstraint.Purification(sym, eff1, eff2, prov, nested0) =>
      val nested = ListOps.mapWithReuse(nested0)(purifyEmptyRegion(_, progress))
      // Performance: Reuse this, if possible.
      if (nested eq nested0)
        c
      else
        TypeConstraint.Purification(sym, eff1, eff2, prov, nested)
    case c => c
  }

  /**
    * Returns true if type constraints containing this type can be eliminated.
    * They can be eliminated if:
    * - the type is syntactic and IS an error type, or
    * - the type is non-syntactic and CONTAINS an error type
    *
    * We don't eliminate constraints with errors that are part of syntactic types.
    * This is to allow partial solutions. For example, if we have:
    * {{{
    *   a -> Error ~ String -> Bool
    * }}}
    * then we don't eliminate this constraint because we can later break it down to
    * {{{
    *       a ~ String
    *   Error ~ Bool
    * }}}
    * then `a ~ String` can be solved and `Error ~ Bool` can be eliminated.
    *
    * If the types are non-syntactic, then we eliminate the constraint.
    * For example, if we have:
    * {{{
    *   IO ∪ Error ~ IO ∩ a
    * }}}
    * then we eliminate the constraint because we cannot simply break it down.
    *
    * Note: Eliminating an error constraint does not count as progress.
    */
  private def isEliminable(tpe: Type): Boolean = {
    if (isSyntactic(tpe.kind)) {
      // Syntactic kinds can only be eliminated after breaking them up.
      tpe match {
        case Type.Cst(TypeConstructor.Error(_, _), _) => true
        case _ => false
      }
    } else {
      // Non-syntactic kinds don't get broken up, so the must be eliminated eagerly.
      Type.hasError(tpe)
    }
  }

  /**
    * Performs context reduction on the given type constraint.
    *
    * Removes a constraint T[τ] if the trait environment contains it.
    *
    * Replaces a constraint with its premises if there is an implication for the constraint in the environment.
    *
    * {{{
    *   Ord[List[τ]]
    * }}}
    *
    * becomes
    *
    * {{{
    *   Ord[τ]
    * }}}
    *
    * given
    *
    * {{{
    *   instance Ord[List[a]] with Ord[a]
    * }}}
    */
  private def contextReduction(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv0: RigidityEnv, trenv: TraitEnv, eqenv: EqualityEnv, flix: Flix): List[TypeConstraint] = constr match {
    // Case 1: Non-trait constraint. Do nothing.
    case c: TypeConstraint.Equality => List(c)
    case c: TypeConstraint.SubEff => List(c)
    case c: TypeConstraint.Conflicted => List(c)
    case c: TypeConstraint.EffConflicted => List(c)

    case c@TypeConstraint.Purification(sym, eff1, eff2, prov, nested0) =>
      val nested = ListOps.flatMapWithReuse(nested0)(contextReduction(_, progress)(scope.enter(sym), renv0, trenv, eqenv, flix))
      // Performance: Reuse this, if possible.
      if (nested eq nested0)
        c :: Nil
      else
        List(TypeConstraint.Purification(sym, eff1, eff2, prov, nested))

    // Case 2: Trait constraint. Perform context reduction.
    case c@TypeConstraint.Trait(sym, tpe, loc) =>

      // Get all the instances from the context
      val insts = trenv.getInstance(sym, tpe)

      // Find the instance that matches
      val matches = insts.flatMap {
        case Instance(instTparams, instTpe0, instTconstrs0, instEconstrs0) =>
          // We fully rigidify `tpe`, because we need the substitution to go from instance type to constraint type.
          // For example, if our constraint is ToString[Map[Int32, a]] and our instance is ToString[Map[k, v]],
          // then we want the substitution to include "v -> a" but NOT "a -> v".
          val renv = tpe.typeVars.map(_.sym).foldLeft(renv0)(_.markRigid(_))

          // Refresh the flexible variables in the instance
          // (variables may be rigid if the instance comes from a constraint on the definition)
          val instVarMap = instTparams.map {
            case fromSym => fromSym -> Type.freshVar(fromSym.kind, fromSym.loc)
          }.toMap
          val instSubst = Substitution(instVarMap)
          val instTpe = instSubst(instTpe0)
          val instTconstrs = instTconstrs0.map(instSubst.apply)
          val instEconstrs = instEconstrs0.map(instSubst.apply)

          // Instantiate all the instance constraints according to the substitution.
          fullyUnify(tpe, instTpe, scope, renv).map {
            case subst => (instTconstrs.map(subst.apply), instEconstrs.map(subst.apply))
          }
      }

      matches match {
        // Case 1: No match. Throw the constraint back in the pool.
        case None => List(c)

        // Case 2: One match. Use the instance constraints.
        case Some((newTconstrs, newEconstrs)) =>
          progress.markProgress()
          val tTypeConstrs = newTconstrs.map(traitConstraintToTypeConstraint(_, loc))
          val eTypeConstrs = newEconstrs.map(equalityConstraintToTypeConstraint(_, loc))
          tTypeConstrs ++ eTypeConstrs
      }
  }

  /**
    * Performs case set unification on the given constraint.
    */
  private def caseSetUnification(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = constr match {
    case c@TypeConstraint.Equality(tpe1, tpe2, _) => (tpe1.kind, tpe2.kind) match {
      case (Kind.CaseSet(sym1), Kind.CaseSet(sym2)) if sym1 == sym2 =>
        CaseSetZhegalkinUnification.unify(tpe1, tpe2, renv, sym1.universe, sym1) match {
          case Some(subst) => (Nil, SubstitutionTree.shallow(subst))
          case None => (List(c), SubstitutionTree.empty)
        }
      case _ => (List(c), SubstitutionTree.empty)
    }

    case c: TypeConstraint.Purification =>
      foldSubstitutionNested(c)(caseSetUnification(_, progress)(scope.enter(c.sym), renv, flix))

    case c => (List(c), SubstitutionTree.empty)
  }

  /**
    * Performs Boolean unification on the given constraint.
    */
  private def booleanUnification(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = constr match {
    case c@TypeConstraint.Equality(tpe1, tpe2, _) if tpe1.kind == Kind.Bool && tpe2.kind == Kind.Bool =>
      // BoolUnification is all-or-nothing:
      // Either we get a substitution and have nothing left over
      // Or we have leftovers but the substitution is empty.
      BoolUnification.unify(tpe1, tpe2, renv) match {
        case Some(subst) => (Nil, SubstitutionTree.shallow(subst))
        case None => (List(c), SubstitutionTree.empty)
      }

    case c: TypeConstraint.Purification =>
      foldSubstitutionNested(c)(booleanUnification(_, progress)(scope.enter(c.sym), renv, flix))

    case c => (List(c), SubstitutionTree.empty)
  }

  /**
    * Performs effect unification on all the given constraints.
    *
    * An effect equation with more than `maxEffVars` variables is considered too complex to solve.
    */
  private def blockEffectUnification(constrs0: List[TypeConstraint], progress: Progress, maxEffVars: Int)(implicit scope: RegionScope, renv: RigidityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = {

    // Separate out the effect unification stuff: the effect equalities, the subeffect
    // constraints, and everything else.
    val eqConstrs = mutable.ArrayBuffer.empty[TypeConstraint.Equality]
    val subConstrs = mutable.ArrayBuffer.empty[TypeConstraint.SubEff]
    val rest0 = mutable.ArrayBuffer.empty[TypeConstraint]
    for (constr <- constrs0) {
      constr match {
        case eq@TypeConstraint.Equality(tpe1, _, _) if tpe1.kind == Kind.Eff => eqConstrs += eq
        case sub: TypeConstraint.SubEff => subConstrs += sub
        case other => rest0 += other
      }
    }
    val hasEffConstrs = eqConstrs.nonEmpty || subConstrs.nonEmpty

    // Effect unification never binds a region: a block with a flexible region in a heap effect is deferred.
    val isDeferred = eqConstrs.exists(isUndetermined) || subConstrs.exists(isUndetermined)

    // First solve all the top-level constraints together
    val (leftovers1, subst1) = if (isDeferred) {
      // A deferred block is left as it is: see `solveAll` and `solveAllTypes` for what becomes of it.
      (eqConstrs.toList ::: subConstrs.toList, Substitution.empty)
    } else EffUnification3.unifyAll(eqConstrs.toList, subConstrs.toList, scope, renv, maxEffVars) match {
      case Result.Ok(subst) =>
        // If we solved everything, then we can use the new substitution.
        // We only mark progress if there was something to solve.
        if (hasEffConstrs) {
          progress.markProgress()
        }
        (Nil, subst)
      case Result.Err(unsolved) =>
        // A timeout means the constraints were too complex to solve, not that they conflict.
        // We report it as such: effect provenance would explain the conflicts of all of `constrs0`,
        // including the part that timed out, and so report conflicts that may not exist.
        if (unsolved.exists(isTimeout)) {
          (unsolved, Substitution.empty)
        } else {
          // We try to compute user-friendly error message
          // If unsuccessful we return original unsolved constraints
          val errors = EffectProvenance.getErrors(constrs0)
          val c = errors match {
            case Some(effErrors) => effErrors
            case None => unsolved
          }
          (c, Substitution.empty)
        }
    }

    val tree0 = SubstitutionTree.shallow(subst1)

    // Performance: If there were no effect constraints, reuse the original list.
    val rest0a = if (hasEffConstrs) rest0.toList else constrs0

    // Apply the substitution to the remaining constraints
    val rest1 = ListOps.mapWithReuse(rest0a)(tree0.apply)

    // Now we separate the purification constraints and recurse on those individually
    var branches = Map.empty[Symbol.RegionSym, SubstitutionTree]
    val rest = ListOps.mapWithReuse(rest1) {
      // If it's a purification constraint, solve the nested constraints
      // and put the substitution in the tree
      case c@TypeConstraint.Purification(sym, eff1, eff2_0, prov, nested0) =>
        // Note: `tree0` has already been applied to `nested0` by the mapping over `rest0a` above.
        val (nested, subst2) = blockEffectUnification(nested0, progress, maxEffVars)(scope.enter(sym), renv, flix)
        branches = branches + (sym -> subst2)

        // apply the inner substitution to the to-be-purified effect
        val eff2 = subst2.root(eff2_0)
        // Performance: Reuse this, if possible.
        if ((nested eq nested0) && (eff2 eq eff2_0))
          c
        else
          TypeConstraint.Purification(sym, eff1, eff2, prov, nested)

      // Otherwise no change
      case c => c
    }

    val tree = SubstitutionTree.mk(tree0.root, branches)
    val constrs = leftovers1 ++ rest

    (constrs, tree)
  }

  /**
    * Returns `true` if `constr` is an effect constraint with a heap effect whose region is a flexible variable.
    */
  private def isUndetermined(constr: TypeConstraint)(implicit scope: RegionScope, renv: RigidityEnv): Boolean = constr match {
    case TypeConstraint.Equality(tpe1, tpe2, _) =>
      Type.flexibleHeapEffects(tpe1).nonEmpty || Type.flexibleHeapEffects(tpe2).nonEmpty
    case TypeConstraint.SubEff(eff1, eff2, _) =>
      Type.flexibleHeapEffects(eff1).nonEmpty || Type.flexibleHeapEffects(eff2).nonEmpty
    case _ => false
  }

  /**
    * A heap effect `eff` whose region is the flexible variable `sym`, in a constraint at `loc`.
    */
  private case class UndeterminedEffect(sym: Symbol.KindedTypeVarSym, eff: Type, loc: SourceLocation)

  /**
    * Returns the heap effects in `constr` whose region is a flexible variable.
    *
    * Returns the empty list if `constr` is not an effect constraint.
    */
  private def undeterminedHeapEffects(constr: TypeConstraint)(implicit scope: RegionScope, renv: RigidityEnv): List[UndeterminedEffect] = constr match {
    case TypeConstraint.Equality(tpe1, tpe2, prov) if tpe1.kind == Kind.Eff =>
      (Type.flexibleHeapEffects(tpe1) ::: Type.flexibleHeapEffects(tpe2)).map { case (sym, eff) => UndeterminedEffect(sym, eff, prov.loc) }
    case TypeConstraint.SubEff(eff1, eff2, prov) =>
      (Type.flexibleHeapEffects(eff1) ::: Type.flexibleHeapEffects(eff2)).map { case (sym, eff) => UndeterminedEffect(sym, eff, prov.loc) }
    case _ => Nil
  }

  /**
    * Returns the region variables of the heap effects in `constrs` whose region is a flexible variable.
    */
  private def undeterminedRegionVars(constrs: List[TypeConstraint])(implicit scope: RegionScope, renv: RigidityEnv): List[Symbol.KindedTypeVarSym] =
    constrs.flatMap(undeterminedHeapEffects(_)).map(_.sym)

  /**
    * Returns one error per region variable in `undetermined`, in source order.
    *
    * A region variable that occurs in several constraints is reported at the smallest of them.
    */
  private def unpinnedRegionErrors(undetermined: List[UndeterminedEffect]): List[TypeConstraint] = {
    /** Returns the number of lines and the number of columns that `loc` spans. */
    def size(loc: SourceLocation): (Int, Int) = (loc.endLine - loc.startLine, loc.endCol - loc.startCol)

    undetermined
      .sortBy(u => size(u.loc)) // The smallest constraint first.
      .distinctBy(_.sym) // Keeps the first, i.e. the smallest, for each region variable.
      .sortBy(_.loc)
      .map(u => TypeConstraint.EffConflicted(TypeError.UnpinnedRegion(u.eff, u.loc)))
  }

  /**
    * Reports the regions that nothing determines.
    *
    * When the solver has reached its fixed point, an effect block that is still deferred has a heap
    * effect whose region variable is flexible and occurs in no remaining type equation that could
    * determine it. The effect constraints of such a block were never solved, so they are replaced
    * by one error per undetermined heap effect.
    *
    * The check runs per scope: inside a nested `region` scope the variables of the enclosing scopes
    * are rigid, so only the variables introduced in the scope itself can be undetermined there.
    */
  private def reportUndeterminedRegions(constrs0: List[TypeConstraint])(implicit scope: RegionScope, renv: RigidityEnv): List[TypeConstraint] = {
    def isEffConstr(constr: TypeConstraint): Boolean = constr match {
      case TypeConstraint.Equality(tpe1, _, _) => tpe1.kind == Kind.Eff
      case TypeConstraint.SubEff(_, _, _) => true
      case _ => false
    }

    // Nested scopes first.
    val constrs = ListOps.mapWithReuse(constrs0) {
      case c@TypeConstraint.Purification(sym, eff1, eff2, prov, nested0) =>
        val nested = reportUndeterminedRegions(nested0)(scope.enter(sym), renv)
        if (nested eq nested0) c else TypeConstraint.Purification(sym, eff1, eff2, prov, nested)
      case c => c
    }

    val (effConstrs, otherConstrs) = constrs.partition(isEffConstr)
    val undetermined = effConstrs.flatMap(undeterminedHeapEffects(_))
    if (undetermined.isEmpty) {
      constrs
    } else {
      // The effect constraints were never solved: the errors take their place.
      unpinnedRegionErrors(undetermined) ::: otherConstrs
    }
  }

  /**
    * Returns `true` if `constr` is a constraint that effect unification gave up on.
    */
  private def isTimeout(constr: TypeConstraint): Boolean = constr match {
    case TypeConstraint.Conflicted(_, _, Provenance.Timeout(_, _)) => true
    case _ => false
  }

  /**
    * Performs record row unification on the given type constraint.
    */
  private def recordUnification(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv, eqEnv: EqualityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = constr match {
    case TypeConstraint.Equality(tpe1, tpe2, prov) if tpe1.kind == Kind.RecordRow && tpe2.kind == Kind.RecordRow =>
      RecordConstraintSolver.solve(tpe1, tpe2, scope, renv, prov)(progress, flix) match {
        case (constrs, subst) => (constrs, SubstitutionTree.shallow(subst))
      }

    case c: TypeConstraint.Purification =>
      foldSubstitutionNested(c)(recordUnification(_, progress)(scope.enter(c.sym), renv, eqEnv, flix))

    case c => (List(c), SubstitutionTree.empty)
  }

  /**
    * Performs schema row unification on the given type constraint.
    */
  private def schemaUnification(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv, eqEnv: EqualityEnv, flix: Flix): (List[TypeConstraint], SubstitutionTree) = constr match {
    case TypeConstraint.Equality(tpe1, tpe2, prov) if tpe1.kind == Kind.SchemaRow && tpe2.kind == Kind.SchemaRow =>
      SchemaConstraintSolver.solve(tpe1, tpe2, scope, renv, prov)(progress, flix) match {
        case (constrs, subst) => (constrs, SubstitutionTree.shallow(subst))
      }

    case c: TypeConstraint.Purification =>
      foldSubstitutionNested(c)(schemaUnification(_, progress)(scope.enter(c.sym), renv, eqEnv, flix))

    case c => (List(c), SubstitutionTree.empty)
  }

  /**
    * Builds a substitution from constraints where one side is a free variable.
    *
    * {{{
    *   τ ~ α
    * }}}
    *
    * becomes
    *
    * {{{
    *   α ↦ τ
    * }}}
    */
  // (varU)
  private def makeSubstitution(constr: TypeConstraint, progress: Progress)(implicit scope: RegionScope, renv: RigidityEnv): (List[TypeConstraint], SubstitutionTree) = constr match {
    case TypeConstraint.Equality(Type.Var(sym, _), tpe2, _) if canSubstitute(sym, tpe2) =>
      progress.markProgress()
      (Nil, SubstitutionTree.singleton(sym, tpe2))

    case TypeConstraint.Equality(tpe1, Type.Var(sym, _), _) if canSubstitute(sym, tpe1) =>
      progress.markProgress()
      (Nil, SubstitutionTree.singleton(sym, tpe1))

    case c: TypeConstraint.Purification =>
      foldSubstitutionNested(c)(makeSubstitution(_, progress)(scope.enter(c.sym), renv))

    case c => (List(c), SubstitutionTree.empty)
  }

  /**
    * Returns true if it is valid to create a substitution from the given type variable to the given type.
    */
  private def canSubstitute(sym: Symbol.KindedTypeVarSym, tpe: Type)(implicit scope: RegionScope, renv: RigidityEnv): Boolean = {
    renv.isFlexible(sym) &&
      sym.kind == tpe.kind &&
      hasIdempotentSubstitution(sym.kind) &&
      !tpe.typeVars.exists { tvar => tvar.sym == sym } &&
      !Type.hasJvmType(tpe)
  }

  /**
    * Returns true if substitutions over the given kind are idempotent.
    *
    * This means that the substitution can be applied multiple times to a type without changing the result.
    */
  private def hasIdempotentSubstitution(k: Kind) = k match {
    case Kind.Eff => false
    case Kind.Bool => false
    case Kind.CaseSet(_) => false
    case _ => true
  }

  /**
    * Applies the constraint/substitution processing function `f` to the nested
    * constraints of the purification constraint `c`, putting the resulting
    * substitution in a branch under the region of `c`.
    *
    * Performance: Returns `c` itself and the empty tree if nothing changed.
    */
  private def foldSubstitutionNested(c: TypeConstraint.Purification)(f: TypeConstraint => (List[TypeConstraint], SubstitutionTree)): (List[TypeConstraint], SubstitutionTree) = {
    val (nested, branch) = foldSubstitution(c.nested)(f)
    // Performance: Reuse this, if possible.
    if ((nested eq c.nested) && branch.isEmpty) {
      (c :: Nil, SubstitutionTree.empty)
    } else {
      val tree = SubstitutionTree.oneBranch(c.sym, branch)
      val cs = List(TypeConstraint.Purification(c.sym, c.eff1, c.eff2, c.prov, nested))
      (cs, tree)
    }
  }

  /**
    * Folds over the constraints with the given constraint/substitution processing function.
    *
    * Ensures that the resulting substitution has been applied to all constraints.
    */
  private def foldSubstitution(constrs: List[TypeConstraint])(f: TypeConstraint => (List[TypeConstraint], SubstitutionTree)): (List[TypeConstraint], SubstitutionTree) = {
    var subst = SubstitutionTree.empty
    val newConstrs = ListOps.flatMapWithReuse(constrs) { constr =>
      val (cs, s) = f(subst(constr))
      subst = s @@ subst
      cs
    }
    // Performance: If the substitution is empty, we avoid visiting and rebuilding all the constraints.
    if (subst.isEmpty)
      (newConstrs, subst)
    else
      (ListOps.mapWithReuse(newConstrs)(subst.apply), subst)
  }

  /**
    * Converts a syntactic type constraint into a semantic type constraint.
    *
    * Replaces the location with the given location.
    */
  private def traitConstraintToTypeConstraint(constr: TraitConstraint, loc: SourceLocation): TypeConstraint = constr match {
    case TraitConstraint(head, arg, _) => TypeConstraint.Trait(head.sym, arg, loc)
  }

  /**
    * Converts a syntactic equality constraint into a semantic type constraint.
    *
    * Replaces the location with the given location.
    */
  private def equalityConstraintToTypeConstraint(constr: EqualityConstraint, loc: SourceLocation): TypeConstraint = constr match {
    case EqualityConstraint(cst, tpe1, tpe2, _) =>
      val assoc = Type.AssocType(cst, tpe1, tpe2.kind, tpe1.loc)
      TypeConstraint.Equality(assoc, tpe2, Provenance.Match(tpe1, tpe2, loc))
  }

  /**
    * Returns `true` if the head type constructors of `tpe1` and `tpe2` may unify.
    *
    * Two types with distinct, known type constructors (e.g. `Map[k, v]` and `a -> b`) can never be
    * unified, so decomposing such an application structurally only aligns unrelated components.
    * Returns `true` if the constructors are equal, or if either head is a variable or otherwise
    * unknown (e.g. an associated type), since those could still unify.
    */
  private def constructorsMayUnify(tpe1: Type, tpe2: Type): Boolean =
    (tpe1.typeConstructor, tpe2.typeConstructor) match {
      case (Some(tc1), Some(tc2)) => tc1 == tc2
      case _ => true
    }

  /**
    * Returns true if the kind should be unified syntactically.
    */
  @tailrec
  def isSyntactic(k: Kind): Boolean = k match {
    case Kind.Star => true
    case Kind.Predicate => true
    case Kind.Region => true

    case Kind.Arrow(_, k2) => isSyntactic(k2)

    case Kind.Wild => false
    case Kind.WildCaseSet => false
    case Kind.Eff => false
    case Kind.Bool => false
    case Kind.RecordRow => false
    case Kind.SchemaRow => false
    case Kind.Jvm => false
    case Kind.CaseSet(_) => false
    case Kind.Error => false
  }
}
