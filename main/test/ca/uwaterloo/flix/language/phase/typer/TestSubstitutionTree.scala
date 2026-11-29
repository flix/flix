/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.typer

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.shared.{RegionScope, VarText}
import ca.uwaterloo.flix.language.ast.{Kind, Name, SourceLocation, Symbol, Type}
import ca.uwaterloo.flix.language.phase.unification.Substitution
import org.scalatest.funsuite.AnyFunSuite

class TestSubstitutionTree extends AnyFunSuite {

  private implicit val flix: Flix = new Flix()
  private implicit val scope: RegionScope = RegionScope.Top

  private val loc: SourceLocation = SourceLocation.Unknown

  /** The provenance of every constraint in these tests. A substitution leaves it as it is. */
  private val prov: TypeConstraint.Provenance = TypeConstraint.Provenance.Match(Type.Pure, Type.Pure, loc)

  /** Returns a fresh region symbol. */
  private def freshRegion(): Symbol.RegionSym = Symbol.freshRegionSym(Name.Ident("rc", loc))

  /** Returns a fresh effect variable symbol. */
  private def freshEffVar(): Symbol.KindedTypeVarSym = Symbol.freshKindedTypeVarSym(VarText.Absent, Kind.Eff, loc)

  /** Returns the constraint that `eff1` is `eff2` purified of the region `sym`. */
  private def mkPurification(sym: Symbol.RegionSym, eff1: Type, eff2: Type, nested: List[TypeConstraint]): TypeConstraint =
    TypeConstraint.Purification(sym, eff1, eff2, prov, nested)

  test("SubstitutionTree.apply.Purification.01") {
    // The root is empty and the branch binds the purified effect.
    val rc = freshRegion()
    val x = freshEffVar()
    val ef = Type.Var(freshEffVar(), loc)
    val tree = SubstitutionTree.oneBranch(rc, SubstitutionTree.singleton(x, Type.IO))
    val result = tree(mkPurification(rc, ef, Type.Var(x, loc), Nil))
    assertResult(mkPurification(rc, ef, Type.IO, Nil))(result)
  }

  test("SubstitutionTree.apply.Purification.02") {
    // The root is empty and the branch binds a variable of a nested constraint.
    val rc = freshRegion()
    val x = freshEffVar()
    val ef = Type.Var(freshEffVar(), loc)
    val tree = SubstitutionTree.oneBranch(rc, SubstitutionTree.singleton(x, Type.IO))
    val result = tree(mkPurification(rc, ef, Type.Pure, List(TypeConstraint.Equality(Type.Var(x, loc), Type.Pure, prov))))
    assertResult(mkPurification(rc, ef, Type.Pure, List(TypeConstraint.Equality(Type.IO, Type.Pure, prov))))(result)
  }

  test("SubstitutionTree.apply.Purification.03") {
    // The root is empty and the branch belongs to another region: nothing changes.
    val rc1 = freshRegion()
    val rc2 = freshRegion()
    val x = freshEffVar()
    val ef = Type.Var(freshEffVar(), loc)
    val tree = SubstitutionTree.oneBranch(rc2, SubstitutionTree.singleton(x, Type.IO))
    val constr = mkPurification(rc1, ef, Type.Var(x, loc), Nil)
    assert(tree(constr) eq constr)
  }

  test("SubstitutionTree.apply.Purification.04") {
    // The root binds the outer effect and the branch binds the purified effect.
    val rc = freshRegion()
    val x = freshEffVar()
    val y = freshEffVar()
    val root = Substitution.singleton(y, Type.Pure)
    val tree = SubstitutionTree.mk(root, Map(rc -> SubstitutionTree.singleton(x, Type.IO)))
    val result = tree(mkPurification(rc, Type.Var(y, loc), Type.Var(x, loc), Nil))
    assertResult(mkPurification(rc, Type.Pure, Type.IO, Nil))(result)
  }

  test("SubstitutionTree.apply.Equality.01") {
    // The root is empty: a constraint that is not a purification is returned as it is.
    val rc = freshRegion()
    val x = freshEffVar()
    val constr = TypeConstraint.Equality(Type.Var(x, loc), Type.Pure, prov)
    val tree = SubstitutionTree.oneBranch(rc, SubstitutionTree.singleton(x, Type.IO))
    assert(tree(constr) eq constr)
  }

}
