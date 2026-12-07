/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.unification

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.shared.SymUse.TypeAliasSymUse
import ca.uwaterloo.flix.language.ast.shared.{RegionScope, VarText}
import ca.uwaterloo.flix.language.ast.{Kind, Name, RigidityEnv, SourceLocation, Symbol, Type, TypeConstructor}
import org.scalatest.funsuite.AnyFunSuite

class TestRegionAtom extends AnyFunSuite {

  private implicit val flix: Flix = new Flix()
  private implicit val scope: RegionScope = RegionScope.Top

  private val loc: SourceLocation = SourceLocation.Unknown

  private def mkIdent(name: String): Name.Ident = Name.Ident(name, loc)

  /** Returns a fresh region variable. */
  private def mkRegionVarSym(name: String): Symbol.KindedTypeVarSym =
    Symbol.freshKindedTypeVarSym(VarText.SourceText(name), Kind.Region, loc)

  /** Returns the constant of a fresh `region` scope. */
  private def mkRegionSym(name: String): Symbol.RegionSym =
    Symbol.freshRegionSym(mkIdent(name))

  /** Returns `tpe` behind a type alias. */
  private def mkAlias(tpe: Type): Type =
    Type.Alias(TypeAliasSymUse(Symbol.mkTypeAliasSym(Name.RootNS, mkIdent("A")), loc), Nil, tpe, loc)

  /** Returns the atom of `tpe` where the variables of `renv` are rigid. */
  private def fromType(tpe: Type, renv: RigidityEnv): Option[RegionAtom] =
    RegionAtom.fromType(tpe)(scope, renv)

  test("RegionAtom.fromType.Var.01") {
    // A rigid region variable is an atom.
    val sym = mkRegionVarSym("r")
    val renv = RigidityEnv.empty.markRigid(sym)
    assertResult(Some(RegionAtom.Var(sym)))(fromType(Type.Var(sym, loc), renv))
  }

  test("RegionAtom.fromType.Var.02") {
    // A flexible region variable is not an atom.
    val sym = mkRegionVarSym("r")
    assertResult(None)(fromType(Type.Var(sym, loc), RigidityEnv.empty))
  }

  test("RegionAtom.fromType.Var.03") {
    // Rigidity is per variable.
    val sym1 = mkRegionVarSym("r1")
    val sym2 = mkRegionVarSym("r2")
    val renv = RigidityEnv.empty.markRigid(sym1)
    assertResult(Some(RegionAtom.Var(sym1)))(fromType(Type.Var(sym1, loc), renv))
    assertResult(None)(fromType(Type.Var(sym2, loc), renv))
  }

  test("RegionAtom.fromType.Cst.01") {
    // The constant of a `region` scope is an atom.
    val sym = mkRegionSym("rc")
    assertResult(Some(RegionAtom.Cst(sym)))(fromType(Type.Cst(TypeConstructor.Region(sym), loc), RigidityEnv.empty))
  }

  test("RegionAtom.fromType.Global.01") {
    // The global region is an atom.
    assertResult(Some(RegionAtom.Global))(fromType(Type.Cst(TypeConstructor.Global, loc), RigidityEnv.empty))
  }

  test("RegionAtom.fromType.Alias.01") {
    // A type alias is expanded.
    assertResult(Some(RegionAtom.Global))(fromType(mkAlias(Type.Cst(TypeConstructor.Global, loc)), RigidityEnv.empty))
  }

  test("RegionAtom.fromType.Alias.02") {
    // Nested type aliases are expanded.
    val sym = mkRegionVarSym("r")
    val renv = RigidityEnv.empty.markRigid(sym)
    assertResult(Some(RegionAtom.Var(sym)))(fromType(mkAlias(mkAlias(Type.Var(sym, loc))), renv))
  }

  test("RegionAtom.fromType.Alias.03") {
    // A flexible region variable behind a type alias is not an atom.
    val sym = mkRegionVarSym("r")
    assertResult(None)(fromType(mkAlias(Type.Var(sym, loc)), RigidityEnv.empty))
  }

  test("RegionAtom.fromType.NotRegion.01") {
    // An effect is not a region.
    assertResult(None)(fromType(Type.IO, RigidityEnv.empty))
  }

  test("RegionAtom.fromType.NotRegion.02") {
    // A type is not a region.
    assertResult(None)(fromType(Type.Int32, RigidityEnv.empty))
  }

  test("RegionAtom.toType.Var.01") {
    val sym = mkRegionVarSym("r")
    val renv = RigidityEnv.empty.markRigid(sym)
    val atom = RegionAtom.Var(sym)
    assertResult(Type.Var(sym, loc))(RegionAtom.toType(atom, loc))
    assertResult(Some(atom))(fromType(RegionAtom.toType(atom, loc), renv))
  }

  test("RegionAtom.toType.Cst.01") {
    val sym = mkRegionSym("rc")
    val atom = RegionAtom.Cst(sym)
    assertResult(Type.Cst(TypeConstructor.Region(sym), loc))(RegionAtom.toType(atom, loc))
    assertResult(Some(atom))(fromType(RegionAtom.toType(atom, loc), RigidityEnv.empty))
  }

  test("RegionAtom.toType.Global.01") {
    val atom = RegionAtom.Global
    assertResult(Type.Cst(TypeConstructor.Global, loc))(RegionAtom.toType(atom, loc))
    assertResult(Some(atom))(fromType(RegionAtom.toType(atom, loc), RigidityEnv.empty))
  }

  test("RegionAtom.compare.01") {
    // A variable is before a constant, which is before the global region.
    val v: RegionAtom = RegionAtom.Var(mkRegionVarSym("r"))
    val c: RegionAtom = RegionAtom.Cst(mkRegionSym("rc"))
    val g: RegionAtom = RegionAtom.Global
    assert(v < c)
    assert(c < g)
    assert(v < g)
    assert(g > c)
    assert(c > v)
  }

  test("RegionAtom.compare.02") {
    // An atom is equal to itself.
    val v: RegionAtom = RegionAtom.Var(mkRegionVarSym("r"))
    val c: RegionAtom = RegionAtom.Cst(mkRegionSym("rc"))
    val g: RegionAtom = RegionAtom.Global
    assertResult(0)(v.compare(v))
    assertResult(0)(c.compare(c))
    assertResult(0)(g.compare(g))
  }

  test("RegionAtom.compare.03") {
    // Two variables are different atoms, and the order is antisymmetric.
    val v1: RegionAtom = RegionAtom.Var(mkRegionVarSym("r1"))
    val v2: RegionAtom = RegionAtom.Var(mkRegionVarSym("r2"))
    assert(v1.compare(v2) != 0)
    assertResult(-math.signum(v1.compare(v2)))(math.signum(v2.compare(v1)))
  }

  test("RegionAtom.compare.04") {
    // Two constants are different atoms, and the order is antisymmetric.
    val c1: RegionAtom = RegionAtom.Cst(mkRegionSym("rc1"))
    val c2: RegionAtom = RegionAtom.Cst(mkRegionSym("rc2"))
    assert(c1.compare(c2) != 0)
    assertResult(-math.signum(c1.compare(c2)))(math.signum(c2.compare(c1)))
  }

  test("RegionAtom.compare.05") {
    // Sorting groups the atoms by their form.
    val v: RegionAtom = RegionAtom.Var(mkRegionVarSym("r"))
    val c: RegionAtom = RegionAtom.Cst(mkRegionSym("rc"))
    val g: RegionAtom = RegionAtom.Global
    assertResult(List(v, c, g))(List(g, c, v).sorted)
    assertResult(List(v, c, g))(List(c, g, v).sorted)
  }

}
