/*
 * Copyright 2024 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.dbg.printer

import ca.uwaterloo.flix.language.ast.TypeConstructor
import ca.uwaterloo.flix.language.dbg.DocAst

object TypeConstructorPrinter {

  /**
    * Returns the [[DocAst.Type]] representation of `tc`.
    *
    * Note that using this function naively will result in types like
    * `Tuple(2)[Char, Char]` instead of `(Char, Char)`.
    */
  def print(tc: TypeConstructor): DocAst.Type = tc match {
    case TypeConstructor.Void => DocAst.Type.Void
    case TypeConstructor.AnyType => DocAst.Type.AnyType
    case TypeConstructor.Unit => DocAst.Type.Unit
    case TypeConstructor.Null => DocAst.Type.Null
    case TypeConstructor.Bool => DocAst.Type.Bool
    case TypeConstructor.Char => DocAst.Type.Char
    case TypeConstructor.Float32 => DocAst.Type.Float32
    case TypeConstructor.Float64 => DocAst.Type.Float64
    case TypeConstructor.BigDecimal => DocAst.Type.BigDecimal
    case TypeConstructor.Int8 => DocAst.Type.Int8
    case TypeConstructor.Int16 => DocAst.Type.Int16
    case TypeConstructor.Int32 => DocAst.Type.Int32
    case TypeConstructor.Int64 => DocAst.Type.Int64
    case TypeConstructor.BigInt => DocAst.Type.BigInt
    case TypeConstructor.Str => DocAst.Type.Str
    case TypeConstructor.Regex => DocAst.Type.Regex
    case TypeConstructor.Arrow(arity) => DocAst.Type.AsIs(s"Arrow($arity)")
    case TypeConstructor.ArrowWithoutEffect(arity) => DocAst.Type.AsIs(s"ArrowWithoutEffect($arity)")
    case TypeConstructor.RecordRowEmpty => DocAst.Type.RecordRowEmpty
    case TypeConstructor.RecordRowExtend(label) => DocAst.Type.AsIs(s"RecordRowExtend($label)")
    case TypeConstructor.Record => DocAst.Type.AsIs("Record")
    case TypeConstructor.Extensible => DocAst.Type.AsIs("Extensible")
    case TypeConstructor.SchemaRowEmpty => DocAst.Type.SchemaRowEmpty
    case TypeConstructor.SchemaRowExtend(pred) => DocAst.Type.AsIs(s"SchemaRowExtend($pred)")
    case TypeConstructor.Schema => DocAst.Type.Schema
    case TypeConstructor.Sender => DocAst.Type.AsIs("Sender")
    case TypeConstructor.Receiver => DocAst.Type.AsIs("Receiver")
    case TypeConstructor.Lazy => DocAst.Type.AsIs("Lazy")
    case TypeConstructor.Enum(sym, _) => DocAst.Type.AsIs(sym.toString)
    case TypeConstructor.Struct(sym, _) => DocAst.Type.AsIs(sym.toString)
    case TypeConstructor.RestrictableEnum(sym, _) => DocAst.Type.AsIs(sym.toString)
    case TypeConstructor.Native(desc, _) => DocAst.Type.Native(desc)
    case TypeConstructor.JvmConstructor(constructor) => DocAst.Type.JvmConstructor(constructor)
    case TypeConstructor.JvmMethod(method, _) => DocAst.Type.JvmMethod(method)
    case TypeConstructor.JvmField(field) => DocAst.Type.JvmField(field)
    case TypeConstructor.Array => DocAst.Type.AsIs("Array")
    case TypeConstructor.ArrayWithoutRegion => DocAst.Type.AsIs("ArrayWithoutRegion")
    case TypeConstructor.Vector => DocAst.Type.AsIs("Vector")
    case TypeConstructor.Tuple(l) => DocAst.Type.AsIs(s"Tuple($l)")
    case TypeConstructor.Relation(l) => DocAst.Type.AsIs(s"Relation($l)")
    case TypeConstructor.Lattice(l) => DocAst.Type.AsIs(s"Lattice($l)")
    case TypeConstructor.True => DocAst.Type.AsIs("True")
    case TypeConstructor.False => DocAst.Type.AsIs("False")
    case TypeConstructor.Not => DocAst.Type.AsIs("Not")
    case TypeConstructor.And => DocAst.Type.AsIs("And")
    case TypeConstructor.Or => DocAst.Type.AsIs("Or")
    case TypeConstructor.Pure => DocAst.Type.Pure
    case TypeConstructor.Univ => DocAst.Type.Univ
    case TypeConstructor.Complement => DocAst.Type.AsIs("Complement")
    case TypeConstructor.Union => DocAst.Type.AsIs("Union")
    case TypeConstructor.Intersection => DocAst.Type.AsIs("Intersection")
    case TypeConstructor.Difference => DocAst.Type.AsIs("Difference")
    case TypeConstructor.SymmetricDiff => DocAst.Type.AsIs("SymmetricDiff")
    case TypeConstructor.Effect(sym, _) => DocAst.Type.AsIs(sym.toString)
    case TypeConstructor.CaseComplement(_) => DocAst.Type.AsIs("CaseComplement")
    case TypeConstructor.CaseUnion(_) => DocAst.Type.AsIs("CaseUnion")
    case TypeConstructor.CaseIntersection(_) => DocAst.Type.AsIs("CaseIntersection")
    case TypeConstructor.CaseSymmetricDiff(_) => DocAst.Type.AsIs("CaseSymmetricDiff")
    case TypeConstructor.CaseSet(syms, _) => DocAst.Type.CaseSet(syms)
    case TypeConstructor.IndexCase(sym) => DocAst.Type.AsIs(sym.name)
    case TypeConstructor.IndexEmpty(_) => DocAst.Type.AsIs("IndexEmpty")
    case TypeConstructor.IndexComplement(_) => DocAst.Type.AsIs("IndexComplement")
    case TypeConstructor.IndexUnion(_) => DocAst.Type.AsIs("IndexUnion")
    case TypeConstructor.IndexIntersection(_) => DocAst.Type.AsIs("IndexIntersection")
    case TypeConstructor.IndexSymmetricDiff(_) => DocAst.Type.AsIs("IndexSymmetricDiff")
    case TypeConstructor.IndexProjection(sym) => DocAst.Type.AsIs(s"IndexProjection[$sym]")
    case TypeConstructor.EffectValue(sym) => DocAst.Type.AsIs(s"$sym.${sym.valueName.getOrElse("Value")}")
    case TypeConstructor.Region(sym) => DocAst.Type.AsIs(sym.toString)
    case TypeConstructor.RegionToStar => DocAst.Type.AsIs("Region")
    case TypeConstructor.Global => DocAst.Type.AsIs("Global")
    case TypeConstructor.RegionWithoutRegion => DocAst.Type.AsIs("RegionWithoutRegion")
    case TypeConstructor.Error(_, _) => DocAst.Type.Error
  }

}
