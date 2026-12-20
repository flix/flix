/*
 * Copyright 2023 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.language.ast.Purity.Pure
import ca.uwaterloo.flix.language.ast.shared.SymUse.{EffSymUse, OpSymUse}
import ca.uwaterloo.flix.language.ast.shared.{Annotations, Constant, ExpPosition, JClass, JMethod, JvmAnnotation, Modifiers, Source}
import ca.uwaterloo.flix.util.collection.DeclMap

import java.lang.constant.ClassDesc

object ReducedAst {

  case class Root(defs: DeclMap[Symbol.DefnSym, Def],
                  clos: DeclMap[Symbol.DefnSym, Clo],
                  enums: DeclMap[Symbol.EnumSym, Enum],
                  structs: DeclMap[Symbol.StructSym, Struct],
                  effects: DeclMap[Symbol.EffSym, Effect],
                  mainEntryPoint: Option[Symbol.DefnSym],
                  sources: Map[Source, SourceLocation])

  /** A top-level def or a lifted local def. It has no captured variables. */
  case class Def(ann: Annotations, mod: Modifiers, sym: Symbol.DefnSym, fparams: List[FormalParam], exp: Expr, tpe: SimpleType, unboxedType: UnboxedType, loc: SourceLocation)

  /** A lifted lambda. The closure parameters `cparams` are its captured variables. */
  case class Clo(sym: Symbol.DefnSym, cparams: List[FormalParam], fparams: List[FormalParam], exp: Expr, tpe: SimpleType, loc: SourceLocation)

  /** Remember the unboxed return type for test function generation. */
  case class UnboxedType(tpe: SimpleType)

  case class Enum(ann: Annotations, mod: Modifiers, sym: Symbol.EnumSym, tparams: List[TypeParam], cases: Map[Symbol.CaseSym, Case], loc: SourceLocation)

  case class Struct(ann: Annotations, mod: Modifiers, sym: Symbol.StructSym, tparams: List[TypeParam], fields: List[StructField], loc: SourceLocation)

  case class Effect(ann: Annotations, mod: Modifiers, sym: Symbol.EffSym, ops: List[Op], loc: SourceLocation)

  case class Op(sym: Symbol.OpSym, ann: Annotations, mod: Modifiers, fparams: List[FormalParam], tpe: SimpleType, purity: Purity, loc: SourceLocation)

  sealed trait Expr {
    def tpe: SimpleType

    def purity: Purity

    def loc: SourceLocation
  }

  object Expr {

    case class Cst(cst: Constant, loc: SourceLocation) extends Expr {
      def tpe: SimpleType = cst.tpe
      def purity: Purity = Pure
    }

    case class Var(sym: Symbol.VarSym, tpe: SimpleType, loc: SourceLocation) extends Expr {
      def purity: Purity = Pure
    }

    case class ApplyAtomic(op: AtomicOp, exps: List[Expr], tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class ApplyClo(exp1: Expr, exp2: Expr, ct: ExpPosition, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class ApplyDef(sym: Symbol.DefnSym, exps: List[Expr], ct: ExpPosition, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class ApplyOp(sym: Symbol.OpSym, exps: List[Expr], tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class ApplySelfTail(sym: Symbol.DefnSym, actuals: List[Expr], tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class IfThenElse(exp1: Expr, exp2: Expr, exp3: Expr, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class Branch(exp: Expr, branches: Map[Symbol.LabelSym, Expr], tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class JumpTo(sym: Symbol.LabelSym, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class Switch(exp: Expr, enumSym: Symbol.EnumSym, cases: List[(Symbol.CaseSym, Expr)], defaultExp: Expr, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class Let(sym: Symbol.VarSym, exp1: Expr, exp2: Expr, loc: SourceLocation) extends Expr {
      // Note: We use an implicit representation of type and purity to aid correctness and to save memory.
      def tpe: SimpleType = exp2.tpe
      def purity: Purity = Purity.combine(exp1.purity, exp2.purity)
    }

    case class Stm(exps: List[Expr], exp: Expr, loc: SourceLocation) extends Expr {
      // Note: We use an implicit representation of type and purity to aid correctness and to save memory.
      def tpe: SimpleType = exp.tpe
      def purity: Purity = Purity.combineAll(exps.map(_.purity) :+ exp.purity)
    }

    case class Region(sym: Symbol.VarSym, exp: Expr, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class TryCatch(exp: Expr, rules: List[CatchRule], tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class RunWith(exp: Expr, effUse: EffSymUse, rules: List[HandlerRule], ct: ExpPosition, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class NewObject(sym: Symbol.AnonClassSym, clazz: JClass, tpe: SimpleType, purity: Purity, constructors: List[JvmConstructor], methods: List[JvmMethod], loc: SourceLocation) extends Expr

  }

  /** [[Type]] is used here because [[Enum]] declarations are not monomorphized. */
  case class Case(sym: Symbol.CaseSym, tpes: List[Type], loc: SourceLocation)

  /** [[Type]] is used here because [[Struct]] declarations are not monomorphized. */
  case class StructField(sym: Symbol.StructFieldSym, tpe: Type, loc: SourceLocation)

  case class JvmConstructor(exp: Expr, tpe: SimpleType, purity: Purity, loc: SourceLocation)

  case class JvmMethod(ann: List[JvmAnnotation], ident: Name.Ident, fparams: List[FormalParam], exp: Expr, tpe: SimpleType, purity: Purity, javaSig: Option[JMethod], loc: SourceLocation)

  case class CatchRule(sym: Symbol.VarSym, clazz: ClassDesc, exp: Expr)

  case class HandlerRule(op: OpSymUse, fparams: List[FormalParam], exp: Expr)

  // Note: We deliberately omit the source location because it (a) is unused and (b) takes memory.
  case class FormalParam(sym: Symbol.VarSym, tpe: SimpleType)

  // Note: We deliberately omit the source location because it (a) is unused and (b) takes memory.
  case class TypeParam(name: Name.Ident, sym: Symbol.KindedTypeVarSym)

  // Note: We deliberately omit the source location because it (a) is unused and (b) takes memory.
  case class LocalParam(sym: Symbol.VarSym, tpe: SimpleType)

}

