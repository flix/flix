/*
 * Copyright 2025 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.language.ast.Purity.Pure
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.shared.SymUse.{EffSymUse, OpSymUse}
import ca.uwaterloo.flix.util.collection.DeclMap

import java.lang.constant.ClassDesc

object JvmAst {

  case class Root(defs: DeclMap[Symbol.DefnSym, Def],
                  clos: DeclMap[Symbol.DefnSym, Clo],
                  enums: DeclMap[Symbol.EnumSym, Enum],
                  structs: DeclMap[Symbol.StructSym, Struct],
                  effects: DeclMap[Symbol.EffSym, Effect],
                  types: Set[SimpleType],
                  anonClasses: List[AnonClass],
                  mainEntryPoint: Option[Symbol.DefnSym],
                  sources: Map[Source, SourceLocation])
  {

    def getMain: Option[Def] = mainEntryPoint.map(defs(_))

  }

  /**
    * A top-level def or a lifted local def. It has no captured variables.
    *
    * The local parameters `lparams` are the local variables that are stored in its frame.
    */
  case class Def(ann: Annotations, mod: Modifiers, sym: Symbol.DefnSym, fparams: List[OffsetFormalParam], lparams: List[LocalParam], pcPoints: Int, expr: Expr, tpe: SimpleType, unboxedType: UnboxedType, loc: SourceLocation) {
    val arrowType: SimpleType.Arrow = SimpleType.mkArrow(fparams.map(_.tpe), tpe)
  }

  /**
    * A lifted lambda. The closure parameters `cparams` are its captured variables.
    *
    * The local parameters `lparams` are the local variables that are stored in its frame.
    */
  case class Clo(sym: Symbol.DefnSym, cparams: List[OffsetFormalParam], fparams: List[OffsetFormalParam], lparams: List[LocalParam], pcPoints: Int, expr: Expr, tpe: SimpleType, loc: SourceLocation) {
    val arrowType: SimpleType.Arrow = SimpleType.mkArrow(fparams.map(_.tpe), tpe)
  }

  /** Remember the unboxed return type for test function generation. */
  case class UnboxedType(tpe: SimpleType)

  case class Enum(ann: Annotations, mod: Modifiers, sym: Symbol.EnumSym, cases: Map[Symbol.CaseSym, Case], loc: SourceLocation)

  case class Struct(ann: Annotations, mod: Modifiers, sym: Symbol.StructSym, fields: List[StructField], loc: SourceLocation)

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

    case class Var(sym: Symbol.VarSym, offset: Int, tpe: SimpleType, loc: SourceLocation) extends Expr {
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

    case class Let(sym: Symbol.VarSym, offset: Int, exp1: Expr, exp2: Expr, loc: SourceLocation) extends Expr {
      // Note: We use an implicit representation of type and purity to aid correctness and to save memory.
      def tpe: SimpleType = exp2.tpe

      def purity: Purity = Purity.combine(exp1.purity, exp2.purity)
    }

    case class Stm(exps: List[Expr], exp: Expr, loc: SourceLocation) extends Expr {
      // Note: We use an implicit representation of type and purity to aid correctness and to save memory.
      def tpe: SimpleType = exp.tpe

      def purity: Purity = Purity.combineAll(exps.map(_.purity) :+ exp.purity)
    }

    case class Region(sym: Symbol.VarSym, offset: Int, exp: Expr, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class TryCatch(exp: Expr, rules: List[CatchRule], tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class RunWith(exp: Expr, effUse: EffSymUse, rules: List[HandlerRule], ct: ExpPosition, tpe: SimpleType, purity: Purity, loc: SourceLocation) extends Expr

    case class NewObject(sym: Symbol.AnonClassSym, clazz: JClass, tpe: SimpleType, purity: Purity, constructors: List[JvmConstructor], methods: List[JvmMethod], loc: SourceLocation) extends Expr

  }

  case class Case(sym: Symbol.CaseSym, tpes: List[SimpleType], loc: SourceLocation)

  case class StructField(sym: Symbol.StructFieldSym, tpe: SimpleType, loc: SourceLocation)

  case class AnonClass(sym: Symbol.AnonClassSym, clazz: JClass, tpe: SimpleType, constructors: List[JvmConstructor], methods: List[JvmMethod], superMethods: List[JMethod], loc: SourceLocation)

  case class JvmConstructor(exp: Expr, tpe: SimpleType, purity: Purity, loc: SourceLocation)

  case class JvmMethod(ann: List[JvmAnnotation], ident: Name.Ident, fparams: List[FormalParam], exp: Expr, tpe: SimpleType, purity: Purity, javaSig: Option[JMethod], loc: SourceLocation)

  case class CatchRule(sym: Symbol.VarSym, offset: Int, clazz: ClassDesc, exp: Expr)

  case class HandlerRule(op: OpSymUse, fparams: List[FormalParam], exp: Expr)

  case class FormalParam(sym: Symbol.VarSym, tpe: SimpleType)

  case class OffsetFormalParam(sym: Symbol.VarSym, offset: Int, tpe: SimpleType)

  case class LocalParam(sym: Symbol.VarSym, offset: Int, tpe: SimpleType)

  case class TypeParam(name: Name.Ident, sym: Symbol.KindedTypeVarSym)

}

