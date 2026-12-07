/*
 * Copyright 2015-2016 Magnus Madsen, Ming-Ho Yee
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.shared.SymUse.CaseSymUse
import ca.uwaterloo.flix.language.ast.shared.{BoundBy, Constant, JMethod, Modifiers, Mutability, RegionScope}
import ca.uwaterloo.flix.language.ast.{Purity, Symbol, *}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.jvm.JavaClasses
import ca.uwaterloo.flix.util.collection.{ListOps, MapOps, Nel}
import ca.uwaterloo.flix.util.{InternalCompilerException, ParOps}

import java.lang.constant.MethodTypeDesc
import scala.annotation.tailrec

/**
  * A phase that simplifies the MonoAst by elimination of pattern matching and other rewritings.
  */
object Simplifier {

  // We are safe to use the top scope everywhere because we do not use unification in this or future phases.
  private implicit val S: RegionScope = RegionScope.Top

  /** The `String.concat(String)` method. */
  private val StringConcatMethod: JMethod = {
    import java.lang.constant.ConstantDescs.*
    JMethod(CD_String, "concat", MethodTypeDesc.of(CD_String, CD_String), isInterface = false)
  }

  /** The `String.equals(Object)` method. */
  private val StringEqualsMethod: JMethod = {
    import java.lang.constant.ConstantDescs.*
    JMethod(CD_String, "equals", MethodTypeDesc.of(CD_boolean, CD_Object), isInterface = false)
  }

  /** The `BigInteger.equals(Object)` method. */
  private val BigIntEqualsMethod: JMethod = {
    import java.lang.constant.ConstantDescs.*
    JMethod(JavaClasses.BigInteger, "equals", MethodTypeDesc.of(CD_boolean, CD_Object), isInterface = false)
  }

  def run(root: MonoAst.Root)(implicit flix: Flix): SimplifiedAst.Root = flix.phase("Simplifier") {
    implicit val universe: Set[Symbol.EffSym] = root.effects.keys.toSet
    implicit val r: MonoAst.Root = root
    val defs = ParOps.parMapValues(root.defs)(defn => flix.profile(defn.sym, defn.loc)(visitDef(defn)))
    val enums = ParOps.parMapValues(root.enums)(visitEnum)
    val structs = ParOps.parMapValues(root.structs)(visitStruct)
    val effects = ParOps.parMapValues(root.effects)(visitEffect)

    SimplifiedAst.Root(defs, enums, structs, effects, root.mainEntryPoint, root.entryPoints, root.sources)
  }

  private def visitDef(decl: MonoAst.Def)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Def = decl match {
    case MonoAst.Def(sym, spec, exp, _) =>
      val fs = spec.fparams.toList.map(visitFormalParam)
      val e = visitExp(exp)
      val funType = spec.functionType
      val retType = visitType(funType.arrowResultType)
      val eff = simplifyEffect(funType.arrowEffectType)
      SimplifiedAst.Def(spec.ann, spec.mod, sym, fs, e, retType, eff, sym.loc)
  }

  private def visitEnum(enm: MonoAst.Enum): SimplifiedAst.Enum = enm match {
    case MonoAst.Enum(_, ann, mod, sym, tparams0, cases0, loc) =>
      val tparams = tparams0.map(param => SimplifiedAst.TypeParam(param.name, param.sym, param.loc))
      val cases = MapOps.mapValues(cases0)(visitEnumCase)
      SimplifiedAst.Enum(ann, mod, sym, tparams, cases, loc)
  }

  private def visitEnumCase(caze: MonoAst.Case): SimplifiedAst.Case = caze match {
    case MonoAst.Case(sym, tpes, loc) => SimplifiedAst.Case(sym, tpes.map(visitPolyType), loc)
  }

  private def visitStruct(struct: MonoAst.Struct): SimplifiedAst.Struct = struct match {
    case MonoAst.Struct(_, ann, mod, sym, tparams0, fields0, loc) =>
      val tparams = tparams0.map(param => SimplifiedAst.TypeParam(param.name, param.sym, param.loc))
      val fields = fields0.map(visitStructField)
      SimplifiedAst.Struct(ann, mod, sym, tparams, fields, loc)
  }

  private def visitStructField(field: MonoAst.StructField): SimplifiedAst.StructField = field match {
    case MonoAst.StructField(sym, tpe, loc) => SimplifiedAst.StructField(sym, visitPolyType(tpe), loc)
  }

  private def visitEffect(decl: MonoAst.Effect)(implicit universe: Set[Symbol.EffSym]): SimplifiedAst.Effect = decl match {
    case MonoAst.Effect(_, ann, mod, sym, ops0, loc) =>
      val ops = ops0.map(visitEffOp)
      SimplifiedAst.Effect(ann, mod, sym, ops, loc)
  }

  private def visitExp(exp0: MonoAst.Expr)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = exp0 match {
    case MonoAst.Expr.Var(sym, tpe, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.Var(sym, t, loc)

    case MonoAst.Expr.Cst(cst, tpe, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.Cst(cst, t, loc)

    case MonoAst.Expr.Lambda(fparam, exp, tpe, loc) =>
      val p = visitFormalParam(fparam)
      val e = visitExp(exp)
      val t = visitType(tpe)
      SimplifiedAst.Expr.Lambda(List(p), e, t, loc)

    case MonoAst.Expr.ApplyClo(exp1, exp2, tpe, eff, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val t = visitType(tpe)
      SimplifiedAst.Expr.ApplyClo(e1, e2, t, simplifyEffect(eff), loc)

    case MonoAst.Expr.ApplyDef(sym, exps, _, tpe, eff, loc) =>
      val es = exps.map(visitExp)
      val t = visitType(tpe)
      SimplifiedAst.Expr.ApplyDef(sym, es, t, simplifyEffect(eff), loc)

    case MonoAst.Expr.ApplyLocalDef(sym, exps, tpe, eff, loc) =>
      val es = exps.map(visitExp)
      val t = visitType(tpe)
      SimplifiedAst.Expr.ApplyLocalDef(sym, es, t, simplifyEffect(eff), loc)

    case MonoAst.Expr.ApplyOp(sym, exps, tpe, eff, loc) =>
      val op = lookupOp(sym)
      val es = ListOps.zip(op.spec.fparams.toList, exps.map(visitExp)).map {
        case (declaredParam, exp) if isErasedEffectParameter(declaredParam.tpe) && isPrimitive(exp.tpe) =>
          SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Box, exp :: Nil, SimpleType.Object, exp.purity, exp.loc.asSynthetic)
        case (_, exp) => exp
      }
      val t = visitType(tpe)
      val purity = simplifyEffect(eff)
      if (isErasedEffectParameter(op.spec.retTpe) && isPrimitive(t)) {
        val apply = SimplifiedAst.Expr.ApplyOp(sym, es, SimpleType.Object, purity, loc)
        SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Unbox, apply :: Nil, t, purity, loc.asSynthetic)
      } else {
        SimplifiedAst.Expr.ApplyOp(sym, es, t, purity, loc)
      }

    case MonoAst.Expr.ApplyAtomic(op, exps, tpe, eff, loc) =>
      val es = exps.map(visitExp)
      val purity = simplifyEffect(eff)
      op match {
        case AtomicOp.Binary(SemanticOp.StringOp.Concat) =>
          // Translate to InvokeMethod exp
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(AtomicOp.InvokeMethod(StringConcatMethod), es, t, purity, loc)

        case AtomicOp.ArrayLit =>
          // The region (head of es) is dropped, but evaluated first if it is impure.
          val regExp :: elmExps = es
          val t = visitType(tpe)
          val arrayExp = SimplifiedAst.Expr.ApplyAtomic(op, elmExps, t, purity, loc)
          if (Purity.isPure(regExp.purity)) {
            arrayExp
          } else {
            SimplifiedAst.Expr.Stm(List(regExp), arrayExp, t, purity, loc)
          }

        case AtomicOp.ArrayNew =>
          // The region (head of es) is dropped, but evaluated first if it is impure.
          val regExp :: argExps = es
          val t = visitType(tpe)
          val arrayExp = SimplifiedAst.Expr.ApplyAtomic(op, argExps, t, purity, loc)
          if (Purity.isPure(regExp.purity)) {
            arrayExp
          } else {
            SimplifiedAst.Expr.Stm(List(regExp), arrayExp, t, purity, loc)
          }

        case AtomicOp.ArraySlice =>
          // The region (head of es) is dropped, but evaluated first if it is impure.
          val regExp :: argExps = es
          val t = visitType(tpe)
          val arrayExp = SimplifiedAst.Expr.ApplyAtomic(op, argExps, t, purity, loc)
          if (Purity.isPure(regExp.purity)) {
            arrayExp
          } else {
            SimplifiedAst.Expr.Stm(List(regExp), arrayExp, t, purity, loc)
          }

        case AtomicOp.VectorLit =>
          // Note: We simplify Vectors to Arrays.
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(AtomicOp.ArrayLit, es, t, purity, loc)

        case AtomicOp.VectorLoad =>
          // Note: We simplify Vectors to Arrays.
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(AtomicOp.ArrayLoad, es, t, purity, loc)

        case AtomicOp.VectorLength =>
          // Note: We simplify Vectors to Arrays.
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(AtomicOp.ArrayLength, es, t, purity, loc)

        case AtomicOp.Spawn =>
          // Wrap the expression in a closure: () -> tpe \ ef
          val List(e1, e2) = es
          val lambdaTyp = SimpleType.mkArrow(List(SimpleType.Unit), e1.tpe)
          val fp = SimplifiedAst.FormalParam(Symbol.freshVarSym("_spawn", BoundBy.FormalParam, loc), SimpleType.Unit, loc)
          val lambdaExp = SimplifiedAst.Expr.Lambda(List(fp), e1, lambdaTyp, loc)
          val t = visitType(tpe)
          // Here `e1` is the spawned expression and `e2` is the region (i.e. `spawn e1 @ e2`).
          // In source order the closure for `e1` is created before the region is evaluated, but
          // codegen pushes the region (the receiver of `Region.spawn`) before the closure (its
          // argument). We let-bind the closure so that it is created first; the region stays the
          // second argument so codegen can still recognize the `Static` region.
          // See: https://github.com/flix/flix/issues/10707
          val closureSym = Symbol.freshVarSym("spawnClosure" + Flix.Delimiter, BoundBy.Let, loc)
          val closureVar = SimplifiedAst.Expr.Var(closureSym, lambdaTyp, loc)
          val spawnExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Spawn, List(closureVar, e2), t, Purity.Impure, loc)
          SimplifiedAst.Expr.Let(closureSym, lambdaExp, spawnExp, t, Purity.Impure, loc)

        case AtomicOp.Lazy =>
          // Wrap the expression in a closure: () -> tpe \ {}
          val e = es.head
          val lambdaTyp = SimpleType.mkArrow(List(SimpleType.Unit), e.tpe)
          val fp = SimplifiedAst.FormalParam(Symbol.freshVarSym("_lazy", BoundBy.FormalParam, loc), SimpleType.Unit, loc)
          val lambdaExp = SimplifiedAst.Expr.Lambda(List(fp), e, lambdaTyp, loc)
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Lazy, List(lambdaExp), t, Purity.Pure, loc)

        case AtomicOp.HoleError(_) | AtomicOp.Throw =>
          // Simplify purity to impure, must be done after Monomorph
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(op, es, t, Purity.Impure, loc)

        case AtomicOp.StructNew(sym, Mutability.Mutable, givenFields) =>
          val regExp :: fieldExps = es
          visitStructNew(sym, givenFields, Some(regExp), fieldExps, tpe, loc)

        case AtomicOp.StructNew(sym, Mutability.Immutable, givenFields) =>
          visitStructNew(sym, givenFields, None, es, tpe, loc)

        case _ =>
          val t = visitType(tpe)
          SimplifiedAst.Expr.ApplyAtomic(op, es, t, purity, loc)
      }

    case MonoAst.Expr.IfThenElse(e1, e2, e3, tpe, eff, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.IfThenElse(visitExp(e1), visitExp(e2), visitExp(e3), t, simplifyEffect(eff), loc)

    case MonoAst.Expr.Stm(exps, exp, tpe, eff, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.Stm(exps.map(visitExp), visitExp(exp), t, simplifyEffect(eff), loc)

    case d@MonoAst.Expr.Discard(exp, eff, loc) =>
      val sym = Symbol.freshVarSym("_", BoundBy.Let, loc)
      val t = visitType(d.tpe)
      SimplifiedAst.Expr.Let(sym, visitExp(exp), SimplifiedAst.Expr.Cst(Constant.Unit, SimpleType.Unit, loc), t, simplifyEffect(eff), loc)

    case MonoAst.Expr.Let(sym, e1, e2, tpe, eff, _, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.Let(sym, visitExp(e1), visitExp(e2), t, simplifyEffect(eff), loc)

    case MonoAst.Expr.LocalDef(sym, fparams, exp1, exp2, tpe, eff, _, loc) =>
      val fps = fparams.toList.map(visitFormalParam)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val t = visitType(tpe)
      val ef = simplifyEffect(eff)
      SimplifiedAst.Expr.LocalDef(sym, fps, e1, e2, t, ef, loc)

    case MonoAst.Expr.Region(sym, _, exp, tpe, eff, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.Region(sym, visitExp(exp), t, simplifyEffect(eff), loc)

    case MonoAst.Expr.Match(exp, rules, tpe, _, loc) =>
      patternMatchWithLabels(exp, rules, tpe, loc)

    case MonoAst.Expr.ExtMatch(exp, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val t = visitType(tpe)
      val ef = simplifyEffect(eff)
      extMatch(e, rules, t, ef, loc)

    case MonoAst.Expr.Cast(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      val t = visitType(tpe)
      SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Cast, List(e), t, simplifyEffect(eff), loc)

    case MonoAst.Expr.TryCatch(exp, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = rules map {
        case MonoAst.CatchRule(sym, clazz, body) =>
          val b = visitExp(body)
          SimplifiedAst.CatchRule(sym, clazz, b)
      }
      val t = visitType(tpe)
      SimplifiedAst.Expr.TryCatch(e, rs, t, simplifyEffect(eff), loc)

    case MonoAst.Expr.RunWith(exp, effUse, rules, tpe, eff, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitHandlerRule)
      val t = visitType(tpe)
      SimplifiedAst.Expr.RunWith(e, effUse, rs, t, simplifyEffect(eff), loc)

    case MonoAst.Expr.NewObject(sym, clazz, tpe, eff, constructors0, methods0, loc) =>
      val t = visitType(tpe)
      val constructors = constructors0 map visitJvmConstructor
      val methods = methods0 map visitJvmMethod
      SimplifiedAst.Expr.NewObject(sym, clazz, t, simplifyEffect(eff), constructors, methods, loc)

  }

  /**
    * Returns the [[SimpleType]] representation of `tpe`.
    *
    * This includes:
    *   - Removing regions from Array.
    *   - Removing effects from Arrow.
    *   - Removing type arguments from Region.
    *   - Converting Vector into Array (with no region as above).
    *   - Converting restrictable enums into regular enums.
    *   - Flattening schema- and record rows into types without their Schema/Record constructor.
    *   - Converting set/caseset/bool formulas into Unit.
    */
  private def visitType(tpe: Type): SimpleType = {
    val base = tpe.typeConstructor
    base match {
      case None => tpe match {
        case _ => throw InternalCompilerException(s"Unexpected type: $tpe", tpe.loc)
      }

      case Some(tc) =>
        tc match {
          case TypeConstructor.Void => SimpleType.Void

          case TypeConstructor.AnyType => SimpleType.AnyType

          case TypeConstructor.Unit => SimpleType.Unit

          case TypeConstructor.Null => SimpleType.Null

          case TypeConstructor.Bool => SimpleType.Bool

          case TypeConstructor.Char => SimpleType.Char

          case TypeConstructor.Float32 => SimpleType.Float32

          case TypeConstructor.Float64 => SimpleType.Float64

          case TypeConstructor.BigDecimal => SimpleType.BigDecimal

          case TypeConstructor.Int8 => SimpleType.Int8

          case TypeConstructor.Int16 => SimpleType.Int16

          case TypeConstructor.Int32 => SimpleType.Int32

          case TypeConstructor.Int64 => SimpleType.Int64

          case TypeConstructor.BigInt => SimpleType.BigInt

          case TypeConstructor.Str => SimpleType.String

          case TypeConstructor.Regex => SimpleType.Regex

          case TypeConstructor.RecordRowEmpty => SimpleType.RecordEmpty

          case TypeConstructor.Sender => throw InternalCompilerException("Unexpected Sender", tpe.loc)

          case TypeConstructor.Receiver => throw InternalCompilerException("Unexpected Receiver", tpe.loc)

          case TypeConstructor.Lazy =>
            val List(elm) = tpe.typeArguments
            SimpleType.Lazy(visitType(elm))

          case TypeConstructor.Enum(sym, _) =>
            val targs = tpe.typeArguments
            SimpleType.mkEnum(sym, targs.map(visitType))

          case TypeConstructor.Struct(sym, _) =>
            val targs = tpe.typeArguments
            SimpleType.Struct(sym, targs.map(visitType))

          case TypeConstructor.RestrictableEnum(sym, _) =>
            val targs = tpe.typeArguments
            val enumSym = new Symbol.EnumSym(None, sym.namespace, sym.name, sym.loc)
            SimpleType.mkEnum(enumSym, targs.map(visitType))

          case TypeConstructor.Native(desc, _) => SimpleType.Native(desc)

          case TypeConstructor.Array =>
            // Remove the region from the array.
            val List(elm, _) = tpe.typeArguments
            SimpleType.mkArray(visitType(elm))

          case TypeConstructor.Vector =>
            val List(elm) = tpe.typeArguments
            SimpleType.mkArray(visitType(elm))

          case TypeConstructor.RegionToStar =>
            // Remove the type argument.
            SimpleType.Region

          case TypeConstructor.Tuple(_) =>
            val targs = tpe.typeArguments
            SimpleType.mkTuple(targs.map(visitType))

          case TypeConstructor.Arrow(_) =>
            // Remove the effect from the arrow.
            // Arrow type arguments are ordered (effect, args.., result type).
            val _ :: targs = tpe.typeArguments
            val (args, List(res)) = targs.splitAt(targs.length - 1)
            SimpleType.mkArrow(args.map(visitType), visitType(res))

          case TypeConstructor.RecordRowExtend(label) =>
            val List(labelType, restType) = tpe.typeArguments
            SimpleType.RecordExtend(label.name, visitType(labelType), visitType(restType))

          case TypeConstructor.Record =>
            val List(elm) = tpe.typeArguments
            // The visitType(row) returns a SimpleType record, so just use that.
            visitType(elm)

          case TypeConstructor.Extensible =>
            val List(row) = tpe.typeArguments
            // The visitType(schemaRow) returns a SimpleType extensible variant, so just use that.
            visitType(row)

          case TypeConstructor.SchemaRowEmpty =>
            SimpleType.ExtensibleEmpty

          case TypeConstructor.SchemaRowExtend(pred) =>
            val List(predType, rest) = tpe.typeArguments
            val consTypes = predType.typeArguments
            SimpleType.ExtensibleExtend(pred, consTypes.map(visitType), visitType(rest))

          case TypeConstructor.Region(_) => SimpleType.Unit
          case TypeConstructor.Global => SimpleType.Unit

          case TypeConstructor.True => SimpleType.Unit
          case TypeConstructor.False => SimpleType.Unit
          case TypeConstructor.Not => SimpleType.Unit
          case TypeConstructor.And => SimpleType.Unit
          case TypeConstructor.Or => SimpleType.Unit

          case TypeConstructor.Pure => SimpleType.Unit
          case TypeConstructor.Univ => SimpleType.Unit
          case TypeConstructor.Complement => SimpleType.Unit
          case TypeConstructor.Union => SimpleType.Unit
          case TypeConstructor.Intersection => SimpleType.Unit
          case TypeConstructor.Difference => SimpleType.Unit
          case TypeConstructor.SymmetricDiff => SimpleType.Unit
          case TypeConstructor.Effect(_, _) => SimpleType.Unit
          case TypeConstructor.CaseSet(_, _) => SimpleType.Unit
          case TypeConstructor.CaseComplement(_) => SimpleType.Unit
          case TypeConstructor.CaseIntersection(_) => SimpleType.Unit
          case TypeConstructor.CaseSymmetricDiff(_) => SimpleType.Unit
          case TypeConstructor.CaseUnion(_) => SimpleType.Unit
          case TypeConstructor.IndexCase(_) | TypeConstructor.IndexEmpty(_) | TypeConstructor.IndexComplement(_) | TypeConstructor.IndexUnion(_) | TypeConstructor.IndexIntersection(_) | TypeConstructor.IndexSymmetricDiff(_) | TypeConstructor.IndexProjection(_) | TypeConstructor.EffectValue(_) => SimpleType.Unit

          case TypeConstructor.Relation(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.Lattice(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.Schema =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.JvmConstructor(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.JvmMethod(_, _) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.JvmField(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.Error(_, _) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.ArrowWithoutEffect(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.ArrayWithoutRegion =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.RegionWithoutRegion =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
        }
    }
  }

  /**
    * Adaptation of [[visitType]] that returns [[Type]] instead.
    *
    * The change from [[visitType]] is that here we might have type variables and we also cannot
    * eliminate rows (a type could be `a[#(x=Char | b)]` for example).
    */
  private def visitPolyType(tpe: Type): Type = {
    val base = tpe.baseType
    base match {
      case v@Type.Var(_, _) =>
        val targs = tpe.typeArguments
        Type.mkApply(v, targs.map(visitPolyType), tpe.loc)

      case cst@Type.Cst(tc, loc) =>
        tc match {
          case TypeConstructor.Void => cst

          case TypeConstructor.AnyType => cst

          case TypeConstructor.Unit => cst

          case TypeConstructor.Null => cst

          case TypeConstructor.Bool => cst

          case TypeConstructor.Char => cst

          case TypeConstructor.Float32 => cst

          case TypeConstructor.Float64 => cst

          case TypeConstructor.BigDecimal => cst

          case TypeConstructor.Int8 => cst

          case TypeConstructor.Int16 => cst

          case TypeConstructor.Int32 => cst

          case TypeConstructor.Int64 => cst

          case TypeConstructor.BigInt => cst

          case TypeConstructor.Str => cst

          case TypeConstructor.Regex => cst

          case TypeConstructor.RecordRowEmpty => cst

          case TypeConstructor.Sender => throw InternalCompilerException("Unexpected Sender", tpe.loc)

          case TypeConstructor.Receiver => throw InternalCompilerException("Unexpected Receiver", tpe.loc)

          case TypeConstructor.Lazy =>
            val List(elm) = tpe.typeArguments
            Type.mkLazy(visitPolyType(elm), loc)

          case TypeConstructor.Enum(sym, _) =>
            val targs = tpe.typeArguments
            Type.mkEnum(sym, targs.map(visitPolyType), loc)

          case TypeConstructor.Struct(sym, _) =>
            val targs = tpe.typeArguments
            Type.mkStruct(sym, targs.map(visitPolyType), loc)

          case TypeConstructor.RestrictableEnum(sym, _) =>
            val targs = tpe.typeArguments
            val enumSym = new Symbol.EnumSym(None, sym.namespace, sym.name, sym.loc)
            Type.mkEnum(enumSym, targs.map(visitPolyType), loc)

          case TypeConstructor.Native(_, _) => cst

          case TypeConstructor.Array =>
            // Remove the region from the array.
            val List(elm, _) = tpe.typeArguments
            Type.mkArrayWithoutRegion(visitPolyType(elm), loc)

          case TypeConstructor.Vector =>
            val List(elm) = tpe.typeArguments
            Type.mkArrayWithoutRegion(visitPolyType(elm), loc)

          case TypeConstructor.RegionToStar =>
            // Remove the type argument.
            Type.Cst(TypeConstructor.RegionWithoutRegion, loc)

          case TypeConstructor.Tuple(_) =>
            val targs = tpe.typeArguments
            Type.mkTuple(targs.map(visitPolyType), loc)

          case TypeConstructor.Arrow(_) =>
            // Remove the effect from the arrow.
            // Arrow type arguments are ordered (effect, args.., result type).
            val _ :: targs = tpe.typeArguments
            val (args, List(res)) = targs.splitAt(targs.length - 1)
            Type.mkArrowWithoutEffect(Nel.unsafeFrom(args.map(visitPolyType)), visitPolyType(res), loc)

          case TypeConstructor.RecordRowExtend(label) =>
            val List(labelType, restType) = tpe.typeArguments
            Type.mkRecordRowExtend(label, visitPolyType(labelType), visitPolyType(restType), loc)

          case TypeConstructor.Record =>
            val List(elm) = tpe.typeArguments
            Type.mkRecord(visitPolyType(elm), loc)

          case TypeConstructor.Extensible =>
            val List(elm) = tpe.typeArguments
            Type.Apply(Type.Cst(TypeConstructor.Extensible, loc), visitPolyType(elm), loc)

          case TypeConstructor.Region(_) => Type.mkUnit(loc)
          case TypeConstructor.Global => Type.mkUnit(loc)

          case TypeConstructor.True => Type.mkUnit(loc)
          case TypeConstructor.False => Type.mkUnit(loc)
          case TypeConstructor.Not => Type.mkUnit(loc)
          case TypeConstructor.And => Type.mkUnit(loc)
          case TypeConstructor.Or => Type.mkUnit(loc)

          case TypeConstructor.Pure => Type.mkUnit(loc)
          case TypeConstructor.Univ => Type.mkUnit(loc)
          case TypeConstructor.Complement => Type.mkUnit(loc)
          case TypeConstructor.Union => Type.mkUnit(loc)
          case TypeConstructor.Intersection => Type.mkUnit(loc)
          case TypeConstructor.Difference => Type.mkUnit(loc)
          case TypeConstructor.SymmetricDiff => Type.mkUnit(loc)
          case TypeConstructor.Effect(_, _) => Type.mkUnit(loc)
          case TypeConstructor.CaseSet(_, _) => Type.mkUnit(loc)
          case TypeConstructor.CaseComplement(_) => Type.mkUnit(loc)
          case TypeConstructor.CaseIntersection(_) => Type.mkUnit(loc)
          case TypeConstructor.CaseSymmetricDiff(_) => Type.mkUnit(loc)
          case TypeConstructor.CaseUnion(_) => Type.mkUnit(loc)
          case TypeConstructor.IndexCase(_) | TypeConstructor.IndexEmpty(_) | TypeConstructor.IndexComplement(_) | TypeConstructor.IndexUnion(_) | TypeConstructor.IndexIntersection(_) | TypeConstructor.IndexSymmetricDiff(_) | TypeConstructor.IndexProjection(_) | TypeConstructor.EffectValue(_) => Type.mkUnit(loc)

          case TypeConstructor.SchemaRowEmpty => Type.mkSchemaRowEmpty(loc)
          case TypeConstructor.SchemaRowExtend(pred) =>
            val List(predType, restType) = tpe.typeArguments
            Type.mkSchemaRowExtend(pred, visitPolyType(predType), visitPolyType(restType), loc)

          case TypeConstructor.Relation(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.Lattice(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.Schema =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.JvmConstructor(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.JvmMethod(_, _) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.JvmField(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.Error(_, _) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.ArrowWithoutEffect(_) =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.ArrayWithoutRegion =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)

          case TypeConstructor.RegionWithoutRegion =>
            throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
        }

      case Type.Apply(_, _, _) => throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
      case Type.Alias(_, _, _, _) => throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
      case Type.AssocType(_, _, _, _) => throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
      case Type.JvmToEff(_, _) => throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
      case Type.JvmToType(_, _) => throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
      case Type.UnresolvedJvmType(_, _) => throw InternalCompilerException(s"Unexpected type: '$tpe'.", tpe.loc)
    }
  }

  /**
    * Simplifies `rule0` and adapts primitive effect parameters to the erased effect ABI.
    *
    * A polymorphic operation is emitted only once. Consequently, a declaration such as
    * `def put(x: a): Unit` has an `Object` parameter at run time even when a particular handler
    * instantiates `a` with `Int32`. The operation call boxes that `Int32`, and the handler bridge
    * introduced here unboxes it before binding the source-level handler parameter. The same bridge
    * adapts the continuation when the operation's polymorphic result is instantiated with a
    * primitive type.
    */
  private def visitHandlerRule(rule0: MonoAst.HandlerRule)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.HandlerRule = rule0 match {
    case MonoAst.HandlerRule(opSymUse, fparams0, body0) =>
      val op = lookupOp(opSymUse.sym)
      val (opFparams0, continuation0) = fparams0.toList.splitAt(op.spec.fparams.length)
      val continuation = continuation0 match {
        case fparam :: Nil => fparam
        case _ => throw InternalCompilerException(s"Unexpected handler parameters for operation '${op.sym}'.", opSymUse.loc)
      }

      val body = visitExp(body0)
      val (opFparams, bodyWithOpParams) = ListOps.zip(op.spec.fparams.toList, opFparams0).foldRight((List.empty[SimplifiedAst.FormalParam], body)) {
        case ((declaredParam, actualParam0), (accFparams, accBody)) =>
          val actualParam = visitFormalParam(actualParam0)
          if (isErasedEffectParameter(declaredParam.tpe) && isPrimitive(actualParam.tpe)) {
            val erasedSym = Symbol.freshVarSym(actualParam.sym)
            val erasedParam = SimplifiedAst.FormalParam(erasedSym, SimpleType.Object, actualParam.loc)
            val erasedVar = SimplifiedAst.Expr.Var(erasedSym, SimpleType.Object, actualParam.loc.asSynthetic)
            val unboxed = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Unbox, erasedVar :: Nil, actualParam.tpe, Purity.Pure, actualParam.loc.asSynthetic)
            val adaptedBody = SimplifiedAst.Expr.Let(actualParam.sym, unboxed, accBody, accBody.tpe, accBody.purity, actualParam.loc.asSynthetic)
            (erasedParam :: accFparams, adaptedBody)
          } else {
            (actualParam :: accFparams, accBody)
          }
      }
      val (continuationParam, adaptedBody) = adaptHandlerContinuation(op.spec.retTpe, continuation, bodyWithOpParams)
      SimplifiedAst.HandlerRule(opSymUse, opFparams :+ continuationParam, adaptedBody)
  }

  /** Adapts a primitive resumption argument to the `Object` ABI of a polymorphic operation result. */
  private def adaptHandlerContinuation(declaredResult: Type, continuation0: MonoAst.FormalParam, body: SimplifiedAst.Expr)(implicit universe: Set[Symbol.EffSym], flix: Flix): (SimplifiedAst.FormalParam, SimplifiedAst.Expr) = {
    val continuation = visitFormalParam(continuation0)
    if (!isErasedEffectParameter(declaredResult)) {
      (continuation, body)
    } else {
      continuation.tpe match {
        case actualArrow@SimpleType.Arrow(actualArg :: Nil, result) if isPrimitive(actualArg) =>
          val erasedSym = Symbol.freshVarSym(continuation.sym)
          val erasedArrow = SimpleType.mkArrow(SimpleType.Object :: Nil, result)
          val erasedParam = SimplifiedAst.FormalParam(erasedSym, erasedArrow, continuation.loc)
          val erasedVar = SimplifiedAst.Expr.Var(erasedSym, erasedArrow, continuation.loc.asSynthetic)

          val resumeArgSym = Symbol.freshVarSym("resumeArg", BoundBy.FormalParam, continuation.loc.asSynthetic)
          val resumeArgParam = SimplifiedAst.FormalParam(resumeArgSym, actualArg, continuation.loc.asSynthetic)
          val resumeArg = SimplifiedAst.Expr.Var(resumeArgSym, actualArg, continuation.loc.asSynthetic)
          val boxedArg = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Box, resumeArg :: Nil, SimpleType.Object, Purity.Pure, continuation.loc.asSynthetic)
          val resumePurity = simplifyEffect(continuation0.tpe.arrowEffectType)
          val resume = SimplifiedAst.Expr.ApplyClo(erasedVar, boxedArg, result, resumePurity, continuation.loc.asSynthetic)
          val adapter = SimplifiedAst.Expr.Lambda(resumeArgParam :: Nil, resume, actualArrow, continuation.loc.asSynthetic)
          val adaptedBody = SimplifiedAst.Expr.Let(continuation.sym, adapter, body, body.tpe, body.purity, continuation.loc.asSynthetic)
          (erasedParam, adaptedBody)
        case _ =>
          (continuation, body)
      }
    }
  }

  /** Returns the operation declaration for `sym`. */
  private def lookupOp(sym: Symbol.OpSym)(implicit root: MonoAst.Root): MonoAst.Op =
    root.effects(sym.eff).ops.find(_.sym == sym).getOrElse(throw InternalCompilerException(s"Unknown operation '$sym'.", sym.loc))

  /** Returns whether `tpe` is the monomorphic representation of an erased effect parameter. */
  private def isErasedEffectParameter(tpe: Type): Boolean = tpe match {
    case Type.Cst(TypeConstructor.AnyType, _) => true
    case _ => false
  }

  /** Returns whether `tpe` has a primitive JVM representation. */
  private def isPrimitive(tpe: SimpleType): Boolean = SimpleType.erase(tpe) != SimpleType.Object

  private def visitFormalParam(p: MonoAst.FormalParam): SimplifiedAst.FormalParam = {
    val t = visitType(p.tpe)
    SimplifiedAst.FormalParam(p.sym, t, p.loc)
  }

  private def visitJvmConstructor(constructor: MonoAst.JvmConstructor)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.JvmConstructor = constructor match {
    case MonoAst.JvmConstructor(exp0, retTpe, eff, loc) =>
      val exp = visitExp(exp0)
      val rt = visitType(retTpe)
      SimplifiedAst.JvmConstructor(exp, rt, simplifyEffect(eff), loc)
  }

  private def visitJvmMethod(method: MonoAst.JvmMethod)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.JvmMethod = method match {
    case MonoAst.JvmMethod(ann, ident, fparams0, exp0, retTpe, eff, javaSig, loc) =>
      val fparams = fparams0.toList.map(visitFormalParam)
      val exp = visitExp(exp0)
      val rt = visitType(retTpe)
      SimplifiedAst.JvmMethod(ann, ident, fparams, exp, rt, simplifyEffect(eff), javaSig, loc)
  }

  private def pat2exp(pat0: MonoAst.Pattern): SimplifiedAst.Expr = pat0 match {
    case MonoAst.Pattern.Cst(cst, tpe, loc) =>
      val t = visitType(tpe)
      SimplifiedAst.Expr.Cst(cst, t, loc)
    case MonoAst.Pattern.Tag(CaseSymUse(sym, _), ps, tpe, loc) =>
      val es = ps.map(pat2exp)
      val t = visitType(tpe)
      val purity = Purity.combineAll(es.map(_.purity))
      SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Tag(sym), es, t, purity, loc)
    case MonoAst.Pattern.Tuple(elms, tpe, loc) =>
      val es = elms.map(pat2exp)
      val t = visitType(tpe)
      val purity = Purity.combineAll(es.map(_.purity))
      SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Tuple, es.toList, t, purity, loc)
    case _ => throw InternalCompilerException(s"Unexpected non-literal pattern $pat0.", pat0.loc)
  }

  private def isPatLiteral(pat0: MonoAst.Pattern): Boolean = pat0 match {
    case MonoAst.Pattern.Cst(_, _, _) => true
    case _ => false
  }

  private def mkEqual(e1: SimplifiedAst.Expr, e2: SimplifiedAst.Expr, loc: SourceLocation): SimplifiedAst.Expr = {
    /*
     * Special Case 1: Unit
     * Special Case 2: String - must be desugared to String.equals
     */
    (e1.tpe, e2.tpe) match {
      case (SimpleType.Unit, SimpleType.Unit) =>
        // Unit is always equal to itself.
        return SimplifiedAst.Expr.Cst(Constant.Bool(true), SimpleType.Bool, loc)

      case (SimpleType.String, _) =>
        val op = AtomicOp.InvokeMethod(StringEqualsMethod)
        return SimplifiedAst.Expr.ApplyAtomic(op, List(e1, e2), SimpleType.Bool, Purity.combine(e1.purity, e2.purity), loc)

      case (SimpleType.BigInt, _) =>
        val op = AtomicOp.InvokeMethod(BigIntEqualsMethod)
        return SimplifiedAst.Expr.ApplyAtomic(op, List(e1, e2), SimpleType.Bool, Purity.combine(e1.purity, e2.purity), loc)

      case _ => // fallthrough
    }

    /*
     * Compute the semantic operator.
     */
    val sop = e1.tpe match {
      case SimpleType.Bool => SemanticOp.BoolOp.Eq
      case SimpleType.Char => SemanticOp.CharOp.Eq
      case SimpleType.Float32 => SemanticOp.Float32Op.Eq
      case SimpleType.Float64 => SemanticOp.Float64Op.Eq
      case SimpleType.Int8 => SemanticOp.Int8Op.Eq
      case SimpleType.Int16 => SemanticOp.Int16Op.Eq
      case SimpleType.Int32 => SemanticOp.Int32Op.Eq
      case SimpleType.Int64 => SemanticOp.Int64Op.Eq
      case t => throw InternalCompilerException(s"Unexpected type: '$t'.", e1.loc)
    }
    val purity = Purity.combine(e1.purity, e2.purity)
    SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Binary(sop), List(e1, e2), SimpleType.Bool, purity, loc)
  }

  /**
    * Eliminates pattern matching by translations to labels and jumps.
    */
  private def patternMatchWithLabels(exp0: MonoAst.Expr, rules: List[MonoAst.MatchRule], tpe: Type, loc: SourceLocation)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = {
    // Check if the match is eligible for switch optimization.
    if (isSwitchEligible(exp0, rules)) {
      return generateSwitch(exp0, rules, tpe, loc)
    }

    // Check if the scrutinee is a constructed tuple that can be flattened.
    exp0 match {
      case MonoAst.Expr.ApplyAtomic(AtomicOp.Tuple, elms, _, _, _) if isTupleFlattenable(rules) =>
        findSwitchColumn(elms, rules) match {
          case Some(col) => return flattenTupleMatchWithSwitch(elms, rules, col, tpe, loc)
          case None      => return flattenTupleMatch(elms, rules, tpe, loc)
        }
      case _ => // fall through to general case
    }

    //
    // Given the code:
    //
    // match x {
    //   case PATTERN_1 => BODY_1
    //   case PATTERN_2 => BODY_2
    //   ...
    //   case PATTERN_N => BODY_N
    // }
    //
    // The structure of the generated code is as follows:
    //
    // let matchVar = x ;
    //
    //   branch {
    //     ...          (the first rule)
    //
    //     label$2:
    //       ...
    //     default:
    //       MatchError
    //   }
    //
    // The first rule is the body of the branch. It has no label because nothing jumps to it.
    //

    // Generate a fresh variable to hold the result of the match expression.
    val matchVar = Symbol.freshVarSym("matchVar" + Flix.Delimiter, BoundBy.Let, loc)

    // Translate the match expression.
    val matchExp = visitExp(exp0)

    // Generate a fresh label for the default fall through case.
    val defaultLab = Symbol.freshLabel("default")

    // Generate a label for each rule.
    val ruleLabels = rules.map(_ => Symbol.freshLabel("case"))

    // Construct a map from each label to the label of the next case.
    // The default label is the next label of the last case.
    val nextLabel = ListOps.zip(ruleLabels, ruleLabels.drop(1) ::: defaultLab :: Nil).toMap

    val t = visitType(tpe)

    // TODO Intermediate solution (which is correct, but imprecise): Compute the purity of every match rule in rules
    val jumpPurity = Purity.combineAll(rules.map(r => simplifyEffect(r.exp.eff)))

    // Create a branch for each rule.
    val branches = ListOps.zip(ruleLabels, rules) map {
      // Process each (label, rule) pair.
      case (label, MonoAst.MatchRule(pat, guard, body)) =>
        // Retrieve the label of the next rule.
        // If this rule is the last, the next label is the default label.
        val next = nextLabel(label)

        // Success case: evaluate the match body.
        val success = visitExp(body)

        // Failure case: Jump to the next label.
        val failure = SimplifiedAst.Expr.JumpTo(next, t, jumpPurity, loc)

        // Return the branch with its label.
        label -> patternMatchList(List(pat), List(matchVar), guard.getOrElse(MonoAst.Expr.Cst(Constant.Bool(true), Type.Bool, SourceLocation.Unknown)), success, failure
        )
    }
    // Construct the error branch.
    val errorExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.MatchError, List.empty, t, Purity.Impure, loc)
    val errorBranch = defaultLab -> errorExp

    // The first rule is the body of the branch.
    val (_, entry) = branches.head

    // The purity of the branch
    val branchPurity = Purity.combineAll(branches.map { case (_, exp) => exp.purity })

    // Assemble the remaining branches together.
    val branch = SimplifiedAst.Expr.Branch(entry, branches.tail.toMap + errorBranch, t, branchPurity, loc)

    // The purity of the match exp
    val matchPurity = Purity.combine(matchExp.purity, branch.purity)

    // Wrap the branches inside a let-binding for the match variable.
    SimplifiedAst.Expr.Let(matchVar, matchExp, branch, t, matchPurity, loc)
  }

  /**
    * Returns `true` if the given match expression is eligible for switch optimization.
    *
    * A match is switch-eligible when:
    * 1. The scrutinee type is an enum.
    * 2. All top-level patterns are Tag, Wild, or Var.
    * 3. No guards on any rule.
    * 4. At least 2 Tag rules.
    * 5. At most one Wild/Var, and it must be the last rule.
    * 6. Inner patterns of each Tag are only Wild or Var.
    */
  private def isSwitchEligible(exp0: MonoAst.Expr, rules: List[MonoAst.MatchRule])(implicit root: MonoAst.Root): Boolean = {
    // 1. Must be an enum type.
    val isEnum = exp0.tpe.typeConstructor match {
      case Some(TypeConstructor.Enum(_, _)) => true
      case _ => false
    }
    if (!isEnum) return false

    // 3. No guards allowed.
    if (rules.exists(_.guard.isDefined)) return false

    // Partition into tag rules and other rules.
    val (tagRules, otherRules) = rules.partition {
      case MonoAst.MatchRule(MonoAst.Pattern.Tag(_, _, _, _), _, _) => true
      case _ => false
    }

    // 4. At least 2 tag rules.
    if (tagRules.length < 2) return false

    // 2 & 5. All non-tag rules must be Wild or Var, at most one, and it must be the last rule.
    val allOtherValid = otherRules.forall {
      case MonoAst.MatchRule(MonoAst.Pattern.Wild(_, _), _, _) => true
      case MonoAst.MatchRule(MonoAst.Pattern.Var(_, _, _, _), _, _) => true
      case _ => false
    }
    if (!allOtherValid) return false
    if (otherRules.length > 1) return false
    if (otherRules.length == 1 && rules.last != otherRules.head) return false

    // 6. Inner patterns of each Tag must be Wild or Var.
    tagRules.forall {
      case MonoAst.MatchRule(MonoAst.Pattern.Tag(_, pats, _, _), _, _) =>
        pats.forall {
          case MonoAst.Pattern.Wild(_, _) => true
          case MonoAst.Pattern.Var(_, _, _, _) => true
          case _ => false
        }
      case _ => false
    }
  }

  /**
    * Generates a Switch expression for an eligible match on an enum.
    *
    * Given the code:
    * {{{
    * match x {
    *   case Tag1(a, b) => body1
    *   case Tag2(c)    => body2
    *   case _          => body3
    * }
    * }}}
    *
    * Generates:
    * {{{
    * let matchVar = x;
    * switch matchVar {
    *   case Tag1 => let a = untag 0 matchVar; let b = untag 1 matchVar; body1
    *   case Tag2 => let c = untag 0 matchVar; body2
    *   default   => body3
    * }
    * }}}
    */
  private def generateSwitch(exp0: MonoAst.Expr, rules: List[MonoAst.MatchRule], tpe: Type, loc: SourceLocation)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = {
    val matchVar = Symbol.freshVarSym("matchVar" + Flix.Delimiter, BoundBy.Let, loc)
    val matchExp = visitExp(exp0)
    val t = visitType(tpe)

    // Determine the enum sym from the scrutinee type.
    val enumSym = exp0.tpe.typeConstructor match {
      case Some(TypeConstructor.Enum(sym, _)) => sym
      case _ => throw InternalCompilerException("Expected enum type in switch", loc)
    }

    // Separate tag rules from the optional wildcard/var default rule.
    val (tagRules, defaultRules) = rules.partition {
      case MonoAst.MatchRule(MonoAst.Pattern.Tag(_, _, _, _), _, _) => true
      case _ => false
    }

    // Build switch cases.
    val switchCases: List[(Symbol.CaseSym, SimplifiedAst.Expr)] = tagRules.map {
      case MonoAst.MatchRule(MonoAst.Pattern.Tag(CaseSymUse(caseSym, _), pats, patTpe, patLoc), _, body) =>
        val matchVarExp = SimplifiedAst.Expr.Var(matchVar, visitType(patTpe), patLoc)
        val innerBody = visitExp(body)
        // Generate let-bindings for inner patterns (Untag operations), built right-to-left.
        val caseBody = pats.zipWithIndex.foldRight(innerBody) {
          case ((MonoAst.Pattern.Wild(_, _), _), acc) => acc
          case ((MonoAst.Pattern.Var(sym, varTpe, _, varLoc), idx), acc) =>
            val untagExp = SimplifiedAst.Expr.ApplyAtomic(
              AtomicOp.Untag(caseSym, idx),
              List(matchVarExp),
              visitType(varTpe),
              Purity.Pure,
              varLoc
            )
            SimplifiedAst.Expr.Let(sym, untagExp, acc, t, acc.purity, varLoc)
          case _ => throw InternalCompilerException("Unexpected inner pattern in switch", loc)
        }
        (caseSym, caseBody)
      case _ => throw InternalCompilerException("Unexpected rule in switch tag rules", loc)
    }

    // Build default expression.
    val defaultExp = defaultRules match {
      case MonoAst.MatchRule(MonoAst.Pattern.Var(sym, varTpe, _, varLoc), _, body) :: Nil =>
        val vt = visitType(varTpe)
        val innerBody = visitExp(body)
        SimplifiedAst.Expr.Let(sym, SimplifiedAst.Expr.Var(matchVar, vt, varLoc), innerBody, t, innerBody.purity, varLoc)
      case MonoAst.MatchRule(MonoAst.Pattern.Wild(_, _), _, body) :: Nil =>
        visitExp(body)
      case Nil =>
        SimplifiedAst.Expr.ApplyAtomic(AtomicOp.MatchError, List.empty, t, Purity.Impure, loc)
      case _ => throw InternalCompilerException("Unexpected default pattern in switch", loc)
    }

    // Compute purity.
    val casesPurity = Purity.combineAll(switchCases.map(_._2.purity))
    val switchPurity = Purity.combine3(matchExp.purity, casesPurity, defaultExp.purity)

    // Build the Switch expression.
    val switchExpr = SimplifiedAst.Expr.Switch(
      SimplifiedAst.Expr.Var(matchVar, matchExp.tpe, loc),
      enumSym,
      switchCases,
      defaultExp,
      t,
      Purity.combine(casesPurity, defaultExp.purity),
      loc
    )

    // Wrap in let-binding for matchVar.
    SimplifiedAst.Expr.Let(matchVar, matchExp, switchExpr, t, switchPurity, loc)
  }

  /**
    * Returns `true` if all top-level patterns in `rules` are Tuple, Wild, or Var.
    */
  private def isTupleFlattenable(rules: List[MonoAst.MatchRule]): Boolean = {
    rules.forall {
      case MonoAst.MatchRule(MonoAst.Pattern.Tuple(_, _, _), _, _) => true
      case MonoAst.MatchRule(MonoAst.Pattern.Wild(_, _), _, _) => true
      case _ => false
    }
  }

  /**
    * Eliminates a pattern match on a constructed tuple by binding each element
    * directly to a variable, avoiding the intermediate tuple allocation.
    *
    * Given the code:
    * {{{
    * match (e1, e2) {
    *   case (p1, p2) => body1
    *   case _        => body2
    * }
    * }}}
    *
    * Generates:
    * {{{
    * let mv0 = e1;
    * let mv1 = e2;
    * branch {
    *   patternMatchList([p1, p2], [mv0, mv1], guard, body1, jumpto label$2)
    *   label$2: patternMatchList([], [], guard, body2, jumpto default)
    *   default: MatchError
    * }
    * }}}
    *
    * The first rule is the body of the branch. It has no label because nothing jumps to it.
    */
  private def flattenTupleMatch(elms: List[MonoAst.Expr], rules: List[MonoAst.MatchRule], tpe: Type, loc: SourceLocation)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = {
    // Create a match variable for each tuple element.
    val matchVars = elms.map(_ => Symbol.freshVarSym("matchVar" + Flix.Delimiter, BoundBy.Let, loc))
    val matchExps = elms.map(visitExp)

    val t = visitType(tpe)

    // Generate labels.
    val defaultLab = Symbol.freshLabel("default")
    val ruleLabels = rules.map(_ => Symbol.freshLabel("case"))
    val nextLabel = ListOps.zip(ruleLabels, ruleLabels.drop(1) ::: defaultLab :: Nil).toMap

    val jumpPurity = Purity.combineAll(rules.map(r => simplifyEffect(r.exp.eff)))

    // Create a branch for each rule.
    val branches = ListOps.zip(ruleLabels, rules).map {
      case (label, MonoAst.MatchRule(pat, guard, body)) =>
        val next = nextLabel(label)
        val success = visitExp(body)
        val failure = SimplifiedAst.Expr.JumpTo(next, t, jumpPurity, loc)

        // Flatten the top-level tuple pattern into its inner patterns.
        val innerPats = pat match {
          case MonoAst.Pattern.Tuple(pats, _, _) => pats.toList
          case MonoAst.Pattern.Wild(_, patLoc) =>
            // Expand wild into N wilds, one per element.
            elms.map(e => MonoAst.Pattern.Wild(e.tpe, patLoc))
          case _ =>
            throw InternalCompilerException("Unexpected pattern in flattenTupleMatch", loc)
        }

        (label, patternMatchList(innerPats, matchVars, guard.getOrElse(MonoAst.Expr.Cst(Constant.Bool(true), Type.Bool, SourceLocation.Unknown)), success, failure))
    }

    // Error branch.
    val errorExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.MatchError, List.empty, t, Purity.Impure, loc)
    val errorBranch = (defaultLab, errorExp)

    // The first rule is the body of the branch.
    val (_, entry) = branches.head
    val branchPurity = Purity.combineAll(branches.map { case (_, exp) => exp.purity })
    val branch = SimplifiedAst.Expr.Branch(entry, branches.tail.toMap + errorBranch, t, branchPurity, loc)

    // Wrap in let-bindings for each match variable: let mv0 = e1; let mv1 = e2; ... branch
    val bodyPurity = Purity.combine(Purity.combineAll(matchExps.map(_.purity)), branch.purity)
    matchVars.zip(matchExps).foldRight(branch: SimplifiedAst.Expr) {
      case ((sym, exp), acc) =>
        SimplifiedAst.Expr.Let(sym, exp, acc, t, bodyPurity, loc)
    }
  }

  /**
    * Returns `Some(columnIndex)` if there is a switch-eligible enum column among the
    * flattened tuple patterns in `rules`. Returns `None` otherwise.
    *
    * A column is switch-eligible when:
    * 1. The element type at that position is an enum.
    * 2. Every Tuple pattern has a Tag at that position (with only Wild/Var inner patterns).
    * 3. No guards on any rule.
    * 4. At least 2 distinct tags in the column.
    * Wild rules at the end are allowed (they become the default).
    */
  private def findSwitchColumn(elms: List[MonoAst.Expr], rules: List[MonoAst.MatchRule])(implicit root: MonoAst.Root): Option[Int] = {
    // No guards allowed.
    if (rules.exists(_.guard.isDefined)) return None

    // Separate tuple rules from wild rules.
    val (tupleRules, wildRules) = rules.partition {
      case MonoAst.MatchRule(MonoAst.Pattern.Tuple(_, _, _), _, _) => true
      case _ => false
    }

    // Need at least 2 tuple rules for a switch to be worthwhile.
    if (tupleRules.length < 2) return None

    // Check each column.
    elms.indices.find { i =>
      // Column must be an enum type.
      val isEnum = elms(i).tpe.typeConstructor match {
        case Some(TypeConstructor.Enum(_, _)) => true
        case _ => false
      }
      if (!isEnum) false
      else {
        // Every tuple rule must have a Tag at this position with only Wild/Var inner patterns.
        val allTags = tupleRules.forall {
          case MonoAst.MatchRule(MonoAst.Pattern.Tuple(pats, _, _), _, _) =>
            pats.toList(i) match {
              case MonoAst.Pattern.Tag(_, innerPats, _, _) =>
                innerPats.forall {
                  case MonoAst.Pattern.Wild(_, _) => true
                  case MonoAst.Pattern.Var(_, _, _, _) => true
                  case _ => false
                }
              case _ => false
            }
          case _ => false
        }
        if (!allTags) false
        else {
          // Collect all tags in this column.
          val allTagSyms = tupleRules.map {
            case MonoAst.MatchRule(MonoAst.Pattern.Tuple(pats, _, _), _, _) =>
              pats.toList(i) match {
                case MonoAst.Pattern.Tag(CaseSymUse(sym, _), _, _, _) => sym
                case _ => throw InternalCompilerException("Expected tag pattern", elms(i).loc)
              }
            case _ => throw InternalCompilerException("Expected tuple rule", elms(i).loc)
          }
          // Each tag must appear exactly once (no duplicate tags).
          val distinctTags = allTagSyms.toSet
          distinctTags.size == allTagSyms.length && distinctTags.size >= 2
        }
      }
    }
  }

  /**
    * Flattens a tuple match and generates a Switch on the enum column at position `switchCol`.
    *
    * For each distinct tag in the switch column, generates a Switch case that matches
    * the remaining columns via `patternMatchList`. Multiple rules with the same tag
    * are compiled into a Branch/JumpTo chain within that Switch case.
    */
  private def flattenTupleMatchWithSwitch(elms: List[MonoAst.Expr], rules: List[MonoAst.MatchRule], switchCol: Int, tpe: Type, loc: SourceLocation)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = {
    // Create a match variable for each tuple element.
    val matchVars = elms.map(_ => Symbol.freshVarSym("matchVar" + Flix.Delimiter, BoundBy.Let, loc))
    val matchExps = elms.map(visitExp)
    val t = visitType(tpe)

    // Extract the enum sym from the switch column type.
    val enumSym = elms(switchCol).tpe.typeConstructor match {
      case Some(TypeConstructor.Enum(sym, _)) => sym
      case _ => throw InternalCompilerException("Expected enum type in switch column", loc)
    }

    // Separate tuple rules from wild/default rules.
    val (tupleRules, defaultRules) = rules.partition {
      case MonoAst.MatchRule(MonoAst.Pattern.Tuple(_, _, _), _, _) => true
      case _ => false
    }

    // Build the overall default expression (from the wildcard rule or MatchError).
    val overallDefault = defaultRules match {
      case MonoAst.MatchRule(MonoAst.Pattern.Wild(_, _), _, body) :: Nil => visitExp(body)
      case Nil => SimplifiedAst.Expr.ApplyAtomic(AtomicOp.MatchError, List.empty, t, Purity.Impure, loc)
      case _ => throw InternalCompilerException("Unexpected default pattern in flattenTupleMatchWithSwitch", loc)
    }

    // Group tuple rules by their tag in the switch column, preserving rule order.
    val tagGroups: List[(Symbol.CaseSym, List[MonoAst.MatchRule])] = {
      val grouped = scala.collection.mutable.LinkedHashMap.empty[Symbol.CaseSym, List[MonoAst.MatchRule]]
      tupleRules.foreach { rule =>
        val caseSym = rule match {
          case MonoAst.MatchRule(MonoAst.Pattern.Tuple(pats, _, _), _, _) =>
            pats.toList(switchCol) match {
              case MonoAst.Pattern.Tag(CaseSymUse(sym, _), _, _, _) => sym
              case _ => throw InternalCompilerException("Expected tag in switch column", loc)
            }
          case _ => throw InternalCompilerException("Expected tuple rule", loc)
        }
        grouped.updateWith(caseSym) {
          case Some(existing) => Some(existing :+ rule)
          case None => Some(List(rule))
        }
      }
      grouped.toList
    }

    val jumpPurity = Purity.combineAll(rules.map(r => simplifyEffect(r.exp.eff)))
    val switchVar = matchVars(switchCol)

    // Build a Switch case for each tag group.
    val switchCases: List[(Symbol.CaseSym, SimplifiedAst.Expr)] = tagGroups.map { case (caseSym, groupRules) =>
      // For each rule in this group, extract the tag's inner patterns (untag bindings)
      // and the remaining non-switch-column patterns.
      val tagPatTpe = groupRules.head match {
        case MonoAst.MatchRule(MonoAst.Pattern.Tuple(pats, _, _), _, _) =>
          pats.toList(switchCol) match {
            case MonoAst.Pattern.Tag(_, _, patTpe, _) => patTpe
            case _ => throw InternalCompilerException("Expected tag", loc)
          }
        case _ => throw InternalCompilerException("Expected tuple rule", loc)
      }
      val switchVarExp = SimplifiedAst.Expr.Var(switchVar, visitType(tagPatTpe), loc)

      if (groupRules.length == 1) {
        // Single rule for this tag — compile directly.
        val MonoAst.MatchRule(MonoAst.Pattern.Tuple(pats, _, _), guard, body) = groupRules.head: @unchecked
        val tagPat = pats.toList(switchCol).asInstanceOf[MonoAst.Pattern.Tag]
        val remainingPats = pats.toList.zipWithIndex.filter(_._2 != switchCol).map(_._1)
        val remainingVars = matchVars.zipWithIndex.filter(_._2 != switchCol).map(_._1)

        val success = visitExp(body)
        val failure = overallDefault

        // Build untag let-bindings for the tag's inner patterns.
        val guardExpr = guard.getOrElse(MonoAst.Expr.Cst(Constant.Bool(true), Type.Bool, SourceLocation.Unknown))
        val matchBody = patternMatchList(remainingPats, remainingVars, guardExpr, success, failure)
        val caseBody = tagPat.pats.zipWithIndex.foldRight(matchBody) {
          case ((MonoAst.Pattern.Wild(_, _), _), acc) => acc
          case ((MonoAst.Pattern.Var(sym, varTpe, _, varLoc), idx), acc) =>
            val untagExp = SimplifiedAst.Expr.ApplyAtomic(
              AtomicOp.Untag(caseSym, idx), List(switchVarExp),
              visitType(varTpe), Purity.Pure, varLoc)
            SimplifiedAst.Expr.Let(sym, untagExp, acc, t, acc.purity, varLoc)
          case _ => throw InternalCompilerException("Unexpected inner pattern in switch", loc)
        }
        (caseSym, caseBody)
      } else {
        // Multiple rules for this tag — generate a Branch/JumpTo mini-match.
        val defaultLab = Symbol.freshLabel("default")
        val ruleLabels = groupRules.map(_ => Symbol.freshLabel("case"))
        val nextLabel = ListOps.zip(ruleLabels, ruleLabels.drop(1) ::: defaultLab :: Nil).toMap

        val branches = ListOps.zip(ruleLabels, groupRules).map {
          case (label, MonoAst.MatchRule(MonoAst.Pattern.Tuple(pats, _, _), guard, body)) =>
            val tagPat = pats.toList(switchCol).asInstanceOf[MonoAst.Pattern.Tag]
            val remainingPats = pats.toList.zipWithIndex.filter(_._2 != switchCol).map(_._1)
            val remainingVars = matchVars.zipWithIndex.filter(_._2 != switchCol).map(_._1)

            val success = visitExp(body)
            val next = nextLabel(label)
            val failure = SimplifiedAst.Expr.JumpTo(next, t, jumpPurity, loc)

            val guardExpr = guard.getOrElse(MonoAst.Expr.Cst(Constant.Bool(true), Type.Bool, SourceLocation.Unknown))
            val matchBody = patternMatchList(remainingPats, remainingVars, guardExpr, success, failure)
            val branchBody = tagPat.pats.zipWithIndex.foldRight(matchBody) {
              case ((MonoAst.Pattern.Wild(_, _), _), acc) => acc
              case ((MonoAst.Pattern.Var(sym, varTpe, _, varLoc), idx), acc) =>
                val untagExp = SimplifiedAst.Expr.ApplyAtomic(
                  AtomicOp.Untag(caseSym, idx), List(switchVarExp),
                  visitType(varTpe), Purity.Pure, varLoc)
                SimplifiedAst.Expr.Let(sym, untagExp, acc, t, acc.purity, varLoc)
              case _ => throw InternalCompilerException("Unexpected inner pattern in switch", loc)
            }
            (label, branchBody)
          case _ => throw InternalCompilerException("Expected tuple rule", loc)
        }

        val errorBranch = (defaultLab, overallDefault)
        // The first rule is the body of the branch.
        val (_, entry) = branches.head
        val branchPurity = Purity.combineAll(branches.map { case (_, exp) => exp.purity })
        val caseBody = SimplifiedAst.Expr.Branch(entry, branches.tail.toMap + errorBranch, t, branchPurity, loc)
        (caseSym, caseBody)
      }
    }

    // Compute purity.
    val casesPurity = Purity.combineAll(switchCases.map(_._2.purity))
    val switchPurity = Purity.combine(casesPurity, overallDefault.purity)

    // Build the Switch expression.
    val switchExpr = SimplifiedAst.Expr.Switch(
      SimplifiedAst.Expr.Var(switchVar, matchExps(switchCol).tpe, loc),
      enumSym,
      switchCases,
      overallDefault,
      t,
      switchPurity,
      loc
    )

    // Wrap in let-bindings for each match variable.
    val allPurity = Purity.combine(Purity.combineAll(matchExps.map(_.purity)), switchPurity)
    matchVars.zip(matchExps).foldRight(switchExpr: SimplifiedAst.Expr) {
      case ((sym, exp), acc) =>
        SimplifiedAst.Expr.Let(sym, exp, acc, t, allPurity, loc)
    }
  }

  /**
    * Returns an expression that matches the given list of patterns `xs` against the given list of variables `ys`.
    *
    * Checks the `guard` when all patterns have been matched.
    *
    * Evaluates `succ` on success and `fail` otherwise.
    */
  private def patternMatchList(xs: List[MonoAst.Pattern], ys: List[Symbol.VarSym], guard: MonoAst.Expr, succ: SimplifiedAst.Expr, fail: SimplifiedAst.Expr)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr =
    ((xs, ys): @unchecked) match {
      /**
        * There are no more patterns and variables to match.
        *
        * The pattern was match successfully. Test the guard.
        */
      case (Nil, Nil) =>
        val g = visitExp(guard)
        // Only produce IfThenElse if g is non-trivial
        g match {
          case SimplifiedAst.Expr.Cst(Constant.Bool(true), _, _) => succ
          case SimplifiedAst.Expr.Cst(Constant.Bool(false), _, _) => fail
          case e => SimplifiedAst.Expr.IfThenElse(e, succ, fail, succ.tpe, g.purity, g.loc)
        }

      /**
        * Matching a wildcard is guaranteed to succeed.
        *
        * We proceed by recursion on the remaining patterns and variables.
        */
      case (MonoAst.Pattern.Wild(_, _) :: ps, _ :: vs) =>
        patternMatchList(ps, vs, guard, succ, fail)

      /**
        * Matching a variable is guaranteed to succeed.
        *
        * We proceed by constructing a let-binding that binds the value
        * of the match variable `ident` to the variable `v`.
        * The body of the let-binding is computed by recursion on the
        * remaining patterns and variables.
        */
      case (MonoAst.Pattern.Var(sym, tpe, _, loc) :: ps, v :: vs) =>
        val t = visitType(tpe)
        val exp = patternMatchList(ps, vs, guard, succ, fail)
        SimplifiedAst.Expr.Let(sym, SimplifiedAst.Expr.Var(v, t, loc), exp, succ.tpe, exp.purity, loc)

      /**
        * Matching a literal may succeed or fail.
        *
        * We generate a binary expression testing whether the literal `lit`
        * matches the variable `v` and then we generate an if-then-else
        * expression where the consequent expression is determined by
        * recursion on the remaining patterns and variables and the
        * alternative expression is `fail`.
        */
      case (lit :: ps, v :: vs) if isPatLiteral(lit) =>
        val exp = patternMatchList(ps, vs, guard, succ, fail)
        val t = visitType(lit.tpe)
        val cond = mkEqual(pat2exp(lit), SimplifiedAst.Expr.Var(v, t, lit.loc), lit.loc)
        val purity = Purity.combine3(cond.purity, exp.purity, fail.purity)
        SimplifiedAst.Expr.IfThenElse(cond, exp, fail, succ.tpe, purity, lit.loc)

      /**
        * Matching a tag may succeed or fail.
        *
        * We generate a binary expression testing whether the tag name `tag`
        * matches the tag extracted from the variable `v` and then we generate
        * an if-then-else expression where the consequent expression is determined
        * by recursion on the remaining patterns and variables together with the
        * nested pattern of the tag added in front and new fresh variables holding
        * the values of the tag.
        *
        * Simple Example:
        * {{{
        * match x {
        *   ...
        *   case Foo(y, z) => exp
        *   ...
        * }
        * }}}
        *
        * becomes
        *
        * {{{
        *   if (x is Foo) {
        *     let y = untag 0 x;
        *     let z = untag 1 x;
        *     exp
        *   } else {
        *     ...
        *   }
        * }}}
        */
      case (MonoAst.Pattern.Tag(CaseSymUse(sym, _), pats, tpe, loc) :: ps, v :: vs) =>
        val varExp = SimplifiedAst.Expr.Var(v, visitType(tpe), loc)
        val cond = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Is(sym), List(varExp), SimpleType.Bool, Purity.Pure, loc)
        val freshVars = pats.map(_ => Symbol.freshVarSym("innerTag" + Flix.Delimiter, BoundBy.Let, loc))
        val zero = patternMatchList(pats ::: ps, freshVars ::: vs, guard, succ, fail)
        val consequent = ListOps.zip(pats, freshVars).zipWithIndex.foldRight(zero) {
          case (((pat, name), idx), exp) =>
            val varExp = SimplifiedAst.Expr.Var(v, visitType(tpe), loc)
            val indexExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Untag(sym, idx), List(varExp), visitType(pat.tpe), Purity.Pure, loc)
            SimplifiedAst.Expr.Let(name, indexExp, exp, succ.tpe, exp.purity, loc)
        }
        val purity2 = Purity.combine3(cond.purity, consequent.purity, fail.purity)
        SimplifiedAst.Expr.IfThenElse(cond, consequent, fail, succ.tpe, purity2, loc)

      /**
        * Matching a tuple may succeed or fail.
        *
        * We generate a fresh variable and let-binding for each component of the
        * tuple and then we recurse on the nested patterns and freshly generated
        * variables.
        */
      case (MonoAst.Pattern.Tuple(elms, tpe, loc) :: ps, v :: vs) =>
        val freshVars = elms.map(_ => Symbol.freshVarSym("innerElm" + Flix.Delimiter, BoundBy.Let, loc))
        val zero = patternMatchList(elms.toList ::: ps, freshVars.toList ::: vs, guard, succ, fail)
        elms.zip(freshVars).zipWithIndex.foldRight(zero) {
          case (((pat, name), idx), exp) =>
            val varExp = SimplifiedAst.Expr.Var(v, visitType(tpe), loc)
            val indexExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.Index(idx), List(varExp), visitType(pat.tpe), Purity.Pure, loc)
            SimplifiedAst.Expr.Let(name, indexExp, exp, succ.tpe, exp.purity, loc)
        }

      /**
        * Matching a record may succeed or fail.
        *
        * We generate a fresh variable and let-binding for each component of the
        * record (label or extension) and then we recurse on the nested patterns
        * and freshly generated variables.
        */
      case (MonoAst.Pattern.Record(pats, pat, tpe, loc) :: ps, v :: vs) =>
        val freshVars = pats.map(_ => Symbol.freshVarSym("innerLabel" + Flix.Delimiter, BoundBy.Let, loc))
        val labelPats = pats.map(_.pat)
        val varExp = SimplifiedAst.Expr.Var(v, visitType(tpe), loc)
        val zero = patternMatchList(labelPats ::: ps, freshVars ::: vs, guard, succ, fail)
        // Let-binders are built in reverse, but it does not matter since binders are independent and pure
        val (one, restrictedMatchVar) = ListOps.zip(pats, freshVars).foldLeft((zero, varExp): (SimplifiedAst.Expr, SimplifiedAst.Expr)) {
          case ((exp, matchVarExp), (MonoAst.Pattern.Record.RecordLabelPattern(label, subpat, _, loc1), name)) =>
            val recordSelectExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.RecordSelect(label), List(matchVarExp), visitType(subpat.tpe), Purity.Pure, loc1)
            val restrictedMatchVarExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.RecordRestrict(label), List(matchVarExp), mkRecordRestrict(label, matchVarExp.tpe), matchVarExp.purity, loc1)
            val labelLetBinding = SimplifiedAst.Expr.Let(name, recordSelectExp, exp, succ.tpe, exp.purity, loc1)
            (labelLetBinding, restrictedMatchVarExp)
        }
        pat match {
          case MonoAst.Pattern.Var(sym, _, _, varLoc) =>
            // Extension is { ... | sym } so we generate a let-binding `let sym = matchVar`
            SimplifiedAst.Expr.Let(sym, restrictedMatchVar, one, succ.tpe, restrictedMatchVar.purity, varLoc)
          case _ =>
            // Extension is either wild or non-existent
            one
        }

      case p => throw InternalCompilerException(s"Unsupported pattern '$p'.", xs.head.loc)
    }

  private def extMatch(exp: SimplifiedAst.Expr, rules: List[MonoAst.ExtMatchRule], tpe: SimpleType, eff: Purity, loc: SourceLocation)(implicit universe: Set[Symbol.EffSym], root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = {
    //
    // exp match {
    //     case Label1(sym1, sym2)     => exp1
    //     case Label2(sym1', sym2')   => exp2
    //     case Label3(sym1'', sym2'') => exp3
    // }
    //
    // Becomes
    //
    // let ext: tagType = exp;
    // if (ext is Label1) {
    //     let sym1 = untag 0 ext;
    //     let sym2 = untag 1 ext;
    //     exp1
    // } else {
    //     if (ext is Label2) {
    //         let sym1' = untag 0 ext;
    //         let sym2' = untag 1 ext;
    //         exp2
    //     } else {
    //         if (ext is Label3) {
    //             let sym1'' = untag 0 ext;
    //             let sym2'' = untag 1 ext;
    //             exp3
    //         } else {
    //             error
    //         }
    //     }
    // }
    //

    // Build the nested if-then-else
    val tagType = exp.tpe
    val extName = Symbol.freshVarSym("ext", BoundBy.Let, exp.loc)(RegionScope.Top, flix)
    val extVar = SimplifiedAst.Expr.Var(extName, tagType, exp.loc)
    val errorExp = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.MatchError, List.empty, tpe, Purity.Impure, loc)
    val iftes = rules.foldRight(errorExp: SimplifiedAst.Expr) {
      case (MonoAst.ExtMatchRule(MonoAst.ExtPattern.Default(_), exp1, _), _) =>
        // Note: If we have a default case, there is only 1 single default case, and it is the last rule.
        // This invariant is ensured by the unreachable case check in Redunancy.
        visitExp(exp1)

      case (MonoAst.ExtMatchRule(MonoAst.ExtPattern.Tag(label, pats, _), exp1, loc1), branch2) =>
        val e1 = visitExp(exp1)
        val is = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.ExtIs(label), List(extVar), SimpleType.Bool, Purity.Pure, extVar.loc)
        val termTypes = SimpleType.findExtensibleTermTypes(label, tagType)
        // Let-bind each variable in the rule / pattern
        val branch1 = pats.zipWithIndex.foldRight(e1) {
          case ((MonoAst.ExtTagPattern.Wild(_, _), _), acc1) => acc1
          case ((MonoAst.ExtTagPattern.Var(sym, _, _, _), idx), acc1) =>
            val untag = SimplifiedAst.Expr.ApplyAtomic(AtomicOp.ExtUntag(label, idx), List(extVar), termTypes(idx), Purity.Pure, sym.loc)
            SimplifiedAst.Expr.Let(sym, untag, acc1, acc1.tpe, Purity.combine(untag.purity, acc1.purity), sym.loc)
          case ((MonoAst.ExtTagPattern.Unit(_, _), _), acc1) => acc1
        }
        SimplifiedAst.Expr.IfThenElse(is, branch1, branch2, branch1.tpe, Purity.combine(branch1.purity, branch2.purity), loc1)
    }
    SimplifiedAst.Expr.Let(extName, exp, iftes, tpe, eff, loc)
  }

  private def visitEffOp(op: MonoAst.Op)(implicit universe: Set[Symbol.EffSym]): SimplifiedAst.Op = op match {
    case MonoAst.Op(sym, MonoAst.Spec(_, ann, mod, fparams0, _, retTpe0, eff0, _), loc) =>
      val fparams = fparams0.toList.map(visitFormalParam)
      val retTpe = visitType(retTpe0)
      val eff = simplifyEffect(eff0)
      SimplifiedAst.Op(sym, ann, mod, fparams, retTpe, eff, loc)
  }

  /**
    * Simplifies `new MyStruct ...` expressions.
    *
    * Re-arrange the fields to be given in the declared order.
    * Change the order by let-binding the field and region values.
    *
    * Example (mutable struct):
    *
    * struct MyStruct[r: Region] { x: Int32, y: Int32 }
    *
    * new MyStruct @ rc { y = 21, x = 42 }
    *
    * This becomes:
    *
    * let rc$tmp = rc;<br>
    * let y$tmp = 21;<br>
    * let x$tmp = 42;<br>
    * new MyStruct @ rc$tmp { x = x$tmp, y = y$tmp }
    *
    * For immutable datastructures (`regExpOpt` is `None`) there is no region and the code would be:
    *
    * let y$tmp = 21;<br>
    * let x$tmp = 42;<br>
    * new MyStruct { x = x$tmp, y = y$tmp }
    *
    * @param regExpOpt the optional region expression.
    */
  private def visitStructNew(sym: Symbol.StructSym, givenFields: List[Symbol.StructFieldSym], regExpOpt: Option[SimplifiedAst.Expr], fieldExps: List[SimplifiedAst.Expr], tpe: Type, loc: SourceLocation)(implicit root: MonoAst.Root, flix: Flix): SimplifiedAst.Expr = {
    val synthLoc = loc.asSynthetic
    val fieldsDeclaredOrder = root.structs(sym).fields
    val fieldInitializations = ListOps.zip(givenFields, fieldExps)

    // Find types and new names.
    val freshFieldNames = givenFields.map {
      fieldSym => (fieldSym, Symbol.freshVarSym(fieldSym.name, BoundBy.Let, synthLoc))
    }.toMap
    val fieldTypes = fieldInitializations.map {
      case (fieldSym, e) => (fieldSym, e.tpe)
    }.toMap
    val freshRegName = Symbol.freshVarSym("r", BoundBy.Let, synthLoc)
    val regTypeOpt = regExpOpt.map(_.tpe)
    val freshFieldInitialization = fieldInitializations.map {
      case (fieldSym, e) => (freshFieldNames(fieldSym), e)
    }

    // Construct var expressions.
    val regVarOpt = regTypeOpt.map(regType => SimplifiedAst.Expr.Var(freshRegName, regType, synthLoc))
    val fieldVars = fieldsDeclaredOrder.map {
      field => SimplifiedAst.Expr.Var(freshFieldNames(field.sym), fieldTypes(field.sym), synthLoc)
    }

    val (exps, atomicOp) = regVarOpt match {
      case Some(regVar) => (regVar :: fieldVars, AtomicOp.StructNew(sym, Mutability.Mutable, fieldsDeclaredOrder.map(_.sym)))
      case None => (fieldVars, AtomicOp.StructNew(sym, Mutability.Immutable, fieldsDeclaredOrder.map(_.sym)))
    }

    // Construct the full expression.
    val newStructExp = SimplifiedAst.Expr.ApplyAtomic(
      atomicOp,
      exps,
      visitType(tpe),
      Purity.Pure,
      loc
    )
    val fieldBoundExp = freshFieldInitialization.foldRight(newStructExp: SimplifiedAst.Expr) {
      case ((varSym, e), acc) => SimplifiedAst.Expr.Let(varSym, e, acc, acc.tpe, Purity.combine(acc.purity, e.purity), synthLoc)
    }
    regExpOpt match {
      case Some(regExp) => SimplifiedAst.Expr.Let(freshRegName, regExp, fieldBoundExp, fieldBoundExp.tpe, Purity.combine(fieldBoundExp.purity, regExp.purity), synthLoc)
      case None => fieldBoundExp
    }
  }

  /**
    * Returns the purity of an expression.
    */
  private def simplifyEffect(eff: Type)(implicit universe: Set[Symbol.EffSym]): Purity = {
    Purity.fromType(eff)
  }

  /**
    * Performs record restriction on `tpe` by removing the first occurrence of `RecordRowExtend(label)` from `tpe`.
    *
    * @param label the label / record row to remove from `tpe`.
    * @param tpe   the record type.
    */
  private def mkRecordRestrict(label: Name.Label, tpe: SimpleType): SimpleType = {
    @tailrec
    def visit(t: SimpleType, cont: SimpleType => SimpleType): SimpleType = t match {
      case SimpleType.RecordExtend(f, _, tail) if label.name == f => cont(tail)
      case SimpleType.RecordExtend(f, tp, tail) => visit(tail, ty => cont(SimpleType.RecordExtend(f, tp, ty)))
      case ty => cont(ty)
    }

    visit(tpe, t => t)
  }
}
