/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.language.CompilationMessage
import ca.uwaterloo.flix.language.ast.shared.{Annotations, CheckedCastType, Constant, Denotation, Doc, Fixity, Modifiers, Mountpoint, PackageId, Polarity, PredicateAndArity, SolveMode, Source}
import ca.uwaterloo.flix.util.collection.Nel


object NamedAst {

  case class Root(symbols: Map[Name.NName, Map[String, List[Declaration]]],
                  instances: Map[Name.NName, Map[String, List[Declaration.Instance]]],
                  uses: Map[Name.NName, List[UseOrImport]],
                  units: Map[Source, CompilationUnit],
                  modules: Map[Symbol.ModuleSym, Declaration.Mod],
                  mounts: Map[PackageId, Map[Mountpoint, Name.NName]],
                  rootMounts: Map[Mountpoint, Name.NName],
                  mainEntryPoint: Option[Symbol.DefnSym],
                  sources: Map[Source, SourceLocation],
                  tokens: Map[Source, Array[Token]])

  case class CompilationUnit(usesAndImports: List[UseOrImport], decls: List[Declaration], loc: SourceLocation)

  sealed trait Declaration

  object Declaration {

    case class Mod(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.ModuleSym, nameLoc: SourceLocation, usesAndImports: List[UseOrImport], decls: List[Declaration], loc: SourceLocation) extends Declaration

    case class Trait(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.TraitSym, tparam: TypeParam, superTraits: List[TraitConstraint], assocs: List[Declaration.AssocTypeSig], sigs: List[Declaration.Sig], loc: SourceLocation) extends Declaration

    case class Instance(doc: Doc, ann: Annotations, mod: Modifiers, trt: Name.QName, tparams: List[TypeParam], tpe: Type, tconstrs: List[TraitConstraint], econstrs: List[EqualityConstraint], assocs: List[Declaration.AssocTypeDef], defs: List[Declaration.Def], ns: List[String], loc: SourceLocation) extends Declaration

    case class Sig(sym: Symbol.SigSym, spec: Spec, exp: Option[Expr], loc: SourceLocation) extends Declaration

    case class Def(sym: Symbol.DefnSym, spec: Spec, exp: Expr, loc: SourceLocation) extends Declaration

    case class Val(sym: Symbol.ValSym, doc: Doc, ann: Annotations, mod: Modifiers, tpe: Type, exp: Expr, loc: SourceLocation) extends Declaration

    case class Enum(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.EnumSym, tparams: List[TypeParam], derives: Derivations, cases: List[Declaration.Case], loc: SourceLocation) extends Declaration

    case class Struct(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.StructSym, tparams: List[TypeParam], fields: List[StructField], loc: SourceLocation) extends Declaration

    case class StructField(doc: Doc, mod: Modifiers, sym: Symbol.StructFieldSym, tpe: Type, loc: SourceLocation) extends Declaration

    case class RestrictableEnum(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.RestrictableEnumSym, index: TypeParam, tparams: List[TypeParam], derives: Derivations, cases: List[Declaration.RestrictableCase], loc: SourceLocation) extends Declaration

    case class TypeAlias(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.TypeAliasSym, tparams: List[TypeParam], tpe: Type, loc: SourceLocation) extends Declaration

    case class AssocTypeSig(doc: Doc, mod: Modifiers, sym: Symbol.AssocTypeSym, tparam: TypeParam, kind: Kind, tpe: Option[Type], loc: SourceLocation) extends Declaration

    case class AssocTypeDef(doc: Doc, mod: Modifiers, ident: Name.Ident, arg: Type, tpe: Type, loc: SourceLocation) extends Declaration

    case class Effect(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.EffSym, tparams: List[TypeParam], cases: Option[EffectCases], ops: List[Declaration.Op], loc: SourceLocation) extends Declaration

    /** A case of an effect family. */
    case class EffectCase(sym: Symbol.EffCaseSym, tpes: List[Type], loc: SourceLocation) extends Declaration

    /** The name `ident` of the value type of the effect family `sym`. */
    case class EffectValue(sym: Symbol.EffSym, ident: Name.Ident, loc: SourceLocation) extends Declaration

    case class Op(sym: Symbol.OpSym, spec: Spec, loc: SourceLocation) extends Declaration

    case class Case(doc: Doc, sym: Symbol.CaseSym, tpes: List[Type], loc: SourceLocation) extends Declaration

    case class RestrictableCase(sym: Symbol.RestrictableCaseSym, tpes: List[Type], loc: SourceLocation) extends Declaration
  }

  case class Spec(doc: Doc, ann: Annotations, mod: Modifiers, tparams: List[TypeParam], fparams: Nel[FormalParam], retTpe: Type, eff: Option[Type], tconstrs: List[TraitConstraint], econstrs: List[EqualityConstraint])

  sealed trait UseOrImport {
    def alias: Name.Ident

    def loc: SourceLocation
  }

  object UseOrImport {

    case class Use(pkg: Option[Name.Ident], qname: Name.QName, alias: Name.Ident, loc: SourceLocation) extends UseOrImport

    case class Import(name: Name.JavaName, alias: Name.Ident, loc: SourceLocation) extends UseOrImport
  }

  sealed trait Expr {
    def loc: SourceLocation
  }

  object Expr {

    /** An expression that constructs or inspects Flix data: tags, tuples, records, arrays, structs, vectors and lazy values. */
    sealed trait DataExpr extends Expr

    /** A Java interop expression: constructor and method invocations and field access. */
    sealed trait JvmExpr extends Expr

    /** A channel or concurrency expression. */
    sealed trait ChannelExpr extends Expr

    /** A Datalog expression: constraint sets, queries, merging and solving. */
    sealed trait FixpointExpr extends Expr

    case class Ambiguous(qname: Name.QName, loc: SourceLocation) extends Expr

    case class Open(qname: Name.QName, loc: SourceLocation) extends Expr

    case class OpenAs(qname: Name.QName, exp: Expr, loc: SourceLocation) extends Expr

    case class Hole(name: Option[Name.Ident], loc: SourceLocation) extends Expr

    case class HoleWithExp(exp: Expr, loc: SourceLocation) extends Expr

    case class Use(use: UseOrImport, exp: Expr, loc: SourceLocation) extends Expr

    case class Cst(cst: Constant, loc: SourceLocation) extends Expr

    case class Apply(exp: Expr, exps: List[Expr], loc: SourceLocation) extends Expr

    case class Lambda(fparam: FormalParam, exp: Expr, loc: SourceLocation) extends Expr

    case class Unary(sop: SemanticOp.UnaryOp, exp: Expr, loc: SourceLocation) extends Expr

    case class Binary(sop: SemanticOp.BinaryOp, exp1: Expr, exp2: Expr, loc: SourceLocation) extends Expr

    case class IfThenElse(exp1: Expr, exp2: Expr, exp3: Expr, loc: SourceLocation) extends Expr

    case class Stm(exps: List[Expr], exp: Expr, loc: SourceLocation) extends Expr

    case class Discard(exp: Expr, loc: SourceLocation) extends Expr

    case class Let(sym: Symbol.VarSym, exp1: Expr, exp2: Expr, loc: SourceLocation) extends Expr

    case class LocalDef(ann: Annotations, sym: Symbol.VarSym, fparams: Nel[FormalParam], exp1: Expr, exp2: Expr, loc: SourceLocation) extends Expr

    case class Region(sym: Symbol.VarSym, regSym: Symbol.RegionSym, exp: Expr, loc: SourceLocation) extends Expr

    case class Match(exp: Expr, rules: List[MatchRule], loc: SourceLocation) extends Expr

    case class RestrictableChoose(star: Boolean, exp: Expr, rules: List[RestrictableChooseRule], loc: SourceLocation) extends Expr

    case class ExtMatch(exp: Expr, rules: List[ExtMatchRule], loc: SourceLocation) extends Expr

    case class ExtTag(label: Name.Label, exps: List[Expr], loc: SourceLocation) extends DataExpr

    case class Tuple(exps: List[Expr], loc: SourceLocation) extends DataExpr

    case class RecordSelect(exp: Expr, label: Name.Label, loc: SourceLocation) extends DataExpr

    case class RecordExtend(label: Name.Label, exp1: Expr, exp2: Expr, loc: SourceLocation) extends DataExpr

    case class RecordRestrict(label: Name.Label, exp: Expr, loc: SourceLocation) extends DataExpr

    case class ArrayLit(exps: List[Expr], exp: Expr, loc: SourceLocation) extends DataExpr

    case class ArrayNew(exp1: Expr, exp2: Expr, exp3: Expr, loc: SourceLocation) extends DataExpr

    case class ArrayLoad(exp1: Expr, exp2: Expr, loc: SourceLocation) extends DataExpr

    case class ArrayStore(exp1: Expr, exp2: Expr, exp3: Expr, loc: SourceLocation) extends DataExpr

    case class ArrayLength(exp: Expr, loc: SourceLocation) extends DataExpr

    case class ArraySlice(exp1: Expr, exp2: Expr, exp3: Expr, exp4: Expr, loc: SourceLocation) extends DataExpr

    case class StructGet(exp: Expr, name: Name.Label, loc: SourceLocation) extends DataExpr

    case class StructPut(exp1: Expr, name: Name.Label, exp2: Expr, loc: SourceLocation) extends DataExpr

    case class VectorLit(exps: List[Expr], loc: SourceLocation) extends DataExpr

    case class VectorLoad(exp1: Expr, exp2: Expr, loc: SourceLocation) extends DataExpr

    case class VectorLength(exp: Expr, loc: SourceLocation) extends DataExpr

    case class Lazy(exp: Expr, loc: SourceLocation) extends DataExpr

    case class Force(exp: Expr, loc: SourceLocation) extends DataExpr

    case class Ascribe(exp: Expr, expectedType: Option[Type], expectedEff: Option[Type], loc: SourceLocation) extends Expr

    case class InstanceOf(exp: Expr, className: Name.Ident, loc: SourceLocation) extends Expr

    case class CheckedCast(cast: CheckedCastType, exp: Expr, loc: SourceLocation) extends Expr

    case class UncheckedCast(exp: Expr, declaredType: Option[Type], declaredEff: Option[Type], loc: SourceLocation) extends Expr

    case class Unsafe(exp: Expr, eff: Type, asEff: Option[Type], loc: SourceLocation) extends Expr


    case class TryCatch(exp: Expr, rules: List[CatchRule], loc: SourceLocation) extends Expr

    case class Throw(exp: Expr, loc: SourceLocation) extends Expr

    case class Handler(qname: Name.QName, rules: List[HandlerRule], loc: SourceLocation) extends Expr

    case class RunWith(exp1: Expr, exp2: Expr, loc: SourceLocation) extends Expr

    case class Intercept(exp: Expr, eff: Name.QName, rules: List[InterceptRule], loc: SourceLocation) extends Expr

    case class InvokeConstructor(clazzName: Name.Ident, exps: List[Expr], loc: SourceLocation) extends JvmExpr

    case class InvokeSuperConstructor(exps: List[Expr], loc: SourceLocation) extends JvmExpr

    case class InvokeMethod(exp: Expr, methodName: Name.Ident, exps: List[Expr], loc: SourceLocation) extends JvmExpr

    case class InvokeSuperMethod(methodName: Name.Ident, exps: List[Expr], loc: SourceLocation) extends JvmExpr

    case class GetField(exp: Expr, fieldName: Name.Ident, loc: SourceLocation) extends JvmExpr

    case class AmbiguousNew(tpe: Type, region: Option[Expr], fields: List[(Name.Label, Expr)], constructors: List[JvmConstructor], methods: List[JvmMethod], loc: SourceLocation) extends Expr

    case class NewChannel(exp: Expr, loc: SourceLocation) extends ChannelExpr

    case class GetChannel(exp: Expr, loc: SourceLocation) extends ChannelExpr

    case class PutChannel(exp1: Expr, exp2: Expr, loc: SourceLocation) extends ChannelExpr

    case class SelectChannel(rules: List[SelectChannelRule], default: Option[Expr], loc: SourceLocation) extends ChannelExpr

    case class Spawn(exp1: Expr, exp2: Expr, loc: SourceLocation) extends ChannelExpr

    case class ParYield(frags: List[ParYieldFragment], exp: Expr, loc: SourceLocation) extends ChannelExpr

    case class FixpointConstraintSet(cs: List[Constraint], loc: SourceLocation) extends FixpointExpr

    case class FixpointLambda(pparams: List[PredicateParam], exp: Expr, loc: SourceLocation) extends FixpointExpr

    case class FixpointMerge(exp1: Expr, exp2: Expr, loc: SourceLocation) extends FixpointExpr

    case class FixpointQueryWithProvenance(exps: List[Expr], select: Predicate.Head, withh: List[Name.Pred], loc: SourceLocation) extends FixpointExpr

    case class FixpointQueryWithSelect(exps: List[Expr], queryExp: Expr, selects: List[Expr], from: List[Predicate.Body], where: List[Expr], pred: Name.Pred, loc: SourceLocation) extends FixpointExpr

    case class FixpointSolveWithProject(exps: List[Expr], optPreds: Option[List[Name.Pred]], mode: SolveMode, loc: SourceLocation) extends FixpointExpr

    case class FixpointInjectInto(exps: List[Expr], predsAndArities: List[PredicateAndArity], loc: SourceLocation) extends FixpointExpr

    case class Error(m: CompilationMessage) extends Expr {
      override def loc: SourceLocation = m.loc
    }

  }

  sealed trait Pattern {
    def loc: SourceLocation
  }

  object Pattern {

    case class Wild(loc: SourceLocation) extends Pattern

    case class Var(sym: Symbol.VarSym, loc: SourceLocation) extends Pattern

    case class Cst(cst: Constant, loc: SourceLocation) extends Pattern

    case class Tag(qname: Name.QName, pats: List[Pattern], loc: SourceLocation) extends Pattern

    case class Tuple(pats: Nel[Pattern], loc: SourceLocation) extends Pattern

    case class Record(pats: List[Record.RecordLabelPattern], pat: Pattern, loc: SourceLocation) extends Pattern

    case class Error(loc: SourceLocation) extends Pattern

    object Record {
      case class RecordLabelPattern(label: Name.Label, pat: Pattern, loc: SourceLocation)
    }

  }

  sealed trait RestrictableChoosePattern

  object RestrictableChoosePattern {

    sealed trait VarOrWild

    case class Wild(loc: SourceLocation) extends VarOrWild

    case class Var(sym: Symbol.VarSym, loc: SourceLocation) extends VarOrWild

    case class Tag(qname: Name.QName, pats: List[VarOrWild], loc: SourceLocation) extends RestrictableChoosePattern

    case class Error(loc: SourceLocation) extends VarOrWild with RestrictableChoosePattern

  }

  sealed trait ExtPattern {
    def loc: SourceLocation
  }

  object ExtPattern {

    case class Default(loc: SourceLocation) extends ExtPattern

    case class Tag(label: Name.Label, pats: List[ExtTagPattern], loc: SourceLocation) extends ExtPattern

    case class Error(loc: SourceLocation) extends ExtPattern

  }

  sealed trait ExtTagPattern {
    def loc: SourceLocation
  }

  object ExtTagPattern {

    case class Wild(loc: SourceLocation) extends ExtTagPattern

    case class Var(sym: Symbol.VarSym, loc: SourceLocation) extends ExtTagPattern

    case class Unit(loc: SourceLocation) extends ExtTagPattern

    case class Error(loc: SourceLocation) extends ExtTagPattern

  }

  sealed trait Predicate

  object Predicate {

    sealed trait Head extends Predicate

    object Head {

      case class Atom(pred: Name.Pred, den: Denotation, terms: List[Expr], loc: SourceLocation) extends Predicate.Head

    }

    sealed trait Body extends Predicate

    object Body {

      case class Atom(pred: Name.Pred, den: Denotation, polarity: Polarity, fixity: Fixity, terms: List[Pattern], loc: SourceLocation) extends Predicate.Body

      case class Functional(idents: List[Name.Ident], exp: Expr, loc: SourceLocation) extends Predicate.Body

      case class Guard(exp: Expr, loc: SourceLocation) extends Predicate.Body

    }

  }

  sealed trait Type {
    val loc: SourceLocation
  }

  object Type {

    case class Var(ident: Name.Ident, loc: SourceLocation) extends Type

    case class Ambiguous(name: Name.QName, loc: SourceLocation) extends Type

    case class Unit(loc: SourceLocation) extends Type

    case class Tuple(tpes: Nel[Type], loc: SourceLocation) extends Type

    case class RecordRowEmpty(loc: SourceLocation) extends Type

    case class RecordRowExtend(label: Name.Label, tpe: Type, rest: Type, loc: SourceLocation) extends Type

    case class Record(row: Type, loc: SourceLocation) extends Type

    case class SchemaRowEmpty(loc: SourceLocation) extends Type

    case class SchemaRowExtendWithAlias(qname: Name.QName, targs: List[Type], rest: Type, loc: SourceLocation) extends Type

    case class SchemaRowExtendWithTypes(ident: Name.Ident, den: Denotation, tpes: List[Type], rest: Type, loc: SourceLocation) extends Type

    case class Schema(row: Type, loc: SourceLocation) extends Type

    case class Extensible(row: Type, loc: SourceLocation) extends Type

    case class Arrow(tparams: List[Type], eff: Option[Type], tresult: Type, loc: SourceLocation) extends Type

    case class Apply(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class True(loc: SourceLocation) extends Type

    case class False(loc: SourceLocation) extends Type

    case class Not(tpe: Type, loc: SourceLocation) extends Type

    case class And(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class Or(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class Complement(tpe: Type, loc: SourceLocation) extends Type

    case class Union(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class Intersection(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class Difference(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class Pure(loc: SourceLocation) extends Type

    case class CaseSet(cases: List[Name.QName], loc: SourceLocation) extends Type

    case class CaseUnion(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class CaseIntersection(tpe1: Type, tpe2: Type, loc: SourceLocation) extends Type

    case class CaseComplement(tpe: Type, loc: SourceLocation) extends Type

    case class Ascribe(tpe: Type, kind: Kind, loc: SourceLocation) extends Type

    case class Error(loc: SourceLocation) extends Type

  }

  sealed trait Kind

  object Kind {
    case class Ambiguous(qname: Name.QName, loc: SourceLocation) extends Kind

    case class Arrow(k1: Kind, k2: Kind, loc: SourceLocation) extends Kind
  }

  case class Constraint(cparams: List[ConstraintParam], head: Predicate.Head, body: List[Predicate.Body], loc: SourceLocation)

  case class ConstraintParam(sym: Symbol.VarSym, loc: SourceLocation)

  case class FormalParam(sym: Symbol.VarSym, tpe: Option[Type], loc: SourceLocation)

  sealed trait PredicateParam

  object PredicateParam {

    case class PredicateParamUntyped(pred: Name.Pred, loc: SourceLocation) extends PredicateParam

    case class PredicateParamWithType(pred: Name.Pred, den: Denotation, tpes: List[Type], loc: SourceLocation) extends PredicateParam

  }

  case class JvmConstructor(exp: Expr, tpe: Type, eff: Option[Type], loc: SourceLocation)

  case class JvmAnnotation(name: Name.Ident, loc: SourceLocation)

  case class JvmMethod(ann: List[JvmAnnotation], ident: Name.Ident, fparams: Nel[FormalParam], exp: Expr, tpe: Type, eff: Option[Type], loc: SourceLocation)

  case class CatchRule(sym: Symbol.VarSym, className: Name.Ident, exp: Expr, loc: SourceLocation)

  case class HandlerRule(op: Name.Ident, fparams: Nel[FormalParam], exp: Expr, loc: SourceLocation)

  /** The cases of an effect family, declared by the nested enum `ident`. */
  case class EffectCases(ident: Name.Ident, cases: List[Declaration.EffectCase], loc: SourceLocation)

  /** A clause of an `intercept` expression. A binder that is `None` is a wildcard. */
  case class InterceptRule(pat: InterceptPattern, resumption: Option[Symbol.VarSym], exp: Expr, loc: SourceLocation)

  sealed trait InterceptPattern

  object InterceptPattern {

    case class Case(alias: Option[Symbol.VarSym], qname: Name.QName, pats: List[Option[Symbol.VarSym]], loc: SourceLocation) extends InterceptPattern

    case class Wild(alias: Option[Symbol.VarSym], loc: SourceLocation) extends InterceptPattern

  }

  case class RestrictableChooseRule(pat: RestrictableChoosePattern, exp: Expr)

  case class MatchRule(pat: Pattern, guard: Option[Expr], exp: Expr, loc: SourceLocation)

  case class ExtMatchRule(pat: ExtPattern, exp: Expr, loc: SourceLocation)

  case class SelectChannelRule(sym: Symbol.VarSym, chan: Expr, exp: Expr, loc: SourceLocation)

  sealed trait TypeParam {
    def name: Name.Ident

    def sym: Symbol.UnkindedTypeVarSym

    def loc: SourceLocation
  }

  object TypeParam {

    case class Kinded(name: Name.Ident, sym: Symbol.UnkindedTypeVarSym, kind: Kind, loc: SourceLocation) extends TypeParam

    case class Unkinded(name: Name.Ident, sym: Symbol.UnkindedTypeVarSym, loc: SourceLocation) extends TypeParam

    case class Implicit(name: Name.Ident, sym: Symbol.UnkindedTypeVarSym, loc: SourceLocation) extends TypeParam

  }

  case class TraitConstraint(trt: Name.QName, tpe: Type, loc: SourceLocation)

  case class EqualityConstraint(qname: Name.QName, tpe1: Type, tpe2: Type, loc: SourceLocation)

  case class ParYieldFragment(pat: Pattern, exp: Expr, loc: SourceLocation)

  case class Derivations(traits: List[Name.QName], loc: SourceLocation)

}
