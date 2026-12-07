/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.language.CompilationMessage
import ca.uwaterloo.flix.language.ast.jvm.{JavaField, JavaMethod}
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.shared.SymUse.*
import ca.uwaterloo.flix.language.phase.unification.{EqualityEnv, TraitEnv}
import ca.uwaterloo.flix.util.collection.{ListMap, Nel}

import java.lang.constant.ClassDesc

object TypedAst {

  val empty: Root = Root(Map.empty, Map.empty, ListMap.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, ListMap.empty, None, Set.empty, List.empty,Map.empty, TraitEnv.empty, EqualityEnv.empty, LabelledPrecedenceGraph.empty, DependencyGraph.empty, Map.empty)

  case class Root(modules: Map[Symbol.ModuleSym, Mod],
                  traits: Map[Symbol.TraitSym, Trait],
                  instances: ListMap[Symbol.TraitSym, Instance],
                  sigs: Map[Symbol.SigSym, Sig],
                  defs: Map[Symbol.DefnSym, Def],
                  vals: Map[Symbol.ValSym, Val],
                  enums: Map[Symbol.EnumSym, Enum],
                  structs: Map[Symbol.StructSym, Struct],
                  restrictableEnums: Map[Symbol.RestrictableEnumSym, RestrictableEnum],
                  effects: Map[Symbol.EffSym, Effect],
                  typeAliases: Map[Symbol.TypeAliasSym, TypeAlias],
                  uses: ListMap[Symbol.ModuleSym, UseOrImport],
                  mainEntryPoint: Option[Symbol.DefnSym],
                  entryPoints: Set[Symbol.DefnSym],
                  defaultHandlers: List[DefaultHandler],
                  sources: Map[Source, SourceLocation],
                  traitEnv: TraitEnv,
                  eqEnv: EqualityEnv,
                  precedenceGraph: LabelledPrecedenceGraph,
                  dependencyGraph: DependencyGraph,
                  tokens: Map[Source, Array[Token]]) {

    /** `true` if the program declares an effect family, i.e. an effect with cases. */
    val hasEffectFamilies: Boolean = effects.keysIterator.exists(_.isFamily)
  }

  sealed trait Decl {
    val ann: Annotations
    val mod: Modifiers
  }

  case class Mod(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.ModuleSym, children: List[Symbol], loc: SourceLocation) extends Decl

  case class Trait(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.TraitSym, tparam: TypeParam, superTraits: List[TraitConstraint], assocs: List[AssocTypeSig], sigs: List[Sig], loc: SourceLocation) extends Decl

  case class Instance(doc: Doc, ann: Annotations, mod: Modifiers, trt: TraitSymUse, tparams: List[TypeParam], tpe: Type, tconstrs: List[TraitConstraint], econstrs: List[EqualityConstraint], assocs: List[AssocTypeDef], defs: List[Def], ns: Name.NName, loc: SourceLocation) extends Sourceable with Decl {
    override def src: Source = loc.source
  }

  case class Sig(sym: Symbol.SigSym, spec: Spec, exp: Option[Expr], loc: SourceLocation)

  case class Def(sym: Symbol.DefnSym, spec: Spec, exp: Expr, loc: SourceLocation)

  case class Val(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.ValSym, tpe: Type, exp: Expr, loc: SourceLocation) extends Decl

  case class Spec(doc: Doc, ann: Annotations, mod: Modifiers, tparams: List[TypeParam], fparams: Nel[FormalParam], declaredScheme: Scheme, retTpe: Type, eff: Type, tconstrs: List[TraitConstraint], econstrs: List[EqualityConstraint]) extends Decl

  case class Enum(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.EnumSym, tparams: List[TypeParam], derives: Derivations, cases: Map[Symbol.CaseSym, Case], loc: SourceLocation) extends Decl

  case class Struct(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.StructSym, tparams: List[TypeParam], sc: Scheme, fields: Map[Symbol.StructFieldSym, StructField], loc: SourceLocation) extends Decl

  case class RestrictableEnum(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.RestrictableEnumSym, index: TypeParam, tparams: List[TypeParam], derives: Derivations, cases: Map[Symbol.RestrictableCaseSym, RestrictableCase], loc: SourceLocation) extends Decl

  case class TypeAlias(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.TypeAliasSym, tparams: List[TypeParam], tpe: Type, loc: SourceLocation) extends Decl

  // TODO ASSOC-TYPES can probably be combined with KindedAst.AssocTypeSig
  case class AssocTypeSig(doc: Doc, mod: Modifiers, sym: Symbol.AssocTypeSym, tparam: TypeParam, kind: Kind, tpe: Option[Type], loc: SourceLocation)

  // TODO ASSOC-TYPES can probably be combined with KindedAst.AssocTypeSig
  case class AssocTypeDef(doc: Doc, mod: Modifiers, symUse: AssocTypeSymUse, arg: Type, tpe: Type, loc: SourceLocation)

  case class Effect(doc: Doc, ann: Annotations, mod: Modifiers, sym: Symbol.EffSym, tparams: List[TypeParam], cases: List[EffectCase], ops: List[Op], loc: SourceLocation) extends Decl

  /** A case of an effect family, with the types of its payload. */
  case class EffectCase(sym: Symbol.EffCaseSym, tpes: List[Type], loc: SourceLocation)

  case class Op(sym: Symbol.OpSym, spec: Spec, loc: SourceLocation)

  sealed trait Expr extends Product {
    def tpe: Type

    def eff: Type

    def loc: SourceLocation
  }

  object Expr {

    /** An application of a closure, def, local def, effect operation or signature. Every case carries its position. */
    sealed trait ApplyExpr extends Expr {
      def pos: ApplyPosition
    }

    /** An expression that constructs or inspects Flix data: tags, tuples, records, arrays, structs, vectors and lazy values. */
    sealed trait DataExpr extends Expr

    /** A Java interop expression: constructor and method invocations, field access and anonymous classes. */
    sealed trait JvmExpr extends Expr

    /** A channel or concurrency expression. */
    sealed trait ChannelExpr extends Expr

    /** A Datalog expression: constraint sets, queries, merging and solving. */
    sealed trait FixpointExpr extends Expr

    case class Cst(cst: Constant, tpe: Type, loc: SourceLocation) extends Expr {
      def eff: Type = Type.Pure
    }

    case class Var(sym: Symbol.VarSym, tpe: Type, loc: SourceLocation) extends Expr {
      def eff: Type = Type.Pure
    }

    case class Val(symUse: ValSymUse, tpe: Type, loc: SourceLocation) extends Expr {
      def eff: Type = Type.Pure
    }

    case class Hole(sym: Symbol.HoleSym, scp: LocalScope, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class HoleWithExp(exp: Expr, scp: LocalScope, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class OpenAs(symUse: RestrictableEnumSymUse, exp: Expr, tpe: Type, loc: SourceLocation) extends Expr {
      def eff: Type = exp.eff
    }

    case class Use(sym: Symbol, alias: Name.Ident, exp: Expr, loc: SourceLocation) extends Expr {
      def tpe: Type = exp.tpe

      def eff: Type = exp.eff
    }

    case class Lambda(fparam: FormalParam, exp: Expr, tpe: Type, loc: SourceLocation) extends Expr {
      def eff: Type = Type.Pure
    }

    case class ApplyClo(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, pos: ApplyPosition, loc: SourceLocation) extends ApplyExpr

    case class ApplyDef(symUse: DefSymUse, exps: List[Expr], targs: List[Type], itpe: Type, tpe: Type, eff: Type, pos: ApplyPosition, loc: SourceLocation) extends ApplyExpr

    case class ApplyLocalDef(symUse: LocalDefSymUse, exps: List[Expr], arrowTpe: Type, tpe: Type, eff: Type, pos: ApplyPosition, loc: SourceLocation) extends ApplyExpr

    case class ApplyOp(symUse: OpSymUse, exps: List[Expr], tpe: Type, eff: Type, pos: ApplyPosition, loc: SourceLocation) extends ApplyExpr

    case class ApplySig(symUse: SigSymUse, exps: List[Expr], targ: Type, targs: List[Type], itpe: Type, tpe: Type, eff: Type, pos: ApplyPosition, loc: SourceLocation) extends ApplyExpr

    case class Unary(sop: SemanticOp.UnaryOp, exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Binary(sop: SemanticOp.BinaryOp, exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Let(bnd: Binder, exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class LocalDef(ann: Annotations, bnd: Binder, fparams: Nel[FormalParam], exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Region(bnd: Binder, regSym: Symbol.RegionSym, exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class IfThenElse(exp1: Expr, exp2: Expr, exp3: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Stm(exps: List[Expr], exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Discard(exp: Expr, eff: Type, loc: SourceLocation) extends Expr {
      def tpe: Type = Type.mkUnit(loc)
    }

    case class Match(exp: Expr, rules: List[MatchRule], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class RestrictableChoose(star: Boolean, exp: Expr, rules: List[RestrictableChooseRule], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class ExtMatch(exp: Expr, rules: List[ExtMatchRule], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Tag(symUse: CaseSymUse, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class EffectCase(symUse: EffCaseSymUse, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class RestrictableTag(symUse: RestrictableCaseSymUse, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class ExtTag(label: Name.Label, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class Tuple(exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class RecordSelect(exp: Expr, label: Name.Label, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class RecordExtend(label: Name.Label, exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class RecordRestrict(label: Name.Label, exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class ArrayLit(exps: List[Expr], exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class ArrayNew(exp1: Expr, exp2: Expr, exp3: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class ArrayLoad(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class ArrayLength(exp: Expr, eff: Type, loc: SourceLocation) extends DataExpr {
      def tpe: Type = Type.Int32
    }

    case class ArrayStore(exp1: Expr, exp2: Expr, exp3: Expr, eff: Type, loc: SourceLocation) extends DataExpr {
      def tpe: Type = Type.Unit
    }

    case class ArraySlice(exp1: Expr, exp2: Expr, exp3: Expr, exp4: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class StructNew(sym: Symbol.StructSym, fields: List[(StructFieldSymUse, Expr)], region: Option[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class StructGet(exp: Expr, symUse: StructFieldSymUse, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class StructPut(exp1: Expr, symUse: StructFieldSymUse, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class VectorLit(exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class VectorLoad(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class VectorLength(exp: Expr, loc: SourceLocation) extends DataExpr {
      def eff: Type = exp.eff

      def tpe: Type = Type.Int32
    }

    case class Lazy(exp: Expr, tpe: Type, loc: SourceLocation) extends DataExpr {
      def eff: Type = Type.Pure
    }

    case class Force(exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends DataExpr

    case class Ascribe(exp: Expr, expectedType: Option[Type], expectedEff: Option[Type], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class InstanceOf(exp: Expr, clazz: ClassDesc, loc: SourceLocation) extends Expr {
      def eff: Type = exp.eff

      def tpe: Type = Type.Bool
    }

    case class CheckedCast(cast: CheckedCastType, exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class UncheckedCast(exp: Expr, declaredType: Option[Type], declaredEff: Option[Type], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Unsafe(exp: Expr, runEff: Type, asEff: Option[Type], tpe: Type, eff: Type, loc: SourceLocation) extends Expr


    case class TryCatch(exp: Expr, rules: List[CatchRule], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Throw(exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Handler(symUse: EffSymUse, rules: List[HandlerRule], bodyType: Type, bodyEff: Type, handledEff: Type, tpe: Type, loc: SourceLocation) extends Expr {
      override def eff: Type = Type.Pure
    }

    case class RunWith(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class Intercept(exp: Expr, symUse: EffSymUse, rules: List[InterceptRule], tpe: Type, eff: Type, loc: SourceLocation) extends Expr

    case class InvokeConstructor(constructor: JavaMethod, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class InvokeSuperConstructor(constructor: JavaMethod, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class InvokeMethod(method: JavaMethod, exp: Expr, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class InvokeSuperMethod(method: JavaMethod, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class InvokeStaticMethod(method: JavaMethod, exps: List[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class GetField(field: JavaField, exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class PutField(field: JavaField, exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class GetStaticField(field: JavaField, tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class PutStaticField(field: JavaField, exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends JvmExpr

    case class NewObject(sym: Symbol.AnonClassSym, clazz: JClass, tpe: Type, eff: Type, constructors: List[JvmConstructor], methods: List[JvmMethod], loc: SourceLocation) extends JvmExpr

    case class NewChannel(exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends ChannelExpr

    case class GetChannel(exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends ChannelExpr

    case class PutChannel(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends ChannelExpr

    case class SelectChannel(rules: List[SelectChannelRule], default: Option[Expr], tpe: Type, eff: Type, loc: SourceLocation) extends ChannelExpr

    case class Spawn(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends ChannelExpr

    case class ParYield(frags: List[ParYieldFragment], exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends ChannelExpr

    case class FixpointConstraintSet(cs: List[Constraint], tpe: Type, loc: SourceLocation) extends FixpointExpr {
      def eff: Type = Type.Pure
    }

    case class FixpointLambda(pparams: List[PredicateParam], exp: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends FixpointExpr

    case class FixpointMerge(exp1: Expr, exp2: Expr, tpe: Type, eff: Type, loc: SourceLocation) extends FixpointExpr

    case class FixpointQueryWithProvenance(exps: List[Expr], select: Predicate.Head, withh: List[Name.Pred], tpe: Type, eff: Type, loc: SourceLocation) extends FixpointExpr

    case class FixpointQueryWithSelect(exps: List[Expr], queryExp: Expr, selects: List[Expr], from: List[Predicate.Body], where: List[Expr], pred: Name.Pred, tpe: Type, eff: Type, loc: SourceLocation) extends FixpointExpr

    case class FixpointSolveWithProject(exps: List[Expr], optPreds: Option[List[Name.Pred]], mode: SolveMode, tpe: Type, eff: Type, loc: SourceLocation) extends FixpointExpr

    case class FixpointInjectInto(exps: List[Expr], predsAndArities: List[PredicateAndArity], tpe: Type, eff: Type, loc: SourceLocation) extends FixpointExpr

    case class Error(m: CompilationMessage, tpe: Type, eff: Type) extends Expr {
      override def loc: SourceLocation = m.loc
    }

  }

  sealed trait Pattern {
    def tpe: Type

    def loc: SourceLocation
  }

  object Pattern {

    case class Wild(tpe: Type, loc: SourceLocation) extends Pattern

    case class Var(bnd: Binder, tpe: Type, loc: SourceLocation) extends Pattern

    case class Cst(cst: Constant, tpe: Type, loc: SourceLocation) extends Pattern

    case class Tag(symUse: CaseSymUse, pats: List[Pattern], tpe: Type, loc: SourceLocation) extends Pattern

    case class Tuple(pats: Nel[Pattern], tpe: Type, loc: SourceLocation) extends Pattern

    case class Record(pats: List[Record.RecordLabelPattern], pat: Pattern, tpe: Type, loc: SourceLocation) extends Pattern

    object Record {
      case class RecordLabelPattern(label: Name.Label, pat: Pattern, tpe: Type, loc: SourceLocation)
    }

    case class Error(tpe: Type, loc: SourceLocation) extends Pattern
  }

  sealed trait RestrictableChoosePattern

  object RestrictableChoosePattern {

    sealed trait VarOrWild

    case class Wild(tpe: Type, loc: SourceLocation) extends VarOrWild

    case class Var(bnd: Binder, tpe: Type, loc: SourceLocation) extends VarOrWild

    case class Tag(symUse: RestrictableCaseSymUse, pat: List[VarOrWild], tpe: Type, loc: SourceLocation) extends RestrictableChoosePattern

    case class Error(tpe: Type, loc: SourceLocation) extends VarOrWild with RestrictableChoosePattern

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
    def tpe: Type

    def loc: SourceLocation
  }

  object ExtTagPattern {

    case class Wild(tpe: Type, loc: SourceLocation) extends ExtTagPattern

    case class Var(bnd: Binder, tpe: Type, loc: SourceLocation) extends ExtTagPattern

    case class Unit(tpe: Type, loc: SourceLocation) extends ExtTagPattern

    case class Error(tpe: Type, loc: SourceLocation) extends ExtTagPattern

  }

  sealed trait Predicate {
    def loc: SourceLocation
  }

  object Predicate {

    sealed trait Head extends Predicate

    object Head {

      case class Atom(pred: Name.Pred, den: Denotation, terms: List[Expr], tpe: Type, loc: SourceLocation) extends Predicate.Head

    }

    sealed trait Body extends Predicate

    object Body {

      case class Atom(pred: Name.Pred, den: Denotation, polarity: Polarity, fixity: Fixity, terms: List[Pattern], tpe: Type, loc: SourceLocation) extends Predicate.Body

      case class Functional(outBnds: List[Binder], exp: Expr, loc: SourceLocation) extends Predicate.Body

      case class Guard(exp: Expr, loc: SourceLocation) extends Predicate.Body

    }

  }

  case class Binder(sym: Symbol.VarSym, tpe: Type)

  case class Case(doc: Doc, sym: Symbol.CaseSym, tpes: List[Type], sc: Scheme, loc: SourceLocation)

  case class StructField(doc: Doc, sym: Symbol.StructFieldSym, mod: Modifiers, tpe: Type, loc: SourceLocation)

  case class RestrictableCase(sym: Symbol.RestrictableCaseSym, tpes: List[Type], sc: Scheme, loc: SourceLocation)

  case class Constraint(cparams: List[ConstraintParam], head: Predicate.Head, body: List[Predicate.Body], loc: SourceLocation)

  case class ConstraintParam(bnd: Binder, tpe: Type, loc: SourceLocation)

  case class FormalParam(bnd: Binder, tpe: Type, src: TypeSource, decreasing: Decreasing, loc: SourceLocation)

  case class PredicateParam(pred: Name.Pred, tpe: Type, loc: SourceLocation)

  case class JvmConstructor(exp: Expr, retTpe: Type, eff: Type, loc: SourceLocation)

  case class JvmMethod(ann: List[JvmAnnotation], ident: Name.Ident, fparams: Nel[FormalParam], exp: Expr, retTpe: Type, eff: Type, loc: SourceLocation)

  case class CatchRule(bnd: Binder, clazz: ClassDesc, exp: Expr, loc: SourceLocation)

  case class HandlerRule(op: OpSymUse, fparams: Nel[FormalParam], exp: Expr, loc: SourceLocation)

  /** A clause of an `intercept` expression. A binder that is `None` is a wildcard. */
  case class InterceptRule(pat: InterceptPattern, resumption: Option[Binder], exp: Expr, loc: SourceLocation)

  sealed trait InterceptPattern

  object InterceptPattern {

    case class Case(alias: Option[Binder], symUse: EffCaseSymUse, pats: List[Option[Binder]], loc: SourceLocation) extends InterceptPattern

    case class Wild(alias: Option[Binder], loc: SourceLocation) extends InterceptPattern

  }

  case class RestrictableChooseRule(pat: RestrictableChoosePattern, exp: Expr)

  case class ExtMatchRule(pat: ExtPattern, exp: Expr, loc: SourceLocation)

  case class MatchRule(pat: Pattern, guard: Option[Expr], exp: Expr, loc: SourceLocation)

  case class SelectChannelRule(bnd: Binder, chan: Expr, exp: Expr, loc: SourceLocation)

  case class TypeParam(name: Name.Ident, sym: Symbol.KindedTypeVarSym, loc: SourceLocation)

  case class EqualityConstraint(tpe1: Type, tpe2: Type, loc: SourceLocation)

  case class ParYieldFragment(pat: Pattern, exp: Expr, loc: SourceLocation)

  sealed trait ApplyPosition

  object ApplyPosition {
    /** Not in tail position. */
    case object NonTail extends ApplyPosition

    /** In tail position, and is a self-recursive call. */
    case object SelfTail extends ApplyPosition

    /** In tail position, but not a self-recursive call. */
    case object OtherTail extends ApplyPosition
  }

  /**
    * Default handler components
    *
    * Given:
    * {{{
    *     eff E
    *     mod E {
    *         @DefaultHandler
    *         def handle(f: Unit -> a \ ef): a \ (ef - E) + IO = exp
    *     }
    * }}}
    *
    *   @param handlerSym is handle's [[Symbol.DefnSym]].
    *   @param handledSym is E's [[Symbol.EffSym]].
    * */
  case class DefaultHandler(handlerSym: Symbol.DefnSym, handledSym: Symbol.EffSym)
}
