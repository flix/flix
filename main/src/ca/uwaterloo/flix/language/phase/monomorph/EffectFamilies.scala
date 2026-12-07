/*
 * Copyright 2026 Magnus Madsen
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package ca.uwaterloo.flix.language.phase.monomorph

import ca.uwaterloo.flix.language.ast.{Kind, SourceLocation, Symbol, Type, TypeConstructor, TypedAst}
import ca.uwaterloo.flix.util.InternalCompilerException
import ca.uwaterloo.flix.util.collection.CofiniteSet

import scala.collection.immutable.SortedSet

/**
  * Ground effects and indices of effect families, for the monomorphizers.
  *
  * An effect family is one effect at runtime, and the value type of a family is one enum: indices do not exist.
  * They cannot be erased from a type as it is written, though. A monomorphizer looks up a definition by unifying
  * its declared type, which has indices, with a ground type. And the erasure of an effect is not a homomorphism:
  * `ef - F[i]` must keep the cases of `F` that are in `ef` and not in `i`.
  *
  * So a ground effect that mentions a family is first evaluated on two levels, to its ordinary effects and its
  * cases ([[canonicalEffect]], [[canonicalIndex]]), and the indices are erased from the result ([[eraseIndices]]).
  */
private[phase] object EffectFamilies {

  /**
    * Returns the symbol of the enum that the value type of the effect family `fam` is lowered to.
    */
  def valueEnumSym(fam: Symbol.EffSym): Symbol.EnumSym =
    new Symbol.EnumSym(None, fam.namespace :+ fam.name, fam.valueName.getOrElse("Value"), fam.loc)

  /**
    * Returns the symbol of the enum case that the case `sym` of an effect family is lowered to.
    *
    * The ordinal is the position of the case in the declaration of the family.
    */
  def valueCaseSym(sym: Symbol.EffCaseSym, ordinal: Int): Symbol.CaseSym =
    new Symbol.CaseSym(valueEnumSym(sym.eff), sym.name, ordinal, sym.loc)

  /**
    * Returns the type that the value type of the effect family `fam` is lowered to: an enum without parameters.
    */
  def valueType(fam: Symbol.EffSym, loc: SourceLocation): Type =
    Type.Cst(TypeConstructor.Enum(valueEnumSym(fam), Kind.Star), loc)

  /**
    * Returns the canonical effect equivalent to `eff`: the cases of every family are grouped into one index.
    *
    * N.B.: `eff` must be simplified and ground.
    */
  def canonicalEffect(eff: Type)(implicit root: TypedAst.Root): Type =
    elemsToType(evalWithCases(eff), eff.loc)

  /**
    * An element of a ground effect that mentions an effect family: an ordinary effect, or a case of a family.
    *
    * An effect family is not one element. It is the set of its cases.
    */
  private sealed trait EffElem

  private object EffElem {

    case class Eff(sym: Symbol.EffSym) extends EffElem

    case class Case(sym: Symbol.EffCaseSym) extends EffElem

    /** Ordinary effects come before cases. */
    implicit val Order: Ordering[EffElem] = (x: EffElem, y: EffElem) => (x, y) match {
      case (Eff(s1), Eff(s2)) => s1.compare(s2)
      case (Case(s1), Case(s2)) => s1.compare(s2)
      case (Eff(_), Case(_)) => -1
      case (Case(_), Eff(_)) => 1
    }

    implicit object Singletons extends CofiniteSet.SingletonValues[EffElem] {
      override val empty: CofiniteSet[EffElem] = CofiniteSet.Set(SortedSet.empty[EffElem])
      override val universe: CofiniteSet[EffElem] = CofiniteSet.Compl(SortedSet.empty[EffElem])
    }
  }

  /** Returns `true` if `tpe` contains an effect family applied to an index. */
  def mentionsFamily(tpe: Type): Boolean = tpe match {
    case Type.Cst(TypeConstructor.Effect(_, Kind.Arrow(Kind.Index(_), _)), _) => true
    case Type.Apply(tpe1, tpe2, _) => mentionsFamily(tpe1) || mentionsFamily(tpe2)
    case _ => false
  }

  /** Returns `true` if `tpe` is an operator on indices that lacks its last argument. */
  def isIndexOperator(tpe: Type): Boolean = tpe match {
    case Type.Cst(TypeConstructor.IndexComplement(_), _) => true
    case Type.Cst(TypeConstructor.IndexProjection(_), _) => true
    case Type.Apply(Type.Cst(TypeConstructor.IndexUnion(_), _), _, _) => true
    case Type.Apply(Type.Cst(TypeConstructor.IndexIntersection(_), _), _, _) => true
    case Type.Apply(Type.Cst(TypeConstructor.IndexSymmetricDiff(_), _), _, _) => true
    case _ => false
  }

  /** Returns the cases of the effect family `fam`. */
  private def casesOf(fam: Symbol.EffSym)(implicit root: TypedAst.Root): SortedSet[Symbol.EffCaseSym] =
    root.effects.get(fam) match {
      case Some(effect) => SortedSet.from(effect.cases.map(_.sym))
      case None => throw InternalCompilerException(s"Unexpected effect family: '$fam'.", fam.loc)
    }

  /**
    * Returns the canonical index equivalent to `idx`: its cases in order.
    *
    * N.B.: `idx` must be simplified and ground.
    */
  def canonicalIndex(idx: Type)(implicit root: TypedAst.Root): Type = idx.kind match {
    case Kind.Index(fam) => Type.mkIndexCases(evalIndex(idx).toList, fam, idx.loc)
    case kind => throw InternalCompilerException(s"Unexpected kind '$kind' of index '$idx'.", idx.loc)
  }

  /**
    * Evaluates the index `idx` of a closed effect family to the set of its cases.
    *
    * N.B.: `idx` must be simplified and ground.
    */
  private def evalIndex(idx: Type)(implicit root: TypedAst.Root): SortedSet[Symbol.EffCaseSym] = idx match {
    case Type.Cst(TypeConstructor.IndexEmpty(_), _) => SortedSet.empty
    case Type.Cst(TypeConstructor.IndexCase(sym), _) => SortedSet(sym)
    case Type.Apply(Type.Cst(TypeConstructor.IndexComplement(fam), _), x, _) =>
      casesOf(fam).diff(evalIndex(x))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexUnion(_), _), x, _), y, _) =>
      evalIndex(x).union(evalIndex(y))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexIntersection(_), _), x, _), y, _) =>
      evalIndex(x).intersect(evalIndex(y))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.IndexSymmetricDiff(_), _), x, _), y, _) =>
      val (s1, s2) = (evalIndex(x), evalIndex(y))
      s1.union(s2).diff(s1.intersect(s2))
    // The projection of an effect onto a family: the cases of the family in the effect.
    case Type.Apply(Type.Cst(TypeConstructor.IndexProjection(fam), _), eff, _) =>
      val elems = evalWithCases(eff)
      casesOf(fam).filter(c => elems.contains(EffElem.Case(c)))
    case other => throw InternalCompilerException(s"Unexpected index $other", other.loc)
  }

  /**
    * Evaluates `eff`, which may mention effect families, to its ordinary effects and its cases.
    *
    * N.B.: `eff` must be simplified and ground.
    */
  private def evalWithCases(eff: Type)(implicit root: TypedAst.Root): CofiniteSet[EffElem] = eff match {
    case Type.Univ => CofiniteSet.universe
    case Type.Pure => CofiniteSet.empty
    case Type.Cst(TypeConstructor.Effect(sym, _), _) =>
      val s = if (Symbol.isHeapEff(sym)) Symbol.IO else sym
      CofiniteSet.mkSet(EffElem.Eff(s): EffElem)
    case Type.Cst(TypeConstructor.Region(_), _) =>
      CofiniteSet.mkSet(EffElem.Eff(Symbol.IO): EffElem)
    // An effect family at an index: the cases of the index.
    case Type.Apply(Type.Cst(TypeConstructor.Effect(_, Kind.Arrow(Kind.Index(_), _)), _), idx, _) =>
      CofiniteSet.mkSet(evalIndex(idx).map(c => EffElem.Case(c): EffElem))
    case Type.Apply(Type.Cst(TypeConstructor.Complement, _), y, _) =>
      CofiniteSet.complement(evalWithCases(y))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Union, _), x, _), y, _) =>
      CofiniteSet.union(evalWithCases(x), evalWithCases(y))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Intersection, _), x, _), y, _) =>
      CofiniteSet.intersection(evalWithCases(x), evalWithCases(y))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Difference, _), x, _), y, _) =>
      CofiniteSet.difference(evalWithCases(x), evalWithCases(y))
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.SymmetricDiff, _), x, _), y, _) =>
      CofiniteSet.xor(evalWithCases(x), evalWithCases(y))
    // Effect arguments are erased at the monomorphic boundary.
    case Type.Apply(tpe, _, _) => evalWithCases(tpe)
    case Type.Alias(_, _, tpe, _) => evalWithCases(tpe)
    case other => throw InternalCompilerException(s"Unexpected effect $other", other.loc)
  }

  /** Returns the [[Type]] representation of `set` with `loc`: the cases of a family are grouped into one index. */
  private def elemsToType(set: CofiniteSet[EffElem], loc: SourceLocation): Type = {
    def visit(s: SortedSet[EffElem]): Type = {
      val effs = s.toList.collect {
        case EffElem.Eff(sym) => Type.Cst(TypeConstructor.Effect(sym, Kind.Eff), loc): Type
      }
      val fams = s.toList.collect {
        case EffElem.Case(sym) => sym
      }.groupBy(_.eff).toList.sortBy(_._1).map {
        case (fam, cases) => Type.mkIndexedEffect(fam, Type.mkIndexCases(cases.sorted, fam, loc), loc)
      }
      Type.mkUnion(effs ::: fams, loc)
    }

    set match {
      case CofiniteSet.Set(s) => visit(s)
      case CofiniteSet.Compl(s) => Type.mkComplement(visit(s), loc)
    }
  }

  /**
    * Returns `set` without its cases: an effect family is in the result if `set` holds one of its cases.
    *
    * An effect family is one effect at runtime. The erasure is exact because it is done on the set:
    * done on the type, `ef - F[i]` would lose the cases of `F` that are in `ef` and not in `i`.
    */
  private def eraseCases(set: CofiniteSet[EffElem])(implicit root: TypedAst.Root): CofiniteSet[Symbol.EffSym] = set match {
    case CofiniteSet.Set(s) =>
      CofiniteSet.mkSet(s.map {
        case EffElem.Eff(sym) => sym
        case EffElem.Case(sym) => sym.eff
      })
    case CofiniteSet.Compl(s) =>
      // A family is outside the set only if all of its cases are.
      val effs = s.collect {
        case EffElem.Eff(sym) => sym
      }
      val cases = s.collect {
        case EffElem.Case(sym) => sym
      }
      val fams = cases.map(_.eff).filter(fam => casesOf(fam).subsetOf(cases))
      CofiniteSet.complement(CofiniteSet.mkSet(effs ++ fams))
  }

  /**
    * Returns the normalized type `tpe` without indices of effect families.
    *
    * An effect loses its cases, see [[eraseCases]], and the value type of a family gets the empty index.
    *
    * N.B.: `tpe` must be normalized.
    */
  def eraseIndices(tpe: Type)(implicit root: TypedAst.Root): Type = tpe match {
    // An effect that mentions a family is erased as a whole. A normalized one is the family at an index,
    // a union, or a complement. The other operators are covered too: erasing below one of them is wrong.
    case Type.Apply(Type.Cst(TypeConstructor.Effect(_, Kind.Arrow(Kind.Index(_), _)), _), _, _) =>
      coSetToType(eraseCases(evalWithCases(tpe)), tpe.loc)
    case Type.Apply(Type.Cst(TypeConstructor.Complement, _), _, _) if mentionsFamily(tpe) =>
      coSetToType(eraseCases(evalWithCases(tpe)), tpe.loc)
    case Type.Apply(Type.Apply(Type.Cst(TypeConstructor.Union | TypeConstructor.Intersection | TypeConstructor.Difference | TypeConstructor.SymmetricDiff, _), _, _), _, _) if mentionsFamily(tpe) =>
      coSetToType(eraseCases(evalWithCases(tpe)), tpe.loc)

    case Type.Apply(cst@Type.Cst(TypeConstructor.EffectValue(fam), _), idx, loc) => idx match {
      case Type.Cst(TypeConstructor.IndexEmpty(_), _) => tpe
      case _ => Type.Apply(cst, Type.mkIndexEmpty(fam, loc), loc)
    }

    case app@Type.Apply(tpe1, tpe2, loc) =>
      // Maintain and exploit reference equality for performance.
      app.renew(eraseIndices(tpe1), eraseIndices(tpe2), loc)

    case _ => tpe
  }

  /** Returns the [[Type]] representation of `set` with `loc`. */
  private def coSetToType(set: CofiniteSet[Symbol.EffSym], loc: SourceLocation): Type = set match {
    case CofiniteSet.Set(s) => Type.mkUnion(s.toList.map(sym => Type.Cst(TypeConstructor.Effect(sym, Kind.Eff), loc)), loc)
    case CofiniteSet.Compl(s) => Type.mkComplement(Type.mkUnion(s.toList.map(sym => Type.Cst(TypeConstructor.Effect(sym, Kind.Eff), loc)), loc), loc)
  }

}
