package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.api.CompilerConstants
import ca.uwaterloo.flix.language.ast.jvm.{JavaField, JavaMethod, JavaTypeParameter}
import ca.uwaterloo.flix.language.ast.shared.ScalaAnnotations.{EliminatedBy, IntroducedBy}
import ca.uwaterloo.flix.language.phase.monomorph.Specialization
import ca.uwaterloo.flix.language.phase.{Kinder, monomorph, Simplifier}

import java.lang.constant.ClassDesc
import scala.collection.immutable.SortedSet

/**
  * Representation of type constructors.
  */
sealed trait TypeConstructor {
  def kind: Kind
}

object TypeConstructor {

  // Performance: The kind of a type constructor is requested whenever the kind of a type built from it
  // is computed. Constructing an arrow kind requires a lookup in the kind cache per arrow, so the
  // constructors with an arrow kind compute their kind once: the objects keep it in a field and the
  // classes share the kinds below.

  /**
    * The kinds of the [[Arrow]] type constructors of the arities up to [[CompilerConstants.MaxCachedArity]], indexed by arity.
    */
  private val ArrowKinds: scala.Array[Kind] = scala.Array.tabulate(CompilerConstants.MaxCachedArity + 1)(arity => Kind.Eff ->: Kind.mkArrow(arity))

  /**
    * The kind of every [[RecordRowExtend]] type constructor.
    */
  private val RecordRowExtendKind: Kind = Kind.Star ->: Kind.RecordRow ->: Kind.RecordRow

  /**
    * The kind of every [[SchemaRowExtend]] type constructor.
    */
  private val SchemaRowExtendKind: Kind = Kind.Predicate ->: Kind.SchemaRow ->: Kind.SchemaRow

  /**
    * A type constructor that represent the Void type.
    *
    * The `Void` type is uninhabited and should not be confused which Java's `void` which is `Unit` in Flix.
    */
  case object Void extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent an unconstrained type after monomorphization.
    */
  @IntroducedBy(Specialization.getClass)
  case object AnyType extends TypeConstructor {
    override def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the Unit type.
    */
  case object Unit extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the Null type.
    */
  case object Null extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the Bool type.
    */
  case object Bool extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the Char type.
    */
  case object Char extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of 32-bit floating point numbers.
    */
  case object Float32 extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of 64-bit floating point numbers.
    */
  case object Float64 extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of arbitrary-precision floating point numbers.
    */
  case object BigDecimal extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of 8-bit integers.
    */
  case object Int8 extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of 16-bit integers.
    */
  case object Int16 extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of 32-bit integers.
    */
  case object Int32 extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of 64-bit integers.
    */
  case object Int64 extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represent the type of arbitrary-precision integers.
    */
  case object BigInt extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represents the type of strings.
    */
  case object Str extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represents the type of regex patterns.
    */
  case object Regex extends TypeConstructor {
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor that represents the type of functions.
    */
  @IntroducedBy(Kinder.getClass)
  case class Arrow(arity: Int) extends TypeConstructor {
    def kind: Kind =
      if (0 <= arity && arity < ArrowKinds.length) ArrowKinds(arity) else Kind.Eff ->: Kind.mkArrow(arity)
  }

  /**
    * A type constructor that represents an arrow type where the effect has been removed.
    *
    * Warning: This is not part of the frontend; it only exists post Simplification.
    */
  @IntroducedBy(Simplifier.getClass)
  case class ArrowWithoutEffect(arity: Int) extends TypeConstructor {
    def kind: Kind = Kind.mkArrow(arity)
  }

  /**
    * A type constructor that represents the type of empty record rows.
    */
  case object RecordRowEmpty extends TypeConstructor {
    def kind: Kind = Kind.RecordRow
  }

  /**
    * A type constructor that represents the type of extended record rows.
    */
  case class RecordRowExtend(label: Name.Label) extends TypeConstructor {
    /**
      * The shape of an extended record is { label = type | rest }
      */
    def kind: Kind = RecordRowExtendKind
  }

  /**
    * A type constructor that represents the type of records.
    */
  case object Record extends TypeConstructor {
    /**
      * The shape of a record constructor is Record[row]
      */
    val kind: Kind = Kind.RecordRow ->: Kind.Star
  }

  /**
   * A type constructor that represents the type of extensible variants.
   */
  case object Extensible extends TypeConstructor {
    /**
     * The shape of an extensible variant constructor is Extensible[schemaRow]
     */
    val kind: Kind = Kind.SchemaRow ->: Kind.Star
  }

  /**
    * A type constructor that represents the type of empty schema rows.
    */
  case object SchemaRowEmpty extends TypeConstructor {
    def kind: Kind = Kind.SchemaRow
  }

  /**
    * A type constructor that represents the type of extended schema rows.
    */
  case class SchemaRowExtend(pred: Name.Pred) extends TypeConstructor {
    /**
      * The shape of an extended schema is { name :: type | rest }
      */
    def kind: Kind = SchemaRowExtendKind
  }

  /**
    * A type constructor that represents the type of schemas.
    */
  case object Schema extends TypeConstructor {
    /**
      * The shape of a schema constructor is Schema[row]
      */
    val kind: Kind = Kind.SchemaRow ->: Kind.Star
  }

  /**
    * A type constructor that represent the type of channel senders.
    */
  @EliminatedBy(monomorph.Lowering.getClass)
  case object Sender extends TypeConstructor {
    /**
      * The shape of a sender is Sender[t].
      */
    val kind: Kind = Kind.Star ->: Kind.Star
  }

  /**
    * A type constructor that represent the type of channel receivers.
    */
  @EliminatedBy(monomorph.Lowering.getClass)
  case object Receiver extends TypeConstructor {
    /**
      * The shape of a sender is Receiver[t].
      */
    val kind: Kind = Kind.Star ->: Kind.Star
  }

  /**
    * A type constructor that represent the type of lazy expressions.
    */
  case object Lazy extends TypeConstructor {
    /**
      * The shape of lazy is Lazy[t].
      */
    val kind: Kind = Kind.Star ->: Kind.Star
  }

  /**
    * A type constructor that represents the type of enums.
    */
  @IntroducedBy(Kinder.getClass)
  case class Enum(sym: Symbol.EnumSym, kind: Kind) extends TypeConstructor

  /**
   * A type constructor that represents the type of structs.
   */
  @IntroducedBy(Kinder.getClass)
  case class Struct(sym: Symbol.StructSym, kind: Kind) extends TypeConstructor

  /**
    * A type constructor that represents the type of enums.
    */
  @IntroducedBy(Kinder.getClass)
  case class RestrictableEnum(sym: Symbol.RestrictableEnumSym, kind: Kind) extends TypeConstructor

  /**
    * A type constructor that represents the type of the JVM class `desc`.
    *
    * `arity` is the number of type parameters of the class, which determines the kind:
    * - `Native(String, 0)` has kind `Star` (no type parameters).
    * - `Native(ArrayList, 1)` has kind `Star -> Star` (one type parameter).
    * - `Native(HashMap, 2)` has kind `Star -> Star -> Star` (two type parameters).
    *
    * Unlike [[Class]], a [[Native]] does not retain a loaded class.
    */
  case class Native(desc: ClassDesc, arity: Int) extends TypeConstructor {
    def kind: Kind = Kind.mkArrow(arity)
  }

  /**
   * A type constructor that represents the type of a Java constructor.
   * */
  case class JvmConstructor(constructor: JavaMethod) extends TypeConstructor {
    def kind: Kind = Kind.Jvm
  }

  /**
    * A type constructor that represents the type of a Java method.
    *
    * `classTypeParameters` are the type parameters of the class that the method was looked up on
    * (which may be a subtype of its declaring class) that are in scope:
    * - For instance methods: all type parameters of that class.
    * - For static methods: none (class params are not in scope).
    *
    * The parameter and return types of the method refer to these type parameters.
    * The kind depends on the number of type parameters in scope: class type parameters + method type parameters.
    *
    * Examples:
    * - `JvmMethod(String.length)` has kind `Jvm` (no type parameters).
    * - `JvmMethod(ArrayList.get)` has kind `Star -> Jvm` (one class type parameter `E`).
    * - `JvmMethod(HashMap.get)` has kind `Star -> Star -> Jvm` (two class type parameters `K`, `V`).
    *
    * Type arguments are applied via `Type.Apply`, e.g., `JvmMethod(ArrayList.get)[String]`.
    */
  case class JvmMethod(method: JavaMethod, classTypeParameters: List[JavaTypeParameter]) extends TypeConstructor {
    def kind: Kind = Kind.mkArrowTo(classTypeParameters.length + method.typeParameters.length, Kind.Jvm)
  }

  /**
    * A type constructor that represents the type of a Java field.
    */
  case class JvmField(field: JavaField) extends TypeConstructor {
    def kind: Kind = Kind.Jvm
  }

  /**
    * A type constructor that represent the type of arrays.
    */
  case object Array extends TypeConstructor {
    /**
      * The shape of an array is `Array[t, l]`.
      */
    val kind: Kind = Kind.Star ->: Kind.Eff ->: Kind.Star
  }

  /**
    * A type constructor that represents that represents an array type where the region has been
    * removed.
    *
    * Warning: This is not part of the frontend; it only exists post Simplification.
    */
  @IntroducedBy(Simplifier.getClass)
  case object ArrayWithoutRegion extends TypeConstructor {
    /**
      * The shape of an array is `ArrayWithoutRegion[t]`.
      */
    val kind: Kind = Kind.Star ->: Kind.Star
  }

  /**
    * A type constructor that represent the type of vectors.
    */
  case object Vector extends TypeConstructor {
    /**
      * The shape of a vector is `Vector[t]`.
      */
    val kind: Kind = Kind.Star ->: Kind.Star
  }

  /**
    * A type constructor that represent the type of tuples.
    */
  case class Tuple(arity: Int) extends TypeConstructor {
    /**
      * The shape of a tuple is (t1, ..., tn).
      */
    def kind: Kind = Kind.mkArrow(arity)
  }

  /**
    * A type constructor for relations.
    */
  case class Relation(arity: Int) extends TypeConstructor {
    def kind: Kind = Kind.mkArrowTo(arity, Kind.Predicate)
  }

  /**
    * A type constructor for lattices.
    */
  case class Lattice(arity: Int) extends TypeConstructor {
    def kind: Kind = Kind.mkArrowTo(arity, Kind.Predicate)
  }

  /**
    * A type constructor that represents the Boolean value TRUE.
    */
  case object True extends TypeConstructor {
    def kind: Kind = Kind.Bool
  }

  /**
    * A type constructor that represents the Boolean value FALSE.
    */
  case object False extends TypeConstructor {
    def kind: Kind = Kind.Bool
  }

  /**
    * A type constructor that represents Boolean negation.
    */
  case object Not extends TypeConstructor {
    val kind: Kind = Kind.Bool ->: Kind.Bool
  }

  /**
    * A type constructor that represents Boolean conjunction.
    */
  case object And extends TypeConstructor {
    val kind: Kind = Kind.Bool ->: Kind.Bool ->: Kind.Bool
  }

  /**
    * A type constructor that represents Boolean disjunction.
    */
  case object Or extends TypeConstructor {
    val kind: Kind = Kind.Bool ->: Kind.Bool ->: Kind.Bool
  }

  /**
    * A type constructor that represents the empty effect set.
    */
  case object Pure extends TypeConstructor {
    def kind: Kind = Kind.Eff
  }

  /**
    * A type constructor that represents the universal effect set.
    */
  case object Univ extends TypeConstructor {
    def kind: Kind = Kind.Eff
  }

  /**
    * A type constructor that represents the complement of an effect set.
    */
  case object Complement extends TypeConstructor {
    val kind: Kind = Kind.Eff ->: Kind.Eff
  }

  /**
    * A type constructor that represents the union of two effect sets.
    */
  case object Union extends TypeConstructor {
    val kind: Kind = Kind.Eff ->: Kind.Eff ->: Kind.Eff
  }

  /**
    * A type constructor that represents the intersection of two effect sets.
    */
  case object Intersection extends TypeConstructor {
    val kind: Kind = Kind.Eff ->: Kind.Eff ->: Kind.Eff
  }

  /**
    * A type constructor that represents the difference of two effect sets.
    */
  case object Difference extends TypeConstructor {
    val kind: Kind = Kind.Eff ->: Kind.Eff ->: Kind.Eff
  }

  /**
    * A type constructor that represents the exclusive or (symmetric difference) of two effect sets.
    */
  case object SymmetricDiff extends TypeConstructor {
    val kind: Kind = Kind.Eff ->: Kind.Eff ->: Kind.Eff
  }

  /**
    * A type constructor that represents a single effect.
    */
  @IntroducedBy(Kinder.getClass)
  case class Effect(sym: Symbol.EffSym, kind: Kind) extends TypeConstructor

  /**
    * A type constructor that represents the complement of a case set.
    */
  case class CaseComplement(sym: Symbol.RestrictableEnumSym) extends TypeConstructor {
    def kind: Kind = Kind.CaseSet(sym) ->: Kind.CaseSet(sym)
  }

  /**
    * A type constructor that represents the union of two case sets.
    */
  case class CaseUnion(sym: Symbol.RestrictableEnumSym) extends TypeConstructor {
    def kind: Kind = Kind.CaseSet(sym) ->: Kind.CaseSet(sym) ->: Kind.CaseSet(sym)
  }

  /**
    * A type constructor that represents the intersection of two case sets.
    */
  case class CaseIntersection(sym: Symbol.RestrictableEnumSym) extends TypeConstructor {
    def kind: Kind = Kind.CaseSet(sym) ->: Kind.CaseSet(sym) ->: Kind.CaseSet(sym)
  }

  /**
    * A type constructor that represents the symmetric difference of two case sets.
    */
  case class CaseSymmetricDiff(sym: Symbol.RestrictableEnumSym) extends TypeConstructor {
    def kind: Kind = Kind.CaseSet(sym) ->: Kind.CaseSet(sym) ->: Kind.CaseSet(sym)
  }

  /**
    * A type constructor that represents a case constant.
    */
  case class CaseSet(syms: SortedSet[Symbol.RestrictableCaseSym], enumSym: Symbol.RestrictableEnumSym) extends TypeConstructor {
    def kind: Kind = Kind.CaseSet(enumSym)
  }

  /**
    * A type constructor that represents the index of a single case of an effect family.
    */
  case class IndexCase(sym: Symbol.EffCaseSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym.eff)
  }

  /**
    * A type constructor that represents the empty index of the effect family `sym`.
    */
  case class IndexEmpty(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym)
  }

  /**
    * A type constructor that represents the complement of an index of the effect family `sym`.
    */
  case class IndexComplement(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym) ->: Kind.Index(sym)
  }

  /**
    * A type constructor that represents the union of two indices of the effect family `sym`.
    */
  case class IndexUnion(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym) ->: Kind.Index(sym) ->: Kind.Index(sym)
  }

  /**
    * A type constructor that represents the intersection of two indices of the effect family `sym`.
    */
  case class IndexIntersection(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym) ->: Kind.Index(sym) ->: Kind.Index(sym)
  }

  /**
    * A type constructor that represents the symmetric difference of two indices of the effect family `sym`.
    *
    * Only the effect solver introduces it.
    */
  case class IndexSymmetricDiff(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym) ->: Kind.Index(sym) ->: Kind.Index(sym)
  }

  /**
    * A type constructor that represents the projection of an effect onto the effect family `sym`:
    * the index of the cases of `sym` in that effect.
    *
    * It has no surface syntax. Only type inference introduces it.
    */
  case class IndexProjection(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Eff ->: Kind.Index(sym)
  }

  /**
    * A type constructor that represents the type of the values of the effect family `sym`.
    */
  case class EffectValue(sym: Symbol.EffSym) extends TypeConstructor {
    def kind: Kind = Kind.Index(sym) ->: Kind.Star
  }

  /**
    * A type constructor that represents a region.
    */
  case class Region(sym: Symbol.RegionSym) extends TypeConstructor {
    def kind: Kind = Kind.Eff
  }

  /**
    * A type constructor that represents the global region.
    *
    * The global region has global lifetime: no `region` scope purifies it.
    */
  case object Global extends TypeConstructor {
    def kind: Kind = Kind.Region
  }

  /**
    * A type constructor that converts a region to a Star type.
    */
  case object RegionToStar extends TypeConstructor {
    /**
      * The shape of a star-kind region is Region[l].
      */
    val kind: Kind = Kind.Eff ->: Kind.Star
  }

  /**
    * A type constructor that represents that a region type where the region argument has been
    * removed.
    *
    * I.e., The normal `Region[r]` type is `RegionWithoutRegion` where `r` has been removed.
    *
    * Warning: This is not part of the frontend; it only exists post Simplification.
    */
  @IntroducedBy(Simplifier.getClass)
  case object RegionWithoutRegion extends TypeConstructor {
    /**
      * The shape of a region is RegionWithoutRegion.
      */
    def kind: Kind = Kind.Star
  }

  /**
    * A type constructor which represents an erroneous type of the given `kind`.
    */
  case class Error(id: Int, kind: Kind) extends TypeConstructor

}
