/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.Name.{Ident, NName}
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.util.InternalCompilerException

import java.util.Objects
import scala.collection.immutable.SortedSet

sealed trait Symbol

object Symbol {

  /**
    * The Assert effect.
    */
  val Assert: EffSym = mkEffSym(Name.RootNS, Ident("Assert", SourceLocation.Unknown))

  /**
    * The Debug effect.
    */
  val Debug: EffSym = mkEffSym(Name.RootNS, Ident("Debug", SourceLocation.Unknown))

  /**
    * The primitive effects defined in the Prelude.
    */
  val Chan: EffSym = mkEffSym(Name.RootNS, Ident("Chan", SourceLocation.Unknown))
  val IO: EffSym = mkEffSym(Name.RootNS, Ident("IO", SourceLocation.Unknown))
  val NonDet: EffSym = mkEffSym(Name.RootNS, Ident("NonDet", SourceLocation.Unknown))

  /**
    * The set of all primitive effects defined in the Prelude.
    */
  val PrimitiveEffs: SortedSet[EffSym] = SortedSet.from(List(
    Chan, IO, NonDet
  ))

  /**
    * Returns `true` if the given effect symbol is a primitive effect.
    */
  def isPrimitiveEff(sym: EffSym): Boolean = sym match {
    case Chan => true
    case IO => true
    case NonDet => true
    case _ => false
  }

  /**
    * The effect of reading from a region. Defined in the Prelude as `Read[r: Region]`.
    */
  val Read: EffSym = mkEffSym(Name.RootNS, Ident("Read", SourceLocation.Unknown))

  /**
    * The effect of writing to a region. Defined in the Prelude as `Write[r: Region]`.
    */
  val Write: EffSym = mkEffSym(Name.RootNS, Ident("Write", SourceLocation.Unknown))

  /**
    * Returns `true` if the given effect symbol is a heap effect, i.e. `Read` or `Write`.
    *
    * A heap effect is the only kind of effect with a `Region` parameter. Like a primitive effect it cannot be handled.
    */
  def isHeapEff(sym: EffSym): Boolean = sym match {
    case Read => true
    case Write => true
    case _ => false
  }

  /**
    * Parses the given String `s` into an effect symbol.
    *
    * The String must be a valid name of a primitive effect.
    */
  def parsePrimitiveEff(s: String): Symbol.EffSym = s match {
    case "Chan" => Chan
    case "IO" => IO
    case "NonDet" => NonDet
    case _ => throw InternalCompilerException(s"Unknown primitive effect: '$s'.", SourceLocation.Unknown)
  }

  /**
    * Returns a fresh def symbol based on the given symbol.
    */
  def freshDefnSym(sym: DefnSym)(implicit flix: Flix): DefnSym = {
    val id = Some(flix.genSym.freshId())
    new DefnSym(id, sym.namespace, sym.text, sym.loc)
  }

  /**
    * Returns a fresh enum symbol based on the given symbol.
    */
  def freshEnumSym(sym: EnumSym)(implicit flix: Flix): EnumSym = {
    val id = Some(flix.genSym.freshId())
    new EnumSym(id, sym.namespace, sym.text, sym.loc)
  }

  /**
    * Returns a fresh struct symbol based on the given symbol.
    */
  def freshStructSym(sym: StructSym)(implicit flix: Flix): StructSym = {
    val id = Some(flix.genSym.freshId())
    new StructSym(id, sym.namespace, sym.text, sym.loc)
  }

  /**
    * Returns a fresh hole symbol associated with the given source location `loc`.
    */
  def freshHoleSym(loc: SourceLocation)(implicit flix: Flix): HoleSym = {
    val id = flix.genSym.freshId()
    new HoleSym(Nil, "h" + id, loc)
  }

  /**
    * Returns a fresh variable symbol based on the given symbol.
    */
  def freshVarSym(sym: VarSym)(implicit flix: Flix): VarSym = {
    new VarSym(flix.genSym.freshId(), sym.text, sym.tvar, sym.boundBy, sym.loc)
  }

  /**
    * Returns a fresh variable symbol for the given identifier.
    */
  def freshVarSym(ident: Name.Ident, boundBy: BoundBy)(implicit scope: RegionScope, flix: Flix): VarSym = {
    new VarSym(flix.genSym.freshId(), ident.name, Type.freshVar(Kind.Star, ident.loc), boundBy, ident.loc)
  }

  /**
    * Returns a fresh variable symbol with the given text.
    */
  def freshVarSym(text: String, boundBy: BoundBy, loc: SourceLocation)(implicit scope: RegionScope, flix: Flix): VarSym = {
    new VarSym(flix.genSym.freshId(), text, Type.freshVar(Kind.Star, loc), boundBy, loc)
  }

  /**
    * Returns a fresh type variable symbol with the given text.
    */
  def freshKindedTypeVarSym(text: VarText, kind: Kind, loc: SourceLocation)(implicit scope: RegionScope, flix: Flix): KindedTypeVarSym = {
    new KindedTypeVarSym(flix.genSym.freshId(), text, kind, scope, loc)
  }

  /**
    * Returns a fresh type variable symbol with the given text.
    */
  def freshUnkindedTypeVarSym(text: VarText, loc: SourceLocation)(implicit scope: RegionScope, flix: Flix): UnkindedTypeVarSym = {
    new UnkindedTypeVarSym(flix.genSym.freshId(), text, scope, loc)
  }

  /**
    * Returns a label symbol with the given text.
    */
  def freshLabel(text: String)(implicit flix: Flix): LabelSym = {
    new LabelSym(flix.genSym.freshId(), text)
  }

  /**
    * Returns a fresh label symbol with the same text as the given label.
    */
  def freshLabel(sym: LabelSym)(implicit flix: Flix): LabelSym = {
    new LabelSym(flix.genSym.freshId(), sym.text)
  }

  /**
    * Returns a fresh region sym with the given text.
    */
  def freshRegionSym(ident: Ident)(implicit flix: Flix): RegionSym = {
    new RegionSym(flix.genSym.freshId(), ident.name, ident.loc)
  }

  /**
    * Returns the definition symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkDefnSym(ns: NName, ident: Ident): DefnSym = {
    new DefnSym(None, ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the definition symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkDefnSym(ns: NName, ident: Ident, id: Option[Int]): DefnSym = {
    new DefnSym(id, ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the definition symbol for the given fully qualified name.
    */
  def mkDefnSym(fqn: String): DefnSym = split(fqn) match {
    case None => new DefnSym(None, Nil, fqn, SourceLocation.Unknown)
    case Some((ns, name)) => new DefnSym(None, ns, name, SourceLocation.Unknown)
  }

  /**
    * Returns the definition symbol for the given fully qualified name and ID.
    */
  def mkDefnSym(fqn: String, id: Option[Int]): DefnSym = split(fqn) match {
    case None => new DefnSym(id, Nil, fqn, SourceLocation.Unknown)
    case Some((ns, name)) => new DefnSym(id, ns, name, SourceLocation.Unknown)
  }

  /**
    * Returns the val symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkValSym(ns: NName, ident: Ident): ValSym = {
    new ValSym(ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the enum symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkEnumSym(ns: NName, ident: Ident): EnumSym = {
    new EnumSym(None, ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the struct symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkStructSym(ns: NName, ident: Ident): StructSym = {
    new StructSym(None, ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the restrictable enum symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkRestrictableEnumSym(ns: NName, ident: Ident, cases: List[Ident]): RestrictableEnumSym = {
    new RestrictableEnumSym(ns.parts, ident.name, cases, ident.loc)
  }

  /**
    * Returns the enum symbol for the given fully qualified name.
    */
  def mkEnumSym(fqn: String): EnumSym = split(fqn) match {
    case None => new EnumSym(None, Nil, fqn, SourceLocation.Unknown)
    case Some((ns, name)) => new EnumSym(None, ns, name, SourceLocation.Unknown)
  }

  /**
    * Returns the case symbol for the given name `ident` in the given `enum`.
    */
  def mkCaseSym(sym: Symbol.EnumSym, ident: Ident, ordinal: Int): CaseSym = {
    new CaseSym(sym, ident.name, ordinal, ident.loc)
  }

  /**
    * Returns the struct field symbol for `name`.
    */
  def mkStructFieldSym(struct: Symbol.StructSym, name: Name.Label): StructFieldSym = {
    new StructFieldSym(struct, name.name, name.loc)
  }

  /**
    * Returns the restrictable case symbol for the given name `ident` in the given `enum`.
    */
  def mkRestrictableCaseSym(sym: Symbol.RestrictableEnumSym, ident: Ident): RestrictableCaseSym = {
    new RestrictableCaseSym(sym, ident.name, ident.loc)
  }

  /**
    * Returns the module symbol for the given fully qualified name.
    */
  def mkModuleSym(fqn: List[String]): ModuleSym = new ModuleSym(fqn, ModuleKind.Standalone)

  /**
    * Returns the trait symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkTraitSym(ns: NName, ident: Ident): TraitSym = {
    new TraitSym(ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the trait symbol for the given fully qualified name
    */
  def mkTraitSym(fqn: String): TraitSym = split(fqn) match {
    case None => new TraitSym(Nil, fqn, SourceLocation.Unknown)
    case Some((ns, name)) => new TraitSym(ns, name, SourceLocation.Unknown)
  }

  /**
    * Returns the hole symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkHoleSym(ns: NName, ident: Ident): HoleSym = {
    new HoleSym(ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the hole symbol for the given fully qualified name.
    */
  def mkHoleSym(fqn: String): HoleSym = split(fqn) match {
    case None => new HoleSym(Nil, fqn, SourceLocation.Unknown)
    case Some((ns, name)) => new HoleSym(ns, name, SourceLocation.Unknown)
  }

  /**
    * Returns the signature symbol for the given name `ident` in the trait associated with the given trait symbol `traitSym`.
    */
  def mkSigSym(traitSym: TraitSym, ident: Name.Ident): SigSym = {
    new SigSym(traitSym, ident.name, ident.loc)
  }

  /**
    * Returns the type alias symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkTypeAliasSym(ns: NName, ident: Ident): TypeAliasSym = {
    new TypeAliasSym(ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the associated type symbol for the given name `ident` in the trait associated with the given trait symbol `traitSym`.
    */
  def mkAssocTypeSym(traitSym: TraitSym, ident: Name.Ident): AssocTypeSym = {
    new AssocTypeSym(traitSym, ident.name, ident.loc)
  }

  /**
    * Returns the effect symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkEffSym(ns: NName, ident: Ident): EffSym = {
    new EffSym(ns.parts, ident.name, ident.loc)
  }

  /**
    * Returns the effect symbol of the effect family `ident` in the namespace `ns` with the cases `cases`.
    */
  def mkEffSym(ns: NName, ident: Ident, valueIdent: Ident, cases: List[Ident]): EffSym = {
    new EffSym(ns.parts, ident.name, ident.loc, Some(cases.map(_.name)), Some(valueIdent.name))
  }

  /**
    * Returns the symbol of the case `ident` of the effect family `eff`.
    */
  def mkEffCaseSym(eff: EffSym, ident: Ident): EffCaseSym = {
    new EffCaseSym(eff, ident.name, ident.loc)
  }

  /**
    * Returns the effect symbol for the given name `ident` in the given namespace `ns`.
    */
  def mkEffSym(fqn: String): EffSym = split(fqn) match {
    case None => new EffSym(Nil, fqn, SourceLocation.Unknown)
    case Some((ns, name)) => new EffSym(ns, name, SourceLocation.Unknown)
  }

  /**
    * Returns the operation symbol for the given name `ident` in the effect associated with the given effect symbol `effectSym`.
    */
  def mkOpSym(effectSym: EffSym, ident: Name.Ident): OpSym = {
    new OpSym(effectSym, ident.name, ident.loc)
  }

  /**
    * Returns a fresh uniquely generated name for a anonymous Java class.
    */
  def mkFreshAnonClassSym(loc: SourceLocation)(implicit flix: Flix): AnonClassSym = {
    val id = flix.genSym.freshId();
    new AnonClassSym(id, loc);
  }
  

  /**
    * Variable Symbol.
    *
    * @param id      the globally unique name of the symbol.
    * @param text    the original name, as it appears in the source code, of the symbol
    * @param tvar    the type variable associated with the symbol. This type variable always has kind `Star`.
    * @param boundBy the way the variable is bound.
    * @param loc     the source location associated with the symbol.
    */
  final class VarSym(val id: Int, val text: String, val tvar: Type.Var, val boundBy: BoundBy, val loc: SourceLocation) extends Ordered[VarSym] with Symbol {

    /**
      * Returns `true` if `this` symbol is a wildcard.
      */
    def isWild: Boolean = text.startsWith("_")

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: VarSym => this.id == that.id
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = id

    /**
      * Return the comparison of `this` symbol to `that` symbol.
      */
    override def compare(that: VarSym): Int = this.id.compare(that.id)

    /**
      * Human readable representation.
      */
    override def toString: String = text + Flix.Delimiter + id
  }

  /**
    * Kinded type variable symbol.
    */
  final class KindedTypeVarSym(val id: Int, val text: VarText, val kind: Kind, val scope: RegionScope, val loc: SourceLocation) extends Symbol with Ordered[KindedTypeVarSym] with Locatable with Sourceable {

    /**
      * Returns `true` if `this` variable is non-synthetic.
      */
    def isReal: Boolean = loc.isReal

    /**
      * Returns the same symbol with the given kind.
      */
    def withKind(newKind: Kind): KindedTypeVarSym = new KindedTypeVarSym(id, text, newKind, scope, loc)

    def withText(newText: VarText): KindedTypeVarSym = new KindedTypeVarSym(id, newText, kind, scope, loc)

    override def compare(that: KindedTypeVarSym): Int = that.id - this.id

    override def equals(that: Any): Boolean = that match {
      case tvar: KindedTypeVarSym => this.id == tvar.id
      case _ => false
    }

    override val hashCode: Int = id

    /**
      * Returns a string representation of the symbol.
      */
    override def toString: String = {
      val string = text match {
        case VarText.Absent => "tvar"
        case VarText.SourceText(s) => s
      }
      string + Flix.Delimiter + id
    }

    /**
      * Returns true if this symbol is a wildcard.
      */
    def isWild: Boolean = text match {
      case VarText.Absent => false
      case VarText.SourceText(s) => s.startsWith("_")
    }
  }

  /**
    * Unkinded type variable symbol.
    */
  final class UnkindedTypeVarSym(val id: Int, val text: VarText, val scope: RegionScope, val loc: SourceLocation) extends Symbol with Ordered[UnkindedTypeVarSym] with Locatable with Sourceable {

    /**
      * Ascribes this UnkindedTypeVarSym with the given kind.
      */
    def withKind(k: Kind): KindedTypeVarSym = new KindedTypeVarSym(id, text, k, scope, loc)

    override def compare(that: UnkindedTypeVarSym): Int = that.id - this.id

    override def equals(that: Any): Boolean = that match {
      case tvar: UnkindedTypeVarSym => this.id == tvar.id
      case _ => false
    }

    override val hashCode: Int = id

    /**
      * Returns a string representation of the symbol.
      */
    override def toString: String = {
      val string = text match {
        case VarText.Absent => "tvar"
        case VarText.SourceText(s) => s
      }
      string + Flix.Delimiter + id
    }
  }

  /**
    * Definition Symbol.
    */
  final class DefnSym(val id: Option[Int], val namespace: List[String], val text: String, val loc: SourceLocation) extends Sourceable with Locatable with Symbol with QualifiedSym {

    /**
      * Returns the name of `this` symbol.
      */
    def name: String = id match {
      case None => text
      case Some(i) => text + Flix.Delimiter + i
    }

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: DefnSym => this.id == that.id && this.namespace == that.namespace && this.text == that.text
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 5 * id.hashCode() + 7 * namespace.hashCode() + 11 * text.hashCode()

    /**
      * Human readable representation.
      */
    override val toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name
  }

  /**
    * Val Symbol.
    */
  final class ValSym(val namespace: List[String], val text: String, val loc: SourceLocation) extends Sourceable with Locatable with Symbol with QualifiedSym {

    /**
      * Returns the name of `this` symbol.
      */
    def name: String = text

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: ValSym => this.namespace == that.namespace && this.text == that.text
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * namespace.hashCode() + 11 * text.hashCode()

    /**
      * Human readable representation.
      */
    override val toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name
  }

  /**
    * Enum Symbol.
    */
  final class EnumSym(val id: Option[Int], val namespace: List[String], val text: String, val loc: SourceLocation) extends Sourceable with Symbol with QualifiedSym {

    /**
      * Returns the name of `this` symbol.
      */
    def name: String = id match {
      case None => text
      case Some(i) => text + Flix.Delimiter + i
    }

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: EnumSym => this.id == that.id && this.namespace == that.namespace && this.text == that.text
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 5 * id.hashCode() + 7 * namespace.hashCode() + 11 * text.hashCode()

    /**
      * Human readable representation.
      */
    override def toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name

    /**
      * Returns the source of `this` symbol.
      */
    override def src: Source = loc.source
  }

  /**
    * Struct Symbol.
    */
  final class StructSym(val id: Option[Int], val namespace: List[String], val text: String, val loc: SourceLocation) extends Sourceable with Symbol with QualifiedSym {

    /**
      * Returns the name of `this` symbol.
      */
    def name: String = id match {
      case None => text
      case Some(i) => text + Flix.Delimiter + i
    }

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: StructSym => this.id == that.id && this.namespace == that.namespace && this.text == that.text
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 5 * id.hashCode() + 7 * namespace.hashCode() + 11 * text.hashCode()

    /**
      * Human readable representation.
      */
    override def toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name

    /**
      * Returns the source of `this` symbol.
      */
    override def src: Source = loc.source
  }

  /**
    * Restrictable Enum Symbol.
    */
  final class RestrictableEnumSym(val namespace: List[String], val name: String, cases: List[Name.Ident], val loc: SourceLocation) extends Symbol with QualifiedSym {

    // NB: it is critical that this be either a lazy val or a def, since otherwise `this` is not fully instantiated

    /**
      * The universe of cases associated with this restrictable enum.
      */
    def universe: SortedSet[Symbol.RestrictableCaseSym] = cases.map(Symbol.mkRestrictableCaseSym(this, _)).to(SortedSet)

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: RestrictableEnumSym => this.namespace == that.namespace && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * namespace.hashCode() + 11 * name.hashCode

    /**
      * Human readable representation.
      */
    override def toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name
  }

  object CaseSym {
    /** The `ordinal` to use for a `CaseSym` that has no real one. Must be used consistently,
      * since `ordinal` is part of `CaseSym`'s equality.
      */
    val NoOrdinal: Int = -1
  }

  /**
    * Case Symbol.
    */
  final class CaseSym(val enumSym: Symbol.EnumSym, val name: String, val ordinal: Int, val loc: SourceLocation) extends Symbol with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: CaseSym => this.enumSym == that.enumSym && this.name == that.name && this.ordinal == that.ordinal
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(enumSym, name, Integer.valueOf(ordinal))

    /**
      * Human readable representation.
      */
    override def toString: String = enumSym.toString + "." + name + "#" + ordinal

    /**
      * The symbol's namespace.
      */
    def namespace: List[String] = enumSym.namespace :+ enumSym.name
  }

  /**
    * Struct Field Symbol.
    */
  final class StructFieldSym(val structSym: Symbol.StructSym, val name: String, val loc: SourceLocation) extends Symbol with QualifiedSym {

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: StructFieldSym => this.structSym == that.structSym && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(structSym, name)

    /**
      * Human readable representation.
      */
    override def toString: String = structSym.toString + "." + name

    /**
      * The symbol's namespace
      */
    def namespace: List[String] = structSym.namespace :+ structSym.name
  }

  /**
    * Restrictable Case Symbol.
    */
  final class RestrictableCaseSym(val enumSym: Symbol.RestrictableEnumSym, val name: String, val loc: SourceLocation) extends Symbol with Ordered[RestrictableCaseSym] with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: RestrictableCaseSym => this.enumSym == that.enumSym && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(enumSym, name)

    /**
      * Human readable representation.
      */
    override def toString: String = enumSym.toString + "." + name

    /**
      * The symbol's namespace.
      */
    def namespace: List[String] = enumSym.namespace :+ enumSym.name

    /**
      * Comparison.
      */
    override def compare(that: RestrictableCaseSym): Int = this.toString.compare(that.toString)

  }

  /**
    * Trait Symbol.
    */
  final class TraitSym(val namespace: List[String], val name: String, val loc: SourceLocation) extends Sourceable with Symbol with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: TraitSym => this.namespace == that.namespace && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * namespace.hashCode + 11 * name.hashCode

    /**
      * Human readable representation.
      */
    override def toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name

    /**
      * Returns the source of `this`.
      */
    override def src: Source = loc.source
  }

  /**
    * Signature Symbol.
    */
  final class SigSym(val trt: Symbol.TraitSym, val name: String, val loc: SourceLocation) extends Sourceable with Symbol with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: SigSym => this.trt == that.trt && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * trt.hashCode + 11 * name.hashCode

    /**
      * Human readable representation.
      */
    override def toString: String = trt.toString + "." + name

    /**
      * The symbol's namespace.
      */
    def namespace: List[String] = trt.namespace :+ trt.name

    /**
      * Returns the source of `this`.
      */
    override def src: Source = loc.source
  }

  /**
    * Label Symbol.
    */
  final class LabelSym(val id: Int, val text: String) extends Symbol {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: LabelSym => this.id == that.id
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * id

    /**
      * Human readable representation.
      */
    override def toString: String = text + Flix.Delimiter + id
  }

  /**
    * Hole Symbol.
    */
  final class HoleSym(val namespace: List[String], val name: String, val loc: SourceLocation) extends Symbol with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: HoleSym => this.namespace == that.namespace && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * namespace.hashCode() + 11 * name.hashCode()

    /**
      * Human readable representation.
      */
    override def toString: String = "?" + (if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name)
  }

  /**
    * TypeAlias Symbol.
    */
  final class TypeAliasSym(val namespace: List[String], val name: String, val loc: SourceLocation) extends Sourceable with Symbol with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: TypeAliasSym => this.namespace == that.namespace && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = 7 * namespace.hashCode() + 11 * name.hashCode

    /**
      * Human readable representation.
      */
    override def toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name

    /**
      * Returns the source of `this`.
      */
    override def src: Source = loc.source
  }

  /**
    * Associated Type Symbol.
    */
  final class AssocTypeSym(val trt: Symbol.TraitSym, val name: String, val loc: SourceLocation) extends Symbol with Ordered[AssocTypeSym] with QualifiedSym {

    /**
      * The symbol's namespace.
      */
    def namespace: List[String] = trt.namespace :+ trt.name

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: AssocTypeSym => this.trt == that.trt && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(trt, name)

    /**
      * Compares `this` and `that` assoc type sym.
      */
    override def compare(that: AssocTypeSym): Int =
      compareQualifiedName(this.namespace, this.name, that.namespace, that.name)

    /**
      * Human readable representation.
      */
    override def toString: String = trt.toString + "." + name

  }

  /**
    * Effect symbol.
    */
  final class EffSym(val namespace: List[String], val name: String, val loc: SourceLocation, val cases: Option[List[String]] = None, val valueName: Option[String] = None) extends Sourceable with Ordered[EffSym] with Symbol with QualifiedSym {

    /**
      * Returns `true` if this effect is an effect family, i.e. a restrictable effect with cases.
      *
      * Only the symbol created by the Namer knows its cases.
      */
    def isFamily: Boolean = cases.isDefined

    /**
      * Returns the cases of this (closed) effect family. Returns the empty set if this effect is not a family.
      */
    def universe: SortedSet[Symbol.EffCaseSym] =
      cases.getOrElse(Nil).map(c => new EffCaseSym(this, c, loc)).to(SortedSet)

    /**
      * Returns the source of `this`.
      */
    override def src: Source = loc.source

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: EffSym => this.namespace == that.namespace && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(namespace, name)

    /**
      * Compares `this` and `that` effect sym.
      */
    override def compare(that: EffSym): Int =
      compareQualifiedName(this.namespace, this.name, that.namespace, that.name)

    /**
      * Human readable representation.
      */
    override def toString: String = if (namespace.isEmpty) name else Name.nsToString(namespace) + "." + name
  }

  /**
    * Effect Case Symbol: a case of an effect family.
    */
  final class EffCaseSym(val eff: Symbol.EffSym, val name: String, val loc: SourceLocation) extends Symbol with Ordered[EffCaseSym] with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: EffCaseSym => this.eff == that.eff && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(eff, name)

    /**
      * Human readable representation.
      */
    override def toString: String = eff.toString + "." + name

    /**
      * The symbol's namespace.
      */
    def namespace: List[String] = eff.namespace :+ eff.name

    /**
      * Comparison.
      */
    override def compare(that: EffCaseSym): Int = this.toString.compare(that.toString)
  }

  /**
    * Effect Operation Symbol.
    */
  final class OpSym(val eff: Symbol.EffSym, val name: String, val loc: SourceLocation) extends Symbol with QualifiedSym {
    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: OpSym => this.eff == that.eff && this.name == that.name
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(eff, name)

    /**
      * Human readable representation.
      */
    override def toString: String = eff.toString + "." + name

    /**
      * The symbol's namespace.
      */
    def namespace: List[String] = eff.namespace :+ eff.name
  }

  /**
    * Region symbol.
    */
  final class RegionSym(val id: Int, val text: String, val loc: SourceLocation) extends Symbol with Ordered[RegionSym] {

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: Any): Boolean = obj match {
      case that: RegionSym => this.id == that.id
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(id)

    /**
      * Human-readable representation.
      */
    override def toString: String = text + id

    /**
      * Compares `this` and `that` region sym.
      */
    override def compare(that: RegionSym): Int = this.id.compare(that.id)
  }

  /**
    * Module symbol.
    */
  final class ModuleSym(val ns: List[String], val kind: ModuleKind) extends Symbol {
    /**
      * Returns `true` if this is the root module.
      */
    def isRoot: Boolean = ns.isEmpty

    /**
      * Optionally returns the parent module of `this` symbol.
      */
    def parent(): Option[ModuleSym] = ns.init match {
      case Nil => None
      case xs => Some(new ModuleSym(xs, ModuleKind.Standalone))
    }

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: scala.Any): Boolean = obj match {
      case that: ModuleSym => this.ns == that.ns
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(ns)

    /**
      * Human-readable representation.
      */
    override def toString: String = Name.nsToString(ns)

  }

    /**
    * Anonymous Java class symbol.
    */
  final class AnonClassSym(val id: Int, val loc: SourceLocation) extends Symbol with Locatable {

    /**
      * Returns `true` if this symbol is equal to `that` symbol.
      */
    override def equals(obj: Any): Boolean = obj match {
      case that: AnonClassSym => this.id == that.id
      case _ => false
    }

    /**
      * Returns the hash code of this symbol.
      */
    override val hashCode: Int = Objects.hash(id)

    /**
      * Human-readable representation.
      *
      * Note: This is not the name of the generated class. Use `GenAnonymousClasses.desc` for that.
      */
    override def toString: String = s"Anon$$$id"
  }

  /**
    * Optionally returns the namespace part and name of the given fully qualified string `fqn`.
    *
    * Returns `None` if the `fqn` is not qualified.
    */
  private def split(fqn: String): Option[(List[String], String)] = {
    val split = fqn.split('.')
    if (split.length < 2)
      return None
    val namespace = split.init.toList
    val name = split.last
    Some((namespace, name))
  }

  /**
    * Compares two qualified names — given as namespace segments plus a final name — without
    * allocating the joined strings. Orders by namespace segments lexicographically, then by name.
    */
  private def compareQualifiedName(ns1: List[String], name1: String, ns2: List[String], name2: String): Int = {
    var l1 = ns1
    var l2 = ns2
    while (l1.nonEmpty && l2.nonEmpty) {
      val c = l1.head.compareTo(l2.head)
      if (c != 0) return c
      l1 = l1.tail
      l2 = l2.tail
    }
    // Shorter namespace sorts first; equal-length namespaces fall back to the name.
    if (l1.nonEmpty) 1
    else if (l2.nonEmpty) -1
    else name1.compareTo(name2)
  }

}
