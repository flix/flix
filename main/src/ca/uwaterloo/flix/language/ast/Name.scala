/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.language.ast.shared.{Origin, PackageId}

object Name {

  /**
    * The root namespace.
    */
  val RootNS: NName = NName(Nil, SourceLocation.Unknown)

  /**
    * The prefix of the name that a struct field is declared under.
    *
    * A struct field `x` is declared as `€x`, so that it does not collide with a declaration of
    * another kind that is named `x`.
    *
    * No name in a program can start with the prefix, because the lexer does not allow it in a name.
    */
  val StructFieldPrefix: String = "€"

  /**
    * Returns the namespace the declarations of the package `id` are named under: its canonical root.
    */
  def packageRoot(id: PackageId): NName = mkUnlocatedNName(List(id.canonicalRoot))

  /**
    * Returns the namespace the declarations of a source of the given `origin` are named under.
    *
    * A package is named under its own root, so that its declarations are reached through a mount
    * rather than by sharing a namespace with every other package. Everything else, the user's own
    * code and the bundled library, is named under [[RootNS]].
    */
  def rootOf(origin: Origin): NName = origin match {
    case Origin.Package(id) => packageRoot(id)
    case Origin.User => RootNS
    case Origin.Library => RootNS
    case Origin.Unknown => RootNS
  }

  /**
    * Returns the given string `fqn` as a qualified name.
    */
  def mkQName(fqn: String, loc: SourceLocation = SourceLocation.Unknown): QName = {
    val split = fqn.split('.')
    if (split.length == 1)
      return QName(Name.RootNS, Ident(fqn, loc), loc)
    val parts = split.init.toList
    val name = split.last
    mkQName(parts, name, loc)
  }

  /**
    * Creates a qualified name from the given namespace `ns` and name `name`.
    */
  def mkQName(ns: List[String], name: String, loc: SourceLocation): QName = {
    val nname = NName(ns.map(t => Name.Ident(t, loc)), loc)
    val ident = Ident(name, loc)
    QName(nname, ident, loc)
  }

  /**
    * Converts the given identifier `ident` to a label.
    */
  def mkLabel(ident: Ident): Label = Label(ident.name, ident.loc)

  /**
    * Converts the given identifier `ident` to a predicate name.
    */
  def mkPred(ident: Ident): Pred = Pred(ident.name, ident.loc)

  /**
    * Builds an unlocated name from the given namespace parts.
    */
  def mkUnlocatedNName(parts: List[String]): NName = {
    val idents = parts.map(Ident(_, SourceLocation.Unknown))
    NName(idents, SourceLocation.Unknown)
  }

  /**
    * Builds an unlocated name from the given namespace parts.
    *
    * The source location of each part is Unknown, but the source location of the entire NName is known.
    */
  def mkUnlocatedNNameWithLoc(parts: List[String], loc: SourceLocation): NName = {
    val idents = parts.map(Ident(_, SourceLocation.Unknown))
    NName(idents, loc)
  }

  /**
    * Returns true if the given string represents a wildcard name.
    */
  def isWild(name: String): Boolean = name.startsWith("_")

  /**
    * Identifier.
    *
    * @param name the identifier string.
    * @param loc  the source location of the identifier.
    */
  case class Ident(name: String, loc: SourceLocation) {
    /**
      * Returns `true`if `this` identifier is a wildcard.
      */
    def isWild: Boolean = name.startsWith("_")

    /**
      * Returns `true` if `this` identifier is uppercase.
      */
    def isUpper: Boolean = name.nonEmpty && name.charAt(0).isUpper

    /**
      * Returns `true` if `this` identifier is lowercase.
      */
    def isLower: Boolean = name.charAt(0).isLower

    /**
      * Two identifiers are equal if they have the same name.
      */
    override def hashCode(): Int = name.hashCode

    /**
      * Two identifiers are equal if they have the same name.
      */
    override def equals(o: Any): Boolean = o match {
      case that: Ident => this.name == that.name
      case _ => false
    }

    /**
      * Human readable representation.
      */
    override def toString: String = name
  }

  /**
    * Namespace.
    *
    * @param idents the identifiers of the namespace.
    * @param loc    the source location of the namespace.
    */
  /**
    * Returns the namespace `parts` as it is shown to a reader.
    *
    * A package is named under a root that cannot be written in source, so the root is shown as the
    * identifier of the package instead of as the name the compiler gives it.
    */
  def nsToString(parts: List[String]): String = parts match {
    case Nil => ""
    case head :: rest => (PackageId.ofCanonicalRoot(head).map(_.toString).getOrElse(head) :: rest).mkString(".")
  }

  /**
    * Returns the namespace `parts` as it is written where it is declared.
    *
    * A package is named under a root that is never written in source, so the root is dropped and
    * what remains is the name relative to the package root.
    */
  def declaredParts(parts: List[String]): List[String] = parts match {
    case head :: rest if PackageId.ofCanonicalRoot(head).isDefined => rest
    case _ => parts
  }

  case class NName(idents: List[Ident], loc: SourceLocation) {
    /**
      * Returns `true` if this is the root namespace.
      */
    def isRoot: Boolean = idents.isEmpty

    /**
      * Returns the string parts of the namespace.
      */
    def parts: List[String] = idents.map(_.name)

    /**
      * Returns if the namespace is empty.
      */
    def isEmpty: Boolean = idents.isEmpty

    /**
      * Returns if the namespace is non-empty.
      */
    def nonEmpty: Boolean = idents.nonEmpty

    /**
      * Returns all prefixes of `this` namespace.
      */
    def prefixes: List[Name.NName] = idents.inits.map(ids => NName(ids, loc)).toList.reverse

    /**
      * Returns `true` if `this` namespace equals `that`.
      */
    override def equals(o: scala.Any): Boolean = o match {
      case that: NName => this.parts == that.parts
      case _ => false
    }

    /**
      * Returns the hash code of `this` namespace.
      */
    override def hashCode(): Int = parts.hashCode()

    /**
      * Human readable representation.
      */
    override def toString: String = nsToString(parts)
  }

  /**
    * Qualified Name.
    *
    * @param namespace    the namespace
    * @param ident        the identifier.
    * @param loc          the source location of the qualified name.
    *
    * Note that the ident could be empty if there is a trailing dot.
    *
    * Example:
    *   - "A.B.Color" -> namespace = ["A", "B"], ident = "Color"
    *   - "A.B." -> namespace = ["A", "B"], ident = ""
    */
  case class QName(namespace: NName, ident: Ident, loc: SourceLocation) {
    /**
      * Returns `true` if this name is unqualified (i.e. has no namespace).
      */
    def isUnqualified: Boolean = namespace.isRoot


    /**
      * Human readable representation.
      */
    override def toString: String = if (isUnqualified) ident.toString else namespace.toString + "." + ident
  }

  /**
    * The name of a label.
    *
    * @param name the name of the label.
    * @param loc  the specific occurrence of the name.
    */
  case class Label(name: String, loc: SourceLocation) {

    /**
      * Two label names are equal if their names are the same.
      */
    override def equals(o: Any): Boolean = o match {
      case that: Label => this.name == that.name
      case _ => false
    }

    /**
      * Two label names are equal if their names are the same.
      */
    override def hashCode(): Int = name.hashCode

    /**
      * Human readable representation.
      */
    override def toString: String = name
  }

  /**
   * The name of a struct field.
   *
   * @param name the name of the struct field.
   * @param loc  the specific occurrence of the name.
   */
  case class StructField(name: String, loc: SourceLocation) {

    /**
     * Two struct field names are equal if their names are the same.
     */
    override def equals(o: Any): Boolean = o match {
      case that: StructField => this.name == that.name
      case _ => false
    }

    /**
     * Two struct field names are equal if their names are the same.
     */
    override def hashCode(): Int = name.hashCode

    /**
     * Human readable representation.
     */
    override def toString: String = name
  }

  /**
    * The name of a predicate.
    *
    * @param name the name of the predicate.
    * @param loc  the specific occurrence of the name.
    */
  case class Pred(name: String, loc: SourceLocation) {

    /**
      * Two predicate names are equal if their names are the same.
      */
    override def equals(o: Any): Boolean = o match {
      case that: Pred => this.name == that.name
      case _ => false
    }

    /**
      * Two predicate names are equal if their names are the same.
      */
    override def hashCode(): Int = name.hashCode

    /**
      * Human readable representation.
      */
    override def toString: String = name
  }

  /**
   * The name of a field.
   *
   * @param name the name of the struct field.
   * @param loc  the specific occurrence of the name.
   */
  case class Field(name: String, loc: SourceLocation) {

    /**
     * Two label names are equal if their names are the same.
     */
    override def equals(o: Any): Boolean = o match {
      case that: Label => this.name == that.name
      case _ => false
    }

    /**
     * Two label names are equal if their names are the same.
     */
    override def hashCode(): Int = name.hashCode

    /**
     * Human readable representation.
     */
    override def toString: String = name
  }

  /**
    * Java Name.
    *
    * @param fqn the fully qualified name.
    * @param loc the source location of the name.
    */
  case class JavaName(fqn: Seq[String], loc: SourceLocation) {

    /**
      * Human readable representation.
      */
    override def toString: String = fqn.mkString(".")
  }
}
