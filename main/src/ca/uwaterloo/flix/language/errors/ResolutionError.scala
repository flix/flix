/*
 *  Copyright 2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.language.ast.shared.{AnchorPosition, LocalScope, Mountpoint, TraitUsageKind}
import ca.uwaterloo.flix.language.ast.{Kind, Name, SourceLocation, Symbol, TypedAst}
import ca.uwaterloo.flix.language.jvm.ClassDescs
import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.language.errors.Highlighter.highlight
import ca.uwaterloo.flix.util.{Formatter, Grammar}

import java.lang.constant.ClassDesc

/**
  * A common super-type for resolution errors.
  */
sealed trait ResolutionError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.ResolutionError
}

object ResolutionError {

  /**
    * An error raised to indicate a cycle in the trait hierarchy.
    *
    * @param path the super trait path from a trait to itself.
    * @param loc  the location where the error occurred.
    */
  case class CyclicTraitHierarchy(path: List[Symbol.TraitSym], loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9067

    def summary: String = s"Cyclic trait hierarchy: ${path.map(_.name).mkString(", ")}."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Cyclic trait hierarchy: ${red(path.map(_.name).mkString(", "))}.
         |
         |${highlight(loc, "cyclic inheritance", fmt)}
         |
         |${underline("Explanation:")} A trait cannot directly or indirectly extend itself.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a cycle in type aliases.
    *
    * @param path the type reference path from a type alias to itself.
    * @param loc  the location where the error occurred.
    */
  case class CyclicTypeAliases(path: List[Symbol.TypeAliasSym], loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9178

    def summary: String = s"Cyclic type aliases: ${path.map(_.name).mkString(", ")}."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Cyclic type aliases: ${red(path.map(_.name).mkString(", "))}.
         |
         |${highlight(loc, "cyclic type aliases", fmt)}
         |
         |${underline("Explanation:")} A type alias cannot directly or indirectly reference itself.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a duplicate associated type definition.
    *
    * @param sym  the associated type symbol.
    * @param loc1 the location of the first associated type definition.
    * @param loc2 the location of the second associated type definition.
    */
  case class DuplicateAssocTypeDef(sym: Symbol.AssocTypeSym, loc1: SourceLocation, loc2: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9281

    def summary: String = s"Duplicate associated type definition: $sym."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate associated type definition: ${red(sym.name)}.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |""".stripMargin
    }

    val loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate a duplicate definition in an instance.
    *
    * @param name the name of the duplicated definition.
    * @param sym  the trait symbol of the instance.
    * @param loc1 the location of the first definition.
    * @param loc2 the location of the second definition.
    */
  case class DuplicateInstanceDef(name: String, sym: Symbol.TraitSym, loc1: SourceLocation, loc2: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9290

    def summary: String = s"Duplicate definition '$name' in instance of trait '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate definition '${red(name)}' in instance of trait '${magenta(sym.name)}'.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |
         |${underline("Explanation:")} An instance can define each member of its trait at most once.
         |""".stripMargin
    }

    val loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate a duplicate derivation.
    *
    * @param sym  the trait symbol of the duplicate derivation.
    * @param loc1 the location of the first occurrence.
    * @param loc2 the location of the second occurrence.
    */
  case class DuplicateDerivation(sym: Symbol.TraitSym, loc1: SourceLocation, loc2: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9394

    def summary: String = s"Duplicate derivation: ${sym.name}"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate derivation '${red(sym.name)}'.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |""".stripMargin
    }

    def loc: SourceLocation = loc1

  }

  /**
    * An error raised to indicate a `new` struct expression provides an extra unknown field.
    *
    * @param sym   the symbol of the struct.
    * @param field the name of the extra field.
    * @param loc   the location where the error occurred.
    */
  case class ExtraStructFieldInNew(sym: Symbol.StructSym, field: Name.Label, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9407

    def summary: String = s"Unexpected field '$field' in new struct expression"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected field '${red(field.toString)}' in new struct expression.
         |
         |>> The struct '${cyan(sym.toString)}' does not declare a '${red(field.toString)}' field.
         |
         |${highlight(loc, "unexpected field", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that an associated type application is not allowed.
    *
    * @param loc the location where the error occurred.
    */
  case class IllegalAssocTypeApplication(loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9512

    def summary: String = "Unexpected associated type application."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected associated type application.
         |
         |${highlight(loc, "unexpected application", fmt)}
         |
         |${underline("Explanation:")} An associated type may only be applied to a type variable.
         |
         |  Elm[a]     // OK
         |  Elm[Int32] // not OK
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a `new` expression names a type that is not a Java class or interface.
    *
    * @param loc the location of the type.
    */
  case class IllegalNonJavaType(loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9623

    // The type as written in the source, if it fits on a single line.
    private val name: Option[String] = loc.text

    def summary: String = name match {
      case Some(t) => s"Unexpected non-Java type: '$t'. Expected a Java class or interface."
      case None => "Unexpected non-Java type. Expected a Java class or interface."
    }

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val headline = name match {
        case Some(t) => s">> Unexpected non-Java type: '${red(t)}'."
        case None => ">> Unexpected non-Java type."
      }
      s"""$headline
         |
         |${highlight(loc, "unexpected type", fmt)}
         |
         |${underline("Explanation:")} Expected a Java class or interface.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a signature does not include the trait's type parameter.
    *
    * @param sym  the symbol of the signature.
    * @param tvar the type variable of the trait.
    * @param loc  the location where the error occurred.
    */
  case class IllegalSignature(sym: Symbol.SigSym, tvar: Symbol.UnkindedTypeVarSym, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9736

    def summary: String = s"Unexpected signature which does not mention the type variable '${tvar.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected signature '${red(sym.name)}' which does not mention the type variable '${cyan(tvar.toString)}'.
         |
         |${highlight(loc, "unexpected signature", fmt)}
         |
         |${underline("Explanation:")} Every signature in a trait must mention the type variable of the trait.
         |
         |  trait T[a] {
         |      pub def f(x: a): a    // OK
         |      pub def g(): Int32    // not OK
         |  }
         |""".stripMargin
    }

  }

  /**
    * An error raised to indicate a super call outside of a 'new' object body.
    *
    * @param loc the location where the error occurred.
    */
  case class IllegalSuperCall(loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3596

    def summary: String = "Illegal super call outside of 'new' object body."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Illegal super call.
         |
         |${highlight(loc, "illegal super call", fmt)}
         |
         |Super calls can only appear directly inside a 'new' object body (not inside a lambda).
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the wildcard type `name` occurs multiple times in the same signature.
    *
    * @param name the name of the wildcard type, e.g. `_a`.
    * @param loc1 the location of the first occurrence.
    * @param loc2 the location of the second occurrence.
    */
  case class DuplicateWildType(name: String, loc1: SourceLocation, loc2: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9844

    def summary: String = s"Duplicate wildcard type '$name' in signature."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate wildcard type '${red(name)}' in signature.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |
         |${underline("Explanation:")} A type prefixed with an underscore stands for any type, so
         |its two occurrences are not the same type. To make them the same type, remove
         |the underscore:
         |
         |    def id(x: _a): _a = x   // not OK
         |    def id(x: a): a = x     // OK
         |""".stripMargin
    }

    def loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate that a wildcard type is used in an illegal position.
    *
    * @param ident the name of the wildcard type.
    * @param loc   the location where the error occurred.
    */
  case class IllegalWildType(ident: Name.Ident, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9843

    def summary: String = s"Unexpected wildcard type: '$ident'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected wildcard type: '${red(ident.toString)}'.
         |
         |${highlight(loc, "unexpected wildcard type", fmt)}
         |
         |${underline("Explanation:")} Wildcard types (types starting with an underscore) are
         |not allowed in this position.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a `put` struct expression attempts to modify an immutable field.
    *
    * @param field the immutable field.
    * @param loc   the location where the error occurred.
    */
  case class ImmutableField(field: Symbol.StructFieldSym, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9956

    def summary: String = s"Modification of immutable field '${field.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Modification of immutable field '${red(field.name)}' on '${cyan(field.structSym.toString)}'.
         |
         |${highlight(loc, "immutable field", fmt)}
         |
         |${underline("Explanation:")} Struct fields are immutable by default.
         |To allow modification, mark the field as mutable:
         |
         |  struct S[r] {
         |      x: Int32,         // immutable
         |      mut y: Int32      // mutable
         |  }
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Trait Error.
    *
    * @param sym the trait symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleTrait(sym: Symbol.TraitSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0124

    def summary: String = s"Inaccessible trait: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Trait '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible trait", fmt)}
         |
         |${underline("Tip:")} Mark the trait as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Def Error.
    *
    * @param sym the def symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleDef(sym: Symbol.DefnSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0237

    def summary: String = s"Inaccessible definition: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Definition '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible definition", fmt)}
         |
         |${underline("Tip:")} Mark the definition as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Effect Error.
    *
    * @param sym the effect symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleEffect(sym: Symbol.EffSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0348

    def summary: String = s"Inaccessible effect: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Effect '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible effect", fmt)}
         |
         |${underline("Tip:")} Mark the effect as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Enum Error.
    *
    * @param sym the enum symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleEnum(sym: Symbol.EnumSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0459

    def summary: String = s"Inaccessible enum: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Enum '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible enum", fmt)}
         |
         |${underline("Tip:")} Mark the enum as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Module Error.
    *
    * @param sym the module symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleModule(sym: Symbol.ModuleSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2544

    def summary: String = s"Inaccessible module: '${sym.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val parts = Name.declaredParts(sym.ns)
      s""">> Module '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible module", fmt)}
         |
         |${underline("Tip:")} Declare the module as 'pub' at the top level of its own file:
         |
         |  // File ${parts.mkString("/")}.flix
         |  pub mod ${parts.mkString(".")} { ... }
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Struct Error
    *
    * @param sym the struct symbol
    * @param ns  the namespace where the symbol is not accessible
    * @param loc the location where the error occurred
    */
  case class InaccessibleStruct(sym: Symbol.StructSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0562

    def summary: String = s"Inaccessible struct: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Struct '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible struct", fmt)}
         |
         |${underline("Tip:")} Mark the struct as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Restrictable Enum Error.
    *
    * @param sym the enum symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleRestrictableEnum(sym: Symbol.RestrictableEnumSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0673

    def summary: String = s"Inaccessible enum: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Enum '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible enum", fmt)}
         |
         |${underline("Tip:")} Mark the enum as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Sig Error.
    *
    * @param sym the sig symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleSig(sym: Symbol.SigSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0784

    def summary: String = s"Inaccessible signature: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Signature '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible signature", fmt)}
         |
         |${underline("Tip:")} Mark the signature as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * Inaccessible Type Alias Error.
    *
    * @param sym the type alias symbol.
    * @param ns  the namespace where the symbol is not accessible.
    * @param loc the location where the error occurred.
    */
  case class InaccessibleTypeAlias(sym: Symbol.TypeAliasSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0895

    def summary: String = s"Inaccessible type alias: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Type alias '${red(sym.toString)}' is not accessible from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "inaccessible type alias", fmt)}
         |
         |${underline("Tip:")} Mark the type alias as 'pub'.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a Java class is instantiated with struct-style fields.
    *
    * @param name the qualified name being instantiated.
    * @param loc  the location where the error occurred.
    */
  case class NewObjectWithStructFields(name: Name.QName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3741

    def summary: String = s"'${name.toString}' is a Java class. A new Java object expression cannot have struct fields."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> '${red(name.toString)}' is a Java class, not a struct.
         |
         |A new Java object expression cannot have struct fields.
         |
         |${highlight(loc, "unexpected struct fields", fmt)}
         |
         |${underline("Explanation:")} To implement a Java interface or extend a class, use:
         |
         |  new ${name.toString} { def method(...) = ... }
         |""".stripMargin
    }
  }

  /**
    * An error raised when a Java class is instantiated with a struct-style region.
    *
    * @param name the qualified name being instantiated.
    * @param loc  the location where the error occurred.
    */
  case class NewObjectWithStructRegion(name: Name.QName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E9364

    def summary: String = s"'${name.toString}' is a Java class. A new Java object expression cannot have a region."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> '${red(name.toString)}' is a Java class, not a struct.
         |
         |A new Java object expression cannot have a region.
         |
         |${highlight(loc, "unexpected struct region", fmt)}
         |
         |${underline("Explanation:")} To implement a Java interface or extend a class, use:
         |
         |  new ${name.toString} { def method(...) = ... }
         |""".stripMargin
    }
  }

  /**
    * An error raised when a Flix struct is instantiated with JVM-style constructors.
    *
    * @param name the qualified name being instantiated.
    * @param loc  the location where the error occurred.
    */
  case class NewStructWithObjectConstructors(name: Name.QName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E6285

    def summary: String = s"'${name.toString}' is a struct. A new struct expression must use struct syntax with a region and fields."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> '${red(name.toString)}' is a struct, not a Java class.
         |
         |A new struct expression cannot have JVM constructors.
         |
         |${highlight(loc, "unexpected JVM constructor", fmt)}
         |
         |${underline("Explanation:")} To create a struct, use:
         |
         |  new ${name.toString} @ region { field = value, ... }
         |""".stripMargin
    }
  }

  /**
    * An error raised when a Flix struct is instantiated with JVM-style methods.
    *
    * @param name the qualified name being instantiated.
    * @param loc  the location where the error occurred.
    */
  case class NewStructWithObjectMethods(name: Name.QName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1541

    def summary: String = s"'${name.toString}' is a struct. A new struct expression must use struct syntax with a region and fields."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> '${red(name.toString)}' is a struct, not a Java class.
         |
         |A new struct expression cannot have JVM methods.
         |
         |${highlight(loc, "unexpected JVM method", fmt)}
         |
         |${underline("Explanation:")} To create a struct, use:
         |
         |  new ${name.toString} @ region { field = value, ... }
         |""".stripMargin
    }
  }

  /**
    * An error raised when a Flix struct is instantiated without a region.
    *
    * @param name the qualified name being instantiated.
    * @param loc  the location where the error occurred.
    */
  case class NewStructWithoutRegion(name: Name.QName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E4311

    def summary: String = s"'${name.toString}' is a struct. A new struct expression must specify a region."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> '${red(name.toString)}' is a struct, but no region is given.
         |
         |A new struct expression must specify a region.
         |
         |${highlight(loc, "missing region", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error indicating that an effect operation is given too many arguments,
    * i.e. more arguments than the number of formal parameters it declares.
    *
    * @param op       the effect operation symbol.
    * @param expected the expected number of arguments (the operation's declared arity).
    * @param actual   the actual number of arguments given.
    * @param loc      the location where the error occurred.
    */
  case class OverAppliedOp(op: Symbol.OpSym, expected: Int, actual: Int, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0912

    def summary: String = s"Too many arguments for operation '${op.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Too many arguments for operation '${red(op.name)}'.
         |
         |Expected ${Grammar.n_things(expected, "argument")} but found $actual.
         |
         |${highlight(loc, s"expected $expected arguments", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error indicating that an effect operation is given too few arguments,
    * i.e. fewer arguments than the number of formal parameters it declares.
    *
    * @param op       the effect operation symbol.
    * @param expected the expected number of arguments (the operation's declared arity).
    * @param actual   the actual number of arguments given.
    * @param loc      the location where the error occurred.
    */
  case class UnderAppliedOp(op: Symbol.OpSym, expected: Int, actual: Int, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E0913

    def summary: String = s"Too few arguments for operation '${op.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Too few arguments for operation '${red(op.name)}'.
         |
         |Expected ${Grammar.n_things(expected, "argument")} but found $actual.
         |
         |${highlight(loc, s"expected $expected arguments", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error indicating that the number of arguments to a tag-pattern is mismatched.
    *
    * @param caze     the enum case symbol.
    * @param expected the expected number of terms.
    * @param actual   the actual number of patterns.
    * @param loc      the location where the error occurred.
    */
  case class MismatchedTagPatternArity(caze: Symbol.CaseSym, expected: Int, actual: Int, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1023

    def summary: String = s"Mismatched arity for tag '${caze.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched arity for tag '${red(caze.name)}'.
         |
         |Expected ${Grammar.n_things(expected, "argument")} but found $actual.
         |
         |${highlight(loc, s"expected $expected arguments", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a missing associated type definition.
    *
    * @param name the name of the missing associated type definition.
    * @param loc  the location of the instance symbol where the error occurred.
    */
  case class MissingAssocTypeDef(name: String, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1134

    def summary: String = s"Missing associated type definition: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing associated type definition: '${red(name)}'.
         |
         |${highlight(loc, "missing definition", fmt)}
         |
         |${underline("Explanation:")} Every instance must define all associated types declared
         |by the trait, unless the trait provides a default.
         |
         |  trait T[a] {
         |      type U: Type            // no default
         |      type V: Type = String   // has default
         |  }
         |
         |  instance T[Int32] {
         |      type U = String         // required
         |      // type V uses the default
         |  }
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a handler is missing a definition.
    *
    * @param sym the symbol of the missing definition.
    * @param loc the location where the error occurred.
    */
  case class MissingHandlerDef(sym: Symbol.OpSym, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1245

    def summary: String = s"Missing handler definition: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing handler definition '${red(sym.name)}' for effect '${cyan(sym.eff.name)}'.
         |
         |${highlight(loc, "missing handler definition", fmt)}
         |
         |${underline("Explanation:")} When handling an effect, you must provide definitions
         |for all its operations.
         |
         |  eff E {
         |      pub def op(): Unit
         |  }
         |
         |  run { ... } with handler E {
         |      def op() = ...  // required
         |  }
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a `new` struct expression is missing a field.
    *
    * @param sym   the symbol of the struct.
    * @param field the name of the missing field.
    * @param loc   the location where the error occurred.
    */
  case class MissingStructFieldInNew(sym: Symbol.StructSym, field: Name.Label, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1356

    def summary: String = s"Missing struct field '$field' in new struct expression."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing struct field '${red(field.toString)}' in new struct expression for struct '${cyan(sym.toString)}'.
         |
         |${highlight(loc, "missing field", fmt)}
         |
         |${underline("Explanation:")} When creating a new struct, all fields must be initialized.
         |For example:
         |
         |  struct S[r] { x: Int32, y: Int32 }
         |
         |  new S @ r { x = 1 }           // not OK: missing 'y'
         |  new S @ r { x = 1, y = 2 }    // OK
         |""".stripMargin
    }
  }

  /**
    * Sealed Trait Error.
    *
    * @param sym the trait symbol.
    * @param ns  the namespace from which the trait is sealed.
    * @param loc the location where the error occurred.
    */
  case class SealedTrait(sym: Symbol.TraitSym, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1467

    def summary: String = s"Sealed trait: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Trait '${red(sym.toString)}' is sealed from ${describeModule(ns, fmt)}.
         |
         |${highlight(loc, "sealed trait", fmt)}
         |
         |${underline("Explanation:")} A sealed trait can only be implemented within its declaring module.
         |
         |  mod M {
         |      pub sealed trait T[a]
         |      instance T[Int32]       // OK: same module
         |  }
         |  mod N {
         |      use M.T
         |      instance T[String]      // not OK: different module
         |  }
         |""".stripMargin
    }

  }

  /**
    * Undefined Associated Type Error.
    *
    * @param trt    the trait symbol.
    * @param assoc  the associated type.
    * @param assocs the available associated types on the trait.
    * @param loc    the location where the error occurred.
    */
  case class UndefinedAssocType(trt: Symbol.TraitSym, assoc: Name.QName, assocs: List[Symbol.AssocTypeSym], loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1578

    def summary: String = s"Undefined associated type: '$assoc'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined associated type '${red(assoc.toString)}' in trait '${cyan(trt.name)}'.
         |
         |${highlight(loc, "associated type not found", fmt)}
         |
         |${underline("Explanation:")} The trait does not declare an associated type with this name.
         |
         |The trait '${cyan(trt.name)}' defines the following associated types:
         |${assocs.map(s => s"  - '${cyan(s.name)}'").mkString("\n")}
         |""".stripMargin
    }
  }

  /**
    * Undefined Effect Error.
    *
    * @param qn  the unresolved effect.
    * @param ap  the anchor position.
    * @param ns  the current namespace.
    * @param scp the local scope.
    * @param loc the location where the error occurred.
    */
  case class UndefinedEffect(qn: Name.QName, ap: AnchorPosition, scp: LocalScope, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1689

    def summary: String = s"Undefined effect '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined effect '${red(qn.toString)}'.
         |
         |${highlight(loc, "effect not found", fmt)}
         |""".stripMargin
    }

  }

  /**
    * An error raised to indicate that a class name was not found.
    *
    * @param name the class name.
    * @param ap   the anchor position.
    * @param loc  the location of the class name.
    */
  case class UndefinedJvmClass(name: Name.Ident, ap: AnchorPosition, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1792

    def summary: String = s"Undefined Java class: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined Java class '${red(name.name)}'.
         |
         |${highlight(loc, "undefined class", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the class name in an import was not found.
    *
    * @param name the class name.
    * @param ap   the anchor position.
    * @param msg  the Java error message.
    * @param loc  the location of the class name.
    */
  case class UndefinedJvmImport(name: String, ap: AnchorPosition, msg: String, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1803

    def summary: String = s"Undefined Java class: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined Java class '${red(name)}'.
         |
         |${highlight(loc, "unknown import", fmt)}
         |
         |$msg$nestedClassHint
         |""".stripMargin
    }

    /**
      * Returns a hint on nested class syntax on its own line, or the empty string if the hint does not apply.
      */
    private def nestedClassHint: String = {
      if (raw".*\.[A-Z].*\.[A-Z].*".r matches name)
        s"\nStatic nested classes should be specified using '$$', e.g. java.util.Locale$$Builder"
      else
        ""
    }
  }

  /**
    * An error raised to indicate that a static field name was not found.
    *
    * @param clazz the class name.
    * @param field the field name.
    * @param loc   the location of the field access.
    */
  case class UndefinedJvmStaticField(clazz: ClassDesc, field: Name.Ident, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E1914

    def summary: String = s"Undefined static field: '${field.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined static field '${red(field.name)}' in class '${magenta(ClassDescs.binaryNameOf(clazz))}'.
         |
         |${highlight(loc, "field not found", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Undefined Kind Error.
    *
    * @param qn  the name.
    * @param ns  the current namespace.
    * @param loc the location where the error occurred.
    */
  case class UndefinedKind(qn: Name.QName, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2025

    def summary: String = s"Undefined kind: '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined kind '${red(qn.toString)}'.
         |
         |${highlight(loc, "kind not found", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Undefined Name Error.
    *
    * @param qn  the unresolved name.
    * @param ap  the anchor position.
    * @param scp the variables in the scope.
    * @param loc the location where the error occurred.
    */
  case class UndefinedName(qn: Name.QName, ap: AnchorPosition, scp: LocalScope, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2136

    def summary: String = s"Undefined name: '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined name '${red(qn.toString)}'.
         |
         |${highlight(loc, "name not found", fmt)}
         |""".stripMargin
    }

  }

  /**
    * Undefined Name Error (unrecoverable).
    *
    * @param qn  the unresolved name.
    * @param ns  the current namespace.
    * @param scp the variables in the scope.
    * @param loc the location where the error occurred.
    */
  case class UndefinedNameUnrecoverable(qn: Name.QName, ns: Name.NName, scp: LocalScope, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2247

    def summary: String = s"Undefined name: '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined name '${red(qn.toString)}'.
         |
         |${highlight(loc, "name not found", fmt)}
         |""".stripMargin
    }

  }

  /**
    * An error raised to indicate that a class/struct name was not found in a new expression.
    *
    * @param name the class/struct name.
    * @param ap   the anchor position.
    * @param scp  the local scope.
    * @param loc  the location of the class/struct name.
    */
  case class UndefinedNew(name: Name.Ident, ap: AnchorPosition, scp: LocalScope, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2358

    def summary: String = s"Undefined class or struct: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined class or struct '${red(name.name)}'.
         |
         |${highlight(loc, "not found", fmt)}
         |
         |${underline("Explanation:")} The 'new' expression requires a Java class or Flix struct.
         |
         |  import java.io.File
         |  new File("path")            // Java class (must be imported)
         |  new S @ r { x = 1 }         // Flix struct
         |""".stripMargin
    }
  }

  /**
    * Undefined Op Error.
    *
    * @param eff the effect symbol.
    * @param op  the qualified name of the operation.
    * @param ops the available operations in the effect.
    * @param loc the location where the error occurred.
    */
  case class UndefinedOp(eff: Symbol.EffSym, op: Name.QName, ops: List[Symbol.OpSym], ap: AnchorPosition, scp: LocalScope, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2469

    def summary: String = s"Undefined operation '${op.ident.name}' in effect '${eff.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined operation '${red(op.ident.name)}' in effect '${cyan(eff.name)}'.
         |
         |${highlight(loc, "operation not found", fmt)}
         |
         |${underline("Explanation:")} The effect does not declare an operation with this name.
         |
         |The effect '${cyan(eff.name)}' defines the following operations:
         |
         |${ops.map(o => s"  - '${cyan(o.name)}'").mkString("\n")}
         |""".stripMargin
    }
  }

  /**
    * Undefined Restrictable Tag Error.
    *
    * @param tag the tag.
    * @param ns  the current namespace.
    * @param loc the location where the error occurred.
    */
  case class UndefinedRestrictableTag(tag: String, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2572

    def summary: String = s"Undefined restrictable tag: '$tag'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined restrictable tag '${red(tag)}'.
         |
         |${highlight(loc, "tag not found", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Undefined Restrictable Type Error.
    *
    * @param qn  the name.
    * @param ns  the current namespace.
    * @param loc the location where the error occurred.
    */
  case class UndefinedRestrictableType(qn: Name.QName, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2683

    def summary: String = s"Undefined restrictable type: '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined restrictable type '${red(qn.toString)}'.
         |
         |${highlight(loc, "type not found", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Undefined Tag Error.
    *
    * @param qn  the tag.
    * @param ns  the current namespace.
    * @param loc the location where the error occurred.
    */
  case class UndefinedTag(qn: Name.QName, ap: AnchorPosition, scp: LocalScope, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2794

    def summary: String = s"Undefined tag: '$qn'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined tag '${red(qn.toString)}'.
         |
         |${highlight(loc, "tag not found", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Undefined Trait Error.
    *
    * @param qn           the unresolved trait.
    * @param traitUseKind the kind of trait use.
    * @param ap           the anchor position.
    * @param scp          the variables in the scope.
    * @param ns           the current namespace.
    * @param loc          the location where the error occurred.
    */
  case class UndefinedTrait(qn: Name.QName, traitUseKind: TraitUsageKind, ap: AnchorPosition, scp: LocalScope, ns: Name.NName, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2805

    def summary: String = s"Undefined trait: '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined trait '${red(qn.toString)}'.
         |
         |${highlight(loc, "trait not found", fmt)}
         |""".stripMargin
    }

  }

  /**
    * Undefined Type Error.
    *
    * @param qn      the name.
    * @param kindOpt the kind of the type.
    * @param ap      the enclosing module.
    * @param loc     the location where the error occurred.
    */
  case class UndefinedType(qn: Name.QName, kindOpt: Option[Kind], ap: AnchorPosition, scp: LocalScope, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E2916

    def summary: String = s"Undefined type: '${qn.toString}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined type '${red(qn.toString)}'.
         |
         |${highlight(loc, "type not found", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the type variable was not found.
    *
    * @param name the name of the type variable.
    * @param loc  the location of the undefined type variable.
    */
  case class UndefinedTypeVar(name: String, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3027

    def summary: String = s"Undefined type variable '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined type variable '${red(name)}'.
         |
         |${highlight(loc, "undefined type variable", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Undefined Use Error (unrecoverable).
    *
    * @param pkg the package the name was looked up in, if the use names one.
    * @param qn  the unresolved name.
    * @param ns  the current namespace.
    * @param env the variables in the scope.
    * @param loc the location where the error occurred.
    */
  case class UndefinedUse(pkg: Option[Name.Ident], qn: Name.QName, ns: Name.NName, env: Map[String, Symbol.VarSym], loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3138

    def summary: String = s"Undefined use: '$path'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined use '${red(path)}'.
         |
         |${highlight(loc, "name not found", fmt)}
         |""".stripMargin
    }

    /** The path as it was written, e.g. `flixball::Game.Board`. */
    private def path: String = pkg match {
      case Some(ident) => s"${ident.name}::$qn"
      case None => qn.toString
    }
  }

  /**
    * An error raised to indicate that the package of a use, e.g. `flixball` in `use flixball::Board`, is not defined.
    *
    * @param pkg       the unresolved package.
    * @param qn        the name that follows the package.
    * @param available the packages that are defined where the use occurs.
    * @param isModule  whether `pkg` names a module or a declaration with members, i.e. `::` was written where `.` was meant.
    * @param loc       the location where the error occurred.
    */
  case class UndefinedPackage(pkg: Name.Ident, qn: Name.QName, available: List[Mountpoint], isModule: Boolean, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3142

    def summary: String = s"Undefined package: '${pkg.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined package '${red(pkg.name)}'.
         |
         |${highlight(loc, "package not found", fmt)}
         |
         |${underline("Explanation:")} $explanation
         |""".stripMargin
    }

    private def explanation: String =
      if (isModule) {
        s"""'${pkg.name}' is not a package. A '::' only follows a package.
           |Everything else is separated by '.':
           |
           |  use ${pkg.name}.$qn
           |""".stripMargin
      } else if (available.isEmpty) {
        "No packages are available here. A package is a dependency mounted in 'flix.toml'."
      } else {
        s"The packages available here are: ${available.sorted.map(m => s"'$m'").mkString(", ")}."
      }
  }

  /**
    * An error raised to indicate an under-applied associated type.
    *
    * @param sym the associated type.
    * @param loc the location where the error occurred.
    */
  case class UnderAppliedAssocType(sym: Symbol.AssocTypeSym, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3249

    def summary: String = s"Under-applied associated type '${sym.name}' in trait '${sym.trt.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Under-applied associated type '${red(sym.name)}' in trait '${cyan(sym.trt.name)}'.
         |
         |${highlight(loc, "under-applied associated type", fmt)}
         |
         |${underline("Explanation:")} Associated types must be fully applied.
         |
         |  trait T[a] {
         |      type S[a]: Type
         |  }
         |  def f(x: T.S): Unit = ...      // not OK: T.S is under-applied
         |  def f(x: T.S[a]): Unit = ...   // OK
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a generic Java type is used without type arguments.
    *
    * @param clazz         the Java class.
    * @param expectedArity the number of type arguments expected.
    * @param loc           the location where the error occurred.
    */
  case class IllegalRawJavaType(clazz: ClassDesc, expectedArity: Int, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3692

    private val name = ClassDescs.simpleNameOf(clazz)
    private val expected = Grammar.n_things(expectedArity, "type argument")
    private val example = s"$name[${List.fill(expectedArity)("t").mkString(", ")}]"

    def summary: String =
      s"Missing type arguments: '$name' expects $expected."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing type arguments: '${red(name)}' expects $expected.
         |
         |${highlight(loc, "missing type arguments", fmt)}
         |
         |${underline("Explanation:")} Java generic types cannot be used without type arguments.
         |Use '${cyan(example)}' instead of '${red(name)}'.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an under-applied type alias.
    *
    * @param sym the type alias.
    * @param loc the location where the error occurred.
    */
  case class UnderAppliedTypeAlias(sym: Symbol.TypeAliasSym, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3352

    def summary: String = s"Under-applied type alias: '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Under-applied type alias '${red(sym.name)}'.
         |
         |${highlight(loc, "under-applied type alias", fmt)}
         |
         |${underline("Explanation:")} Type aliases must be fully applied.
         |
         |  type alias T[a] = ...
         |  def f(x: T): Unit = ...          // not OK: T is under-applied
         |  def f(x: T[Int32]): Unit = ...   // OK
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an undefined struct in a `new S { ... } @ r` expression.
    *
    * @param name the name of the undefined struct.
    * @param loc  the location where the error occurred.
    */
  case class UndefinedStruct(name: Name.QName, ap: AnchorPosition, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3463

    def summary: String = s"Undefined struct"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined struct '${red(name.toString)}'.
         |
         |${highlight(loc, "undefined struct", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an undefined struct field in a struct get or struct put expression.
    *
    * @param struct the optional symbol of the struct.
    * @param field  the name of the missing field.
    * @param loc    the location where the error occurred.
    */
  case class UndefinedStructField(struct: Option[Symbol.StructSym], field: Name.Label, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3574

    def summary: String = s"Undefined struct field '$field'$structMessage"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined struct field '${red(field.toString)}'$structMessage.
         |
         |${highlight(loc, "undefined field", fmt)}
         |""".stripMargin
    }

    private def structMessage: String = struct match {
      case Some(sym) => s" on struct '$sym'."
      case None => ""
    }
  }

  /**
    * An error raised to indicate that a JVM annotation name could not be resolved to a Java class.
    *
    * @param name the annotation name.
    * @param loc  the location where the error occurred.
    */
  case class UndefinedJvmAnnotation(name: String, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3906

    def summary: String = s"Undefined JVM annotation '@$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Undefined JVM annotation '${red("@" + name)}'.
         |
         |${highlight(loc, "undefined annotation", fmt)}
         |
         |${underline("Explanation:")} The annotation name could not be resolved
         |to a Java class. Make sure to import the annotation class,
         |e.g. 'import org.example.MyAnnotation'.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a resolved class is not a Java annotation type.
    *
    * @param name the class name.
    * @param loc  the location where the error occurred.
    */
  case class IllegalNonJavaAnnotation(name: String, loc: SourceLocation) extends ResolutionError {
    def code: ErrorCode = ErrorCode.E3907

    def summary: String = s"'$name' is not a Java annotation type."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> '${red(name)}' is not a Java annotation type.
         |
         |${highlight(loc, "not an annotation", fmt)}
         |
         |${underline("Explanation:")} Only Java annotation types (declared with
         |@interface) can be used as JVM annotations on methods.
         |""".stripMargin
    }
  }

  /**
    * Returns the phrase that names the module `ns` in a message, e.g. "the module 'A.B'".
    *
    * The root module has no name, so it is called "the root module" rather than "the module ''".
    */
  private def describeModule(ns: Name.NName, fmt: Formatter): String =
    if (ns.isRoot) "the root module" else s"the module '${fmt.cyan(ns.toString)}'"
}
