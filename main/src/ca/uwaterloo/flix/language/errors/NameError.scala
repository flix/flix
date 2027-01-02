/*
 * Copyright 2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.language.ast.{Name, SourceLocation, Symbol, TypedAst}
import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.language.errors.Highlighter.highlight
import ca.uwaterloo.flix.util.Formatter

import java.nio.file.Path

/**
  * A common super-type for naming errors.
  */
sealed trait NameError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.NameError
}

object NameError {

  /**
    * An error raised to indicate a deprecated feature.
    *
    * @param loc the location of the deprecated feature.
    */
  case class Deprecated(loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5281

    def summary: String = "Deprecated feature."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Deprecated feature.
         |
         |${highlight(loc, "deprecated feature", fmt)}
         |
         |${underline("Tip:")} Enable with the '${cyan("--Xdeprecated")}' compiler flag.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the given `name` is defined multiple times.
    *
    * @param name the name.
    * @param loc1 the location of the first definition.
    * @param loc2 the location of the second definition.
    */
  case class DuplicateLowerName(name: String, loc1: SourceLocation, loc2: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5394

    def summary: String = s"Duplicate definition: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate definition: '${red(name)}'.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |
         |${underline("Explanation:")} Flix does not support overloading. You cannot define
         |two functions with the same name, even if their parameters differ.
         |
         |${underline("Possible fixes:")}
         |  - Put each definition into its own module.
         |  - Introduce a trait and implement two instances.
         |""".stripMargin
    }

    def loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate that the wildcard `name` occurs multiple times in the same rule.
    *
    * @param name the name of the wildcard, e.g. `_x`.
    * @param loc1 the location of the first occurrence.
    * @param loc2 the location of the second occurrence.
    */
  case class DuplicateWildcard(name: String, loc1: SourceLocation, loc2: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5395

    def summary: String = s"Duplicate wildcard '$name' in rule."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate wildcard '${red(name)}' in rule.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |
         |${underline("Explanation:")} A name prefixed with an underscore matches anything, so
         |its two occurrences are not joined. To join them, remove the underscore:
         |
         |    P(x, y) :- Edge(x, _z), Edge(_z, y).   // not OK
         |    P(x, y) :- Edge(x, z), Edge(z, y).     // OK
         |""".stripMargin
    }

    def loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate that the given `name` is defined multiple times.
    *
    * @param name the name.
    * @param loc1 the location of the first definition.
    * @param loc2 the location of the second definition.
    */
  case class DuplicateUpperName(name: String, loc1: SourceLocation, loc2: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5407

    def summary: String = s"Duplicate definition: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate definition: '${red(name)}'.
         |
         |${highlight(loc1, "first occurrence", fmt)}
         |
         |${highlight(loc2, "duplicate", fmt)}
         |""".stripMargin
    }

    def loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate that the module `name` is declared in more than one place.
    *
    * Each module must have exactly one declaration site in the program.
    *
    * @param name the fully qualified module name.
    * @param loc1 the location of the first declaration.
    * @param loc2 the location of the duplicate declaration.
    */
  case class DuplicateModule(name: String, loc1: SourceLocation, loc2: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5410

    def summary: String = s"Duplicate module: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Duplicate module: '${red(name)}'.
         |
         |${highlight(loc1, s"first declaration in ${loc1.source.name}", fmt)}
         |
         |${highlight(loc2, s"duplicate declaration in ${loc2.source.name}", fmt)}
         |
         |${underline("Explanation:")} A module may have only one declaration site
         |in the program. Reopening a module — either across files or as multiple
         |sibling blocks — is not allowed. Combine the declarations into a single
         |module body.
         |""".stripMargin
    }

    def loc: SourceLocation = loc1
  }

  /**
    * An error raised to indicate that the module `sym` is orphaned because the module `parentSym` does not exist.
    *
    * @param sym       the orphaned module symbol.
    * @param parentSym the missing parent module symbol.
    * @param loc       the location where the orphaned module is declared.
    */
  case class OrphanModule(sym: Symbol.ModuleSym, parentSym: Symbol.ModuleSym, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5512

    def summary: String = s"Orphaned module: '$sym' (missing parent '$parentSym')."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Orphaned module: '${magenta(sym.toString)}' (missing parent '${red(parentSym.toString)}').
         |
         |${highlight(loc, "orphaned module", fmt)}
         |
         |${underline("Explanation:")} A module cannot be declared without its parent module.
         |Declare the parent module first. For example:
         |
         |  // File A.flix
         |  mod A { ... }
         |
         |  // File A/B.flix
         |  mod A.B { ... }  // OK: parent 'A' exists
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a top-level module is named after the entry point class.
    *
    * @param ident The name of the module.
    */
  case class IllegalMainModule(ident: Name.Ident) extends NameError {
    def code: ErrorCode = ErrorCode.E5658

    def summary: String = s"Reserved module name: '${ident.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Reserved module name: '${red(ident.name)}'.
         |
         |${highlight(ident.loc, "reserved module name", fmt)}
         |""".stripMargin
    }

    def loc: SourceLocation = ident.loc
  }

  /**
    * An error raised to indicate that the module `qname` is declared in an unexpected file.
    *
    * @param qname The name of the module.
    * @param path  The actual path where the module is declared.
    * @param loc   The source location of the module declaration.
    */
  case class IllegalModuleFile(qname: Name.QName, path: Path, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5623

    def summary: String = s"Mismatched module and file: '$qname' in '$path'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched module and file: '${magenta(qname.toString)}' in '${red(path.toString)}'.
         |
         |${highlight(loc, "unexpected location", fmt)}
         |
         |${underline("Explanation:")} A module must be declared in a file that matches its name.
         |For example:
         |
         |  // File A.flix
         |  mod A { ... }      // OK
         |
         |  // File A/B.flix
         |  mod A.B { ... }    // OK
         |""".stripMargin
    }
  }


  /**
    * An error raised to indicate that the public module `ns` is declared inside another module.
    *
    * A public module must be declared at the top level of its own file.
    *
    * @param ns  the fully qualified name of the nested public module.
    * @param loc the location of the module name.
    */
  case class IllegalNestedPublicModule(ns: Name.NName, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5544

    def summary: String = s"Nested public module: '$ns'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val parts = Name.declaredParts(ns.parts)
      s""">> Nested public module: '${red(ns.toString)}'.
         |
         |${highlight(loc, "nested public module", fmt)}
         |
         |${underline("Explanation:")} A public module must be declared at the top level of its
         |own file, not inside another module. For example:
         |
         |  // File ${parts.mkString("/")}.flix
         |  pub mod ${parts.mkString(".")} { ... }
         |""".stripMargin
    }
  }
  /**
    * An error raised to indicate that the given `name` is a reserved name.
    *
    * @param name The reserved name with location.
    */
  case class IllegalReservedName(name: Name.Ident) extends NameError {
    def code: ErrorCode = ErrorCode.E5736

    def summary: String = s"Reserved name: '${name.name}' cannot be redefined."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Reserved name: '${red(name.name)}' cannot be redefined.
         |
         |${highlight(name.loc, "reserved identifier", fmt)}
         |
         |${underline("Explanation:")} Certain names are reserved for internal use and cannot
         |be used as identifiers. Choose a different name.
         |""".stripMargin
    }

    def loc: SourceLocation = name.loc
  }

  /**
    * An error raised to indicate a suspicious type variable name.
    *
    * @param name the name of the type variable.
    * @param loc  the location of the suspicious type variable.
    */
  case class SuspiciousTypeVarName(name: String, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5849

    def summary: String = s"Suspicious type variable: '$name'. Did you mean '${name.capitalize}'?"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Suspicious type variable: '${red(name)}'. Did you mean '${cyan(name.capitalize)}'?
         |
         |${highlight(loc, "possible typo", fmt)}
         |
         |${underline("Explanation:")} Type variables in Flix are lowercase, but '${red(name)}'
         |looks like the built-in type '${cyan(name.capitalize)}'.
         |
         |For example, '${cyan("Int32")}' is a built-in type whereas '${red("int32")}' is a type variable.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a companion is not the first declaration in its enclosing module.
    *
    * A companion is a declaration (enum, struct, effect, or trait) whose name matches its enclosing module.
    *
    * @param name the name of the companion.
    * @param loc  the location of the misplaced declaration.
    */
  case class CompanionMustBeFirst(name: String, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5975

    def summary: String = s"Companion '$name' must be the first declaration in its enclosing module."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Companion '${red(name)}' must be the first declaration in its enclosing module.
         |
         |${highlight(loc, "misplaced declaration", fmt)}
         |
         |${underline("Explanation:")} When a declaration shares its name with its enclosing module,
         |it is the companion of that module and must appear before all other declarations.
         |Move it to the top of the module.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the companion of a public module is not public.
    *
    * A companion is a declaration (enum, struct, effect, or trait) whose name matches its enclosing module.
    *
    * @param qname the qualified name of the enclosing module.
    * @param loc   the location of the name of the companion.
    */
  case class CompanionMustBePublic(qname: Name.QName, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5848

    def summary: String = s"Companion '${qname.ident.name}' of public module '$qname' must be 'pub'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Companion '${red(qname.ident.name)}' of public module '${red(qname.toString)}' must be '${red("pub")}'.
         |
         |${highlight(loc, "non-public companion", fmt)}
         |
         |${highlight(qname.loc, "public module", fmt)}
         |
         |${underline("Explanation:")} When a declaration shares its name with its enclosing module,
         |it is the companion of that module, and the two name the same entity. A companion must
         |be 'pub' exactly when its module is. Add 'pub' to the companion, or remove it from the module.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the companion of a non-public module is public.
    *
    * A companion is a declaration (enum, struct, effect, or trait) whose name matches its enclosing module.
    *
    * @param qname the qualified name of the enclosing module.
    * @param loc   the location of the name of the companion.
    */
  case class IllegalPublicCompanion(qname: Name.QName, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E9491

    def summary: String = s"Companion '${qname.ident.name}' of non-public module '$qname' cannot be 'pub'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Companion '${red(qname.ident.name)}' of non-public module '${red(qname.toString)}' cannot be '${red("pub")}'.
         |
         |${highlight(loc, "public companion", fmt)}
         |
         |${highlight(qname.loc, "non-public module", fmt)}
         |
         |${underline("Explanation:")} When a declaration shares its name with its enclosing module,
         |it is the companion of that module, and the two name the same entity. A companion must
         |be 'pub' exactly when its module is. Remove 'pub' from the companion, or add it to the module.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a top-level trait is marked as sealed.
    *
    * A sealed trait may only be implemented within its declaring module. A top-level
    * trait is declared in the root namespace, where any module is allowed to define
    * instances, so sealing it has no effect.
    *
    * @param name the name of the sealed top-level trait.
    * @param loc  the location of the trait declaration.
    */
  case class IllegalSealedTrait(name: String, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5990

    def summary: String = s"A top-level trait cannot be sealed: '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> A top-level trait cannot be sealed: '${red(name)}'.
         |
         |${highlight(loc, "sealed top-level trait", fmt)}
         |
         |${underline("Explanation:")} A sealed trait can only be implemented within its declaring
         |module. A top-level trait is declared in the root namespace, where any module is
         |allowed to define instances, so sealing it has no effect.
         |
         |Either remove the '${cyan("sealed")}' modifier or move the trait into a module.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a val's declared type has an unexpected polymorphic type variable.
    *
    * A `val` must be monomorphic: unlike a `def`, it has no type parameters that
    * could bind such a variable.
    *
    * @param name the name of the val.
    * @param tvar the name of the offending type variable.
    * @param loc  the location of the offending type variable.
    */
  case class IllegalPolymorphicVal(name: String, tvar: String, loc: SourceLocation) extends NameError {
    def code: ErrorCode = ErrorCode.E5991

    def summary: String = s"Polymorphic val: '$name' has an unexpected polymorphic type variable '$tvar'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Polymorphic val: '${red(name)}' has an unexpected polymorphic type variable '${red(tvar)}'.
         |
         |${highlight(loc, "unexpected polymorphic type variable", fmt)}
         |
         |${underline("Explanation:")} A val must have a monomorphic type. Unlike a function,
         |a val has no type parameters, so a type variable in its declared type cannot be bound.
         |""".stripMargin
    }
  }
}
