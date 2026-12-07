/*
 * Copyright 2021 Matthew Lutze
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.language.ast.{Kind, Name, SourceLocation, Symbol, TypedAst}
import ca.uwaterloo.flix.language.ast.shared.VarText
import ca.uwaterloo.flix.language.errors.Highlighter.highlight
import ca.uwaterloo.flix.language.fmt.Pretty
import ca.uwaterloo.flix.util.{Formatter, Grammar}

/**
  * A common super-type for kind errors.
  */
sealed trait KindError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.KindError
}

object KindError {

  /**
    * An error raised when a type parameter of an effect has a kind other than `Type`.
    *
    * @param sym        the effect symbol.
    * @param tparam     the name of the type parameter.
    * @param actualKind the kind of the type parameter.
    * @param loc        the location of the type parameter.
    */
  case class IllegalEffectTypeParamKind(sym: Symbol.EffSym, tparam: Name.Ident, actualKind: Kind, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3449

    def summary: String =
      s"Illegal kind '${Pretty.kind(actualKind).plain}' of type parameter '${tparam.name}' of effect '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Illegal kind '${Pretty.kind(actualKind).ansi(fmt)}' of type parameter '${red(tparam.name)}' of effect '${cyan(sym.name)}'.
         |
         |${highlight(loc, "type parameter must have kind 'Type'", fmt)}
         |
         |${underline("Explanation:")} Every type parameter of an effect must have kind 'Type'.
         |An effect cannot be parameterized by another kind, such as 'Eff' or 'Type -> Type'.
         |""".stripMargin
    }
  }

  /**
    * An error raised when an effect family does not have exactly one operation that takes one value of the family.
    *
    * @param sym the symbol of the effect family.
    * @param loc the location of the offending operation, or of the family if the number of operations is wrong.
    */
  case class IllegalEffectFamilyOperation(sym: Symbol.EffSym, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3471

    def summary: String =
      s"Illegal operation of the effect family '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val value = sym.valueName.getOrElse("Value")
      s""">> Illegal operation of the effect family '${cyan(sym.name)}'.
         |
         |${highlight(loc, s"expected one operation with one parameter of type '$value[i]'", fmt)}
         |
         |${underline("Explanation:")} An effect with cases has exactly one operation. The operation takes
         |exactly one argument: a value of the cases, at the index of the effect. For example:
         |
         |  eff ${sym.name}[i] {
         |      closed enum $value[i] { ... }
         |      def raise(v: $value[i]): Void
         |  }
         |
         |A handler of the effect dispatches on that value.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a type variable is applied as an effect constructor.
    *
    * @param sym the type variable symbol.
    * @param loc the location where the error occurred.
    */
  case class IllegalPolymorphicEffectConstructor(sym: Symbol.UnkindedTypeVarSym, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3442

    private val name = sym.text match {
      case VarText.Absent => "type variable"
      case VarText.SourceText(s) => s
    }

    def summary: String = s"Illegal polymorphic effect constructor '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Illegal polymorphic effect constructor '${red(name)}'.
         |
         |${highlight(loc, "effect constructor must be concrete", fmt)}
         |
         |${underline("Explanation:")} An effect constructor must refer to a declared effect.
         |A type variable such as '$name' cannot be applied to produce an effect, even
         |when it has a higher kind such as 'Type -> Eff'.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate wrong number of type arguments for an effect.
    *
    * @param sym           the effect symbol.
    * @param expectedArity the expected number of type arguments.
    * @param actualArity   the actual number of type arguments.
    * @param loc           the location where the error occurred.
    */
  case class MismatchedArityOfEffect(sym: Symbol.EffSym, expectedArity: Int, actualArity: Int, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3417

    private val expected = Grammar.n_things(expectedArity, "type argument")
    private val actual = Grammar.n_things(actualArity, "type argument")
    private val wasOrWere = if (actualArity == 1) "was" else "were"

    def summary: String =
      s"Mismatched arity: effect '${sym.name}' expects $expected but $actual $wasOrWere given."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched arity: effect '${cyan(sym.name)}' expects $expected but $actual $wasOrWere given.
         |
         |${highlight(loc, "wrong number of type arguments", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate wrong number of type arguments for an enum.
    *
    * @param sym           the enum symbol.
    * @param expectedArity the expected number of type arguments.
    * @param actualArity   the actual number of type arguments.
    * @param loc           the location where the error occurred.
    */
  case class MismatchedArityOfEnum(sym: Symbol.EnumSym, expectedArity: Int, actualArity: Int, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3414

    private val expected = Grammar.n_things(expectedArity, "type argument")
    private val actual = Grammar.n_things(actualArity, "type argument")
    private val wasOrWere = if (actualArity == 1) "was" else "were"

    def summary: String =
      s"Mismatched arity: enum '${sym.name}' expects $expected but $actual $wasOrWere given."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched arity: enum '${cyan(sym.name)}' expects $expected but $actual $wasOrWere given.
         |
         |${highlight(loc, "wrong number of type arguments", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate wrong number of type arguments for a struct.
    *
    * @param sym           the struct symbol.
    * @param expectedArity the expected number of type arguments.
    * @param actualArity   the actual number of type arguments.
    * @param loc           the location where the error occurred.
    */
  case class MismatchedArityOfStruct(sym: Symbol.StructSym, expectedArity: Int, actualArity: Int, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3421

    private val expected = Grammar.n_things(expectedArity, "type argument")
    private val actual = Grammar.n_things(actualArity, "type argument")
    private val wasOrWere = if (actualArity == 1) "was" else "were"

    def summary: String =
      s"Mismatched arity: struct '${sym.name}' expects $expected but $actual $wasOrWere given."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched arity: struct '${cyan(sym.name)}' expects $expected but $actual $wasOrWere given.
         |
         |${highlight(loc, "wrong number of type arguments", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate two incompatible kinds.
    *
    * @param k1  the first kind.
    * @param k2  the second kind.
    * @param loc the location where the error occurred.
    */
  case class MismatchedKinds(k1: Kind, k2: Kind, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3407

    override def summary: String = s"Mismatched kinds: '${Pretty.kind(k1).plain}' and '${Pretty.kind(k2).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched kinds: '${Pretty.kind(k1).ansi(fmt)}' and '${Pretty.kind(k2).ansi(fmt)}'.
         |
         |${highlight(loc, "mismatched kind usage", fmt)}
         |
         |First kind:  ${Pretty.kind(k1).ansi(fmt)}
         |Second kind: ${Pretty.kind(k2).ansi(fmt)}
         |
         |${underline("Explanation:")} A type variable must have a consistent kind throughout
         |its scope. For example:
         |
         |  def f(x: a): Int32 \\ a = ???
         |
         |Here 'a' is used as both a type (x: a) and an effect (\\ a), which is impossible.
         |""".stripMargin
    }
  }

  /**
    * An error describing a kind that doesn't match the expected kind.
    *
    * @param expectedKind the expected kind.
    * @param actualKind   the actual kind.
    * @param loc          the location where the error occurred.
    */
  case class UnexpectedKind(expectedKind: Kind, actualKind: Kind, loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3512

    override def summary: String = s"Unexpected kind: expected '${Pretty.kind(expectedKind).plain}', found '${Pretty.kind(actualKind).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected kind: expected '${Pretty.kind(expectedKind).ansi(fmt)}', found '${Pretty.kind(actualKind).ansi(fmt)}'.
         |
         |${highlight(loc, "has unexpected kind", fmt)}
         |
         |Expected: ${Pretty.kind(expectedKind).ansi(fmt)}
         |Actual:   ${Pretty.kind(actualKind).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised when an effect is found where a type is expected.
    *
    * @param loc the location where the error occurred.
    */
  case class UnexpectedEffect(loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3428

    def summary: String = "Unexpected kind: expected a type but found an effect."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected kind: expected a ${cyan("type")} but found an ${red("effect")}.
         |
         |${highlight(loc, "expected a type, not an effect", fmt)}
         |
         |${underline("Explanation:")} Types and effects are different kinds. A type like
         |'Int32' has kind 'Type', while an effect like 'IO' has kind 'Eff'.
         |An effect cannot be used where a type is expected.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a type is found where an effect is expected.
    *
    * @param loc the location where the error occurred.
    */
  case class UnexpectedType(loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3435

    def summary: String = "Unexpected kind: expected an effect but found a type."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected kind: expected an ${cyan("effect")} but found a ${red("type")}.
         |
         |${highlight(loc, "expected an effect, not a type", fmt)}
         |
         |${underline("Explanation:")} Types and effects are different kinds. A type like
         |'Int32' has kind 'Type', while an effect like 'IO' has kind 'Eff'.
         |A type cannot be used where an effect is expected.
         |""".stripMargin
    }
  }

  /**
    * An error resulting from a type whose kind cannot be inferred.
    *
    * @param loc The location where the error occurred.
    */
  case class UninferrableKind(loc: SourceLocation) extends KindError {
    def code: ErrorCode = ErrorCode.E3623

    override def summary: String = "Uninferrable kind: cannot determine kind from context."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Uninferrable kind: cannot determine kind from context.
         |
         |${highlight(loc, "uninferrable kind", fmt)}
         |
         |${underline("Explanation:")} The kind of this type cannot be determined from the
         |surrounding context. Add a kind annotation to resolve the ambiguity.
         |""".stripMargin
    }
  }

}
