/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.language.ast.shared.QualifiedSym
import ca.uwaterloo.flix.language.ast.{SourceLocation, Symbol, TypedAst}
import ca.uwaterloo.flix.language.errors.Highlighter.highlight
import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.util.Formatter

/** A common super-type for termination errors. */
sealed trait TerminationError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.TerminationError
}

object TerminationError {

  /**
    * An error raised when a forbidden expression appears in a @Terminates function.
    *
    * @param sym the symbol of the function.
    * @param loc the source location of the forbidden expression.
    */
  case class ForbiddenExpression(sym: QualifiedSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9983

    def summary: String = s"Forbidden expression in @Terminates function '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Forbidden expression in @Terminates function '${magenta(sym.name)}'.
         |
         |${highlight(loc, "forbidden expression", fmt)}
         |
         |${underline("Explanation:")} A function annotated with @Terminates must not use features
         |that could break the termination guarantee.
         |""".stripMargin
    }
  }

  /**
    * An error raised when the decreasing argument's type is not strictly positive.
    *
    * @param sym     the symbol of the function.
    * @param caseSym the enum case that contains a recursive occurrence in a negative position.
    * @param loc     the source location of the type.
    */
  case class NonStrictlyPositiveType(sym: QualifiedSym, caseSym: Symbol.CaseSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9972

    def summary: String = s"Non-strictly positive type in '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Non-strictly positive type in '${magenta(sym.name)}'.
         |
         |${highlight(loc, "non-strictly positive type", fmt)}
         |
         |The enum case '${red(caseSym.name)}' contains a recursive occurrence in a negative position.
         |
         |${highlight(caseSym.loc, "negative occurrence", fmt)}
         |
         |${underline("Explanation:")} A function annotated with @Terminates requires that any
         |type used for structural recursion is strictly positive. A type is not strictly
         |positive if it contains a recursive occurrence in a negative position (e.g.,
         |to the left of an arrow in a function type).
         |""".stripMargin
    }
  }

  /**
    * An error raised when a recursive call is not on a strict substructure of a formal parameter.
    *
    * @param sym  the symbol of the function.
    * @param args per-argument diagnostics explaining why the call is non-structural.
    * @param loc  the source location of the recursive call.
    */
  case class NonStructuralRecursion(sym: QualifiedSym, args: List[TerminationError.ArgInfo], loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9961

    def summary: String = s"Non-structural recursion in '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*

      val headers = List("Parameter", "Argument", "Status")

      def statusText(info: TerminationError.ArgInfo): String = info.status match {
        case TerminationError.ArgStatus.Decreasing        => s"strict sub (decreasing)"
        case TerminationError.ArgStatus.NotAVariable      => s"not a variable"
        case TerminationError.ArgStatus.Untracked         => s"untracked variable"
        case TerminationError.ArgStatus.AliasOf(p)        => s"alias of '${p.text}' (not destructured)"
        case TerminationError.ArgStatus.WrongParam(p)     => s"strict sub of '${p.text}' (wrong position)"
      }

      val rows = args.map(a => List(a.paramName, a.argText, statusText(a)))
      val formatters: List[String => String] = List(
        identity,
        identity,
        s => if (s.contains("decreasing")) green(s) else red(s)
      )

      val tableStr = fmt.table(headers, formatters, rows)

      s""">> Non-structural recursion in '${magenta(sym.name)}'.
         |
         |${highlight(loc, "non-structural recursive call", fmt)}
         |
         |$tableStr
         |
         |${underline("Explanation:")} A function annotated with @Terminates must be structurally
         |recursive. Every recursive call must pass a strict substructure of a formal
         |parameter as an argument. A strict substructure is a variable bound inside a
         |pattern match on the parameter (e.g. the tail of a list).
         |""".stripMargin
    }
  }

  /**
    * An error raised when a self-recursive call in a `@Tailrec` function is not in tail position.
    *
    * @param sym the symbol of the function.
    * @param loc the source location of the non-tail recursive call.
    */
  case class NonTailRecursiveCall(sym: Symbol.DefnSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9939

    def summary: String = s"Non-tail recursive call in @Tailrec function '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Non-tail recursive call in @Tailrec function '${magenta(sym.name)}'.
         |
         |${highlight(loc, "non-tail recursive call", fmt)}
         |
         |${underline("Explanation:")} A function annotated with @Tailrec must only call itself
         |in tail position. This call is not in tail position because its result is used
         |in a further computation (e.g. passed to another function or combined with
         |another expression).
         |""".stripMargin
    }
  }

  /**
    * An error raised when a self-recursive call in a `@Tailrec` function is inside a lambda.
    *
    * @param sym the symbol of the function.
    * @param loc the source location of the recursive call.
    */
  case class RecursiveCallInLambda(sym: Symbol.DefnSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9940

    def summary: String = s"Recursive call inside a lambda in @Tailrec function '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Recursive call inside a lambda in @Tailrec function '${magenta(sym.name)}'.
         |
         |${highlight(loc, "recursive call inside a lambda", fmt)}
         |
         |${underline("Explanation:")} A function annotated with @Tailrec must only call itself
         |in its own tail position. This call is inside a lambda, so it runs when the
         |lambda is applied, not as the last step of '${sym.name}'.
         |
         |@Tailrec only checks direct self-recursion. Flix eliminates every tail call,
         |so a function written in continuation-passing style can run in constant stack
         |without the annotation.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a `@Terminates` function calls a def that is not annotated with `@Terminates`.
    *
    * @param sym       the symbol of the enclosing `@Terminates` function.
    * @param calledSym the symbol of the called non-`@Terminates` function.
    * @param loc       the source location of the call.
    */
  case class NonTerminatingCall(sym: QualifiedSym, calledSym: Symbol.DefnSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9950

    def summary: String = s"Call to non-@Terminates function '${calledSym.name}' in @Terminates function '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Call to non-@Terminates function '${red(calledSym.name)}' in @Terminates function '${magenta(sym.name)}'.
         |
         |${highlight(loc, "non-terminating call", fmt)}
         |
         |${underline("Explanation:")} A function annotated with @Terminates may only call other
         |functions that are also annotated with @Terminates. The function '${calledSym.name}' is
         |not annotated with @Terminates.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a self-recursive call in a `@Tailrec` local def is not in tail position.
    *
    * @param sym the variable symbol of the local def.
    * @param loc the source location of the non-tail recursive call.
    */
  case class NonTailRecursiveLocalCall(sym: Symbol.VarSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9928

    def summary: String = s"Non-tail recursive call in @Tailrec local def '${sym.text}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Non-tail recursive call in @Tailrec local def '${magenta(sym.text)}'.
         |
         |${highlight(loc, "non-tail recursive call", fmt)}
         |
         |${underline("Explanation:")} A local def annotated with @Tailrec must only call itself
         |in tail position.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a self-recursive call in a `@Tailrec` local def is inside a lambda.
    *
    * @param sym the variable symbol of the local def.
    * @param loc the source location of the recursive call.
    */
  case class RecursiveLocalCallInLambda(sym: Symbol.VarSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9929

    def summary: String = s"Recursive call inside a lambda in @Tailrec local def '${sym.text}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Recursive call inside a lambda in @Tailrec local def '${magenta(sym.text)}'.
         |
         |${highlight(loc, "recursive call inside a lambda", fmt)}
         |
         |${underline("Explanation:")} A local def annotated with @Tailrec must only call itself
         |in its own tail position. This call is inside a lambda, so it runs when the
         |lambda is applied, not as the last step of '${sym.text}'.
         |
         |@Tailrec only checks direct self-recursion. Flix eliminates every tail call,
         |so a function written in continuation-passing style can run in constant stack
         |without the annotation.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a `@Tailrec` annotation is placed on a non-recursive top-level def.
    *
    * @param sym the symbol of the function.
    * @param loc the source location of the function.
    */
  case class NonRecursiveTailRec(sym: Symbol.DefnSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9917

    def summary: String = s"@Tailrec annotation on non-recursive function '${sym.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> @Tailrec annotation on non-recursive function '${magenta(sym.name)}'.
         |
         |${highlight(loc, "@Tailrec annotation", fmt)}
         |
         |${underline("Explanation:")} The function '${sym.name}' is annotated with @Tailrec but does
         |not contain any self-recursive calls. The @Tailrec annotation is only meaningful
         |on functions that call themselves. Remove the annotation or add self-recursion.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a `@Tailrec` annotation is placed on a non-recursive local def.
    *
    * @param sym the variable symbol of the local def.
    * @param loc the source location of the local def.
    */
  case class NonRecursiveLocalTailRec(sym: Symbol.VarSym, loc: SourceLocation) extends TerminationError {
    def code: ErrorCode = ErrorCode.E9906

    def summary: String = s"@Tailrec annotation on non-recursive local def '${sym.text}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> @Tailrec annotation on non-recursive local def '${magenta(sym.text)}'.
         |
         |${highlight(loc, "@Tailrec annotation", fmt)}
         |
         |${underline("Explanation:")} The local def '${sym.text}' is annotated with @Tailrec but does
         |not contain any self-recursive calls. The @Tailrec annotation is only meaningful
         |on defs that call themselves. Remove the annotation or add self-recursion.
         |""".stripMargin
    }
  }

  /** Describes why a single argument in a recursive call does or does not satisfy the
    * structural recursion requirement for its corresponding formal parameter. */
  sealed trait ArgStatus

  object ArgStatus {
    /** The argument is a strict substructure of the correct formal parameter. */
    case object Decreasing extends ArgStatus

    /** The argument is not a simple variable — it is a complex expression. */
    case object NotAVariable extends ArgStatus

    /** The argument variable is not tracked (not derived from any formal parameter). */
    case object Untracked extends ArgStatus

    /** The argument is an alias (or renaming) of the given parameter — not destructured. */
    case class AliasOf(param: Symbol.VarSym) extends ArgStatus

    /** The argument is a strict sub of a *different* parameter than the one in this position. */
    case class WrongParam(actualParam: Symbol.VarSym) extends ArgStatus
  }

  /** Per-argument diagnostic for a non-structural recursive call. */
  case class ArgInfo(paramName: String, argText: String, status: ArgStatus)

}
