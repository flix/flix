/*
 * Copyright 2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.jvm.{ClassDescs, JavaMemberResolver}
import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.TypedAst
import ca.uwaterloo.flix.language.ast.jvm.{JavaField, JavaMethod}
import ca.uwaterloo.flix.language.ast.shared.{AtomicEff, Denotation, SymbolSet}
import ca.uwaterloo.flix.language.fmt.{FormatOptions, Pretty, RichText}
import ca.uwaterloo.flix.language.errors.Highlighter.highlight
import ca.uwaterloo.flix.language.phase.typer.jvm.JavaTypes
import ca.uwaterloo.flix.util.{Formatter, Grammar}

import java.lang.constant.ClassDesc
import scala.jdk.CollectionConverters.*

/**
  * A common super-type for type errors.
  */
sealed trait TypeError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.TypeError

  def isEffError: Boolean = this match {
    case _: TypeError.ArgumentGivenWrongEffect => true
    case _: TypeError.EffectfulFunctionUsesOtherEffect => true
    case _: TypeError.ExplicitlyPureFunctionUsesEffect => true
    case _: TypeError.ExplicitlyPureFunctionUsesIO => true
    case _: TypeError.ImplicitlyPureFunctionUsesEffect => true
    case _: TypeError.ImplicitlyPureFunctionUsesIO => true
    case _: TypeError.MismatchedEffects => true
    case _: TypeError.UnpinnedRegion => true
    case _: TypeError.UnusedEffectInSignature => true
    case _ => false
  }
}

object TypeError {

  /**
    * An error raised when a function argument has an incompatible effect with what the function signature requires.
    *
    * For example, passing an argument with effect 'IO' to a function that expects a pure argument.
    *
    * @param expected the list of effects declared in the function signature
    * @param actual   the list of effects present on the argument at the call site
    * @param loc1      the source location of the call site (where the argument is passed)
    * @param loc2     the source location of the function signature (where the expected effect is declared)
    * @param loc3     the source location of the argument definition (where the actual effect originates)
    */
  case class ArgumentGivenWrongEffect(expected: List[AtomicEff], actual: List[AtomicEff], loc1: SourceLocation, loc2: SourceLocation, loc3: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6218

    def loc: SourceLocation = loc1

    override def locs: List[SourceLocation] = List(loc2, loc3)

    def summary: String =
      s"Mismatched effect: expected ${effectsToString(expected)}, but got ${effectsToString(actual)}"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched effect(s): expected ${magenta(effectsToString(expected))}, but got ${red(effectsToString(actual))}.
         |
         |${highlight(loc2, s"function expected argument with effect(s) ${magenta(effectsToString(expected))}", fmt)}
         |
         |${highlight(loc1, s"function argument with effect(s) ${red(effectsToString(actual))} was passed", fmt)}
         |
         |${highlight(loc3, s"the culprit", fmt)}
         |
         |${underline("Explanation:")} A function with effect(s) ${magenta(effectsToString(expected))} cannot accept an argument
         |that carries effect(s) ${red(effectsToString(actual))}. Either:
         |
         |  (a) Change the argument to use effect(s) ${magenta(effectsToString(expected))}, or
         |  (b) Update the function signature to accept effect(s) ${red(effectsToString(actual))}.
         |""".stripMargin
    }
  }

  /**
    * Java constructor not found type error.
    *
    * @param tpes the types of the arguments.
    * @param loc  the location where the error occurred.
    */
  case class ConstructorNotFound(clazz: ClassDesc, tpes: List[Type], loc: SourceLocation)(implicit flix: Flix) extends TypeError {
    def code: ErrorCode = ErrorCode.E6025

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpes*)

    def summary: String = s"Constructor not found: '${ClassDescs.binaryNameOf(clazz)}' with arguments (${formatTypes(tpes).plain})."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Constructor not found: '${red(ClassDescs.binaryNameOf(clazz))}' with arguments (${formatTypes(tpes).ansi(fmt)}).
         |
         |${highlight(loc, "cannot find constructor", fmt)}
         |
         |Available constructors:
         |${getConstructorsByArgs(clazz).map(c => s"  - ${formatConstructor(clazz, c)}").mkString("\n")}
         |
         |${underline("Explanation:")} No Java constructor matches the given argument types.
         |Ensure that the argument types match exactly; Flix does not perform
         |automatic boxing or unboxing of primitive types.
         |""".stripMargin
    }
  }

  /**
    * An error raised when an effect is used in a function where it is not a part of the set of declared effects.
    *
    * @param defEffSyms the symbol(s) the effect(s) in the function definition
    * @param usedEffSym the symbol of the effect causing the error
    * @param loc1    the location of the function explicitly declared as defEffSym.
    * @param loc2   the location where the other effect is used.
    */
  case class EffectfulFunctionUsesOtherEffect(defEffSyms: List[AtomicEff], usedEffSym: AtomicEff, loc1: SourceLocation, loc2: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6216

    def loc: SourceLocation = loc2

    override def locs: List[SourceLocation] = List(loc1)

    def summary: String = s"Unexpected effect '${usedEffSym.name}' in function declared as ${effectsToString(defEffSyms)}"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val defString = s"{${magenta(effectsToString(defEffSyms))}}"
      s""">> Unexpected effect '${magenta(usedEffSym.name)}' in function declared as $defString.
         |
         |${highlight(loc1, s"function declared as $defString", fmt)}
         |
         |${highlight(loc2, s"'${magenta(usedEffSym.name)}' used here", fmt)}
         |
         |${underline("Explanation:")} The function is explicitly declared as $defString,
         |meaning it may not perform other effects. Since '${magenta(usedEffSym.name)}' is another effect,
         |it cannot be used in this function. To fix this, either add ${magenta(usedEffSym.name)} to $defString
         |or remove the use of '${magenta(usedEffSym.name)}' inside the function.
         |""".stripMargin
    }
  }

  /**
    * An error raised when an effect is used in a function that is explicitly declared Pure.
    *
    * @param effSym the symbol of the effect causing the error
    * @param loc1    the location of the function explicitly declared as {}.
    * @param loc2   the location where the effect is used.
    */
  case class ExplicitlyPureFunctionUsesEffect(effSym: AtomicEff, loc1: SourceLocation, loc2: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6215

    def loc: SourceLocation = loc2

    override def locs: List[SourceLocation] = List(loc1)

    def summary: String = s"Unexpected effect '${effSym.name}' in {} function"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected effect '${magenta(effSym.name)}' in {} function.
         |
         |${highlight(loc1, "function declared {}", fmt)}
         |
         |${highlight(loc2, s"'${magenta(effSym.name)}' used here", fmt)}
         |
         |${underline("Explanation:")} The function is explicitly declared as {},
         |meaning it may not perform any effects. Since '${magenta(effSym.name)}' is an effect,
         |it cannot be used in this function. To fix this, either change the signature to {${magenta(effSym.name)}}
         |or remove the use of '${magenta(effSym.name)}' inside the function.
         |""".stripMargin
    }
  }

  /**
    * An error raised when IO is used in a function that is explicitly declared Pure.
    *
    * @param loc1  the location of the function explicitly declared as {}.
    * @param loc2 the location where IO is used.
    */
  case class ExplicitlyPureFunctionUsesIO(loc1: SourceLocation, loc2: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6214

    def loc: SourceLocation = loc2

    override def locs: List[SourceLocation] = List(loc1)

    def summary: String = s"Unexpected effect 'IO' in {} function"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected effect '${magenta("IO")}' in {} function.
         |
         |${highlight(loc1, "function declared {}", fmt)}
         |
         |${highlight(loc2, s"'${magenta("IO")}' used here", fmt)}
         |
         |${underline("Explanation:")} The function is explicitly declared as {},
         |meaning it may not perform any effects. Since '${magenta("IO")}' is an effect,
         |it cannot be used in this function. To fix this, either change the signature to {${magenta("IO")}}
         |or remove the use of '${magenta("IO")}' inside the function.
         |""".stripMargin
    }
  }

  /**
    * Extra label error.
    *
    * @param label      the name of the extra label.
    * @param labelType  the type of the extra label.
    * @param recordType the record type where the label is missing.
    * @param loc        the location where the error occurred.
    */
  case class ExtraLabel(label: Name.Label, labelType: Type, recordType: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7574

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(labelType, recordType)

    def summary: String = s"Extra label '$label' of type '$labelType'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Extra label '${red(label.name)}' of type '${Pretty.tpe(labelType).ansi(fmt)}'.
         |
         |${highlight(loc, "extra label.", fmt)}
         |
         |The record type:
         |
         |  ${Pretty.tpe(recordType).ansi(fmt)}
         |
         |contains the extra label '${red(label.name)}' of type '${Pretty.tpe(labelType).ansi(fmt)}'.
         |""".stripMargin
    }
  }

  /**
    * Java field not found type error.
    *
    * @param base      the source location of the receiver expression.
    * @param fieldName the name of the field.
    * @param tpe       the type of the receiver object.
    * @param loc       the location where the error occurred.
    */
  case class FieldNotFound(base: SourceLocation, fieldName: Name.Ident, tpe: Type, loc: SourceLocation)(implicit flix: Flix) extends TypeError {
    def code: ErrorCode = ErrorCode.E6247

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Field not found: '${fieldName.name}' on type '${Pretty.tpe(tpe).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val availableFields = JavaTypes.descriptorOf(tpe).toList.flatMap(desc => JavaMemberResolver.fields(desc).toOption.getOrElse(Nil))
      val available = if (availableFields.isEmpty) "" else
        s"""
           |Available fields:
           |${availableFields.map(f => s"  - ${formatField(f)}").mkString("\n")}
           |""".stripMargin
      s""">> Field not found: '${red(fieldName.name)}' on type '${Pretty.tpe(tpe).ansi(fmt)}'.
         |
         |${highlight(loc, "cannot find field", fmt)}
         |$available""".stripMargin
    }
  }

  /**
    * Associated type used where not allowed.
    *
    * @param sym the symbol of the associated type.
    * @param loc the location where the error occurred.
    */
  case class IllegalAssocType(sym: Symbol.AssocTypeSym, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6221

    def summary: String = s"Illegal associated type '$sym'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Illegal associated type '${red(sym.toString)}'.
         |
         |${highlight(loc, "associated type not allowed here", fmt)}
         |
         |${underline("Explanation:")} An associated type is not allowed in an enum,
         |struct, or type alias.
         |""".stripMargin
    }
  }

  /**
    * An error raised when a spawned expression has an effect that a thread may not have.
    *
    * @param eff  the effect that a thread may not have.
    * @param loc1 the location of the spawned expression.
    * @param loc2 the location where the effect is used.
    */
  case class IllegalSpawnEffect(eff: AtomicEff, loc1: SourceLocation, loc2: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6862

    def loc: SourceLocation = loc2

    override def locs: List[SourceLocation] = List(loc1)

    def summary: String = s"Unexpected effect '${eff.name}' in spawned thread"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected effect '${magenta(eff.name)}' in spawned thread.
         |
         |${highlight(loc1, "thread spawned here", fmt)}
         |
         |${highlight(loc2, s"'${magenta(eff.name)}' used here", fmt)}
         |
         |${underline("Explanation:")} A spawned thread may have the primitive effects 'Chan', 'IO',
         |and 'NonDet', and it may read and write the global region. It may not have
         |any other effect, such as an effect that must be handled or the effect of
         |reading or writing a region other than 'Global'.
         |""".stripMargin
    }
  }

  /**
    * An error raised when IO is used in a function that is inferred to be Pure.
    *
    * @param effSym   the symbol of the effect causing the error
    * @param emptyLoc the location of the function inferred to be Pure (empty space right before '=').
    * @param loc      the location where the effect is used.
    */
  case class ImplicitlyPureFunctionUsesEffect(effSym: AtomicEff, emptyLoc: SourceLocation, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E5252

    def summary: String = s"Unexpected effect '${effSym.name}' in {} function"

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unexpected effect '${magenta(effSym.name)}' in {} function.
         |
         |${highlight(emptyLoc, "function is inferred to be {}", formatter)}
         |
         |${highlight(loc, s"'${magenta(effSym.name)}' used here", formatter)}
         |
         |${underline("Explanation:")} Functions without an explicit effect annotation are
         |inferred to be {}, meaning they may not perform effects. Since '${magenta(effSym.name)}'
         |is an effect, it cannot be used in this function. To fix this,
         |either add the explicit effect annotation in the signature {${magenta(effSym.name)}}
         |or remove the use of '${magenta(effSym.name)}' inside the function.
         |""".stripMargin
    }
  }

  /**
    * An error raised when IO is used in a function that is inferred to be Pure.
    *
    * @param emptyLoc the location of the function inferred to be Pure (empty space right before '=').
    * @param loc      the location where the IO is used.
    */
  case class ImplicitlyPureFunctionUsesIO(emptyLoc: SourceLocation, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E8752

    def summary: String = s"Unexpected effect 'IO' in {} function"

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unexpected effect '${magenta("IO")}' in {} function.
         |
         |${highlight(emptyLoc, "function is inferred to be {}", formatter)}
         |
         |${highlight(loc, s"'${magenta("IO")}' used here", formatter)}
         |
         |${underline("Explanation:")} Functions without an explicit effect annotation are
         |inferred to be {}, meaning they may not perform effects. Since '${magenta("IO")}'
         |is an effect, it cannot be used in this function. To fix this,
         |either add the explicit effect annotation in the signature {${magenta("IO")}}
         |or remove the use of '${magenta("IO")}' inside the function.
         |""".stripMargin
    }
  }

  /**
    * Java method not found type error.
    *
    * @param methodName the name of the method.
    * @param tpe        the type of the receiver object.
    * @param tpes       the types of the arguments.
    * @param loc        the location where the error occurred.
    */
  case class MethodNotFound(methodName: Name.Ident, tpe: Type, tpes: List[Type], loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6136

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes((tpe :: tpes)*)

    def summary: String = s"Method not found: '${methodName.name}' on type '${Pretty.tpe(tpe).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Method not found: '${red(methodName.name)}' on type '${Pretty.tpe(tpe).ansi(fmt)}' with arguments (${formatTypes(tpes).ansi(fmt)}).
         |
         |${highlight(loc, "cannot find method", fmt)}
         |
         |${underline("Explanation:")} No Java method matches the given name and argument types.
         |Ensure that the argument types match exactly; Flix does not perform
         |automatic boxing or unboxing of primitive types.
         |""".stripMargin
    }
  }

  /**
    * Mismatched Effect Formulas.
    *
    * @param baseType1 the first effect formula.
    * @param baseType2 the second effect formula.
    * @param fullType1 the first full type in which the first effect formula occurs.
    * @param fullType2 the second full type in which the second effect formula occurs.
    * @param loc       the location where the error occurred.
    */
  case class MismatchedEffects(baseType1: Type, baseType2: Type, fullType1: Type, fullType2: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6469

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(baseType1, baseType2, fullType1, fullType2)

    def summary: String = s"Unable to unify the effect formulas '${Pretty.tpe(baseType1).plain}' and '${Pretty.tpe(baseType2).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unable to unify the effect formulas: '${Pretty.tpe(baseType1).ansi(fmt)}' and '${Pretty.tpe(baseType2).ansi(fmt)}'.
         |
         |${highlight(loc, "mismatched effect formulas.", fmt)}
         |
         |Type One: ${Pretty.tpe(fullType1).ansi(fmt)}
         |Type Two: ${Pretty.tpe(fullType2).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * Mismatched Label Type.
    *
    * @param label     the record label.
    * @param tpe1      the first type (the part of the label's type that could not be unified).
    * @param tpe2      the second type (the part of the label's type that could not be unified).
    * @param fullType1 the first enclosing type.
    * @param fullType2 the second enclosing type.
    * @param loc1      the location of the first occurrence of the label.
    * @param loc2      the location of the second occurrence of the label.
    * @param loc       the location where the unification error occurred.
    */
  case class MismatchedLabelType(label: Name.Label, tpe1: Type, tpe2: Type, fullType1: Type, fullType2: Type, loc1: SourceLocation, loc2: SourceLocation, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7491

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe1, tpe2, fullType1, fullType2)

    def summary: String = s"Mismatched types for label '${label.name}': '${Pretty.tpe(tpe1).plain}' and '${Pretty.tpe(tpe2).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched types for label '${cyan(label.name)}': '${Pretty.tpe(tpe1).ansi(fmt)}' and '${Pretty.tpe(tpe2).ansi(fmt)}'.
         |
         |${highlight(loc1, s"'${Pretty.tpe(tpe1).ansi(fmt)}' comes from here.", fmt)}
         |
         |${highlight(loc2, s"'${Pretty.tpe(tpe2).ansi(fmt)}' comes from here.", fmt)}
         |
         |Type One: ${Pretty.tpe(fullType1).ansi(fmt)}
         |Type Two: ${Pretty.tpe(fullType2).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * Mismatched Predicate Arity.
    *
    * @param pred   the predicate label.
    * @param arity1 the first arity.
    * @param arity2 the second arity.
    * @param loc1   the location where the predicate is used with the first arity.
    * @param loc2   the location where the predicate is used with the second arity.
    * @param loc    the location where the unification error occurred.
    */
  case class MismatchedPredicateArity(pred: Name.Pred, arity1: Int, arity2: Int, loc1: SourceLocation, loc2: SourceLocation, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6572

    def summary: String = s"Mismatched predicate arity: '${pred.name}/$arity1' and '${pred.name}/$arity2'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched predicate arity: '${cyan(pred.name)}/${red(arity1.toString)}' and '${cyan(pred.name)}/${red(arity2.toString)}'.
         |
         |${highlight(loc1, s"here '${pred.name}' has arity $arity1.", fmt)}
         |
         |${highlight(loc2, s"here '${pred.name}' has arity $arity2.", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Mismatched Predicate Denotation.
    *
    * @param pred the predicate label.
    * @param den1 the first denotation.
    * @param den2 the second denotation.
    * @param loc1 the location where the predicate is used with the first denotation.
    * @param loc2 the location where the predicate is used with the second denotation.
    * @param loc  the location where the unification error occurred.
    */
  case class MismatchedPredicateDenotation(pred: Name.Pred, den1: Denotation, den2: Denotation, loc1: SourceLocation, loc2: SourceLocation, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6683

    def summary: String = s"Mismatched predicate denotation for '${pred.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      def pretty(den: Denotation): String = den match {
        case Denotation.Relational => "relation"
        case Denotation.Latticenal => "lattice"
      }
      s""">> Mismatched predicate denotation for '${cyan(pred.name)}'.
         |
         |${highlight(loc1, s"here '${pred.name}' is a ${magenta(pretty(den1))}.", fmt)}
         |
         |${highlight(loc2, s"here '${pred.name}' is a ${magenta(pretty(den2))}.", fmt)}
         |""".stripMargin
    }
  }

  /**
    * Mismatched Predicate Types.
    *
    * @param pred      the predicate label.
    * @param tpe1      the first type (the part of the predicate's type that could not be unified).
    * @param tpe2      the second type (the part of the predicate's type that could not be unified).
    * @param fullType1 the first enclosing type.
    * @param fullType2 the second enclosing type.
    * @param loc1      the location of the first occurrence of the predicate.
    * @param loc2      the location of the second occurrence of the predicate.
    * @param loc       the location where the unification error occurred.
    */
  case class MismatchedPredicateTypes(pred: Name.Pred, tpe1: Type, tpe2: Type, fullType1: Type, fullType2: Type, loc1: SourceLocation, loc2: SourceLocation, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6710

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe1, tpe2, fullType1, fullType2)

    def summary: String = s"Mismatched types for predicate '${pred.name}': '${Pretty.tpe(tpe1).plain}' and '${Pretty.tpe(tpe2).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched types for predicate '${cyan(pred.name)}': '${Pretty.tpe(tpe1).ansi(fmt)}' and '${Pretty.tpe(tpe2).ansi(fmt)}'.
         |
         |${highlight(loc1, s"'${Pretty.tpe(tpe1).ansi(fmt)}' comes from here.", fmt)}
         |
         |${highlight(loc2, s"'${Pretty.tpe(tpe2).ansi(fmt)}' comes from here.", fmt)}
         |
         |Type One: ${Pretty.tpe(fullType1).ansi(fmt)}
         |Type Two: ${Pretty.tpe(fullType2).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * Mismatched Types.
    *
    * @param baseType1 the first base type.
    * @param baseType2 the second base type.
    * @param fullType1 the first full type.
    * @param fullType2 the second full type.
    * @param loc       the location where the error occurred.
    */
  case class MismatchedTypes(baseType1: Type, baseType2: Type, fullType1: Type, fullType2: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6794

    def amb: SymbolSet = SymbolSet.ambiguous(SymbolSet.symbolsOf(fullType1), SymbolSet.symbolsOf(fullType2))

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(baseType1, baseType2, fullType1, fullType2).copy(qualify = amb)

    def summary: String = s"Unable to unify the types '${Pretty.tpe(fullType1).plain}' and '${Pretty.tpe(fullType2).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unable to unify the types: '${Pretty.tpe(baseType1).ansi(fmt)}' and '${Pretty.tpe(baseType2).ansi(fmt)}'.
         |
         |${highlight(loc, "mismatched types.", fmt)}
         |
         |Type One: ${Pretty.tpe(fullType1).ansi(fmt)}
         |Type Two: ${Pretty.tpe(fullType2).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * Mismatched Effect Argument.
    *
    * Two applications of the same polymorphic effect disagree on one of their type arguments.
    *
    * @param sym    the symbol of the effect.
    * @param ith    the position of the type argument (1-based).
    * @param tparam the name of the type parameter at that position.
    * @param tpe1   the first mismatched (base) type.
    * @param tpe2   the second mismatched (base) type.
    * @param eff1   the first effect application.
    * @param eff2   the second effect application.
    * @param loc    the location where the error occurred.
    */
  case class MismatchedEffectArgument(sym: Symbol.EffSym, ith: Int, tparam: Name.Ident, tpe1: Type, tpe2: Type, eff1: Type, eff2: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6795

    def amb: SymbolSet = SymbolSet.ambiguous(SymbolSet.symbolsOf(eff1), SymbolSet.symbolsOf(eff2))

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe1, tpe2, eff1, eff2).copy(qualify = amb)

    def summary: String = s"Mismatched type arguments for effect '$sym': '${Pretty.tpe(tpe1).plain}' and '${Pretty.tpe(tpe2).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Mismatched type arguments for effect '${magenta(sym.toString)}': '${Pretty.tpe(tpe1).ansi(fmt)}' and '${Pretty.tpe(tpe2).ansi(fmt)}'.
         |
         |${highlight(loc, "mismatched effect type argument.", fmt)}
         |
         |The effect '${magenta(sym.toString)}' is used with different types for its ${Grammar.ordinal(ith)} type parameter '${cyan(tparam.name)}'.
         |
         |Effect One: ${Pretty.tpe(eff1).ansi(fmt)}
         |Effect Two: ${Pretty.tpe(eff2).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * A mismatch between a function (arrow) type and a non-function type.
    *
    * This is a special case of [[MismatchedTypes]]: a function and a non-function can never be
    * unified, regardless of effects.
    *
    * @param arrowType    the function (arrow) type.
    * @param nonArrowType the non-function type.
    * @param fullType1    the first full type.
    * @param fullType2    the second full type.
    * @param loc          the location where the error occurred.
    */
  case class MismatchedArrowAndNonArrow(arrowType: Type, nonArrowType: Type, fullType1: Type, fullType2: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6925

    def amb: SymbolSet = SymbolSet.ambiguous(SymbolSet.symbolsOf(fullType1), SymbolSet.symbolsOf(fullType2))

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(arrowType, nonArrowType, fullType1, fullType2).copy(qualify = amb)

    def summary: String = s"Unable to unify the function type '${Pretty.tpe(arrowType).plain}' with the non-function type '${Pretty.tpe(nonArrowType).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unable to unify the ${magenta("function")} type '${Pretty.tpe(arrowType).ansi(fmt)}' with the non-function type '${Pretty.tpe(nonArrowType).ansi(fmt)}'.
         |
         |${highlight(loc, "mismatched types.", fmt)}
         |
         |Type One: ${Pretty.tpe(fullType1).ansi(fmt)}
         |Type Two: ${Pretty.tpe(fullType2).ansi(fmt)}
         |
         |${underline("Explanation:")} A ${magenta("function")} type can never be equal to a non-function type, regardless of effects.
         |""".stripMargin
    }
  }

  /**
    * Missing trait instance.
    *
    * @param trt  the trait of the instance.
    * @param tpe  the type of the instance.
    * @param loc  the location where the error occurred.
    */
  case class MissingInstance(trt: Symbol.TraitSym, tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6805

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Missing instance: '${trt.name}' for type '${Pretty.tpe(tpe).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing instance: '${cyan(trt.name)}' for type '${Pretty.tpe(tpe).ansi(fmt)}'.
         |
         |${highlight(loc, "missing instance", fmt)}
         |
         |${underline("Explanation:")} The type '${Pretty.tpe(tpe).ansi(fmt)}' does not have an
         |instance of the '${trt.name}' trait. To fix this, either:
         |
         |  (a) Define an instance of '${trt.name}' for '${Pretty.tpe(tpe).ansi(fmt)}', or
         |  (b) Use 'with' to derive an instance, if the trait supports derivation.
         |""".stripMargin
    }
  }

  /**
    * Missing trait instance for a function type.
    *
    * @param trt  the trait of the instance.
    * @param tpe  the type of the instance.
    * @param loc  the location where the error occurred.
    */
  case class MissingInstanceArrow(trt: Symbol.TraitSym, tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6916

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Missing instance: '${trt.name}' for function type '${Pretty.tpe(tpe).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing instance: '${cyan(trt.name)}' for ${magenta("function")} type '${Pretty.tpe(tpe).ansi(fmt)}'.
         |
         |${highlight(loc, "missing instance", fmt)}
         |
         |${underline("Hint:")} Did you forget to apply the function to all of its arguments?
         |""".stripMargin
    }
  }

  /**
    * Missing `Eq` instance.
    *
    * @param tpe  the type of the instance.
    * @param loc  the location where the error occurred.
    */
  case class MissingInstanceEq(tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7027

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Equality is not defined on '${Pretty.tpe(tpe).plain}'. Define or derive instance of Eq."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Equality is not defined on ${Pretty.tpe(tpe).ansi(fmt)}. Define or derive an instance of Eq.
         |
         |${highlight(loc, s"missing Eq instance", fmt)}
         |
         |${underline("Explanation:")}
         |To define equality on '${Pretty.tpe(tpe).ansi(fmt)}', either:
         |
         |  (a) define an instance of Eq for '${Pretty.tpe(tpe).ansi(fmt)}', or
         |  (b) use 'with' to derive an instance of Eq for '${Pretty.tpe(tpe).ansi(fmt)}', for example:.
         |
         |  enum Color with Eq {
         |    case Red, Green, Blue
         |  }
         |""".stripMargin
    }
  }

  /**
    * Missing `Order` instance.
    *
    * @param tpe  the type of the instance.
    * @param loc  the location where the error occurred.
    */
  case class MissingInstanceOrder(tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7138

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Order is not defined on '${Pretty.tpe(tpe).plain}'. Define or derive instance of Order."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Order is not defined on ${Pretty.tpe(tpe).ansi(fmt)}. Define or derive an instance of Order.
         |
         |${highlight(loc, s"missing Order instance", fmt)}
         |
         |${underline("Explanation:")}
         |To define an order on '${Pretty.tpe(tpe).ansi(fmt)}', either:
         |
         |  (a) define an instance of Order for '${Pretty.tpe(tpe).ansi(fmt)}', or
         |  (b) use 'with' to derive an instance of Order for '${Pretty.tpe(tpe).ansi(fmt)}', for example:.
         |
         |  enum Color with Eq, Order {
         |    case Red, Green, Blue
         |  }
         |
         |Note: To derive Order you must also derive Eq.
         |""".stripMargin
    }
  }

  /**
    * Missing `ToString` instance.
    *
    * @param tpe  the type of the instance.
    * @param loc  the location where the error occurred.
    */
  case class MissingInstanceToString(tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7249

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"ToString is not defined for '${Pretty.tpe(tpe).plain}'. Define or derive instance of ToString."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> ToString is not defined on ${Pretty.tpe(tpe).ansi(fmt)}. Define or derive an instance of ToString.
         |
         |${highlight(loc, s"missing ToString instance", fmt)}
         |
         |${underline("Explanation:")}
         |To define a string representation of '${Pretty.tpe(tpe).ansi(fmt)}', either:
         |
         |  (a) define an instance of ToString for '${Pretty.tpe(tpe).ansi(fmt)}', or
         |  (b) use 'with' to derive an instance of ToString for '${Pretty.tpe(tpe).ansi(fmt)}', for example:.
         |
         |  enum Color with ToString {
         |    case Red, Green, Blue
         |  }
         |""".stripMargin
    }
  }

  /**
    * Missing trait constraint.
    *
    * @param trt  the trait of the constraint.
    * @param tpe  the type of the constraint.
    * @param loc  the location where the error occurred.
    */
  case class MissingTraitConstraint(trt: Symbol.TraitSym, tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E8243

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Missing trait constraint: '$trt' for type '${Pretty.tpe(tpe).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing trait constraint: '${magenta(trt.toString)}' for type '${Pretty.tpe(tpe).ansi(fmt)}'.
         |
         |${highlight(loc, "missing trait constraint", fmt)}
         |""".stripMargin
    }
  }


  /**
    * Non-unit type used in statement position.
    *
    * @param tpe the actual type.
    * @param loc the location where the error occurred.
    */
  case class NonUnitStatement(tpe: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E8354

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Non-unit statement: has type '${Pretty.tpe(tpe).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Non-unit statement: has type '${Pretty.tpe(tpe).ansi(fmt)}'.
         |
         |${highlight(loc, "non-unit type", fmt)}
         |
         |${underline("Suggestion:")} Use 'discard' to ignore the result. Instead of:
         |
         |  expr;
         |  ...
         |
         |use:
         |
         |  discard expr;
         |  ...
         |""".stripMargin
    }
  }

  /**
    * Static Java method not found type error.
    *
    * @param clazz      the Java class expected to contain the static method.
    * @param methodName the name of the method.
    * @param tpes       the types of the arguments.
    * @param loc        the location where the error occurred.
    */
  case class StaticMethodNotFound(clazz: ClassDesc, methodName: Name.Ident, tpes: List[Type], loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6358

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpes*)

    def summary: String = s"Static method not found: '${methodName.name}' in class '${ClassDescs.binaryNameOf(clazz)}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Static method not found: '${red(methodName.name)}' in class '${magenta(ClassDescs.binaryNameOf(clazz))}' with arguments (${formatTypes(tpes).ansi(fmt)}).
         |
         |${highlight(loc, "cannot find static method", fmt)}
         |
         |${underline("Explanation:")} No static Java method matches the given name and argument types.
         |Ensure that the argument types match exactly; Flix does not perform
         |automatic boxing or unboxing of primitive types.
         |""".stripMargin
    }
  }

  /**
    * A unification equation system was too complex to solve.
    *
    * @param loc the location where the error occurred.
    */
  case class TooComplex(msg: String, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7352

    def summary: String = s"Type inference too complex: $msg"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Type inference too complex: ${red(msg)}.
         |
         |${highlight(loc, "complex type inference", fmt)}
         |
         |${underline("Possible fixes:")}
         |
         |  (a) Break your function into smaller functions.
         |  (b) Annotate your function with @NoSubEff to disable sub-effecting.
         |  (c) Annotate your function with @MaxEffVars(n) to raise the limit, e.g. @MaxEffVars(16).
         |""".stripMargin
    }
  }

  /**
    * Undefined label error.
    *
    * @param label      the name of the missing label.
    * @param labelType  the type of the missing label.
    * @param recordType the record type where the label is missing.
    * @param loc        the location where the error occurred.
    */
  case class UndefinedLabel(label: Name.Label, labelType: Type, recordType: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7463

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(labelType, recordType)

    def summary: String = s"Missing label: '${label.name}' of type '${Pretty.tpe(labelType).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing label: '${red(label.name)}' of type '${Pretty.tpe(labelType).ansi(fmt)}'.
         |
         |${highlight(loc, "missing label", fmt)}
         |
         |The record type:
         |
         |  ${Pretty.tpe(recordType).ansi(fmt)}
         |
         |does not contain the label '${red(label.name)}' of type ${Pretty.tpe(labelType).ansi(fmt)}.
         |""".stripMargin
    }
  }

  /**
    * An error indicating an unexpected argument.
    *
    * @param sym      the symbol.
    * @param ith      the index of the unexpected argument.
    * @param expected the expected type.
    * @param actual   the actual type.
    * @param loc      the location where the error occurred.
    */
  case class UnexpectedArg(sym: Symbol, ith: Int, expected: Type, actual: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7685

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(expected, actual)

    def summary: String = s"Unexpected argument: expected '${Pretty.tpe(expected).plain}', got '${Pretty.tpe(actual).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected argument: expected '${Pretty.tpe(expected).ansi(fmt)}', got '${Pretty.tpe(actual).ansi(fmt)}'.
         |
         |${highlight(loc, "unexpected argument type", fmt)}
         |
         |The function '${magenta(sym.toString)}' expects its ${Grammar.ordinal(ith)} argument to be of type '${Pretty.tpe(expected).ansi(fmt)}'.
         |
         |Expected: ${Pretty.tpe(expected).ansi(fmt)}
         |  Actual: ${Pretty.tpe(actual).ansi(fmt)}
         |""".stripMargin
    }
  }

  /**
    * Unexpected Type.
    *
    * @param expected the expected type.
    * @param inferred the inferred type.
    * @param loc      the location of the inferred type.
    */
  case class UnexpectedType(expected: Type, inferred: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7796

    def amb: SymbolSet = SymbolSet.ambiguous(SymbolSet.symbolsOf(expected), SymbolSet.symbolsOf(inferred))

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(expected, inferred).copy(qualify = amb)

    def summary: String = s"Unexpected type: expected '${Pretty.tpe(expected).plain}', found '${Pretty.tpe(inferred).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected type: expected '${Pretty.tpe(expected).ansi(fmt)}', found '${Pretty.tpe(inferred).ansi(fmt)}'.
         |
         |${highlight(loc, "unexpected type", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised when a heap effect mentions a region that nothing determines.
    *
    * @param eff the heap effect, e.g. `Read[r]` where `r` is an undetermined region variable.
    * @param loc the location where the effect arises.
    */
  case class UnpinnedRegion(eff: Type, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6851

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(eff)

    def summary: String = s"Unable to determine the region of the effect '${Pretty.tpe(eff).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unable to determine the region of the effect '${Pretty.tpe(eff).ansi(fmt)}'.
         |
         |${highlight(loc, "undetermined region", fmt)}
         |
         |${underline("Explanation:")} A region is determined by the types of the values that live in it,
         |never by an effect. Here a value is read or written, but nothing determines
         |the region it belongs to. For example, a lambda that reads an array but is
         |never applied to an array.
         |
         |${underline("Possible fixes:")}
         |
         |  (a) Add a type annotation that mentions the region, e.g. 'Array[Int32, rc]'.
         |  (b) Remove the unused expression.
         |""".stripMargin
    }
  }

  /**
    * Unresolved constructor type error.
    * This is a dummy error used in Java constructor type reconstruction for InvokeConstructor.
    */
  case class UnresolvedConstructor(loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7807

    def summary: String = s"Unresolved constructor"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = s"Unresolved constructor"
  }

  /**
    * Unresolved field type error.
    * This is a dummy error used in Java field type reconstruction for GetField.
    */
  case class UnresolvedField(loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E7918

    def summary: String = s"Unresolved field"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = s"Unresolved field"
  }

  /**
    * Unresolved method type error.
    * This is a dummy error used in Java method type reconstruction for InvokeMethod.
    */
  case class UnresolvedMethod(loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E8029

    def summary: String = s"Unresolved method"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = s"Unresolved method"
  }

  /**
    * Unresolved method type error.
    * This is a dummy error used in Java method type reconstruction for InvokeStaticMethod.
    */
  case class UnresolvedStaticMethod(loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E8132

    def summary: String = s"Unresolved static method"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = s"Unresolved static method"
  }

  /**
    * An error raised when an effect declared in a function signature is unused.
    *
    * @param unusedEff the symbol of the unused effect in the function signature
    * @param loc       the location of the unused effect in the function signature.
    */
  case class UnusedEffectInSignature(unusedEff: AtomicEff, loc: SourceLocation) extends TypeError {
    def code: ErrorCode = ErrorCode.E6217

    def summary: String = s"Unused effect '${unusedEff.name}'"

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s"""${highlight(loc, s"Unused effect: '${magenta(unusedEff.name)}'", fmt)}
         |
         |${underline("Explanation:")} To fix this, either remove '${magenta(unusedEff.name)}' from the signature
         |or use the effect in the function body
         |""".stripMargin
    }
  }

  /**
    * Returns the public constructors of the given class sorted by parameter count.
    */
  private def getConstructorsByArgs(clazz: ClassDesc)(implicit flix: Flix): List[JavaMethod] = {
    val constructors = flix.javaTypeProvider.lookupClass(clazz).toOption.toList.flatMap(_.declaredConstructors)
    constructors.filter(c => c.isPublic).sortBy(_.parameterTypes.length)
  }

  /**
    * Returns a formatted string representation of a Java constructor.
    */
  private def formatConstructor(clazz: ClassDesc, c: JavaMethod): String = {
    val params = c.ref.descriptor.parameterList().asScala.map(JavaTypes.formatType).mkString(", ")
    s"${ClassDescs.simpleNameOf(clazz)}($params)"
  }

  /**
    * Returns the types `tpes` as a comma-separated list.
    */
  private def formatTypes(tpes: List[Type])(implicit o: FormatOptions): RichText = {
    RichText.sep(", ", tpes.map(tpe => Pretty.tpe(tpe)))
  }

  /**
    * Returns a formatted string representation of a Java field.
    */
  private def formatField(f: JavaField): String = {
    s"${f.ref.name}: ${JavaTypes.formatType(f.ref.descriptor)}"
  }

  /**
    * Returns the effect set as a string.
    */
  private def effectsToString(effs: List[AtomicEff]): String = effs match {
    case x :: Nil => s"'${x.name}'"
    case xs => xs.map(_.name).mkString("'{", ", ", "}'")
  }

}
