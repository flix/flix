package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.language.jvm.ClassDescs
import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.language.ast.jvm.JavaMethod
import ca.uwaterloo.flix.language.ast.shared.SecurityContext
import ca.uwaterloo.flix.language.ast.{SourceLocation, Symbol, Type, TypeConstructor, TypedAst}
import ca.uwaterloo.flix.language.errors.Highlighter.highlight
import ca.uwaterloo.flix.language.fmt.{FormatOptions, Pretty}
import ca.uwaterloo.flix.language.phase.typer.jvm.JavaTypes
import ca.uwaterloo.flix.util.Formatter

import java.lang.constant.ClassDesc
import scala.jdk.CollectionConverters.*

/** A common super-type for safety errors. */
sealed trait SafetyError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.SafetyError
}

object SafetyError {

  /**
    * An error raised to indicate a forbidden operation.
    *
    * @param sctx the security context of the location where the error occurred.
    * @param loc  the source location of the forbidden operation.
    */
  case class Forbidden(sctx: SecurityContext, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E3685

    def summary: String = s"Operation not permitted in '$sctx' security context."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Operation not permitted in '${red(sctx.toString)}' security context.
         |
         |${highlight(loc, "not permitted", fmt)}
         |
         |${underline("Explanation:")} Security contexts control which language features a
         |dependency can use, reducing the risk of supply-chain attacks.
         |
         |The security contexts are:
         |  - paranoid: forbids Java interop, unchecked casts, and the IO effect.
         |  - plain (default): forbids Java interop and unchecked casts, but allows IO.
         |  - unrestricted: permits everything.
         |
         |To resolve this error, either replace the dependency with one that respects the
         |security context, or grant the dependency broader permissions. Be aware that
         |granting broader permissions may increase your exposure to supply-chain attacks.
         |
         |To grant unrestricted permissions, update your flix.toml:
         |
         |  [dependencies]
         |  "github:xxx/yyy" = { version = "1.2.3", security = "unrestricted" }
         |
         |Learn more: https://doc.flix.dev/packages.html#security
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an illegal checked type cast.
    *
    * @param from the source type.
    * @param to   the destination type.
    * @param loc  the source location of the cast.
    */
  case class IllegalCheckedCast(from: Type, to: Type, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E3796

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(from, to)

    def summary: String = "Impossible cast: neither type is a subtype of the other."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Impossible cast: neither type is a subtype of the other.
         |
         |${highlight(loc, "impossible cast", fmt)}
         |
         |From: ${Pretty.tpe(from).ansi(fmt)}
         |To  : ${Pretty.tpe(to).ansi(fmt)}
         |
         |${underline("Explanation:")} A checked cast between Java types requires a subtype
         |relationship. Neither type is a subtype of the other.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a cast from a non-Java type to a Java type.
    *
    * @param from the source type.
    * @param to   the destination type.
    * @param loc  the source location of the cast.
    */
  case class IllegalCheckedCastFromNonJava(from: Type, to: ClassDesc, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E3807

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(from)

    def summary: String = "Impossible cast: cannot cast a Flix type to a Java type."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Impossible cast: cannot cast a Flix type to a Java type.
         |
         |${highlight(loc, "impossible cast", fmt)}
         |
         |From: ${Pretty.tpe(from).ansi(fmt)}
         |To  : ${red(JavaTypes.formatType(to))}
         |
         |${underline("Explanation:")} A checked cast can only be used between Java types.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a cast from a type variable to a type.
    *
    * @param from the source type (the variable).
    * @param to   the destination type.
    * @param loc  the source location of the cast.
    */
  case class IllegalCheckedCastFromVar(from: Type.Var, to: Type, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E3918

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(from, to)

    def summary: String = "Impossible cast: cannot cast from a type variable."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Impossible cast: cannot cast from a type variable.
         |
         |${highlight(loc, "impossible cast", fmt)}
         |
         |From: ${Pretty.tpe(from).ansi(fmt)}
         |To  : ${Pretty.tpe(to).ansi(fmt)}
         |
         |${underline("Explanation:")} A checked cast requires the source type to be known
         |at compile time.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a cast from a Java type to a non-Java type.
    *
    * @param from the source type.
    * @param to   the destination type.
    * @param loc  the source location of the cast.
    */
  case class IllegalCheckedCastToNonJava(from: ClassDesc, to: Type, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4029

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(to)

    def summary: String = "Impossible cast: cannot cast a Java type to a Flix type."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Impossible cast: cannot cast a Java type to a Flix type.
         |
         |${highlight(loc, "impossible cast", fmt)}
         |
         |From: ${red(JavaTypes.formatType(from))}
         |To  : ${Pretty.tpe(to).ansi(fmt)}
         |
         |${underline("Explanation:")} A checked cast can only be used between Java types.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a cast from a type to a type variable.
    *
    * @param from the source type.
    * @param to   the destination type (the variable).
    * @param loc  the source location of the cast.
    */
  case class IllegalCheckedCastToVar(from: Type, to: Type.Var, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4132

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(from, to)

    def summary: String = "Impossible cast: cannot cast to a type variable."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Impossible cast: cannot cast to a type variable.
         |
         |${highlight(loc, "impossible cast", fmt)}
         |
         |From: ${Pretty.tpe(from).ansi(fmt)}
         |To  : ${Pretty.tpe(to).ansi(fmt)}
         |
         |${underline("Explanation:")} A checked cast requires the target type to be known
         |at compile time.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an illegal method effect in a new expression.
    *
    * @param eff the illegal effect.
    * @param loc the source location of the method.
    */
  case class IllegalMethodEffect(eff: Type, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4243

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(eff)

    def summary: String = s"Unexpected method effect: '${Pretty.tpe(eff).plain}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected method effect: '${Pretty.tpe(eff).ansi(fmt)}'.
         |
         |${highlight(loc, "unexpected effect", fmt)}
         |
         |${underline("Explanation:")} Methods in a 'new' expression must be pure or have
         |primitive effects. Control effects cannot escape to Java.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the Java class in a catch clause is not a Throwable.
    *
    * @param loc the location of the catch parameter.
    */
  case class IllegalCatchType(clazz: ClassDesc, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4354

    private val name = ClassDescs.binaryNameOf(clazz)

    def summary: String = s"Unexpected catch type: '$name' is not a subclass of Throwable."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected catch type: '${red(name)}' is not a subclass of Throwable.
         |
         |${highlight(loc, "unexpected type", fmt)}
         |
         |${underline("Explanation:")} A catch clause can only catch subclasses of
         |'java.lang.Throwable'.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that the object in a `throw` expression is not a Throwable.
    *
    * @param loc the location of the object
    */
  case class IllegalThrowType(tpe: Type, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4465

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(tpe)

    def summary: String = s"Unexpected throw type: '${Pretty.tpe(tpe).plain}' is not a subclass of Throwable."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected throw type: '${Pretty.tpe(tpe).ansi(fmt)}' is not a subclass of Throwable.
         |
         |${highlight(loc, "unexpected type", fmt)}
         |
         |${underline("Explanation:")} A throw expression can only throw subclasses of
         |'java.lang.Throwable'.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an illegal use of a wildcard in a negative atom.
    *
    * @param loc the position of the body atom containing the illegal wildcard.
    */
  case class IllegalNegativelyBoundWildCard(loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4576

    def summary: String = "Unexpected wildcard '_' in negated atom."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected wildcard '${red("_")}' in negated atom.
         |
         |${highlight(loc, "negated atom", fmt)}
         |
         |${underline("Explanation:")} Wildcards cannot appear in negated atoms because
         |negation requires all variables to be bound by a positive atom.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an illegal use of a wild variable in a negative atom.
    *
    * @param loc the position of the body atom containing the illegal variable.
    */
  case class IllegalNegativelyBoundWildVar(sym: Symbol.VarSym, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4687

    def summary: String = s"Unexpected wild variable '$sym' in negated atom."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected wild variable '${red(sym.text)}' in negated atom.
         |
         |${highlight(loc, "negated atom", fmt)}
         |
         |${underline("Explanation:")} Wild variables cannot appear in negated atoms because
         |negation requires all variables to be bound by a positive atom.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an illegal use of a non-positively bound variable in a negative atom.
    *
    * @param loc the position of the body atom containing the illegal variable.
    */
  case class IllegalNonPositivelyBoundVar(sym: Symbol.VarSym, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4798

    def summary: String = s"Unexpected variable '$sym' in negated atom: not bound by a positive atom."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected variable '${red(sym.text)}' in negated atom: not bound by a positive atom.
         |
         |${highlight(loc, "negated atom", fmt)}
         |
         |${underline("Explanation:")} Variables in negated atoms must be bound by a positive atom.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an unexpected pattern bound in a body atom.
    *
    * @param loc the position of the body atom containing the unexpected pattern.
    */
  case class IllegalPatternInBodyAtom(loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4809

    def summary: String = "Unexpected pattern in body atom."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected pattern in body atom.
         |
         |${highlight(loc, "body atom", fmt)}
         |
         |${underline("Explanation:")} Body atoms can only contain variables, wildcards, and constants.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an illegal relational use of the lattice variable `sym`.
    *
    * @param sym the variable symbol.
    * @param loc the source location of the atom where the illegal use occurs.
    */
  case class IllegalRelationalUseOfLatticeVar(sym: Symbol.VarSym, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E4912

    def summary: String = s"Unexpected use of lattice variable '$sym' in relational position."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected use of lattice variable '${red(sym.text)}' in relational position.
         |
         |${highlight(loc, "relational use", fmt)}
         |
         |${underline("Explanation:")} A lattice variable cannot be used in a relational atom
         |unless its origin is marked with 'fix'. For example:
         |
         |  P(v) :- L(x; v), Q(v).      // Error: 'v' is a lattice variable used relationally
         |  P(v) :- fix L(x; v), Q(v).  // OK: 'fix' allows relational use
         |
         |Add 'fix' to the atom where '${magenta(sym.text)}' originates.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an impossible unchecked cast.
    *
    * @param from the source type.
    * @param to   the destination type.
    * @param loc  the source location of the cast.
    */
  case class ImpossibleUncheckedCast(from: Type, to: Type, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5023

    private implicit lazy val opts: FormatOptions = FormatOptions.forTypes(from, to)

    def summary: String = "Impossible cast: types are incompatible."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Impossible cast: types are incompatible.
         |
         |${highlight(loc, "impossible cast", fmt)}
         |
         |From: ${Pretty.tpe(from).ansi(fmt)}
         |To  : ${Pretty.tpe(to).ansi(fmt)}
         |
         |${underline("Explanation:")} An unchecked cast between these types will never succeed.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a handler in a run-with expression handles an effect marked `@Unhandleable`.
    *
    * @param sym the effect symbol.
    * @param loc the location where the error occurred.
    */
  case class UnhandleableEffInRunWith(sym: Symbol.EffSym, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5245

    def summary: String = s"Effect '${sym.name}' cannot be handled."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Effect '${red(sym.name)}' cannot be handled.
         |
         |${highlight(loc, "handler", fmt)}
         |
         |${underline("Explanation:")} The effect '${sym.name}' is marked '@Unhandleable', so it cannot be handled with a 'run-with' expression.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an invalid `this` parameter for a method.
    *
    * @param clazz           The expected `this` type.
    * @param illegalThisType The incorrect `this` type.
    * @param name            The name of the method with the invalid `this` parameter.
    * @param loc             The source location of the method.
    */
  case class NewObjectIllegalThisType(clazz: ClassDesc, illegalThisType: Type, name: String, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5356

    def summary: String = s"Unexpected 'this' type for method '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Unexpected 'this' type for method '${red(name)}'.
         |
         |${highlight(loc, "method definition", fmt)}
         |
         |Expected: ${cyan(ClassDescs.binaryNameOf(clazz))}
         |Actual:   ${red(illegalThisType.toString)}
         |
         |${underline("Explanation:")} The first formal parameter of any method must be 'this' and must
         |have the same type as the superclass. For example:
         |
         |  new ${ClassDescs.simpleNameOf(clazz)} {
         |      def $name(_this: ${ClassDescs.simpleNameOf(clazz)}, ...): ... = ...
         |  }
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate an unimplemented superclass method.
    *
    * @param clazz  The type of the superclass.
    * @param method The unimplemented method.
    * @param loc    The source location of the object derivation.
    */
  case class NewObjectMissingMethod(clazz: ClassDesc, method: JavaMethod, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5467

    def summary: String = s"Missing implementation of method '${method.ref.name}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      val thisParam = s"_this: ${ClassDescs.simpleNameOf(clazz)}"
      val params = method.parameterNames.zip(method.ref.descriptor.parameterList().asScala).map {
        case (name, desc) => s"$name: ${formatSourceType(desc)}"
      }
      val returnType = formatSourceType(method.ref.descriptor.returnType())
      s""">> Missing implementation of method '${red(method.ref.name)}' of '${magenta(ClassDescs.binaryNameOf(clazz))}'.
         |
         |${highlight(loc, "new object", fmt)}
         |
         |${underline("Explanation:")} Add a method with the following signature:
         |
         |  def ${method.ref.name}(${(thisParam :: params).mkString(", ")}): $returnType = ...
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a class lacks a public zero-argument constructor.
    *
    * @param clazz the class.
    * @param loc   the source location of the new object expression.
    */
  case class NewObjectMissingPublicZeroArgConstructor(clazz: ClassDesc, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5578

    def summary: String = s"Class '${ClassDescs.binaryNameOf(clazz)}' lacks a public zero-argument constructor."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Class '${red(ClassDescs.binaryNameOf(clazz))}' lacks a public zero-argument constructor.
         |
         |${highlight(loc, "missing constructor", fmt)}
         |
         |${underline("Explanation:")} A 'new' expression requires the class to have a public
         |constructor with no arguments.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate a missing `this` parameter for a method.
    *
    * @param clazz The expected `this` type.
    * @param name  The name of the method with the missing `this` parameter.
    * @param loc   The source location of the method.
    */
  case class NewObjectMissingThisArg(clazz: ClassDesc, name: String, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5689

    def summary: String = s"Missing 'this' parameter for method '$name'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Missing 'this' parameter for method '${red(name)}'.
         |
         |${highlight(loc, "missing 'this' parameter", fmt)}
         |
         |${underline("Explanation:")} The first formal parameter of any method must be 'this' and must
         |have the same type as the superclass. For example:
         |
         |  new ${ClassDescs.simpleNameOf(clazz)} {
         |      def $name(_this: ${ClassDescs.simpleNameOf(clazz)}, ...): ... = ...
         |  }
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a class is non-public.
    *
    * @param clazz the class.
    * @param loc   the source location of the new object expression.
    */
  case class NewObjectNonPublicClass(clazz: ClassDesc, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5792

    def summary: String = s"Class '${ClassDescs.binaryNameOf(clazz)}' is not public."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Class '${red(ClassDescs.binaryNameOf(clazz))}' is not public.
         |
         |${highlight(loc, "non-public class", fmt)}
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that an object derivation includes a method that doesn't exist
    * in the superclass being implemented.
    *
    * @param clazz The type of superclass.
    * @param name  The name of the undefined method.
    * @param loc   The source location of the method.
    */
  case class NewObjectUndefinedMethod(clazz: ClassDesc, name: String, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5803

    def summary: String = s"Method '$name' not found in superclass '${ClassDescs.binaryNameOf(clazz)}'."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Method '${red(name)}' not found in superclass '${magenta(ClassDescs.binaryNameOf(clazz))}'.
         |
         |${highlight(loc, "undefined method", fmt)}
         |
         |${underline("Explanation:")} The method does not exist in the superclass with
         |the given signature. Check the method name and parameter types.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a constructor body is not a `super(...)` call.
    *
    * @param clazz the class or interface being extended.
    * @param loc   the source location of the constructor.
    */
  case class NewObjectConstructorMissingSuperCall(clazz: ClassDesc, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5815

    def summary: String = "Constructor body must be a single 'super(...)' call."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> Constructor body must be a single '${red("super(...)")}' call.
         |
         |${highlight(loc, "invalid constructor body", fmt)}
         |
         |${underline("Explanation:")} The body of a constructor in a 'new' expression must
         |be single a 'super(...)' invocation.
         |""".stripMargin
    }
  }

  /**
    * An error raised to indicate that a 'new' expression has more than one constructor.
    *
    * @param clazz the class or interface being extended.
    * @param loc   the source location of the new object expression.
    */
  case class NewObjectTooManyConstructors(clazz: ClassDesc, loc: SourceLocation) extends SafetyError {
    def code: ErrorCode = ErrorCode.E5826

    def summary: String = "A 'new' expression can have at most one constructor."

    def message(fmt: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import fmt.*
      s""">> A '${red("new")}' expression can have at most one constructor.
         |
         |${highlight(loc, "too many constructors", fmt)}
         |
         |${underline("Explanation:")} A 'new' expression that extends a class or interface
         |can define at most one constructor.
         |""".stripMargin
    }
  }

  /**
    * Returns the Java type `desc` as it would be written in the signature of a method
    * in a `new` expression, e.g. `Int32`, `String`, `Object`, or `Array[Int32, IO]`.
    */
  private def formatSourceType(desc: ClassDesc): String = {
    if (desc.isArray)
      s"Array[${formatSourceType(desc.componentType())}, IO]"
    else JavaTypes.flixTypeOf(desc, 0) match {
      case Type.Cst(TypeConstructor.Native(d, _), _) => ClassDescs.simpleNameOf(d)
      case tpe => tpe.toString
    }
  }
}
