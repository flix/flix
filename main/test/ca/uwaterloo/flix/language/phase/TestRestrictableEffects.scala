/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.language.CompilationMessage
import ca.uwaterloo.flix.language.ast.TypedAst
import ca.uwaterloo.flix.language.errors.{KindError, NameError, RedundancyError, ResolutionError, TypeError}
import ca.uwaterloo.flix.language.fmt.{FormatOptions, Pretty}
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

/**
  * Tests of the prototype of restrictable effects: closed effect families with one operation, type checking only.
  */
class TestRestrictableEffects extends AnyFunSuite with TestUtils {

  /** The declarations shared by the tests. */
  private val Prelude: String =
    """
      |eff Abort[i] {
      |    closed enum Reason[i] {
      |        case DivByZero
      |        case UnboundVar(String)
      |    }
      |    def abort(r: Reason[i]): Void
      |}
      |
      |eff Alarm[i] {
      |    closed enum Condition[i] {
      |        case OverTemp(Float64)
      |        case Stall
      |        case Fire
      |    }
      |    def alarm(c: Condition[i]): Unit
      |}
      |
      |eff Log {
      |    def log(s: String): Unit
      |}
      |
      |enum Opt[t] {
      |    case Non
      |    case Som(t)
      |}
      |
      |def raiseDiv(): Int32 \ Abort[DivByZero] = Abort.abort(Abort.DivByZero)
      |
      |def raiseVar(): Int32 \ Abort[UnboundVar] = Abort.abort(Abort.UnboundVar("x"))
      |
      |def onlyVar(_: Abort.Reason[UnboundVar]): Unit = ()
      |""".stripMargin

  /** Type checks `s` after the shared declarations. */
  private def checkWithPrelude(s: String): (Option[TypedAst.Root], List[CompilationMessage]) =
    check(Prelude + s, Options.TestWithLibNix)

  /**
    * Returns the types of the caught values bound by the clauses of the `intercept` that is the body of the def `name`.
    */
  private def caughtTypes(result: (Option[TypedAst.Root], List[CompilationMessage]), name: String): List[String] = {
    expectSuccess(result)
    val root = result._1.get
    val defn = root.defs.collectFirst { case (sym, d) if sym.text == name => d }.get
    defn.exp match {
      case TypedAst.Expr.Intercept(_, _, rules, _, _, _) =>
        rules.flatMap(_.pat match {
          case TypedAst.InterceptPattern.Case(alias, _, _, _) => alias
          case TypedAst.InterceptPattern.Wild(alias, _) => alias
        }).map(bnd => Pretty.tpe(bnd.tpe)(FormatOptions.Default).plain)
      case e => fail(s"Expected an intercept expression, but found ${e.getClass.getSimpleName}.")
    }
  }

  //
  // Raising.
  //

  test("Raise.01") {
    val input = """def f(): Int32 \ Abort[DivByZero] = Abort.abort(Abort.DivByZero)"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Raise.02") {
    val input =
      """
        |def f(b: Bool): Int32 \ Abort[DivByZero + UnboundVar] =
        |    if (b) Abort.abort(Abort.DivByZero) else Abort.abort(Abort.UnboundVar("x"))
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Raise.03") {
    // The family distributes over union.
    val input =
      """
        |def f(b: Bool): Int32 \ Abort[DivByZero] + Abort[UnboundVar] =
        |    if (b) Abort.abort(Abort.DivByZero) else Abort.abort(Abort.UnboundVar("x"))
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Raise.04") {
    // The family without an index is the whole family.
    val input =
      """
        |def f(b: Bool): Int32 \ Abort =
        |    if (b) Abort.abort(Abort.DivByZero) else Abort.abort(Abort.UnboundVar("x"))
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Raise.05") {
    // An effect value is a value: it can be built, passed and raised later.
    val input =
      """
        |def mk(s: String): Abort.Reason[UnboundVar] = Abort.UnboundVar(s)
        |
        |def send(r: Abort.Reason[i]): Void \ Abort[i] = Abort.abort(r)
        |
        |def f(): Void \ Abort[UnboundVar] = send(mk("x"))
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Raise.Eval.01") {
    val input =
      """
        |enum Expr {
        |    case Cst(Int32)
        |    case Var(String)
        |    case Neg(Expr)
        |    case Inv(Expr)
        |}
        |
        |def isZero(_: Int32): Bool = ???
        |
        |def eval(expr: Expr, env: String -> Opt[Int32]): Int32 \ Abort[DivByZero + UnboundVar] =
        |    match expr {
        |        case Expr.Cst(n) => n
        |        case Expr.Var(x) => match env(x) {
        |            case Opt.Som(v) => v
        |            case Opt.Non    => Abort.abort(Abort.UnboundVar(x))
        |        }
        |        case Expr.Neg(e) => eval(e, env)
        |        case Expr.Inv(e) =>
        |            let v = eval(e, env);
        |            if (isZero(v)) Abort.abort(Abort.DivByZero) else v
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Raise.Sad.01") {
    val input = """def f(): Int32 \ Abort[UnboundVar] = Abort.abort(Abort.DivByZero)"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Raise.Sad.02") {
    val input = """def f(): Int32 = Abort.abort(Abort.DivByZero)"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Raise.Sad.03") {
    // A declared effect is exact: there is no subeffecting on a def.
    val input = """def f(): Int32 \ Abort[DivByZero + UnboundVar] = Abort.abort(Abort.DivByZero)"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Raise.Sad.04") {
    // A case of another family.
    val input = """def f(): Unit \ Abort[DivByZero] = Abort.abort(Alarm.Stall)"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Raise.Sad.05") {
    // An index mentions only the cases of its own family.
    val input = """def f(): Int32 \ Abort[Stall] = 1"""
    expectError[ResolutionError](checkWithPrelude(input))
  }

  test("Raise.Sad.06") {
    // An ordinary effect with the name of a family: a name error, and the solver meets a family without cases.
    val input =
      """
        |eff Abort {
        |    def abort(m: String): Void
        |}
        |
        |def f(): Int32 \ Abort[DivByZero] = Abort.abort(Abort.DivByZero)
        |
        |def g(): Int32 \ Abort = Abort.abort("message")
      """.stripMargin
    expectError[NameError](checkWithPrelude(input), allowUnknown = true)
  }

  //
  // Effect values.
  //

  test("Value.01") {
    // Two indices are equal when they are equal as Boolean formulas.
    val input = """def f(r: Abort.Reason[i & i]): Abort.Reason[i] = r"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Value.02") {
    // A complement is taken within the family, and the family is closed.
    val input = """def f(r: Abort.Reason[~DivByZero]): Abort.Reason[UnboundVar] = r"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Value.Sad.01") {
    val input = """def f(r: Abort.Reason[i]): Abort.Reason[j] = r"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Value.Sad.02") {
    // An effect value is not widened.
    val input = """def f(r: Abort.Reason[DivByZero]): Abort.Reason[DivByZero + UnboundVar] = r"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Value.Sad.03") {
    val input = """def f(g: Unit -> a \ Abort[i]): a \ Abort[j] = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  //
  // Handling.
  //

  test("Intercept.HandleAll.01") {
    val input =
      """
        |def handleAll(f: Unit -> a \ Abort[i]): Opt[a] \ {} =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero     => Opt.Non
        |        case UnboundVar(_) => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.HandleOne.01") {
    val input =
      """
        |def handleOne(f: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.HandleAny.01") {
    val input =
      """
        |def handleAny(f: Unit -> a \ Abort[i]): Opt[a] \ {} =
        |    intercept Opt.Som(f()) with Abort {
        |        case _ => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.LogAll.01") {
    val input =
      """
        |def logAll(f: Unit -> a \ Abort[i]): a \ Abort[i] + Log =
        |    intercept f() with Abort {
        |        case r @ UnboundVar(x) => { Log.log(x); Abort.abort(r) }
        |        case r                 => { Log.log("error"); Abort.abort(r) }
        |    }
      """.stripMargin
    val result = checkWithPrelude(input)
    // Each caught value keeps its index: the matched case, and the residual of the cases not matched.
    assertResult(List("Reason[i & UnboundVar]", "Reason[i & (~UnboundVar)]"))(caughtTypes(result, "logAll"))
  }

  test("Intercept.Reraise.01") {
    // Re-raising the caught value gives back what the clause removed.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i] =
        |    intercept Opt.Som(g()) with Abort {
        |        case r @ DivByZero => Abort.abort(r)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Reraise.02") {
    // Raising a fresh value instead adds its case, whether or not the body can raise it.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): a \ Abort[(i - UnboundVar) + DivByZero] =
        |    intercept g() with Abort {
        |        case UnboundVar(_) => Abort.abort(Abort.DivByZero)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Nested.01") {
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ {} =
        |    intercept (intercept Opt.Som(g()) with Abort { case DivByZero => Opt.Non }) with Abort {
        |        case UnboundVar(_) => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.TwoFamilies.01") {
    // A handler of one family leaves the other alone.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i] + Alarm[j]): Opt[a] \ Alarm[j] =
        |    intercept Opt.Som(g()) with Abort {
        |        case _ => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Monitor.01") {
    val input =
      """
        |def monitor(f: Unit -> a \ Alarm[i]): Opt[a] \ Alarm[i - OverTemp - Fire] =
        |    intercept Opt.Som(f()) with Alarm {
        |        case OverTemp(_), k => k()
        |        case Fire           => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Monitor.02") {
    val input =
      """
        |def monitor(f: Unit -> a \ Alarm[i]): Opt[a] \ {} =
        |    intercept Opt.Som(f()) with Alarm {
        |        case OverTemp(_), k => k()
        |        case Stall, k       => k()
        |        case Fire           => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Sad.01") {
    // A partial handler is not pure.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ {} =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.02") {
    // A partial handler removes the case it handles.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i] =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.03") {
    // A re-raise is an effect.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): a \ Log =
        |    intercept g() with Abort {
        |        case r => { Log.log("error"); Abort.abort(r) }
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.04") {
    // A fresh value widens the effect.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): a \ Abort[i] =
        |    intercept g() with Abort {
        |        case UnboundVar(_) => Abort.abort(Abort.DivByZero)
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.05") {
    // A caught value is not widened: `i & UnboundVar` is not `UnboundVar`.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - UnboundVar] =
        |    intercept Opt.Som(g()) with Abort {
        |        case r @ UnboundVar(_) => { onlyVar(r); Opt.Non }
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.06") {
    // The payload has the type the case declares.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - UnboundVar] =
        |    intercept Opt.Som(g()) with Abort {
        |        case UnboundVar(x) => if (x) Opt.Non else Opt.Non
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.07") {
    // The resumption takes the result of the operation.
    val input =
      """
        |def f(g: Unit -> a \ Alarm[i]): Opt[a] \ Alarm[i - OverTemp] =
        |    intercept Opt.Som(g()) with Alarm {
        |        case OverTemp(_), k => k(42)
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.08") {
    val input =
      """
        |def f(g: Unit -> a \ Alarm[i]): Opt[a] \ {} =
        |    intercept Opt.Som(g()) with Alarm {
        |        case OverTemp(_), k => k()
        |        case Fire           => Opt.Non
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.09") {
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i] =
        |    intercept Opt.Som(g()) with Abort {
        |        case Overflow => Opt.Non
        |    }
      """.stripMargin
    expectError[ResolutionError.UndefinedTag](checkWithPrelude(input))
  }

  test("Intercept.Sad.10") {
    // A family is not handled by `handler`.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ {} =
        |    run Opt.Som(g()) with handler Abort {
        |        def abort(_, _) = Opt.Non
        |    }
      """.stripMargin
    expectError[ResolutionError.IllegalHandlerOfFamily](checkWithPrelude(input))
  }

  //
  // Effect variables.
  //

  test("EffVar.Exclusion.01") {
    // Polymorphic effect exclusion: `f` may raise `DivByZero`, but no other case of `Abort`.
    val input =
      """
        |def h(f: Unit -> a \ ef - Abort[~DivByZero]): Opt[a] \ ef - Abort =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def g(): Opt[Int32] \ {} = h(raiseDiv)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("EffVar.Exclusion.Sad.01") {
    val input =
      """
        |def h(f: Unit -> a \ ef - Abort[~DivByZero]): Opt[a] \ ef - Abort =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def g(): Opt[Int32] \ {} = h(raiseVar)
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("EffVar.Partial.01") {
    // A partial handler over any effect, not only over `Abort[i]`.
    val input =
      """
        |def partial(f: Unit -> a \ ef): Opt[a] \ ef - Abort[DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def g1(): Opt[Int32] \ {} = partial(raiseDiv)
        |
        |def g2(): Opt[Int32] \ Abort[UnboundVar] = partial(raiseVar)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("EffVar.Partial.Sad.01") {
    val input =
      """
        |def partial(f: Unit -> a \ ef): Opt[a] \ ef - Abort[DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def g(): Opt[Int32] \ {} = partial(raiseVar)
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("EffVar.Total.01") {
    val input =
      """
        |def total(f: Unit -> a \ ef): Opt[a] \ ef - Abort =
        |    intercept Opt.Som(f()) with Abort {
        |        case _ => Opt.Non
        |    }
        |
        |def g(): Opt[Int32] \ {} = total(raiseVar)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("EffVar.LogAny.01") {
    // The caught value of a handler over an effect variable is typed with the projection of the variable onto the family.
    val input =
      """
        |def logAny(f: Unit -> a \ ef): a \ ef + Log =
        |    intercept f() with Abort {
        |        case r @ UnboundVar(x) => { Log.log(x); Abort.abort(r) }
        |        case r                 => { Log.log("error"); Abort.abort(r) }
        |    }
        |
        |def g(): Int32 \ Abort[UnboundVar] + Log = logAny(raiseVar)
      """.stripMargin
    val result = checkWithPrelude(input)
    assertResult(List("Reason[(ef & Abort) & UnboundVar]", "Reason[(ef & Abort) & (~UnboundVar)]"))(caughtTypes(result, "logAny"))
  }

  /////////////////////////////////////////////////////////////////////////////
  // A motivating example: an evaluator and its handlers                     //
  /////////////////////////////////////////////////////////////////////////////

  //
  // The declarations of the example, with the core library. The environment of `eval` is a function,
  // since the core library has no `Map`.
  //

  /** The declarations of the example. `EVAL_EFFECT` is the declared effect of `eval`. */
  private val ExampleDecls: String =
    """
      |eff Abort[i] {
      |    closed enum Reason[i] {
      |        case DivByZero
      |        case UnboundVar(String)
      |    }
      |
      |    def abort(r: Reason[i]): Void
      |}
      |
      |eff Alarm[i] {
      |    closed enum Condition[i] {
      |        case OverTemp(Float64)
      |        case Stall
      |        case Fire
      |    }
      |    def alarm(c: Condition[i]): Unit
      |}
      |
      |enum Option[t] {
      |    case None
      |    case Some(t)
      |}
      |
      |enum Expr {
      |    case Cst(Int32)
      |    case Var(String)
      |    case Add(Expr, Expr)
      |    case Div(Expr, Expr)
      |}
      |
      |def eval(expr: Expr, env: String -> Option[Int32]): Int32 \ EVAL_EFFECT =
      |    match expr {
      |        case Expr.Cst(n) => n
      |        case Expr.Var(x) => match env(x) {
      |            case Option.Some(v) => v
      |            case Option.None    => Abort.abort(Abort.UnboundVar(x))
      |        }
      |        case Expr.Add(e1, e2) => eval(e1, env) + eval(e2, env)
      |        case Expr.Div(e1, e2) =>
      |            let v1 = eval(e1, env);
      |            let v2 = eval(e2, env);
      |            if (v2 == 0) Abort.abort(Abort.DivByZero) else v1 / v2
      |    }
      |
      |def handleAll(f: Unit -> a \ Abort[i]): Option[a] \ {} =
      |    intercept Option.Some(f()) with Abort {
      |        case DivByZero     => Option.None
      |        case UnboundVar(_) => Option.None
      |    }
      |
      |def handleOne(f: Unit -> a \ Abort[i]): Option[a] \ Abort[i - DivByZero] =
      |    intercept Option.Some(f()) with Abort {
      |        case DivByZero => Option.None
      |    }
      |
      |def handleAny(f: Unit -> a \ Abort[i]): Option[a] \ {} =
      |    intercept Option.Some(f()) with Abort {
      |        case _ => Option.None
      |    }
      |
      |def logAll(f: Unit -> a \ Abort[i]): a \ Abort[i] + IO =
      |    intercept f() with Abort {
      |        case r @ UnboundVar(x) => { println("Unbound ${x}"); Abort.abort(r) }
      |        case r                 => { println("Error"); Abort.abort(r) }
      |    }
      |
      |def h(f: Unit -> a \ ef - Abort[~DivByZero]): Option[a] \ ef - Abort =
      |    intercept Option.Some(f()) with Abort {
      |        case DivByZero => Option.None
      |    }
      |
      |def monitor(f: Unit -> a \ Alarm[i]): Option[a] \ Alarm[i - OverTemp - Fire] =
      |    intercept Option.Some(f()) with Alarm {
      |        case OverTemp(_), k => k()
      |        case Fire, _        => Option.None
      |    }
      |""".stripMargin

  /** Type checks `s` after the declarations of the example, with `eval` declared at the effect `evalEffect`. */
  private def checkExample(s: String, evalEffect: String = "Abort[DivByZero + UnboundVar]"): (Option[TypedAst.Root], List[CompilationMessage]) =
    check(ExampleDecls.replace("EVAL_EFFECT", evalEffect) + s, Options.TestWithLibMin)

  test("Motivation.Decls.01") {
    // Every definition over the closed `Abort` and over `Alarm`: `eval`, `handleAll`, `handleOne`, `handleAny`, `logAll`, `h`, `monitor`.
    expectSuccess(checkExample(""))
  }

  test("Motivation.Eval.01") {
    // "Notably, this signature is equivalent to": the family distributes over union.
    expectSuccess(checkExample("", evalEffect = "Abort[DivByZero] + Abort[UnboundVar]"))
  }

  test("Motivation.Eval.Sad.01") {
    // The signature of `eval` says which errors may occur: it cannot leave one out.
    expectError[TypeError](checkExample("", evalEffect = "Abort[DivByZero]"))
  }

  test("Motivation.Eval.Sad.02") {
    expectError[TypeError](checkExample("", evalEffect = "Abort[UnboundVar]"))
  }

  test("Motivation.HandleAll.01") {
    val input = """def client(e: Expr, env: String -> Option[Int32]): Option[Int32] \ {} = handleAll(() -> eval(e, env))"""
    expectSuccess(checkExample(input))
  }

  test("Motivation.HandleOne.01") {
    // "applied to eval, whose effect is Abort[DivByZero + UnboundVar], the handler leaves exactly Abort[UnboundVar]"
    val input = """def client(e: Expr, env: String -> Option[Int32]): Option[Int32] \ Abort[UnboundVar] = handleOne(() -> eval(e, env))"""
    expectSuccess(checkExample(input))
  }

  test("Motivation.HandleOne.Sad.01") {
    val input = """def client(e: Expr, env: String -> Option[Int32]): Option[Int32] \ {} = handleOne(() -> eval(e, env))"""
    expectError[TypeError](checkExample(input))
  }

  test("Motivation.HandleOne.Sad.02") {
    val input = """def client(e: Expr, env: String -> Option[Int32]): Option[Int32] \ Abort[DivByZero + UnboundVar] = handleOne(() -> eval(e, env))"""
    expectError[TypeError](checkExample(input))
  }

  test("Motivation.HandleAny.01") {
    // The REPL: one handler for every error of `eval`.
    val input = """def repl(expr: Expr, env: String -> Option[Int32]): Option[Int32] \ {} = handleAny(() -> eval(expr, env))"""
    expectSuccess(checkExample(input))
  }

  test("Motivation.LogAll.01") {
    // "logAll does not widen the effect"
    val input = """def client(e: Expr, env: String -> Option[Int32]): Int32 \ Abort[DivByZero + UnboundVar] + IO = logAll(() -> eval(e, env))"""
    val result = checkExample(input)
    // "in the first clause, r has type Reason[i & UnboundVar] ... and in the second, Reason[i - UnboundVar]"
    assertResult(List("Reason[i & UnboundVar]", "Reason[i & (~UnboundVar)]"))(caughtTypes(result, "logAll"))
  }

  test("Motivation.LogAll.02") {
    // Logging a computation that raises one case leaves that one case.
    val input =
      """
        |def unbound(): Int32 \ Abort[UnboundVar] = Abort.abort(Abort.UnboundVar("x"))
        |
        |def client(): Int32 \ Abort[UnboundVar] + IO = logAll(unbound)
      """.stripMargin
    expectSuccess(checkExample(input))
  }

  test("Motivation.LogAll.Sad.01") {
    // "Had the handler instead aborted with a fresh value, e.g. Abort.abort(DivByZero), its effect would include Abort[DivByZero]"
    val input =
      """
        |def logFresh(f: Unit -> a \ Abort[i]): a \ Abort[i] + IO =
        |    intercept f() with Abort {
        |        case UnboundVar(x) => { println("Unbound ${x}"); Abort.abort(Abort.DivByZero) }
        |    }
      """.stripMargin
    expectError[TypeError](checkExample(input))
  }

  test("Motivation.LogAll.03") {
    val input =
      """
        |def logFresh(f: Unit -> a \ Abort[i]): a \ Abort[(i - UnboundVar) + DivByZero] + IO =
        |    intercept f() with Abort {
        |        case UnboundVar(x) => { println("Unbound ${x}"); Abort.abort(Abort.DivByZero) }
        |    }
      """.stripMargin
    expectSuccess(checkExample(input))
  }

  test("Motivation.Exclusion.01") {
    // `f` may raise `DivByZero`, but no other case of `Abort`; its other effects pass through.
    val input =
      """
        |def div(): Int32 \ Abort[DivByZero] + IO = { println("div"); Abort.abort(Abort.DivByZero) }
        |
        |def client(): Option[Int32] \ IO = h(div)
      """.stripMargin
    expectSuccess(checkExample(input))
  }

  test("Motivation.Exclusion.Sad.01") {
    // "including UnboundVar"
    val input =
      """
        |def unbound(): Int32 \ Abort[UnboundVar] = Abort.abort(Abort.UnboundVar("x"))
        |
        |def client(): Option[Int32] \ {} = h(unbound)
      """.stripMargin
    expectError[TypeError](checkExample(input))
  }

  test("Motivation.Exclusion.Sad.02") {
    val input = """def client(e: Expr, env: String -> Option[Int32]): Option[Int32] \ {} = h(() -> eval(e, env))"""
    expectError[TypeError](checkExample(input))
  }

  test("Motivation.Monitor.01") {
    // "if f has effect Alarm[OverTemp + Fire], then monitor(f) is pure"
    val input =
      """
        |def engine(): Unit \ Alarm[OverTemp + Fire] = {
        |    Alarm.alarm(Alarm.OverTemp(900.0));
        |    Alarm.alarm(Alarm.Fire)
        |}
        |
        |def client(): Option[Unit] \ {} = monitor(engine)
      """.stripMargin
    expectSuccess(checkExample(input))
  }

  test("Motivation.Monitor.02") {
    // "Stall has no clause and propagates to an enclosing handler"
    val input =
      """
        |def engine(): Unit \ Alarm[OverTemp + Stall] = {
        |    Alarm.alarm(Alarm.OverTemp(900.0));
        |    Alarm.alarm(Alarm.Stall)
        |}
        |
        |def client(): Option[Unit] \ Alarm[Stall] = monitor(engine)
      """.stripMargin
    expectSuccess(checkExample(input))
  }

  test("Motivation.Monitor.Sad.01") {
    val input =
      """
        |def engine(): Unit \ Alarm[OverTemp + Stall] = {
        |    Alarm.alarm(Alarm.OverTemp(900.0));
        |    Alarm.alarm(Alarm.Stall)
        |}
        |
        |def client(): Option[Unit] \ {} = monitor(engine)
      """.stripMargin
    expectError[TypeError](checkExample(input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // The motivating example: further properties                              //
  /////////////////////////////////////////////////////////////////////////////

  test("Universe.01") {
    // "Abort[i - DivByZero - UnboundVar] = Abort[{}] = {}": the family is closed, so the two cases are every case.
    val input = """def f(g: Unit -> a \ Abort[i - DivByZero - UnboundVar]): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Universe.02") {
    val input = """def f(g: Unit -> a \ Abort[{}]): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  /** `Abort` with a third case: "adding Overflow to Reason enlarges the universe". */
  private val Overflow: String =
    """
      |eff Fail[i] {
      |    closed enum Cause[i] {
      |        case DivByZero
      |        case UnboundVar(String)
      |        case Overflow(Int32)
      |    }
      |    def fail(c: Cause[i]): Void
      |}
      |""".stripMargin

  test("Extension.Sad.01") {
    // "handleAll leaves Abort[i - DivByZero - UnboundVar] unhandled and no longer type checks"
    val input =
      """
        |def handleAll(f: Unit -> a \ Fail[i]): Opt[a] \ {} =
        |    intercept Opt.Som(f()) with Fail {
        |        case DivByZero     => Opt.Non
        |        case UnboundVar(_) => Opt.Non
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(Overflow + input))
  }

  test("Extension.01") {
    // The body of `handleKnown` is that of `handleAll`; its signature keeps the cases it does not name.
    val input =
      """
        |def handleKnown(f: Unit -> a \ Fail[i]): Opt[a] \ Fail[i - DivByZero - UnboundVar] =
        |    intercept Opt.Som(f()) with Fail {
        |        case DivByZero     => Opt.Non
        |        case UnboundVar(_) => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Overflow + input))
  }

  test("Extension.02") {
    // "handleAny ... remains pure and unchanged when Overflow is added"
    val input =
      """
        |def handleAny(f: Unit -> a \ Fail[i]): Opt[a] \ {} =
        |    intercept Opt.Som(f()) with Fail {
        |        case _ => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Overflow + input))
  }

  test("Extension.03") {
    // With the third case named, the handler is total again.
    val input =
      """
        |def handleAll(f: Unit -> a \ Fail[i]): Opt[a] \ {} =
        |    intercept Opt.Som(f()) with Fail {
        |        case DivByZero     => Opt.Non
        |        case UnboundVar(_) => Opt.Non
        |        case Overflow(_)   => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Overflow + input))
  }

  test("Extension.04") {
    // Two families may share the names of their cases: a handler of one leaves the other alone.
    val input =
      """
        |def f(g: Unit -> a \ Fail[i] + Abort[j]): Opt[a] \ Fail[i - DivByZero] + Abort[j] =
        |    intercept Opt.Som(g()) with Fail {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Overflow + input))
  }

  test("Exclusion.Single.01") {
    // "ef - Abort[DivByZero] rules out only division by zero"
    val input =
      """
        |def g(f: Unit -> a \ ef - Abort[DivByZero]): a \ ef - Abort[DivByZero] = f()
        |
        |def client(): Int32 \ Abort[UnboundVar] = g(raiseVar)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Exclusion.Single.Sad.01") {
    val input =
      """
        |def g(f: Unit -> a \ ef - Abort[DivByZero]): a \ ef - Abort[DivByZero] = f()
        |
        |def client(): Int32 \ Abort[DivByZero] = g(raiseDiv)
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Exclusion.Family.01") {
    // "ef - Abort[1] rules out every case of Abort. Either way, effects of other families are unaffected."
    val input =
      """
        |def g(f: Unit -> a \ ef - Abort): a \ ef - Abort = f()
        |
        |def stall(): Unit \ Alarm[Stall] = Alarm.alarm(Alarm.Stall)
        |
        |def client(): Unit \ Alarm[Stall] = g(stall)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Exclusion.Family.Sad.01") {
    val input =
      """
        |def g(f: Unit -> a \ ef - Abort): a \ ef - Abort = f()
        |
        |def client(): Int32 \ Abort[UnboundVar] = g(raiseVar)
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("TwoComplements.01") {
    // "Case-index complement stays within a family: Abort[i - DivByZero] denotes the cases in i except DivByZero."
    val input = """def f(g: Unit -> a \ Abort[~DivByZero]): a \ Abort[UnboundVar] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("TwoComplements.02") {
    // "Effect complement ranges across families: ef - {Abort[DivByZero], Log}"
    val input =
      """
        |def g(f: Unit -> a \ ef - {Abort[DivByZero], Log}): a \ ef - {Abort[DivByZero], Log} = f()
        |
        |def stall(): Int32 \ Abort[UnboundVar] + Alarm[Stall] = { Alarm.alarm(Alarm.Stall); Abort.abort(Abort.UnboundVar("x")) }
        |
        |def client(): Int32 \ Abort[UnboundVar] + Alarm[Stall] = g(stall)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("TwoComplements.03") {
    // The complement of one case of `Abort`, as an effect, holds every case of `Alarm`.
    val input = """def f(g: Unit -> a \ Alarm[j] & ~Abort[DivByZero]): a \ Alarm[j] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Intro.01") {
    // "A handler for Abort[i] that handles DivByZero and, in a wildcard clause, logs and re-raises every other case has effect Abort[i - DivByZero]"
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] + Log =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => Opt.Non
        |        case r         => { Log.log("error"); Abort.abort(r) }
        |    }
      """.stripMargin
    val result = checkWithPrelude(input)
    assertResult(List("Reason[i & (~DivByZero)]"))(caughtTypes(result, "f"))
  }

  /** Two partial handlers, one per case of `Abort`. */
  private val Partials: String =
    """
      |def handleDiv(f: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
      |    intercept Opt.Som(f()) with Abort {
      |        case DivByZero => Opt.Non
      |    }
      |
      |def handleVar(f: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - UnboundVar] =
      |    intercept Opt.Som(f()) with Abort {
      |        case UnboundVar(_) => Opt.Non
      |    }
      |""".stripMargin

  test("Compose.01") {
    // "partial handlers compose: each subtracts exactly the cases it handles"
    val input = """def both(f: Unit -> a \ Abort[i]): Opt[Opt[a]] \ {} = handleVar(() -> handleDiv(f))"""
    expectSuccess(checkWithPrelude(Partials + input))
  }

  test("Compose.02") {
    // "partial handlers compose in any order"
    val input = """def both(f: Unit -> a \ Abort[i]): Opt[Opt[a]] \ {} = handleDiv(() -> handleVar(f))"""
    expectSuccess(checkWithPrelude(Partials + input))
  }

  test("Compose.03") {
    val input = """def one(f: Unit -> a \ Abort[i]): Opt[Opt[a]] \ Abort[i - DivByZero] = handleDiv(() -> handleDiv(f))"""
    expectSuccess(checkWithPrelude(Partials + input))
  }

  test("Compose.Sad.01") {
    val input = """def one(f: Unit -> a \ Abort[i]): Opt[Opt[a]] \ {} = handleDiv(() -> handleDiv(f))"""
    expectError[TypeError](checkWithPrelude(Partials + input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // Equivalences of effects                                                 //
  /////////////////////////////////////////////////////////////////////////////

  //
  // An equivalence `ef1 ≡ ef2` is checked by a function that takes a computation with effect `ef1`
  // and declares the effect `ef2`: a declared effect is exact, so it holds exactly when they are equal.
  //

  test("Calculus.Ex1") {
    // Alarm[OverTemp] ∪ Alarm[Fire] ≡ Alarm[{OverTemp, Fire}]
    val input = """def f(g: Unit -> a \ Alarm[OverTemp] + Alarm[Fire]): a \ Alarm[OverTemp + Fire] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Ex2") {
    // Abort[l - DivByZero] ∪ Abort[l - UnboundVar] ≡ Abort[l]: distinct labels are disjoint.
    val input = """def f(g: Unit -> a \ Abort[l - DivByZero] + Abort[l - UnboundVar]): a \ Abort[l] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Ex3") {
    // Alarm[l] ∩ ¬Alarm[Fire] ≡ Alarm[l - Fire]: the identity behind the effect that a partial handler leaves.
    val input = """def f(g: Unit -> a \ Alarm[l] & ~Alarm[Fire]): a \ Alarm[l - Fire] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Ex3.02") {
    val input = """def f(g: Unit -> a \ Alarm[l] - Alarm[Fire]): a \ Alarm[l - Fire] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Ex4") {
    // Abort[l ∩ {UnboundVar}] ∪ Abort[l - UnboundVar] ≡ Abort[l]: the re-indexing of logAll.
    val input = """def f(g: Unit -> a \ Abort[l & UnboundVar] + Abort[l - UnboundVar]): a \ Abort[l] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Distributes.01") {
    // SE-Idx-Join: Abort[i1 + i2] = Abort[i1] + Abort[i2], for every pair of indices.
    val input = """def f(g: Unit -> a \ Abort[i + j]): a \ Abort[i] + Abort[j] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Distributes.02") {
    // SE-Idx-Meet: Abort[i1 & i2] = Abort[i1] & Abort[i2].
    val input = """def f(g: Unit -> a \ Abort[i & j]): a \ Abort[i] & Abort[j] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Calculus.Hof.01") {
    // The function `hof`: each clause re-raises its case at its own index, and together they give back `Abort[l]`.
    val input =
      """
        |def hof(f: Unit -> Unit \ Abort[l]): Unit \ Abort[l] =
        |    intercept f() with Abort {
        |        case ex1 @ UnboundVar(_) => Abort.abort(ex1)
        |        case ex2 @ DivByZero     => Abort.abort(ex2)
        |    }
      """.stripMargin
    val result = checkWithPrelude(input)
    assertResult(List("Reason[l & UnboundVar]", "Reason[l & DivByZero]"))(caughtTypes(result, "hof"))
  }

  test("Calculus.Hof.02") {
    // The same with a residual: one case is re-raised, the other is not caught.
    val input =
      """
        |def hof(f: Unit -> Unit \ Abort[l]): Unit \ Abort[l] =
        |    intercept f() with Abort {
        |        case ex1 @ UnboundVar(_) => Abort.abort(ex1)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // Partial handlers and effect variables                                   //
  /////////////////////////////////////////////////////////////////////////////

  //
  // A handler of `DivByZero` over a body whose effect has an effect variable.
  //

  test("Imprecision.01") {
    // f : ef
    val input =
      """
        |def h(f: Unit -> a \ ef): Opt[a] \ ef - Abort[DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def pure(): Int32 = 1
        |
        |def client(): Opt[Int32] \ {} = h(pure)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Imprecision.02") {
    // f : ef + Abort[i]
    val input =
      """
        |def h(f: Unit -> a \ ef + Abort[i]): Opt[a] \ (ef + Abort[i]) - Abort[DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Imprecision.03") {
    // f : (ef - Abort[1]) + Abort[i], the split form.
    val input =
      """
        |def h(f: Unit -> a \ (ef - Abort) + Abort[i]): Opt[a] \ (ef - Abort) + Abort[i - DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Imprecision.04") {
    // f : ef, with a wildcard that handles everything.
    val input =
      """
        |def h(f: Unit -> a \ ef): Opt[a] \ ef - Abort =
        |    intercept Opt.Som(f()) with Abort {
        |        case _ => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Imprecision.05") {
    // Single-case exclusion: the body calls `f`, which may not raise `DivByZero`, and raises it itself.
    val input =
      """
        |def h(f: Unit -> Unit \ ef - Abort[DivByZero], b: Bool): Unit \ ef - Abort[DivByZero] =
        |    intercept { f(); if (b) Abort.abort(Abort.DivByZero) else () } with Abort {
        |        case DivByZero => ()
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Imprecision.06") {
    // Partial handlers compose over an effect variable too.
    val input =
      """
        |def handleDiv(f: Unit -> a \ ef): Opt[a] \ ef - Abort[DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def handleVar(f: Unit -> a \ ef): Opt[a] \ ef - Abort[UnboundVar] =
        |    intercept Opt.Som(f()) with Abort {
        |        case UnboundVar(_) => Opt.Non
        |    }
        |
        |def both(f: Unit -> a \ ef): Opt[Opt[a]] \ ef - Abort = handleVar(() -> handleDiv(f))
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Imprecision.Sad.01") {
    // A partial handler over an effect variable does not remove the family.
    val input =
      """
        |def h(f: Unit -> a \ ef): Opt[a] \ ef - Abort =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Imprecision.Sad.02") {
    // A wildcard that re-raises over an effect variable gives the effect back: the result is not `ef - Abort`.
    val input =
      """
        |def h(f: Unit -> a \ ef): a \ ef - Abort =
        |    intercept f() with Abort {
        |        case r => Abort.abort(r)
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // A larger family, and handlers that resume                               //
  /////////////////////////////////////////////////////////////////////////////

  /** A closed family after Rust's `std::io::ErrorKind`. */
  private val IoErrors: String =
    """
      |eff IoError[i] {
      |    closed enum ErrorKind[i] {
      |        case NotFound
      |        case PermissionDenied
      |        case ConnectionRefused
      |        case ConnectionReset
      |        case HostUnreachable
      |        case NetworkUnreachable
      |        case ConnectionAborted
      |        case NotConnected
      |        case AddrInUse
      |        case AddrNotAvailable
      |        case TimedOut
      |        case WouldBlock
      |        case StorageFull
      |        case Interrupted
      |        case UnexpectedEof
      |        case OutOfMemory
      |    }
      |    def raise(k: ErrorKind[i]): Void
      |}
      |
      |enum RequestError {
      |    case Connect
      |    case Timeout
      |}
      |
      |eff Request {
      |    def fail(e: RequestError): Void
      |}
      |
      |def classify(f: Unit -> a \ IoError[i]): a \ IoError[i - ConnectionRefused - ConnectionAborted - ConnectionReset - NotConnected - AddrNotAvailable - HostUnreachable - NetworkUnreachable - TimedOut - WouldBlock] + Request =
      |    intercept f() with IoError {
      |        case ConnectionRefused  => Request.fail(RequestError.Connect)
      |        case ConnectionAborted  => Request.fail(RequestError.Connect)
      |        case ConnectionReset    => Request.fail(RequestError.Connect)
      |        case NotConnected       => Request.fail(RequestError.Connect)
      |        case AddrNotAvailable   => Request.fail(RequestError.Connect)
      |        case HostUnreachable    => Request.fail(RequestError.Connect)
      |        case NetworkUnreachable => Request.fail(RequestError.Connect)
      |        case TimedOut           => Request.fail(RequestError.Timeout)
      |        case WouldBlock         => Request.fail(RequestError.Timeout)
      |    }
      |""".stripMargin

  test("ErrorKind.01") {
    // `classify_io_error` as a partial handler: "the type would track exactly which cases remain unhandled".
    expectSuccess(checkWithPrelude(IoErrors))
  }

  test("ErrorKind.02") {
    // A request that times out or finds nothing: only `NotFound` is left.
    val input =
      """
        |def request(b: Bool): Unit \ IoError[TimedOut + NotFound] =
        |    if (b) IoError.raise(IoError.TimedOut) else IoError.raise(IoError.NotFound)
        |
        |def client(b: Bool): Unit \ IoError[NotFound] + Request = classify(() -> request(b))
      """.stripMargin
    expectSuccess(checkWithPrelude(IoErrors + input))
  }

  test("ErrorKind.03") {
    // A request with only connection errors has no `IoError` left.
    val input =
      """
        |def request(b: Bool): Unit \ IoError[ConnectionReset + WouldBlock] =
        |    if (b) IoError.raise(IoError.ConnectionReset) else IoError.raise(IoError.WouldBlock)
        |
        |def client(b: Bool): Unit \ Request = classify(() -> request(b))
      """.stripMargin
    expectSuccess(checkWithPrelude(IoErrors + input))
  }

  test("ErrorKind.Sad.01") {
    val input =
      """
        |def request(b: Bool): Unit \ IoError[TimedOut + NotFound] =
        |    if (b) IoError.raise(IoError.TimedOut) else IoError.raise(IoError.NotFound)
        |
        |def client(b: Bool): Unit \ Request = classify(() -> request(b))
      """.stripMargin
    expectError[TypeError](checkWithPrelude(IoErrors + input))
  }

  test("ErrorKind.04") {
    // The wildcard of the Rust function, kept: every remaining case becomes one request error.
    val input =
      """
        |def classifyAll(f: Unit -> a \ IoError[i]): a \ Request =
        |    intercept f() with IoError {
        |        case TimedOut   => Request.fail(RequestError.Timeout)
        |        case WouldBlock => Request.fail(RequestError.Timeout)
        |        case _          => Request.fail(RequestError.Connect)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(IoErrors + input))
  }

  /** Two effects whose handlers resume: every case resumes with a value of one type. */
  private val Resumables: String =
    """
      |eff Print[i] {
      |    closed enum Item[i] {
      |        case PrintString(String)
      |        case PrintInt(Int32)
      |        case PrintBool(Bool)
      |    }
      |    def print(x: Item[i]): Unit
      |}
      |
      |eff NeedsValue[i] {
      |    closed enum Need[i] {
      |        case UBInt
      |        case UBString
      |        case UBBool
      |    }
      |    def need(n: Need[i]): Int32
      |}
      |""".stripMargin

  test("Resumptions.Print.01") {
    // try { throw Print[PrintString]("Hello World"); throw Print[PrintInt](67) } catch (Print[PrintString], k) { k() }
    val input =
      """
        |def f(): Unit \ Print[PrintInt] =
        |    intercept { Print.print(Print.PrintString("Hello World")); Print.print(Print.PrintInt(67)) } with Print {
        |        case PrintString(_), k => k()
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Resumables + input))
  }

  test("Resumptions.NeedsValue.01") {
    // function f(g) { try { g() } catch (NeedsValue[UBInt], k) { k(42) } } : e - NeedsValue[UBInt]
    val input =
      """
        |def f(g: Unit -> a \ ef): a \ ef - NeedsValue[UBInt] =
        |    intercept g() with NeedsValue {
        |        case UBInt, k => k(42)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Resumables + input))
  }

  test("Resumptions.NeedsValue.02") {
    // The result of the operation is the value the resumption was given.
    val input =
      """
        |def ask(): Int32 \ NeedsValue[UBInt] = NeedsValue.need(NeedsValue.UBInt)
        |
        |def f(): Int32 \ {} =
        |    intercept ask() with NeedsValue {
        |        case UBInt, k => k(42)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(Resumables + input))
  }

  test("Resumptions.NeedsValue.Sad.01") {
    // A resumption takes the result type of the operation, whatever the case.
    val input =
      """
        |def f(g: Unit -> a \ ef): a \ ef - NeedsValue[UBString] =
        |    intercept g() with NeedsValue {
        |        case UBString, k => k("X")
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(Resumables + input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // The two Boolean algebras                                                //
  /////////////////////////////////////////////////////////////////////////////

  test("Index.Laws.01") {
    val input = """def f(g: Unit -> a \ Abort[i & ~i]): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.02") {
    val input = """def f(g: Unit -> a \ Abort[i + ~i]): a \ Abort = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.03") {
    val input = """def f(g: Unit -> a \ Abort[~~i]): a \ Abort[i] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.04") {
    // De Morgan.
    val input = """def f(g: Unit -> a \ Abort[~(i + j)]): a \ Abort[~i & ~j] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.05") {
    // Two cases are disjoint.
    val input = """def f(g: Unit -> a \ Abort[DivByZero & UnboundVar]): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.06") {
    // The cases of a closed family are the whole family.
    val input = """def f(g: Unit -> a \ Abort[DivByZero + UnboundVar]): a \ Abort = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.07") {
    // Absorption.
    val input = """def f(g: Unit -> a \ Abort[i + (i & j)]): a \ Abort[i] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.08") {
    // Difference is intersection with the complement.
    val input = """def f(g: Unit -> a \ Abort[i - j]): a \ Abort[i & ~j] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.Laws.09") {
    // The three cases of `Alarm`: the complement of one is the other two.
    val input = """def f(g: Unit -> a \ Alarm[~Stall]): a \ Alarm[OverTemp + Fire] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Index.AsWritten.01") {
    // A declared index is kept as it was written: it is not simplified to the whole family.
    val input =
      """
        |def f(b: Bool): Int32 \ Abort[DivByZero + UnboundVar] =
        |    if (b) Abort.abort(Abort.DivByZero) else Abort.abort(Abort.UnboundVar("x"))
      """.stripMargin
    val result = checkWithPrelude(input)
    expectSuccess(result)
    val defn = result._1.get.defs.collectFirst { case (sym, d) if sym.text == "f" => d }.get
    assertResult("Abort[DivByZero + UnboundVar]")(Pretty.tpe(defn.spec.eff)(FormatOptions.Default).plain)
  }

  test("Index.AsWritten.02") {
    val input = """def f(g: Unit -> a \ Abort[i - DivByZero]): a \ Abort[i & ~DivByZero] = g()"""
    val result = checkWithPrelude(input)
    expectSuccess(result)
    val defn = result._1.get.defs.collectFirst { case (sym, d) if sym.text == "f" => d }.get
    assertResult("Abort[i & (~DivByZero)]")(Pretty.tpe(defn.spec.eff)(FormatOptions.Default).plain)
  }

  test("Index.Laws.Sad.01") {
    val input = """def f(g: Unit -> a \ Abort[i]): a \ Abort[i + DivByZero] = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Index.Laws.Sad.02") {
    val input = """def f(g: Unit -> a \ Abort[i]): a \ Abort[i - DivByZero] = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Index.Laws.Sad.03") {
    val input = """def f(g: Unit -> a \ Abort[i + j]): a \ Abort[i] = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Index.Laws.Sad.04") {
    // An index variable is not known to be empty.
    val input = """def f(g: Unit -> a \ Abort[i]): a \ {} = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Index.Laws.Sad.05") {
    // An index variable is not known to be the whole family.
    val input = """def f(g: Unit -> a \ Abort[i]): a \ Abort = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Index.Laws.Sad.06") {
    // The complement of one case of `Alarm` is not another case.
    val input = """def f(g: Unit -> a \ Alarm[~Stall]): a \ Alarm[Fire] = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Effect.Laws.01") {
    val input = """def f(g: Unit -> a \ Abort[i] - Abort[i]): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.02") {
    val input = """def f(g: Unit -> a \ (Abort[i] + Log) - Abort): a \ Log = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.03") {
    // Two families are disjoint, whatever their indices.
    val input = """def f(g: Unit -> a \ Abort[i] & Alarm[j]): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.04") {
    val input = """def f(g: Unit -> a \ Abort & Alarm): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.05") {
    val input = """def f(g: Unit -> a \ Abort[i] - Alarm): a \ Abort[i] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.06") {
    // A family and an ordinary effect are disjoint.
    val input = """def f(g: Unit -> a \ Abort[i] & Log): a \ {} = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.07") {
    // The effect complement of `Abort[i]`, within `Abort`, is the index complement.
    val input = """def f(g: Unit -> a \ ~Abort[i] & Abort): a \ Abort[~i] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.08") {
    // Subtracting one index of a family from another.
    val input = """def f(g: Unit -> a \ Abort[i] - Abort[j]): a \ Abort[i - j] = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.09") {
    // An effect variable minus the family, plus the family: the variable and the family.
    val input = """def f(g: Unit -> a \ (ef - Abort) + Abort): a \ ef + Abort = g()"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Effect.Laws.Sad.01") {
    val input = """def f(g: Unit -> a \ Abort[i] - Alarm[j]): a \ {} = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Effect.Laws.Sad.02") {
    // Removing a family from an effect variable is not removing the variable.
    val input = """def f(g: Unit -> a \ ef - Abort): a \ {} = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Effect.Laws.Sad.03") {
    val input = """def f(g: Unit -> a \ Abort[i] + Alarm[j]): a \ Abort[i] = g()"""
    expectError[TypeError](checkWithPrelude(input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // Index polymorphism                                                      //
  /////////////////////////////////////////////////////////////////////////////

  test("Poly.01") {
    // One function, used at two indices in one body.
    val input =
      """
        |def send(r: Abort.Reason[i]): Unit \ Abort[i] = Abort.abort(r)
        |
        |def f(): Unit \ Abort[DivByZero + UnboundVar] = {
        |    send(Abort.DivByZero);
        |    send(Abort.UnboundVar("x"))
        |}
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Poly.02") {
    val input = """def both(f: Unit -> Unit \ Abort[i], g: Unit -> Unit \ Abort[j]): Unit \ Abort[i + j] = { f(); g() }"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Poly.03") {
    // The effect of an unannotated lambda is inferred with its index.
    val input =
      """
        |def f(): Int32 \ Abort[DivByZero] = {
        |    let g = () -> Abort.abort(Abort.DivByZero);
        |    g()
        |}
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Poly.04") {
    // An index-polymorphic handler, used at two indices.
    val input =
      """
        |def handleDiv(f: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
        |    intercept Opt.Som(f()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
        |
        |def g1(): Opt[Int32] \ {} = handleDiv(raiseDiv)
        |
        |def g2(): Opt[Int32] \ Abort[UnboundVar] = handleDiv(raiseVar)
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Poly.05") {
    // A computation of two families, each with an index variable of its own.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i] + Alarm[j]): Opt[a] \ Abort[i - DivByZero] + Alarm[j - Fire] =
        |    intercept (intercept Opt.Som(g()) with Abort { case DivByZero => Opt.Non }) with Alarm {
        |        case Fire => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Poly.Sad.01") {
    val input = """def both(f: Unit -> Unit \ Abort[i], g: Unit -> Unit \ Abort[j]): Unit \ Abort[i] = { f(); g() }"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Poly.Sad.02") {
    // An index variable belongs to one family.
    val input = """def f(g: Unit -> Unit \ Abort[i] + Alarm[i]): Unit \ Abort[i] + Alarm[i] = g()"""
    expectError[KindError](checkWithPrelude(input))
  }

  test("Poly.Sad.03") {
    // An index is not an effect.
    val input = """def f(r: Abort.Reason[i]): Unit \ i = Abort.abort(r)"""
    expectError[KindError](checkWithPrelude(input))
  }

  test("Poly.Sad.04") {
    // An effect is not an index.
    val input = """def f(g: Unit -> Unit \ Abort[Log]): Unit = ???"""
    expectError[KindError.UnexpectedKind](checkWithPrelude(input))
  }

  test("Poly.Sad.05") {
    // A type is not an index.
    val input = """def f(g: Unit -> Unit \ Abort[Int32]): Unit = ???"""
    expectError[KindError.UnexpectedKind](checkWithPrelude(input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // Effect values, continued                                                //
  /////////////////////////////////////////////////////////////////////////////

  test("Value.03") {
    val input = """def f(): Opt[Abort.Reason[DivByZero]] = Opt.Som(Abort.DivByZero)"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Value.04") {
    // A value that was stored is raised at its index.
    val input =
      """
        |def f(o: Opt[Abort.Reason[i]]): Unit \ Abort[i] = match o {
        |    case Opt.Som(r) => Abort.abort(r)
        |    case Opt.Non    => ()
        |}
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Value.05") {
    val input = """def f(b: Bool): Abort.Reason[UnboundVar] = if (b) Abort.UnboundVar("x") else Abort.UnboundVar("y")"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Value.06") {
    // The payload of a case is an expression like any other, with its effect.
    val input =
      """
        |def name(): String \ Log = { Log.log("name"); "x" }
        |
        |def f(): Abort.Reason[UnboundVar] \ Log = Abort.UnboundVar(name())
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Value.Sad.04") {
    // The two branches have the values of two cases, and neither is widened to the union.
    val input = """def f(b: Bool): Abort.Reason[DivByZero + UnboundVar] = if (b) Abort.DivByZero else Abort.UnboundVar("x")"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Value.Sad.05") {
    val input = """def f(): Abort.Reason[UnboundVar] = Abort.UnboundVar(42)"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Value.Sad.06") {
    // The value of one family is not the value of another.
    val input = """def f(c: Alarm.Condition[Stall]): Unit \ Abort[DivByZero] = Abort.abort(c)"""
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Value.Sad.07") {
    // Only a handler inspects an effect value: there is no match on it.
    val input =
      """
        |def f(r: Abort.Reason[DivByZero]): Int32 = match r {
        |    case Abort.DivByZero => 1
        |}
      """.stripMargin
    expectError[ResolutionError.UndefinedTag](checkWithPrelude(input))
  }

  /////////////////////////////////////////////////////////////////////////////
  // Handling, continued                                                     //
  /////////////////////////////////////////////////////////////////////////////

  test("Intercept.Unused.01") {
    // A handler of a family that the body does not have changes nothing.
    val input = """def f(): Int32 \ {} = intercept 1 with Abort { case _ => 2 }"""
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Unused.02") {
    val input =
      """
        |def f(g: Unit -> a \ Alarm[j]): Opt[a] \ Alarm[j] =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Clause.01") {
    // A clause binds the caught value, the payload and the resumption together.
    val input =
      """
        |def temp(_: Float64): Unit \ Log = Log.log("temp")
        |
        |def f(g: Unit -> a \ Alarm[i]): a \ Alarm[i] + Log =
        |    intercept g() with Alarm {
        |        case c @ OverTemp(t), k => { temp(t); Alarm.alarm(c); k() }
        |    }
      """.stripMargin
    val result = checkWithPrelude(input)
    assertResult(List("Condition[i & OverTemp]"))(caughtTypes(result, "f"))
  }

  test("Intercept.Clause.02") {
    // The effect of a clause is an effect of the handler.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] + Log =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => { Log.log("div"); Opt.Non }
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Clause.03") {
    // A clause may raise a case of another family.
    val input =
      """
        |def f(g: Unit -> Unit \ Abort[i]): Unit \ Abort[i - DivByZero] + Alarm[Fire] =
        |    intercept g() with Abort {
        |        case DivByZero => Alarm.alarm(Alarm.Fire)
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Clause.04") {
    // A resumption runs under the handler: resuming twice has the effect of the handler, once.
    val input =
      """
        |def f(g: Unit -> Unit \ Alarm[i]): Unit \ Alarm[i - Stall] =
        |    intercept g() with Alarm {
        |        case Stall, k => { k(); k() }
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Clause.05") {
    // A wildcard clause may resume.
    val input =
      """
        |def f(g: Unit -> a \ Alarm[i]): a \ {} =
        |    intercept g() with Alarm {
        |        case _, k => k()
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Clause.06") {
    // A case with two payloads.
    val input =
      """
        |eff Bounds[i] {
        |    closed enum Violation[i] {
        |        case OutOfRange(Int32, Int32)
        |        case Negative
        |    }
        |    def violate(v: Violation[i]): Void
        |}
        |
        |def pair(_: Int32, _: Int32): Unit = ()
        |
        |def f(g: Unit -> Unit \ Bounds[i]): Unit \ Bounds[i - OutOfRange] =
        |    intercept g() with Bounds {
        |        case OutOfRange(lo, hi) => pair(lo, hi)
        |    }
        |
        |def h(): Unit \ Bounds[OutOfRange] = Bounds.violate(Bounds.OutOfRange(1, 2))
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Plain.01") {
    // A handler of an ordinary effect and a handler of a family, around one computation.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i] + Log): Opt[a] \ Abort[i - DivByZero] =
        |    run {
        |        intercept Opt.Som(g()) with Abort {
        |            case DivByZero => Opt.Non
        |        }
        |    } with handler Log {
        |        def log(_, k) = k()
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Plain.02") {
    // The other way around.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i] + Log): Opt[a] \ Abort[i - DivByZero] =
        |    intercept {
        |        run Opt.Som(g()) with handler Log {
        |            def log(_, k) = k()
        |        }
        |    } with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Local.01") {
    // A handler inside a lambda.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Unit -> Opt[a] \ Abort[i - DivByZero] =
        |    () -> intercept Opt.Som(g()) with Abort {
        |        case DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Intercept.Sad.11") {
    // Every clause has the type of the body.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => 1
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.12") {
    // A clause for a case of another family.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i] =
        |    intercept Opt.Som(g()) with Abort {
        |        case Stall => Opt.Non
        |    }
      """.stripMargin
    expectError[ResolutionError.UndefinedTag](checkWithPrelude(input))
  }

  test("Intercept.Sad.13") {
    // The effect of a clause cannot be left out.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
        |    intercept Opt.Som(g()) with Abort {
        |        case DivByZero => { Log.log("div"); Opt.Non }
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.14") {
    // A caught value of one clause is not a value of the case of another clause.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
        |    intercept Opt.Som(g()) with Abort {
        |        case r @ DivByZero => { onlyVar(r); Opt.Non }
        |    }
      """.stripMargin
    expectError[TypeError](checkWithPrelude(input))
  }

  test("Intercept.Sad.15") {
    // Not an effect.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i] =
        |    intercept Opt.Som(g()) with Missing {
        |        case _ => Opt.Non
        |    }
      """.stripMargin
    expectError[ResolutionError](checkWithPrelude(input))
  }

  test("Intercept.Sad.16") {
    // A binder that is not used.
    val input =
      """
        |def f(g: Unit -> a \ Abort[i]): Opt[a] \ Abort[i - DivByZero] =
        |    intercept Opt.Som(g()) with Abort {
        |        case r @ DivByZero => Opt.Non
        |    }
      """.stripMargin
    expectError[RedundancyError.UnusedVarSym](checkWithPrelude(input))
  }

  // ---------------------------------------------------------------------------------------------
  // The operation of a family: exactly one, with one parameter of the value type.
  // ---------------------------------------------------------------------------------------------

  test("Operation.01") {
    // The operation may return a value.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |    def ask(q: Query[i]): Int32
        |}
      """.stripMargin
    expectSuccess(checkWithPrelude(input))
  }

  test("Operation.Sad.01") {
    // A family without an operation.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |}
      """.stripMargin
    expectError[KindError.IllegalEffectFamilyOperation](checkWithPrelude(input))
  }

  test("Operation.Sad.02") {
    // A family with two operations.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |    def ask(q: Query[i]): Int32
        |    def tell(q: Query[i]): Unit
        |}
      """.stripMargin
    expectError[KindError.IllegalEffectFamilyOperation](checkWithPrelude(input))
  }

  test("Operation.Sad.03") {
    // An operation without a parameter.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |    def ask(): Int32
        |}
      """.stripMargin
    expectError[KindError.IllegalEffectFamilyOperation](checkWithPrelude(input))
  }

  test("Operation.Sad.04") {
    // An operation with a second parameter.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |    def ask(q: Query[i], default: Int32): Int32
        |}
      """.stripMargin
    expectError[KindError.IllegalEffectFamilyOperation](checkWithPrelude(input))
  }

  test("Operation.Sad.05") {
    // An operation that does not take a value of the family.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |    def ask(q: String): Int32
        |}
      """.stripMargin
    expectError[KindError.IllegalEffectFamilyOperation](checkWithPrelude(input))
  }

  test("Operation.Sad.06") {
    // An operation that takes a value at a fixed index, not at the index of the family.
    val input =
      """
        |eff Ask[i] {
        |    closed enum Query[i] { case Name  case Age }
        |    def ask(q: Query[Name]): Int32
        |}
      """.stripMargin
    expectError[KindError.IllegalEffectFamilyOperation](checkWithPrelude(input))
  }

}
