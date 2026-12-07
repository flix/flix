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
import ca.uwaterloo.flix.language.errors.{ResolutionError, TypeError}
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

}
