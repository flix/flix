/*
 * Copyright 2022 Matthew Lutze
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.language.ast.Symbol
import ca.uwaterloo.flix.language.errors.EntryPointError
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

class TestEntryPoints extends AnyFunSuite with TestUtils {

  test("Test.IllegalEntryPointArg.Main.01") {
    val input =
      """
        |def main(_blah: Array[String, _]): Unit \ IO = checked_ecast(())
        |pub eff IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointArg.Main.02") {
    val input =
      """
        |def main(_blah: Array[a, Global]): Unit \ IO = checked_ecast(())
        |pub eff IO
        |pub type alias Global = IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointArg.Main.03") {
    val input =
      """
        |trait C[a]
        |
        |def main(_blah: Array[a, Global]): Unit \ IO with C[a] = checked_ecast(())
        |pub eff IO
        |pub type alias Global = IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointArg.Main.04") {
    val input =
      """
        |def main(_arg1: Array[String, _], _arg2: Array[String, _]): Unit = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointArgs.Main.05") {
    val input =
      """
        |def main(arg1: String, arg2: String): Unit = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointArgs.Other.01") {
    val input =
      """
        |def f(x: Bool): Unit = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix.copy(entryPoint = Some(Symbol.mkDefnSym("f"))))
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointArgs.Test.01") {
    val input =
      """
        |@Test
        |def f(x: Int32): Int32 = x
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointArgs.Test.02") {
    val input =
      """
        |@Test
        |def g(x: Int32, _y: Int32, _a: Float64): Int32 = x
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointArgs.Test.03") {
    val input =
      """
        |@Test
        |def f(_x: Int32, _y: Int32, a: Float64): Float64 = a
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointArgs.Test.04") {
    val input =
      """
        |@Test
        |def f(_x: Int32, _y: Int32, _a: Float64): Float64 = 1.0f64
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointReturnType.Test.01") {
    val input =
      """
        |@Test
        |def testFoo(): Bool = true
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Test.02") {
    val input =
      """
        |@Test
        |def testBar(): Int32 = 42
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Test.03") {
    val input =
      """
        |@Test
        |def testBaz(): String = "hello"
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointTypeVariables.Test.01") {
    val input =
      """
        |@Test
        |def testFoo[a](): Unit = ()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointTypeVariables.Test.02") {
    val input =
      """
        |trait C[a]
        |
        |@Test
        |def testFoo(x: a): Unit with C[a] = ()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointTypeVariables.Test.03") {
    val input =
      """
        |@Test
        |def testFoo[a, b](): Unit = ()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointEffect.Main.01") {
    val input =
      """
        |eff Exc {
        |    pub def raise(): Unit
        |}
        |
        |def main(): Unit \ Exc = Exc.raise()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Main.02") {
    val input =
      """
        |eff Print {
        |    pub def print(): Unit
        |}
        |
        |eff Exc {
        |    pub def raise(): Unit
        |}
        |
        |def main(): Unit \ Print + Exc  =
        |    Print.print();
        |    Exc.raise()
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Main.03") {
    val input =
      """
        |eff Print {
        |    pub def print(): Unit
        |}
        |
        |def main(): Unit \ Print + IO  =
        |    Print.print();
        |    println("Hello, World!")
        |
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Main.04") {
    val input =
      """
        |eff Emit[t] {
        |    pub def emit(x: t): Unit
        |}
        |
        |def main(): Unit \ Emit[Int32] = Emit.emit(42)
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Test.01") {
    val input =
      """
        |eff E {
        |    pub def op(): Unit
        |}
        |
        |@Test
        |def testFoo(): Unit \ E = E.op()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Test.02") {
    val input =
      """
        |eff E {
        |    pub def op(): Unit
        |}
        |
        |eff F {
        |    pub def op(): Unit
        |}
        |
        |@Test
        |def testFoo(): Unit \ E + F = {
        |    E.op();
        |    F.op()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Test.03") {
    val input =
      """
        |eff E {
        |    pub def op(): Unit
        |}
        |
        |@Test
        |def testFoo(): Unit \ E + IO = {
        |    E.op();
        |    checked_ecast(())
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Test.04") {
    val input =
      """
        |eff Print {
        |    pub def println(): Unit
        |}
        |
        |@Test
        |def foo(): Unit \ Print = Print.println()
        |
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.IllegalEntryPointEffect.Unhandleable.01") {
    // A heap effect cannot be handled: the error says how to replace it by IO.
    val input =
      """
        |def main(): Unit \ Write[Global] = Ref.put(1, Ref.fresh(Static, 0))
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
    val unhandleable = result._2.collect { case e: EntryPointError.IllegalEntryPointEffect => e.unhandleable }
    assert(unhandleable == List(true))
  }

  test("Test.IllegalEntryPointEffect.Unhandleable.02") {
    val input =
      """
        |@Test
        |def foo(): Unit \ { Read[Global], Write[Global] } = {
        |    let r = Ref.fresh(Static, 0);
        |    Ref.put(Ref.get(r) + 1, r)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
    val unhandleable = result._2.collect { case e: EntryPointError.IllegalEntryPointEffect => e.unhandleable }
    assert(unhandleable == List(true))
  }

  test("Test.IllegalEntryPointEffect.Unhandleable.03") {
    // An effect without a default handler and a heap effect are fixed in different ways: there is an error for each.
    val input =
      """
        |eff Exc {
        |    pub def raise(): Unit
        |}
        |
        |def main(): Unit \ { Exc, Write[Global] } = {
        |    Exc.raise();
        |    Ref.put(1, Ref.fresh(Static, 0))
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
    val unhandleable = result._2.collect { case e: EntryPointError.IllegalEntryPointEffect => e.unhandleable }
    assert(unhandleable.sorted == List(false, true))
  }

  test("Test.IllegalEntryPointReturnType.Main.01") {
    val input =
      """
        |def main(): a \ IO = checked_ecast(???)
        |pub eff IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointTypeVariables](result)
  }

  test("Test.IllegalEntryPointReturnType.Main.02") {
    val input =
      """
        |enum E
        |def main(): E = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Main.03") {
    // A non-Unit return type is rejected even when it has a ToString instance.
    val input =
      """
        |def main(): Int64 \ IO = checked_ecast(42i64)
        |pub eff IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Main.04") {
    val input =
      """
        |def main(): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Other.01") {
    val input =
      """
        |enum E
        |def f(): E = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix.copy(entryPoint = Some(Symbol.mkDefnSym("f"))))
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Other.02") {
    // A non-Unit return type with a ToString instance is rejected for an explicit entry point too.
    val input =
      """
        |def f(): Int64 \ IO = checked_ecast(42i64)
        |pub eff IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix.copy(entryPoint = Some(Symbol.mkDefnSym("f"))))
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalSignature.Main.01") {
    val input =
      """
        |enum E
        |eff Exc {
        |    pub def raise(): Unit
        |}
        |def main(a: Int32): E \ Exc = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
    expectError[EntryPointError.IllegalEntryPointEffect](result)
  }

  test("Test.MainEntryPointNotFound.01") {
    val input =
      """
        |def notF(): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix.copy(entryPoint = Some(Symbol.mkDefnSym("f"))))
    expectError[EntryPointError.EntryPointNotFound](result, allowUnknown = true)
  }

  test("Test.MainEntryPointNotFound.02") {
    val input =
      """
        |def main(): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix.copy(entryPoint = Some(Symbol.mkDefnSym("f"))))
    expectError[EntryPointError.EntryPointNotFound](result, allowUnknown = true)
  }

  test("Test.ValidEntryPoint.Main.01") {
    val input =
      """
        |def main(): Unit = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.Main.02") {
    val input =
      """
        |def main(): Unit \ IO = checked_ecast(())
        |pub eff IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.Main.03") {
    val input =
      """
        |def main(): Unit \ NonDet = checked_ecast(())
        |pub eff NonDet
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.Main.04") {
    val input =
      """
        |def main(): Unit \ {NonDet, IO} = checked_ecast(())
        |pub eff IO
        |pub eff NonDet
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.Other.01") {
    val input =
      """
        |def f(): Unit = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix.copy(entryPoint = Some(Symbol.mkDefnSym("f"))))
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.LibNix.01") {
    val input =
      """
        |def main(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.01") {
    val input =
      """
        |pub eff E {
        |   def op(): Unit
        |}
        |
        |mod E {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E) + IO =
        |            run {
        |                f()
        |            } with handler E {
        |                def op(k) = {
        |                    println("Default behaviour");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit = ()
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.02") {
    val input =
      """
        |pub eff E {
        |   def op(): Unit
        |}
        |
        |mod E {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E) + IO =
        |            run {
        |                f()
        |            } with handler E {
        |                def op(k) = {
        |                    println("Default behaviour");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit \ E = E.op()
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.03") {
    val input =
      """
        |pub eff E1 {
        |   def op(): Unit
        |}
        |
        |pub eff E2 {
        |   def op(): Unit
        |}
        |
        |mod E1 {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E1) + IO =
        |            run {
        |                f()
        |            } with handler E1 {
        |                def op(k) = {
        |                    println("Default behaviour 1");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E2 {
        |    @DefaultHandler
        |    pub def runWithIO(g: Unit -> b \ ef): b \ (ef - E2) + IO =
        |            run {
        |                g()
        |            } with handler E2 {
        |                def op(k) = {
        |                    println("Default behaviour 2");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit \ E1 + E2 = E1.op();E2.op()
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.04") {
    val input =
      """
        |pub eff E1 {
        |   def op(): Unit
        |}
        |
        |pub eff E2 {
        |   def op(): Unit
        |}
        |
        |mod E1 {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E1) + IO =
        |            run {
        |                f()
        |            } with handler E1 {
        |                def op(k) = {
        |                    println("Default behaviour 1");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E2 {
        |    @DefaultHandler
        |    pub def runWithIO(g: Unit -> b \ ef): b \ (ef - E2) + IO =
        |            run {
        |                g()
        |            } with handler E2 {
        |                def op(k) = {
        |                    println("Default behaviour 2");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit \ E2 + E1 = E2.op();E1.op()
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.05") {
    val input =
      """
        |pub eff E1 {
        |   def op1(): Unit
        |}
        |
        |pub eff E2 {
        |   def op2(): Unit
        |}
        |
        |pub eff E3 {
        |   def op3(): Unit
        |}
        |
        |mod E1 {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E1) + IO =
        |            run {
        |                f()
        |            } with handler E1 {
        |                def op1(k) = {
        |                    println("Default behaviour 1");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E2 {
        |    @DefaultHandler
        |    pub def runWithIO(g: Unit -> b \ ef): b \ (ef - E2) + IO =
        |            run {
        |                g()
        |            } with handler E2 {
        |                def op2(k) = {
        |                    println("Default behaviour 2");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E3 {
        |    @DefaultHandler
        |    pub def runWithIO(h: Unit -> c \ ef): c \ (ef - E3) + IO =
        |            run {
        |                h()
        |            } with handler E3 {
        |                def op3(k) = {
        |                    println("Default behaviour 3");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit \ E1 + E2 + E3 = E1.op1();E2.op2();E3.op3()
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.06") {
    val input =
      """
        |pub eff E1 {
        |   def op1(): Unit
        |}
        |
        |pub eff E2 {
        |   def op2(): Unit
        |}
        |
        |pub eff E3 {
        |   def op3(): Unit
        |}
        |
        |mod E1 {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E1) + IO =
        |            run {
        |                f()
        |            } with handler E1 {
        |                def op1(k) = {
        |                    println("Default behaviour 1");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E2 {
        |    @DefaultHandler
        |    pub def runWithIO(g: Unit -> b \ ef): b \ (ef - E2) + IO =
        |            run {
        |                g()
        |            } with handler E2 {
        |                def op2(k) = {
        |                    println("Default behaviour 2");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E3 {
        |    @DefaultHandler
        |    pub def runWithIO(h: Unit -> c \ ef): c \ (ef - E3) + IO =
        |            run {
        |                h()
        |            } with handler E3 {
        |                def op3(k) = {
        |                    println("Default behaviour 3");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit \ E1 + E3 = E1.op1();E3.op3()
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.ValidEntryPoint.DefaultHandler.07") {
    val input =
      """
        |pub eff E1 {
        |   def op1(): Unit
        |}
        |
        |pub eff E2 {
        |   def op2(): Unit
        |}
        |
        |pub eff E3 {
        |   def op3(): Unit
        |}
        |
        |mod E1 {
        |    @DefaultHandler
        |    pub def runWithIO(f: Unit -> a \ ef): a \ (ef - E1) + IO =
        |            run {
        |                f()
        |            } with handler E1 {
        |                def op1(k) = {
        |                    println("Default behaviour 1");
        |                    k()
        |                }
        |            }
        |}
        |
        |mod E2 {
        |    @DefaultHandler
        |    pub def runWithIO(g: Unit -> b \ ef): b \ (ef - E2) + IO =
        |            run {
        |                g()
        |            } with handler E2 {
        |                def op2(k) = {
        |                    println("Default behaviour 2");
        |                    k()
        |                }
        |            }
        |}
        |mod E3 {
        |    @DefaultHandler
        |    pub def runWithIO(h: Unit -> c \ ef): c \ (ef - E3) + IO =
        |            run {
        |                h()
        |            } with handler E3 {
        |                def op3(k) = {
        |                    println("Default behaviour 3");
        |                    k()
        |                }
        |            }
        |}
        |
        |def main(): Unit \ E1 + E2 + E3 + IO = E1.op1();E2.op2();E3.op3();println("Hello World")
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("Test.IllegalEntryPointReturnType.Alias.01") {
    val input =
      """
        |type alias U = Unit
        |
        |@Test
        |def testFoo(): U = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointReturnType.Alias.02") {
    val input =
      """
        |type alias U = Unit
        |
        |def main(): U = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointReturnType](result)
  }

  test("Test.IllegalEntryPointArgs.Alias.01") {
    val input =
      """
        |type alias U = Unit
        |
        |@Test
        |def testFoo(_u: U): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }

  test("Test.IllegalEntryPointArgs.Alias.02") {
    val input =
      """
        |type alias U = Unit
        |
        |def main(_u: U): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[EntryPointError.IllegalEntryPointArgs](result)
  }
}
