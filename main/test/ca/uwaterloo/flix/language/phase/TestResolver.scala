/*
 *  Copyright 2017 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.language.errors.{NameError, ResolutionError, TypeError}
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

class TestResolver extends AnyFunSuite with TestUtils {

  test("InaccessibleDef.01") {
    val input =
      s"""
         |mod A {
         |  def f(): Int32 = 42
         |}
         |
         |mod B {
         |  def g(): Int32 = A.f()
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleDef](result)
  }

  test("InaccessibleDef.02") {
    val input =
      s"""
         |mod A {
         |  def f(): Int32 = A.B.C.g()
         |
         |  mod B.C {
         |    def g(): Int32 = A.f()
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleDef](result)
  }

  test("InaccessibleEffect.01") {
    val input =
      """
        |mod A {
        |    eff Priv {
        |        def op(x: Int32): Int32
        |    }
        |}
        |
        |mod B {
        |    def f(): Int32 \ A.Priv = ??? // Not allowed: `A.Priv` is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEffect](result)
  }

  test("InaccessibleEffect.02") {
    val input =
      """
        |mod A {
        |    eff Priv {
        |        def op(x: Int32): Int32
        |    }
        |}
        |
        |mod B {
        |    def f(): Int32 =
        |        run ??? with handler A.Priv { // Not allowed: `A.Priv` is private to `A`.
        |            def op(x, k) = k(x)
        |        }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEffect](result)
  }

  test("InaccessibleEffect.03") {
    val input =
      """
        |mod A {
        |    eff Priv {
        |        def op(x: Int32): Int32
        |    }
        |
        |    pub def handle(f: Unit -> Int32 \ Priv): Int32 =
        |        run f() with handler Priv {
        |            def op(x, k) = k(x)
        |        }
        |}
        |
        |def f(): Int32 = A.handle(() -> A.Priv.op(42)) // Not allowed: `A.Priv` is private to `A`.
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEffect](result)
  }

  test("InaccessibleEffect.04") {
    val input =
      """
        |mod A {
        |    eff Priv {
        |        def op(x: Int32): Int32
        |    }
        |
        |    pub def handle(f: Unit -> Int32 \ Priv): Int32 =
        |        run f() with handler Priv {
        |            def op(x, k) = k(x)
        |        }
        |}
        |
        |mod B {
        |    def g(): Int32 = A.handle(() -> A.Priv.op(42)) // Not allowed: `A.Priv` is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEffect](result)
  }

  test("InaccessibleEffect.05") {
    val input =
      """
        |mod A {
        |    eff Priv {
        |        def op(x: Int32): Int32
        |    }
        |
        |    pub def handle(f: Unit -> Int32 \ Priv): Int32 =
        |        run f() with handler Priv {
        |            def op(x, k) = k(x)
        |        }
        |}
        |
        |mod B {
        |    use A.Priv.op
        |    def g(): Int32 = A.handle(() -> op(42)) // Not allowed: `op` belongs to `A.Priv`, which is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEffect](result)
  }

  test("InaccessibleEnum.01") {
    val input =
      s"""
         |mod A {
         |  enum Color {
         |    case Blu,
         |    case Red
         |  }
         |}
         |
         |mod B {
         |  def g(): A.Color = A.Color.Red
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleEnum.02") {
    val input =
      s"""
         |mod A {
         |  def f(): A.B.C.Color = A.B.C.Color.Blu
         |
         |  mod B.C {
         |    enum Color {
         |      case Blu,
         |      case Red
         |    }
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleEnum.03") {
    val input =
      """
        |mod A {
        |    enum Color {
        |        case Red,
        |        case Blue
        |    }
        |
        |    pub def isRed(c: Color): Bool = match c {
        |        case Color.Red => true
        |        case Color.Blue => false
        |    }
        |}
        |
        |def f(): Bool = A.isRed(A.Color.Red) // Not allowed: `A.Color` is private to `A`.
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleEnum.04") {
    val input =
      """
        |mod A {
        |    enum Color {
        |        case Red,
        |        case Blue
        |    }
        |
        |    pub def isRed(c: Color): Bool = match c {
        |        case Color.Red => true
        |        case Color.Blue => false
        |    }
        |}
        |
        |mod B {
        |    def g(): Bool = A.isRed(A.Color.Red) // Not allowed: `A.Color` is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleEnum.05") {
    val input =
      """
        |mod A {
        |    enum Color {
        |        case Red,
        |        case Blue
        |    }
        |
        |    pub def isRed(c: Color): Bool = match c {
        |        case Color.Red => true
        |        case Color.Blue => false
        |    }
        |}
        |
        |mod B {
        |    use A.Color.Red
        |    def g(): Bool = A.isRed(Red) // Not allowed: `Red` belongs to `A.Color`, which is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleEnum.06") {
    val input =
      """
        |mod A {
        |    enum Color {
        |        case Red,
        |        case Blue
        |    }
        |
        |    pub def red(): Color = Color.Red
        |}
        |
        |mod B {
        |    def g(): Bool = match A.red() {
        |        case A.Color.Red => true // Not allowed: `A.Color` is private to `A`.
        |        case _ => false
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleRestrictableEnum.01") {
    val input =
      s"""
         |mod A {
         |  restrictable enum Color[a] {
         |    case Blu
         |    case Red
         |  }
         |}
         |
         |mod B {
         |  def g(): A.Color[a] = A.Color[a].Red
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleRestrictableEnum](result)
  }

  test("InaccessibleRestrictableEnum.02") {
    val input =
      s"""
         |mod A {
         |  def f(): A.B.C.Color[a] = A.B.C.Color[a].Blu
         |
         |  mod B.C {
         |    restrictable enum Color[a] {
         |      case Blu
         |      case Red
         |    }
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleRestrictableEnum](result)
  }

  test("InaccessibleRestrictableEnum.03") {
    val input =
      s"""
         |mod A {
         |  restrictable enum Color[a] {
         |    case Blu
         |    case Red
         |  }
         |}
         |
         |def g(): A.Color[a] = A.Color[a].Red
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleRestrictableEnum](result)
  }

  test("InaccessibleStruct.01") {
    val input =
      s"""
         |mod A{
         |    struct S[r] {
         |        a: Int32
         |    }
         |}
         |
         |mod B {
         |    def g(): A.S = ???
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleStruct](result)
  }

  test("InaccessibleStruct.02") {
    val input =
      s"""
         |mod A {
         |    def f(): A.B.C.Color = ???
         |
         |    mod B.C {
         |        struct Color[r] { }
         |    }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleStruct](result)
  }

  test("InaccessibleStruct.03") {
    val input =
      s"""
         |mod A{
         |    struct S[r] {
         |        a: Int32
         |    }
         |}
         |
         |mod B {
         |    def g(): Unit = {
         |        region rc {
         |            new A.S @ rc { a = 3 };
         |            ()
         |        }
         |    }
         |}
         """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleStruct](result)
  }

  test("InaccessibleType.01") {
    val input =
      s"""
         |mod A {
         |    enum Color {
         |        case Blu,
         |        case Red
         |    }
         |}
         |
         |mod B {
         |    def g(): A.Color = ???
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleType.02") {
    val input =
      s"""
         |mod A {
         |  def f(): A.B.C.Color = ???
         |
         |  mod B.C {
         |    enum Color {
         |      case Blu,
         |      case Red
         |    }
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleEnum](result)
  }

  test("InaccessibleType.03") {
    val input =
      s"""
         |mod A {
         |  def f(): A.B.C.Color = ???
         |
         |  mod B.C {
         |    struct Color[r] {
         |    }
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleStruct](result)
  }

  test("InaccessibleTypeAlias.01") {
    val input =
      s"""
         |mod A {
         |  type alias Color = Int32
         |}
         |
         |mod B {
         |  def g(): A.Color = 123
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTypeAlias](result)
  }

  test("InaccessibleTypeAlias.02") {
    val input =
      s"""
         |mod A {
         |  def f(): A.B.C.Color = 123
         |
         |  mod B.C {
         |    type alias Color = Int32
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTypeAlias](result)
  }

  test("InaccessibleTrait.01") {
    val input =
      s"""
         |mod A {
         |  trait Show[a] {
         |    pub def show(x: a): String
         |  }
         |}
         |
         |mod B {
         |  def g(x: a): Int32 with A.Show[a] = ???
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.02") {
    val input =
      s"""
         |mod A {
         |  def f(x: a): Int32 with A.B.C.Show[a] = ???
         |
         |  mod B.C {
         |    trait Show[a] {
         |      pub def show(x: a): String
         |    }
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.03") {
    val input =
      """
        |mod N {
        |    trait C[a]
        |}
        |
        |mod O {
        |    instance N.C[Int32]
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.04") {
    val input =
      """
        |mod N {
        |    trait C[a]
        |}
        |
        |mod O {
        |    trait D[a] with N.C[a]
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.05") {
    val input =
      """
        |mod A {
        |    trait Show[a] {
        |        pub def show(x: a): String
        |    }
        |
        |    instance Show[Int32] {
        |        pub def show(x: Int32): String = "Int32"
        |    }
        |}
        |
        |def f(): String = A.Show.show(42) // Not allowed: `show` is public, but `A.Show` is private to `A`.
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.06") {
    val input =
      """
        |mod A {
        |    trait Show[a] {
        |        pub def show(x: a): String
        |    }
        |
        |    instance Show[Int32] {
        |        pub def show(x: Int32): String = "Int32"
        |    }
        |}
        |
        |mod B {
        |    def g(): String = A.Show.show(42) // Not allowed: `A.Show` is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.07") {
    val input =
      """
        |mod A {
        |    trait Show[a] {
        |        pub def show(x: a): String
        |    }
        |
        |    instance Show[Int32] {
        |        pub def show(x: Int32): String = "Int32"
        |    }
        |}
        |
        |mod B {
        |    use A.Show.show
        |    def g(): String = show(42) // Not allowed: `show` belongs to `A.Show`, which is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleTrait.08") {
    val input =
      """
        |mod A {
        |    sealed trait Show[a] {
        |        pub def show(x: a): String
        |    }
        |
        |    instance Show[Int32] {
        |        pub def show(x: Int32): String = "Int32"
        |    }
        |}
        |
        |mod B {
        |    def g(): String = A.Show.show(42) // Not allowed: `A.Show` is sealed but not `pub`, so it is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleTrait](result)
  }

  test("InaccessibleModule.01") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub def foo(): Int32 = 123
         |    }
         |}
         |
         |mod D {
         |    def g(): Int32 = A.B.foo()
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.02") {
    // `B` is accessible from its sibling `D`, but `C` is private to `A.B`.
    val input =
      s"""
         |mod A {
         |    mod B {
         |        mod C {
         |            pub def foo(): Int32 = 123
         |        }
         |    }
         |    mod D {
         |        def g(): Int32 = A.B.C.foo()
         |    }
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.03") {
    // `B` is private to `A`, so the path is blocked at `B`.
    val input =
      s"""
         |mod A {
         |    mod B {
         |        mod C {
         |            pub def foo(): Int32 = 123
         |        }
         |    }
         |}
         |
         |mod D {
         |    def g(): Int32 = A.B.C.foo()
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.04") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub enum Color {
         |            case Red,
         |            case Blue
         |        }
         |    }
         |}
         |
         |mod C {
         |    def f(): A.B.Color = A.B.Color.Red
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.05") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        mod C {
         |            pub enum Color {
         |                case Red,
         |                case Blue
         |            }
         |        }
         |    }
         |    mod D {
         |        def f(): A.B.C.Color = A.B.C.Color.Red
         |    }
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.06") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub struct S[r] {
         |            x: Int32
         |        }
         |    }
         |}
         |
         |mod C {
         |    def f(): A.B.S = ???
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.07") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        mod C {
         |            pub struct S[r] {
         |                x: Int32
         |            }
         |        }
         |    }
         |}
         |
         |mod D {
         |    def f(): A.B.C.S = ???
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.08") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub eff Print {
         |            def print(s: String): Unit
         |        }
         |    }
         |}
         |
         |mod C {
         |    def f(): Unit \\ A.B.Print = A.B.Print.print("hi")
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.09") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub trait Show[a] {
         |            pub def show(x: a): String
         |        }
         |    }
         |}
         |
         |mod C {
         |    def f(x: a): String with A.B.Show[a] = ???
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.10") {
    val input =
      s"""
         |mod A {
         |    mod B {
         |        mod C {
         |            pub trait Show[a] {
         |                pub def show(x: a): String
         |            }
         |        }
         |    }
         |    mod D {
         |        def f(x: a): String with A.B.C.Show[a] = ???
         |    }
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.11") {
    // A private module is not accessible from the root namespace.
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub def foo(): Int32 = 123
         |    }
         |}
         |
         |def g(): Int32 = A.B.foo()
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.12") {
    // A `use` does not bypass the check: the error is reported where the name is referenced.
    val input =
      s"""
         |mod A {
         |    mod B {
         |        pub def foo(): Int32 = 123
         |    }
         |}
         |
         |mod D {
         |    use A.B.foo
         |    def g(): Int32 = foo()
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.13") {
    val input =
      """
        |mod A {
        |    mod B {
        |        pub eff Pub {
        |            def op(x: Int32): Int32
        |        }
        |    }
        |
        |    pub def handle(f: Unit -> Int32 \ B.Pub): Int32 =
        |        run f() with handler B.Pub {
        |            def op(x, k) = k(x)
        |        }
        |}
        |
        |mod C {
        |    def f(): Int32 = A.handle(() -> A.B.Pub.op(42)) // Not allowed: `A.B` is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("InaccessibleModule.14") {
    val input =
      """
        |mod A {
        |    mod B {
        |        pub enum Color {
        |            case Red,
        |            case Blue
        |        }
        |    }
        |
        |    pub def isRed(c: B.Color): Bool = match c {
        |        case B.Color.Red => true
        |        case B.Color.Blue => false
        |    }
        |}
        |
        |mod C {
        |    def f(): Bool = A.isRed(A.B.Color.Red) // Not allowed: `A.B` is private to `A`.
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.InaccessibleModule](result)
  }

  test("SealedTrait.01") {
    val input =
      """
        |mod N {
        |    pub sealed trait C[a]
        |}
        |
        |mod O {
        |    instance N.C[Int32]
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.SealedTrait](result)
  }

  test("SealedTrait.02") {
    val input =
      """
        |mod N {
        |    sealed trait C[a]
        |
        |    mod O {
        |        instance N.C[Int32]
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.SealedTrait](result)
  }

  test("SealedTrait.03") {
    val input =
      """
        |mod N {
        |    sealed trait C[a]
        |
        |    mod O {
        |        trait D[a] with N.C[a]
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.SealedTrait](result)
  }

  test("CyclicTypeAliases.01") {
    val input =
      s"""
         |type alias Foo = Foo
         |
         |def f(): Foo = 123
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.02") {
    val input =
      s"""
         |type alias Foo = Bar
         |type alias Bar = Foo
         |
         |def f(): Foo = 123
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.03") {
    val input =
      s"""
         |type alias Foo = Bar
         |type alias Bar = Baz
         |type alias Baz = Foo
         |
         |def f(): Foo = 123
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.04") {
    val input =
      s"""
         |enum Option[t] {
         |    case None,
         |    case Some(t)
         |}
         |
         |type alias Foo = Option[Foo]
         |
         |def f(): Foo = 123
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.05") {
    val input =
      s"""
         |enum Option[t] {
         |    case None,
         |    case Some(t)
         |}
         |
         |type alias Foo = Option[Bar]
         |type alias Bar = Option[Foo]
         |
         |def f(): Foo = 123
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.06") {
    val input =
      s"""
         |struct S[t, r] {
         |    field: t
         |}
         |
         |type alias Foo = S[Bar]
         |type alias Bar = S[Foo]
         |
         |def f(): Foo = 123
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.07") {
    val input =
      s"""
         |type alias Foo = Int32 -> Int32 \\ Foo
         |
         |def f(): Foo = x -> x
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.08") {
    val input =
      s"""
         |type alias Foo = Int32 -> Int32 \\ Bar
         |type alias Bar = Int32 -> Int32 \\ Foo
         |
         |def f(): Foo = x -> x
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
  }

  test("CyclicTypeAliases.09") {
    // One error is reported per alias in the cycle. `Baz` is not in the cycle and must not be reported.
    val input =
      s"""
         |type alias Foo = Bar
         |type alias Bar = Foo
         |type alias Baz = Foo
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.CyclicTypeAliases]) == 2)
  }

  test("CyclicTypeAliases.10") {
    // Two independent cycles are both reported (three errors: two for Foo/Bar and one for the self loop of Baz).
    val input =
      s"""
         |type alias Foo = Bar
         |type alias Bar = Foo
         |type alias Baz = Baz
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.CyclicTypeAliases]) == 3)
  }

  test("CyclicTypeAliases.11") {
    // The cycle is broken and resolution continues, so the unrelated error in `f` is also reported.
    val input =
      s"""
         |type alias Foo = Bar
         |type alias Bar = Foo
         |
         |def f(): Int32 = undefinedName()
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTypeAliases](result)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedName.01") {
    val input = "def f(): Int32 = x"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedName.02") {
    val input =
      s"""
         |mod A {
         |  def f(x: Int32, y: Int32): Int32 = x + y + z
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedName.03") {
    val input =
      """
        |import java.util.Objects
        |import java.lang.Object
        |
        |pub def check(): Bool \ IO = Objects.isNull((x: Object))
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedName.04") {
    val input = "def f(): #{ A[Int32] } = ???"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedNameUnrecoverable](result)
  }

  test("UndefinedPackage.01") {
    val input =
      """
        |use flixball::Board
        |
        |def f(): Int32 = 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedPackage](result)
  }

  test("UndefinedPackage.02") {
    val input =
      """
        |use ticTacToe::Game.Board.{empty, size => boardSize}
        |
        |def f(): Int32 = 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedPackage](result)
  }

  test("UndefinedPackage.03") {
    // The uses of a use many share one package, which is reported once.
    val input =
      """
        |use flixball::{Game, Board}
        |
        |def f(): Int32 = 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedPackage](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.UndefinedPackage]) == 1)
  }

  test("UndefinedPackage.04") {
    val input =
      """
        |def f(): Int32 = {
        |    use flixball::Board.size;
        |    size()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedPackage](result)
  }

  test("UndefinedPackage.Module.01") {
    // A module written with `::`.
    val input =
      """
        |use Game::Board
        |
        |mod Game {
        |    mod Board {
        |        pub def size(): Int32 = 3
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedPackage](result)
  }

  test("UndefinedPackage.Module.02") {
    val input =
      """
        |mod Game {
        |    pub def size(): Int32 = 3
        |}
        |
        |def f(): Int32 = {
        |    use Game::size;
        |    size()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedPackage](result)
  }

  test("UndefinedUse.01") {
    val input =
      s"""
         |mod A {
         |    trait C[a] {
         |        pub def f(x: a): a
         |    }
         |}
         |
         |mod B {
         |    use A.f
         |    def g(): Int32 = f(1)
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedUse](result)
  }

  test("UndefinedUse.02") {
    // The undefined use is dropped and resolution continues, so `f` is undefined at the call site.
    // The use is resolved by several passes but the error must only be reported once.
    val input =
      s"""
         |mod A {
         |    pub def g(): Int32 = 42
         |}
         |
         |mod B {
         |    use A.f
         |    def h(): Int32 = f()
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedUse](result)
    expectError[ResolutionError.UndefinedName](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.UndefinedUse]) == 1)
  }

  test("UndefinedUse.03") {
    // A top-level (compilation unit) undefined use.
    val input =
      s"""
         |use A.f
         |
         |mod A {
         |    pub def g(): Int32 = 42
         |}
         |
         |def h(): Int32 = f()
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedUse](result)
    expectError[ResolutionError.UndefinedName](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.UndefinedUse]) == 1)
  }

  test("UndefinedEffect.01") {
    val input =
      """
        |def f(): Unit = run () with handler E {
        |    def op() = ()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedEffect](result)
  }

 test("UndefinedEffect.02") {
   val input =
     """
       |def f(): Unit = run () with handler Ef
       |""".stripMargin
   val result = check(input, Options.TestWithLibNix)
   expectError[ResolutionError.UndefinedEffect](result)
 }

  test("UndefinedOp.01") {
    val input =
      """
        |eff E
        |
        |def f(): Unit = run () with handler E {
        |    def op() = ()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedOp](result)
  }

  test("UndefinedTrait.01") {
    val input =
      """
        |instance C[Int32]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
  }

  test("UndefinedTrait.02") {
    val input =
      """
        |def f(x: a): a with C[a] = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
  }

  test("UndefinedTrait.03") {
    val input =
      """
        |trait K[a]
        |
        |def f(x: a): a with K[a], U[a] = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
  }

  test("UndefinedTrait.04") {
    val input =
      """
        |trait K[a]
        |
        |instance K[a] with U[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
  }

  test("UndefinedTrait.05") {
    val input =
      """
        |trait K[a] with U[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
  }

  test("UndefinedTrait.06") {
    // The instance of the undefined trait `C` is dropped, but its type is still resolved: both errors are reported.
    val input =
      """
        |instance C[Nope]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("UndefinedJvmConstructor.01") {
    val input =
      """
           |import java.io.File
           |
           |def foo(): Unit =
           |    let _ = new File();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.ConstructorNotFound](result)
  }

  test("UndefinedJvmConstructor.02") {
    val input =
      raw"""
           |import java.io.File
           |
           |def foo(): Unit \ IO =
           |    let _ = new File(0);
           |    ()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.ConstructorNotFound](result)
  }

  test("UndefinedJvmConstructor.03") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit \ IO =
           |    let _ = new String(true);
           |    ()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.ConstructorNotFound](result)
  }

  test("UndefinedJvmConstructor.04") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit \ IO =
           |    let _ = new String(true, 'a', "test");
           |    ()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.ConstructorNotFound](result)
  }

  test("UndefinedJvmImport.01") {
    val input =
      raw"""
           |import foo.bar.Baz
           |def foo(): Unit =
           |    let _ = unsafe new Baz();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmImport](result)
  }

  test("UndefinedJvmImport.02") {
    val input =
      raw"""
           |import foo.bar.Baz
           |def foo(): Unit =
           |    let obj = unsafe new Baz();
           |    let _ = unsafe obj.f();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmImport](result)
  }

  test("UndefinedJvmImport.03") {
    val input =
      raw"""
           |import foo.bar.Baz
           |def foo(): Unit =
           |    let _ = unsafe Baz.f();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmImport](result)
  }

  test("UndefinedJvmImport.04") {
    // The undefined import is dropped and resolution continues, so `Baz` is an undefined type.
    // The import is resolved by several passes but the error must only be reported once.
    val input =
      raw"""
           |mod A {
           |    import foo.bar.Baz
           |    pub def foo(x: Baz): Baz = x
           |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmImport](result)
    expectError[ResolutionError.UndefinedType](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.UndefinedJvmImport]) == 1)
  }

  test("UndefinedNew.01") {
    val input =
      raw"""
           |def foo(): Unit =
           |    let _ = new NotImported();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedNew](result)
  }

  test("UndefinedNew.02") {
    val input =
      raw"""
           |import java.io.File
           |def foo(): Unit =
           |    let _ = new Filr("path");
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedNew](result)
  }

  test("UndefinedNew.03") {
    // Regression test. The receiver of `getFoo` is an error expression and the argument `x`
    // has the associated type `Container.Elm[Vec[String]]`. Reducing the method call must
    // terminate even though the method cannot be resolved.
    val input =
      raw"""
           |trait Container[t] {
           |    type Elm: Type
           |    pub def forEach(f: Container.Elm[t] -> Unit \ ef, t: t): Unit \ ef
           |}
           |
           |enum Vec[a](a)
           |
           |instance Container[Vec[a]] {
           |    type Elm = a
           |    pub def forEach(f: a -> Unit \ ef, v: Vec[a]): Unit \ ef =
           |        let Vec.Vec(x) = v;
           |        f(x)
           |}
           |
           |def foo(v: Vec[String]): Unit \ IO =
           |    let o = new NotImported();
           |    Container.forEach(x -> { let _ = o.getFoo(x); () }, v)
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedNew](result)
  }

  test("UndefinedJvmMethod.01") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ = o.getFoo();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.02") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ = o.charAt();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.03") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ = o.charAt(0, 1);
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.04") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ = o.isEmpty(true);
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.05") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let _ = String.isEmpty();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.StaticMethodNotFound](result)
  }

  test("UndefinedJvmMethod.06") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ = o.valueOf(false);
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.07") {
    val input =
      """
        |import java.util.Arrays
        |def foo(): String \ IO = {
        |    Arrays.deepToString(Array#{} @ Global)
        |}
        |pub eff IO
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError](result)
  }

  test("UndefinedJvmMethod.08") {
    // `null` is not assignable to a primitive parameter (`charAt(int)`),
    // so the method must not resolve.
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ = o.charAt(null);
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.09") {
    val input =
      raw"""
           |def foo(): String \ IO =
           |    (2).toString()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.10") {
    val input =
      raw"""
           |def foo(): Bool \ IO =
           |    true.equals(true)
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.11") {
    val input =
      raw"""
           |def foo(): Int32 \ IO =
           |    (2.0f64).hashCode()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.12") {
    val input =
      raw"""
           |def foo(): String \ IO =
           |    'a'.toString()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmMethod.13") {
    // Regression test. The argument `x` has the associated type `Container.Elm[Vec[String]]`,
    // which is reduced to `String` when the method call is reduced. The reduction must terminate
    // even though the method cannot be resolved.
    val input =
      raw"""
           |import java.lang.String
           |
           |trait Container[t] {
           |    type Elm: Type
           |    pub def forEach(f: Container.Elm[t] -> Unit \ ef, t: t): Unit \ ef
           |}
           |
           |enum Vec[a](a)
           |
           |instance Container[Vec[a]] {
           |    type Elm = a
           |    pub def forEach(f: a -> Unit \ ef, v: Vec[a]): Unit \ ef =
           |        let Vec.Vec(x) = v;
           |        f(x)
           |}
           |
           |def foo(v: Vec[String]): Unit \ IO =
           |    let o = new String();
           |    Container.forEach(x -> { let _ = o.getFoo(x); () }, v)
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MethodNotFound](result)
  }

  test("UndefinedJvmField.01") {
    val input =
      """
        |import java.lang.Object
        |def foo(obj: Object): String \ IO = {
        |    obj.stringField
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.FieldNotFound](result)
  }

  test("UndefinedJvmField.02") {
    val input =
      """
        |import java.lang.Object
        |def foo(obj: Object): String \ IO = {
        |    obj.coolField.stringField
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.FieldNotFound](result)
  }

  test("UndefinedJvmField.03") {
    val input =
      """
        |import java.lang.Object
        |def foo(obj: Object): String \ IO = {
        |    (obj.coolField).stringField
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.FieldNotFound](result)
  }

  test("MismatchingType.01") {
    val input =
      raw"""
           |import java.lang.String
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ : Unit = o.hashCode();
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MismatchedTypes](result)
  }

  test("MismatchingType.02") {
    val input =
      raw"""
           |import java.lang.String
           |import java.lang.Object
           |import java.util.Iterator
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ : Iterator[Object] = o.subSequence(4, -1);
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MismatchedTypes](result)
  }

  test("MismatchingType.03") {
    val input =
      raw"""
           |import java.lang.String
           |import java.lang.Object
           |import java.util.Iterator
           |
           |type alias AliasedReturnType = Iterator[Object]
           |
           |def foo(): Unit =
           |    let o = new String();
           |    let _ : AliasedReturnType = o.subSequence(-1, 18);
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[TypeError.MismatchedTypes](result)
  }


  test("UndefinedJvmStaticField.01") {
    val input =
      raw"""
           |import java.lang.Math
           |
           |def foo(): Unit = Math.Foo
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmStaticField](result)
  }

  test("UndefinedJvmStaticField.02") {
    val input =
      raw"""
           |import java.lang.Math
           |
           |def foo(): Unit = Math.Abs
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmStaticField](result)
  }

  test("UndefinedJvmStaticField.03") {
    val input =
      raw"""
           |import java.lang.Math
           |import java.io.File
           |
           |def foo(): Unit = File.PI
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmStaticField](result)
  }

  test("UndefinedTag.01") {
    val input =
      s"""
         |enum A {
         |  case Foo
         |}
         |
         |def f(): A = A.Qux
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedTag.02") {
    val input =
      s"""
         |mod A {
         |  enum B {
         |    case Foo,
         |    case Bar
         |  }
         |
         |  def f(): B = B.Qux(1 + 2)
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedTag.03") {
    val input =
      s"""
         |mod A {
         |  enum B {
         |    case Foo,
         |    case Bar
         |  }
         |
         |  def f(b: B): Int32 = match b {
         |    case B.Qux => 42
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTag](result)
  }

  test("UndefinedType.01") {
    val input = "def x(): Foo = 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("UndefinedType.02") {
    val input =
      s"""mod A {
         |  def foo(bar: Baz, baz: Baz): Qux = bar
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("UndefinedType.03") {
    val input =
      s"""
         |mod A {
         |  def f(): Int32 = Foo.Bar
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedType.04") {
    val input =
      s"""
         |mod A {
         |  def f(): Int32 = Foo/Bar.Qux(true)
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedType.05") {
    val input =
      """
        |def f(): Unit \ E = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("UndefinedType.06") {
    val input =
      """
        |def f(x: a -> b \ E): Unit = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("UndefinedType.07") {
    val input = "val x: Foo = 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("CyclicTraitHierarchy.01") {
    val input = "trait A[a] with A[a]"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
  }

  test("CyclicTraitHierarchy.02") {
    val input =
      """
        |trait A[a] with B[a]
        |trait B[a] with A[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
  }

  test("CyclicTraitHierarchy.03") {
    val input =
      """
        |trait A[a] with B[a]
        |trait B[a] with C[a]
        |trait C[a] with A[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
  }

  test("CyclicTraitHierarchy.04") {
    val input =
      """
        |trait A[a] with A[a], B[a]
        |trait B[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
  }

  test("CyclicTraitHierarchy.05") {
    val input =
      """
        |trait A[a] with B[a]
        |trait B[a] with A[a], C[a]
        |trait C[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
  }

  test("CyclicTraitHierarchy.06") {
    // One error is reported per trait in the cycle. `C` is not in the cycle and must not be reported.
    val input =
      """
        |trait A[a] with B[a]
        |trait B[a] with A[a]
        |trait C[a] with A[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.CyclicTraitHierarchy]) == 2)
  }

  test("CyclicTraitHierarchy.07") {
    // Two independent cycles are both reported (three errors: two for A/B and one for the self loop of S).
    val input =
      """
        |trait A[a] with B[a]
        |trait B[a] with A[a]
        |trait S[a] with S[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
    assert(result._2.count(_.isInstanceOf[ResolutionError.CyclicTraitHierarchy]) == 3)
  }

  test("CyclicTraitHierarchy.08") {
    // The cycle is broken and resolution continues, so the unrelated error in `f` is also reported.
    val input =
      """
        |trait A[a] with B[a]
        |trait B[a] with A[a]
        |
        |def f(): Int32 = undefinedName()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.CyclicTraitHierarchy](result)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("DuplicateDerivation.01") {
    val input =
      """
        |enum E with Eq, Eq
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[ResolutionError.DuplicateDerivation](result)
  }

  test("DuplicateDerivation.02") {
    val input =
      """
        |enum E with ToString, Order, ToString
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[ResolutionError.DuplicateDerivation](result)
  }

  test("UnderAppliedTypeAlias.01") {
    val input =
      """
        |type alias T[a] = a
        |type alias S = T
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedTypeAlias](result)
  }

  test("UnderAppliedTypeAlias.02") {
    val input =
      """
        |type alias T[a, b] = (a, b)
        |type alias S = T[Int32]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedTypeAlias](result)
  }

  test("UnderAppliedTypeAlias.03") {
    val input =
      """
        |type alias T[a] = a
        |
        |def f(x: T): Int32 = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedTypeAlias](result)
  }

  test("UnderAppliedTypeAlias.04") {
    val input =
      """
        |type alias T[a] = a
        |enum E[f: Type -> Type]
        |
        |def f(x: E[T]): Int32 = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedTypeAlias](result)
  }

  test("UnderAppliedAssocType.01") {
    val input =
      """
        |trait C[a] {
        |    type T[a]: Type
        |}
        |
        |def f(x: C.T): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedAssocType](result)
  }

  test("IllegalRawJavaType.List") {
    val input =
      """
        |import java.util.List
        |def f(): List = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalRawJavaType](result)
  }

  test("IllegalRawJavaType.LinkedList") {
    val input =
      """
        |import java.util.LinkedList
        |def f(): LinkedList = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalRawJavaType](result)
  }

  test("IllegalRawJavaType.ArrayList") {
    val input =
      """
        |import java.util.ArrayList
        |def f(): ArrayList = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalRawJavaType](result)
  }

  test("IllegalRawJavaType.Map") {
    val input =
      """
        |import java.util.Map
        |def f(): Map = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalRawJavaType](result)
  }

  test("IllegalRawJavaType.HashMap") {
    val input =
      """
        |import java.util.HashMap
        |def f(): HashMap = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalRawJavaType](result)
  }

  test("IllegalRawJavaType.TreeMap") {
    val input =
      """
        |import java.util.TreeMap
        |def f(): TreeMap = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalRawJavaType](result)
  }

  test("UndefinedAssocType.01") {
    val input =
      """
        |trait C[a]
        |
        |instance C[String] {
        |    type T[String] = Int32
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedAssocType](result)
  }

  test("UndefinedAssocType.02") {
    val input =
      """
        |trait C[a] {
        |    type T: Type
        |}
        |
        |instance C[String] {
        |    type U = Int32
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedAssocType](result)
  }

  test("UndefinedAssocType.03") {
    val input =
      """
        |trait C[a] {
        |    type T: Type
        |    type U: Type
        |}
        |
        |instance C[String] {
        |    type T = Int32
        |    type V = Bool
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedAssocType](result)
  }

  test("IllegalNonJavaType.01") {
    val input =
      """
        |def f(): Unit =
        |    new Int32 {}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalNonJavaType](result)
  }

  test("IllegalNonJavaType.02") {
    val input =
      """
        |def f(): Unit =
        |    new String {}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalNonJavaType](result)
  }

  test("IllegalNonJavaType.03") {
    val input =
      """
        |type alias T = Int32
        |
        |def f(): Unit =
        |    new T {}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalNonJavaType](result)
  }

  test("ParentNamespaceNotVisible.01") {
    val input =
      """
        |mod A {
        |    pub enum X
        |    mod B {
        |        def foo(): X = ???
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("ParentNamespaceNotVisible.02") {
    val input =
      """
        |mod A {
        |    pub type alias X = Int32
        |    mod B {
        |        def foo(): X = ???
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("ParentNamespaceNotVisible.03") {
    val input =
      """
        |mod A {
        |    pub trait X[a]
        |    mod B {
        |        enum Y
        |        instance X[Y]
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTrait](result)
  }

  test("ParentNamespaceNotVisible.04") {
    val input =
      """
        |mod A {
        |    pub def x(): Int32 = ???
        |    mod B {
        |        def foo(): Int32 = x()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UseClearedInNamespace.01") {
    val input =
      """
        |use A.X
        |mod A {
        |  enum X
        |}
        |mod B {
        |  def foo(): X = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("UseClearedInNamespace.02") {
    val input =
      """
        |mod A {
        |  enum X
        |}
        |mod B {
        |  use A.X
        |  mod C {
        |     def foo(): X = ???
        |  }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("ImportClearedInNamespace.01") {
    val input =
      """
        |import java.lang.StringBuffer
        |mod A {
        |  def foo(): StringBuffer = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("ImportClearedInNamespace.02") {
    val input =
      """
        |mod A {
        |  import java.lang.StringBuffer
        |  mod B {
        |     def foo(): StringBuffer = ???
        |  }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedType](result)
  }

  test("TestParYield.01") {
    val input =
      """
        |def f(): Int32 =
        |    par (_ <- let b = 5; b) yield b
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedTypeVar.Def.01") {
    val input = "def f[a: Type](): b = 123"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Def.02") {
    val input = "def f[a: Type](x: b): Int = 123"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Def.03") {
    val input = "def f[a: Type, b: Type, c: Type](x: Option[d]): Int = 123"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Instance.01") {
    val input = "instance C[a] with C[b]"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Instance.02") {
    val input = "instance C[(a, b)] with D[c]"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Instance.03") {
    val input = "instance C[(a, b)] with D[a], D[b], D[c]"
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Trait.01") {
    val input =
      """
        |trait A[a]
        |trait B[a] with A[b]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Trait.02") {
    val input =
      """
        |trait A[a]
        |trait B[a]
        |trait C[a] with A[a], B[b]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("UndefinedTypeVar.Where.01") {
    // https://github.com/flix/flix/issues/8409
    val input =
      """
        |trait Trait[t] {
        |    type Tpe: Type
        |}
        |
        |def foo(): Unit where Trait.Tpe[a] ~ Int32 =
        |    ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedTypeVar](result)
  }

  test("IllegalSignature.01") {
    // The type variable `a` does not appear in the signature of `f`
    val input =
      """
        |trait C[a] {
        |    pub def f(): Bool
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSignature](result)
  }

  test("IllegalSignature.02") {
    val input =
      """
        |trait C[a] {
        |    pub def f(): a
        |
        |    pub def g(): Bool
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSignature](result)
  }

  test("IllegalSignature.03") {
    val input =
      """
        |trait C[a] {
        |    pub def f(x: {y = a}): {y = Bool}
        |
        |    pub def g(x: {y = Bool}): Bool
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSignature](result)
  }

  test("IllegalSignature.04") {
    val input =
      """
        |trait C[a] {
        |    pub def f(): a
        |
        |    pub def g(): Bool
        |
        |    pub def h(): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSignature](result)
  }

  test("IllegalSignature.05") {
    val input =
      """
        |trait C[a] {
        |    pub def f(): Int
        |
        |    pub def g(): String
        |
        |    pub def h(): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSignature](result)
  }

  test("IllegalSignature.06") {
    val input =
      """
        |trait C[a] {
        |    type T[a]: Type
        |
        |    pub def f(x: C.T[a]): String
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSignature](result)
  }

  test("IllegalWildType.01") {
    val input =
      """
        |type alias T = _
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalWildType](result)
  }

  test("IllegalWildType.02") {
    val input =
      """
        |type alias T = _ -> _
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalWildType](result)
  }

  test("IllegalWildType.03") {
    val input =
      """
        |enum E {
        |    case C(_)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalWildType](result)
  }

  test("IllegalWildType.04") {
    val input =
      """
        |enum E[_]
        |def foo(): String = unchecked_cast(123 as E[_])
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalWildType](result)
  }

  test("UndefinedKind.01") {
    val input =
      """
        |trait C[a: Blah]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedKind](result)
  }

  test("UndefinedKind.02") {
    val input =
      """
        |enum E[a: Blah]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedKind](result)
  }

  test("UndefinedKind.03") {
    val input =
      """
        |def f[a: Blah](x: a): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedKind](result)
  }

  test("DuplicateAssocTypeDef.01") {
    val input =
      """
        |trait C[a] {
        |    type T: Type
        |}
        |
        |instance C[String] {
        |    type T = String
        |    type T = Bool
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.DuplicateAssocTypeDef](result)
  }

  test("DuplicateInstanceDef.01") {
    val input =
      """
        |trait C[a] {
        |    pub def f(x: a): a
        |}
        |
        |instance C[String] {
        |    pub def f(x: String): String = x
        |    pub def f(x: String): String = x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.DuplicateInstanceDef](result)
  }

  test("DuplicateInstanceDef.02") {
    val input =
      """
        |trait C[a] {
        |    pub def f(x: a): a
        |}
        |
        |instance C[String] {
        |    pub def f(x: String): String = x
        |    pub def f(x: String): String = x
        |    pub def f(x: String): String = x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.DuplicateInstanceDef](result)
  }

  test("DuplicateInstanceDef.03") {
    // A duplicate def that is not a member of the trait is still reported as a duplicate.
    val input =
      """
        |trait C[a] {
        |    pub def f(x: a): a
        |}
        |
        |instance C[String] {
        |    pub def f(x: String): String = x
        |    pub def g(x: String): String = x
        |    pub def g(x: String): String = x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.DuplicateInstanceDef](result)
  }

  test("MissingAssocTypeDef.01") {
    val input =
      """
        |trait C[a] {
        |    type T: Type
        |}
        |
        |instance C[String] {
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingAssocTypeDef](result)
  }

  test("MissingAssocTypeDef.02") {
    val input =
      """
        |mod Foo {
        |    trait Add[a] {
        |        pub type Aef: Eff
        |        pub def add(x: a, y: a): a \ Add.Aef[a]
        |    }
        |
        |    instance Foo.Add[t] {
        |        pub def add(x: t, y: t): t \ Aef[a] = ???
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingAssocTypeDef](result)
  }

  test("MissingAssocTypeDef.03") {
    // The undefined `U` is dropped and the required `T` is reported as missing: both errors are reported.
    val input =
      """
        |trait C[a] {
        |    type T: Type
        |}
        |
        |instance C[String] {
        |    type U = Int32
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingAssocTypeDef](result)
    expectError[ResolutionError.UndefinedAssocType](result)
  }

  test("IllegalAssocTypeApplication.01") {
    val input =
      """
        |trait C[a] {
        |    type T
        |}
        |
        |def foo(): C.T[String] = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalAssocTypeApplication](result)
  }

  test("IllegalAssocTypeApplication.02") {
    val input =
      """
        |trait C[a] {
        |    type T[a]: Type
        |}
        |
        |instance C[String] {
        |    type T[String] = C.T[String]
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalAssocTypeApplication](result)
  }

  test("Test.OverAppliedOp.Handler.01") {
    val input =
      """
        |eff E {
        |    def op(x: String): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(x, y, cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.OverAppliedOp](result)
  }

  test("Test.OverAppliedOp.Handler.02") {
    val input =
      """
        |eff E {
        |    def op(x: String, y: Int32): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(x, y, z, cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.OverAppliedOp](result)
  }

  test("Test.OverAppliedOp.Handler.03") {
    val input =
      """
        |eff E {
        |    def op(x: String): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(a, b, c, cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.OverAppliedOp](result)
  }

  test("DuplicateUpperName.Eff.Handler.01") {
    // Regression test for https://github.com/flix/flix/issues/12003.
    // A duplicate effect must not crash a later phase, even when a handler refers to
    // an operation of the duplicated effect. Here the empty (operation-less) duplicate
    // is declared last, so without merging it would shadow the operation.
    val input =
      """
        |eff E {
        |    def op(): Unit
        |}
        |
        |eff E
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.Eff.Handler.02") {
    // Regression test for https://github.com/flix/flix/issues/12003.
    // As DuplicateUpperName.Eff.Handler.01, but with the empty duplicate declared first.
    val input =
      """
        |eff E
        |
        |eff E {
        |    def op(): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.Eff.Handler.03") {
    // Regression test for https://github.com/flix/flix/issues/12003.
    // Both duplicate effects declare operations; a handler refers to an operation from
    // the declaration that would otherwise be shadowed.
    val input =
      """
        |eff E {
        |    def op1(): Unit
        |}
        |
        |eff E {
        |    def op2(): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op1(cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("Test.UnderAppliedOp.Handler.01") {
    val input =
      """
        |eff E {
        |    def op(x: String, y: Int32): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedOp](result)
  }

  test("Test.UnderAppliedOp.Handler.02") {
    val input =
      """
        |eff E {
        |    def op(x: String, y: Int32, z: Bool): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedOp](result)
  }

  test("Test.UnderAppliedOp.Handler.03") {
    val input =
      """
        |eff E {
        |    def op(x: String, y: Int32, z: Bool): Unit
        |}
        |
        |def foo(): Unit = {
        |    run checked_ecast(()) with handler E {
        |        def op(x, cont) = ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UnderAppliedOp](result)
  }

  test("Test.MismatchedTagPatternArity.01") {
    val input =
      """
        |enum List[t] {
        |    case Nil
        |    case Cons(t, List[t])
        |}
        |
        |def foo(l: List[Int32]): Int32 = {
        |    match l {
        |      case Nil => 42
        |      case Cons(_) => 42
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MismatchedTagPatternArity](result)
  }

  test("Test.MismatchedTagPatternArity.02") {
    val input =
      """
        |enum List[t] {
        |    case Nil
        |    case Cons(t, List[t])
        |}
        |
        |def foo(l: List[Int32]): Int32 = {
        |    match l {
        |      case Nil => 42
        |      case Cons(x, _xs, _bonus) => x
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MismatchedTagPatternArity](result)
  }

  test("ResolutionError.UndefinedStruct.01") {
    val input =
      """
        |def f(): Unit = {
        |    region rc {
        |        new UndefinedStruct @ rc { };
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStruct](result)
  }

  test("ResolutionError.UndefinedStruct.02") {
    val input =
      """
        |mod M {
        |    struct S1[r] {}
        |    def f(): Unit = {
        |        region rc {
        |            new UndefinedStruct @ rc { };
        |            ()
        |        }
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStruct](result)
  }

  test("ResolutionError.UndefinedStruct.03") {
    val input =
      """
        |mod M {
        |    struct S1[r] {}
        |    def f(): Unit = {
        |        region rc {
        |            new UndefinedStruct @ rc { };
        |            new S1 @ rc { };
        |            ()
        |        }
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStruct](result)
  }

  test("ResolutionError.MissingStructField.01") {
    val input =
      """
        |mod S {
        |    struct S[r] { }
        |    def f(s: S[r]): Unit = {
        |        s->missingField;
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.MissingStructField.02") {
    val input =
      """
        |mod S {
        |    struct S[r] { }
        |    def f(s: S[r]): Unit = {
        |        s->missingField = 3;
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.MissingStructField.03") {
    val input =
      """
        |mod S {
        |    struct S[r] { field1: Int32 }
        |    def f(s: S[r]): Unit = {
        |        s->missingField = 3;
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.TooFewFields.01") {
    val input =
      """
        |struct S[r] {
        |    a: Int32
        |}
        |def f(rc: Region): S[r] = {
        |    new S @ rc { }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingStructFieldInNew](result)
  }

  test("ResolutionError.TooFewFields.02") {
    val input =
      """
        |struct S[r] {
        |    a: Int32
        |}
        |struct S2[r] { }
        |def f(rc: Region): S[r] = {
        |    new S @ rc { }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingStructFieldInNew](result)
  }

  test("ResolutionError.TooFewFields.03") {
    val input =
      """
        |struct S[r] {
        |    a: Int32,
        |    b: Int32,
        |    c: Int32
        |}
        |def f(rc: Region): S[r] = {
        |    new S @ rc { a = 4, c = 2 }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingStructFieldInNew](result)
  }

  test("ResolutionError.TooManyFields.01") {
    val input =
      """
        |struct S[r] {
        |    a: Int32
        |}
        |def f(rc: Region): S[r] = {
        |    new S @ rc { a = 4, b = "hello" }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.ExtraStructFieldInNew](result)
  }

  test("ResolutionError.TooManyFields.02") {
    val input =
      """
        |struct S[r] {
        |    a: Int32
        |    b: Int32
        |    c: Int32
        |}
        |def f(rc: Region): S[r] = {
        |    new S @ rc {b = 4, c = 3, a = 2, extra = 5}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.ExtraStructFieldInNew](result)
  }

  test("ResolutionError.TooManyFields.03") {
    val input =
      """
        |struct S[r] { }
        |def f(rc: Region): S[r] = {
        |    new S @ rc {a = 3}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.ExtraStructFieldInNew](result)
  }

  test("ResolutionError.MutateImmutableField.01") {
    val input =
      """
        |mod S {
        |    struct S[r] {f: Int32}
        |    def f(rc: Region): Unit = {
        |        new S @ rc {f = 3};
        |        s->f = 2;
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.ImmutableField](result)
  }

  test("ResolutionError.MutateImmutableField.02") {
    val input =
      """
        |mod S {
        |    struct S[r] {f1: Int32, mut f2: Int32, f3: Int32}
        |    def f(rc: Region): Unit = {
        |        new S @ rc {f1 = 3, f2 = 4, f3 = 5};
        |        s->f2 = 2;
        |        s->f1 = 2;
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.ImmutableField](result)
  }

  test("ResolutionError.MutateImmutableField.03") {
    val input =
      """
        |mod S {
        |    struct S[v, r] {f: Int32, mut f2: v}
        |    def f(rc: Region): Unit = {
        |        new S @ rc {f = 3, f2 = new S @ rc {f = 4, f2 = 5}};
        |        s->f2->f = 2;
        |        ()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.ImmutableField](result)
  }

  test("ResolutionError.UndefinedStructField.Root.01") {
    // A field is not accessible in the root namespace.
    val input =
      """
        |struct S[r] { x: Int32 }
        |def f(s: S[r]): Int32 = s->x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedStructField.OtherModule.01") {
    // A field is not accessible in a module that is not the module of the struct.
    val input =
      """
        |struct S[r] { x: Int32 }
        |mod M {
        |    def f(s: S[r]): Int32 = s->x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedStructField.OtherModule.02") {
    // A field is not accessible in a module nested in the module of the struct.
    val input =
      """
        |struct S[r] { x: Int32 }
        |mod S {
        |    mod M {
        |        def f(s: S[r]): Int32 = s->x
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedStructField.OtherModule.03") {
    // A field is not accessible in the module that the struct is declared in.
    val input =
      """
        |mod M {
        |    struct S[r] { x: Int32 }
        |    def f(s: S[r]): Int32 = s->x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedStructField.OtherStruct.01") {
    // A field of another struct is not accessible.
    val input =
      """
        |struct S[r] { x: Int32 }
        |struct T[r] { y: Int32 }
        |mod T {
        |    def f(s: S[r]): Int32 = s->x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedStructField.Use.01") {
    // A use does not bring a field into scope.
    val input =
      """
        |use S.x
        |struct S[r] { x: Int32 }
        |mod S {
        |    pub def x(s: S[r]): Int32 = s->x
        |}
        |def f(s: S[r]): Int32 = s->x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedStructField.Def.01") {
    // A def is not a field.
    val input =
      """
        |struct S[r] { x: Int32 }
        |mod S {
        |    def y(): Int32 = 1
        |    def f(s: S[r]): Int32 = s->y
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStructField](result)
  }

  test("ResolutionError.UndefinedUse.StructField.01") {
    // A field cannot be used.
    val input =
      """
        |use S.x
        |struct S[r] { x: Int32 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedUse](result)
  }

  test("ResolutionError.UndefinedUse.StructField.02") {
    // A field cannot be used through the module nested in its companion module.
    val input =
      """
        |mod A {
        |    use A.B.B.x
        |    mod B {
        |        struct B[r] { x: Int32 }
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedUse](result)
  }

  test("ResolutionError.UndefinedName.StructField.01") {
    // A field is not a name.
    val input =
      """
        |struct S[r] { x: Int32 }
        |mod S {
        |    def f(): Int32 = x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("ResolutionError.UndefinedName.StructField.02") {
    // A field is not a qualified name.
    val input =
      """
        |struct S[r] { x: Int32 }
        |def f(): Int32 = S.x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("ResolutionError.MissingHandlerDef.01") {
    val input =
      """
        |eff E {
        |    def op(): Unit
        |}
        |
        |def foo(): Unit = {
        |    run {
        |      E.op()
        |    } with handler E {
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingHandlerDef](result)
  }

  test("ResolutionError.MissingHandlerDef.02") {
    val input =
      """
        |eff E {
        |    def op1(): Unit
        |    def op2(): Unit
        |}
        |
        |def foo(): Unit = {
        |    run {
        |      E.op1()
        |    } with handler E {
        |      def op1(k): Unit = k()
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingHandlerDef](result)
  }

  test("ResolutionError.MissingHandlerDef.03") {
    val input =
      """
        |eff E {
        |    def op1(): Unit
        |    def op2(): Unit
        |}
        |
        |def foo(): Unit = {
        |    run {
        |      E.op1()
        |    } with handler E
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.MissingHandlerDef](result)
  }


  test("ResolutionError.Regression.01") {
    // Ensures we catch errors in arguments even if the function is not resolvable.
    // See https://github.com/flix/flix/issues/10047
    val input =
      """
        |def foo(): Unit = {
        |    bar(
        |       baz     // ERROR
        |    )
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("IllegalSuperCall.01") {
    val input =
      """
        |import java.lang.Object
        |def f(): Unit = {
        |    super();
        |    ()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSuperCall](result)
  }

  test("IllegalSuperCall.02") {
    val input =
      """
        |import java.lang.Object
        |def f(): String = super.toString()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSuperCall](result)
  }

  test("IllegalSuperCall.03") {
    val input =
      """
        |import java.lang.Object
        |def f(): Object \ IO =
        |    new Object {
        |        def toString(_this: Object): String \ IO =
        |            let g = () -> super.toString();
        |            g()
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSuperCall](result)
  }

  test("IllegalSuperCall.04") {
    val input =
      """
        |import java.lang.Object
        |def f(): Object \ IO =
        |    new Object {
        |        def hashCode(_this: Object): Int32 \ IO =
        |            let g = () -> {
        |                let h = () -> super.hashCode();
        |                h()
        |            };
        |            g()
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSuperCall](result)
  }

  test("IllegalSuperCall.05") {
    val input =
      """
        |import java.lang.Object
        |def f(): Object \ IO =
        |    new Object {
        |        def new(): Object \ IO =
        |            let g = () -> super();
        |            g()
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalSuperCall](result)
  }

  test("UndefinedJvmAnnotation.01") {
    val input =
      raw"""
           |import java.io.Serializable
           |def foo(): Serializable \ IO =
           |    new Serializable {
           |        @NonExistentAnnotation
           |        def toString(_this: Serializable): String = "hello"
           |    }
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedJvmAnnotation](result)
  }

  test("IllegalNonJavaAnnotation.01") {
    val input =
      raw"""
           |import java.io.Serializable
           |import java.lang.String
           |def foo(): Serializable \ IO =
           |    new Serializable {
           |        @String
           |        def toString(_this: Serializable): String = "hello"
           |    }
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.IllegalNonJavaAnnotation](result)
  }

  test("NewObjectWithStructRegion.01") {
    val input =
      raw"""
           |import java.lang.Object
           |def foo(): Unit \ IO =  {
           |    let _ = new Object @ rc { };
           |    ()
           |}
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewObjectWithStructRegion](result)
  }

  test("NewObjectWithStructFields.01") {
    val input =
      raw"""
           |import java.lang.Object
           |def foo(): Unit \ IO =  {
           |    let _ = new Object @ rc { x = 1 };
           |    ()
           |}
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewObjectWithStructFields](result)
  }

  test("NewObjectWithStructRegionAndFields.01") {
    val input =
      raw"""
           |import java.lang.Object
           |def foo(): Unit \ IO =  {
           |    let _ = new Object @ rc { x = 1 };
           |    ()
           |}
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewObjectWithStructRegion](result)
    expectError[ResolutionError.NewObjectWithStructFields](result)
  }

  test("NewStructWithObjectConstructors.01") {
    val input =
      raw"""
           |struct S[r] { f: Int32 }
           |def foo(): Unit \ IO =
           |    let _ = new S { def new(): S \ IO = super() };
           |    ()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewStructWithObjectConstructors](result)
  }

  test("NewStructWithObjectMethods.01") {
    val input =
      raw"""
           |struct S[r] { f: Int32 }
           |def foo(): Unit =
           |    let _ = new S { def m(): Unit = () };
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewStructWithObjectMethods](result)
  }

  test("NewStructWithObjectConstructorsAndMethods.01") {
    val input =
      raw"""
           |struct S[r] { f: Int32 }
           |def foo(): Unit \ IO =
           |    let _ = new S {
           |        def new(): S \ IO = super()
           |        def m(): Unit = ()
           |    };
           |    ()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewStructWithObjectConstructors](result)
    expectError[ResolutionError.NewStructWithObjectMethods](result)
  }

  test("NewStructWithoutRegion.01") {
    val input =
      raw"""
           |struct S[r] { }
           |def foo(): Unit =
           |    let _ = new S { };
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewStructWithoutRegion](result)
  }

  test("NewStructWithoutRegion.02") {
    val input =
      raw"""
           |struct S[r] { f: Int32 }
           |def foo(): Unit =
           |    let _ = new S { };
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewStructWithoutRegion](result)
  }

  test("NewStructWithoutRegion.03") {
    val input =
      raw"""
           |mod A {
           |    pub struct S[r] { f: Int32 }
           |}
           |def foo(): Unit =
           |    let _ = new A.S { };
           |    ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.NewStructWithoutRegion](result)
  }

  test("UndefinedNameWithObjectBody.01") {
    val input =
      raw"""
           |def foo(): Unit \ IO =
           |    let _ = new Foo { def hello(): Unit = () };
           |    ()
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedName](result)
  }

  test("UndefinedStructWithStructBody.01") {
    val input =
      raw"""
           |def foo(): Unit \ IO = region rc {
           |    let _ = new Foo @ rc { x = 1 };
           |    ()
           |}
           |pub eff IO
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ResolutionError.UndefinedStruct](result)
  }
}
