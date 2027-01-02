/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.errors.{NameError, ResolutionError}
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.Path

class TestNamer extends AnyFunSuite with TestUtils {

  test("IllegalPolymorphicVal.01") {
    val input =
      s"""
         |mod N {
         |    pub val v: a = ???
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPolymorphicVal](result)
  }

  test("IllegalPolymorphicVal.02") {
    val input =
      s"""
         |mod N {
         |    pub val v: List[a] = ???
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPolymorphicVal](result)
  }

  test("DuplicateLowerName.01") {
    val input =
      s"""
         |def f(): Int = 42
         |def f(): Int = 21
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.02") {
    val input =
      s"""
         |def f(): Int = 42
         |def f(): Int = 21
         |def f(): Int = 11
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.03") {
    val input =
      s"""
         |def f(x: Int): Int = 42
         |def f(x: Int): Int = 21
         |def f(x: Int): Int = 11
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.04") {
    val input =
      s"""
         |def f(): Int = 42
         |def f(x: Int): Int = 21
         |def f(x: Bool, y: Int, z: String): Int = 11
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.05") {
    val input =
      s"""
         |mod A {
         |  def f(): Int = 42
         |  def f(): Int = 21
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.06") {
    val input =
      s"""
         |mod A.B.C {
         |  def f(): Int = 42
         |  def f(): Int = 21
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.07") {
    val input =
      """
        |trait C[a] {
        |    pub def f(x: a): Int
        |    pub def f(x: a): Bool
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.08") {
    val input =
      """
        |trait C[a] {
        |    pub def f(x: a): Int
        |    pub def f(x: a): Bool
        |    pub def f(x: Int): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.09") {
    val input =
      s"""
         |trait A[a] {
         |  pub def f(x: a): Int
         |}
         |
         |mod A {
         |  pub def f(): Int = 21
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.10") {
    val input =
      s"""
         |mod A.B.C {
         |  def f(): Int = 42
         |}
         |
         |mod A {
         |  mod B {
         |    trait C[a] {
         |      pub def f(x: a): Int
         |    }
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.11") {
    val input =
      s"""
         |mod A.C {
         |  def f(): Int = 42
         |}
         |
         |mod A {
         |  trait C[a] {
         |    pub def f(x: a): Int
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.12") {
    val input =
      """
        |mod N {
        |    def f(): Int32 = 123
        |}
        |
        |eff N {
        |    pub def f(): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateLowerName.13") {
    val input =
      """
        |eff N {
        |    pub def f(): Unit
        |    pub def f(): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateLowerName](result)
  }

  test("DuplicateUpperName.01") {
    val input =
      s"""
         |type alias USD = Int
         |type alias USD = Int
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.02") {
    val input =
      s"""
         |type alias USD = Int
         |type alias USD = Int
         |type alias USD = Int
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.03") {
    val input =
      s"""
         |mod A {
         |  type alias USD = Int
         |  type alias USD = Int
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.04") {
    val input =
      s"""
         |type alias USD = Int
         |enum USD {
         |  case A
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.05") {
    val input =
      s"""
         |type alias USD = Int
         |type alias USD = Int
         |enum USD {
         |  case A
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.06") {
    val input =
      s"""
         |mod A {
         |  type alias USD = Int
         |  enum USD {
         |    case B
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.07") {
    val input =
      s"""
         |enum USD {
         |  case A
         |}
         |enum USD {
         |  case B
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.08") {
    val input =
      s"""
         |enum USD {
         |  case A
         |}
         |enum  USD {
         |  case B
         |}
         |enum USD {
         |  case C
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.09") {
    val input =
      s"""
         |mod A {
         |  enum USD {
         |    case A
         |  }
         |  enum USD {
         |    case B
         |  }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.10") {
    val input =
      s"""
         |type alias USD = Int
         |trait USD[a]
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.11") {
    val input =
      s"""
         |type alias USD = Int
         |type alias USD = Int
         |trait USD[a]
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.12") {
    val input =
      s"""
         |mod A {
         |  type alias USD = Int
         |  trait USD[a]
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.13") {
    val input =
      s"""
         |enum USD {
         |  case A
         |}
         |trait USD[a]
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.14") {
    val input =
      s"""
         |enum USD {
         |  case A
         |}
         |enum USD {
         |  case B
         |}
         |trait USD[a]
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.15") {
    val input =
      s"""
         |mod A {
         |  enum USD {
         |    case A
         |  }
         |  trait USD[a]
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.16") {
    val input =
      s"""
         |trait USD[a]
         |trait USD[a]
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.17") {
    val input =
      s"""
         |trait USD[a]
         |trait USD[a]
         |trait USD[a]
         """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.18") {
    val input =
      s"""
         |mod A {
         |  trait USD[a]
         |  trait USD[a]
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.19") {
    val input =
      """
        |enum E
        |eff E
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.20") {
    val input =
      """
        |trait C[a]
        |eff C
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.22") {
    val input =
      """
        |enum Statement
        |type alias Statement = Int
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.28") {
    val input =
      """
        |struct S[r] {}
        |enum S {}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.29") {
    val input =
      """
        |enum S {case S}
        |enum S {}
        |def main(): Unit = {
        |    discard S.S
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.30") {
    val input =
      """
        |enum S {}
        |enum S {case S}
        |def main(): Unit = {
        |    discard S.S
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.Tag.01") {
    val input =
      """enum Color {
        |  case Red,
        |  case Red
        |}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.Tag.02") {
    val input =
      """enum Color {
        |  case Red,
        |  case Blu,
        |  case Red
        |}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.Tag.03") {
    val input =
      """enum Color {
        |  case Red,
        |  case Blu,
        |  case Red
        |  case Blu
        |}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateUpperName.Tag.04") {
    val input =
      """enum Color {
        |  case Red,
        |  case Blu,
        |  case Blu,
        |  case Ylw
        |}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateUpperName](result)
  }

  test("DuplicateModule.01") {
    val input =
      s"""
         |mod A {
         |    mod B { pub def foo(): Int32 = 1 }
         |    mod B { pub def bar(): Int32 = 2 }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateModule](result)
  }

  test("DuplicateModule.02") {
    val input =
      s"""
         |mod A {
         |    mod B.C { pub def foo(): Int32 = 1 }
         |    mod B {
         |        mod C { pub def bar(): Int32 = 2 }
         |    }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateModule](result)
  }

  test("DuplicateModule.03") {
    val input =
      s"""
         |mod A {
         |    mod B { pub def f(): Int32 = 1 }
         |    mod B { pub def g(): Int32 = 2 }
         |    mod B { pub def h(): Int32 = 3 }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateModule](result)
  }

  test("DuplicateModule.04") {
    val input =
      s"""
         |mod A { pub def f(): Int32 = 1 }
         |mod A { pub def g(): Int32 = 2 }
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.DuplicateModule](result)
  }

  test("DuplicateModule.05") {
    val input =
      s"""
         |mod A {
         |    mod B { pub def f(): Int32 = 1 }
         |    mod C { pub def g(): Int32 = 2 }
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[NameError.DuplicateModule](result)
  }

  test("IllegalMainModule.01") {
    val input =
      """
        |mod Main {
        |    pub def f(): Int32 = 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalMainModule](result)
  }

  test("IllegalMainModule.02") {
    // A nested module named Main is fine: its class is not in the root package.
    val input =
      """
        |mod App {
        |    mod Main {
        |        pub def f(): Int32 = 1
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[NameError.IllegalMainModule](result)
  }

  test("IllegalMainModule.03") {
    // Main is only reserved for modules, not for other declarations.
    val input =
      """
        |pub enum Main {
        |    case Obj
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[NameError.IllegalMainModule](result)
  }

  test("IllegalNestedPublicModule.01") {
    val input =
      """
        |mod A {
        |    pub mod B {
        |        pub def f(): Int32 = 1
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectOneError[NameError.IllegalNestedPublicModule](result)
  }

  test("IllegalNestedPublicModule.02") {
    // Nesting at any depth is rejected.
    val input =
      """
        |mod A {
        |    mod B {
        |        pub mod C {
        |            pub def f(): Int32 = 1
        |        }
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectOneError[NameError.IllegalNestedPublicModule](result)
  }

  test("IllegalNestedPublicModule.03") {
    // The enclosing module may use the dotted form; the nested public module is still rejected.
    val input =
      """
        |mod A {}
        |mod A.B {
        |    pub mod C {
        |        pub def f(): Int32 = 1
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectOneError[NameError.IllegalNestedPublicModule](result)
  }

  test("IllegalNestedPublicModule.04") {
    // A private nested module is fine.
    val input =
      """
        |mod A {
        |    mod B {
        |        pub def f(): Int32 = 1
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[NameError.IllegalNestedPublicModule](result)
  }

  test("IllegalNestedPublicModule.05") {
    // A public module declared at the top level with the dotted form is not nested.
    val input =
      """
        |mod A {
        |    pub def f(): Int32 = 1
        |}
        |
        |pub mod A.B {
        |    pub def g(): Int32 = 2
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[NameError.IllegalNestedPublicModule](result)
  }

  test("IllegalReservedName.Enum.01") {
    val input =
      """pub enum Int32 {
        |  case Value,
        |}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalReservedName](result)
  }

  test("IllegalReservedName.Alias.01") {
    val input =
      """type alias Float32[k] = (k,k)
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalReservedName](result)
  }

  test("IllegalReservedName.Struct.01") {
    val input =
      """struct Float64 {}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalReservedName](result)
  }

  test("IllegalReservedName.Trait.01") {
    val input =
      """trait String[s] { def f(x: s): s }
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalReservedName](result)
  }

  test("SuspiciousTypeVarName.01") {
    val input =
      s"""
         |def f(_x: List[unit]): Unit = ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.SuspiciousTypeVarName](result)
  }

  test("SuspiciousTypeVarName.02") {
    val input =
      s"""
         |def f(_x: List[Result[Unit, bool]]): Unit = ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.SuspiciousTypeVarName](result)
  }

  test("SuspiciousTypeVarName.03") {
    val input =
      s"""
         |def f(): List[char] = ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.SuspiciousTypeVarName](result)
  }

  test("SuspiciousTypeVarName.04") {
    val input =
      s"""
         |enum A {
         |    case X(string)
         |}
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.SuspiciousTypeVarName](result)
  }

  test("CompanionMustBeFirst.Enum.01") {
    val input =
      """
        |mod A.B {
        |    def f(): Int32 = 123
        |    enum B { case B }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBeFirst](result)
  }

  test("CompanionMustBeFirst.Struct.01") {
    val input =
      """
        |mod A.B {
        |    def f(): Int32 = 123
        |    struct B { x: Int32 }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBeFirst](result)
  }

  test("CompanionMustBeFirst.Effect.01") {
    val input =
      """
        |mod A.B {
        |    def f(): Int32 = 123
        |    eff B { def op(): Unit }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBeFirst](result)
  }

  test("CompanionMustBeFirst.Trait.01") {
    val input =
      """
        |mod A.B {
        |    def f(): Int32 = 123
        |    trait B[a]
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBeFirst](result)
  }

  test("CompanionMustBePublic.Enum.01") {
    val input =
      """
        |pub mod B {
        |    enum B { case B }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBePublic](result)
  }

  test("CompanionMustBePublic.Struct.01") {
    val input =
      """
        |pub mod B {
        |    struct B { x: Int32 }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBePublic](result)
  }

  test("CompanionMustBePublic.Effect.01") {
    val input =
      """
        |pub mod B {
        |    eff B { def op(): Unit }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBePublic](result)
  }

  test("CompanionMustBePublic.Trait.01") {
    val input =
      """
        |pub mod B {
        |    trait B[a] { pub def f(x: a): Int32 }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBePublic](result)
  }

  test("CompanionMustBePublic.Enum.02") {
    val input =
      """
        |pub mod A.B {
        |    enum B { case B }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.CompanionMustBePublic](result)
  }

  test("IllegalPublicCompanion.Enum.01") {
    val input =
      """
        |mod B {
        |    pub enum B { case B }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPublicCompanion](result)
  }

  test("IllegalPublicCompanion.Struct.01") {
    val input =
      """
        |mod B {
        |    pub struct B { x: Int32 }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPublicCompanion](result)
  }

  test("IllegalPublicCompanion.Effect.01") {
    val input =
      """
        |mod B {
        |    pub eff B { def op(): Unit }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPublicCompanion](result)
  }

  test("IllegalPublicCompanion.Trait.01") {
    val input =
      """
        |mod B {
        |    pub trait B[a] { pub def f(x: a): Int32 }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPublicCompanion](result)
  }

  test("IllegalPublicCompanion.Enum.02") {
    val input =
      """
        |mod A.B {
        |    pub enum B { case B }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPublicCompanion](result)
  }

  test("IllegalPublicCompanion.Enum.03") {
    val input =
      """
        |mod A {
        |    mod B {
        |        pub enum B { case B }
        |    }
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalPublicCompanion](result)
  }

  test("CompanionIsFirst.Enum.01") {
    val input =
      """
        |mod A.B {
        |    enum B { case B }
        |    def f(): Int32 = 123
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[NameError.CompanionMustBeFirst](result)
  }

  test("Regression.01") {
    // See https://github.com/flix/flix/issues/10116
    // We ensure that duplicate names do not cause unrelated resolution errors
    // We use the whole standard library to maximize diversity of resolutions.
    val input =
      """
        |def foo(): Unit = ()
        |def foo(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibAll)
    expectError[NameError.DuplicateLowerName](result)
    rejectError[ResolutionError.UndefinedUse](result)
  }

  test("IllegalSealedTrait.01") {
    val input =
      """
        |sealed trait C[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalSealedTrait](result)
  }

  test("IllegalSealedTrait.02") {
    val input =
      """
        |pub sealed trait C[a]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalSealedTrait](result)
  }

  test("IllegalSealedTrait.03") {
    // A companion trait in the root namespace is also top-level.
    val input =
      """
        |mod C {
        |    sealed trait C[a]
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[NameError.IllegalSealedTrait](result)
  }

  test("OrphanModule.01") {
    // A public module at depth two whose parent is never declared.
    val flix = new Flix().setOptions(Options.TestWithLibNix)
    flix.addSource(Path.of("A/B.flix"), "pub mod A.B { pub def f(): Int32 = 1 }", sctx)
    expectOneError[NameError.OrphanModule](flix.check())
  }

  test("OrphanModule.02") {
    // Neither `A` nor `A.B` is declared. The missing parent of `A.B.C` is `A.B`.
    val flix = new Flix().setOptions(Options.TestWithLibNix)
    flix.addSource(Path.of("A/B/C.flix"), "pub mod A.B.C { pub def f(): Int32 = 1 }", sctx)
    expectOneError[NameError.OrphanModule](flix.check())
  }

  test("OrphanModule.03") {
    // A private module at depth two whose parent is never declared.
    val input =
      """
        |mod A.B {
        |    pub def f(): Int32 = 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectOneError[NameError.OrphanModule](result)
  }

  test("OrphanModule.04") {
    // `A` is declared but `A.B` is not, so `A.B.C` is an orphan.
    val input =
      """
        |mod A {
        |    pub def f(): Int32 = 1
        |}
        |mod A.B.C {
        |    pub def g(): Int32 = 2
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectOneError[NameError.OrphanModule](result)
  }

  test("OrphanModule.05") {
    // A qualified module nested inside another module needs its parent as well.
    val input =
      """
        |mod A {
        |    mod B.C {
        |        pub def f(): Int32 = 1
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectOneError[NameError.OrphanModule](result)
  }

  test("DuplicateWildcard.01") {
    val input =
      """
        |def f(): #{ Edge(Int32, Int32), Path(Int32, Int32) } = #{
        |    Path(x, y) :- Edge(x, _z), Edge(_z, y).
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[NameError.DuplicateWildcard](result)
  }

  test("DuplicateWildcard.02") {
    val input =
      """
        |def f(): #{ Edge(Int32, Int32), Node(Int32) } = #{
        |    Node(x) :- Edge(x, _), Edge(_z, _z).
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[NameError.DuplicateWildcard](result)
  }

  test("DuplicateWildcard.03") {
    val input =
      """
        |def f(db: #{ Edge(Int32, Int32) }): Vector[Int32] =
        |    query db select x from Edge(x, _z), Edge(_z, _)
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[NameError.DuplicateWildcard](result)
  }

}
