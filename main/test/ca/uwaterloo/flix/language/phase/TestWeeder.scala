/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.language.errors.{ParseError, WeederError}
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

class TestWeeder extends AnyFunSuite with TestUtils {

  test("DuplicateAnnotation.01") {
    val input =
      """@Test @Test
        |def f(): Unit = ()
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateAnnotation](result)
  }

  test("DuplicateAnnotation.02") {
    val input =
      """
        |def f(): Int32 = {
        |  @Tailrec @Tailrec
        |  def g(i) = if (i <= 0) 0 else g(i - 1);
        |  g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateAnnotation](result)
  }

  test("DuplicateAnnotation.03") {
    val input =
      """@MaxEffVars(12) @MaxEffVars(16)
        |def f(): Unit = ()
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateAnnotation](result)
  }

  test("DuplicateFormalParam.01") {
    val input = "def f(x: Int32, x: Int32): Int32 = 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateFormalParam.02") {
    val input = "def f(x: Int32, y: Int32, x: Int32): Int32 = 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateFormalParam.03") {
    val input = "def f(x: Bool, x: Int32, x: Str): Int32 = 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateFormalParam.04") {
    val input = "def f(): (Int32, Int32) -> Int32 = (x, x) -> x"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateFormalParam.05") {
    val input = "def f(): (Int32, Int32, Int32) -> Int32 = (x, y, x) -> x"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateFormalParam.06") {
    val input = "def f(_x: Int32, _x: Int32): Int32 = 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateFormalParam.07") {
    val input = "def f(): (Int32, Int32) -> Int32 = (_x, _x) -> 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateFormalParam](result)
  }

  test("DuplicateStructField.01") {
    val input =
      """struct Person[r] {
         name: String,
         name: String
      }
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateStructField](result)
  }

  test("DuplicateStructField.02") {
    val input =
      """struct Person[r] {
         name: String,
         age: Int32,
         name: String
      }
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateStructField](result)
  }

  test("DuplicateStructField.03") {
    val input =
      """struct Person[r] {
         name: String,
         age: Int32,
         name: String,
         age: Int32
      }
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateStructField](result)
  }

  test("DuplicateStructField.04") {
    val input =
      """struct Person[r] {
         name: String,
         age: Int32,
         age: Int32,
         height: Int32
      }
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateStructField](result)
  }

  test("DuplicateTypeParam.01") {
    val input = "def f[a: Type, a: Type](x: a): a = x"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.02") {
    val input =
      """enum E[a, a] {
        |    case E(a)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.03") {
    val input =
      """enum E[a: Type, b: Type, a: Type] {
        |    case E(a, b)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.04") {
    val input =
      """struct S[a, a, r] {
        |    x: a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.05") {
    val input = "type alias T[a, a] = a"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.06") {
    val input =
      """eff E[a, a] {
        |    def op(x: a): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.07") {
    val input =
      """trait T[a] {
        |    pub def f[b: Type, b: Type](x: b): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("DuplicateTypeParam.08") {
    val input =
      """enum E[_a, _a] {
        |    case E1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.DuplicateTypeParam](result)
  }

  test("EmptyForFragment.01") {
    val input =
      """
        |def f(): List[Int32] = foreach () 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyForFragment](result)
  }

  test("EmptyForFragment.02") {
    val input =
      """
        |def f(): List[Int32] = foreach () yield 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyForFragment](result)
  }

  test("EmptyForFragment.03") {
    val input =
      """
        |def f(): List[Int32] = forM () yield 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyForFragment](result)
  }

  test("EmptyForFragment.04") {
    val input =
      """
        |def f(): List[Int32] = forA () yield 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyForFragment](result)
  }

  test("EmptyInterpolatedExpression.01") {
    val input = "def f(): String = \"${}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.02") {
    val input = "def f(): String = \"abc${}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.03") {
    val input = "def f(): String = \"${}xyz\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.04") {
    val input = "def f(): String = \"abc${}xyz\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.05") {
    val input = "def f(): String = \"${}${}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.06") {
    val input = """def f(): String = "${"${}"}" """
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.07") {
    val input = "def f(x: String): String = \"${x}${}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.08") {
    val input = "def f(x: String): String = \"${}${x}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.09") {
    val input = "def f(x: String, y: String): String = \"${x}${}${y}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyInterpolatedExpression.10") {
    val input = "def f(y: String): String = \"${}abc${y}\""
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyInterpolatedExpression](result)
  }

  test("EmptyRecordExtensionPattern.01") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { | r } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyRecordExtensionPattern](result)
  }

  test("EmptyRecordExtensionPattern.02") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { | _ } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyRecordExtensionPattern](result)
  }

  test("EmptyRecordExtensionPattern.03") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { | { | _ } } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyRecordExtensionPattern](result)
  }

  test("IllegalAnnotation.01") {
    val input =
      """
        |def f(): Int32 = {
        | @Test
        | def g(i) = if (i <= 0) 0 else g(i - 1);
        | g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.02") {
    val input =
      """
        |def f(): Int32 = {
        |   @Test @Tailrec
        |   def g(i) = if (i <= 0) 0 else g(i - 1);
        |   g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.03") {
    val input =
      """
        |def f(): Int32 = {
        | @Skip @Tailrec
        | def g(i) = if (i <= 0) 0 else g(i - 1);
        | g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.04") {
    val input =
      """
        |@Lazy
        |mod A {}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.LocalDef.01") {
    // @Deprecated on local def should be illegal
    val input =
      """
        |def f(): Int32 = {
        |    @Deprecated
        |    def g(i) = if (i <= 0) 0 else g(i - 1);
        |    g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.LocalDef.02") {
    // @Lazy on local def should be illegal
    val input =
      """
        |def f(): Int32 = {
        |    @Lazy
        |    def g(i) = if (i <= 0) 0 else g(i - 1);
        |    g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.LocalDef.03") {
    // @NoSubEff on local def should be illegal
    val input =
      """
        |def f(): Int32 = {
        |    @NoSubEff
        |    def g(i) = if (i <= 0) 0 else g(i - 1);
        |    g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalAnnotation.LocalDef.04") {
    // @MaxEffVars on local def should be illegal
    val input =
      """
        |def f(): Int32 = {
        |    @MaxEffVars(16)
        |    def g(i) = if (i <= 0) 0 else g(i - 1);
        |    g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalAnnotation](result)
  }

  test("IllegalArgumentLabel.01") {
    val input =
      """
        |def f(x: Bool): Bool = { let _r = g(⊕ = x); x }
        |def g(x: a): a = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalArgumentLabel](result)
  }

  test("IllegalArgumentLabel.02") {
    val input =
      """
        |def f(x: Bool): Bool = { let _r = g(Foo = x); x }
        |def g(x: a): a = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalArgumentLabel](result)
  }

  test("IllegalArgumentLabel.03") {
    val input =
      """
        |def f(x: Bool): Bool = { let _r = g(A.B.x = x); x }
        |def g(x: a): a = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalArgumentLabel](result)
  }

  test("IllegalArgumentLabel.04") {
    val input =
      """
        |def f(x: Bool): Bool = { let _r = g((+++) = x); x }
        |def g(x: a): a = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalArgumentLabel](result)
  }

  test("IllegalEnum.01") {
    val input =
      """
        |enum Foo()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("IllegalEqualityConstraint.01") {
    val input =
      """
        |def f(): String where Int32 ~ Int32 = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEqualityConstraint](result)
  }

  test("IllegalEqualityConstraint.02") {
    val input =
      """
        |def f(): String where Int32 ~ Elem[a] = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEqualityConstraint](result)
  }

  test("IllegalEqualityConstraint.03") {
    val input =
      """
        |def f(): String where Int32 ~ Int64 = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEqualityConstraint](result)
  }

  test("IllegalEscapeSequence.Char.01") {
    val input =
      """
        |def f(): Char = '\Q'
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEscapeSequence](result)
  }

  test("IllegalEscapeSequence.Interpolation.01") {
    val input =
      """
        |def f(): String = "${25}\Q"
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEscapeSequence](result)
  }

  test("IllegalEscapeSequence.Pattern.Char.01") {
    val input =
      """
        |def f(x: Char): Bool = match x {
        |  case '\Q' => true
        |  case _ => false
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEscapeSequence](result)
  }

  test("IllegalEscapeSequence.Pattern.String.01") {
    val input =
      """
        |def f(x: String): Bool = match x {
        |  case "\Q" => true
        |  case _ => false
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEscapeSequence](result)
  }

  test("IllegalEscapeSequence.String.01") {
    val input =
      """
        |def f(): String = "\Q"
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEscapeSequence](result)
  }

  test("IllegalExtMatchRule.01") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) { }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("IllegalExtPattern.01") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case 1 => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.02") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case A.B(2) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.03") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case A((1, 2)) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.04") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case A(B(1)) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.05") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case A(1) => 1
        |    case A(1) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.06") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case A(1) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.07") {
    val input =
      """
        |def f(): Int32 = ematch xvar A(1) {
        |    case A(1) => 1
        |    case A(1) => 1
        |    case A(1) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.08") {
    val input =
      """
        |def f(): Bool = ematch xvar ABC() {
        |    case ABC(()) => false
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalExtPattern.09") {
    val input =
      """
        |def f(): Bool = ematch xvar ABC((), ()) {
        |    case ABC((), ()) => false
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalExtPattern](result)
  }

  test("IllegalFixedAtom.01") {
    val input =
      """def f(): Unit =
        |    let _p = #{
        |        R(x) :- A(x), not fix B(x).
        |    };
        |    ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[WeederError.IllegalFixedAtom](result)
  }

  test("IllegalForAFragment.01") {
    val input =
      """
        |def f(): List[Int32] =
        | forA (x = 11) yield x
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForAFragment](result)
  }

  test("IllegalForAFragment.02") {
    val input =
      """
        |def f(ys: List[Int32]): List[Int32] =
        | forA (x = 2; y <- ys) yield y
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForAFragment](result)
  }

  test("IllegalForAFragment.03") {
    val input =
      """
        |def f(ys: List[Int32]): List[Int32] =
        | forA (y <- ys; if y > 2) yield y
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForAFragment](result)
  }

  test("IllegalForFragment.01") {
    val input =
      """
        |def f(x: Int32): List[Int32] =
        | foreach (if x > 0) yield 1
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.02") {
    val input =
      """
        |def f(x: Int32, ys: List[Int32]): List[Int32] =
        | foreach (if x > 0; y <- ys) yield y
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.03") {
    val input =
      """
        |def f(x: Int32): List[Int32] =
        | foreach (if x > 0) println(x)
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.04") {
    val input =
      """
        |def f(x: Int32, ys: List[Int32]): List[Int32] =
        | foreach (if x > 0; y <- ys) println(y)
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.05") {
    val input =
      """
        |def f(x: Int32): List[Int32] =
        | forM (if x > 0) yield x
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.06") {
    val input =
      """
        |def f(x: Int32, ys: List[Int32]): List[Int32] =
        | forM (if x > 0; y <- ys) yield y
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.07") {
    val input =
      """
        |def f(x: Int32): List[Int32] =
        | foreach (x = 10) yield 1
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.08") {
    val input =
      """
        |def f(): List[Int32] =
        | foreach (y = 10) yield y
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.09") {
    val input =
      """
        |def f(x: Int32): List[Int32] =
        | foreach (a = 2; if x > 0) println(x)
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.10") {
    val input =
      """
        |def f(ys: List[Int32]): List[Int32] =
        | foreach (x = 1; y <- ys) println(y)
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.11") {
    val input =
      """
        |def f(): List[Int32] =
        | forM (x = 11) yield x
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.12") {
    val input =
      """
        |def f(ys: List[Int32]): List[Int32] =
        | forM (x = 2; y <- ys) yield y
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalForFragment](result)
  }

  test("IllegalForFragment.13") {
    val input =
      """
        |def f(x: Int32): List[Int32] =
        | foreach () yield 1
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyForFragment](result)
  }

  test("IllegalFormalParamAscription.01") {
    val input =
      """
        |def f(): String =
        |    run ??? with handler Fail {
        |        def fail(x: String) = "hello"
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalFormalParamAscription](result)
  }

  test("IllegalFormalParamAscription.02") {
    val input =
      """
        |def f(): String =
        |    run ??? with handler Fail {
        |        def fail(x: a) = "hello"
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalFormalParamAscription](result)
  }

  test("IllegalFormalParamAscription.03") {
    val input =
      """
        |def f(): String =
        |    run ??? with handler Fail {
        |        def fail(_: Int32) = "hello"
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalFormalParamAscription](result)
  }

  test("IllegalLatticeProvenance.01") {
    val input =
      """
        |def main(): Unit  =
        |    let p = #{
        |        A(x; y) :- B(x, y).
        |    };
        |    let _ = pquery p select A(1; 2) with { B };
        |    ()
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[WeederError.IllegalLatticeProvenance](result)
  }

  test("IllegalLatticeProvenance.02") {
    val input =
      """
        |def main(): Unit  =
        |    let p = #{
        |        A(x; y) :- B(x, y).
        |    };
        |    let _ = pquery p select A("hello"; 2) with { B };
        |    ()
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[WeederError.IllegalLatticeProvenance](result)
  }

  test("IllegalLatticeProvenance.03") {
    val input =
      """
        |def main(): Unit  =
        |    let p = #{ };
        |    let _ = pquery p select A("hello"; 2) with { B };
        |    ()
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[WeederError.IllegalLatticeProvenance](result)
  }

  test("IllegalModifier.01") {
    val input =
      """
        |sealed enum A
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalModifier](result)
  }

  test("IllegalModifier.02") {
    val input =
      """
        |mut enum A
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalModifier](result)
  }

  test("IllegalModifier.03") {
    val input =
      """
        |sealed enum A
        |
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalModifier](result)
  }

  test("IllegalModifier.04") {
    val input =
      """pub instance Sub[String] {
        |    pub def sub(x: String, y: String): String = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalModifier](result)
  }

  test("IllegalModifier.05") {
    val input =
      """instance Sub[String] {
        |    pub redef sub(x: String, y: String): String = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalModifier](result)
  }

  test("IllegalNullPattern.01") {
    val input =
      s"""
         |def f(): Int32 = match null {
         |    case null => 123
         |    case _    => 456
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNullPattern](result)
  }

  test("IllegalNullPattern.02") {
    val input =
      s"""
         |def f(): Int32 = match null {
         |    case _    => 456
         |    case null => 123
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNullPattern](result)
  }

  test("IllegalNullPattern.03") {
    val input =
      s"""
         |def f(): Int32 = match 0 {
         |    case null => 123
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNullPattern](result)
  }

  test("IllegalNullPattern.04") {
    val input =
      s"""
         |def f(): Int32 = match 0 {
         |    case { null | null } => 123
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNullPattern](result)
  }

  test("IllegalBigDecimalPattern.01") {
    val input =
      s"""
         |def f(): Int32 = match 123.456ff {
         |    case 123.456ff => 123
         |    case _         => 456
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalBigDecimalPattern](result)
  }

  test("IllegalBigDecimalPattern.02") {
    val input =
      s"""
         |def f(): Int32 = match 0.0ff {
         |    case _         => 456
         |    case 123.456ff => 123
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalBigDecimalPattern](result)
  }

  test("IllegalBigDecimalPattern.03") {
    val input =
      s"""
         |def f(): Int32 = match 0 {
         |    case 123.456ff => 123
         |}
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalBigDecimalPattern](result)
  }

  test("IllegalNonPublicSignature.01") {
    val input =
      """
        |trait C[a] {
        |    def f(): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNonPublicSignature](result)
  }

  test("IllegalNonPublicSignature.02") {
    val input =
      """
        |instance C[Int32] {
        |    def f(): Int32 = 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNonPublicSignature](result)
  }

  test("IllegalNonPublicSignature.03") {
    val input =
      """
        |instance C[Int32] {
        |    pub def f(): Int32 = 1
        |    def g(): Int32 = 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNonPublicSignature](result)
  }

  test("IllegalQualifiedExtPattern.01") {
    val input =
      """
        |def f(): Int32 = ematch xvar B(1) {
        |    case A.B(_) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedExtPattern](result)
  }

  test("IllegalQualifiedExtPattern.02") {
    val input =
      """
        |def f(): Int32 = ematch xvar B(1) {
        |    case A.B.C(_) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedExtPattern](result)
  }

  test("IllegalQualifiedExtPattern.03") {
    val input =
      """
        |def f(): Int32 = ematch xvar B(1) {
        |    case A.B(_) => 1
        |    case A.B.C(_) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedExtPattern](result)
  }

  test("IllegalQualifiedExtPattern.04") {
    val input =
      """
        |def f(): Int32 = ematch xvar B(1) {
        |    case A(_) => 1
        |    case A.B(_) => 1
        |    case A.B.C(_) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedExtPattern](result)
  }

  test("IllegalQualifiedExtPattern.05") {
    val input =
      """
        |def f(): Int32 = ematch xvar B(1) {
        |    case A(_) => 1
        |    case B(_) => 1
        |    case A.B(_) => 1
        |    case A.B.C(_) => 1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedExtPattern](result)
  }

  test("IllegalQualifiedName.TryCatch.01") {
    val input =
      """
        |def f(): Int32 =
        |    try 1 catch {
        |        case ex: java.lang.Exception => 0
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedName](result)
  }

  test("IllegalQualifiedName.TryCatch.02") {
    val input =
      """
        |def f(): Int32 =
        |    try 1 catch {
        |        case ex: java.io.IOException => 0
        |    }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedName](result)
  }

  test("IllegalQualifiedName.InvokeConstructor.01") {
    val input =
      """
        |def f(): Unit \ IO = discard new java.lang.Object()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedName](result)
  }

  test("IllegalQualifiedName.InvokeConstructor.02") {
    val input =
      """
        |def f(): Unit \ IO = discard new java.lang.String("hello")
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalQualifiedName](result)
  }

  test("IllegalRecordExtensionPattern.01") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { x | (1, 2, 3) } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordExtensionPattern](result)
  }

  test("IllegalRecordExtensionPattern.02") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { x | { y | r } } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordExtensionPattern](result)
  }

  test("IllegalRecordExtensionPattern.03") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { x | { r = 1 } } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordExtensionPattern](result)
  }

  test("IllegalRecordExtensionPattern.04") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { x | null } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordExtensionPattern](result)
  }

  test("IllegalRecordExtensionPattern.05") {
    val input =
      """
        |def f(): Int32 = match { x = 1 } {
        |    case { x = { x = 2 | { } } } => 42
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordExtensionPattern](result)
  }

  test("IllegalRecordOperation.01") {
    val input =
      """
        |def f(): Int32 =
        |    let _ = { +x = 2 };
        |    2
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordOperation](result)
  }

  test("IllegalRecordOperation.02") {
    val input =
      """
        |def f(): Int32 =
        |    let _ = { -x };
        |    2
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordOperation](result)
  }

  test("IllegalRecordOperation.03") {
    val input =
      """
        |def f(): Int32 =
        |    let _ = { x = 3, +x = 4 };
        |    2
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalRecordOperation](result)
  }

  test("UnexpectedBinaryTypeOperator.01") {
    val input =
      """
        |def f(): A[true not false] = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnexpectedBinaryTypeOperator](result)
  }

  test("UnexpectedSelectChannelRuleFunctionCall.01") {
    val input =
      """
        |def f(): Int32 = select {
        |    case x <- NotChannel.NotRecv(a) => ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnexpectedSelectChannelRuleFunction](result)
  }

  test("IllegalTraitConstraintParameter.01") {
    val input =
      """
        |trait C[a] with D[Int32]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalTraitConstraintParameter](result)
  }

  test("IllegalTraitConstraintParameter.02") {
    val input =
      """
        |instance C[a] with D[Some[a]]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalTraitConstraintParameter](result)
  }

  test("IllegalTraitConstraintParameter.03") {
    val input =
      """
        |instance C[a] with C[C[C[String]]]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalTraitConstraintParameter](result)
  }

  test("IllegalTraitParamNumber.01") {
    val input =
      """
        |trait A[a, b] {
        | def f(x: a): a
        |}
        |def main(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalNumberOfTraitParameters](result)
  }

  test("IllegalInlineAndDontInlineAnnotation.01") {
    val input =
      """
        |@Inline @DontInline
        |def f(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.InlineAndDontInline](result)
  }

  test("IllegalInlineAndDontInlineAnnotation.02") {
    val input =
      """
        |@DontInline @Inline
        |def f(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.InlineAndDontInline](result)
  }

  test("MalformedInt16.01") {
    val input = "def f(): Int16 = -100000i16"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt16.02") {
    val input = "def f(): Int16 = 100000i16"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt32.01") {
    val input = "def f(): Int32 = -10000000000i32"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt32.02") {
    val input = "def f(): Int32 = 10000000000i32"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt32.03") {
    // The argument of an annotation is an Int32.
    val input =
      """@MaxEffVars(10000000000)
        |def f(): Unit = ()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt64.01") {
    val input = "def f(): Int64 = -100000000000000000000i64"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt64.02") {
    val input = "def f(): Int64 = 100000000000000000000i64"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt8.01") {
    val input = "def f(): Int8 = -1000i8"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedInt8.02") {
    val input = "def f(): Int8 = 1000i8"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedInt](result)
  }

  test("MalformedFloat.Float32.01") {
    val input = "def f(): Float32 = 1e9999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999f32"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedFloat](result)
  }

  test("MalformedFloat.Float32.02") {
    val input = "def f(): Float32 = -1e9999999999999999999f32"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedFloat](result)
  }

  test("MalformedFloat.Float64.01") {
    val input = "def f(): Float64 = 1e9999999999999999999f64"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedFloat](result)
  }

  test("MalformedFloat.Float64.02") {
    val input = "def f(): Float64 = -1e9999999999999999999f64"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedFloat](result)
  }

  test("MalformedRegex.01") {
    val input =
      """
        |def f(): Regex = regex"[a-*"
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedRegex](result)
  }

  test("MalformedRegex.02") {
    val input =
      """
        |def f(): Regex = regex"a{}"
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedRegex](result)
  }

  test("MalformedRegex.03") {
    val input =
      """
        |def f(): Regex = regex"a{-1}"
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedRegex](result)
  }

  test("MalformedRegex.04") {
    val input =
      """
        |def f(): Regex = regex"\\p{InvalidGroupName}*"
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedRegex](result)
  }

  test("MismatchedKindAnnotations.01") {
    val input =
      """
        |enum E[a, b: Bool] {
        |    case E1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MismatchedKindAnnotations](result)
  }

  test("MismatchedKindAnnotations.02") {
    val input =
      """
        |type alias T[a, b: Bool] = Int32
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MismatchedKindAnnotations](result)
  }

  test("MismatchedKindAnnotations.03") {
    val input =
      """
        |enum T[a, b: Bool](Int32)
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MismatchedKindAnnotations](result)
  }

  test("MissingAnnotationArgument.01") {
    val input =
      """@MaxEffVars
        |def f(): Unit = ()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingAnnotationArgument](result)
  }

  test("MissingAnnotationArgument.02") {
    val input =
      """
        |trait T[a] {
        |    @MaxEffVars
        |    pub def f(x: a): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingAnnotationArgument](result)
  }

  test("MissingArgumentList.01") {
    val input =
      """
        |struct Person[r] {
        |    name: String,
        |    age: Int32
        |}
        |
        |def f(): Person[r] = new Per
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingArgumentList](result)
  }

  test("MissingArgumentList.02") {
    val input =
      """
        |struct Person[r] {
        |    name: String,
        |    age: Int32
        |}
        |
        |def f(): Person[r] = new Person
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingArgumentList](result)
  }

  test("MissingFormalParamAscription.01") {
    val input =
      """
        |def f(x): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingTypeAscription](result)
  }

  test("MissingFormalParamAscription.02") {
    val input =
      """
        |def f(x: Int32, y): Int32 = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingTypeAscription](result)
  }

  test("MissingFormalParamAscription.03") {
    val input =
      """
        |instance A[Int32] {
        |    pub def f(x): Int32 = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingTypeAscription](result)
  }

  test("MissingTypeParamKind.01") {
    val input =
      """
        |def f[a](x: a): a = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingKindAscription](result)
  }

  test("MissingTypeParamKind.02") {
    val input =
      """
        |trait C[a] {
        |    def f[b](x: b): a = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingKindAscription](result)
  }

  test("MissingTypeParamKind.03") {
    val input =
      """
        |trait A[a: Type] {
        |    pub def f[a](x: a): Int32 = ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MissingKindAscription](result)
  }

  test("MixedOperators.01") {
    val input =
      """
        |def f(): Int32 = 1 ⊕ 2 ⊗ 3
        |def ⊕(x: Int32, y: Int32): Int32 = x
        |def ⊗(x: Int32, y: Int32): Int32 = y
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MixedOperators](result)
  }

  test("MixedOperators.02") {
    val input =
      """
        |def f(): Int32 = 2 * 3 `A.⊕` 4
        |mod A {
        |    pub def ⊕(x: Int32, y: Int32): Int32 = x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MixedOperators](result)
  }

  test("MixedOperators.03") {
    val input =
      """
        |def f(): Int32 = 1 ⊕ 2 `A.⊕` 3
        |def ⊕(x: Int32, y: Int32): Int32 = x
        |mod A {
        |    pub def ⊕(x: Int32, y: Int32): Int32 = x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MixedOperators](result)
  }

  test("MixedOperators.04") {
    val input =
      """
        |def f(): Int32 = 1 `add` 2 `sub` 3
        |def add(x: Int32, y: Int32): Int32 = x
        |def sub(x: Int32, y: Int32): Int32 = y
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MixedOperators](result)
  }

  test("MixedOperators.05") {
    val input =
      """
        |def f(): Int32 = 1 +++ 2 ⊕ 3
        |def +++(x: Int32, y: Int32): Int32 = x
        |def ⊕(x: Int32, y: Int32): Int32 = y
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MixedOperators](result)
  }

  test("MixedOperators.06") {
    val input =
      """
        |def f(): Int32 = 2 * 3 +++ 4
        |def +++(x: Int32, y: Int32): Int32 = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MixedOperators](result)
  }

  test("NonLinearPattern.01") {
    val input =
      """def f(): Bool = match (21, 42) {
        |  case (x, x) => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.02") {
    val input =
      """def f(): Bool = match (21, 42, 84) {
        |  case (x, x, x) => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.03") {
    val input =
      """def f(): Bool = match (1, (2, (3, 4))) {
        |  case (x, (y, (z, x))) => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.04") {
    val input =
      """def f(): Bool = match { a = 1, b = 1 } {
        |  case { a = x, b = x } => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.05") {
    val input =
      """def f(): Bool = match { a = { b = 1 }, b = 1 } {
        |  case { a = { b = x }, b = x } => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.06") {
    val input =
      """def f(): Bool = match { x = 1, x = false } {
        |  case { x, x } => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.07") {
    val input =
      """def f(): Bool = match { x = 1, y = false } {
        |  case { x = x, y = x } => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.08") {
    val input =
      """def f(): Bool = match { x = 1, y = false } {
        |  case { x , y = x } => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.09") {
    val input =
      """def f(): Bool = match { x = 1, y = false } {
        |  case { y = x, x } => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonLinearPattern.10") {
    val input =
      """def f(): Bool = ematch xvar A(1) {
        |    case A(x, x) => true
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonLinearPattern](result)
  }

  test("NonUnaryAssocType.01") {
    val input =
      """
        |trait C[a] {
        |    type T[a, b]: Type
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonUnaryAssocType](result)
  }

  test("NonUnaryAssocType.02") {
    val input =
      """
        |instance C[Int32] {
        |    type T[Int32, b] = Int32
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonUnaryAssocType](result)
  }

  test("NonUnaryAssocType.03") {
    val input =
      """
        |instance A[a] {
        |    type S[b, c, d] = Int32
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NonUnaryAssocType](result)
  }

  test("RedundantEscape.01") {
    val input =
      """
        |def $run(): Int32 = 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("RedundantEscape.02") {
    val input =
      """
        |def foo($x: Int32): Int32 = $x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.RedundantEscape](result)
  }

  test("RedundantEscape.03") {
    val input =
      """
        |import java.lang.Object
        |def foo(o: Object): String \ IO = o.$toString()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.RedundantEscape](result)
  }

  test("UndefinedAnnotation.01") {
    val input =
      """@abc
        |def foo(x: Int32): Int32 = 42
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedAnnotation](result)
  }

  test("UndefinedAnnotation.02") {
    val input =
      """@foobarbaz
        |def foo(x: Int32): Int32 = 42
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedAnnotation](result)
  }

  test("UndefinedAnnotation.03") {
    val input =
      """@Tests
        |def foo(x: Int32): Int32 = 42
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedAnnotation](result)
  }

  test("UndefinedAnnotation.04") {
    // An undefined annotation with an argument is reported as undefined.
    val input =
      """@MaxEffectVars(16)
        |def foo(x: Int32): Int32 = 42
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedAnnotation](result)
  }

  test("UndefinedIntrinsic.01") {
    val input =
      """
        |def f(): Unit = %%NOT_A_VALID_INTRINSIC%%()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedIntrinsic](result)
  }

  test("UndefinedIntrinsic.02") {
    val input =
      """
        |def f(): Unit = %%BOOLNOT%%()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedIntrinsic](result)
  }

  test("UndefinedIntrinsic.03") {
    val input =
      """
        |def f(): Unit = %%ARRAY_NEW%%(%%ARRAYNEW%%())
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UndefinedIntrinsic](result)
  }

  test("UnexpectedAnnotationArgument.01") {
    val input =
      """@Test(16)
        |def f(): Unit = ()
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnexpectedAnnotationArgument](result)
  }

  test("UnexpectedAnnotationArgument.02") {
    val input =
      """
        |def f(): Int32 = {
        |    @Tailrec(16)
        |    def g(i) = if (i <= 0) 0 else g(i - 1);
        |    g(10)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnexpectedAnnotationArgument](result)
  }

  // Testing that the casing of 'foo' and 'Foo' should match
  test("IllegalUse.Alias.01") {
    val input =
      """
        |mod M {
        |    def foo(): Int32 = ???
        |}
        |
        |mod N {
        |    use M.{foo => Foo}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalUse](result)
  }

  test("IllegalUse.Alias.02") {
    val input =
      """
        |mod M {
        |    enum Enum1
        |    def foo(): Int32 = ???
        |}
        |
        |mod N {
        |    use M.{Enum1 => enum1}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalUse](result)
  }

  test("IllegalUse.Alias.03") {
    val input =
      """
        |mod N {
        |    use M.{E => e}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalUse](result)
  }

  test("IllegalUse.Alias.04") {
    val input =
      """
        |mod B {
        |    use M.{e => A}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalUse](result)
  }

  test("UnqualifiedUse.01") {
    val input =
      """
        |use g
        |
        |def f(): String = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnqualifiedUse](result)
  }

  test("UnqualifiedUse.02") {
    val input =
      """
        |def f(): String = {
        |  use g;
        |  ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnqualifiedUse](result)
  }

  test("UnqualifiedUse.03") {
    val input =
      """
        |def f(): String = {
        |  def g() = {
        |      use g;
        |      ???
        |  };
        |  ???
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.UnqualifiedUse](result)
  }

  test("MalformedChar.Char.01") {
    val input =
      """
        |def f(): Char = 'ab'
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedChar](result)
  }

  test("MalformedChar.Char.02") {
    val input =
      """
        |def f(): Char = ''
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedChar](result)
  }

  test("MalformedChar.Pattern.Char.01") {
    val input =
      """
        |def f(x: Char): Bool = match x {
        |  case 'ab' => true
        |  case _ => false
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedChar](result)
  }

  test("MalformedUnicodeEscapeSequence.Char.01") {
    val input =
      """
        |def f(): Char = 'BSuINVALID'
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Char.02") {
    val input =
      """
        |def f(): Char = 'BSu000'
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Char.03") {
    // A sign is not a hexadecimal digit.
    val input =
      """
        |def f(): Char = 'BSu+041'
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Char.04") {
    // A fullwidth digit (U+FF11) is not a hexadecimal digit.
    val input =
      """
        |def f(): Char = 'BSu004FW'
        |""".stripMargin.replace("BS", "\\").replace("FW", "\uFF11")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Interpolation.01") {
    val input =
      """
        |def f(): String = "${25}BSuINVALID"
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Interpolation.02") {
    val input =
      """
        |def f(): String = "${25}BSu000"
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Pattern.Char.01") {
    val input =
      """
        |def f(x: Char): Bool = match x {
        |  case 'BSuINVALID' => true
        |  case _ => false
        |}
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Pattern.Char.02") {
    val input =
      """
        |def f(x: Char): Bool = match x {
        |  case 'BSu000' => true
        |  case _ => false
        |}
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Pattern.String.01") {
    val input =
      """
        |def f(x: String): Bool = match x {
        |  case "BSuINVALID" => true
        |  case _ => false
        |}
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.Pattern.String.02") {
    val input =
      """
        |def f(x: String): Bool = match x {
        |  case "BSu000" => true
        |  case _ => false
        |}
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.String.01") {
    // In scala, unicode escapes are preprocessed,
    // and other escapes are not processed in triple-quoted strings.
    // So we use BS in the input and replace it with a real backslash afterward.
    val input =
      """
        |def f(): String = "BSuINVALID"
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MalformedUnicodeEscapeSequence.String.02") {
    val input =
      """
        |def f(): String = "BSu000"
        |""".stripMargin.replace("BS", "\\")
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.MalformedUnicodeEscapeSequence](result)
  }

  test("MissingCatchRules.01") {
    val input =
      """
        |def foo(): Bool =
        |    try { true } catch {}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingTypeParameter.Enum.01") {
    val input =
      """
        |enum E[]
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingTypeParameter.Struct.01") {
    val input =
      """
        |struct S[] { }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingTypeParameter.Trait.01") {
    val input =
      """
        |trait A[] {
        |    def f(x: a): a
        |}
        |def main(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingTypeParameter.TypeAlias.01") {
    val input =
      """
        |type alias T[] = Int32
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingUse.Top.01") {
    val input =
      """
        |use Foo.{}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingUse.Mod.01") {
    val input =
      """
        |mod M {
        |  use Foo.{}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingUse.Def.01") {
    val input =
      """
        |def foo(): String = {
        |  use Foo.{}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingImport.Top.01") {
    val input =
      """
        |import java.lang.{}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("MissingImport.Mod.01") {
    val input =
      """
        |mod M {
        |  import java.lang.{}
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("EmptyParPatterns.01") {
    val input =
      """
        |def f(): Int32 = par () yield 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("EmptyTypeParamList.01") {
    val input =
      """
        |def foo[](): Bool = ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.EmptyTypeParamList](result)
  }


  test("EmptyEnumCaseType.01") {
    val input =
      """
        |enum E {
        |    case C()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.NeedAtleastOne](result)
  }

  test("IllegalUnaryPlus.01") {
    val input =
      """
        |def main(): Unit = {
        |  let x = +("hello");
        |  ()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalUnaryPlus](result)
  }

  test("MissingPredicateArity.01") {
    val input =
      """
        |def f(x: Vector[Int32]): Unit = {
        |  let _ = inject x into A/x;
        |  ()
        |}
        |pub trait Foldable[t: Type -> Type] { pub def foldLeft(f: (b, a) -> b \ ef, s: b, t: t[a]): b \ ef }
        |instance Foldable[Vector] { pub def foldLeft(_f: (b, a) -> b \ ef, s: b, _t: Vector[a]): b \ ef = checked_ecast(s) }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[ParseError.UnexpectedToken](result)
    rejectError[WeederError.IllegalPredicateArity](result)
  }

  test("IllegalConstantPattern.LetMatch.01") {
    val input =
      """enum E {
        |  case A(Bool, Char, Int8)
        |}
        |
        |def f(e: E): Int8 = let E.A(true, 'a', i) = e; i
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalConstantPattern](result)
  }

  test("IllegalConstantPattern.LetMatch.02") {
    val input =
      """def f(e: (Int8, Int8)): Int8 = let (a,1i8) = e; a
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalConstantPattern](result)
  }

  test("IllegalConstantPattern.MatchLambda.01") {
    val input =
      """
        |enum Option[t] {
        |    case None,
        |    case Some(t)
        |}
        |
        |def f(): Option[Int32] -> Int32 = match None -> 42
        |
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalConstantPattern](result)
  }

  test("IllegalConstantPattern.ParYield.01") {
    val input =
      """
        |enum E {
        |    case E1
        |    case E2
        |}
        |
        |def f(): E = par (E.E1 <- if (true) E.E1 else E.E2) yield E.E1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalConstantPattern](result)
  }

  test("IllegalEffectfulVal.01") {
    val input = "val myVal: Int32 \\ IO = 1"
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalEffectfulVal](result)
  }

  test("IllegalEffectfulVal.02") {
    // An explicit `\ {}` is allowed: it just makes the implicit default (pure) explicit.
    val input = "val myVal: Int32 \\ {} = 1"
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("IllegalEffectfulVal.03") {
    val input = "val myVal: Int32 = 1"
    val result = check(input, Options.TestWithLibNix)
    rejectError[WeederError.IllegalEffectfulVal](result)
  }

  test("IllegalWildcardExpr.Let.01") {
    val input =
      s"""
         |def f(): Int32 =
         |    let _x = 123;
         |    _x
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalWildcardExpr.Lambda.01") {
    val input =
      s"""
         |def f(): Int32 =
         |    let f = _x -> _x;
         |    f(123)
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalWildcardExpr.Match.01") {
    val input =
      s"""
         |def f(): (Int32, Int32) =
         |    match (123, 456) {
         |        case (_x, _y) => (_x, _y)
         |    }
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalWildcardExpr.ExtMatch.01") {
    val input =
      s"""
         |def f(): Int32 =
         |    ematch xvar A(123) {
         |        case A(_x) => _x
         |    }
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalWildcardExpr.Select.01") {
    val input =
      raw"""
           |def f(rx: Receiver[Int32]): Int32 \ {Chan, NonDet} =
           |    select {
           |        case _x <- recv(rx) => _x
           |    }
           |
       """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalWildcardExpr.Wild.01") {
    val input =
      s"""
         |def f(): Int32 = _
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalWildcardExpr.Head.01") {
    val input =
      s"""
         |def f(): #{ A(Int32), B(Int32) } = #{
         |    A(_x) :- B(_x).
         |}
         |
       """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[WeederError.IllegalWildcardExpr](result)
  }

  test("IllegalLeadingUnderscore.Record.01") {
    val input =
      """
        |def f(): Int32 =
        |    let r = { _x = 123 };
        |    456
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.RecordType.01") {
    val input =
      """
        |def f(r: { _x = Int32 }): Int32 = 123
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.RecordSelect.01") {
    val input =
      """
        |def f(r: { x = Int32 }): Int32 = r#_x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.NamedArgument.01") {
    val input =
      """
        |def f(r: { x = Int32 }): Int32 = r#x
        |
        |def g(): Int32 = f(_x = 123)
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.StructField.01") {
    val input =
      """
        |struct S[r] {
        |    _f: Int32
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.StructGet.01") {
    val input =
      """
        |struct S[r] {
        |    f: Int32
        |}
        |
        |mod S {
        |    pub def g(s: S[r]): Int32 \ r = s->_f
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Def.01") {
    val input =
      """
        |def _f(): Int32 = 123
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Val.01") {
    val input =
      """
        |val _v: Int32 = 123
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Enum.01") {
    val input =
      """
        |enum _Color {
        |    case Red
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Case.01") {
    val input =
      """
        |enum Color {
        |    case _Red
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.RestrictableEnum.01") {
    val input =
      """
        |restrictable enum _Color[s] {
        |    case Red
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Struct.01") {
    val input =
      """
        |struct _S[r] { }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.TypeAlias.01") {
    val input =
      """
        |type alias _T = Int32
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Eff.01") {
    val input =
      """
        |eff _E {
        |    def op(): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Op.01") {
    val input =
      """
        |eff E {
        |    def _op(): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Trait.01") {
    val input =
      """
        |trait _T[a] {
        |    pub def f(x: a): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Sig.01") {
    val input =
      """
        |trait T[a] {
        |    pub def _f(x: a): a
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.AssocType.01") {
    val input =
      """
        |trait T[a] {
        |    type _E: Type
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.Mod.01") {
    val input =
      """
        |mod _M {
        |    pub def f(): Int32 = 123
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.UseAlias.01") {
    val input =
      """
        |use M.{f => _g}
        |
        |mod M {
        |    pub def f(): Int32 = 123
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

  test("IllegalLeadingUnderscore.ImportAlias.01") {
    val input =
      """
        |import java.lang.{Object => _Object}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[WeederError.IllegalLeadingUnderscore](result)
  }

}
