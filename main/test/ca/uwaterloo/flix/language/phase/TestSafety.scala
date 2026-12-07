/*
 * Copyright 2018 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.language.ast.shared.SecurityContext
import ca.uwaterloo.flix.language.errors.SafetyError
import ca.uwaterloo.flix.language.errors.SafetyError.{Forbidden, IllegalCatchType, IllegalMethodEffect, IllegalNegativelyBoundWildCard, IllegalNonPositivelyBoundVar, IllegalPatternInBodyAtom, IllegalRelationalUseOfLatticeVar, IllegalThrowType}
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

class TestSafety extends AnyFunSuite with TestUtils {

  val DefaultOptions: Options = Options.TestWithLibMin

  test("IllegalCatchType.01") {
    val input =
      """
        |import java.lang.Object
        |
        |pub def f(): String =
        |    try {
        |        "abc"
        |    } catch {
        |        case _s: Object => "fail"
        |    }
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[IllegalCatchType](result)
  }

  test("IllegalCatchType.02") {
    val input =
      """
        |import java.lang.Exception
        |import java.lang.String
        |
        |pub def f(): String =
        |    try {
        |        "abc"
        |    } catch {
        |        case _e1: Exception => "ok"
        |        case _e2: String => "not ok"
        |    }
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[IllegalCatchType](result)
  }

  test("IllegalThrowType.01") {
    val input =
      """
        |def f(): String \ IO = throw "hello"
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[IllegalThrowType](result)
  }

  test("IllegalThrowType.02") {
    val input =
      """
        |import java.io.IOException
        |
        |def f(): String \ IO = throw (throw new IOException())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[IllegalThrowType](result)
  }

  test("IllegalThrowType.03") {
    val input =
      """
        |import java.io.IOException
        |
        |pub def f(): String \ IO = throw Comparison.LessThan
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalThrowType](result)
  }

  test("UnexpectedBodyAtomPattern.01") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Option[Int32]) } = #{
        |    A(x) :- B(Some(x)).
        |}
        |pub enum Option[t] with Eq, Order { case None, case Some(t) }
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalPatternInBodyAtom](result)
  }

  test("UnexpectedBodyAtomPattern.02") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Option[Int32]) } = #{
        |    A(1) :- B(Some(2)).
        |}
        |pub enum Option[t] with Eq, Order { case None, case Some(t) }
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalPatternInBodyAtom](result)
  }

  test("UnexpectedBodyAtomPattern.03") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Option[Int32]) } = #{
        |    A(1) :- B(None).
        |}
        |pub enum Option[t] with Eq, Order { case None, case Some(t) }
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalPatternInBodyAtom](result)
  }

  test("UnexpectedBodyAtomPattern.04") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Unit), C(List[Int32]) } = #{
        |    A(x) :- B(()), C(x::_).
        |}
        |pub enum List[t] with Eq, Order { case Nil, case Cons(t, List[t]) }
    """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalPatternInBodyAtom](result)
  }

  test("NonPositivelyBoundVariable.01") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32) } = #{
        |    A(x) :- not B(x).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNonPositivelyBoundVar](result)
  }

  test("NonPositivelyBoundVariable.02") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32), R(Int32) } = solve #{
        |    R(x) :- not A(x), not B(x).
        |}
    """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNonPositivelyBoundVar](result)
  }

  test("NonPositivelyBoundVariable.03") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32), R(Int32) } = #{
        |    R(x) :- not A(x), B(12), if x > 5.
        |}
    """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNonPositivelyBoundVar](result)
  }

  test("NonPositivelyBoundVariable.04") {
    val input =
      """
        |def main(): Unit =
        |    let f = (x, y) -> Vector#{(x, y)};
        |    let _ = #{
        |        R(0, 0, 0, 0).
        |        A(1, 2).
        |        R(x, y, u, v) :- A(x, y), let (u, v) = f(u, v).
        |    };
        |    ()
    """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNonPositivelyBoundVar](result)
  }

  // TODO NS-REFACTOR find out if wildcard and wild variable are different
  test("NegativelyBoundWildVariable.01") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32), R(Int32) } = #{
        |    R(x) :- A(x), not B(_y).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNegativelyBoundWildCard](result)
  }


  // TODO NS-REFACTOR find out if wildcard and wild variable are different
  test("NegativelyBoundWildVariable.02") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32), R(Int32) } = solve #{
        |    R(1) :- not A(_x), not B(_y).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNegativelyBoundWildCard](result)
  }

  // TODO NS-REFACTOR find out if wildcard and wild variable are different
  test("NegativelyBoundWildVariable.03") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32), R(Int32) } = #{
        |    R(1) :- A(y), not A(_y), not B(y).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNegativelyBoundWildCard](result)
  }

  test("NegativelyBoundWildcard.01") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32) } = #{
        |    A(1) :- not B(_).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNegativelyBoundWildCard](result)
  }

  test("NegativelyBoundWildcard.02") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32) } = solve #{
        |    A(1) :- not B(_), A(_).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNegativelyBoundWildCard](result)
  }

  test("NegativelyBoundWildcard.03") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32) } = #{
        |    A(1) :- not B(z), A(z), not B(_).
        |}
      """.stripMargin
    val result = check(input, DefaultOptions)
    expectError[IllegalNegativelyBoundWildCard](result)
  }

  test("UseOfLatticeVariable.01") {
    val input =
      """
        |pub def f(): #{ A(Int32), B(Int32; Int32) } = #{
        |    A((x: Int32)) :- B(12; x).
        |}
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalRelationalUseOfLatticeVar](result)
  }

  test("UseOfLatticeVariable.02") {
    val input =
      """
        |pub def f(): #{A(Int32), B(Int32; Int32), C(Int32, Int32) } = #{
        |    A(x) :- B(x; l), C(x, l).
        |}
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalRelationalUseOfLatticeVar](result)
  }

  test("UseOfLatticeVariable.03") {
    val input =
      """
        |pub def f(): #{A(Int32; Int32), B(Int32; Int32), C(Int32, Int32) } = #{
        |    A(x; l) :- B(x; l), C(x, l).
        |}
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalRelationalUseOfLatticeVar](result)
  }

  test("UseOfLatticeVariable.04") {
    val input =
      """
        |pub def f(): #{A(Int32, Int32), B(Int32; Int32), C(Int32; Int32) } = #{
        |    A(12, l) :- B(12; l), fix C(12; l).
        |}
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalRelationalUseOfLatticeVar](result)
  }

  test("UseOfLatticeVariable.05") {
    val input =
      """
        |pub def f(): #{A(Int32), B(Int32, Int32), C(Int32; Int32) } = #{
        |    A(12) :- B(12, l), fix C(12; l).
        |}
        |instance LowerBound[Int32] { pub def minValue(): Int32 = 0 }
        |""".stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[IllegalRelationalUseOfLatticeVar](result)
  }

  test("TestInvalidThis.01") {
    val input =
      """
        |import java.lang.Runnable
        |
        |def f(): Runnable \ IO =
        |  new Runnable {
        |    def $run(): Unit = ()
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectMissingThisArg](result)
  }

  test("TestInvalidThis.02") {
    val input =
      """
        |import java.lang.Runnable
        |
        |def f(): Runnable \ IO =
        |  new Runnable {
        |    def $run(_this: Int32): Unit = ()
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectIllegalThisType](result)
  }

  test("TestUnimplementedMethod.01") {
    val input =
      """
        |import java.lang.Runnable
        |
        |def f(): Runnable \ IO = new Runnable {}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectMissingMethod](result)
  }

  test("TestUnimplementedMethod.02") {
    // A `protected abstract` method must be implemented (see issue #11415).
    val input =
      """
        |import dev.flix.test.TestClassWithProtectedMethods
        |
        |def f(): TestClassWithProtectedMethods \ IO =
        |  new TestClassWithProtectedMethods {
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectMissingMethod](result)
  }

  test("TestExtraMethod.01") {
    val input =
      """
        |import java.lang.Runnable
        |
        |def f(): Runnable \ IO =
        |  new Runnable {
        |    def $run(_this: Runnable): Unit = ()
        |    def anExtraMethod(_this: Runnable): Unit = ()
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectUndefinedMethod](result)
  }

  test("TestExtraMethod.02") {
    // Methods are matched by parameter type, not just by name and arity:
    // `compare` on a `Comparator[String]` takes two Strings, not two Int32s.
    val input =
      """
        |import java.util.Comparator
        |
        |def f(): Comparator[String] \ IO =
        |  new Comparator[String] {
        |    def compare(_this: Comparator[String], x: Int32, y: Int32): Int32 = x - y
        |  }
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)
    expectError[SafetyError.NewObjectUndefinedMethod](result)
  }

  test("TestExtraMethod.03") {
    // The type parameter of an *inherited* method is resolved through the extends chain:
    // TestGenericChildInterface[String] gives TestGenericInterface's T1 = String, so an
    // implementation taking an Int32 does not match.
    val input =
      """
        |import dev.flix.test.TestGenericChildInterface
        |
        |def f(): TestGenericChildInterface[String] \ IO =
        |  new TestGenericChildInterface[String] {
        |    def testMethod(_this: TestGenericChildInterface[String], x: Int32): Int32 = x
        |    def describe(_this: TestGenericChildInterface[String]): String = "child"
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectUndefinedMethod](result)
  }

  test("TestExtraMethod.04") {
    // Overloads are distinguished by parameter type: `append(char)` is implemented
    // with an Int32, so it matches neither `append` overload of that arity.
    val input =
      """
        |import java.lang.Appendable
        |import java.lang.CharSequence
        |
        |def f(): Appendable \ IO =
        |  new Appendable {
        |    def append(_this: Appendable, seq: CharSequence): Appendable = ???
        |    def append(_this: Appendable, x: Int32): Appendable = ???
        |    def append(_this: Appendable, seq: CharSequence, start: Int32, end: Int32): Appendable = ???
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectUndefinedMethod](result)
  }

  test("TestUnimplementedMethod.03") {
    // The inherited generic method `testMethod` is missing entirely.
    val input =
      """
        |import dev.flix.test.TestGenericChildInterface
        |
        |def f(): TestGenericChildInterface[String] \ IO =
        |  new TestGenericChildInterface[String] {
        |    def describe(_this: TestGenericChildInterface[String]): String = "child"
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectMissingMethod](result)
  }

  test("TestNonDefaultConstructor.01") {
    val input =
      """
        |import dev.flix.test.TestClassWithNonDefaultConstructor
        |
        |def f(): TestClassWithNonDefaultConstructor \ IO =
        |  new TestClassWithNonDefaultConstructor {
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectMissingPublicZeroArgConstructor](result)
  }

  test("TestNonPublicInterface.01") {
    val input =
      """
        |import dev.flix.test.TestNonPublicInterface
        |
        |def f(): TestNonPublicInterface \ IO =
        |  new TestNonPublicInterface {
        |  }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectNonPublicClass](result)
  }

  test("NewObjectConstructorMissingSuperCall.01") {
    val input =
      """
        |import java.lang.Thread
        |def f(): Thread \ IO =
        |    let name = "test";
        |    new Thread {
        |        def new(): Thread \ IO = ???
        |    }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectConstructorMissingSuperCall](result)
  }

  test("NewObjectConstructorMissingSuperCall.02") {
    val input =
      """
        |import java.lang.Thread
        |def f(): Thread \ IO =
        |    let name = "test";
        |    new Thread {
        |        def new(): Thread \ IO =
        |            let _ = "hello";
        |            let _ = "world";
        |            super(name)
        |    }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectConstructorMissingSuperCall](result)
  }

  test("NewObjectConstructorMissingSuperCall.04") {
    val input =
      """
        |import java.lang.Thread
        |def f(): Thread \ IO =
        |    let name = "test";
        |    new Thread {
        |        def new(): Thread \ IO =
        |            if (true) super(name) else super(name)
        |    }
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.NewObjectConstructorMissingSuperCall](result)
  }

  test("UnhandleableEffInRunWith.01") {
    val input =
      """
        |def f(): Unit =
        |    run println("Hello, World!") with handler IO {}
        |@Unhandleable
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.02") {
    val input =
      """
        |def f(): Unit =
        |    run g() with handler NonDet {}
        |
        |def g(): Unit \ NonDet = ???
        |@Unhandleable
        |pub eff NonDet
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.03") {
    val input =
      """
        |def f(): Unit =
        |    run g() with handler Chan {}
        |
        |def g(): Unit \ Chan = ???
        |@Unhandleable
        |pub eff Chan
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.04") {
    // The annotation, not the name of the effect, is what forbids the handler.
    val input =
      """
        |mod M {
        |    @Unhandleable
        |    pub eff E
        |
        |    pub def g(): Unit \ E = ???
        |}
        |
        |def f(): Unit =
        |    run M.g() with handler M.E {}
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.05") {
    val input =
      """
        |def f(): Unit =
        |    run () with handler Read {}
        |
        |@Unhandleable
        |pub eff Read[r: Region]
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.06") {
    val input =
      """
        |def f(): Unit =
        |    run () with handler Write {}
        |
        |@Unhandleable
        |pub eff Write[r: Region]
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.07") {
    // An effect without the annotation can be handled.
    val input =
      """
        |eff E
        |
        |def f(): Unit =
        |    run g() with handler E {}
        |
        |def g(): Unit \ E = ???
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("UnhandleableEffInRunWith.08") {
    // An unhandleable effect can declare operations, but still cannot be handled.
    val input =
      """
        |@Unhandleable
        |eff E {
        |    def op(): Unit
        |}
        |
        |def f(): Unit =
        |    run E.op() with handler E {
        |        def op(k) = k()
        |    }
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.UnhandleableEffInRunWith](result)
  }

  test("UnhandleableEffInRunWith.09") {
    // The operations of an unhandleable effect can be called.
    val input =
      """
        |@Unhandleable
        |eff E {
        |    def op(): Unit
        |}
        |
        |def f(): Unit \ E = E.op()
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("ImpossibleCast.01") {
    val input =
      """
        |def f(): Bool = unchecked_cast("true" as Bool)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.02") {
    val input =
      """
        |def f(): String = unchecked_cast(true as String)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.03") {
    val input =
      """
        |enum A(Bool)
        |def f(): A = unchecked_cast(true as A)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.04") {
    val input =
      """
        |enum A(Bool)
        |def f(): Bool = unchecked_cast(A.A(false) as Bool)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.05") {
    val input =
      """
        |enum A(Int32)
        |def f(): A = unchecked_cast(1 as A)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.06") {
    val input =
      """
        |enum A(Int32)
        |def f(): Int32 = unchecked_cast(A.A(1) as Int32)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.07") {
    val input =
      """
        |enum A(String)
        |def f(): A = unchecked_cast("a" as A)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.08") {
    val input =
      """
        |enum A(String)
        |def f(): String = unchecked_cast(A.A("a") as String)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.09") {
    val input =
      """
        |import java.lang.String
        |
        |def f(): String =
        |    unchecked_cast(('a', 'b', false) as String)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.10") {
    val input =
      """
        |struct A[r] {
        |    a: Bool
        |}
        |def f(): A[r] = unchecked_cast(true as A[r])
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.11") {
    val input =
      """
        |struct A[r] {
        |    a: Int32
        |}
        |def f(): A[r] = unchecked_cast(1 as A[r])
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("ImpossibleCast.12") {
    val input =
      """
        |struct A[r] {
        |    a: String
        |}
        |def f(): A[r] = unchecked_cast("a" as A[r])
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.ImpossibleUncheckedCast](result)
  }

  test("IllegalCastFromNonJava.01") {
    val input =
      """
        |import java.lang.Object
        |
        |def f(): Object =
        |    checked_cast(10i64)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastFromNonJava](result)
  }

  test("IllegalCastFromNonJava.02") {
    val input =
      """
        |import java.lang.Boolean
        |def f(): Boolean =
        |    checked_cast(true)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastFromNonJava](result)
  }

  test("IllegalCastFromNonJava.03") {
    val input =
      """
        |import java.lang.StringBuilder
        |def f(): StringBuilder =
        |    checked_cast(false)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastFromNonJava](result)
  }

  test("IllegalCastFromNonJava.04") {
    val input =
      """
        |import java.lang.{Boolean => JBoolean}
        |
        |enum Boolean(Bool)
        |def f(): JBoolean =
        |    checked_cast(Boolean.Boolean(true))
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastFromNonJava](result)
  }

  test("IllegalCastFromVar.01") {
    val input =
      """
        |def f(x: a): String = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastFromVar](result)
  }

  test("IllegalCastToVar.01") {
    val input =
      """
        |def f(): b =
        |    g("ABC")
        |
        |def g(x: String): a = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToVar](result)
  }

  test("IllegalCastToVar.02") {
    val input =
      """
        |def f(x: Int32): b =
        |    checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToVar](result)
  }

  test("IllegalCastToVar.03") {
    val input =
      """
        |def f(): Unit =
        |    let _ =
        |        if (true)
        |            checked_cast("abc")
        |        else
        |            checked_cast("def");
        |    ()
    """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToVar](result)
  }

  test("IllegalCheckedCast.01") {
    val input =
      """
        |import java.lang.Integer
        |
        |def f(x: String): Integer = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCast](result)
  }

  test("IllegalCheckedCast.02") {
    val input =
      """
        |import java.lang.Integer
        |import java.lang.StringBuilder
        |
        |def f(x: Integer): StringBuilder = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCast](result)
  }

  test("IllegalCheckedCast.03") {
    val input =
      """
        |import java.io.InputStream
        |import java.io.OutputStream
        |
        |def f(x: InputStream): OutputStream = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCast](result)
  }

  test("IllegalCheckedCast.04") {
    val input =
      """
        |import java.lang.Object
        |import java.util.ArrayList
        |import java.util.HashMap
        |
        |def f(x: ArrayList[Object]): HashMap[Object, Object] = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCast](result)
  }

  test("IllegalCheckedCast.05") {
    val input =
      """
        |import java.lang.Object
        |import java.lang.Comparable
        |import java.lang.Runnable
        |
        |def f(x: Comparable[Object]): Runnable = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCast](result)
  }

  test("IllegalCheckedCastToNonJava.01") {
    val input =
      """
        |import java.lang.Object
        |
        |def f(x: Object): Int32 = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToNonJava](result)
  }

  test("IllegalCheckedCastToNonJava.02") {
    val input =
      """
        |import java.lang.Object
        |
        |def f(x: Object): Bool = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToNonJava](result)
  }

  test("IllegalCheckedCastToNonJava.03") {
    val input =
      """
        |import java.lang.Object
        |
        |def f(x: Object): Int64 = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToNonJava](result)
  }

  test("IllegalCheckedCastToNonJava.04") {
    val input =
      """
        |import java.lang.StringBuilder
        |
        |def f(x: StringBuilder): Float64 = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToNonJava](result)
  }

  test("IllegalCheckedCastToNonJava.05") {
    val input =
      """
        |import java.lang.Integer
        |
        |enum Color { case Red, Green, Blue }
        |def f(x: Integer): Color = checked_cast(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[SafetyError.IllegalCheckedCastToNonJava](result)
  }

  test("IllegalMethodEffect.01") {
    val input =
      """
        |import java.lang.Runnable
        |
        |eff Ask {
        |    def ask(): String
        |}
        |
        |def newRunnable(): Runnable \ IO = new Runnable {
        |    def $run(_this: Runnable): Unit \ Ask =
        |        Ask.ask(); ()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[IllegalMethodEffect](result)
  }

  test("SecurityContext.Paranoid.Def.01") {
    val input =
      """
        |pub def f(_: (Unit -> Unit \ IO) -> Unit \ IO): Unit = ()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Def.02") {
    val input =
      """
        |pub def f(_: Unit -> Unit \ IO): Unit = ()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Def.03") {
    val input =
      """
        |pub def f(g: Unit -> Unit \ IO): Unit \ IO = g()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Def.04") {
    val input =
      """
        |pub def f(): (Unit -> Unit \ IO) = _ -> println("hello")
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.01") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(x: t): Unit \ IO
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.02") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(g: t -> Unit \ IO, x: t): Unit \ IO
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.03") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(x: t): Unit
        |    pub def g(h: Unit -> Unit \ IO, x: t): Unit \ IO = h(A.f(x))
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.04") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): Unit \ A.Aef[t]
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.05") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = {}
        |    pub def f(x: t): Unit \ A.Aef[t]
        |}
        |
        |instance A[B] {
        |    type Aef = IO
        |    pub def f(x: B): Unit \ IO = match x { case B.N => println("N") }
        |}
        |
        |pub enum B {
        |    case N
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.06") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |}
        |
        |instance A[B[a]] {
        |    type Aef = IO
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.07") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |}
        |
        |instance A[B[a]] {
        |    type Aef = IO
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Sig.08") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |    pub def q(x: t, h: String -> Unit \ A.Aef[t]): (Unit -> Unit \ A.Aef[t]) = _ -> A.g(x, h)
        |}
        |
        |instance A[B[a]] {
        |    type Aef = {}
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.UncheckedCast.01") {
    val input =
      """
        |pub def f(): Unit = unchecked_cast(println(42) as _ \ {})
      """.stripMargin
    val result = check(input, Options.TestWithLibMin)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Java.01") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): Unit = ()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Java.02") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): StringBuilder \ IO = new StringBuilder()
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Java.03") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): StringBuilder = unsafe new StringBuilder()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Paranoid.Java.04") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(sb: StringBuilder): Unit \ IO = {
        |        sb.append("hello");
        |        ()
        |    }
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Paranoid)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Plain.Def.01") {
    val input =
      """
        |pub def f(_: (Unit -> Unit \ IO) -> Unit \ IO): Unit = ()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Def.02") {
    val input =
      """
        |pub def f(_: Unit -> Unit \ IO): Unit = ()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Def.03") {
    val input =
      """
        |pub def f(g: Unit -> Unit \ IO): Unit \ IO = g()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Def.04") {
    val input =
      """
        |pub def f(): (Unit -> Unit \ IO) = _ -> println("hello")
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.01") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(x: t): Unit \ IO
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.02") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(g: t -> Unit \ IO, x: t): Unit \ IO
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.03") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(x: t): Unit
        |    pub def g(h: Unit -> Unit \ IO, x: t): Unit \ IO = h(A.f(x))
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.04") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): Unit \ A.Aef[t]
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.05") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = {}
        |    pub def f(x: t): Unit \ A.Aef[t]
        |}
        |
        |instance A[B] {
        |    type Aef = IO
        |    pub def f(x: B): Unit \ IO = match x { case B.N => println("N") }
        |}
        |
        |pub enum B {
        |    case N
        |}
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.06") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |}
        |
        |instance A[B[a]] {
        |    type Aef = IO
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.07") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |}
        |
        |instance A[B[a]] {
        |    type Aef = IO
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.Sig.08") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |    pub def q(x: t, h: String -> Unit \ A.Aef[t]): (Unit -> Unit \ A.Aef[t]) = _ -> A.g(x, h)
        |}
        |
        |instance A[B[a]] {
        |    type Aef = {}
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectSuccess(result)
  }

  test("SecurityContext.Plain.UncheckedCast.01") {
    val input =
      """
        |pub def f(): Unit = unchecked_cast(println(42) as _ \ {})
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Plain.Java.01") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): Unit = ()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Plain.Java.02") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): StringBuilder \ IO = new StringBuilder()
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Plain.Java.03") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): StringBuilder = unsafe new StringBuilder()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Plain.Java.04") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(sb: StringBuilder): Unit \ IO = {
        |        sb.append("hello");
        |        ()
        |    }
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Plain)
    expectError[Forbidden](result)
  }

  test("SecurityContext.Unrestricted.Def.01") {
    val input =
      """
        |pub def f(_: (Unit -> Unit \ IO) -> Unit \ IO): Unit = ()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Def.02") {
    val input =
      """
        |pub def f(_: Unit -> Unit \ IO): Unit = ()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Def.03") {
    val input =
      """
        |pub def f(g: Unit -> Unit \ IO): Unit \ IO = g()
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Def.04") {
    val input =
      """
        |pub def f(): (Unit -> Unit \ IO) = _ -> println("hello")
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.01") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(x: t): Unit \ IO
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.02") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(g: t -> Unit \ IO, x: t): Unit \ IO
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.03") {
    val input =
      """
        |trait A[t: Type] {
        |    pub def f(x: t): Unit
        |    pub def g(h: Unit -> Unit \ IO, x: t): Unit \ IO = h(A.f(x))
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.04") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): Unit \ A.Aef[t]
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.05") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = {}
        |    pub def f(x: t): Unit \ A.Aef[t]
        |}
        |
        |instance A[B] {
        |    type Aef = IO
        |    pub def f(x: B): Unit \ IO = match x { case B.N => println("N") }
        |}
        |
        |pub enum B {
        |    case N
        |}
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.06") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |}
        |
        |instance A[B[a]] {
        |    type Aef = IO
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.07") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |}
        |
        |instance A[B[a]] {
        |    type Aef = IO
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Sig.08") {
    val input =
      """
        |trait A[t: Type] {
        |    type Aef: Eff = IO
        |    pub def f(x: t): String
        |    pub def g(x: t, h: String -> Unit \ A.Aef[t]): Unit \ A.Aef[t] = A.f(x) |> h
        |    pub def q(x: t, h: String -> Unit \ A.Aef[t]): (Unit -> Unit \ A.Aef[t]) = _ -> A.g(x, h)
        |}
        |
        |instance A[B[a]] {
        |    type Aef = {}
        |    pub def f(x: B[a]): String = match x { case B.N(_) => "B.N" }
        |}
        |
        |pub enum B[a] {
        |    case N(a)
        |}
        |pub eff IO
        |pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.UncheckedCast.01") {
    val input =
      """
        |pub def f(): Unit = unchecked_cast(println(42) as _ \ {})
        |pub eff IO
        |pub def println(_x: a): Unit \ IO = checked_ecast(())
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Java.01") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): Unit = ()
        |}
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Java.02") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(): StringBuilder \ IO = new StringBuilder()
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Java.03") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |
        |    pub def f(): StringBuilder \ IO = new StringBuilder()
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

  test("SecurityContext.Unrestricted.Java.04") {
    val input =
      """
        |mod A {
        |    import java.lang.StringBuilder
        |    pub def f(sb: StringBuilder): Unit \ IO = {
        |        sb.append("hello");
        |        ()
        |    }
        |}
        |pub eff IO
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)(SecurityContext.Unrestricted)
    expectSuccess(result)
  }

}
