package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.language.errors.{LexerError, ParseError, ResolutionError}
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

/**
  * Tests errors without testing recovery.
  */
class TestParserSad extends AnyFunSuite with TestUtils {
  test("ParseError.Interpolation.01") {
    val input = s"""pub def foo(): String = "$${1 + }""""
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.Interpolation.02") {
    val input = s"""pub def foo(): String = "$${1 {}""""
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError](result)
  }

  test("ParseError.Interpolation.03") {
    val input = """pub def foo(): String = "\\${""""
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError](result)
  }

  test("ParseError.ParYield.01") {
    val input =
      """
        |def f(): Int32 = par a <- 1 yield a
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.ParYield.02") {
    val input =
      """
        |def f(): (Int32, Int32) = par (a <- let b = 1; b; c <- 2) yield (a, c)
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.InstanceOf.01") {
    val input =
      """
        |def foo(): Bool =
        |    1000ii instanceof java.math.BigInteger
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.AnnotationArgument.01") {
    val input =
      """
        |@MaxEffVars()
        |def f(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.AnnotationArgument.02") {
    val input =
      """
        |@MaxEffVars(x)
        |def f(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.AnnotationArgument.03") {
    val input =
      """
        |@MaxEffVars(-1)
        |def f(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.AnnotationArgument.04") {
    val input =
      """
        |@MaxEffVars(16
        |def f(): Unit = ()
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalOperationTypeParams.01") {
    val input =
      """
        |eff MyEffect {
        |    def op[a](x: a): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalOperationTypeParams](result)
  }

  test("IllegalOperationTypeParams.02") {
    val input =
      """
        |eff MyEffect[a] {
        |    def op[b](x: a, y: b): Unit
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalOperationTypeParams](result)
  }

  test("IllegalExtTag.01") {
    val input =
      """
        |def f(): Int32 = ematch xvar A() -> 123 {
        |    case A(x) => x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalOperationWithOutReturnType.01") {
    val input =
      """
        |eff E{
        |    def op()
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalOperationWithOutReturnType.02") {
    val input =
      """
        |eff E{
        |    def op():
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalEffectfulOperation.01") {
    val input =
      """
        |eff E {
        |    def op(): Unit \ IO
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEffectfulOperation](result)
  }

  test("IllegalEffectfulOperation.02") {
    val input =
      """
        |eff E {
        |    def op(): Unit \ E
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEffectfulOperation](result)
  }

  test("IllegalEffectfulOperation.03") {
    val input =
      """
        |eff E {
        |    def op(): Unit \ ef
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEffectfulOperation](result)
  }

  test("IllegalEffectfulOperation.04") {
    val input =
      """
        |eff A {
        |    pub def op(): Unit
        |}
        |eff E {
        |    def op(): Unit \ A
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEffectfulOperation](result)
  }

  test("IllegalEnum.01") {
    val input =
      """
        |enum E(Int32) { }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEnum](result)
  }

  test("IllegalEnum.02") {
    val input =
      """
        |enum E(a) { }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEnum](result)
  }

  test("IllegalEnum.03") {
    val input =
      """
        |enum E(Int32) {
        |    case C
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.IllegalEnum](result)
  }

  test("IllegalModule.01") {
    val input =
      """
        |mod M {
        |    @Experimental
        |    pub de
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalModuleName.01") {
    val input =
      """
        |mod mymod {
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalModuleName.02") {
    val input =
      """
        |mod Mymod.othermod {
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("IllegalModuleName.03") {
    val input =
      """
        |mod Mymod {
        |    mod othermod {
        |    }
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("BadThrow.01") {
    val input =
      """
        |def foo(): Unit \ IO = throw
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("NewStructNoBody.01") {
    val input =
      """
        |def foo(s: S[r]): Int32 = new Struct @ r |> ???
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("Nested.Mod.Eff") {
    val input =
      """
        |eff E {
        |    mod
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("Nested.Mod.Instance") {
    val input =
      """
        |instance E {
        |    mod
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("Nested.Mod.Trait") {
    val input =
      """
        |trait E {
        |    mod
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("BadTupleEnd.01") {
    val input =
      """
        |def foo(x: Int32): (Int32, Int32) = (x, |)
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("MinusCase.NoBrace.01") {
    val input =
      """
        |def foo(): Int32 = match 0 {
        |  case -
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("MinusCase.YesBrace.01") {
    val input =
      """
        |def foo(): Int32 = match 0 {
        |  case -
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("MinusCase.Capital.01") {
    val input =
      """
        |def foo(): Int32 = match 0 {
        |  case -ABC
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ExpectedArrowThickRGotEqual.02") {
    val input =
      """
        |def f(): Int32 = match 42 {
        |      case x = x + 1
        |      case _ => 0
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotEqual](result)
  }

  test("ExpectedArrowThickRGotEqual.03") {
    val input =
      """
        |def map(): Option[Int32] = {
        |    let m = Map#{"a" = 1, "b" => 2, "c" => 3};
        |    Map.get("b", m)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotEqual](result)
  }

  test("ExpectedArrowThickRGotEqual.04") {
    val input =
      """
        |import java.io.BufferedReader
        |import java.io.File
        |import java.io.FileReader
        |import java.io.FileNotFoundException
        |import java.io.IOException
        |
        |def main(): Unit \ IO =
        |    let f = new File("foo.txt");
        |    try {
        |        let r = new BufferedReader(new FileReader(f));
        |        let l = r.readLine();
        |        println("The first line of the file is: ${l}");
        |        r.close()
        |    } catch {
        |        case _: FileNotFoundException =>
        |            println("The file does not exist!")
        |        case ex: IOException =
        |            println("The file could not be read!");
        |            println("The error message was: ${ex.getMessage()}")
        |    }
        |
        |""".stripMargin

    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotEqual](result)
  }

  test("ExpectedArrowThickRGotArrowThinR.01") {
    val input =
      """
        |def f(): Int32 = match 42 {
        |      case x -> x + 1
        |      case _ => 0
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotArrowThinR](result)
  }

  test("ExpectedArrowThickRGotArrowThinR.02") {
    val input =
      """
        |def map(): Option[Int32] = {
        |    let m = Map#{"a" -> 1, "b" => 2, "c" => 3};
        |    Map.get("b", m)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotArrowThinR](result)
  }

  test("ExpectedArrowThickRGotArrowThinR.03") {
    val input =
      """
        |def map(): Option[Int32] = {
        |    let m = Map#{"a"->1, "b" => 2, "c" => 3};
        |    Map.get("b", m)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotArrowThinR](result)
  }

  test("ExpectedArrowThickRGotArrowThinR.04") {
    val input =
      """
        |import java.io.BufferedReader
        |import java.io.File
        |import java.io.FileReader
        |import java.io.FileNotFoundException
        |import java.io.IOException
        |
        |def main(): Unit \ IO =
        |    let f = new File("foo.txt");
        |    try {
        |        let r = new BufferedReader(new FileReader(f));
        |        let l = r.readLine();
        |        println("The first line of the file is: ${l}");
        |        r.close()
        |    } catch {
        |        case _: FileNotFoundException =>
        |            println("The file does not exist!")
        |        case ex: IOException ->
        |            println("The file could not be read!");
        |            println("The error message was: ${ex.getMessage()}")
        |    }
        |
        |""".stripMargin

    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedArrowThickRGotArrowThinR](result)
  }

  test("ExpectedBackslashGotSlash.01") {
    val input =
      """
        |def f(): Int32 / {} = 42
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedBackslashGotSlash](result)
  }

  test("ExpectedSemicolon.01") {
    val input =
      """
        |def foo(): Int32 = {
        |    let x = 1
        |    let y = x;
        |    y
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.02") {
    val input =
      """
        |def foo(): Unit \ IO = {
        |    let l = 1 :: 2 :: 3 :: Nil
        |    foreach (x1 <- l)
        |        println(x1);
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.03") {
    val input =
      """
        |def foo(): Int32 =
        |    let x = 1
        |    let y = x
        |    y
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.04") {
    val input =
      """
        |def foo(): Int32 = {
        |    2
        |    bar
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.05") {
    val input =
      """
        |def foo(): Int32 = {
        |    let x = 1
        |    discard x
        |    x
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.06") {
    val input =
      """
        |def foo(): Bool = {
        |    let x = false
        |    true
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.07") {
    val input =
      """
        |def foo(): Int32 = {
        |    let x = 1
        |    ???
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.08") {
    val input =
      """
        |def foo(): Int32 = {
        |    let x = 1
        |    if x == 1 then 2 else 3
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.09") {
    val input =
      """
        |def foo(): Int32 = {
        |    let x = 1
        |    match x {
        |        case _ => 2
        |    }
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("ExpectedSemicolon.10") {
    val input =
      """
        |def foo(): Bool = {
        |    let x = true
        |    not x
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.ExpectedSemicolon](error)
  }

  test("MissingBinaryOperator.01") {
    val input =
      """
        |def foo(): Int32 = {
        |    2 bar
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.MissingBinaryOperator](error)
  }

  test("MissingBinaryOperator.02") {
    val input =
      """
        |def foo(): Int32 = 1
        |def bar(): Int32 = 2
        |def foobar(): Int32 = {
        |    let x = foo()   bar();
        |    x
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    rejectError[ResolutionError.UndefinedName](result)
    expectError[ParseError.MissingBinaryOperator](result)
  }

  test("MissingBinaryOperator.03") {
    val input =
      """
        |def foo(): Int32 = {
        |    bar 2
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.MissingBinaryOperator](error)
  }

  test("MissingBinaryOperator.04") {
    val input =
      """
        |def foo(): Bool = {
        |    false true
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.MissingBinaryOperator](error)
  }

  test("MissingBinaryOperator.05") {
    val input =
      """
        |def foo(): Int32 = {
        |    1 ???
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.MissingBinaryOperator](error)
  }

  test("MissingBinaryOperator.06") {
    val input =
      """
        |def foo(): Bool = {
        |    true not false
        |}
        |""".stripMargin
    val error = check(input, Options.TestWithLibNix)
    expectError[ParseError.MissingBinaryOperator](error)
  }

  test("ParseError.Use.Package.01") {
    // A `::` only follows the package.
    val input =
      """
        |use flixball::Game::Board
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.Use.Package.02") {
    val input =
      """
        |use flixball::Game::Board::{empty, size}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.Use.Package.03") {
    // A `::` with whitespace around it is not a package separator.
    val input =
      """
        |use flixball :: Game
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.Malformed](result)
  }

  test("ParseError.Use.Package.04") {
    val input =
      """
        |use flixball:: Game
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.Malformed](result)
  }

  test("ParseError.Use.Package.05") {
    val input =
      """
        |def foo(): Int32 = {
        |    use flixball::Game::Board;
        |    1
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.MisplacedDocComments.01") {
    val input =
      """
        |mod M {
        |    /// dangling doc comment at the end of a module
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.02") {
    val input =
      """
        |def f(): Int32 = 1
        |/// dangling doc comment at the end of the file
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.03") {
    val input =
      """
        |def f(): Int32 =
        |    /// doc comment on an expression
        |    1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.04") {
    val input =
      """
        |/// doc comment on a use
        |use Foo.bar
        |def f(): Int32 = 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.05") {
    val input =
      """
        |enum Shape {
        |    case Circle(Int32), /// a doc comment after the comma, on the same line
        |    case Square(Int32)
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.06") {
    val input =
      """
        |trait Foo[t] {
        |    /// dangling doc comment at the end of a trait
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.07") {
    val input =
      """
        |trait Foo[t] {}
        |instance Foo[Int32] {
        |    /// dangling doc comment at the end of an instance
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.08") {
    val input =
      """
        |eff Foo {
        |    /// dangling doc comment at the end of an effect
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.MisplacedDocComments.09") {
    val input =
      """
        |def f(): Int32 =
        |    /// doc comment on a local def
        |    def g(x: Int32): Int32 = x;
        |    g(1)
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.MisplacedDocComments](result)
  }

  test("ParseError.TrailingSeparator.01") {
    val input =
      """
        |pub def f(xs: List[Int32]): List[Int32] = forM (
        |    x <- xs;
        |    // a comment after a trailing semicolon
        |) yield x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.TrailingSeparator](result)
  }

  test("ParseError.TrailingSeparator.02") {
    val input =
      """
        |pub def f(): List[Int32] = List#{/* c */ 1, /* c */}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.TrailingSeparator](result)
  }

  test("ParseError.GlobalAsDeclarationName.01") {
    // `Global` is a keyword: it is the global region and the type of that region, so it cannot name a declaration.
    val input =
      """
        |enum Global {
        |    case A
        |}
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError](result)
  }

  test("ParseError.MathNameAsType.01") {
    // A math name is not a type.
    val input = "def f(x: \u2295): Int32 = 1"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.MathNameAsType.02") {
    // A math name is not a type parameter of a def.
    val input = "def f[\u2295](x: Int32): Int32 = x"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.MathNameAsType.03") {
    // A math name is not a type parameter of an enum.
    val input = "enum Box[\u2295] { case Box(Int32) }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.01") {
    // A trait name is not a lowercase name.
    val input = "trait foo[a] { pub def f(x: a): a }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.02") {
    // A trait name is not a name that starts with a Greek letter.
    val input = "trait \u03C6[a] { pub def f(x: a): a }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.03") {
    // A trait name is not a math name.
    val input = "trait \u2295[a] { pub def f(x: a): a }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.04") {
    // A trait name is not a user-defined operator.
    val input = "trait +++[a] { pub def f(x: a): a }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.05") {
    // An instance is not of a lowercase name.
    val input =
      """
        |trait Foo[a] { pub def f(x: a): a }
        |instance foo[Bool] { pub def f(x: Bool): Bool = x }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.06") {
    // An instance is not of a math name.
    val input = "instance \u2295[Bool] { pub def f(x: Bool): Bool = x }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.07") {
    // An instance is not of a user-defined operator.
    val input = "instance +++[Bool] { pub def f(x: Bool): Bool = x }"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.08") {
    // An instance is not of a qualified name that ends in a lowercase name.
    val input =
      """
        |mod A { pub trait Foo[a] { pub def f(x: a): a } }
        |instance A.foo[Bool] { pub def f(x: Bool): Bool = x }
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.09") {
    // A trait constraint is not on a lowercase name.
    val input =
      """
        |trait Foo[a] { pub def f(x: a): a }
        |def g(x: a): a with foo[a] = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.10") {
    // A trait constraint is not on a math name.
    val input = "def g(x: a): a with \u2295[a] = x"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.11") {
    // A trait constraint is not on a user-defined operator.
    val input = "def g(x: a): a with +++[a] = x"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.TraitName.12") {
    // A lowercase name is rejected in every trait constraint, not just the first.
    val input =
      """
        |trait Foo[a] { pub def f(x: a): a }
        |def g(x: a): a with Foo[a], foo[a] = x
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.CaseSetName.01") {
    // A case in a case set is not a lowercase name.
    val input =
      """
        |restrictable enum E[s] { case A, B }
        |def f(x: E[<a>]): Int32 = 1
        |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }

  test("ParseError.CaseSetName.02") {
    // A case in a case set is not a math name.
    val input = "def f(x: E[<\u2295>]): Int32 = 1"
    val result = check(input, Options.TestWithLibNix)
    expectError[ParseError.UnexpectedToken](result)
  }
}
