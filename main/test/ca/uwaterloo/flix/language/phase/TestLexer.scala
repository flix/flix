package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.TestUtils
import ca.uwaterloo.flix.api.CompilerConstants
import ca.uwaterloo.flix.language.ast.{Token, TokenKind}
import ca.uwaterloo.flix.language.ast.shared.{Origin, SecurityContext, Source, SourceName}
import ca.uwaterloo.flix.language.errors.LexerError
import ca.uwaterloo.flix.language.phase.Lexer.CharClass
import ca.uwaterloo.flix.util.Options
import org.scalatest.funsuite.AnyFunSuite

class TestLexer extends AnyFunSuite with TestUtils {

  test("LexerError.ExpectedDigit.01") {
    val input = "12..3"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.02") {
    val input = "123.."
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.03") {
    val input = "123..32f32"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.04") {
    val input = "12332..f32"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.05") {
    val input =
      s"""
         |def f(): Int = 1_
         """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.06") {
    val input =
      s"""
         |def f(): Int = 1_000_
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.07") {
    val input =
      s"""
         |def f(): Int8 = 1_i8
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.08") {
    val input =
      s"""
         |def f(): Int8 = 1_000_i8
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.09") {
    val input =
      s"""
         |def f(): Int16 = 1_i16
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.10") {
    val input =
      s"""
         |def f(): Int16 = 1_000_i16
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.11") {
    val input =
      s"""
         |def f(): Int32 = 1_i32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.12") {
    val input =
      s"""
         |def f(): Int32 = 1_000_i32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.13") {
    val input =
      s"""
         |def f(): Int64 = 1_i64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.14") {
    val input =
      s"""
         |def f(): Int64 = 1_000_i64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.15") {
    val input =
      s"""
         |def f(): BigInt = 1_ii
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.16") {
    val input =
      s"""
         |def f(): BigInt = 1_000_ii
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.17") {
    val input =
      s"""
         |def f(): Float = 1_.0
         """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.18") {
    val input =
      s"""
         |def f(): Float = 1_000_.0
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.19") {
    val input =
      s"""
         |def f(): Float = 1.0_
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.20") {
    val input =
      s"""
         |def f(): Float32 = 1_.0f32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.21") {
    val input =
      s"""
         |def f(): Float32 = 1_000_.0f32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.22") {
    val input =
      s"""
         |def f(): Float32 = 1.0_f32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.23") {
    val input =
      s"""
         |def f(): Float64 = 1_.0f64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.24") {
    val input =
      s"""
         |def f(): Float64 = 1_000_.0f64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.25") {
    val input =
      s"""
         |def f(): Float64 = 1.0_f64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.26") {
    val input =
      s"""
         |def f(): BigDecimal = 1_.0ff
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.27") {
    val input =
      s"""
         |def f(): BigDecimal = 1_000_.0ff
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.ExpectedDigit.28") {
    val input =
      s"""
         |def f(): Float64 = 1.0_ff
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedDigit](result)
  }

  test("LexerError.IncorrectHexNumberSuffix.01") {
    val input =
      s"""
         |def f(): Int32 = 0xFFi32f
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IncorrectHexNumberSuffix](result)
  }

  test("LexerError.IncorrectHexNumberSuffix.02") {
    val input =
      s"""
         |def f(): Int32 = 0xFFi322
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IncorrectHexNumberSuffix](result)
  }

  test("LexerError.IncorrectHexNumberSuffix.03") {
    val input =
      s"""
         |def f(): Int32 = 0xFFi32FFi32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IncorrectHexNumberSuffix](result)
  }

  test("LexerError.IncorrectNumberSuffix.01") {
    val input = "1_2i3"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IncorrectNumberSuffix](result)
  }

  test("LexerError.IncorrectNumberSuffix.02") {
    val input = "3.1_2e-23f223"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IncorrectNumberSuffix](result)
  }

  test("LexerError.IntegerSuffixOnFloat.01") {
    val input = "1_000.00_01i32"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IntegerSuffixOnFloat](result)
  }

  test("LexerError.IntegerSuffixOnFloat.02") {
    val input = "1e32i32"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.IntegerSuffixOnFloat](result)
  }

  test("LexerError.MalformedHexNumber.01") {
    val input = "0xabcdefg"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedHexNumber](result)
  }

  test("LexerError.MalformedHexNumber.02") {
    val input = "0xAx0"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedHexNumber](result)
  }

  test("LexerError.MalformedHexNumber.03") {
    val input = "0x3.14"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedHexNumber](result)
  }

  test("LexerError.MalformedNumber.01") {
    val input = "1.2.3"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedNumber](result)
  }

  test("LexerError.MalformedNumber.02") {
    val input = "1.2e1e2"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedNumber](result)
  }

  test("LexerError.MalformedNumber.03") {
    val input = "1e32A"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedNumber](result)
  }

  test("LexerError.MalformedNumber.04") {
    val input = "1x"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedNumber](result)
  }

  test("LexerError.MalformedNumber.05") {
    // A Greek letter right after a number is part of the (malformed) number, like an ASCII letter.
    val input = "1\u03B1"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.MalformedNumber](result)
  }

  test("LexerError.ReservedSymbol.01") {
    // U+2192, which looks like `->`.
    val input = "def f(): Int32 -> Int32 = x \u2192 x"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ReservedSymbol](result)
  }

  test("LexerError.ReservedSymbol.02") {
    // U+21D2, which looks like `=>`.
    val input = "def f(x: Int32): Int32 = match x { case y \u21D2 y }"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ReservedSymbol](result)
  }

  test("LexerError.ReservedSymbol.03") {
    // U+2190, which looks like `<-`.
    val input = "def f(l: List[Int32]): List[Int32] = forM (x \u2190 l) yield x"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ReservedSymbol](result)
  }

  test("LexerError.UnexpectedChar.01") {
    val input = "€"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.02") {
    // U+27E6, a bracket in a math block: it is not a math symbol.
    val input = "\u27E6"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.03") {
    // U+218F, just below the Arrows block.
    val input = "\u218F"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.04") {
    // U+2300, just above the Mathematical Operators block: it is in no math block.
    val input = "\u2300"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.05") {
    // A character outside the Basic Multilingual Plane (a surrogate pair).
    val input = "\uD83D\uDE00"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.06") {
    // An unpaired surrogate.
    val input = "\uD83D"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.07") {
    // A no-break space.
    val input = "\u00A0"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.08") {
    // An em space, which is a Unicode space but not whitespace.
    val input = "\u2003"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.09") {
    // A form feed, which is an ASCII control character but not whitespace.
    val input = "\u000C"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.10") {
    // A fullwidth plus sign, which looks like `+`.
    val input = "def f(): Int32 = 1 \uFF0B 2"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.11") {
    // U+03A9 GREEK CAPITAL LETTER OMEGA: only the lowercase Greek letters are allowed in names.
    val input = "def f(): Int32 = let \u03A9 = 1; 1"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.12") {
    // U+03BF GREEK SMALL LETTER OMICRON, which looks like `o`: it is not allowed in a name.
    val input = "def f(): Int32 = let sc\u03BFpe = 1; 1"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.13") {
    // U+03AC GREEK SMALL LETTER ALPHA WITH TONOS: a letter with an accent is not allowed in a name.
    val input = "def f(): Int32 = let \u03AC = 1; 1"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnexpectedChar.14") {
    // U+FEFF, a byte order mark: it is skipped at the start of a source and nowhere else.
    val input = "def f(): Int32 = 1 \uFEFF + 2"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnexpectedChar](result)
  }

  test("LexerError.UnterminatedBlockComment.01") {
    val input =
      s"""
         |/* This is unterminated
         |def f(): Unit = ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBlockComment](result)
  }

  test("LexerError.UnterminatedBlockComment.02") {
    val input = "def f(): /* This is unterminated Unit = ()"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBlockComment](result)
  }

  test("LexerError.UnterminatedBlockComment.03") {
    val input =
      s"""
         |def f(): Unit = ()
         |/* This is unterminated""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBlockComment](result)
  }

  test("LexerError.UnterminatedBlockComment.04") {
    val input =
      s"""
         | /* /* This is unterminated and nested */
         |def f(): Unit = ()
       """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBlockComment](result)
  }

  test("LexerError.UnterminatedBuiltIn.01") {
    val input = "%%BUILT_IN; 42"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBuiltIn](result)
  }

  test("LexerError.UnterminatedBuiltIn.02") {
    val input = "%%BUILT_IN"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBuiltIn](result)
  }

  test("LexerError.UnterminatedBuiltIn.03") {
    val input = "%%BUILT_/*IN*/%%"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBuiltIn](result)
  }

  test("LexerError.UnterminatedBuiltIn.04") {
    val input = "%%BUILT_IN"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedBuiltIn](result)
  }

  test("LexerError.UnterminatedChar.01") {
    val input = "'a"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedChar](result)
  }

  test("LexerError.UnterminatedChar.02") {
    val input = "'\uffff"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedChar](result)
  }

  test("LexerError.UnterminatedChar.03") {
    val input = "'/* This is a block-comment */a"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedChar](result)
  }

  test("LexerError.UnterminatedChar.04") {
    val input =
      """def foo(): Char = '"""
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedChar](result)
  }

  test("LexerError.ExpectedHexDigit.01") {
    val input =
      s"""
         |def f(): Int32 = 0x_1
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.02") {
    val input =
      s"""
         |def f(): Int32 = 0xF__Fi32f
      """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.03") {
    val input =
      s"""
         |def f(): Int8 = 0x_1i8
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.04") {
    val input =
      s"""
         |def f(): Int8 = 0x1_i8
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.05") {
    val input =
      s"""
         |def f(): Int16 = 0x_1i16
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.06") {
    val input =
      s"""
         |def f(): Int16 = 0x1_i16
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.07") {
    val input =
      s"""
         |def f(): Int32 = 0x_1i32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.08") {
    val input =
      s"""
         |def f(): Int32 = 0x1_i32
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.09") {
    val input =
      s"""
         |def f(): Int64 = 0x_1i64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.10") {
    val input =
      s"""
         |def f(): Int64 = 0x1_i64
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.11") {
    val input =
      s"""
         |def f(): BigInt = 0x_1ii
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.12") {
    val input =
      s"""
         |def f(): BigInt = 0x1_ii
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.13") {
    val input =
      s"""
         |def f(): Int32 = 0x
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.14") {
    val input =
      s"""
         |def f(): Int32 = 0xF_
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.15") {
    val input =
      s"""
         |def f(): Int32 = 0x1_
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.ExpectedHexDigit.16") {
    val input =
      s"""
         |def f(): Int32 = 0x1__2
           """.stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.ExpectedHexDigit](result)
  }

  test("LexerError.UnterminatedRegex.01") {
    val input = """ regex" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedRegex](result)
  }

  test("LexerError.UnterminatedRegex.02") {
    val input = """ regex"\" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedRegex](result)
  }

  test("LexerError.UnterminatedRegex.03") {
    val input = """ regex" regex\" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedRegex](result)
  }

  test("LexerError.UnterminatedString.01") {
    val input = """ "This is unterminated """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.02") {
    val input = """ "\ """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.03") {
    val input = "\""
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.04") {
    val input = """ regex" regex"" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.05") {
    // Actually not related to the error but asserts that the error
    // is not a false positive
    val input = """ def f(): String = "This is terminated" """
    val result = check(input, Options.TestWithLibNix)
    expectSuccess(result)
  }

  test("LexerError.UnterminatedString.06") {
    val input = """"${x}""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.07") {
    val input =
      s"""
         |def f(): String = "This is a
         |multi-line string"
         |""".stripMargin
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.08") {
    val input = """def foo(): String = """"
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.09") {
    val input =
      """def foo (): String = "\"""
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedString.10") {
    val input = """def foo (): Char = "\"""
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedString](result)
  }

  test("LexerError.UnterminatedStringInterpolation.01") {
    val input = """ "Hi ${name!" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedStringInterpolation](result)
  }

  test("LexerError.UnterminatedStringInterpolation.02") {
    val input = """ "${"Hi ${name!"}" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedStringInterpolation](result)
  }

  test("LexerError.UnterminatedStringInterpolation.03") {
    val input = """ "${"Hi ${name!}"" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedStringInterpolation](result)
  }

  test("LexerError.UnterminatedStringInterpolation.04") {
    // Note: The innermost interpolation is unterminated,
    // but the lexer should stop after bottoming out so this should still be a 'too deep' error.
    val input = """ "${"${"${"${"${"${"${"${"${"${"${"${"${"${"${${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${unterminated"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}}"}"}"}"}"}"}"}"}"}"}"}"}"}"}" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedStringInterpolation](result)
  }

  test("LexerError.UnterminatedStringInterpolation.05") {
    // Note: The innermost interpolation is unterminated,
    // but the lexer should stop after bottoming out so this should still be a 'too deep' error.
    val input = """ "${"${"${"${"${"${"${"${"${"${"${"${"${"${"${${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${"${unclosed and deep"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}"}}"}"}"}"}"}"}"}"}"}"}"}"}"}"}" """
    val result = check(input, Options.TestWithLibNix)
    expectError[LexerError.UnterminatedStringInterpolation](result)
  }

  test("ColonColon.Tight.01") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColonTight, TokenKind.NameLowercase))(kindsOf("a::b"))
  }

  test("ColonColon.Tight.02") {
    assertResult(List(TokenKind.LiteralInt, TokenKind.ColonColonTight, TokenKind.NameUppercase))(kindsOf("42::Nil"))
  }

  test("ColonColon.Tight.03") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColonTight, TokenKind.NameLowercase, TokenKind.ColonColonTight, TokenKind.NameUppercase))(kindsOf("a::b::Nil"))
  }

  test("ColonColon.Whitespace.01") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColon, TokenKind.NameLowercase))(kindsOf("a :: b"))
  }

  test("ColonColon.Whitespace.02") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColon, TokenKind.NameLowercase))(kindsOf("a ::b"))
  }

  test("ColonColon.Whitespace.03") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColon, TokenKind.NameLowercase))(kindsOf("a:: b"))
  }

  test("ColonColon.Whitespace.04") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColon, TokenKind.NameLowercase))(kindsOf("a\n::b"))
  }

  test("ColonColon.Whitespace.05") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColon))(kindsOf("a::"))
  }

  test("ColonColon.Whitespace.06") {
    assertResult(List(TokenKind.ColonColon, TokenKind.NameLowercase))(kindsOf("::a"))
  }

  test("ColonColonColon.01") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColonColon, TokenKind.NameLowercase))(kindsOf("a:::b"))
  }

  test("ColonColonColon.02") {
    assertResult(List(TokenKind.NameLowercase, TokenKind.ColonColonColon, TokenKind.NameLowercase))(kindsOf("a ::: b"))
  }

  test("ColonColon.Hyphen.01") {
    // A hyphen is always a minus, so a mount cannot contain one.
    assertResult(List(TokenKind.NameLowercase, TokenKind.Minus, TokenKind.NameLowercase, TokenKind.Minus, TokenKind.NameLowercase, TokenKind.ColonColonTight, TokenKind.NameLowercase))(kindsOf("tic-tac-toe::x"))
  }

  test("ColonColon.Hyphen.02") {
    assertResult(List(TokenKind.KeywordUse, TokenKind.NameLowercase, TokenKind.Minus, TokenKind.NameLowercase, TokenKind.ColonColonTight, TokenKind.NameUppercase))(kindsOf("use flix-json::Board"))
  }

  test("Whitespace.01") {
    // A space, a tab, a line feed and a carriage return separate tokens.
    assertResult(List(TokenKind.NameLowercase, TokenKind.NameLowercase, TokenKind.NameLowercase, TokenKind.NameLowercase))(kindsOf("a b\tc\r\nd"))
  }

  test("MathSymbol.01") {
    // U+2200, the first char of the Mathematical Operators block.
    assertResult(List(TokenKind.MathSymbol))(kindsOf("\u2200"))
  }

  test("MathSymbol.02") {
    // U+22FF, the last char of the Mathematical Operators block.
    assertResult(List(TokenKind.MathSymbol))(kindsOf("\u22FF"))
  }

  test("MathSymbol.03") {
    // Two adjacent math chars are two names.
    assertResult(List(TokenKind.MathSymbol, TokenKind.MathSymbol))(kindsOf("\u2264\u2265"))
  }

  test("MathSymbol.04") {
    // A math symbol needs no whitespace around it.
    assertResult(List(TokenKind.NameLowercase, TokenKind.MathSymbol, TokenKind.MathSymbol))(kindsOf("a\u222A\u2205"))
  }

  test("MathSymbol.05") {
    // An underscore is not part of a math symbol.
    assertResult(List(TokenKind.Underscore, TokenKind.MathSymbol))(kindsOf("_\u2286"))
  }

  test("MathSymbol.06") {
    // U+00D7 MULTIPLICATION SIGN, one of the four math symbols in Latin-1.
    assertResult(List(TokenKind.MathSymbol))(kindsOf("\u00D7"))
  }

  test("MathSymbol.07") {
    // U+21D0 LEFTWARDS DOUBLE ARROW, in the Arrows block.
    assertResult(List(TokenKind.MathSymbol))(kindsOf("\u21D0"))
  }

  test("Underscore.01") {
    assertResult(List(TokenKind.Underscore, TokenKind.ArrowThickR, TokenKind.LiteralInt))(kindsOf("_=> 2"))
  }

  test("Underscore.02") {
    assertResult(List(TokenKind.Underscore, TokenKind.Equal, TokenKind.LiteralInt))(kindsOf("_= 1"))
  }

  test("Underscore.03") {
    assertResult(List(TokenKind.Underscore, TokenKind.ArrowThinL, TokenKind.NameLowercase))(kindsOf("_<- xs"))
  }

  test("Underscore.04") {
    assertResult(List(TokenKind.Underscore, TokenKind.ArrowThinRWhitespace, TokenKind.LiteralInt))(kindsOf("_-> 1"))
  }

  test("Underscore.05") {
    // An underscore is not part of an ASCII operator.
    assertResult(List(TokenKind.Underscore, TokenKind.AsciiOperator))(kindsOf("_+++"))
  }

  test("Underscore.06") {
    // An underscore before a letter is part of the name.
    assertResult(List(TokenKind.NameUnderscore, TokenKind.NameUnderscore, TokenKind.NameUnderscore))(kindsOf("_x _\u03B1 _X"))
  }

  test("ByteOrderMark.01") {
    // A byte order mark at the start of a source is skipped. It is not part of the first token and has no column.
    val tokens = tokensOf("\uFEFFdef")
    assertResult(List(TokenKind.KeywordDef))(tokens.map(_.kind))
    assertResult(List("def"))(tokens.map(_.text))
    assertResult(List(1))(tokens.map(_.start.colOneIndexed.toInt))
  }

  test("ByteOrderMark.02") {
    // A source that is only a byte order mark has no tokens.
    assertResult(Nil)(kindsOf("\uFEFF"))
  }

  test("ReservedSymbol.01") {
    // A reserved symbol may not be part of a name.
    assert("\u2190\u2192\u21D2".forall(c => CharClass.isReservedSymbol(c) && !CharClass.isNameChar(c) && !CharClass.isMathSymbol(c) && !CharClass.isAsciiOperatorChar(c)))
  }

  test("KeywordReserved.01") {
    assertResult(List(TokenKind.KeywordReserved("Dat"), TokenKind.KeywordReserved("XRec"), TokenKind.KeywordReserved("XVar")))(kindsOf("Dat XRec XVar"))
  }

  test("KeywordReserved.02") {
    // A reserved word is a whole word: a longer name that starts with one is an ordinary name.
    assertResult(List(TokenKind.NameUppercase, TokenKind.NameUppercase, TokenKind.NameUppercase, TokenKind.NameUppercase))(kindsOf("Data Dat1 XRecord XVars"))
  }

  test("KeywordReserved.03") {
    // A reserved word is case-sensitive. In particular, `XVar` is not the keyword `xvar`.
    assertResult(List(TokenKind.NameLowercase, TokenKind.NameLowercase, TokenKind.KeywordXvar))(kindsOf("dat xrec xvar"))
  }

  /** Returns the kinds of the tokens of `s`, without the final [[TokenKind.Eof]]. */
  private def kindsOf(s: String): List[TokenKind] =
    tokensOf(s).map(_.kind)

  /** Returns the tokens of `s`, without the final [[TokenKind.Eof]]. */
  private def tokensOf(s: String): List[Token] = {
    val src = Source.fromString(SourceName.PathName(CompilerConstants.VirtualTestFile), Origin.User, SecurityContext.Unrestricted, s)
    val (tokens, _) = Lexer.lex(src)
    tokens.tokens.toList.filterNot(_.kind == TokenKind.Eof)
  }

}
