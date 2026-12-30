/*
 * Copyright 2023 Herluf Baggesen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.errors

import ca.uwaterloo.flix.language.ast.{SourceLocation, TypedAst}
import ca.uwaterloo.flix.language.{CompilationMessage, CompilationMessageKind}
import ca.uwaterloo.flix.util.{Formatter, InternalCompilerException}

sealed trait LexerError extends CompilationMessage {
  val kind: CompilationMessageKind = CompilationMessageKind.LexerError
}

object LexerError {

  /**
    * An error raised when a digit is expected in a number (e.g. `1.` or `1.2e`).
    *
    * @param loc The location where a digit is expected.
    */
  case class ExpectedDigit(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E3736

    def summary: String = "Expected digit (0-9)."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Expected digit (0-9).
         |
         |${src(loc, "expected digit")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when a hexadecimal digit is expected in a number (e.g. `0x` or `0xFF_`).
    *
    * @param loc The location where a hexadecimal digit is expected.
    */
  case class ExpectedHexDigit(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E3849

    def summary: String = "Expected hexadecimal digit (0-9, a-f, A-F)."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Expected hexadecimal digit (0-9, a-f, A-F).
         |
         |${src(loc, "expected hexadecimal digit")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when a period has whitespace before it.
    * This is problematic because we want to disallow tokens like: "Rectangle   .Shape".
    *
    * @param loc The location of the '.'.
    */
  case class FreeDot(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E3952

    def summary: String = "Unexpected whitespace before '.'."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unexpected whitespace before '.'.
         |
         |${src(loc, "unexpected whitespace")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when a hexadecimal number suffix is unrecognized.
    *
    * @param loc The location of the start of the suffix.
    */
  case class IncorrectHexNumberSuffix(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4063

    def summary: String = "Unexpected hexadecimal number suffix."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unexpected hexadecimal number suffix.
         |
         |${src(loc, "unexpected suffix")}
         |
         |${underline("Explanation:")} Hexadecimal literals require a valid type suffix.
         |
         |  Type      Suffix    Example
         |  Int8      i8        let x: Int8 = 0xFFi8
         |  Int16     i16       let x: Int16 = 0xFFi16
         |  Int32     i32       let x: Int32 = 0xFFi32
         |  Int64     i64       let x: Int64 = 0xFFi64
         |  BigInt    ii        let x: BigInt = 0xFFii
         |""".stripMargin
    }
  }

  /**
    * An error raised when a number suffix is unrecognized.
    *
    * @param loc The location of the start of the suffix.
    */
  case class IncorrectNumberSuffix(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4176

    def summary: String = "Unexpected number suffix."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unexpected number suffix.
         |
         |${src(loc, "unexpected suffix")}
         |
         |${underline("Explanation:")} Numeric literals require a valid type suffix.
         |
         |  Type        Suffix    Example
         |  Int8        i8        let x: Int8 = 123i8
         |  Int16       i16       let x: Int16 = 123i16
         |  Int32       i32       let x: Int32 = 123i32
         |  Int64       i64       let x: Int64 = 123i64
         |  BigInt      ii        let x: BigInt = 123ii
         |  Float32     f32       let x: Float32 = 1.0f32
         |  Float64     f64       let x: Float64 = 1.0f64
         |  BigDecimal  ff        let x: BigDecimal = 1.0ff
         |""".stripMargin
    }
  }

  /**
    * An error raised when an integer suffix is put on a decimal number.
    *
    * @param loc The location of the start of the suffix.
    */
  case class IntegerSuffixOnFloat(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4289

    def summary: String = "Unexpected integer suffix on decimal number."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unexpected integer suffix on decimal number.
         |
         |${src(loc, "integer suffix not allowed here")}
         |
         |${underline("Explanation:")} Decimal numbers require a float suffix.
         |
         |  Type        Suffix    Example
         |  Float32     f32       let x: Float32 = 1.0f32
         |  Float64     f64       let x: Float64 = 1.0f64
         |  BigDecimal  ff        let x: BigDecimal = 1.0ff
         |""".stripMargin
    }
  }

  /**
    * An error raised when a hexadecimal number is malformed.
    *
    * @param loc The location of `found`.
    */
  case class MalformedHexNumber(found: Char, loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4392

    def summary: String = s"Malformed hexadecimal number: unexpected '$found'."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Malformed hexadecimal number: unexpected '${red(found.toString)}'.
         |
         |${src(loc, "unexpected character")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when a number is malformed.
    *
    * @param loc The location of `found`.
    */
  case class MalformedNumber(found: Char, loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4405

    def summary: String = s"Malformed number: unexpected '$found'."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Malformed number: unexpected '${red(found.toString)}'.
         |
         |${src(loc, "unexpected character")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when a reserved symbol is encountered.
    *
    * A reserved symbol looks like a piece of syntax, but is not that syntax (e.g. `→` and `->`).
    *
    * @param found The reserved symbol.
    * @param loc   The location of `found`.
    */
  case class ReservedSymbol(found: Char, loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4456

    def summary: String = s"Reserved symbol ${showCodePoint(found.toInt)}."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Reserved symbol ${red(showCodePoint(found.toInt))}.
         |
         |${src(loc, "reserved symbol")}
         |
         |${underline("Explanation:")} The symbol looks like '${cyan(asciiForm)}', but it is a different character.
         |Write '${cyan(asciiForm)}' instead.
         |""".stripMargin
    }

    /** The syntax that `found` looks like. */
    private def asciiForm: String = found match {
      case '\u2190' => "<-"
      case '\u2192' => "->"
      case '\u21D2' => "=>"
      case _ => throw InternalCompilerException(s"Unexpected reserved symbol: '$found'.", loc)
    }
  }

  /**
    * An error raised when an unexpected character, such as €, is encountered.
    *
    * @param found The code point of the unexpected character.
    * @param loc   The location of `found`.
    */
  case class UnexpectedChar(found: Int, loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4518

    def summary: String = s"Unexpected character ${showCodePoint(found)}."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      val explanation = explain(found).map(s => s"\n\n${underline("Explanation:")} $s").getOrElse("")
      s""">> Unexpected character ${red(showCodePoint(found))}.
         |
         |${src(loc, "unexpected character")}$explanation
         |""".stripMargin
    }
  }

  /**
    * An error raised when an unterminated block comment is encountered.
    *
    * @param loc The location of the block comment.
    */
  case class UnterminatedBlockComment(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4629

    def summary: String = "Unterminated block comment."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unterminated block comment.
         |
         |${src(loc, "missing closing '*/'")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when an unterminated built-in function is encountered.
    *
    * @param loc The location of the built-in.
    */
  case class UnterminatedBuiltIn(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4736

    def summary: String = "Unterminated built-in."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unterminated built-in.
         |
         |${src(loc, "missing closing '%%'")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when an unterminated character literal is encountered.
    *
    * @param loc The location of the character literal.
    */
  case class UnterminatedChar(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4843

    def summary: String = "Unterminated character literal."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unterminated character literal.
         |
         |${src(loc, "missing closing `'`")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when an unterminated regex is encountered.
    *
    * @param loc The location of the regex.
    */
  case class UnterminatedRegex(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E4956

    def summary: String = "Unterminated regex literal."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unterminated regex literal.
         |
         |${src(loc, "missing closing `\"`")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when an unterminated string is encountered.
    *
    * @param loc The location of the string.
    */
  case class UnterminatedString(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E5067

    def summary: String = "Unterminated string literal."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unterminated string literal.
         |
         |${src(loc, "missing closing `\"`")}
         |""".stripMargin
    }
  }

  /**
    * An error raised when an unterminated string interpolation is encountered.
    *
    * @param loc The location of the opening `{`.
    */
  case class UnterminatedStringInterpolation(loc: SourceLocation) extends LexerError {
    def code: ErrorCode = ErrorCode.E5178

    def summary: String = "Unterminated string interpolation."

    def message(formatter: Formatter)(implicit root: Option[TypedAst.Root]): String = {
      import formatter.*
      s""">> Unterminated string interpolation.
         |
         |${src(loc, "missing closing `}`")}
         |""".stripMargin
    }
  }

  /**
    * Returns a description of the code point `cp`.
    *
    * A printable ASCII character is quoted (e.g. `'%'`). Any other character is given by its
    * code point and its Unicode name (e.g. `U+03B1 GREEK SMALL LETTER ALPHA`), and is not
    * printed itself, since it may be invisible or may not render in the terminal.
    */
  private def showCodePoint(cp: Int): String =
    // The printable ASCII characters are U+0020 (space) to U+007E (tilde).
    if (32 <= cp && cp <= 126) {
      s"'${cp.toChar}'"
    } else {
      val hex = f"U+$cp%04X"
      // The name is `null` if the code point is unassigned.
      Option(Character.getName(cp)).map(name => s"$hex $name").getOrElse(hex)
    }

  /**
    * Optionally returns an explanation of why the code point `cp` is unexpected, and what to write instead.
    *
    * Explains the characters that are easy to enter by mistake and hard to tell from a valid character:
    * whitespace other than space, tab and newline (e.g. U+00A0 NO-BREAK SPACE), and the fullwidth forms
    * of the ASCII characters (e.g. U+FF0B FULLWIDTH PLUS SIGN), and the Greek letters that are not allowed in
    * names, i.e. omicron and the capital letters (e.g. U+03A9 GREEK CAPITAL LETTER OMEGA).
    */
  private def explain(cp: Int): Option[String] =
    if (Character.isWhitespace(cp) || Character.isSpaceChar(cp)) {
      Some("The character is whitespace, but only a space, a tab and a newline can separate tokens. Replace it with a space.")
    } else if (0xFF01 <= cp && cp <= 0xFF5E) {
      // The fullwidth forms U+FF01 to U+FF5E are the ASCII characters U+0021 to U+007E, in the same order.
      val ascii = (cp - 0xFEE0).toChar
      Some(s"The character is the fullwidth form of '$ascii'. Write '$ascii' instead.")
    } else if (cp == 0x03BF) {
      Some("Omicron is not allowed in names because it looks like the letter o.")
    } else if (Character.UnicodeBlock.of(cp) == Character.UnicodeBlock.GREEK && Character.isUpperCase(cp)) {
      Some("Only lowercase Greek letters can be used in names.")
    } else {
      None
    }

}
