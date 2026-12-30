/*
 * Copyright 2024 Herluf Baggesen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.shared.Source
import ca.uwaterloo.flix.language.dbg.AstPrinter.DebugTokens
import ca.uwaterloo.flix.language.errors.LexerError
import ca.uwaterloo.flix.util.{ParOps, StringCursor}
import ca.uwaterloo.flix.util.collection.PrefixTree

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * A lexer that is able to tokenize multiple `Source`s in parallel.
  * This lexer is resilient, meaning that when an unrecognized character is encountered,
  * the lexer will simply produce a token of kind `TokenKind.Err` an move on instead of halting.
  * There are some unrecoverable errors though, for example unterminated block-comments or unclosed
  * string literals. In these cases a `TokenKind.Err` will still be produced but it will contain the
  * rest of the source text.
  *
  * See `LexerError` for all error states.
  */
object Lexer {

  /**
    * The character classes of the lexer.
    *
    * Every decision the lexer makes about what a single character may be part of is made here.
    */
  object CharClass {

    /** Returns `true` if `c` is an ASCII letter. */
    def isLetter(c: Char): Boolean =
      ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')

    /** Returns `true` if `c` is an ASCII digit. */
    def isDigit(c: Char): Boolean =
      '0' <= c && c <= '9'

    /** Returns `true` if `c` is a hexadecimal digit. */
    def isHexDigit(c: Char): Boolean =
      '0' <= c && c <= '9' || 'a' <= c && c <= 'f' || 'A' <= c && c <= 'F'

    /**
      * Returns `true` if `c` separates tokens, i.e. is a space, a tab, a line feed or a carriage return.
      *
      * No other character is whitespace. In particular, a Unicode space (e.g. U+2003 EM SPACE) is not.
      */
    def isWhitespace(c: Char): Boolean =
      c == ' ' || c == '\t' || c == '\n' || c == '\r'

    /**
      * Returns `true` if `c` is allowed as the first char of a name (see [[isNameChar]]).
      *
      * Every such char is either lowercase or uppercase.
      */
    def isFirstNameChar(c: Char): Boolean =
      isLetter(c)

    /** Returns `true` if `c` is allowed inside a name (see [[isFirstNameChar]]). */
    def isNameChar(c: Char): Boolean =
      isLetter(c) || isDigit(c) || c == '_' || c == '!' || c == '$'

    /**
      * Returns `true` if `c` is a math name (e.g. "⊆", "×" and "↦"), see [[MathNameRanges]].
      *
      * A math name is exactly one such char, optionally after a `_`.
      */
    def isMathNameChar(c: Char): Boolean =
      c >= 0x80 && (MathNameBits(c >> 6) & (1L << (c & 63))) != 0

    /**
      * The math names, as inclusive ranges: `first, last, first, last, ...`.
      *
      * A char is a math name if it is not ASCII, is not a reserved symbol (see [[isReservedSymbol]]), and
      *   - lies in the Arrows block (U+2190 to U+21FF), or
      *   - lies in the Mathematical Operators block (U+2200 to U+22FF), or
      *   - is a math symbol (general category Sm) that is its own NFKC normalization.
      *
      * The last condition leaves out the copies of other chars (e.g. U+FF0B FULLWIDTH PLUS SIGN).
      *
      * The table is computed from Unicode 17.0 and is pinned here: the names of a program must not
      * depend on the version of Unicode that the JVM running the compiler has. `TestLexer` checks
      * that the table agrees with the rule.
      */
    private val MathNameRanges: Array[Int] = Array(
      0x00AC, 0x00AC, // NOT SIGN
      0x00B1, 0x00B1, // PLUS-MINUS SIGN
      0x00D7, 0x00D7, // MULTIPLICATION SIGN
      0x00F7, 0x00F7, // DIVISION SIGN
      0x03F6, 0x03F6, // GREEK REVERSED LUNATE EPSILON SYMBOL
      0x0606, 0x0608, // ARABIC-INDIC CUBE ROOT .. ARABIC RAY
      0x2044, 0x2044, // FRACTION SLASH
      0x2052, 0x2052, // COMMERCIAL MINUS SIGN
      0x2118, 0x2118, // SCRIPT CAPITAL P
      0x2141, 0x2144, // TURNED SANS-SERIF CAPITAL G .. TURNED SANS-SERIF CAPITAL Y
      0x214B, 0x214B, // TURNED AMPERSAND
      0x2191, 0x2191, // UPWARDS ARROW
      0x2193, 0x21D1, // DOWNWARDS ARROW .. UPWARDS DOUBLE ARROW
      0x21D3, 0x22FF, // DOWNWARDS DOUBLE ARROW .. Z NOTATION BAG MEMBERSHIP
      0x2320, 0x2321, // TOP HALF INTEGRAL .. BOTTOM HALF INTEGRAL
      0x237C, 0x237C, // RIGHT ANGLE WITH DOWNWARDS ZIGZAG ARROW
      0x239B, 0x23B3, // LEFT PARENTHESIS UPPER HOOK .. SUMMATION BOTTOM
      0x23DC, 0x23E1, // TOP PARENTHESIS .. BOTTOM TORTOISE SHELL BRACKET
      0x25B7, 0x25B7, // WHITE RIGHT-POINTING TRIANGLE
      0x25C1, 0x25C1, // WHITE LEFT-POINTING TRIANGLE
      0x25F8, 0x25FF, // UPPER LEFT TRIANGLE .. LOWER RIGHT TRIANGLE
      0x266F, 0x266F, // MUSIC SHARP SIGN
      0x27C0, 0x27C4, // THREE DIMENSIONAL ANGLE .. OPEN SUPERSET
      0x27C7, 0x27E5, // OR WITH DOT INSIDE .. WHITE SQUARE WITH RIGHTWARDS TICK
      0x27F0, 0x27FF, // UPWARDS QUADRUPLE ARROW .. LONG RIGHTWARDS SQUIGGLE ARROW
      0x2900, 0x2982, // RIGHTWARDS TWO-HEADED ARROW WITH VERTICAL STROKE .. Z NOTATION TYPE COLON
      0x2999, 0x29D7, // DOTTED FENCE .. BLACK HOURGLASS
      0x29DC, 0x29FB, // INCOMPLETE INFINITY .. TRIPLE PLUS
      0x29FE, 0x2A0B, // TINY .. SUMMATION WITH INTEGRAL
      0x2A0D, 0x2A73, // FINITE PART INTEGRAL .. EQUALS SIGN ABOVE TILDE OPERATOR
      0x2A77, 0x2ADB, // EQUALS SIGN WITH TWO DOTS ABOVE AND TWO DOTS BELOW .. TRANSVERSAL INTERSECTION
      0x2ADD, 0x2AFF, // NONFORKING .. N-ARY WHITE VERTICAL BAR
      0x2B30, 0x2B44, // LEFT ARROW WITH SMALL CIRCLE .. RIGHTWARDS ARROW THROUGH SUPERSET
      0x2B47, 0x2B4C, // REVERSE TILDE OPERATOR ABOVE RIGHTWARDS ARROW .. RIGHTWARDS ARROW ABOVE REVERSE TILDE OPERATOR
    )

    /** A bit for every char: the bit of `c` is set if `c` is a math name. */
    private val MathNameBits: Array[Long] = {
      val bits = new Array[Long](0x10000 / 64)
      for (i <- MathNameRanges.indices by 2; c <- MathNameRanges(i) to MathNameRanges(i + 1)) {
        bits(c >> 6) |= 1L << (c & 63)
      }
      bits
    }

    /**
      * Returns `true` if `c` is a reserved symbol: `←` (U+2190), `→` (U+2192) or `⇒` (U+21D2).
      *
      * A reserved symbol looks like a piece of syntax (`<-`, `->` and `=>`), but is not that syntax.
      * It must never be allowed in a name, since a name would hide the mistake.
      */
    def isReservedSymbol(c: Char): Boolean =
      c == '\u2190' || c == '\u2192' || c == '\u21D2'

    /** Returns `true` if `c` is allowed in a user defined operator (e.g. "<*>"). */
    def isUserOp(c: Char): Boolean = {
      c match {
        case '+' => true
        case '-' => true
        case '*' => true
        case '<' => true
        case '>' => true
        case '=' => true
        case '!' => true
        case '&' => true
        case '|' => true
        case '^' => true
        case '$' => true
        case _ => false
      }
    }

    /** Returns `true` if `c` is allowed inside the name of a built-in (e.g. "%%BUILT_IN%%"). */
    def isBuiltInChar(c: Char): Boolean =
      (isLetter(c) && c.isUpper) || isDigit(c) || c == '_'

    /** Returns `true` if `c` is allowed in the name of an annotation (e.g. "@Test"). */
    def isAnnotationChar(c: Char): Boolean =
      isLetter(c)

    /**
      * Returns `true` if `c` is recognized by `[0-9a-zA-Z._]`.
      *
      * A run of such chars after a number is part of the (malformed) number.
      */
    def isNumberLikeChar(c: Char): Boolean =
      isDigit(c) || isLetter(c) || c == '.' || c == '_'

  }

  /** A median chars per token estimation used for the initial size of the token array buffer. */
  private val CharsPerToken: Int = {
    // As of September 2025 the standard library has a median of 6.9.
    8
  }

  /** A tokens per semantic token estimation used for the initial size of the semantic token array buffer. */
  private val TokensPerSemanticToken: Int = 4

  /** Keywords - tokens consumed as long as no name-like char follows. */
  private val Keywords: PrefixTree.Node[TokenKind] = {
    // N.B.: `advanceIfInTree` takes the longest match, regardless of the ordering here.
    val keywords = Array(
      ("Array#", TokenKind.ArrayHash),
      ("Global", TokenKind.KeywordGlobal),
      ("List#", TokenKind.ListHash),
      ("Map#", TokenKind.MapHash),
      ("Set#", TokenKind.SetHash),
      ("Univ", TokenKind.KeywordUniv),
      ("Vector#", TokenKind.VectorHash),
      ("alias", TokenKind.KeywordAlias),
      ("and", TokenKind.KeywordAnd),
      ("as", TokenKind.KeywordAs),
      ("case", TokenKind.KeywordCase),
      ("catch", TokenKind.KeywordCatch),
      ("checked_cast", TokenKind.KeywordCheckedCast),
      ("checked_ecast", TokenKind.KeywordCheckedECast),
      ("choose", TokenKind.KeywordChoose),
      ("choose*", TokenKind.KeywordChooseStar),
      ("def", TokenKind.KeywordDef),
      ("discard", TokenKind.KeywordDiscard),
      ("eff", TokenKind.KeywordEff),
      ("else", TokenKind.KeywordElse),
      ("ematch", TokenKind.KeywordEMatch),
      ("enum", TokenKind.KeywordEnum),
      ("false", TokenKind.KeywordFalse),
      ("fix", TokenKind.KeywordFix),
      ("forA", TokenKind.KeywordForA),
      ("forM", TokenKind.KeywordForM),
      ("forall", TokenKind.KeywordForall),
      ("force", TokenKind.KeywordForce),
      ("foreach", TokenKind.KeywordForeach),
      ("from", TokenKind.KeywordFrom),
      ("handler", TokenKind.KeywordHandler),
      ("if", TokenKind.KeywordIf),
      ("import", TokenKind.KeywordImport),
      ("inject", TokenKind.KeywordInject),
      ("instance", TokenKind.KeywordInstance),
      ("instanceof", TokenKind.KeywordInstanceOf),
      ("into", TokenKind.KeywordInto),
      ("lazy", TokenKind.KeywordLazy),
      ("let", TokenKind.KeywordLet),
      ("match", TokenKind.KeywordMatch),
      ("mod", TokenKind.KeywordMod),
      ("mut", TokenKind.KeywordMut),
      ("new", TokenKind.KeywordNew),
      ("not", TokenKind.KeywordNot),
      ("null", TokenKind.KeywordNull),
      ("open_variant", TokenKind.KeywordOpenVariant),
      ("open_variant_as", TokenKind.KeywordOpenVariantAs),
      ("or", TokenKind.KeywordOr),
      ("par", TokenKind.KeywordPar),
      ("pquery", TokenKind.KeywordPQuery),
      ("project", TokenKind.KeywordProject),
      ("psolve", TokenKind.KeywordPSolve),
      ("pub", TokenKind.KeywordPub),
      ("query", TokenKind.KeywordQuery),
      ("redef", TokenKind.KeywordRedef),
      ("region", TokenKind.KeywordRegion),
      ("restrictable", TokenKind.KeywordRestrictable),
      ("run", TokenKind.KeywordRun),
      ("rvadd", TokenKind.KeywordRvadd),
      ("rvand", TokenKind.KeywordRvand),
      ("rvnot", TokenKind.KeywordRvnot),
      ("rvsub", TokenKind.KeywordRvsub),
      ("sealed", TokenKind.KeywordSealed),
      ("select", TokenKind.KeywordSelect),
      ("solve", TokenKind.KeywordSolve),
      ("spawn", TokenKind.KeywordSpawn),
      ("static", TokenKind.KeywordStatic),
      ("struct", TokenKind.KeywordStruct),
      ("super", TokenKind.KeywordSuper),
      ("throw", TokenKind.KeywordThrow),
      ("trait", TokenKind.KeywordTrait),
      ("true", TokenKind.KeywordTrue),
      ("try", TokenKind.KeywordTry),
      ("type", TokenKind.KeywordType),
      ("unchecked_cast", TokenKind.KeywordUncheckedCast),
      ("unsafe", TokenKind.KeywordUnsafe),
      ("use", TokenKind.KeywordUse),
      ("val", TokenKind.KeywordVal),
      ("where", TokenKind.KeywordWhere),
      ("with", TokenKind.KeywordWith),

      ("xor", TokenKind.KeywordXor),
      ("xvar", TokenKind.KeywordXvar),
      ("yield", TokenKind.KeywordYield),
    )
    PrefixTree.mk(keywords)
  }

  /** Simple tokens - tokens consumed no matter the following char. */
  private val SimpleTokens: PrefixTree.Node[TokenKind] = {
    // N.B.: `advanceIfInTree` takes the longest match, regardless of the ordering here.
    val simpleTokens = Array(
      ("#", TokenKind.Hash),
      ("#(", TokenKind.HashParenL),
      ("#{", TokenKind.HashCurlyL),
      ("#|", TokenKind.HashBar),
      ("(", TokenKind.ParenL),
      (")", TokenKind.ParenR),
      (",", TokenKind.Comma),
      (";", TokenKind.Semi),
      ("???", TokenKind.HoleAnonymous),
      ("[", TokenKind.BracketL),
      ("\\", TokenKind.Backslash),
      ("]", TokenKind.BracketR),
      ("`", TokenKind.Tick),
      ("{", TokenKind.CurlyL),
      ("|#", TokenKind.BarHash),
      ("}", TokenKind.CurlyR),
      ("~", TokenKind.Tilde),
    )
    PrefixTree.mk(simpleTokens)
  }

  /** Returns `true` if `s` lexes as a keyword rather than as a name. */
  def isKeyword(s: String): Boolean =
    Keywords.getNode(s).exists(_.getValue.isDefined)

  /** Operators - tokens consumed as long as no operator-like char follows (see [[CharClass.isUserOp]]). */
  private val Operators: PrefixTree.Node[TokenKind] = {
    // N.B.: `advanceIfInTree` takes the longest match, regardless of the ordering here.
    val simpleTokens = Array(
      ("!", TokenKind.Bang),
      ("!=", TokenKind.BangEqual),
      ("&", TokenKind.Ampersand),
      ("*", TokenKind.Star),
      ("+", TokenKind.Plus),
      ("-", TokenKind.Minus),
      (":", TokenKind.Colon),
      (":-", TokenKind.ColonMinus),
      ("::", TokenKind.ColonColon),
      (":::", TokenKind.ColonColonColon),
      ("<", TokenKind.AngleL),
      ("<+>", TokenKind.AngledPlus),
      ("<-", TokenKind.ArrowThinL),
      ("<=", TokenKind.AngleLEqual),
      ("<=>", TokenKind.AngledEqual),
      ("=", TokenKind.Equal),
      ("==", TokenKind.EqualEqual),
      ("=>", TokenKind.ArrowThickR),
      (">", TokenKind.AngleR),
      (">=", TokenKind.AngleREqual),
      ("^", TokenKind.Caret),
      ("|", TokenKind.Bar),
    )
    PrefixTree.mk(simpleTokens)
  }

  /** The internal state of the lexer as it tokenizes a single source. */
  private class State(val src: Source) {

    /** A string cursor on `src.data`. */
    val sc: StringCursor = new StringCursor(src.data)

    /** The first position of the token that is currently being lexed. */
    var startPos: SourcePosition = SourcePosition.mkFromZeroIndexed(sc.getLine, sc.getColumn.toShort)

    /** The first offset of the token that is currently being lexed. */
    var startOffset: Int = sc.getIndex

    /** Set `start` to the current position. */
    def resetStart(): Unit = {
      startPos = SourcePosition.mkFromZeroIndexed(sc.getLine, sc.getColumn.toShort)
      startOffset = sc.getIndex
    }

    /** The sequence of tokens produced by the lexer. */
    val tokens: mutable.ArrayBuffer[Token] = {
      // The needed size is guessed based on the chars per token estimate, reducing the amount of enlargements.
      new mutable.ArrayBuffer(initialSize = src.data.length / CharsPerToken)
    }

    /** The subsequence of `tokens` that is semantic (see [[TokenKind.isSemantic]]), collected as the tokens are produced. */
    val semanticTokens: mutable.ArrayBuffer[Token] = {
      // The needed size is guessed based on the tokens per semantic token estimate.
      new mutable.ArrayBuffer(initialSize = src.data.length / CharsPerToken / TokensPerSemanticToken)
    }

    /** The list of errors in the `tokens` array. */
    val errors: mutable.ArrayBuffer[LexerError] = new mutable.ArrayBuffer[LexerError]()

  }

  /** Run the lexer on multiple `Source`s in parallel. */
  def run(root: ReadAst.Root, oldTokens: Map[Source, SourceTokens], changeSet: ChangeSet)(implicit flix: Flix): (Map[Source, SourceTokens], List[LexerError]) =
    flix.phase("Lexer") {
      // Compute the stale and fresh sources.
      val (stale, fresh) = changeSet.partition(root.sources, oldTokens)

      // Schedule the biggest sources first to increase throughput.
      def priorityOf(src: Source): Int = -src.data.length

      // Lex each stale source file in parallel.
      val (results, errors) = ParOps.parMapWithPriority(stale.keys, priorityOf) {
        src =>
          val (tokens, errors) = lex(src)
          (src -> tokens, errors)
      }.unzip

      // Construct a map from each source to its tokens.
      val all = fresh.concat(results)
      (all, errors.flatten.toList)
    }

  /** Lexes a single source (file) into its tokens and its semantic tokens. */
  def lex(src: Source): (SourceTokens, List[LexerError]) = {
    implicit val s: State = new State(src)
    while (!eof()) {
      s.sc.advanceWhile(CharClass.isWhitespace)
      if (!eof()) {
        s.resetStart()
        val k = scanToken()
        addToken(k)
      }
    }

    // Add a virtual eof token at the last position.
    s.resetStart()
    addToken(TokenKind.Eof)

    (SourceTokens(s.tokens.toArray, s.semanticTokens.toArray), s.errors.toList)
  }

  /** Checks if the current position has landed on end-of-file. */
  private def eof()(implicit s: State): Boolean =
    s.sc.isEof

  /**
    * Consumes the text between `s.start` and `s.offset` to produce a token.
    * Afterwards `s.start` is reset to the next position after the previous token.
    */
  private def addToken(kind: TokenKind)(implicit s: State): Unit = {
    val (b, e) = getRangeFromStart()
    val token = Token(kind, s.src, s.startOffset, s.sc.getIndex, b, e)
    s.tokens.append(token)
    if (kind.isSemantic) {
      s.semanticTokens.append(token)
    }
    s.resetStart()
  }

  /** Wraps `error` in [[TokenKind]] and pushes the error to [[State]]. */
  private def mkErrorKind(error: LexerError)(implicit s: State): TokenKind = {
    s.errors.append(error)
    TokenKind.Err(error)
  }

  /**
    * Scans the source for the next available token.
    * This is the heart of the lexer implementation.
    * `scanToken` determines what TokenKind the next
    * available token should be by looking at the coming character in source.
    * This requires potentially infinite look-ahead for things like block-comments and formatted
    * strings, but in many cases one or two characters is enough.
    */
  private def scanToken()(implicit s: State): TokenKind = {
    // Beware that the order of these match cases affect both behaviour and performance.
    // If the order needs to change, make sure to run tests and benchmarks.

    acceptIfSimpleToken() match {
      case Some(token) => return token
      case None => // nop
    }

    acceptIfOperator() match {
      case Some(token) => return token
      case None => // nop
    }

    acceptIfKeyword() match {
      case Some(token) => return token
      case None => // nop
    }

    s.sc.peekAndAdvance() match {
      case 'd' if s.sc.peekIs(_ == '"', outOfBounds = false) => TokenKind.DebugInterpolator
      case 'r' if s.sc.advanceIfMatch("egex\"") => acceptRegex()
      case c if CharClass.isFirstNameChar(c) => acceptName(c.isUpper)
      case '.' =>
        if (s.sc.nth(-2).exists(CharClass.isWhitespace)) {
          // If the dot is prefixed with whitespace we treat that as an error.
          mkErrorKind(LexerError.FreeDot(sourceLocationAtStart()))
        } else if (s.sc.peekIs(CharClass.isWhitespace, outOfBounds = false)) {
          // A dot with trailing whitespace is it's own TokenKind.
          // That way we can use that as a terminator for fixpoint constraints,
          // without clashing with qualified names.
          // For example this is not allowed "Shape.    Rectangle".
          TokenKind.DotWhiteSpace
        } else {
          TokenKind.Dot
        }
      case '%' if s.sc.advanceIfMatch('%') => acceptBuiltIn()
      case '$' =>
        if (s.sc.peekIs(CharClass.isFirstNameChar, outOfBounds = false)) {
          acceptEscapedName()
        } else if (s.sc.peekIs(CharClass.isUserOp, outOfBounds = false)) {
          acceptUserDefinedOp()
        } else {
          TokenKind.Dollar
        }
      case '\"' => acceptString()
      case '\'' => acceptChar()
      case '/' =>
        if (s.sc.advanceIfMatch('/')) {
          acceptLineOrDocComment()
        } else if (s.sc.advanceIfMatch('*')) {
          acceptBlockComment()
        } else TokenKind.Slash
      case '@' =>
        if (s.sc.peekIs(CharClass.isAnnotationChar, outOfBounds = false)) {
          acceptAnnotation()
        } else {
          TokenKind.At
        }
      case '?' if s.sc.peekIs(CharClass.isFirstNameChar, outOfBounds = false) => acceptNamedHole()
      case '-' if s.sc.peekIs(_ == '>', outOfBounds = false) && s.sc.nthIs(1, c => !CharClass.isUserOp(c), outOfBounds = true) =>
        s.sc.advance() // Consume '>'
        // If any whitespace exists around the `->`, it is `ArrowThinR`. Otherwise it is `StructArrow`.
        // Examples:
        // a->b:   StructArrow
        // a ->b:  ArrowThinR
        // a-> b:  ArrowThinR
        // a -> b: ArrowThinR
        if (s.sc.nthIs(-3, CharClass.isWhitespace, outOfBounds = true) || s.sc.peekIs(CharClass.isWhitespace, outOfBounds = true)) {
          TokenKind.ArrowThinRWhitespace
        } else {
          TokenKind.ArrowThinRTight
        }
      // A math name is exactly one char: two adjacent math chars are two names.
      case c if CharClass.isMathNameChar(c) => TokenKind.NameMath
      case '_' =>
        if (!eof()) {
          val p = s.sc.peek
          if (CharClass.isFirstNameChar(p)) {
            s.sc.advance()
            acceptName(p.isUpper)
          } else if (CharClass.isMathNameChar(p)) {
            s.sc.advance()
            TokenKind.NameMath
          } else if (CharClass.isUserOp(p)) {
            s.sc.advance()
            acceptUserDefinedOp()
          } else TokenKind.Underscore
        } else TokenKind.Underscore
      case c if CharClass.isDigit(c) =>
        if (c == '0' && s.sc.advanceIfMatch('x')) {
          acceptHexNumber()
        } else {
          acceptNumber()
        }
      case c if CharClass.isUserOp(c) => acceptUserDefinedOp()
      case c if CharClass.isReservedSymbol(c) => mkErrorKind(LexerError.ReservedSymbol(c, sourceLocationFromStart()))
      case c =>
        // Consume the other half of a surrogate pair, so that the character is reported once.
        val codePoint = if (c.isHighSurrogate && s.sc.peekIs(_.isLowSurrogate, outOfBounds = false)) {
          Character.toCodePoint(c, s.sc.peekAndAdvance())
        } else {
          c.toInt
        }
        mkErrorKind(LexerError.UnexpectedChar(codePoint, sourceLocationFromStart()))
    }
  }

  /** Advance the current position past an operator if any operator completely matches the current position. */
  private def acceptIfOperator()(implicit s: State): Option[TokenKind] =
    advanceIfInTree(Operators, c => !CharClass.isUserOp(c)) match {
      case Some(TokenKind.ColonColon) =>
        // If any whitespace exists around the `::`, it is `ColonColon`. Otherwise it is `ColonColonTight`.
        // Examples:
        // a::b:   ColonColonTight
        // a ::b:  ColonColon
        // a:: b:  ColonColon
        // a :: b: ColonColon
        if (s.sc.nthIs(-3, CharClass.isWhitespace, outOfBounds = true) || s.sc.peekIs(CharClass.isWhitespace, outOfBounds = true)) {
          Some(TokenKind.ColonColon)
        } else {
          Some(TokenKind.ColonColonTight)
        }
      case res => res
    }

  /** Advance the current position past a simple token if any simple token matches the current position. */
  private def acceptIfSimpleToken()(implicit s: State): Option[TokenKind] =
    advanceIfInTree(SimpleTokens, _ => true)

  /** Advance the current position past a keyword if any keyword completely matches the current word. */
  private def acceptIfKeyword()(implicit s: State): Option[TokenKind] =
    advanceIfInTree(Keywords, c => !CharClass.isNameChar(c))

  /**
    * Advance the current position past a longest match in  `node` if it is followed by a char
    * where `tailCondition(c)` is `true` or is followed by EOF.
    */
  private def advanceIfInTree(node: PrefixTree.Node[TokenKind], tailCondition: Char => Boolean)(implicit s: State): Option[TokenKind] = {
    @tailrec
    def loop(offset: Int, node: PrefixTree.Node[TokenKind]): Option[TokenKind] = {
      // A potential match must be:
      //   - The longest match in the keyword map.
      //   - Followed by a char that matches `tailCondition` (or EOF).
      s.sc.nth(offset) match {
        case Some(c) =>
          node.getNode(c) match {
            case Some(nextNode) =>
              loop(offset + 1, nextNode)
            case None =>
              if (!tailCondition(c)) {
                // Not a full match - Not a keyword.
                return None
              }
              // Full match - A keyword if node has a token.
              val res = node.getValue
              res.foreach(_ => s.sc.advanceN(offset))
              res
          }
        case None =>
          // EOF - A keyword if node has a token.
          val res = node.getValue
          res.foreach(_ => s.sc.advanceN(offset))
          res
      }
    }

    loop(0, node)
  }

  /** Moves current position past a built-in function (e.g. "%%BUILT_IN%%"). */
  private def acceptBuiltIn()(implicit s: State): TokenKind = {
    s.sc.advanceWhile(CharClass.isBuiltInChar)
    if (s.sc.advanceIfMatch("%%")) {
      TokenKind.BuiltIn
    } else {
      mkErrorKind(LexerError.UnterminatedBuiltIn(sourceLocationFromStart()))
    }
  }

  /**
    * Moves the current position past all pairs of `\` and any other character, returning
    * true if any '\' are seen.
    *
    * This is useful to avoid `\'` and `\"` ending the lexing of literals, and to
    * determine whether a '$' before a '{' is escaped or a string interpolation indicator.
    */
  private def consumeSingleEscapes()(implicit s: State): Boolean =
    if (s.sc.advanceIfMatch('\\')) {
      s.sc.advance()
      while (s.sc.advanceIfMatch('\\')) {
        s.sc.advance()
      }
      true
    } else {
      false
    }

  /**
    * Moves current position past a name (both upper- and lower-case).
    * There are edge cases of variable holes (e.g. "x?"), and java names (e.g. "Map$Entry"),
    * which is the reason this function will return a `TokenKind`.
    */
  private def acceptName(isUpper: Boolean)(implicit s: State): TokenKind = {
    s.sc.advanceWhile(CharClass.isNameChar)
    if (s.sc.advanceIfMatch('?')) {
      TokenKind.HoleVariable
    } else if (isUpper) {
      TokenKind.NameUppercase
    } else {
      TokenKind.NameLowercase
    }
  }

  /** Moves current position past a named hole (e.g. "?foo"). */
  private def acceptNamedHole()(implicit s: State): TokenKind = {
    s.sc.advanceWhile(CharClass.isNameChar)
    TokenKind.HoleNamed
  }

  /** Moves current position past an escaped name (e.g. `$run`). */
  private def acceptEscapedName()(implicit s: State): TokenKind = {
    // Don't include the $ sign in the name.
    s.sc.advanceWhile(CharClass.isNameChar)
    acceptName(isUpper = false)
  }

  /**
    * Moves current position past a user defined operator (e.g. "<*>").
    * A user defined operator may be any combination of length 2 or more
    * of the characters in [[CharClass.isUserOp]].
    */
  private def acceptUserDefinedOp()(implicit s: State): TokenKind = {
    s.sc.advanceWhile(CharClass.isUserOp)
    TokenKind.GenericOperator
  }

  /**
    * Moves current position past a string literal.
    * If the string is unterminated a `TokenKind.Err` is returned.
    */
  private def acceptString()(implicit s: State): TokenKind = {
    var kind: TokenKind = TokenKind.LiteralString
    while (!eof()) {
      val hasEscapes = consumeSingleEscapes()
      var p = if (!eof()) {
        s.sc.peek
      } else {
        return mkErrorKind(LexerError.UnterminatedString(sourceLocationFromStart()))
      }
      // Check for the beginning of a string interpolation.
      val prev = s.sc.nth(-1)
      val isInterpolation = !hasEscapes && prev.contains('$') & p == '{'
      if (isInterpolation) {
        acceptStringInterpolation() match {
          case e@TokenKind.Err(_) => return e
          case k =>
            // Resume regular string literal tokenization by resetting p and prev.
            kind = k
            consumeSingleEscapes()
            if (!eof()) {
              p = s.sc.peek
            } else {
              return mkErrorKind(LexerError.UnterminatedString(sourceLocationFromStart()))
            }
        }
      }
      // Check for termination.
      if (p == '\"') {
        s.sc.advance()
        return kind
      }
      // Check if file ended on a '\', meaning that the string was unterminated.
      if (p == '\n') {
        return mkErrorKind(LexerError.UnterminatedString(sourceLocationFromStart()))
      }
      s.sc.advance()
    }
    mkErrorKind(LexerError.UnterminatedString(sourceLocationFromStart()))
  }

  /**
    * Moves current position past an interpolated expression within a string. (e.g. "Hi ${name}!").
    * This function also handles debug strings like "Value: %{x}".
    * Note that this function works a little differently to the other `accept*` functions
    * since it will produce a number of tokens before returning.
    * This is necessary since it must be able to move past any expressions,
    * including nested string literals, which might also include interpolation.
    * This is done by calling `scanToken` and `addToken` manually like in the top-most `lex`
    * function, while looking for the terminating '}'.
    *
    * Some tricky but valid strings include:
    *   - "Hello ${" // "} world!"
    *   - "My favorite number is ${ { "${"//"}"40 + 2} }!"
    *   - "${"${}"}"
    */
  private def acceptStringInterpolation()(implicit s: State): TokenKind = {
    val startLocation = sourceLocationAtCurrent()
    s.sc.advance() // Consume '{'.
    addToken(TokenKind.LiteralStringInterpolationL)
    // Consume tokens until a terminating '}' is found.
    var blockNestingLevel = 0
    while (!eof()) {
      s.sc.advanceWhile(CharClass.isWhitespace)
      if (!eof()) {
        s.resetStart()
        val kind = scanToken()

        // Handle nested block expressions like `"my favorite number is ${ {40 + 2} }!"`.
        if (kind == TokenKind.CurlyL) {
          blockNestingLevel += 1
        }

        // Check for the terminating '}'.
        if (kind == TokenKind.CurlyR) {
          if (blockNestingLevel == 0) {
            return TokenKind.LiteralStringInterpolationR
          }
          blockNestingLevel -= 1
        }
        addToken(kind)
      }
    }
    mkErrorKind(LexerError.UnterminatedStringInterpolation(startLocation))
  }

  /**
    * Moves current position past a char literal.
    * If the char is unterminated a `TokenKind.Err` is returned.
    * Note that chars might contain unicode hex codes like these '\u00ff'.
    */
  private def acceptChar()(implicit s: State): TokenKind = {
    var prev = ' '
    while (!eof()) {
      consumeSingleEscapes()
      if (s.sc.advanceIfMatch('\'')) {
        return TokenKind.LiteralChar
      }
      prev = s.sc.peekAndAdvance()
    }

    mkErrorKind(LexerError.UnterminatedChar(sourceLocationFromStart()))
  }

  /**
    * Moves current position past a regex literal.
    * If the regex  is unterminated a `TokenKind.Err` is returned.
    */
  private def acceptRegex()(implicit s: State): TokenKind = {
    while (!eof()) {
      consumeSingleEscapes()
      if (s.sc.advanceIfMatch('"')) {
        return TokenKind.LiteralRegex
      }
      s.sc.advance()
    }

    mkErrorKind(LexerError.UnterminatedRegex(sourceLocationFromStart()))
  }

  /** This should be understood as a control effect - fully handled inside [[acceptNumber]]. */
  private sealed case class NumberError(kind: TokenKind) extends RuntimeException

  /**
    * Moves current position past a number literal. (e.g. "123i32", "3_456.78f32", or "2.1e4").
    * It is optional to have a trailing type indicator on number literals.
    * If it is missing Flix defaults to `f64` for decimals and `i32` for integers.
    *
    * A number is accepted by `\D([.]\D)?(e([+]|[-])?\D([.]\D)?)?(i8|i16|i32|i64|ii|f32|f64|ff)?`
    * where `\D = [0-9]+(_[0-9]+)*`.
    *
    * Note that any characters in `[0-9a-zA-Z_.]` following a number should be treated as an error
    * part of the same number, e.g., `32q` should be parsed as a single wrong number, and not a
    * number (`32`) and a name (`q`).
    */
  private def acceptNumber()(implicit s: State): TokenKind = {
    var mustBeFloat = false

    /**
      * Consume a '\D' ('[0-9]+(_[0-9]+)*') string, or '[0-9]*(_[0-9]+)*' if 'soft'.
      * Throws [[NumberError]] if not matched.
      */
    def acceptDigits(soft: Boolean): Unit = {
      if (s.sc.advanceWhileWithCount(CharClass.isDigit) == 0 && !soft) {
        val loc = sourceLocationAtCurrent()
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        throw NumberError(mkErrorKind(LexerError.ExpectedDigit(loc)))
      }
      while (s.sc.advanceIfMatch('_')) {
        if (s.sc.advanceWhileWithCount(CharClass.isDigit) == 0) {
          val loc = sourceLocationAtCurrent()
          s.sc.advanceWhile(CharClass.isNumberLikeChar)
          throw NumberError(mkErrorKind(LexerError.ExpectedDigit(loc)))
        }
      }
    }

    /** Consume a '([.]\D)?' string or throws [[NumberError]]. */
    def acceptCommaTail(): Unit = {
      if (s.sc.advanceIfMatch('.')) {
        mustBeFloat = true
        acceptDigits(soft = false)
      }
    }

    try {
      // Consume a '\D' string (An initial digit has already been consumed externally, so `soft = true`).
      acceptDigits(soft = true)
      // Consume a '([.]\D)?' string.
      acceptCommaTail()
      // Consume a '(e([+]|[-])?\D([.]\D)?)?' string.
      if (s.sc.advanceIfMatch('e')) {
        mustBeFloat = true
        // Consume a '([+]|[-])?' string.
        if (!s.sc.advanceIfMatch('+')) {
          s.sc.advanceIfMatch('-')
        }
        // Consume a '\D' string.
        acceptDigits(soft = false)
        // Consume a '([.]\D)?' string.
        acceptCommaTail()
      }
    } catch {
      case NumberError(kind) => return kind
    }

    // Now the main number is parsed. Next is the suffix.

    def acceptOrSuffixError(token: TokenKind, intSuffix: Boolean, suffixStart: SourcePosition): TokenKind = {
      if (s.sc.peekIs(CharClass.isNumberLikeChar, outOfBounds = false)) {
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        mkErrorKind(LexerError.IncorrectNumberSuffix(mkSourceLocation(suffixStart, sourcePositionAtCurrent())))
      } else if (mustBeFloat && intSuffix) {
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        mkErrorKind(LexerError.IntegerSuffixOnFloat(mkSourceLocation(suffixStart, sourcePositionAtCurrent())))
      } else token
    }

    // Consume a '(i8|i16|i32|i64|ii|f32|f64|ff)?' string.
    // For better errors, anything starting with 'i' or 'f' will be considered a suffix (but maybe invalid).
    // This means that '32i33' will report 'i33' is an invalid suffix instead of saying that 'i' is unexpected.
    val c = s.sc.peek
    if (c == 'i') {
      // Construct the position now, for cases like `42i322`.
      val suffixStart = sourcePositionAtCurrent()

      if (s.sc.advanceIfMatch("i8")) acceptOrSuffixError(TokenKind.LiteralInt8, intSuffix = true, suffixStart)
      else if (s.sc.advanceIfMatch("i16")) acceptOrSuffixError(TokenKind.LiteralInt16, intSuffix = true, suffixStart)
      else if (s.sc.advanceIfMatch("i32")) acceptOrSuffixError(TokenKind.LiteralInt32, intSuffix = true, suffixStart)
      else if (s.sc.advanceIfMatch("i64")) acceptOrSuffixError(TokenKind.LiteralInt64, intSuffix = true, suffixStart)
      else if (s.sc.advanceIfMatch("ii")) acceptOrSuffixError(TokenKind.LiteralBigInt, intSuffix = true, suffixStart)
      else {
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        mkErrorKind(LexerError.IncorrectNumberSuffix(mkSourceLocation(suffixStart, sourcePositionAtCurrent())))
      }
    } else if (c == 'f') {
      // Construct the position now, for cases like `42f322`.
      val suffixStart = sourcePositionAtCurrent()

      if (s.sc.advanceIfMatch("f32")) acceptOrSuffixError(TokenKind.LiteralFloat32, intSuffix = false, suffixStart)
      else if (s.sc.advanceIfMatch("f64")) acceptOrSuffixError(TokenKind.LiteralFloat64, intSuffix = false, suffixStart)
      else if (s.sc.advanceIfMatch("ff")) acceptOrSuffixError(TokenKind.LiteralBigDecimal, intSuffix = false, suffixStart)
      else {
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        mkErrorKind(LexerError.IncorrectNumberSuffix(mkSourceLocation(suffixStart, sourcePositionAtCurrent())))
      }
    } else if (CharClass.isNumberLikeChar(c)) {
      val loc = sourceLocationAtCurrent()
      s.sc.advanceWhile(CharClass.isNumberLikeChar)
      mkErrorKind(LexerError.MalformedNumber(c, loc))
    } else {
      if (mustBeFloat) TokenKind.LiteralFloat
      else TokenKind.LiteralInt
    }
  }

  /**
    * Moves current position past a hex number literal (e.g. "0x123i32" or "0xAB21CD").
    * It is optional to have a trailing type indicator on number literals.
    * If it is missing Flix defaults to `i32`.
    *
    * A hex number is accepted by `0x\h+(_\h+)*(i8|i16|i32|i64|ii)?` where `\h = [0-9a-fA-F]`.
    *
    * Note that any characters in `[0-9a-zA-Z_.]` following a number should be treated as an error
    * part of the same number, e.g., `0x32q` should be parsed as a single wrong number, and not a
    * number (`0x32`) and a name (`q`).
    */
  private def acceptHexNumber()(implicit s: State): TokenKind = {
    // Consume a `\h+` string
    if (s.sc.advanceWhileWithCount(CharClass.isHexDigit) == 0) {
      val loc = sourceLocationAtCurrent()
      s.sc.advanceWhile(CharClass.isNumberLikeChar)
      return mkErrorKind(LexerError.ExpectedHexDigit(loc))
    }

    // Consume a `(_\h+)*`
    while (s.sc.advanceIfMatch('_')) {
      if (s.sc.advanceWhileWithCount(CharClass.isHexDigit) == 0) {
        val loc = sourceLocationAtCurrent()
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        return mkErrorKind(LexerError.ExpectedHexDigit(loc))
      }
    }

    // Consume a '(i8|i16|i32|i64|ii)?' string.
    // For better errors, anything starting with 'i' will be considered a suffix (but maybe invalid).
    // This means that '0xFFi33' will report 'i33' is an invalid suffix instead of saying that 'i' is unexpected.
    val c = s.sc.peek
    if (c == 'i') {
      // Construct the position now, for cases like `0xi322`.
      val suffixStart = sourcePositionAtCurrent()

      def acceptOrSuffixError(token: TokenKind): TokenKind = {
        if (s.sc.peekIs(CharClass.isNumberLikeChar, outOfBounds = false)) {
          s.sc.advanceWhile(CharClass.isNumberLikeChar)
          mkErrorKind(LexerError.IncorrectHexNumberSuffix(mkSourceLocation(suffixStart, sourcePositionAtCurrent())))
        } else token
      }

      if (s.sc.advanceIfMatch("i8")) acceptOrSuffixError(TokenKind.LiteralInt8)
      else if (s.sc.advanceIfMatch("i16")) acceptOrSuffixError(TokenKind.LiteralInt16)
      else if (s.sc.advanceIfMatch("i32")) acceptOrSuffixError(TokenKind.LiteralInt32)
      else if (s.sc.advanceIfMatch("i64")) acceptOrSuffixError(TokenKind.LiteralInt64)
      else if (s.sc.advanceIfMatch("ii")) acceptOrSuffixError(TokenKind.LiteralBigInt)
      else {
        s.sc.advanceWhile(CharClass.isNumberLikeChar)
        mkErrorKind(LexerError.IncorrectHexNumberSuffix(mkSourceLocation(suffixStart, sourcePositionAtCurrent())))
      }
    } else if (CharClass.isNumberLikeChar(c)) {
      val loc = sourceLocationAtCurrent()
      s.sc.advanceWhile(CharClass.isNumberLikeChar)
      mkErrorKind(LexerError.MalformedHexNumber(c, loc))
    } else TokenKind.LiteralInt
  }

  /** Moves current position past an annotation (e.g. "@Test"). */
  private def acceptAnnotation()(implicit s: State): TokenKind = {
    s.sc.advanceWhile(CharClass.isAnnotationChar)
    TokenKind.Annotation
  }

  /**
    * Moves current position past a line-comment or a line of a doc-comment.
    *
    * N.B.: The content just before the current position is assumed to be "X//"
    * where `X != '/'` if it exists.
    */
  private def acceptLineOrDocComment()(implicit s: State): TokenKind = {
    // A doc comment leads with exactly 3 slashes, for example `//// example` is NOT a doc comment.
    val slashCount = s.sc.advanceWhileWithCount(_ == '/')
    s.sc.advanceWhile(c => c != '\n')
    if (slashCount == 1) TokenKind.CommentDoc else TokenKind.CommentLine
  }

  /**
    * Moves current position past a block-comment. Note that block-comments can be nested.
    * A block-comment is unterminated if there are less terminations than levels of nesting.
    */
  private def acceptBlockComment()(implicit s: State): TokenKind = {
    var level = 1
    while (s.sc.isInBounds) {
      s.sc.advanceWhile(c => c != '/' && c != '*')
      if (s.sc.advanceIfMatch("/*")) {
        level += 1
      } else if (s.sc.advanceIfMatch("*/")) {
        level -= 1
        if (level == 0) {
          return TokenKind.CommentBlock
        }
      } else {
        s.sc.advance()
      }
    }
    mkErrorKind(LexerError.UnterminatedBlockComment(sourceLocationFromStart()))
  }

  /** Creates a [[SourceLocation]] of the inclusive `start` and exclusive `end` in the current source. */
  private def mkSourceLocation(start: SourcePosition, end: SourcePosition)(implicit s: State): SourceLocation =
    SourceLocation(isReal = true, s.src, start, end)

  /** Returns the [[SourcePosition]] at [[State.startPos]]. */
  private def sourcePositionAtStart()(implicit s: State): SourcePosition =
    s.startPos

  /** Returns a single-width [[SourceLocation]] starting at [[State.startPos]]. */
  private def sourceLocationAtStart()(implicit s: State): SourceLocation =
    SourceLocation.point(isReal = true, s.src, sourcePositionAtStart())

  /** Returns the [[SourcePosition]] at the current cursor position (might be out of bounds). */
  private def sourcePositionAtCurrent()(implicit s: State): SourcePosition =
    SourcePosition.mkFromZeroIndexed(s.sc.getLine, s.sc.getColumn)

  /** Returns a single-width [[SourceLocation]] starting at the current position. */
  private def sourceLocationAtCurrent()(implicit s: State): SourceLocation =
    SourceLocation.point(isReal = true, s.src, sourcePositionAtCurrent())

  /** Returns a [[SourceLocation]] spanning the current consumed input since the last token, exclusive of the current position. */
  private def sourceLocationFromStart()(implicit s: State): SourceLocation = {
    val (b, e) = getRangeFromStart()
    mkSourceLocation(b, e)
  }

  /** Returns the position of [[State.startPos]] and the exclusive endpoint of the current position. */
  private def getRangeFromStart()(implicit s: State): (SourcePosition, SourcePosition) = {
    val b = sourcePositionAtStart()
    val e = if (s.startOffset != s.sc.getIndex) exclusiveSourcePositionAtCurrent() else sourcePositionAtCurrent()
    (b, e)
  }

  /** Returns the [[SourcePosition]] at the current cursor position as an exclusive endpoint. */
  private def exclusiveSourcePositionAtCurrent()(implicit s: State): SourcePosition = {
    // If we are currently at the start of a line, create a non-existent position and the
    // end of the previous line as the exclusive end position.
    // This should not happen for zero-width tokens at the start of lines.
    val (endLine, endColumn) = s.sc.getExclusiveEndPosition
    SourcePosition.mkFromZeroIndexed(endLine, endColumn)
  }

}

