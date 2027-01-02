/*
 * Copyright 2024 Herluf Baggesen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.{CompilerConstants, Flix}
import ca.uwaterloo.flix.language.CompilationMessage
import ca.uwaterloo.flix.language.ast.*
import ca.uwaterloo.flix.language.ast.SyntaxTree.TreeKind
import ca.uwaterloo.flix.language.ast.shared.{Source, SyntacticContext}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.errors.ParseError.*
import ca.uwaterloo.flix.language.errors.ParseError
import ca.uwaterloo.flix.util.{InternalCompilerException, ParOps, Result}

import scala.collection.mutable.ArrayBuffer

/**
  * A resilient LL parser. Parses a stream of tokens into a [[SyntaxTree.Tree]].
  *
  * This parser works in two steps:
  *
  *   1. First the list of tokens is traversed while emitting Open, Advance and Close events.
  *      Conceptually this is exactly the same as inserting parenthesis in a stream of tokens, only
  *      here each parenthesis is annotated with a kind.
  *      For instance:
  * {{{def main(): Int32 = 123}}}
  *      Becomes:
  * {{{(Def 'def' (Name 'main' ) '(' ')' ':' (Type 'Int32' ) '=' (Literal '123' ) )}}}
  *
  * 2. The flat list of events is automatically turned into a SyntaxTree.Tree.
  *
  * This parser is adopted from 'Resilient LL Parsing Tutorial' by Alex Kladov who works on
  * rust-analyzer. The tutorial is also a great resource for understanding this parser (and a great
  * read to boot!) [[https://matklad.github.io/2023/05/21/resilient-ll-parsing-tutorial.html]]
  */
object Parser2 {

  /** An event emitted by the parser while traversing a list of [[Token]]s. */
  private sealed trait Event

  private object Event {
    /** Opens a grouping of tokens with the [[TreeKind]] kind. */
    case class Open(kind: TreeKind) extends Event

    /** Closed the most recently opened group. */
    case object Close extends Event

    /** Advances one token adding it to the currently open group. */
    case object Advance extends Event
  }

  private object State {
    /** The reset value of [[State.fuel]]. */
    val FuelReset: Int = CompilerConstants.MaxParserFuel
  }

  private class State(val tokens: Array[Token], val src: Source) {
    /** The visible tokens, i.e. the tokens the grammar sees (see [[VisibleTokens]]). */
    val visible: VisibleTokens = new VisibleTokens(tokens)

    /** The current token being considered by the parser, as an index into [[visible]]. */
    var position: Int = 0

    /**
      * The parser avoids endless loops via a fuel abstraction. When a look-up is made with [[nth]]
      * one unit of fuel is lost. If fuel reaches zero by this, that is a compiler error, since the
      * parser is stuck. Whenever progress is made with [[advance]] fuel is reset to its original
      * amount.
      */
    var fuel: Int = State.FuelReset

    /**
      * The Parsing events emitted during parsing. Note that this is a flat collection that later
      * gets turned into a [[SyntaxTree.Tree]] by [[buildTree]].
      */
    val events: ArrayBuffer[Event] = ArrayBuffer.empty

    /**
      * Errors reside both within the produced `Tree` but are also kept here. This is done to avoid
      * crawling the tree for errors. Note that there is data-duplication, but not in the happy
      * case. An alternative could be to collect errors as part of [[buildTree]] and return them in
      * a list there.
      */
    val errors: ArrayBuffer[CompilationMessage] = ArrayBuffer.empty

    /** True when the parser is currently inside a block expression (`{ ... }`). */
    var inBlock: Boolean = false

    /** True when the parser is currently inside a type that may hold the wildcard type `_`. */
    var allowWildType: Boolean = false
  }

  /**
    * The tokens the grammar sees: every token in `tokens` that is not a comment, including the
    * final [[TokenKind.Eof]], in order. The grammar never sees a comment. Instead [[buildTree]] puts
    * the comments back into the syntax tree.
    *
    * The constructor collects them in one pass over `tokens`. Both arrays have room for every token
    * and only their first `length` entries are in use.
    */
  private final class VisibleTokens(tokens: Array[Token]) {
    /** The index into `tokens` of every visible token. */
    private val indices: Array[Int] = new Array(tokens.length)

    /** The kind of every visible token: `kinds(pos)` is the kind of `tokens(indices(pos))`. */
    private val kinds: Array[TokenKind] = new Array(tokens.length)

    /** The number of visible tokens. */
    val length: Int = init()

    /**
      * Fills `indices` and `kinds` with the index and the kind of every visible token in `tokens`,
      * in order, and returns how many there are. Called once, by the constructor.
      */
    private def init(): Int = {
      var n = 0
      var i = 0
      while (i < tokens.length) {
        val kind = tokens(i).kind
        if (!kind.isComment) {
          indices(n) = i
          kinds(n) = kind
          n += 1
        }
        i += 1
      }
      n
    }

    /** Returns the index into the tokens of the visible token at `pos`. */
    def index(pos: Int): Int = indices(pos)

    /** Returns the kind of the visible token at `pos`. */
    def kind(pos: Int): TokenKind = kinds(pos)
  }

  /**
    * Marks point to positions in a list of tokens where an Open or Close event resides.
    *
    * This is useful because it lets the parser open a group, without knowing exactly what
    * [[TreeKind]] the group should have. For instance, we need to look past annotations and
    * modifiers to see what kind of declaration we are dealing with (def, enum, trait...). The
    * convention used throughout is to open a group with kind [[TreeKind.ErrorTree]] and then later
    * close it with the correct kind. This happens via the [[open]] and [[close]] functions.
    *
    * Conversely, we sometimes need to open a group before the currently open one. The best example
    * is binary expressions. In '1 + 2' we first see '1' and open a group for a Literal. Then we see
    * '+' which means we want to open a Expr.Binary group that also includes the '1'. This is done
    * with [[openBefore]] which takes a [[Mark.Closed]] and inserts an Open event before it.
    * Whenever possible grammar rules return a [[Mark.Closed]] so another rule may wrap it.
    */
  private sealed trait Mark

  private object Mark {
    case class Opened(index: Int) extends Mark

    case class Closed(index: Int) extends Mark
  }

  def run(tokens0: Map[Source, SourceTokens], oldRoot: SyntaxTree.Root, changeSet: ChangeSet)(implicit flix: Flix): (SyntaxTree.Root, List[CompilationMessage]) = flix.phase("Parser2") {
    // Compute the stale and fresh sources.
    val (stale, fresh) = changeSet.partition(tokens0, oldRoot.units)

    // Schedule the biggest sources first to increase throughput.
    def priorityOf(p: (Source, SourceTokens)): Int = -p._2.tokens.length

    // Parse each stale source in parallel and join them into a WeededAst.Root.
    val (refreshed, errors) = ParOps.parMapWithPriority(stale, priorityOf) {
      case (src, tokens) =>
        val (tree, errors) = parse(src, tokens.tokens)
        (src -> tree, errors)
    }.unzip

    // The semantic tokens to retain in the AST were collected by the lexer.
    val retainedTokens = tokens0.map {
      case (src, tokens) => src -> tokens.semanticTokens
    }

    // Join refreshed syntax trees with the already fresh ones.
    val result = SyntaxTree.Root(refreshed.toMap ++ fresh, retainedTokens)
    (result, errors.flatten.toList)
  }

  private def parse(src: Source, tokens: Array[Token]): (SyntaxTree.Tree, List[CompilationMessage]) = {
    implicit val s: State = new State(tokens, src)
    // Call the top-most grammar rule to gather all events into state.
    root()
    // Build the syntax tree using events in state.
    val tree = buildTree()
    // Return with errors as soft failures to run subsequent phases for more validations.
    (tree, s.errors.toList)
  }

  /**
    * A stack of the children not yet collected into a node, shared by every currently-open node.
    *
    * The children of the most recently opened node are always a contiguous suffix of the stack, so
    * closing a node is a matter of popping that suffix. See [[buildTree]].
    */
  private final class WorkStack {
    /** The children on the stack, in `items(0)` to `items(size - 1)`. */
    private var items: Array[SyntaxTree.Child] = new Array(64)

    /** The number of children on the stack. */
    var size: Int = 0

    /** Pushes `child` onto the stack. */
    def push(child: SyntaxTree.Child): Unit = {
      if (size == items.length) {
        items = Array.copyOf(items, 2 * size)
      }
      items(size) = child
      size += 1
    }

    /** Inserts `child` at `index`, moving the children from `index` onwards up by one. */
    def insert(index: Int, child: SyntaxTree.Child): Unit = {
      if (size == items.length) {
        items = Array.copyOf(items, 2 * size)
      }
      System.arraycopy(items, index, items, index + 1, size - index)
      items(index) = child
      size += 1
    }

    /** Pops the top `n` children off the stack and returns them, in order, in a right-sized array. */
    def pop(n: Int): Array[SyntaxTree.Child] = {
      val result = new Array[SyntaxTree.Child](n)
      size -= n
      System.arraycopy(items, size, result, 0, n)
      result
    }
  }

  /**
    * A stack of the currently-open nodes, innermost on top.
    *
    * For each open node it records where its children begin in the [[WorkStack]], its kind, the
    * visible token it starts at, and how many visible tokens had been advanced when it was opened.
    * Its depth is only the current nesting level (small). See [[buildTree]].
    */
  private final class NodeStack {
    private var starts: Array[Int] = new Array(32)
    private var kinds: Array[TreeKind] = new Array(32)
    private var openTokens: Array[Token] = new Array(32)
    private var advancedAtOpen: Array[Int] = new Array(32)

    /** The number of open nodes, i.e. the current nesting depth. */
    var depth: Int = 0

    /**
      * Pushes a node of kind `kind` whose children begin at `start` in the work-stack, that starts
      * at the visible token `openToken`, and that was opened when `advanced` tokens had been
      * advanced.
      */
    def push(start: Int, kind: TreeKind, openToken: Token, advanced: Int): Unit = {
      if (depth == starts.length) {
        val n = 2 * depth
        starts = Array.copyOf(starts, n)
        kinds = Array.copyOf(kinds, n)
        openTokens = Array.copyOf(openTokens, n)
        advancedAtOpen = Array.copyOf(advancedAtOpen, n)
      }
      starts(depth) = start
      kinds(depth) = kind
      openTokens(depth) = openToken
      advancedAtOpen(depth) = advanced
      depth += 1
    }

    /** Pops the innermost open node. */
    def pop(): Unit = depth -= 1

    /** Returns where the children of the node at depth `d` begin in the work-stack. */
    def start(d: Int): Int = starts(d)

    /** Returns the kind of the node at depth `d`. */
    def kind(d: Int): TreeKind = kinds(d)

    /** Returns the visible token the node at depth `d` starts at. */
    def openToken(d: Int): Token = openTokens(d)

    /** Returns how many visible tokens had been advanced when the node at depth `d` was opened. */
    def advancedAt(d: Int): Int = advancedAtOpen(d)

    /** Moves the start of every node at depth `from` or deeper up by `by`. */
    def shiftStarts(from: Int, by: Int): Unit = {
      var d = from
      while (d < depth) {
        starts(d) += by
        d += 1
      }
    }
  }

  /**
    * Builds the syntax tree from the events in state.
    *
    * The grammar only sees the visible tokens (see [[State.visible]]), so the comments are put back
    * into the tree here. The comments between two visible tokens `p` and `n` are placed by one rule:
    *
    *   - A comment that starts on the line where `p` ends is a trailing comment. The trailing
    *     comments become a [[TreeKind.PlainComment]] in the innermost node that was open when `p`
    *     was added, placed before any node that starts at `n`.
    *   - The other comments are leading comments. If a node that starts at `n` is documentable
    *     (see [[TreeKind.isDocumentable]]) and the leading comments contain a doc comment, then the
    *     leading comments from the first doc comment onwards become a [[TreeKind.DocComment]] that
    *     is the first child of the outermost such node. The remaining leading comments are placed
    *     like the trailing comments.
    *
    * Hence a node only has a comment as its first child if that is its [[TreeKind.DocComment]],
    * the span of a node never includes a comment, and a doc comment always belongs to the
    * declaration below it. A doc comment that ends up in a [[TreeKind.PlainComment]] documents
    * nothing, so it is reported as misplaced here.
    */
  private def buildTree()(implicit s: State): SyntaxTree.Tree = {
    // A node's children are not known until its Close event, but we want to allocate each node's
    // `Array[Child]` exactly once, at its final size, with each child copied exactly once.
    //
    // To do so we keep a single shared work-stack holding, at any moment, the not-yet-collected
    // children of every currently-open node. The children of the most recently opened node are
    // always a contiguous suffix of `work`. On Open we remember where that suffix begins; on Close
    // we pop the suffix into a right-sized array and push the finished node so it becomes a child
    // of its parent.
    val work = new WorkStack

    // The currently-open nodes: where each one's children begin in `work`, its kind, the visible
    // token it starts at, and how many visible tokens had been advanced when it was opened.
    val nodes = new NodeStack

    // The last event must be a Close. It is not replayed, which leaves the root node unclosed so
    // that it is never popped during the loop below; it is finalized separately afterwards, when
    // the work-stack holds exactly the root's children.
    val events = s.events
    val numEvents = events.length - 1
    assert(events(numEvents) match {
      case Event.Close => true
      case _ => false
    })

    // The number of visible tokens advanced so far.
    var advanced = 0
    // The index into `s.tokens` of the first token, comment or not, that is not yet in the tree.
    var nextUnplaced = 0
    // Make a synthetic token to begin with, to make the SourceLocations generated below be correct.
    val b = SourcePosition.FirstPosition
    val e = SourcePosition.FirstPosition
    var lastAdvance = Token(TokenKind.Eof, s.src, 0, 0, b, e)

    /**
      * Inserts `child` into `work` at `index` as a child of the node at `depth`, and moves the
      * start of every node above that node accordingly.
      */
    def insertChild(index: Int, depth: Int, child: SyntaxTree.Child): Unit = {
      work.insert(index, child)
      nodes.shiftStarts(depth + 1, 1)
    }

    /**
      * Returns the depth of the outermost open node that starts at the next visible token, or the
      * current depth if no open node does. The nodes that start there are the ones opened since
      * the last advance, except the root; they are the stack entries from that depth upwards.
      */
    def chainStart(): Int = {
      var depth = nodes.depth
      while (depth > 1 && nodes.advancedAt(depth - 1) == advanced) {
        depth -= 1
      }
      depth
    }

    /** Returns the depth of the outermost documentable open node at `from` or deeper, or -1. */
    def outermostDocumentable(from: Int): Int = {
      var depth = from
      while (depth < nodes.depth) {
        if (nodes.kind(depth).isDocumentable) {
          return depth
        }
        depth += 1
      }
      -1
    }

    /** Places the comments between the last advanced token and the next visible token. */
    def placeComments(): Unit = {
      val end = s.visible.index(advanced)
      if (nextUnplaced >= end) {
        return
      }
      val comments = s.tokens.slice(nextUnplaced, end)
      nextUnplaced = end

      val chain = chainStart()
      val target = outermostDocumentable(chain)

      // Split the comments into three runs: the trailing comments on the line of the last advanced
      // token, the plain leading comments, and the doc comment of the target, which runs from the
      // first non-trailing doc comment. Before the first token the last line is 0, which no comment
      // is on, so none is trailing.
      val lastLine = if (advanced == 0) 0 else lastAdvance.end.lineOneIndexed
      val numTrailing = comments.segmentLength(_.start.lineOneIndexed == lastLine)
      val firstDoc = comments.indexWhere(_.kind == TokenKind.CommentDoc, numTrailing)
      val docStart = if (target == -1 || firstDoc == -1) comments.length else firstDoc
      val trailing = comments.take(numTrailing)
      val leading = comments.slice(numTrailing, docStart)
      val doc = comments.drop(docStart)
      reportMisplacedDocComments(trailing)
      reportMisplacedDocComments(leading)

      // The doc becomes the first child of the target. It goes in first: when the target is the
      // outermost node of the chain, the plain comments are inserted at the same index and must
      // end up in front of it.
      if (doc.nonEmpty) {
        insertChild(nodes.start(target), target, mkComment(TreeKind.DocComment, doc))
      }
      // The plain comments become children of the innermost node open before the chain, placed
      // just before the chain: the trailing comments first, then the leading ones.
      var before = if (chain < nodes.depth) nodes.start(chain) else work.size
      if (trailing.nonEmpty) {
        insertChild(before, chain - 1, mkComment(TreeKind.PlainComment, trailing))
        before += 1
      }
      if (leading.nonEmpty) {
        insertChild(before, chain - 1, mkComment(TreeKind.PlainComment, leading))
      }
    }

    var i = 0
    while (i < numEvents) {
      events(i) match {
        case Event.Open(kind) =>
          nodes.push(work.size, kind, visibleToken(advanced), advanced)

        case Event.Close =>
          val top = nodes.depth - 1
          val start = nodes.start(top)
          val kind = nodes.kind(top)
          val openToken = nodes.openToken(top)
          val numChildren = work.size - start
          val loc = if (numChildren == 0)
            // If the subtree has no children, give it a zero length position just after the last
            // token.
            mkSourceLocation(lastAdvance.end, lastAdvance.end)
          else
            // Otherwise the source location can span from the first to the last token in the
            // subtree.
            mkSourceLocation(openToken.start, lastAdvance.end)
          // Pop this node's children (the suffix of the work-stack) into a right-sized array.
          val children = work.pop(numChildren)
          nodes.pop()
          work.push(SyntaxTree.Tree(kind, children, loc))

        case Event.Advance =>
          placeComments()
          val token = visibleToken(advanced)
          lastAdvance = token
          work.push(token)
          nextUnplaced += 1
          advanced += 1
      }
      i += 1
    }

    // Place the comments after the last visible token.
    placeComments()

    // The root is never closed (its Close was not replayed), so its children are exactly the
    // remaining contents of the work-stack. Finalize it here.
    assert(nodes.depth == 1)
    val eof = visibleToken(advanced)
    assert(eof.kind == TokenKind.Eof)
    val loc = SourceLocation(isReal = true, s.src, SourcePosition.FirstPosition, eof.end)
    SyntaxTree.Tree(TreeKind.Root, work.pop(work.size), loc)
  }

  /** Returns the visible token at `pos`, an index into [[State.visible]]. */
  private def visibleToken(pos: Int)(implicit s: State): Token = s.tokens(s.visible.index(pos))

  /**
    * Reports the doc comments in `comments`, a run of comments that documents nothing, as one
    * [[MisplacedDocComments]] error spanning the first to the last of them.
    */
  private def reportMisplacedDocComments(comments: Array[Token])(implicit s: State): Unit = {
    val first = comments.indexWhere(_.kind == TokenKind.CommentDoc)
    if (first != -1) {
      val last = comments.lastIndexWhere(_.kind == TokenKind.CommentDoc)
      val loc = mkSourceLocation(comments(first).start, comments(last).end)
      s.errors.append(MisplacedDocComments(SyntacticContext.Unknown, loc))
    }
  }

  /**
    * Makes a node of `kind`, a [[TreeKind.PlainComment]] or a [[TreeKind.DocComment]], holding
    * the given non-empty comment tokens.
    */
  private def mkComment(kind: TreeKind, comments: Array[Token])(implicit s: State): SyntaxTree.Tree = {
    val children = new Array[SyntaxTree.Child](comments.length)
    var i = 0
    while (i < comments.length) {
      children(i) = comments(i)
      i += 1
    }
    val loc = mkSourceLocation(comments.head.start, comments.last.end)
    SyntaxTree.Tree(kind, children, loc)
  }

  /** Get the previous position of the parser as a [[SourceLocation]]. */
  private def previousSourceLocation()(implicit s: State): SourceLocation = {
    val prevPos = (s.position - 1).max(0)
    visibleToken(prevPos).mkSourceLocation()
  }

  /** Get current position of the parser as a [[SourceLocation]]. */
  private def currentSourceLocation()(implicit s: State): SourceLocation = {
    visibleToken(s.position).mkSourceLocation()
  }

  /** Returns a real location of the current source and the given positions. */
  private def mkSourceLocation(start: SourcePosition, end: SourcePosition)(implicit s: State) = {
    SourceLocation(isReal = true, s.src, start, end)
  }

  /**
    * Opens a group with kind [[TreeKind.UnclosedMark]].
    * Each call to [[open]] must have a pairing call to [[close]]. This is asserted in [[buildTree]].
    */
  private def open()(implicit s: State): Mark.Opened = {
    val mark = Mark.Opened(s.events.length)
    s.events.append(Event.Open(TreeKind.UnclosedMark))
    mark
  }

  /** Closes a group and marks it with `kind`. */
  private def close(mark: Mark.Opened, kind: TreeKind)(implicit s: State): Mark.Closed = {
    s.events(mark.index) = Event.Open(kind)
    s.events.append(Event.Close)
    Mark.Closed(mark.index)
  }

  /**
    * Opens a group before another one.
    *
    * This is useful when we want to wrap one or more groups in a parent group.
    *
    * For instance:
    * (Literal '1') '+' (Literal '2')
    *
    * Into:
    * (Expr.Binary (Literal '1') '+' (Literal '2'))
    */
  private def openBefore(before: Mark.Closed)(implicit s: State): Mark.Opened = {
    val mark = Mark.Opened(before.index)
    s.events.insert(before.index, Event.Open(TreeKind.UnclosedMark))
    mark
  }

  /** Advances the parser one token and refuel the parser. */
  private def advance()(implicit s: State): Unit = {
    if (eof()) {
      return
    }
    s.fuel = State.FuelReset
    s.events.append(Event.Advance)
    s.position += 1
  }

  private def closeWithError(mark: Mark.Opened, error: CompilationMessage, token: Option[TokenKind] = None)(implicit s: State): Mark.Closed = {
    token.getOrElse(nth(0)) match {
      // Avoid double reporting lexer errors.
      case TokenKind.Err(_) =>
      case _ => s.errors.append(error)
    }
    close(mark, TreeKind.ErrorTree(error))
  }

  /** Wrap the next token in an error. */
  private def advanceWithError(error: CompilationMessage, mark: Option[Mark.Opened] = None)(implicit s: State): Mark.Closed = {
    val m = mark.getOrElse(open())
    nth(0) match {
      // Avoid double reporting lexer errors.
      case TokenKind.Err(_) =>
      case _ => s.errors.append(error)
    }
    advance()
    close(m, TreeKind.ErrorTree(error))
  }

  /** Check if the parser is at the end-of-file. */
  private def eof()(implicit s: State): Boolean = {
    s.position == s.visible.length - 1
  }

  /**
    * Look-ahead `lookahead` tokens.
    *
    * Consume one fuel and throws [[InternalCompilerException]] if the parser is out of fuel but
    * does not consume fuel if parser has hit end-of-file. This lets the parser return whatever
    * errors were produced from a deep call-stack without running out of fuel.
    */
  private def nth(lookahead: Int)(implicit s: State): TokenKind = {
    if (s.fuel == 0) {
      throw InternalCompilerException(s"Parser is stuck", currentSourceLocation())
    }

    if (s.position + lookahead >= s.visible.length - 1) {
      TokenKind.Eof
    } else {
      s.fuel -= 1
      s.visible.kind(s.position + lookahead)
    }
  }

  /**
    * Look-ahead `lookahead` tokens.
    *
    * Consume one fuel and throws [[InternalCompilerException]] if the parser is out of fuel but
    * does not consume fuel if parser has hit end-of-file. This lets the parser return whatever
    * errors were produced from a deep call-stack without running out of fuel.
    */
  private def nthToken(lookahead: Int)(implicit s: State): Option[Token] = {
    if (s.fuel == 0) {
      throw InternalCompilerException(s"Parser is stuck", currentSourceLocation())
    }

    if (s.position + lookahead >= s.visible.length - 1) {
      None
    } else {
      s.fuel -= 1
      Some(visibleToken(s.position + lookahead))
    }
  }

  /** Checks if the parser is at a token of a specific `kind`. */
  private def at(kind: TokenKind)(implicit s: State): Boolean = {
    nth(0) == kind
  }

  /** Checks if the parser is at a token of kind in `kinds`. */
  private def atAny(kinds: Set[TokenKind])(implicit s: State): Boolean = {
    kinds.contains(nth(0))
  }

  /**
    * Checks if the parser is at a token of kind in `kinds` and returns the found token if possible.
    */
  private def atAnyOpt(kinds: Set[TokenKind])(implicit s: State): Option[TokenKind] = {
    val token = nth(0)
    if (kinds.contains(token)) Some(token) else None
  }

  /** Checks if the parser is at a token of a specific `kind` and advances past it if it is. */
  private def eat(kind: TokenKind)(implicit s: State): Boolean = {
    if (at(kind)) {
      advance()
      true
    } else {
      false
    }
  }

  /** Checks if the parser is at a token of kind in `kinds` and advances past it if it is. */
  private def eatAny(kinds: Set[TokenKind])(implicit s: State): Boolean = {
    if (atAny(kinds)) {
      advance()
      true
    } else {
      false
    }
  }

  /**
    * Checks if the parser is at a token of kind in `kinds` and advances past it if it is. Returns
    * the found token if one was found
    */
  private def eatAnyOpt(kinds: Set[TokenKind])(implicit s: State): Option[TokenKind] = {
    atAnyOpt(kinds) match {
      case some@Some(_) =>
        advance()
        some
      case None =>
        None
    }
  }

  /** Advance past current token if it is of kind `kind`. Otherwise wrap it in an error. */
  private def expect(kind: TokenKind, hint: Option[String] = None)(implicit sctx: SyntacticContext, s: State): Unit = {
    if (eat(kind)) {
      return
    }

    val mark = open()
    val error = nth(0) match {
      case at => UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(kind)), actual = Some(at), sctx, hint = hint, loc = currentSourceLocation())
    }
    closeWithError(mark, error)
  }

  /**
    * Advance past current token if it is of kind in `kinds`. Otherwise wrap it in an error.
    * Returns true if it successfully advances.
    * Returns false otherwise.
    */
  private def expectAny(kinds: Set[TokenKind], hint: Option[String] = None)(implicit sctx: SyntacticContext, s: State): Boolean = {
    if (eatAny(kinds)) {
      return true
    }
    val mark = open()
    val error = nth(0) match {
      case at => UnexpectedToken(expected = NamedTokenSet.FromKinds(kinds), actual = Some(at), sctx, hint = hint, loc = currentSourceLocation())
    }
    closeWithError(mark, error)
    false
  }

  /**
    * Advance past current token if it is of kind in `kinds`. Otherwise wrap it in an error.
    * Returns the found token if applicable.
    */
  private def expectAnyOpt(kinds: Set[TokenKind], hint: Option[String] = None)(implicit sctx: SyntacticContext, s: State): Option[TokenKind] = {
    eatAnyOpt(kinds) match {
      case some@Some(_) => return some
      case None => ()
    }
    val mark = open()
    val error = nth(0) match {
      case at => UnexpectedToken(expected = NamedTokenSet.FromKinds(kinds), actual = Some(at), sctx, hint = hint, loc = currentSourceLocation())
    }
    closeWithError(mark, error)
    None
  }

  /**
    * Checks if a token of kind `needle` can be found before any token of a kind in `before`.
    *
    * This is useful for detecting what grammar rule to use, when language constructs share a prefix.
    * For instance, when sitting on a '{' it's not clear if a block or a record is to come.
    * But if we can find a '|' before either '{' or '}' we know it is a record.
    */
  private def findBefore(needle: TokenKind, before: Array[TokenKind])(implicit s: State): Boolean = {
    var lookahead = 1
    while (!eof()) {
      nth(lookahead) match {
        case t if t == needle => return true
        case t if before.contains(t) => return false
        case TokenKind.Eof => return false
        case _ => lookahead += 1
      }
    }
    false
  }

  /** Separation permissions between a list of items. */
  sealed trait Separation

  private object Separation {
    /**
      * Separator is required and will report an error if missing.
      *
      * @param separator     TokenKind to be used as separator.
      * @param allowTrailing Whether to allow a trailing separator token.
      */
    case class Required(separator: TokenKind, allowTrailing: Boolean = false) extends Separation

    /**
      * Separator is optional and will *not* report an error if missing.
      *
      * @param separator     TokenKind to be used as separator.
      * @param allowTrailing Whether to allow a trailing separator token.
      */
    case class Optional(separator: TokenKind, allowTrailing: Boolean = false) extends Separation

    /** Separator is disallowed. */
    case object None extends Separation
  }

  /**
    * Parses a number of items surrounded by delimiters and separated by some token.
    *
    * Examples of language features that use [[zeroOrMore]]:
    *   - Tuples "(1, 2, 3)".
    *   - Records "{ -y, +z = 3 | r }" <- Note the '| r' part. That can be handled by
    *     `optionallyWith`.
    *   - ParFieldFragments "par (x <- e1; y <- e2; z <- e3) yield ...".
    *
    * and many many more...
    *
    * The function will emit an error if `delimiterL` is not present.
    *
    * @param namedTokenSet  The named token set to be used in an error message. ie. "Expected
    *                       $namedTokenSet before xyz".
    * @param getItem        Function for parsing a single item.
    * @param checkForItem   Function used to check if the next token indicates an item. getItem is
    *                       only called when this returns true.
    * @param breakWhen      Function for deciding if an unexpected token is in the recover set of
    *                       the current context. If it is then parsing of items stops.
    * @param separation     Separation mode. Either required, optional or none.
    * @param delimiterL     The left delimiter.
    * @param delimiterR     The right delimiter.
    * @param optionallyWith Used to parse a single rule before delimiterR but after all items if a
    *                       specific token is found. For instance in a record operation
    *                       "{ +x, -y, z = 3 | w }" we can parse the "| w" part with
    *                       `optionallyWith = Some((TokenKind.Bar, () => expression()))`
    * @return The number of items successfully parsed.
    */
  private def zeroOrMore(
                          namedTokenSet: NamedTokenSet,
                          getItem: () => Mark.Closed,
                          checkForItem: TokenKind => Boolean,
                          breakWhen: TokenKind => Boolean,
                          separation: Separation = Separation.Required(TokenKind.Comma),
                          delimiterL: TokenKind = TokenKind.ParenL,
                          delimiterR: TokenKind = TokenKind.ParenR,
                          optionallyWith: Option[(TokenKind, () => Unit)] = None
                        )(implicit sctx: SyntacticContext, s: State): Int = {
    def atEnd(): Boolean = at(delimiterR) || optionallyWith.exists { case (indicator, _) => at(indicator) }

    if (!at(delimiterL)) {
      expect(delimiterL)
      return 0
    }
    expect(delimiterL)
    var continue = true
    var numItems = 0
    while (continue && !atEnd() && !eof()) {
      val kind = nth(0)
      if (checkForItem(kind)) {
        getItem()
        numItems += 1
        if (!atEnd()) {
          // Check for separator if needed.
          separation match {
            case Separation.Required(separator, _) => expect(separator)
            case Separation.Optional(separator, _) => eat(separator)
            case Separation.None =>
          }
          // Check for trailing separator if needed.
          if (atEnd()) {
            separation match {
              case Separation.Required(separator, false) => closeWithError(open(), TrailingSeparator(separator, sctx, previousSourceLocation()))
              case Separation.Optional(separator, false) => closeWithError(open(), TrailingSeparator(separator, sctx, previousSourceLocation()))
              case _ =>
            }
          }
        }
      } else {
        // We are not at an item (checkForItem returned false).
        // Break out of the loop if we hit one of the tokens in the recover set.
        if (breakWhen(kind)) {
          continue = false
        } else {
          // Otherwise eat one token and continue parsing next item.
          val error = UnexpectedToken(expected = namedTokenSet, actual = Some(nth(0)), sctx, loc = currentSourceLocation())
          advanceWithError(error)
        }
      }
    }
    optionallyWith match {
      case Some((indicator, rule)) => if (eat(indicator)) {
        rule()
      }
      case None =>
    }
    expect(delimiterR)
    numItems
  }

  /**
    * Groups of [[TokenKind]]s that make of the different kinds of names in Flix.
    * So for instance NAME_PARAMETER is all the kinds of tokens that may occur as a parameter identifier.
    *
    * Use these together with [[nameUnqualified]] and [[nameAllowQualified]].
    */
  private val NAME_LIKE: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase, TokenKind.MathSymbol, TokenKind.AsciiOperator, TokenKind.Underscore, TokenKind.NameUnderscore)
  private val NAME_DEFINITION: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase, TokenKind.MathSymbol, TokenKind.AsciiOperator)
  private val NAME_FUNCTION: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.MathSymbol, TokenKind.AsciiOperator)
  private val NAME_PARAMETER: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.MathSymbol, TokenKind.Underscore, TokenKind.NameUnderscore)
  private val NAME_OPERATION_PARAMETER: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.MathSymbol)
  private val NAME_VARIABLE: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.MathSymbol, TokenKind.Underscore, TokenKind.NameUnderscore)
  private val NAME_JAVA: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase, TokenKind.NameUnderscore)
  private val NAME_JAVA_ALIAS: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase)
  private val NAME_QNAME: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase)
  private val NAME_USE: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase, TokenKind.MathSymbol, TokenKind.AsciiOperator)
  private val NAME_PACKAGE: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUppercase)
  private val NAME_FIELD: Set[TokenKind] = Set(TokenKind.NameLowercase)
  private val NAME_LOWERCASE: Set[TokenKind] = Set(TokenKind.NameLowercase)
  private val NAME_JAVA_MEMBER: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.NameUnderscore)
  private val NAME_TYPE: Set[TokenKind] = Set(TokenKind.NameUppercase)
  private val NAME_TYPE_VARIABLE: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.Underscore)
  private val NAME_TRAIT: Set[TokenKind] = Set(TokenKind.NameUppercase)
  private val NAME_KIND: Set[TokenKind] = Set(TokenKind.NameUppercase)
  private val NAME_EFFECT: Set[TokenKind] = Set(TokenKind.NameUppercase)
  private val NAME_MODULE: Set[TokenKind] = Set(TokenKind.NameUppercase)
  private val NAME_TAG: Set[TokenKind] = Set(TokenKind.NameUppercase)
  private val NAME_PREDICATE: Set[TokenKind] = Set(TokenKind.NameUppercase)

  /**
    * The kinds of names that end a qualified name.
    *
    * Such a name is never a qualifier. A dot after it is a method call, e.g. `x.length()` or `∆.length()`.
    */
  private val NAME_TAIL: Set[TokenKind] = Set(TokenKind.NameLowercase, TokenKind.MathSymbol)

  /** Returns a hint if `kind` is a word that is reserved for future use. */
  private def reservedHint(kind: TokenKind): Option[String] = kind match {
    case TokenKind.KeywordReserved(_) => Some(s"${kind.display} is reserved for future use.")
    case _ => None
  }

  /** Consumes a token if kind is in `kinds` and wraps it in a [[TreeKind.Ident]]. */
  private def nameUnqualified(kinds: Set[TokenKind])(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
    val mark = open()

    // Check if we are at a keyword and emit nice error if so.
    val current = nth(0)
    if (current.isKeyword) {
      // If the keyword can start a declaration it's best to leave it be.
      if (!current.isFirstInDecl) {
        advance()
      }
      return closeWithError(mark, UnexpectedToken(
        NamedTokenSet.FromKinds(kinds),
        actual = Some(current),
        sctx = sctx,
        hint = reservedHint(current).orElse(Some(s"${current.display} is a keyword.")),
        loc = previousSourceLocation()
      ))
    }

    if (!expectAny(kinds)) {
      // Not the expected name kind. Eat it anyway if it looks like a name.
      eatAny(NAME_LIKE)
    }
    close(mark, TreeKind.Ident)
  }

  /**
    * Consumes a token if kind is in `kinds` and also consume subsequent dot-separated tokens with
    * kind in `kinds`.
    *
    * @param tail If any kind found is in `tail` then no further dot separated tokens will be
    *             consumed.
    * @param allowTrailingDot If this is `false`, a trailing `.` will result in a parser error.
    */
  private def nameAllowQualified(kinds: Set[TokenKind], allowTrailingDot: Boolean = false, tail: Set[TokenKind] = NAME_TAIL)(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
    val mark = open()

    // Check if we are at a keyword and emit nice error if so.
    val current = nth(0)
    if (current.isKeyword) {
      // If the keyword can start a declaration it's best to leave it be.
      if (!current.isFirstInDecl) {
        advance()
      }
      return closeWithError(mark, UnexpectedToken(
        NamedTokenSet.FromKinds(kinds),
        actual = Some(current),
        sctx = sctx,
        hint = reservedHint(current).orElse(Some(s"${current.display} is a keyword.")),
        loc = previousSourceLocation()
      ))
    }

    val foundToken = expectAnyOpt(kinds)
    if (foundToken.isEmpty) {
      // Not the expected name kind. Eat it anyway if it looks like a name.
      eatAny(NAME_LIKE)
    }
    val first = close(mark, TreeKind.Ident)

    var isTail: Boolean = foundToken.exists(tail.contains)
    var continue = true
    while (continue && !isTail && !eof()) {
      nth(0) match {
        case TokenKind.Dot =>
          if (!kinds.contains(nth(1))) {
            if (!allowTrailingDot) {
              // Trailing dot: stop parsing the qualified name.
              val error = UnexpectedToken(
                expected = NamedTokenSet.FromKinds(kinds),
                actual = None,
                sctx = sctx,
                hint = Some("expect ident after '.'."),
                loc = currentSourceLocation()
              )
              val mark = open()
              advance()
              close(mark, TreeKind.TrailingDot)
              s.errors.append(error)
              continue = false
            } else {
              // Leave the dot for further parsing.
              continue = false
            }
          } else {
            advance() // Eat the dot
            val mark = open()
            val found = expectAnyOpt(kinds)
            found.foreach(t => isTail = tail.contains(t))
            close(mark, TreeKind.Ident)
          }
        case TokenKind.DotWhiteSpace =>
          // Trailing dot, stop parsing the qualified name.
          val error = UnexpectedToken(
            expected = NamedTokenSet.FromKinds(kinds),
            actual = None,
            sctx = sctx,
            hint = Some("expect ident after '.'."),
            loc = currentSourceLocation()
          )
          val mark = open()
          advance()
          close(mark, TreeKind.TrailingDot)
          s.errors.append(error)
          continue = false
        case _ => continue = false
      }
    }

    close(openBefore(first), TreeKind.QName)
  }

  //////////////////////////////////////////////////////////////////////////////////////////////////
  /// GRAMMAR                                                                                     //
  //////////////////////////////////////////////////////////////////////////////////////////////////
  private def root()(implicit s: State): Unit = {
    val mark = open()
    usesOrImports()
    while (!eof()) {
      Decl.declaration()
    }
    close(mark, TreeKind.Root)
  }

  private def usesOrImports()(implicit s: State): Mark.Closed = {
    val mark = open()
    var continue = true
    while (continue && !eof()) {
      nth(0) match {
        case TokenKind.KeywordUse =>
          use()
          eat(TokenKind.Semi)
        case TokenKind.KeywordImport =>
          iimport()
          eat(TokenKind.Semi)
        case _ => continue = false
      }
    }
    close(mark, TreeKind.UsesOrImports.UseOrImportList)
  }

  private def use()(implicit s: State): Mark.Closed = {
    implicit val sctx: SyntacticContext = SyntacticContext.Unknown
    assert(at(TokenKind.KeywordUse))
    val mark = open()
    expect(TokenKind.KeywordUse)
    // Handle the package case: `use flixball::Game.Board`.
    // A `::` with whitespace around it cannot otherwise occur in a use, so it is taken as the separator too.
    // That is also what a dangling `use flixball::` at the end of a line lexes as.
    val hasPackage = NAME_PACKAGE.contains(nth(0)) && (nth(1) == TokenKind.ColonColonTight || nth(1) == TokenKind.ColonColon)
    if (hasPackage) {
      val markPackage = open()
      nameUnqualified(NAME_PACKAGE)
      if (at(TokenKind.ColonColon) && (NAME_USE.contains(nth(1)) || nth(1) == TokenKind.CurlyL)) {
        // A path follows, so the whitespace is around the `::` and not just the end of the line.
        val error = Malformed(
          namedTokenSet = NamedTokenSet.FromKinds(Set(TokenKind.ColonColonTight)),
          sctx = sctx,
          hint = Some(s"Write ${TokenKind.ColonColonTight.display} without whitespace on either side, e.g. 'flixball::Game.Board'."),
          loc = currentSourceLocation()
        )
        advanceWithError(error)
      } else {
        advance()
      }
      close(markPackage, TreeKind.UsesOrImports.Package)
    }
    if (hasPackage && at(TokenKind.CurlyL)) {
      // Handle use many directly after the package: `use flixball::{Game, Board}`.
      useMany()
    } else {
      // A use has no method calls, so no name ends the path: `use M.foo.bar` names `bar` in `M.foo`.
      nameAllowQualified(NAME_USE, allowTrailingDot = true, tail = Set())
      // Handle use many case.
      if (eat(TokenKind.Dot)) {
        if (at(TokenKind.CurlyL)) {
          useMany()
        } else {
          expectAny(Set(TokenKind.NameLowercase, TokenKind.NameUppercase, TokenKind.CurlyL))
        }
      }
    }
    close(mark, TreeKind.UsesOrImports.Use)
  }

  private def useMany()(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
    assert(at(TokenKind.CurlyL))
    val mark = open()
    zeroOrMore(
      namedTokenSet = NamedTokenSet.Name,
      getItem = () => aliasedName(NAME_USE, NAME_USE),
      checkForItem = NAME_USE.contains,
      breakWhen = _.isRecoverInUseOrImport,
      delimiterL = TokenKind.CurlyL,
      delimiterR = TokenKind.CurlyR,
    )
    close(mark, TreeKind.UsesOrImports.UseMany)
  }

  private def iimport()(implicit s: State): Mark.Closed = {
    implicit val sctx: SyntacticContext = SyntacticContext.Unknown
    assert(at(TokenKind.KeywordImport))
    val mark = open()
    expect(TokenKind.KeywordImport)
    nameAllowQualified(NAME_JAVA, allowTrailingDot = true, tail = Set())
    // Handle import many case.
    if (eat(TokenKind.Dot)) {
      if (at(TokenKind.CurlyL)) {
        val mark = open()
        zeroOrMore(
          namedTokenSet = NamedTokenSet.Name,
          getItem = () => aliasedName(NAME_JAVA, NAME_JAVA_ALIAS),
          checkForItem = NAME_JAVA.contains,
          breakWhen = _.isRecoverInUseOrImport,
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR,
        )
        close(mark, TreeKind.UsesOrImports.ImportMany)
      } else {
        expectAny(Set(TokenKind.NameLowercase, TokenKind.NameUppercase, TokenKind.CurlyL))
      }
    }
    close(mark, TreeKind.UsesOrImports.Import)
  }

  /**
    * Consumes a name of a kind in `names`, and an alias of a kind in `aliases` if one follows.
    *
    * An alias is a new name, so `aliases` never holds [[TokenKind.NameUnderscore]].
    */
  private def aliasedName(names: Set[TokenKind], aliases: Set[TokenKind])(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
    var lhs = nameUnqualified(names)
    if (eat(TokenKind.ArrowThickR)) {
      nameUnqualified(aliases)
      lhs = close(openBefore(lhs), TreeKind.UsesOrImports.Alias)
    }
    lhs
  }

  private object Decl {
    def declaration(nestingLevel: Int = 0)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      val mark = open()
      // Handle declarations
      annotations()
      modifiers()
      // Handle modules.
      if (at(TokenKind.KeywordMod)) {
        return moduleDecl(mark, nestingLevel)
      }
      // If a new declaration is added to this then add it to FIRST_DECL too.
      nth(0) match {
        case TokenKind.KeywordTrait => traitDecl(mark)
        case TokenKind.KeywordInstance => instanceDecl(mark)
        case TokenKind.KeywordDef => definitionDecl(mark)
        case TokenKind.KeywordVal => valDecl(mark)
        case TokenKind.KeywordEnum | TokenKind.KeywordRestrictable => enumerationDecl(mark)
        case TokenKind.KeywordStruct => structDecl(mark)
        case TokenKind.KeywordType => typeAliasDecl(mark)
        case TokenKind.KeywordEff => effectDecl(mark)
        case at =>
          val loc = currentSourceLocation()
          val error = UnexpectedToken(expected = NamedTokenSet.Declaration, actual = Some(at), sctx, loc = loc)
          if (nestingLevel == 0) {
            // If we are at top-level (nestingLevel == 0) skip ahead until we hit another declaration.
            // If we are in a module (nestingLevel > 0) we let the module rule handle recovery.
            while (!nth(0).isRecoverInDecl && !eof()) {
              advance()
            }
          }
          closeWithError(mark, error, Some(at))
      }
    }

    private def moduleDecl(mark: Mark.Opened, nestingLevel: Int = 0)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      assert(at(TokenKind.KeywordMod))
      expect(TokenKind.KeywordMod)
      nameAllowQualified(NAME_MODULE)
      expect(TokenKind.CurlyL)
      usesOrImports()
      var continue = true
      while (continue && !eof()) {
        nth(0) match {
          case t if t.isFirstInDecl => declaration(nestingLevel + 1)
          case TokenKind.CurlyR => continue = false
          case at =>
            val markErr = open()
            val loc = currentSourceLocation()
            val error = UnexpectedToken(expected = NamedTokenSet.Declaration, actual = Some(at), sctx, loc = loc)
            // Skip ahead until we find another declaration or a '}', signifying the end of the module.
            while (!nth(0).isRecoverInMod && !eof()) {
              advance()
            }
            closeWithError(markErr, error)
        }
      }
      expect(TokenKind.CurlyR)
      close(mark, TreeKind.Decl.Module)
    }

    private def traitDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Trait
      assert(at(TokenKind.KeywordTrait))
      expect(TokenKind.KeywordTrait)
      nameUnqualified(NAME_TRAIT)
      Type.parameters()
      if (at(TokenKind.KeywordWith)) {
        Type.constraints()
      }
      if (at(TokenKind.CurlyL)) {
        expect(TokenKind.CurlyL)
        var continue = true
        while (continue && !eof()) {
          val annMark = annotations()
          modifiers()
          nth(0) match {
            case TokenKind.CurlyR => continue = false
            case TokenKind.KeywordDef => signatureDecl(openBefore(annMark))
            case TokenKind.KeywordType => associatedTypeSigDecl(openBefore(annMark))
            case at =>
              val errMark = open()
              val loc = currentSourceLocation()
              // Skip ahead until we hit another declaration or a CurlyR.
              while (!nth(0).isFirstInTraitDecl && !eat(TokenKind.CurlyR) && !eof()) {
                advance()
              }
              val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.KeywordType, TokenKind.KeywordDef)), actual = Some(at), sctx, loc = loc)
              closeWithError(errMark, error, Some(at))
          }
        }
        expect(TokenKind.CurlyR)
      }
      close(mark, TreeKind.Decl.Trait)
    }

    private def instanceDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Instance
      assert(at(TokenKind.KeywordInstance))
      expect(TokenKind.KeywordInstance)
      nameAllowQualified(NAME_TRAIT)
      if (!eat(TokenKind.BracketL)) {
        // Produce an error for missing type parameter.
        expect(TokenKind.BracketL, hint = Some("instances must have a type parameter."))
      } else {
        Type.ttype()
        expect(TokenKind.BracketR)
      }
      if (at(TokenKind.KeywordWith)) {
        Type.constraints()
      }
      if (at(TokenKind.KeywordWhere)) {
        equalityConstraints()
      }
      if (at(TokenKind.CurlyL)) {
        expect(TokenKind.CurlyL)
        var continue = true
        while (continue && !eof()) {
          val annMark = annotations()
          modifiers()
          nth(0) match {
            case TokenKind.CurlyR => continue = false
            case TokenKind.KeywordDef => definitionDecl(openBefore(annMark))
            case TokenKind.KeywordRedef => definitionDecl(openBefore(annMark), declKind = TokenKind.KeywordRedef)
            case TokenKind.KeywordType => associatedTypeDefDecl(openBefore(annMark))
            case at =>
              val errMark = open()
              val loc = currentSourceLocation()
              // Skip ahead until we hit another declaration or a CurlyR.
              while (!nth(0).isFirstInInstanceDecl && !eat(TokenKind.CurlyR) && !eof()) {
                advance()
              }
              val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.KeywordType, TokenKind.KeywordDef)), actual = Some(at), sctx, loc = loc)
              closeWithError(errMark, error, Some(at))
          }
        }
        expect(TokenKind.CurlyR)
      }
      close(mark, TreeKind.Decl.Instance)
    }

    private def signatureDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      assert(at(TokenKind.KeywordDef))
      expect(TokenKind.KeywordDef)
      nameUnqualified(NAME_FUNCTION)
      if (at(TokenKind.BracketL)) {
        Type.parameters()
      }
      parameters()
      expect(TokenKind.Colon)
      Type.typeAndEffect()

      if (at(TokenKind.KeywordWith)) {
        Type.constraints()
      }
      if (at(TokenKind.KeywordWhere)) {
        equalityConstraints()
      }
      if (eat(TokenKind.Equal)) {
        Expr.statement()
      }
      close(mark, TreeKind.Decl.Signature)
    }

    private def definitionDecl(mark: Mark.Opened, declKind: TokenKind = TokenKind.KeywordDef)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      assert(at(declKind))
      expect(declKind)
      nameUnqualified(NAME_FUNCTION)
      if (at(TokenKind.BracketL)) {
        Type.parameters()
      }
      parameters()
      expect(TokenKind.Colon)
      Type.typeAndEffect()
      if (at(TokenKind.KeywordWith)) {
        Type.constraints()
      }
      if (at(TokenKind.KeywordWhere)) {
        equalityConstraints()
      }

      // We want to only parse an expression if we see an equal sign to avoid consuming following
      // definitions as LocalDef.
      //
      // In this example we want to avoid consuming 'main' as a nested function, even though 'def'
      // signifies a LocalDef:
      //
      // def f(): Unit // <- no equal sign
      // def main(): Unit = ()
      if (eat(TokenKind.Equal)) {
        Expr.statement()
      } else {
        expect(TokenKind.Equal) // Produce an error for missing '='.
      }

      val treeKind = if (declKind == TokenKind.KeywordRedef) TreeKind.Decl.Redef else TreeKind.Decl.Def
      close(mark, treeKind)
    }

    private def valDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      assert(at(TokenKind.KeywordVal))
      expect(TokenKind.KeywordVal)
      nameUnqualified(NAME_FIELD)
      expect(TokenKind.Colon)
      Type.typeAndEffect()
      if (eat(TokenKind.Equal)) {
        Expr.statement()
      } else {
        expect(TokenKind.Equal) // Produce an error for missing '='.
      }
      close(mark, TreeKind.Decl.Val)
    }

    private def enumerationDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Enum
      assert(atAny(Set(TokenKind.KeywordRestrictable, TokenKind.KeywordEnum)))
      val isRestrictable = eat(TokenKind.KeywordRestrictable)
      expect(TokenKind.KeywordEnum)
      val nameLoc = currentSourceLocation()
      nameUnqualified(NAME_TYPE)
      if (isRestrictable) {
        expect(TokenKind.BracketL)
        val markParam = open()
        nameUnqualified(NAME_LOWERCASE)
        close(markParam, TreeKind.Parameter)
        expect(TokenKind.BracketR)
      }
      if (at(TokenKind.BracketL)) {
        Type.parameters()
      }
      // Singleton short-hand.
      val isShorthand = at(TokenKind.ParenL)
      if (isShorthand) {
        val markBody = open()
        zeroOrMore(
          namedTokenSet = NamedTokenSet.Type,
          getItem = () => Type.ttype(),
          checkForItem = _.isFirstInType,
          breakWhen = _.isRecoverInType,
        )
        close(markBody, TreeKind.CaseBody)
      }
      // Derivations.
      if (at(TokenKind.KeywordWith)) {
        Type.derivations()
      }

      // Enum body.
      if (eat(TokenKind.CurlyL)) {
        // Check for illegal enum using both shorthand and body.
        if (isShorthand) {
          closeWithError(open(), ParseError.IllegalEnum(SyntacticContext.Unknown, nameLoc))
        }
        enumCases()
        expect(TokenKind.CurlyR)
      }
      close(mark, if (isRestrictable) TreeKind.Decl.RestrictableEnum else TreeKind.Decl.Enum)
    }

    private val FIRST_ENUM_CASE: Set[TokenKind] = Set(TokenKind.KeywordCase, TokenKind.Comma)

    private def enumCases()(implicit s: State): Unit = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Enum
      while (!eof() && atAny(FIRST_ENUM_CASE)) {
        // A comma between two cases is kept outside the case nodes, so that the comments between
        // the comma and the next case belong to that case.
        eat(TokenKind.Comma)
        val mark = open()
        // The `case` keyword may be omitted after a comma, as in `case A, B, C`.
        eat(TokenKind.KeywordCase)
        nameUnqualified(NAME_TAG)
        if (at(TokenKind.ParenL)) {
          val markBody = open()
          zeroOrMore(
            namedTokenSet = NamedTokenSet.Type,
            getItem = () => Type.ttype(),
            checkForItem = _.isFirstInType,
            breakWhen = _.isRecoverInDecl
          )
          close(markBody, TreeKind.CaseBody)
        }
        close(mark, TreeKind.Case)
      }
    }

    private def structDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Struct
      assert(at(TokenKind.KeywordStruct))
      expect(TokenKind.KeywordStruct)
      nameUnqualified(NAME_TYPE)
      Type.parameters()
      if (at(TokenKind.CurlyL)) {
        zeroOrMore(
          namedTokenSet = NamedTokenSet.FromKinds(NAME_FIELD),
          getItem = structField,
          checkForItem = token => NAME_FIELD.contains(token) || token.isModifier,
          breakWhen = _.isRecoverInExpr,
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR
        )
      }
      close(mark, TreeKind.Decl.Struct)
    }

    private def structField()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Struct
      val mark = open()
      modifiers()
      nameUnqualified(NAME_FIELD)
      expect(TokenKind.Colon)
      Type.ttype()
      close(mark, TreeKind.StructField)
    }

    private def typeAliasDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Type
      assert(at(TokenKind.KeywordType))
      expect(TokenKind.KeywordType)
      expect(TokenKind.KeywordAlias)
      nameUnqualified(NAME_TYPE)
      if (at(TokenKind.BracketL)) {
        Type.parameters()
      }
      if (eat(TokenKind.Equal)) {
        Type.ttype()
      } else {
        expect(TokenKind.Equal)
      }
      close(mark, TreeKind.Decl.TypeAlias)
    }

    private def associatedTypeSigDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      assert(at(TokenKind.KeywordType))
      expect(TokenKind.KeywordType)
      nameUnqualified(NAME_TYPE)
      if (at(TokenKind.BracketL)) {
        Type.parameters()
      }
      if (eat(TokenKind.Colon)) {
        Type.kind()
      }
      if (eat(TokenKind.Equal)) {
        Type.ttype()
      }
      close(mark, TreeKind.Decl.AssociatedTypeSig)
    }

    private def associatedTypeDefDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      expect(TokenKind.KeywordType)
      nameUnqualified(NAME_TYPE)
      if (at(TokenKind.BracketL)) {
        Type.arguments()
      }
      if (eat(TokenKind.Equal)) {
        Type.ttype()
      }
      close(mark, TreeKind.Decl.AssociatedTypeDef)
    }

    private def effectDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Effect
      assert(at(TokenKind.KeywordEff))
      expect(TokenKind.KeywordEff)
      nameUnqualified(NAME_EFFECT)

      if (at(TokenKind.BracketL)) {
        Type.parameters()
      }

      if (eat(TokenKind.CurlyL)) {
        var continue = true
        while (continue && !eof()) {
          val annMark = annotations()
          modifiers()
          nth(0) match {
            case TokenKind.CurlyR => continue = false
            case TokenKind.KeywordDef => operationDecl(openBefore(annMark))
            case at =>
              val errMark = open()
              val loc = currentSourceLocation()
              // Skip ahead until we hit another declaration or any CurlyR or EOF.
              while (!nth(0).isFirstInEffDecl && !eat(TokenKind.CurlyR) && !eof()) {
                advance()
              }
              val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.KeywordDef)), actual = Some(at), sctx, loc = loc)
              closeWithError(errMark, error, Some(at))
          }
        }
        expect(TokenKind.CurlyR)
      }
      close(mark, TreeKind.Decl.Effect)
    }

    private def operationDecl(mark: Mark.Opened)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      expect(TokenKind.KeywordDef)
      nameUnqualified(NAME_FUNCTION)

      // Check for illegal type parameters.
      if (at(TokenKind.BracketL)) {
        val mark = open()
        val loc = currentSourceLocation()
        Type.parameters()
        closeWithError(mark, ParseError.IllegalOperationTypeParams(SyntacticContext.Unknown, loc))
      }

      if (at(TokenKind.ParenL)) {
        parameters(NAME_OPERATION_PARAMETER)
      }
      expect(TokenKind.Colon)
      val typeLoc = currentSourceLocation()
      Type.ttype()
      // Check for illegal effect.
      if (at(TokenKind.Backslash)) {
        val mark = open()
        eat(TokenKind.Backslash)
        Type.ttype()
        closeWithError(mark, ParseError.IllegalEffectfulOperation(SyntacticContext.Unknown, typeLoc))
      }
      if (at(TokenKind.KeywordWith)) {
        Type.constraints()
      }
      close(mark, TreeKind.Decl.Op)
    }

    private def modifiers()(implicit s: State): Mark.Closed = {
      val mark = open()
      while (nth(0).isModifier && !eof()) {
        advance()
      }
      close(mark, TreeKind.ModifierList)
    }

    def annotations()(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
      val mark = open()
      while (at(TokenKind.Annotation) && !eof()) {
        annotation()
      }
      close(mark, TreeKind.AnnotationList)
    }

    /** Parses an annotation with an optional integer argument, e.g. `@Test` or `@MaxEffVars(16)`. */
    private def annotation()(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
      assert(at(TokenKind.Annotation))
      val mark = open()
      expect(TokenKind.Annotation)
      if (eat(TokenKind.ParenL)) {
        if (!eat(TokenKind.LiteralInt)) {
          // The argument is not an integer. Skip ahead until we hit the closing parenthesis or a declaration.
          val errMark = open()
          val actual = nth(0)
          val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.LiteralInt)), actual = Some(actual), sctx, hint = Some("an annotation argument must be an integer literal."), loc = currentSourceLocation())
          while (!at(TokenKind.ParenR) && !nth(0).isFirstInDecl && !eof()) {
            advance()
          }
          closeWithError(errMark, error, Some(actual))
        }
        expect(TokenKind.ParenR)
      }
      close(mark, TreeKind.Annotation)
    }

    def parameters(names: Set[TokenKind] = NAME_PARAMETER)(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Parameter,
        getItem = () => parameter(names),
        // A wildcard is not a parameter of an operation, but we let `parameter` report it.
        checkForItem = NAME_PARAMETER.contains,
        breakWhen = _.isRecoverInParameters
      )
      close(mark, TreeKind.ParameterList)
    }

    private def parameter(names: Set[TokenKind])(implicit sctx: SyntacticContext, s: State): Mark.Closed = {
      val mark = open()
      nameUnqualified(names)
      if (eat(TokenKind.Colon)) {
        Type.ttype()
      }
      close(mark, TreeKind.Parameter)
    }

    private def equalityConstraints()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Decl.Module
      assert(at(TokenKind.KeywordWhere))
      val mark = open()
      expect(TokenKind.KeywordWhere)
      var continue = nth(0).isFirstInType
      while (continue && !eof()) {
        val markConstraint = open()
        Type.ttype()
        expect(TokenKind.Tilde)
        Type.ttype()
        continue = eat(TokenKind.Comma)
        close(markConstraint, TreeKind.Decl.EqualityConstraintFragment)
      }
      close(mark, TreeKind.Decl.EqualityConstraintList)
    }
  }

  private object Expr {

    /**
      * Parse a statement, which is an expression optionally followed by a semi-colon and another
      * expression.
      *
      * @param rhsIsOptional If false, the right-hand-side expression is not treated as optional.
      */
    def statement(rhsIsOptional: Boolean = true)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      // Formerly recursive: each branch called statement() then wrapped the result with openBefore.
      // Now iterative: each branch adds an expression mark to exprMarks; the tree is built below.
      val exprMarks = ArrayBuffer.empty[Mark.Closed]
      exprMarks.addOne(expression())
      var continue = true
      while (continue) {
        if (eat(TokenKind.Semi)) {
          exprMarks.addOne(expression())
        } else if (nth(0).notBinaryOperator) {
          // This token can only appear as a follow token after an expression within a statement,
          // so we assume the user forgot a semicolon.
          // We create the error and continue parsing as if the semicolon was present.
          val isReal = true
          val errorLoc = SourceLocation.point(isReal, s.src, previousSourceLocation().end)
          closeWithError(open(), ParseError.ExpectedSemicolon(sctx, errorLoc, nth(0)))
          exprMarks.addOne(expression())
        // Error recovery: if the next token can follow a binary operator and we are inside
        // a block expression, we assume an operator or semicolon was accidentally omitted.
        // Examples:
        //   x y      // same line: infer a missing binary operator (e.g. `x + y`)
        //   x
        //   y        // different lines: infer a missing semicolon
        } else if (nth(0).canFollowBinaryOperator && s.inBlock) {
          val isNewLine = previousSourceLocation().end.lineOneIndexed != currentSourceLocation().start.lineOneIndexed
          if (isNewLine) {
            // Different line: infer a missing semicolon
            val isReal = true
            val errorLoc = SourceLocation.point(isReal, s.src, previousSourceLocation().end)
            closeWithError(open(), ParseError.ExpectedSemicolon(sctx, errorLoc, nth(0)))
            exprMarks.addOne(expression())
          } else {
            // Same line: We assume that a binary operator is missing between the two expressions,
            // so we report the error and create a Binary node with a synthetic OperatorError child.
            // The Weeder will detect OperatorError and produce LetMatch(Wild) so both
            // sub-expressions can still be type-checked.
            val errorLoc = mkSourceLocation(previousSourceLocation().end, currentSourceLocation().start)
            s.errors.append(ParseError.MissingBinaryOperator(sctx, errorLoc))
            val lastIdx = exprMarks.length - 1
            val mark = openBefore(exprMarks(lastIdx))
            val markOp = open()
            close(open(), TreeKind.OperatorError)
            close(markOp, TreeKind.Operator)
            expression()
            var lhs = close(mark, TreeKind.Expr.Binary)
            lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
            exprMarks(lastIdx) = lhs
            // A following statement is optional here (unlike the branches above where
            // we know another statement must follow). Only parse one if a ';' is present.
            if (!eat(TokenKind.Semi)) {
              continue = false
            } else {
              exprMarks.addOne(expression())
            }
          }
        } else {
          continue = false
        }
      }
      // Check rhsIsOptional only when no continuation was found (same as
      // the final else-if branch in the former recursive version).
      if (exprMarks.length == 1 && !rhsIsOptional) {
        // TODO: We could add a parse error hint as an argument to statement like:
        //       "Add an expression after the let-binding like so: 'let x = <expr1>; <expr2>'".
        expect(TokenKind.Semi)
      }
      // Build right-nested Statement tree from right to left.
      // openBefore inserts at the mark's position, shifting all tokens rightward.
      // Going right to left ensures each insertion only affects already-processed marks.
      var result = exprMarks.last
      var i = exprMarks.length - 2
      while (i >= 0) {
        val stm = close(openBefore(exprMarks(i)), TreeKind.Expr.Statement)
        result = close(openBefore(stm), TreeKind.Expr.Expr)
        i -= 1
      }
      result
    }

    def expression(leftOpt: Option[Op] = None)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      var lhs = exprDelimited()
      // Handle chained calls and record lookups.
      var continue = true
      while (continue) {
        nth(0) match {
          case TokenKind.ParenL => // Function call.
            val mark = openBefore(lhs)
            arguments()
            lhs = close(mark, TreeKind.Expr.Apply)
            lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
          case TokenKind.Dot if NAME_JAVA_MEMBER.contains(nth(1)) => // Invoke method.
            val mark = openBefore(lhs)
            eat(TokenKind.Dot)
            nameUnqualified(NAME_JAVA_MEMBER)
            // `exp.f` is a Java field lookup and `exp.f(..)` is a Java method invocation.
            if (at(TokenKind.ParenL)) {
              arguments()
              lhs = close(mark, TreeKind.Expr.InvokeMethod)
            } else {
              lhs = close(mark, TreeKind.Expr.GetField)
            }
            lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
          case TokenKind.Hash if nth(1) == TokenKind.NameLowercase => // Record lookup.
            val mark = openBefore(lhs)
            eat(TokenKind.Hash)
            nameUnqualified(NAME_FIELD)
            lhs = close(mark, TreeKind.Expr.RecordSelect)
            lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
          case TokenKind.ArrowThinRTight if nth(1) == TokenKind.NameLowercase => // Struct get or put.
            val mark = openBefore(lhs)
            eat(TokenKind.ArrowThinRTight)
            nameUnqualified(NAME_FIELD)
            if (at(TokenKind.Equal)) { // Struct put.
              eat(TokenKind.Equal)
              val mark2 = open()
              expression()
              close(mark2, TreeKind.Expr.StructPutRHS)
              lhs = close(mark, TreeKind.Expr.StructPut)
              lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
            } else { // Struct get.
              lhs = close(mark, TreeKind.Expr.StructGet)
              lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
            }
          case TokenKind.BracketL =>
            val mark = openBefore(lhs)
            eat(TokenKind.BracketL)
            expression()
            expect(TokenKind.BracketR)
            if (at(TokenKind.Equal)) { // Index write.
              eat(TokenKind.Equal)
              expression()
              lhs = close(mark, TreeKind.Expr.IndexMut)
              lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
            } else { // Index read.
              lhs = close(mark, TreeKind.Expr.Index)
              lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
            }
          case _ => continue = false
        }
      }
      // Handle binary operators.
      continue = true
      while (continue) {
        peekBinaryOp() match {
          case Some(right) =>
            leftOpt match {
              case Some(left) if !Op.rightBindsTighter(left, right) =>
                // We want to allow an unbounded number of cons `a :: b :: c :: ...`.
                // Hence we special case on whether the left token is ::. If it is,
                // we avoid consuming any fuel.
                // The next nth lookup will always fail, so we add fuel to account for it.
                if (left == BinaryOp.ColonColon) s.fuel += 1
                continue = false
              case _ =>
                val mark = openBefore(lhs)
                binaryOp()
                expression(Some(right))
                lhs = close(mark, TreeKind.Expr.Binary)
                lhs = close(openBefore(lhs), TreeKind.Expr.Expr)
            }
          case None =>
            // Non-operator or EOF.
            // Add fuel for the same reason as above.
            if (leftOpt.contains(BinaryOp.ColonColon)) s.fuel += 1
            continue = false
        }
      }

      lhs
    }

    /**
      * Returns true if the expression looks like a block expression.
      *
      * Does not guarantee that the expression successfully parses to an expression.
      */
    private def isBlockExpr()(implicit s: State): Boolean = {
      if (!at(TokenKind.CurlyL)) {
        return false
      }
      // Determines if a '{' is opening a block, a record literal, or a record operation.
      // We can discern between record ops and literals vs. blocks by looking at the next two
      // tokens.
      (nth(1), nth(2)) match {
        case (TokenKind.CurlyR, _)
             | (TokenKind.NameLowercase, TokenKind.Equal)
             | (TokenKind.Plus, TokenKind.NameLowercase)
             | (TokenKind.Minus, TokenKind.NameLowercase) =>
          // Either `{ +y = expr | expr }` or `{ x = expr }`.
          // Both are parsed the same and the difference is handled in Weeder.
          false
        case _ => true
      }
    }

    /** Returns the binary operator type of the current token if applicable. */
    private def peekBinaryOp()(implicit s: State): Option[BinaryOp] = {
      nth(0) match {
        case TokenKind.AngleL => Some(BinaryOp.AngleL)
        case TokenKind.AngleLEqual => Some(BinaryOp.AngleLEqual)
        case TokenKind.AngleR => Some(BinaryOp.AngleR)
        case TokenKind.AngleREqual => Some(BinaryOp.AngleREqual)
        case TokenKind.AngledEqual => Some(BinaryOp.AngledEqual)
        case TokenKind.AngledPlus => Some(BinaryOp.AngledPlus)
        case TokenKind.BangEqual => Some(BinaryOp.BangEqual)
        case TokenKind.ColonColon => Some(BinaryOp.ColonColon)
        case TokenKind.ColonColonTight => Some(BinaryOp.ColonColon)
        case TokenKind.EqualEqual => Some(BinaryOp.EqualEqual)
        case TokenKind.KeywordAnd => Some(BinaryOp.And)
        case TokenKind.KeywordInstanceOf => Some(BinaryOp.InstanceOf)
        case TokenKind.KeywordOr => Some(BinaryOp.Or)
        case TokenKind.MathSymbol => Some(BinaryOp.UserOp)
        case TokenKind.Minus => Some(BinaryOp.Minus)
        case TokenKind.Plus => Some(BinaryOp.Plus)
        case TokenKind.Slash => Some(BinaryOp.Slash)
        case TokenKind.Star => Some(BinaryOp.Star)
        case TokenKind.Tick => Some(BinaryOp.UserOp)
        case TokenKind.ColonColonColon => Some(BinaryOp.TripleColon)
        case TokenKind.AsciiOperator => Some(BinaryOp.UserOp)
        case _ => None
      }
    }

    private val FIRST_BINARY_OP: Set[TokenKind] = Set(
      TokenKind.AngleL,
      TokenKind.AngleLEqual,
      TokenKind.AngleR,
      TokenKind.AngleREqual,
      TokenKind.AngledEqual,
      TokenKind.AngledPlus,
      TokenKind.AsciiOperator,
      TokenKind.BangEqual,
      TokenKind.ColonColon,
      TokenKind.ColonColonColon,
      TokenKind.ColonColonTight,
      TokenKind.EqualEqual,
      TokenKind.KeywordAnd,
      TokenKind.KeywordInstanceOf,
      TokenKind.KeywordOr,
      TokenKind.MathSymbol,
      TokenKind.Minus,
      TokenKind.Plus,
      TokenKind.Slash,
      TokenKind.Star,
      TokenKind.Tick,
    )

    private def binaryOp()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(atAny(FIRST_BINARY_OP))
      peekBinaryOp() match {
        case Some(BinaryOp.UserOp) if at(TokenKind.Tick) =>
          backtickedName()
        case Some(_) =>
          val markOp = open()
          advance()
          close(markOp, TreeKind.Operator)
        case None =>
          val markOp = open()
          val error = ParseError.UnexpectedToken(NamedTokenSet.FromKinds(FIRST_BINARY_OP), Some(nth(0)), sctx, None, currentSourceLocation())
          closeWithError(markOp, error, Some(nth(0)))
      }
    }

    private def backtickedName()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.Tick))
      val mark = open()
      advance()
      nameAllowQualified(NAME_DEFINITION)
      expect(TokenKind.Tick, Some("Backticked name is missing a closing '`'"))
      close(mark, TreeKind.Operator)
    }

    /** Returns the unary operator type of the current token, or `None` if the current token is not a unary operator. */
    private def peekUnaryOp(kind: TokenKind): Option[UnaryOp] = {
      kind match {
        case TokenKind.KeywordForce => Some(UnaryOp.Force)
        case TokenKind.KeywordLazy => Some(UnaryOp.Lazy)
        case TokenKind.KeywordNot => Some(UnaryOp.Not)
        case TokenKind.Minus => Some(UnaryOp.Minus)
        case TokenKind.Plus => Some(UnaryOp.Plus)
        case _ => None
      }
    }

    sealed trait Op {

      /** Precedence for operators, a higher number binds tighter. */
      private def precedence: Int = this match {
        case BinaryOp.Or => 1
        case BinaryOp.And => 2
        case BinaryOp.EqualEqual | BinaryOp.AngledEqual | BinaryOp.BangEqual => 3
        case BinaryOp.AngleL | BinaryOp.AngleR | BinaryOp.AngleLEqual | BinaryOp.AngleREqual => 4
        case BinaryOp.InstanceOf => 5
        case BinaryOp.ColonColon | BinaryOp.TripleColon => 6
        case BinaryOp.Plus | BinaryOp.Minus => 7
        case BinaryOp.Star | BinaryOp.Slash => 8
        case BinaryOp.AngledPlus => 9
        // A backticked name, an ASCII operator, and a math symbol have the same precedence.
        case BinaryOp.UserOp => 10
        // A unary operator binds tighter than every binary operator.
        case UnaryOp.Force | UnaryOp.Lazy | UnaryOp.Minus | UnaryOp.Not | UnaryOp.Plus => 11
      }

      /**
        * These operators are right associative.
        * "x :: y :: z" becomes "x :: (y :: z)" rather than "(x :: y) :: z".
        */
      private def isRightAssoc: Boolean = this match {
        case BinaryOp.TripleColon => true
        case BinaryOp.ColonColon => true
        case _ => false
      }
    }

    private object Op {
      def rightBindsTighter(left: Op, right: Op): Boolean = {
        if (left.precedence == right.precedence && left.isRightAssoc) {
          true
        } else {
          right.precedence > left.precedence
        }
      }
    }

    sealed trait UnaryOp extends Op

    private object UnaryOp {

      case object Force extends UnaryOp

      case object Lazy extends UnaryOp

      case object Minus extends UnaryOp

      case object Not extends UnaryOp

      case object Plus extends UnaryOp

    }

    sealed trait BinaryOp extends Op

    private object BinaryOp {

      case object And extends BinaryOp

      case object AngleL extends BinaryOp

      case object AngleLEqual extends BinaryOp

      case object AngleR extends BinaryOp

      case object AngleREqual extends BinaryOp

      case object AngledEqual extends BinaryOp

      case object AngledPlus extends BinaryOp

      case object BangEqual extends BinaryOp

      case object ColonColon extends BinaryOp

      case object EqualEqual extends BinaryOp

      case object InstanceOf extends BinaryOp

      case object Minus extends BinaryOp

      case object Or extends BinaryOp

      case object Plus extends BinaryOp

      case object Slash extends BinaryOp

      case object Star extends BinaryOp

      case object TripleColon extends BinaryOp

      case object UserOp extends BinaryOp

    }

    private def arguments()(implicit s: State): Unit = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      if (nth(0) != TokenKind.ParenL) return
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = argument,
        // Remove KeywordDef from isFirstExpr for arguments only.
        // This handles the common case of incomplete arguments followed by another declaration gracefully.
        // For instance:
        // def foo(): Int32 = bar(
        // def main(): Unit = ()
        // In this example, if we had KeywordDef, main would be read as a LocalDef expression!
        checkForItem = kind => kind != TokenKind.KeywordDef && kind.isFirstInExp,
        breakWhen = _.isRecoverInExpr
      )
      close(mark, TreeKind.ArgumentList)
    }

    private def argument()(implicit s: State): Mark.Closed = {
      val mark = open()
      expression()
      if (eat(TokenKind.Equal)) {
        expression()
        close(mark, TreeKind.ArgumentNamed)
      } else {
        close(mark, TreeKind.Argument)
      }
    }

    private def exprDelimited()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      // If a new expression is added here then add it to FIRST_EXPR too.
      val mark = open()
      nth(0) match {
        case TokenKind.DebugInterpolator => debugInterpolator()
        case TokenKind.KeywordOpenVariant => openVariantExpr()
        case TokenKind.KeywordOpenVariantAs => openVariantAsExpr()
        case TokenKind.HoleNamed
             | TokenKind.HoleAnonymous => holeExpr()
        case TokenKind.HoleVariable => holeVariableExpr()
        case TokenKind.KeywordUse => useExpr()
        case TokenKind.LiteralString
             | TokenKind.LiteralChar
             | TokenKind.LiteralFloat
             | TokenKind.LiteralFloat32
             | TokenKind.LiteralFloat64
             | TokenKind.LiteralBigDecimal
             | TokenKind.LiteralInt
             | TokenKind.LiteralInt8
             | TokenKind.LiteralInt16
             | TokenKind.LiteralInt32
             | TokenKind.LiteralInt64
             | TokenKind.LiteralBigInt
             | TokenKind.KeywordTrue
             | TokenKind.KeywordFalse
             | TokenKind.KeywordNull
             | TokenKind.LiteralRegex => literalExpr()
        case TokenKind.ParenL => parenOrTupleOrLambdaExpr()
        case TokenKind.Underscore => if (nth(1) == TokenKind.ArrowThinRWhitespace) unaryLambdaExpr() else nameUnqualified(NAME_VARIABLE)
        case TokenKind.NameUnderscore => if (nth(1) == TokenKind.ArrowThinRWhitespace) unaryLambdaExpr() else nameUnqualified(NAME_VARIABLE)
        case TokenKind.NameLowercase if nth(1) == TokenKind.ArrowThinRWhitespace => unaryLambdaExpr()
        case TokenKind.NameLowercase => nameAllowQualified(NAME_FIELD)
        case TokenKind.NameUppercase
             | TokenKind.MathSymbol => if (nth(1) == TokenKind.ArrowThinRWhitespace) unaryLambdaExpr() else nameAllowQualified(NAME_DEFINITION)
        case TokenKind.Minus
             | TokenKind.KeywordNot
             | TokenKind.Plus
             | TokenKind.KeywordLazy
             | TokenKind.KeywordForce => unaryExpr()
        case TokenKind.KeywordIf => ifThenElseExpr()
        case TokenKind.KeywordLet => letMatchExpr()
        case TokenKind.Annotation | TokenKind.KeywordDef => localDefExpr()
        case TokenKind.KeywordRegion => regionExpr()
        case TokenKind.KeywordMatch => matchOrMatchLambdaExpr()
        case TokenKind.KeywordChoose
             | TokenKind.KeywordChooseStar => restrictableChooseExpr()
        case TokenKind.KeywordForA => forApplicativeExpr()
        case TokenKind.KeywordForeach => foreachExpr()
        case TokenKind.KeywordForM => forMonadicExpr()
        case TokenKind.CurlyL => blockOrRecordExpr()
        case TokenKind.ArrayHash => arrayLiteralExpr()
        case TokenKind.VectorHash => vectorLiteralExpr()
        case TokenKind.ListHash => listLiteralExpr()
        case TokenKind.SetHash => setLiteralExpr()
        case TokenKind.MapHash => mapLiteralExpr()
        case TokenKind.KeywordCheckedCast => checkedTypeCastExpr()
        case TokenKind.KeywordCheckedECast => checkedEffectCastExpr()
        case TokenKind.KeywordUncheckedCast => uncheckedCastExpr()
        case TokenKind.KeywordUnsafe => unsafeExpr()
        case TokenKind.KeywordRun => runExpr()
        case TokenKind.KeywordHandler => handlerExpr()
        case TokenKind.KeywordTry => tryExpr()
        case TokenKind.KeywordThrow => throwExpr()
        case TokenKind.KeywordNew => ambiguousNewExpr()
        case TokenKind.KeywordSuper => invokeSuperExpr()
        case TokenKind.KeywordGlobal => globalExpr()
        case TokenKind.KeywordSelect => selectExpr()
        case TokenKind.KeywordSpawn => spawnExpr()
        case TokenKind.KeywordDiscard => discardExpr()
        case TokenKind.KeywordPar => parYieldExpr()
        case TokenKind.KeywordPSolve => fixpointSolveExpr(isPSolve = true)
        case TokenKind.HashCurlyL => fixpointConstraintSetExpr()
        case TokenKind.HashParenL => fixpointLambdaExpr()
        case TokenKind.KeywordPQuery => fixpointPQueryExpr()
        case TokenKind.KeywordSolve => fixpointSolveExpr(isPSolve = false)
        case TokenKind.KeywordInject => fixpointInjectExpr()
        case TokenKind.KeywordQuery => fixpointQueryExpr()
        case TokenKind.BuiltIn => intrinsicExpr()
        case TokenKind.LiteralStringInterpolationL => interpolatedStringExpr()
        case TokenKind.KeywordEMatch => extMatchExpr()
        case TokenKind.KeywordXvar => extTagExpr()
        case t =>
          val mark = open()
          val error = UnexpectedToken(expected = NamedTokenSet.Expression, actual = Some(t), sctx, hint = reservedHint(t), loc = currentSourceLocation())
          advance()
          closeWithError(mark, error)
      }
      close(mark, TreeKind.Expr.Expr)
    }

    private def openVariantExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordOpenVariant))
      val mark = open()
      expect(TokenKind.KeywordOpenVariant)
      nameAllowQualified(NAME_QNAME)
      close(mark, TreeKind.Expr.OpenVariant)
    }

    private def openVariantAsExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordOpenVariantAs))
      val mark = open()
      expect(TokenKind.KeywordOpenVariantAs)
      nameAllowQualified(NAME_QNAME)
      expression()
      close(mark, TreeKind.Expr.OpenVariantAs)
    }

    private def holeExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(atAny(Set(TokenKind.HoleNamed, TokenKind.HoleAnonymous)))
      val mark = open()
      nth(0) match {
        case TokenKind.HoleAnonymous =>
          advance()
          close(mark, TreeKind.Expr.Hole)
        case TokenKind.HoleNamed =>
          nameUnqualified(Set(TokenKind.HoleNamed))
          close(mark, TreeKind.Expr.Hole)
        case _ => throw InternalCompilerException("Parser assert missed case", currentSourceLocation())
      }
    }

    private def holeVariableExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.HoleVariable))
      val mark = open()
      nameUnqualified(Set(TokenKind.HoleVariable))
      close(mark, TreeKind.Expr.HoleVariable)
    }

    private def useExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      use()
      expect(TokenKind.Semi)
      statement()
      close(mark, TreeKind.Expr.Use)
    }

    private def literalExpr()(implicit s: State): Mark.Closed = {
      val mark = open()
      advance()
      close(mark, TreeKind.Expr.Literal)
    }

    private def parenOrTupleOrLambdaExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.ParenL))
      (nth(0), nth(1), nth(2)) match {
        // Detect unit tuple.
        case (TokenKind.ParenL, TokenKind.ParenR, _) =>
          // Detect unit lambda `() -> expr`.
          if (nth(2) == TokenKind.ArrowThinRWhitespace) {
            lambda()
          } else {
            val mark = open()
            advance()
            advance()
            close(mark, TreeKind.Expr.Tuple)
          }

        case (TokenKind.ParenL, tok, TokenKind.ParenR) if tok.isOperator =>
          val mark = open()
          advance()
          val opMark = open()
          advance()
          close(opMark, TreeKind.Operator)
          advance()
          close(mark, TreeKind.Expr.OperatorAsLambda)

        case (TokenKind.ParenL, _, _) =>
          // Detect lambda function declaration.
          val isLambda = {
            var level = 1
            var curlyLevel = 0
            var lookAhead = 0
            val tokensLeft = s.visible.length - s.position
            while (level > 0 && lookAhead < tokensLeft && !eof()) {
              lookAhead += 1
              nth(lookAhead) match {
                case TokenKind.ParenL => level += 1
                case TokenKind.ParenR => level -= 1
                case TokenKind.CurlyL | TokenKind.HashCurlyL => curlyLevel += 1
                case TokenKind.CurlyR if level == 1 =>
                  if (curlyLevel == 0) {
                    // Hitting '}' on top-level is a clear indicator that something is wrong,
                    // most likely the terminating ')' was forgotten.
                    return advanceWithError(Malformed(NamedTokenSet.Tuple, sctx, loc = currentSourceLocation()))
                  } else {
                    curlyLevel -= 1
                  }
                case TokenKind.Eof => return advanceWithError(Malformed(NamedTokenSet.Tuple, sctx, loc = currentSourceLocation()))
                case _ =>
              }
            }
            nth(lookAhead + 1) == TokenKind.ArrowThinRWhitespace
          }

          if (isLambda) {
            lambda()
          } else {
            parenOrTupleOrAscribe()
          }

        case (t, _, _) =>
          val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.ParenL)), actual = Some(t), sctx, loc = currentSourceLocation())
          advanceWithError(error)
      }
    }

    private def lambda()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      Decl.parameters()
      expect(TokenKind.ArrowThinRWhitespace)
      expression()
      close(mark, TreeKind.Expr.Lambda)
    }

    private def parenOrTupleOrAscribe()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      expect(TokenKind.ParenL)
      val markExpr = expression()
      // Distinguish between expression in parenthesis, type ascriptions, and tuples.
      nth(0) match {
        // Type ascription.
        case TokenKind.Colon =>
          expect(TokenKind.Colon)
          withWildType(Type.typeAndEffect())
          expect(TokenKind.ParenR)
          close(mark, TreeKind.Expr.Ascribe)
        // Tuple.
        case TokenKind.Equal | TokenKind.Comma =>
          if (eat(TokenKind.Equal)) {
            expression()
            close(openBefore(markExpr), TreeKind.ArgumentNamed)
          } else {
            close(openBefore(markExpr), TreeKind.Argument)
          }
          while (!at(TokenKind.ParenR) && !eof()) {
            eat(TokenKind.Comma)
            argument()
          }
          expect(TokenKind.ParenR)
          close(mark, TreeKind.Expr.Tuple)
        // Paren.
        case _ =>
          expect(TokenKind.ParenR)
          close(mark, TreeKind.Expr.Paren)
      }
    }

    private def extMatchExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val (isLambda, mark) = detectMatchLambda(TokenKind.KeywordEMatch)
      if (isLambda) {
        Pattern.pattern()
        expect(TokenKind.ArrowThinRWhitespace)
        expression()
        close(mark, TreeKind.Expr.LambdaExtMatch)
      } else {
        expression()
        zeroOrMore(
          namedTokenSet = NamedTokenSet.ExtMatchRule,
          checkForItem = _ == TokenKind.KeywordCase,
          getItem = extMatchRule,
          breakWhen = _.isRecoverInExpr,
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR,
          separation = Separation.Optional(TokenKind.Comma)
        )(SyntacticContext.Expr.MatchBody, s)
        close(mark, TreeKind.Expr.ExtMatch)
      }  
    }

    private def extTagExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordXvar))
      val mark = open()
      expect(TokenKind.KeywordXvar)
      nameUnqualified(NAME_TAG)
      nth(0) match {
        case TokenKind.ParenL => arguments()
        case _ => ()
      }
      close(mark, TreeKind.Expr.ExtTag)
    }

    private def unaryLambdaExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      val markParams = open()
      val markParam = open()
      nameUnqualified(NAME_PARAMETER)
      close(markParam, TreeKind.Parameter)
      close(markParams, TreeKind.ParameterList)
      expect(TokenKind.ArrowThinRWhitespace)
      expression()
      close(mark, TreeKind.Expr.Lambda)
    }

    private val FIRST_EXPR_UNARY: Set[TokenKind] = Set(
      TokenKind.Minus,
      TokenKind.KeywordNot,
      TokenKind.Plus,
      TokenKind.KeywordLazy,
      TokenKind.KeywordForce
    )

    private def unaryExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      val opKind = nth(0)
      val markOp = open()
      expectAny(FIRST_EXPR_UNARY)
      close(markOp, TreeKind.Operator)
      expression(leftOpt = peekUnaryOp(opKind))
      close(mark, TreeKind.Expr.Unary)
    }

    private def ifThenElseExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordIf))
      val mark = open()
      expect(TokenKind.KeywordIf)
      expect(TokenKind.ParenL)
      expression()
      expect(TokenKind.ParenR)
      val thenIsBlockish = isBlockExpr()
      expression()
      if (eat(TokenKind.KeywordElse)) {
        // Only call expression, if we found an 'else'. Otherwise when it is missing, defs might
        // get read as let-rec-defs.
        expression()
      } else if (!thenIsBlockish) {
        // `if (exp1) exp2` is illegal, but `if (exp1) { exp2 }` is not
        val error = UnexpectedToken(NamedTokenSet.FromKinds(Set(TokenKind.KeywordElse)), actual = None, sctx, hint = Some("an if expression without an else branch must be enclosed in braces."), currentSourceLocation())
        closeWithError(open(), error)
      }
      close(mark, TreeKind.Expr.IfThenElse)
    }

    /** Runs `parse` with the wildcard type `_` allowed in the types it reads. */
    private def withWildType(parse: => Mark.Closed)(implicit s: State): Mark.Closed = {
      val wasAllowed = s.allowWildType
      s.allowWildType = true
      val result = parse
      s.allowWildType = wasAllowed
      result
    }

    private def letMatchExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordLet))
      val mark = open()
      expect(TokenKind.KeywordLet)
      Pattern.pattern()
      if (eat(TokenKind.Colon)) {
        withWildType(Type.ttype())
      }
      expect(TokenKind.Equal)
      statement(rhsIsOptional = false)
      close(mark, TreeKind.Expr.LetMatch)
    }

    private def localDefExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(atAny(Set(TokenKind.Annotation, TokenKind.KeywordDef)))
      val mark = open()
      Decl.annotations()
      expect(TokenKind.KeywordDef)
      nameUnqualified(NAME_FUNCTION)
      Decl.parameters()
      if (eat(TokenKind.Colon)) {
        Type.typeAndEffect()
      }
      expect(TokenKind.Equal)
      statement(rhsIsOptional = false)
      close(mark, TreeKind.Expr.LocalDef)
    }

    private def regionExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordRegion))
      val mark = open()
      expect(TokenKind.KeywordRegion)
      nameUnqualified(NAME_VARIABLE)
      if (at(TokenKind.CurlyL)) {
        block()
      }
      close(mark, TreeKind.Expr.Region)
    }

    private def block()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.CurlyL))
      val mark = open()
      expect(TokenKind.CurlyL)
      if (eat(TokenKind.CurlyR)) { // Handle an empty block.
        return close(mark, TreeKind.Expr.RecordOperation)
      }
      val wasInBlock = s.inBlock
      s.inBlock = true
      statement()
      s.inBlock = wasInBlock
      expect(TokenKind.CurlyR)
      close(mark, TreeKind.Expr.Block)
    }

    private def matchOrMatchLambdaExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val (isLambda, mark) = detectMatchLambda(TokenKind.KeywordMatch)

      if (isLambda) {
        Pattern.pattern()
        expect(TokenKind.ArrowThinRWhitespace)
        expression()
        close(mark, TreeKind.Expr.LambdaMatch)
      } else {
      expression()
        zeroOrMore(
          namedTokenSet = NamedTokenSet.MatchRule,
          checkForItem = _ == TokenKind.KeywordCase,
          getItem = matchRule,
          breakWhen = _.isRecoverInExpr,
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR,
          separation = Separation.Optional(TokenKind.Comma)
        )(SyntacticContext.Expr.MatchBody, s)
        close(mark, TreeKind.Expr.Match)
      }
    }

    /**
      * Detects a match-lambda expression, returning `true` if is a match-lambda along with an opened mark.
      * It is up to the caller to close the mark again by parsing the rest.
      * The opened mark is always opened right before the keyword, i.e.,
      * `*mark* keyword ... -> ...` or `*mark* keyword ... { case ... => ... }`.
      * The cursor is placed *after* the keyword, since this function consumes `keyword`.
      * In other words, if the expression is well-formed, then the cursor is placed as follows:
      * `keyword *cursor* pat -> ...` or `keyword *cursor* exp { ... }`.
      *
      * Returns `(true, mark)` it detects a match-lambda.
      *
      * Returns `(false, mark)` if it does not detect a match-lambda.
      *
      * @param keyword the keyword to expect at the start of the expression. Will be consumed by this function.
      *                Must be either [[TokenKind.KeywordMatch]] or [[TokenKind.KeywordEMatch]].
      */
    private def detectMatchLambda(keyword: TokenKind)(implicit sctx: SyntacticContext, s: State): (Boolean, Mark.Opened) = {
      assert(TokenKind.KeywordMatch == keyword || TokenKind.KeywordEMatch == keyword, "expected 'match' or 'ematch' keyword as start of match-lambda")
      assert(at(keyword))
      val mark = open()
      expect(keyword)
      var lookAhead = 0
      var result = false
      var continue = true
      // We need to track the parenthesis nesting level to handle match-expressions
      // that include lambdas, e.g., `match f(x -> g(x)) { case ... }`.
      // In these cases the ArrowThin __does not__ indicate that the expression being parsed is
      // a match lambda.
      var parenNestingLevel = 0
      while (continue && !eof()) {
        nth(lookAhead) match {
          // match `expr { case ... }`.
          case TokenKind.KeywordCase => continue = false
          // match `pattern -> expr`.
          case TokenKind.ArrowThinRWhitespace if parenNestingLevel == 0 => result = true; continue = false
          case TokenKind.ParenL => parenNestingLevel += 1; lookAhead += 1
          case TokenKind.ParenR => parenNestingLevel -= 1; lookAhead += 1
          case TokenKind.Eof => continue = false
          case t if t.isFirstInDecl => continue = false
          case _ => lookAhead += 1
        }
      }
      (result, mark)
    }

    private def matchRule()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.MatchBody
      assert(at(TokenKind.KeywordCase))
      val mark = open()
      expect(TokenKind.KeywordCase)
      Pattern.pattern()
      if (eat(TokenKind.KeywordIf)) {
        expression()
      }
      if (eat(TokenKind.Equal)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotEqual(sctx, previousSourceLocation()))
      } else if (eat(TokenKind.ArrowThinRTight) || eat(TokenKind.ArrowThinRWhitespace)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotArrowThinR(sctx, previousSourceLocation()))
      } else {
        expect(TokenKind.ArrowThickR)
      }
      statement()
      close(mark, TreeKind.Expr.MatchRuleFragment)
    }

    private def extMatchRule()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordCase))
      val mark = open()
      expect(TokenKind.KeywordCase)
      Pattern.pattern()
      if (eat(TokenKind.Equal)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotEqual(sctx, previousSourceLocation()))
      } else if (eat(TokenKind.ArrowThinRTight) || eat(TokenKind.ArrowThinRWhitespace)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotArrowThinR(sctx, previousSourceLocation()))
      } else {
        expect(TokenKind.ArrowThickR)
      }
      statement()
      close(mark, TreeKind.Expr.ExtMatchRuleFragment)
    }

    private def restrictableChooseExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(atAny(Set(TokenKind.KeywordChoose, TokenKind.KeywordChooseStar)))
      val mark = open()
      val isStar = eat(TokenKind.KeywordChooseStar)
      if (!isStar) {
        expect(TokenKind.KeywordChoose)
      }
      expression()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.MatchRule,
        checkForItem = _ == TokenKind.KeywordCase,
        getItem = matchRule,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR,
        separation = Separation.Optional(TokenKind.Comma)
      )
      close(mark, if (isStar) TreeKind.Expr.RestrictableChooseStar else TreeKind.Expr.RestrictableChoose)
    }

    private def forApplicativeExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordForA))
      val mark = open()
      expect(TokenKind.KeywordForA)
      // Only generator patterns are allowed here - Weeder must verify this.
      forFragments()
      expect(TokenKind.KeywordYield)
      expression()
      close(mark, TreeKind.Expr.ForApplicative)
    }

    private def foreachExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordForeach))
      val mark = open()
      val kind: TreeKind = TreeKind.Expr.Foreach
      expect(TokenKind.KeywordForeach)
      forFragments()
      expression()
      close(mark, kind)
    }

    private def forMonadicExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordForM))
      val mark = open()
      expect(TokenKind.KeywordForM)
      forFragments()
      expect(TokenKind.KeywordYield)
      expression()
      close(mark, TreeKind.Expr.ForMonadic)
    }

    private def forFragments()(implicit s: State): Unit = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      zeroOrMore(
        namedTokenSet = NamedTokenSet.ForFragment,
        checkForItem = t => t.isFirstInPattern || t == TokenKind.KeywordIf,
        getItem = () =>
          if (at(TokenKind.KeywordIf)) {
            guardFragment()
          } else {
            generatorOrLetFragment()
          },
        breakWhen = t => t == TokenKind.KeywordYield || t.isRecoverInExpr,
        separation = Separation.Required(TokenKind.Semi)
      )
    }

    private def guardFragment()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordIf))
      val mark = open()
      expect(TokenKind.KeywordIf)
      expression()
      close(mark, TreeKind.Expr.ForFragmentGuard)
    }

    private def generatorOrLetFragment()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      Pattern.pattern()
      val isGenerator = eat(TokenKind.ArrowThinL)
      if (!isGenerator) {
        expect(TokenKind.Equal)
      }
      expression()
      close(mark, if (isGenerator) {
        TreeKind.Expr.ForFragmentGenerator
      } else {
        TreeKind.Expr.ForFragmentLet
      })
    }

    private def blockOrRecordExpr()(implicit s: State): Mark.Closed = {
      assert(at(TokenKind.CurlyL))
      if (isBlockExpr())
        block()
      else
        recordOperation()
    }

    private def recordOperation()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.CurlyL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(Set(TokenKind.Plus, TokenKind.Minus, TokenKind.NameLowercase)),
        getItem = recordOp,
        checkForItem = _.isFirstInRecordOp,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR,
        optionallyWith = Some((TokenKind.Bar, () => expression()))
      )
      close(mark, TreeKind.Expr.RecordOperation)
    }

    private def recordOp()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      nth(0) match {
        case TokenKind.Plus =>
          advance()
          nameUnqualified(NAME_FIELD)
          expect(TokenKind.Equal)
          expression()
          close(mark, TreeKind.Expr.RecordOpExtend)
        case TokenKind.Minus =>
          advance()
          nameUnqualified(NAME_FIELD)
          close(mark, TreeKind.Expr.RecordOpRestrict)
        case TokenKind.NameLowercase =>
          nameUnqualified(NAME_FIELD)
          expect(TokenKind.Equal)
          expression()
          close(mark, TreeKind.Expr.RecordOpUpdate)
        case at =>
          val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.Plus, TokenKind.Minus, TokenKind.NameLowercase)), actual = Some(at), sctx, loc = currentSourceLocation())
          advanceWithError(error, Some(mark))
      }
    }

    private def arrayLiteralExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.ArrayHash))
      val mark = open()
      expect(TokenKind.ArrayHash)
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = () => expression(),
        checkForItem = _.isFirstInExp,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR
      )
      regionName()
      close(mark, TreeKind.Expr.LiteralArray)
    }

    private def regionName()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      expect(TokenKind.At)
      expression()
      close(mark, TreeKind.Expr.RegionName)
    }

    private def vectorLiteralExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.VectorHash))
      val mark = open()
      expect(TokenKind.VectorHash)
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = () => expression(),
        checkForItem = _.isFirstInExp,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR
      )
      close(mark, TreeKind.Expr.LiteralVector)
    }

    private def listLiteralExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.ListHash))
      val mark = open()
      expect(TokenKind.ListHash)
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = () => expression(),
        checkForItem = _.isFirstInExp,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR
      )
      close(mark, TreeKind.Expr.LiteralList)
    }

    private def setLiteralExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.SetHash))
      val mark = open()
      expect(TokenKind.SetHash)
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = () => expression(),
        checkForItem = _.isFirstInExp,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR
      )
      close(mark, TreeKind.Expr.LiteralSet)
    }

    private def mapLiteralExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.MapHash))
      val mark = open()
      expect(TokenKind.MapHash)
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = mapLiteralValue,
        checkForItem = _.isFirstInExp,
        breakWhen = _.isRecoverInExpr,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR
      )
      close(mark, TreeKind.Expr.LiteralMap)
    }

    private def mapLiteralValue()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      expression()
      if (eat(TokenKind.Equal)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotEqual(sctx, previousSourceLocation()))
      } else if (eat(TokenKind.ArrowThinRTight) || eat(TokenKind.ArrowThinRWhitespace)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotArrowThinR(sctx, previousSourceLocation()))
      } else {
        expect(TokenKind.ArrowThickR)
      }
      expression()
      close(mark, TreeKind.Expr.LiteralMapKeyValueFragment)
    }

    private def checkedTypeCastExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordCheckedCast))
      val mark = open()
      expect(TokenKind.KeywordCheckedCast)
      if (eat(TokenKind.ParenL)) {
        expression()
        expect(TokenKind.ParenR)
      }
      close(mark, TreeKind.Expr.CheckedTypeCast)
    }

    private def checkedEffectCastExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordCheckedECast))
      val mark = open()
      expect(TokenKind.KeywordCheckedECast)
      if (eat(TokenKind.ParenL)) {
        expression()
        expect(TokenKind.ParenR)
      }
      close(mark, TreeKind.Expr.CheckedEffectCast)
    }

    private def uncheckedCastExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordUncheckedCast))
      val mark = open()
      expect(TokenKind.KeywordUncheckedCast)
      if (eat(TokenKind.ParenL)) {
        expression()
        if (eat(TokenKind.KeywordAs)) {
          withWildType(Type.typeAndEffect())
        }
        expect(TokenKind.ParenR)
      }
      close(mark, TreeKind.Expr.UncheckedCast)
    }

    /**
      * `'unsafe' TTYPE [as TTYPE] { STATEMENT }`
      *
      * produces
      *
      *   - TreeKind.Expr.Unsafe
      *     - TreeKind.Type.Type
      *     - TreeKind.UnsafeAsEffFragment
      *       - TreeKind.Type.Type
      *     - TreeKind.Expr.Expr
      */
    private def unsafeExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordUnsafe))
      val mark = open()
      expect(TokenKind.KeywordUnsafe)
      Type.ttype()
      if (at(TokenKind.KeywordAs)) {
        eat(TokenKind.KeywordAs)
        val mark = open()
        Type.ttype()
        close(mark, TreeKind.Expr.UnsafeAsEffFragment)
      }
      expect(TokenKind.CurlyL)
      statement()
      expect(TokenKind.CurlyR)
      close(mark, TreeKind.Expr.Unsafe)
    }

    /**
      * `'run' EXPRESSION ('with' EXPRESSION)*`
      *
      * produces
      *   - TreeKind.Expr.Run
      *     - TreeKind.Expr.RunWithBodyExpr
      *     - TreeKind.Expr.RunWithBodyExpr
      *     - .. (potentially zero)
      */
    private def runExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordRun))
      val mark = open()
      expect(TokenKind.KeywordRun)
      expression()
      while (at(TokenKind.KeywordWith)) {
        withBody()
      }
      close(mark, TreeKind.Expr.Run)
    }

    private def handlerExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordHandler))
      val mark = open()
      expect(TokenKind.KeywordHandler)
      nameAllowQualified(NAME_EFFECT)
      if (at(TokenKind.CurlyL)) {
        zeroOrMore(
          namedTokenSet = NamedTokenSet.WithRule,
          getItem = withRule,
          checkForItem = kind => kind == TokenKind.KeywordDef,
          breakWhen = _.isRecoverInExpr,
          separation = Separation.Optional(TokenKind.Comma),
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR
        )
      } else {
        s.errors.append(ParseError.UnexpectedToken(expected = NamedTokenSet.FromKinds(Set(TokenKind.CurlyL)), actual = Some(nth(0)), sctx = sctx, loc = currentSourceLocation()))
      }
      close(mark, TreeKind.Expr.Handler)
    }

    private def tryExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordTry))
      val mark = open()
      expect(TokenKind.KeywordTry)
      expression()
      while (at(TokenKind.KeywordCatch)) {
        catchBody()
      }
      close(mark, TreeKind.Expr.Try)
    }

    private def catchBody()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordCatch))
      val mark = open()
      expect(TokenKind.KeywordCatch)
      zeroOrMore(
        namedTokenSet = NamedTokenSet.CatchRule,
        getItem = catchRule,
        checkForItem = _ == TokenKind.KeywordCase,
        breakWhen = _.isRecoverInExpr,
        separation = Separation.Optional(TokenKind.Comma),
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR
      )
      close(mark, TreeKind.Expr.TryCatchBodyFragment)
    }

    private def catchRule()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      expect(TokenKind.KeywordCase)
      nameUnqualified(NAME_VARIABLE)
      expect(TokenKind.Colon)
      nameAllowQualified(NAME_JAVA, tail = Set())
      if (eat(TokenKind.Equal)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotEqual(sctx, previousSourceLocation()))
      } else if (eat(TokenKind.ArrowThinRTight) || eat(TokenKind.ArrowThinRWhitespace)) {
        closeWithError(open(), ParseError.ExpectedArrowThickRGotArrowThinR(sctx, previousSourceLocation()))
      }
      else {
        expect(TokenKind.ArrowThickR)
      }
      statement()
      close(mark, TreeKind.Expr.TryCatchRuleFragment)
    }

    private def withBody()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordWith))
      val mark = open()
      expect(TokenKind.KeywordWith)
      expression()
      close(mark, TreeKind.Expr.RunWithBodyExpr)
    }

    private def withRule()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordDef))
      val mark = open()
      expect(TokenKind.KeywordDef)
      nameUnqualified(NAME_FUNCTION)
      Decl.parameters()
      expect(TokenKind.Equal)
      expression()
      close(mark, TreeKind.Expr.RunWithRuleFragment)
    }

    private def throwExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordThrow))
      val mark = open()
      expect(TokenKind.KeywordThrow)
      expression()
      close(mark, TreeKind.Expr.Throw)
    }

    private def invokeSuperExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordSuper))
      val mark = open()
      expect(TokenKind.KeywordSuper)
      if (at(TokenKind.Dot)) {
        // super.method(args)
        eat(TokenKind.Dot)
        nameUnqualified(NAME_JAVA)
        arguments()
        close(mark, TreeKind.Expr.InvokeSuperMethod)
      } else {
        // super(args)
        arguments()
        close(mark, TreeKind.Expr.InvokeSuperConstructor)
      }
    }

    private def ambiguousNewExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordNew))
      val mark = open()
      expect(TokenKind.KeywordNew)
      Type.ttype()

      // Either NewStruct, NewObject, or InvokeConstructor.
      if (at(TokenKind.At)) {
        // Either `new Struct @ rc {field1 = expr1, field2 = expr2, ...}`
        //     or `new Struct @ rc {}`.
        expect(TokenKind.At)
        expression()
        if (!at(TokenKind.CurlyL)) {
          expect(TokenKind.CurlyL)
        } else {
          zeroOrMore(
            namedTokenSet = NamedTokenSet.FromKinds(NAME_FIELD),
            checkForItem = NAME_FIELD.contains,
            getItem = structFieldInit,
            breakWhen = _.isRecoverInExpr,
            separation = Separation.Required(TokenKind.Comma),
            delimiterL = TokenKind.CurlyL,
            delimiterR = TokenKind.CurlyR
          )
        }
        close(mark, TreeKind.Expr.AmbiguousNew)
      } else if (at(TokenKind.CurlyL)) {
        // `new Type { ... }`.
        zeroOrMore(
          namedTokenSet = NamedTokenSet.FromKinds(Set(TokenKind.KeywordDef, TokenKind.Annotation)),
          checkForItem = kind => kind == TokenKind.KeywordDef || kind == TokenKind.Annotation,
          getItem = () => {
            // Skip past any annotations, and their arguments, to find the `def` keyword.
            var defOffset = 0
            while (nth(defOffset) == TokenKind.Annotation) {
              defOffset += 1
              if (nth(defOffset) == TokenKind.ParenL && nth(defOffset + 1) == TokenKind.LiteralInt && nth(defOffset + 2) == TokenKind.ParenR) {
                defOffset += 3
              }
            }
            // If `def` is followed by `new`, parse as JvmConstructor; otherwise JvmMethod.
            if (nth(defOffset + 1) == TokenKind.KeywordNew) jvmConstructor()
            else jvmMethod()
          },
          breakWhen = _.isRecoverInExpr,
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR,
          separation = Separation.None
        )
        close(mark, TreeKind.Expr.AmbiguousNew)
      } else {
        // `new Type(exps...)`.
        arguments()
        close(mark, TreeKind.Expr.InvokeConstructor)
      }
    }

    private def structFieldInit()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      nameUnqualified(NAME_FIELD)
      expect(TokenKind.Equal)
      expression()
      close(mark, TreeKind.Expr.LiteralStructFieldFragment)
    }

    private def jvmMethod()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      Decl.annotations()
      assert(at(TokenKind.KeywordDef))
      expect(TokenKind.KeywordDef)
      nameUnqualified(NAME_JAVA)
      Decl.parameters()
      expect(TokenKind.Colon)
      Type.typeAndEffect()
      expect(TokenKind.Equal)
      Expr.statement()
      close(mark, TreeKind.Expr.JvmMethod)
    }

    private def jvmConstructor()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      assert(at(TokenKind.KeywordDef))
      expect(TokenKind.KeywordDef)
      expect(TokenKind.KeywordNew)
      expect(TokenKind.ParenL)
      expect(TokenKind.ParenR)
      expect(TokenKind.Colon)
      Type.typeAndEffect()
      expect(TokenKind.Equal)
      Expr.statement()
      close(mark, TreeKind.Expr.JvmConstructor)
    }

    private def globalExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordGlobal))
      val mark = open()
      expect(TokenKind.KeywordGlobal)
      close(mark, TreeKind.Expr.Global)
    }

    private def selectExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordSelect))
      val mark = open()
      expect(TokenKind.KeywordSelect)
      expect(TokenKind.CurlyL)
      // We can't use zeroOrMore here because there's special semantics.
      // The wildcard rule `case _ => ...` must be the last one.
      var continue = true
      while (continue && at(TokenKind.KeywordCase) && !eof()) {
        val ruleMark = open()
        expect(TokenKind.KeywordCase)
        val isDefault = findBefore(TokenKind.ArrowThickR, Array(TokenKind.ArrowThinL))
        if (isDefault) {
          // Only the last rule can be a wildcard rule so stop after this one.
          continue = false
          expect(TokenKind.Underscore)
          expect(TokenKind.ArrowThickR)
          statement()
          close(ruleMark, TreeKind.Expr.SelectRuleDefaultFragment)
        } else {
          nameUnqualified(NAME_VARIABLE)
          expect(TokenKind.ArrowThinL)
          // Note that only "Channel.recv" and "recv" are allowed for this name.
          // We don't want to reserve "Channel" and "recv" as keywords,
          // so parsing it as a qname is fine.
          nameAllowQualified(NAME_QNAME)
          expect(TokenKind.ParenL)
          expression()
          expect(TokenKind.ParenR)
          expect(TokenKind.ArrowThickR)
          statement()
          close(ruleMark, TreeKind.Expr.SelectRuleFragment)
        }
      }
      expect(TokenKind.CurlyR)

      close(mark, TreeKind.Expr.Select)
    }

    private def spawnExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordSpawn))
      val mark = open()
      expect(TokenKind.KeywordSpawn)
      expression()
      regionName()
      close(mark, TreeKind.Expr.Spawn)
    }

    private def discardExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordDiscard))
      val mark = open()
      expect(TokenKind.KeywordDiscard)
      expression()
      close(mark, TreeKind.Expr.Discard)
    }

    private def parYieldExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordPar))
      val mark = open()
      expect(TokenKind.KeywordPar)
      if (at(TokenKind.ParenL)) {
        zeroOrMore(
          namedTokenSet = NamedTokenSet.Pattern,
          getItem = parYieldFragment,
          checkForItem = _.isFirstInPattern,
          separation = Separation.Required(TokenKind.Semi),
          breakWhen = kind => kind == TokenKind.KeywordYield || kind.isRecoverInExpr
        )
      }
      expect(TokenKind.KeywordYield)
      expression()
      close(mark, TreeKind.Expr.ParYield)
    }

    private def parYieldFragment()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      Pattern.pattern()
      expect(TokenKind.ArrowThinL)
      expression()
      close(mark, TreeKind.Expr.ParYieldFragment)
    }

    private def fixpointConstraintSetExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.HashCurlyL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_PREDICATE),
        checkForItem = NAME_PREDICATE.contains,
        getItem = fixpointConstraint,
        delimiterL = TokenKind.HashCurlyL,
        delimiterR = TokenKind.CurlyR,
        separation = Separation.None,
        breakWhen = _.isRecoverInExpr,
      )
      close(mark, TreeKind.Expr.FixpointConstraintSet)
    }

    private def fixpointConstraint()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()
      Predicate.head()
      if (eat(TokenKind.ColonMinus)) {
        Predicate.body()
        while (eat(TokenKind.Comma) && !eof()) {
          Predicate.body()
        }
      }
      expect(TokenKind.DotWhiteSpace, hint = Some("Datalog constraints must end with a '.'"))
      close(mark, TreeKind.Expr.FixpointConstraint)
    }

    private def fixpointLambdaExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.HashParenL))
      val mark = open()
      Predicate.params()
      expect(TokenKind.ArrowThinRWhitespace)
      expression()
      close(mark, TreeKind.Expr.FixpointLambda)
    }

    private def fixpointSolveExpr(isPSolve: Boolean)(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val expectedToken = if (isPSolve) TokenKind.KeywordPSolve else TokenKind.KeywordSolve
      assert(at(expectedToken))
      val mark = open()
      expect(expectedToken)
      expression()
      while (eat(TokenKind.Comma) && !eof()) {
        expression()
      }

      if (isPSolve) {
        return close(mark, TreeKind.Expr.FixpointSolveWithProvenance)
      }
      if (eat(TokenKind.KeywordProject)) {
        nameUnqualified(NAME_PREDICATE)
        while (eat(TokenKind.Comma) && !eof()) {
          nameUnqualified(NAME_PREDICATE)
        }
      }
      close(mark, TreeKind.Expr.FixpointSolveWithProject)
    }

    private def fixpointInjectExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordInject))
      val mark = open()
      expect(TokenKind.KeywordInject)
      expression()
      while (eat(TokenKind.Comma) && !eof()) {
        expression()
      }
      expect(TokenKind.KeywordInto)
      predicateAndArity()
      while (eat(TokenKind.Comma) && !eof()) {
        predicateAndArity()
      }
      close(mark, TreeKind.Expr.FixpointInject)
    }

    private def fixpointPQueryExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordPQuery))
      val mark = open()
      expect(TokenKind.KeywordPQuery)
      expression()
      while (eat(TokenKind.Comma) && !eof()) {
        expression()
      }
      fixpointPQuerySelect()
      fixpointPQueryWith()
      close(mark, TreeKind.Expr.FixpointQueryWithProvenance)
    }

    private def fixpointPQuerySelect()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      expect(TokenKind.KeywordSelect)
      Predicate.head()
      close(mark, TreeKind.Expr.FixpointSelect)
    }

    private def fixpointPQueryWith()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      expect(TokenKind.KeywordWith)
      nth(0) match {
        case TokenKind.CurlyL => zeroOrMore(
          namedTokenSet = NamedTokenSet.FromKinds(NAME_PREDICATE),
          getItem = () => nameUnqualified(NAME_PREDICATE),
          checkForItem = NAME_PREDICATE.contains,
          breakWhen = _.isRecoverInExpr,
          delimiterL = TokenKind.CurlyL,
          delimiterR = TokenKind.CurlyR
        )
        case t => closeWithError(open(), UnexpectedToken(
          expected = NamedTokenSet.FromKinds(Set(TokenKind.CurlyL)),
          actual = Some(t),
          sctx,
          hint = Some("provide a list of predicates"),
          loc = currentSourceLocation()
        ))
      }
      close(mark, TreeKind.Expr.FixpointWith)
    }

    private def fixpointQueryExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordQuery))
      val mark = open()
      expect(TokenKind.KeywordQuery)
      expression()
      while (eat(TokenKind.Comma) && !eof()) {
        expression()
      }
      if (at(TokenKind.KeywordSelect)) {
        fixpointQuerySelect()
      }
      if (at(TokenKind.KeywordFrom)) {
        fixpointQueryFrom()
      }
      if (at(TokenKind.KeywordWhere)) {
        fixpointQueryWhere()
      }
      close(mark, TreeKind.Expr.FixpointQuery)
    }

    private def fixpointQuerySelect()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordSelect))
      val mark = open()
      expect(TokenKind.KeywordSelect)
      (nth(0), nth(1)) match {
        case (TokenKind.ParenL, TokenKind.ParenR) => expression()
        case (TokenKind.ParenL, _) => zeroOrMore(
          namedTokenSet = NamedTokenSet.Expression,
          getItem = () => expression(),
          checkForItem = _.isFirstInExp,
          breakWhen = _.isRecoverInExpr
        )
        case _ => expression()
      }
      close(mark, TreeKind.Expr.FixpointSelect)
    }

    private def fixpointQueryFrom()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordFrom))
      val mark = open()
      expect(TokenKind.KeywordFrom)
      Predicate.atom()
      while (eat(TokenKind.Comma) && !eof()) {
        Predicate.atom()
      }
      close(mark, TreeKind.Expr.FixpointFromFragment)
    }

    private def fixpointQueryWhere()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(at(TokenKind.KeywordWhere))
      val mark = open()
      expect(TokenKind.KeywordWhere)
      expression()
      close(mark, TreeKind.Expr.FixpointWhere)
    }

    private def predicateAndArity()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      val mark = open()
      nameUnqualified(NAME_PREDICATE)

      val hint = "provide a predicate arity such as: Pred/1"
      // check for shape "/2"
      expect(TokenKind.Slash, hint = Some(hint))
      expect(TokenKind.LiteralInt, hint = Some(hint))

      close(mark, TreeKind.PredicateAndArity)
    }

    private def intrinsicExpr()(implicit s: State): Mark.Closed = {
      val mark = open()
      advance()
      close(mark, TreeKind.Expr.Intrinsic)
    }

    private def debugInterpolator()(implicit s: State): Mark.Closed = {
      eat(TokenKind.DebugInterpolator)
      val mark = open()
      exprDelimited()
      close(mark, TreeKind.Expr.DebugInterpolator)
    }

    private val FIRST_EXPR_INTERPOLATED_STRING: Set[TokenKind] = Set(TokenKind.LiteralStringInterpolationL)

    private def interpolatedStringExpr()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.OtherExpr
      assert(atAny(FIRST_EXPR_INTERPOLATED_STRING))
      val mark = open()

      def atTerminator(kind: Option[TokenKind]) = kind match {
        case Some(TokenKind.LiteralStringInterpolationL) => at(TokenKind.LiteralStringInterpolationR)
        case _ => false
      }

      def getOpener: Option[TokenKind] = nth(0) match {
        case TokenKind.LiteralStringInterpolationL => advance(); Some(TokenKind.LiteralStringInterpolationL)
        case _ => None
      }

      // A `}${` token both closes the current interpolation and opens the next one (e.g. between the two
      // interpolations in `"${x}${y}"`). When such a token appears right after an opener, the current
      // interpolation is empty (e.g. the first `${}` in `"${}${x}"`). It is distinguished from a nested string
      // opener `"${` (e.g. in `"${ "${x}" }"`) by its leading `}`.
      def atEmptyInterpolation: Boolean =
        at(TokenKind.LiteralStringInterpolationL) && nthToken(0).exists(_.text.startsWith("}"))

      var lastOpener = getOpener
      while (lastOpener.isDefined && !eof()) {
        if (atTerminator(lastOpener)) {
          lastOpener = None // Terminate the loop.
        } else if (atEmptyInterpolation) {
          // Skip the empty interpolation, leaving the openers adjacent in the tree so the Weeder reports it.
          lastOpener = getOpener
        } else {
          expression()
          lastOpener = getOpener // Try to get nested interpolation.
        }
      }
      expectAny(Set(TokenKind.LiteralStringInterpolationR))
      close(mark, TreeKind.Expr.StringInterpolation)
    }
  }

  private object Pattern {
    def pattern()(implicit s: State): Mark.Closed = {
      // If a new pattern is added here then add it to FIRST_PATTERN too.
      val mark = open()
      var lhs = nth(0) match {
        case TokenKind.NameLowercase
             | TokenKind.MathSymbol
             | TokenKind.Underscore
             | TokenKind.NameUnderscore
             | TokenKind.KeywordQuery => variablePat()
        case TokenKind.LiteralString
             | TokenKind.LiteralChar
             | TokenKind.LiteralFloat
             | TokenKind.LiteralFloat32
             | TokenKind.LiteralFloat64
             | TokenKind.LiteralBigDecimal
             | TokenKind.LiteralInt
             | TokenKind.LiteralInt8
             | TokenKind.LiteralInt16
             | TokenKind.LiteralInt32
             | TokenKind.LiteralInt64
             | TokenKind.LiteralBigInt
             | TokenKind.KeywordTrue
             | TokenKind.KeywordFalse
             | TokenKind.LiteralRegex
             | TokenKind.KeywordNull => literalPat()
        case TokenKind.NameUppercase => tagPat()
        case TokenKind.ParenL => tuplePat()
        case TokenKind.CurlyL => recordPat()
        case TokenKind.Minus => unaryPat()
        case t =>
          val mark = open()
          val error = UnexpectedToken(expected = NamedTokenSet.Pattern, actual = Some(t), hint = reservedHint(t), loc = currentSourceLocation())
          closeWithError(mark, error)
      }
      // Handle FCons.
      if (eat(TokenKind.ColonColon) || eat(TokenKind.ColonColonTight)) {
        lhs = close(openBefore(lhs), TreeKind.Pattern.Pattern)
        pattern()
        close(openBefore(lhs), TreeKind.Pattern.FCons)
      }
      close(mark, TreeKind.Pattern.Pattern)
    }

    private def variablePat()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      nameUnqualified(NAME_VARIABLE)
      close(mark, TreeKind.Pattern.Variable)
    }

    private def literalPat()(implicit s: State): Mark.Closed = {
      val mark = open()
      advance()
      close(mark, TreeKind.Pattern.Literal)
    }

    private def tagPat()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      nameAllowQualified(NAME_TAG)
      if (at(TokenKind.ParenL)) {
        tagBodyPat()
      }
      close(mark, TreeKind.Pattern.Tag)
    }

    private def tagBodyPat()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.ParenL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Pattern,
        getItem = pattern,
        checkForItem = _.isFirstInPattern,
        breakWhen = _.isRecoverInExpr,
      )
      close(mark, TreeKind.Pattern.TagBody)
    }

    private def tuplePat()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.ParenL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Pattern,
        getItem = pattern,
        checkForItem = _.isFirstInPattern,
        breakWhen = _.isRecoverInExpr,
      )
      close(mark, TreeKind.Pattern.Tuple)
    }

    private def recordPat()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.CurlyL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_FIELD),
        getItem = recordField,
        checkForItem = NAME_FIELD.contains,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR,
        optionallyWith = Some((TokenKind.Bar, () => pattern())),
        breakWhen = _.isRecoverInExpr,
      )
      close(mark, TreeKind.Pattern.Record)
    }

    private def recordField()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      nameUnqualified(NAME_FIELD)
      if (eat(TokenKind.Equal)) {
        pattern()
      }
      close(mark, TreeKind.Pattern.RecordFieldFragment)
    }

    private def unaryPat()(implicit s: State): Mark.Closed = {
      val mark = open()
      val opMark = open()
      advance()
      close(opMark, TreeKind.Operator)
      advance()
      close(mark, TreeKind.Pattern.Unary)
    }
  }

  private object Type {
    def typeAndEffect()(implicit s: State): Mark.Closed = {
      val lhs = ttype()
      if (eat(TokenKind.Backslash)) {
        val mark = open()
        ttype()
        close(mark, TreeKind.Type.Effect)
      } else if (eat(TokenKind.Slash)) {
        closeWithError(open(), ParseError.ExpectedBackslashGotSlash(SyntacticContext.Unknown, previousSourceLocation()))
        val mark = open()
        ttype()
        close(mark, TreeKind.Type.Effect)
      } else lhs
    }

    def ttype(left: TokenKind = TokenKind.Eof)(implicit s: State): Mark.Closed = {
      if (left == TokenKind.ArrowThinRWhitespace) return typeAndEffect()
      var lhs = typeDelimited()
      // Handle Type argument application.
      while (at(TokenKind.BracketL)) {
        val mark = openBefore(lhs)
        arguments()
        lhs = close(mark, TreeKind.Type.Apply)
        lhs = close(openBefore(lhs), TreeKind.Type.Type)
      }
      // Handle binary operators.
      var continue = true
      while (continue) {
        val right = nth(0)
        if (right == TokenKind.Tilde) {
          // This branch is hit when tilde is used like a binary operator.
          // That only happens in equality constraints, and in that case,
          // we want to let that rule continue instead of producing a binary type expression.
          continue = false
        } else if (rightBindsTighter(left, right)) {
          val mark = openBefore(lhs)
          val markOp = open()
          advance()
          close(markOp, TreeKind.Operator)
          ttype(right)
          lhs = close(mark, TreeKind.Type.Binary)
          lhs = close(openBefore(lhs), TreeKind.Type.Type)
        } else {
          continue = false
        }
      }
      // Handle kind ascriptions.
      if (eat(TokenKind.Colon)) {
        Type.kind()
        lhs = close(openBefore(lhs), TreeKind.Type.Ascribe)
        lhs = close(openBefore(lhs), TreeKind.Type.Type)
      }

      lhs
    }

    /**
      * Returns the precedence of the type operator `kind`, a higher number binds tighter.
      *
      * Returns `-1` if `kind` is not a type operator.
      */
    private def typeOpPrecedence(kind: TokenKind): Int = kind match {
      // Binary operators.
      case TokenKind.ArrowThinRWhitespace => 1
      case TokenKind.KeywordRvadd => 2
      case TokenKind.KeywordRvsub => 2
      case TokenKind.KeywordRvand => 3
      case TokenKind.Plus => 4
      case TokenKind.Minus => 4
      case TokenKind.Ampersand => 5
      case TokenKind.KeywordOr => 6
      case TokenKind.KeywordXor => 7
      case TokenKind.KeywordAnd => 8
      // Unary operators.
      case TokenKind.KeywordRvnot => 9
      case TokenKind.Tilde => 9
      case TokenKind.KeywordNot => 9
      // Not a type operator.
      case _ => -1
    }

    private def rightBindsTighter(left: TokenKind, right: TokenKind): Boolean = {
      val rt = typeOpPrecedence(right)
      if (rt == -1) {
        return false
      }

      val lt = typeOpPrecedence(left)
      if (lt == -1) {
        assert(left == TokenKind.Eof)
        return true
      }
      // This `>` (instead of `>=`) means that operators with equal precedence are left-associative.
      // E.g. `t + eff1 + eff2` becomes `(t + eff1) + eff2` rather than `t + (eff1 + eff2)`.
      rt > lt
    }

    def arguments()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Type,
        getItem = argument,
        checkForItem = _.isFirstInType,
        delimiterL = TokenKind.BracketL,
        delimiterR = TokenKind.BracketR,
        breakWhen = _.isRecoverInType,
      )
      close(mark, TreeKind.Type.ArgumentList)
    }

    private def argument()(implicit s: State): Mark.Closed = {
      val mark = open()
      ttype()
      close(mark, TreeKind.Type.Argument)
    }

    def parameters()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Parameter,
        getItem = parameter,
        // A math symbol or a wildcard is not a type parameter, but we let `parameter` report it.
        checkForItem = NAME_PARAMETER.contains,
        delimiterL = TokenKind.BracketL,
        delimiterR = TokenKind.BracketR,
        breakWhen = _.isRecoverInType,
      )
      close(mark, TreeKind.TypeParameterList)
    }

    private def parameter()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      if (at(TokenKind.MathSymbol)) {
        return advanceWithError(mathSymbolInType(NamedTokenSet.Parameter), Some(mark))
      }
      nameUnqualified(NAME_LOWERCASE)
      if (at(TokenKind.Colon)) {
        expect(TokenKind.Colon)
        Type.kind()
      }
      close(mark, TreeKind.Parameter)
    }

    def constraints()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.KeywordWith))
      val mark = open()
      expect(TokenKind.KeywordWith)
      // Can't use zeroOrMore here since there's are no delimiterR.
      var continue = true
      while (continue && !eof()) {
        // A name of another kind is not a trait, but we let `constraint` report it.
        if (atAny(NAME_LIKE)) {
          constraint()
        } else {
          val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(NAME_TRAIT), actual = Some(nth(0)), loc = currentSourceLocation())
          closeWithError(open(), error)
          continue = false
        }
        if (!eat(TokenKind.Comma)) {
          continue = false
        }
      }
      close(mark, TreeKind.Type.ConstraintList)
    }

    private def constraint()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      nameAllowQualified(NAME_TRAIT)
      expect(TokenKind.BracketL)
      Type.ttype()
      expect(TokenKind.BracketR)
      close(mark, TreeKind.Type.Constraint)
    }

    def derivations()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.KeywordWith))
      val mark = open()
      expect(TokenKind.KeywordWith)
      // Can't use zeroOrMore here since there's are no delimiterR.
      var continue = true
      while (continue && !eof()) {
        if (atAny(NAME_QNAME)) {
          nameAllowQualified(NAME_QNAME)
        } else {
          val error = UnexpectedToken(expected = NamedTokenSet.FromKinds(NAME_QNAME), actual = Some(nth(0)), loc = currentSourceLocation())
          closeWithError(open(), error)
          continue = false
        }
        if (!eat(TokenKind.Comma)) {
          continue = false
        }
      }
      close(mark, TreeKind.DerivationList)
    }

    private def typeDelimited()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      // If a new type is added here then add it to TYPE_FIRST too.
      val mark = open()
      nth(0) match {
        case TokenKind.NameUppercase => nameAllowQualified(NAME_TYPE)
        case TokenKind.Underscore if s.allowWildType => nameUnqualified(NAME_TYPE_VARIABLE)
        case TokenKind.Underscore => advanceWithError(wildcardInType(TokenKind.Underscore))
        case TokenKind.NameUnderscore => advanceWithError(wildcardInType(TokenKind.NameUnderscore))
        case TokenKind.MathSymbol => advanceWithError(mathSymbolInType(NamedTokenSet.Type))
        case TokenKind.NameLowercase => variableType()
        case TokenKind.KeywordUniv
             | TokenKind.KeywordFalse
             | TokenKind.KeywordTrue => constantType()
        case TokenKind.ParenL => tupleOrRecordRowType()
        case TokenKind.CurlyL => recordOrEffectSetType()
        case TokenKind.HashBar => extensibleType()
        case TokenKind.HashCurlyL => schemaType()
        case TokenKind.HashParenL => schemaRowType()
        case TokenKind.AngleL => caseSetType()
        case TokenKind.KeywordNot
             | TokenKind.Tilde
             | TokenKind.KeywordRvnot => unaryType()
        // `Global` is a keyword: it is the global region as an expression, and the type of that region here.
        case TokenKind.KeywordGlobal => nameUnqualified(Set(TokenKind.KeywordGlobal))
        case t =>
          val mark = open()
          val error = UnexpectedToken(expected = NamedTokenSet.Type, actual = Some(t), hint = reservedHint(t), loc = currentSourceLocation())
          closeWithError(mark, error)
      }
      close(mark, TreeKind.Type.Type)
    }

    /**
      * Returns the error for a math symbol in a type.
      *
      * A math symbol is a term-level name: it is neither a type nor a type variable.
      */
    private def mathSymbolInType(expected: NamedTokenSet)(implicit sctx: SyntacticContext, s: State): ParseError =
      UnexpectedToken(expected = expected, actual = Some(TokenKind.MathSymbol), sctx = sctx, hint = Some("a math symbol cannot be used as a type or as a type variable."), loc = currentSourceLocation())

    /**
      * Returns the error for a wildcard of the given `kind` where it is not a type.
      */
    private def wildcardInType(kind: TokenKind)(implicit sctx: SyntacticContext, s: State): ParseError =
      UnexpectedToken(expected = NamedTokenSet.Type, actual = Some(kind), sctx = sctx, loc = currentSourceLocation())

    private def variableType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      expectAny(NAME_TYPE_VARIABLE)
      close(mark, TreeKind.Type.Variable)
    }

    private val TYPE_CONSTANT: Set[TokenKind] = Set(TokenKind.KeywordUniv, TokenKind.KeywordFalse, TokenKind.KeywordTrue)

    private def constantType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      expectAny(TYPE_CONSTANT)
      close(mark, TreeKind.Type.Constant)
    }

    private def tupleOrRecordRowType()(implicit s: State): Mark.Closed = {
      assert(at(TokenKind.ParenL))
      // Record rows follow the rule `'(' (name '=' type)* ('|' name)? ')'`.
      // The prefix is always `( name '='" or "'|'`.
      val next = nth(1)
      val nextnext = nth(2)
      val isRecordRow = next == TokenKind.Bar || next == TokenKind.NameLowercase && nextnext == TokenKind.Equal || next == TokenKind.ParenR
      if (isRecordRow) {
        recordRow()
      } else {
        tuple()
      }
    }

    private def recordRow()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.ParenL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_FIELD),
        getItem = recordField,
        checkForItem = NAME_FIELD.contains,
        breakWhen = _.isRecoverInType,
        optionallyWith = Some((TokenKind.Bar, () => ttype())),
      )
      close(mark, TreeKind.Type.RecordRow)
    }

    private def tuple()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.ParenL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Type,
        getItem = () => ttype(),
        checkForItem = _.isFirstInType,
        breakWhen = _.isRecoverInType,
      )
      close(mark, TreeKind.Type.Tuple)
    }

    private def recordOrEffectSetType()(implicit s: State): Mark.Closed = {
      assert(at(TokenKind.CurlyL))
      val isRecord = (nth(1), nth(2)) match {
        case (TokenKind.CurlyR, _) => false
        case (TokenKind.Bar, _)
             | (_, TokenKind.Bar)
             | (_, TokenKind.Equal) => true
        case _ => false
      }
      if (isRecord) record() else effectSet()
    }

    private def record()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.CurlyL))
      val mark = open()
      (nth(1), nth(2)) match {
        // Empty record type.
        case (TokenKind.Bar, TokenKind.CurlyR) =>
          advance() // Consume '{'.
          advance() // Consume '|'.
          advance() // Consume '}'.
          close(mark, TreeKind.Type.Record)
        case _ =>
          zeroOrMore(
            namedTokenSet = NamedTokenSet.FromKinds(NAME_FIELD),
            getItem = recordField,
            checkForItem = NAME_FIELD.contains,
            breakWhen = _.isRecoverInType,
            delimiterL = TokenKind.CurlyL,
            delimiterR = TokenKind.CurlyR,
            optionallyWith = Some((TokenKind.Bar, () => ttype())),
          )
          close(mark, TreeKind.Type.Record)
      }
    }

    private def recordField()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      nameUnqualified(NAME_FIELD)
      expect(TokenKind.Equal)
      ttype()
      close(mark, TreeKind.Type.RecordFieldFragment)
    }

    private def effectSet()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Effect,
        getItem = () => ttype(),
        checkForItem = _.isFirstInType,
        breakWhen = _.isRecoverInType,
        delimiterL = TokenKind.CurlyL,
        delimiterR = TokenKind.CurlyR,
      )
      close(mark, TreeKind.Type.EffectSet)
    }

    private def extensibleType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.HashBar))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_PREDICATE),
        getItem = schemaTerm,
        checkForItem = NAME_PREDICATE.contains,
        delimiterL = TokenKind.HashBar,
        delimiterR = TokenKind.BarHash,
        breakWhen = _.isRecoverInType,
        optionallyWith = Some((TokenKind.Bar, () => ttype())),
      )
      close(mark, TreeKind.Type.Extensible)
    }

    private def schemaType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.HashCurlyL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_PREDICATE),
        getItem = schemaTerm,
        checkForItem = NAME_PREDICATE.contains,
        delimiterL = TokenKind.HashCurlyL,
        delimiterR = TokenKind.CurlyR,
        breakWhen = _.isRecoverInType,
        optionallyWith = Some((TokenKind.Bar, () => ttype())),
      )
      close(mark, TreeKind.Type.Schema)
    }

    private def schemaRowType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.HashParenL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_PREDICATE),
        getItem = schemaTerm,
        checkForItem = NAME_PREDICATE.contains,
        delimiterL = TokenKind.HashParenL,
        breakWhen = _.isRecoverInType,
        optionallyWith = Some((TokenKind.Bar, () => ttype())),
      )
      close(mark, TreeKind.Type.SchemaRow)
    }

    private def schemaTerm()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      nameAllowQualified(NAME_PREDICATE)
      if (at(TokenKind.BracketL)) {
        arguments()
        close(mark, TreeKind.Type.PredicateWithAlias)
      } else {
        if (at(TokenKind.ParenL)) {
          zeroOrMore(
            namedTokenSet = NamedTokenSet.Type,
            getItem = () => ttype(),
            checkForItem = _.isFirstInType,
            breakWhen = _.isRecoverInType,
            optionallyWith = Some((TokenKind.Semi, () => {
              val mark = open()
              ttype()
              close(mark, TreeKind.Predicate.LatticeTerm)
            }))
          )
        }
        close(mark, TreeKind.Type.PredicateWithTypes)
      }
    }

    private def caseSetType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      assert(at(TokenKind.AngleL))
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.FromKinds(NAME_TAG),
        getItem = () => nameAllowQualified(NAME_TAG),
        checkForItem = NAME_TAG.contains,
        breakWhen = _.isRecoverInType,
        delimiterL = TokenKind.AngleL,
        delimiterR = TokenKind.AngleR,
      )
      close(mark, TreeKind.Type.CaseSet)
    }

    private val FIRST_TYPE_UNARY: Set[TokenKind] = Set(TokenKind.Tilde, TokenKind.KeywordNot, TokenKind.KeywordRvnot)

    private def unaryType()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown
      val mark = open()
      val op = nth(0)
      val markOp = open()
      expectAny(FIRST_TYPE_UNARY)
      close(markOp, TreeKind.Operator)
      ttype(left = op)
      close(mark, TreeKind.Type.Unary)
    }

    def kind()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Unknown

      def kindFragment(): Unit = {
        val inParens = eat(TokenKind.ParenL)
        nameUnqualified(NAME_KIND)
        // Check for arrow kind.
        if (eat(TokenKind.ArrowThinRWhitespace)) {
          kind()
        }
        // Consume ')' if necessary.
        if (inParens) {
          expect(TokenKind.ParenR)
        }
      }

      val mark = open()
      kindFragment()
      close(mark, TreeKind.Kind)
    }
  }

  private object Predicate {
    def head()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()
      nameUnqualified(NAME_PREDICATE)
      // Check for `A` or `A(...)`
      if (at(TokenKind.ParenL)) {
        termList()
      }
      close(mark, TreeKind.Predicate.Head)
    }

    private def termList()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()

      zeroOrMore(
        namedTokenSet = NamedTokenSet.Expression,
        getItem = () => Expr.expression(),
        checkForItem = _.isFirstInExp,
        breakWhen = _.isRecoverInExpr,
        optionallyWith = Some((TokenKind.Semi, () => {
          val mark = open()
          Expr.expression()
          close(mark, TreeKind.Predicate.LatticeTerm)
        }))
      )
      close(mark, TreeKind.Predicate.TermList)
    }

    private def patternList()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Pattern,
        getItem = Pattern.pattern,
        checkForItem = _.isFirstInPattern,
        breakWhen = _.isRecoverInPattern,
        optionallyWith = Some((TokenKind.Semi, () => {
          val mark = open()
          Pattern.pattern()
          close(mark, TreeKind.Predicate.LatticeTerm)
        }))
      )
      close(mark, TreeKind.Predicate.PatternList)
    }

    def body()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()
      nth(0) match {
        case TokenKind.KeywordIf =>
          guard()
          close(mark, TreeKind.Predicate.Body)
        case TokenKind.KeywordLet =>
          functional()
          close(mark, TreeKind.Predicate.Body)
        case TokenKind.KeywordNot | TokenKind.KeywordFix | TokenKind.NameUppercase =>
          atom()
          close(mark, TreeKind.Predicate.Body)
        case at =>
          val error = UnexpectedToken(
            expected = NamedTokenSet.FixpointConstraint,
            actual = Some(at),
            sctx,
            loc = currentSourceLocation()
          )
          closeWithError(mark, error)
      }
    }

    private def guard()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      assert(at(TokenKind.KeywordIf))
      val mark = open()
      expect(TokenKind.KeywordIf)
      expect(TokenKind.ParenL)
      Expr.expression()
      expect(TokenKind.ParenR)
      close(mark, TreeKind.Predicate.Guard)
    }

    private def functional()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      assert(at(TokenKind.KeywordLet))
      val mark = open()
      expect(TokenKind.KeywordLet)
      nth(0) match {
        case TokenKind.ParenL => zeroOrMore(
          namedTokenSet = NamedTokenSet.FromKinds(NAME_VARIABLE),
          getItem = () => nameUnqualified(NAME_VARIABLE),
          checkForItem = NAME_VARIABLE.contains,
          breakWhen = kind => kind == TokenKind.Equal || kind.isFirstInExp
        )
        case TokenKind.NameLowercase
             | TokenKind.MathSymbol
             | TokenKind.Underscore
             | TokenKind.NameUnderscore => nameUnqualified(NAME_VARIABLE)
        case at =>
          val error = UnexpectedToken(
            expected = NamedTokenSet.FromKinds(Set(TokenKind.ParenL, TokenKind.NameLowercase, TokenKind.MathSymbol, TokenKind.Underscore)),
            actual = Some(at),
            sctx,
            loc = currentSourceLocation()
          )
          advanceWithError(error)
      }
      expect(TokenKind.Equal)
      Expr.expression()
      close(mark, TreeKind.Predicate.Functional)
    }

    def atom()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()
      eat(TokenKind.KeywordNot)
      eat(TokenKind.KeywordFix)
      nameUnqualified(NAME_PREDICATE)
      // Check for `A` or `A(...)`
      if (at(TokenKind.ParenL)) {
        patternList()
      }
      close(mark, TreeKind.Predicate.Atom)
    }

    def params()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      val mark = open()
      zeroOrMore(
        namedTokenSet = NamedTokenSet.Parameter,
        getItem = Predicate.param,
        checkForItem = NAME_PREDICATE.contains,
        delimiterL = TokenKind.HashParenL,
        breakWhen = kind => kind == TokenKind.ArrowThinRWhitespace || kind.isFirstInExp
      )
      close(mark, TreeKind.Predicate.ParamList)
    }

    private def param()(implicit s: State): Mark.Closed = {
      implicit val sctx: SyntacticContext = SyntacticContext.Expr.Constraint
      var kind: TreeKind = TreeKind.Predicate.ParamUntyped
      val mark = open()
      nameUnqualified(NAME_PREDICATE)
      kind = TreeKind.Predicate.Param
      if (at(TokenKind.ParenL)) {
        zeroOrMore(
          namedTokenSet = NamedTokenSet.Type,
          getItem = () => Type.ttype(),
          checkForItem = _.isFirstInType,
          breakWhen = _.isRecoverInType,
          optionallyWith = Some((TokenKind.Semi, () => {
            val mark = open()
            Type.ttype()
            close(mark, TreeKind.Predicate.LatticeTerm)
          }))
        )
      }
      close(mark, kind)
    }
  }
}
