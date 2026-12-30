// The rules for identifiers: ASCII names, lowercase Greek letters and math symbols.
//
// Compile with: typst compile docs/IDENTIFIERS.typ out/IDENTIFIERS.pdf

#set document(title: "Identifiers: ASCII Letters, Greek Letters and Math Symbols")
#set page(paper: "a4", margin: (x: 1.9cm, top: 1.6cm, bottom: 1.7cm), numbering: "1")
#set text(size: 9.5pt)
#set par(justify: true, leading: 0.58em, spacing: 0.85em)
#set heading(numbering: "1.")
#show heading.where(level: 1): set text(size: 11pt)
#show heading.where(level: 1): set block(above: 1.15em, below: 0.6em)
#show raw: set text(size: 1.02em)
#show raw.where(block: false): it => box(it) // Inline code never breaks across lines.
#show raw.where(block: true): block.with(inset: (left: 2pt, y: 3pt), width: 100%, breakable: false)

// Syntax highlighting of Flix listings. The colours, the word lists and the line numbers follow the
// `flix` style of the LaTeX package at https://github.com/flix/latex-flix.
#let flix-linenumber-color = rgb(170, 170, 170)
#let flix-keyword-color = rgb(155, 70, 147)
#let flix-effect-color = rgb(0, 116, 102)
#let flix-type-color = rgb(72, 118, 158)
#let flix-comment-color = rgb(55, 55, 55)
#let flix-string-color = rgb(30, 126, 19)

#let flix-keywords = "
  alias and as case catch checked_cast checked_ecast choose def discard eff else ematch enum false
  fix forA forall force foreach forM from handler if import inject instance instanceof into lazy let
  match mod mut new not null open_variant open_variant_as or par pquery project psolve pub query
  redef region restrictable run rvadd rvand rvnot rvsub sealed select solve spawn static Global
  struct super throw trait true try type unchecked_cast Univ unsafe use where with xor xvar yield
".split()

// The effects of the standard library.
#let flix-effects = "
  Abort AccessTime AppendBytes AppendFile AppendLines Assert Chan Clock Console CopyFile
  CreationTime Debug DeleteFile DirList Dns Env Exit FileExists FilePermission FileRead FileSize
  FileStat FileSystem FileTest FileTime FileWrite Glob Http Https IO IsDirectory IsExecutable
  IsReadable IsRegularFile IsSymbolicLink IsWritable KeyNotFound Logger MkDir MkDirs MkTempDir
  ModificationTime MoveFile NonDet OutOfBounds Ping Process Random ReadBytes ReadFile ReadLines
  Shuffle Sleep TcpAccept TcpBind TcpConnect Truncate WriteBytes WriteFile WriteLines
".split()

#let flix-types = "
  Unit Bool Char Float32 Float64 BigDecimal Int8 Int16 Int32 Int64 BigInt Null String Regex Region
".split()

// A token is a line comment, a string, a character, a word, white space, or any other character.
// A word may hold lowercase Greek letters, as a Flix name may.
#let flix-token = regex("//.*|\"(?:[^\"\\\\]|\\\\.)*\"|'(?:[^'\\\\]|\\\\.)'|[A-Za-z_α-ω][A-Za-z0-9_α-ω]*|\\s+|.")

// Returns the given line of Flix code with each token in the colour of its class.
#let flix-highlight(line) = line.matches(flix-token).map(m => {
  let token = m.text
  if token.starts-with("//") {
    text(fill: flix-comment-color, token)
  } else if token.starts-with("\"") or (token.starts-with("'") and token.len() > 1) {
    text(fill: flix-string-color, token)
  } else if token in flix-keywords {
    text(fill: flix-keyword-color, weight: "bold", token)
  } else if token in flix-effects {
    text(fill: flix-effect-color, weight: "bold", token)
  } else if token in flix-types {
    text(fill: flix-type-color, token)
  } else {
    token
  }
}).join()

#show raw.where(lang: "flix", block: true): it => {
  show raw.line: line => {
    box(width: 1.3em, align(right, text(size: 0.85em, fill: flix-linenumber-color, str(line.number))))
    h(1.1em)
    flix-highlight(line.text)
  }
  it
}
#let neutral = luma(244)
#let ink = luma(70)

// A numbered rule, set apart from the commentary on it.
#let rulebox(n, title, body) = block(
  width: 100%,
  fill: neutral,
  stroke: (left: 2pt + ink),
  inset: (x: 7pt, y: 5.5pt),
  above: 0.9em,
  below: 0.9em,
)[*Rule #n: #title.* #body]

#align(center)[
  #text(size: 15pt, weight: "bold")[Identifiers: ASCII Letters, Greek Letters and Math Symbols]
]

A Flix name is written in ASCII plus _mathematical notation_: the lowercase Greek letters and the
math symbols. No other script is part of a name. This note states the six rules, each with
examples. Every rule about a single character is one predicate of `Lexer.CharClass`.

```flix
def lerp(τ: Float64, u: Vec2, v: Vec2): Vec2 = ((1.0 - τ) ⊙ u) ⊕ (τ ⊙ v)
```

Two kinds of name are at work in `lerp`, and they are kept apart throughout. The Greek letter `τ` is
a _letter_: it makes an ordinary lowercase name, and it names a thing. The symbols `⊙` and `⊕` are
_symbolic names_: each is a token of its own, names an operation, and is written between its
arguments. A character belongs to at most one of the two kinds.

= Names made of letters

#rulebox(1, [letters])[A name starts with an ASCII letter or a lowercase Greek letter and continues
  with such letters, digits, `_`, `!` or `$`. A leading `_` marks the name as unused. The lowercase
  Greek letters are `α` to `ω`, U+03B1 to U+03C9, without omicron `ο`, U+03BF. Keywords,
  annotations and built-in names are ASCII.]

Flix decides what a name is from the case of its first letter: uppercase for types, tags, traits and
modules, lowercase for values and type variables. Greek has case, and only its lowercase is
admitted. A Greek name is therefore a lowercase name, and it can be used wherever a lowercase name
can: as a parameter, a def, a type variable and a record label.

```flix
def rotate(θ: Int32, p: Int32): Int32 = θ + p

def σ(x: Int32): Int32 = x + 1

def id(x: α): α = x

def area(r: {ρ = Int32, φ = Int32}): Int32 = r#ρ * r#φ
```

Greek letters, ASCII letters and digits mix freely in a name, in any order. This is the common case
in mathematics, where names such as `dθ`, `σx` and `μs` combine the two alphabets. A local variable
and a lambda parameter are lowercase names as well, and a leading `_` works as it does in ASCII.

```flix
def step(dθ: Int32): Int32 =
    let θMax = 10;
    let θ1 = dθ + 1;
    let _ε = 0;
    let inc = λ -> λ + 1;
    inc(θ1) + θMax
```

Omicron is the one letter left out, because it cannot be told from the letter `o`. Capital, accented
and archaic Greek letters are not letters. Since no capital is admitted, the name of a type, a tag
or a module is always ASCII.

The rule is worded as "ASCII plus mathematical notation", not as "a script was added". That wording
is the reason to stop at Greek: admitting every script would commit the compiler to normalisation
of names, lookalike detection and a rule for scripts without case.

= Symbolic names

#rulebox(2, [the symbol set])[A symbol character is one of `¬` `±` `×` `÷`, or a character in
  U+2190 to U+22FF, U+27C0 to U+27FF or U+2900 to U+2AFF, that is not a reserved symbol of rule 5
  and not a bracket.]

The three ranges are whole Unicode blocks: the arrows and the mathematical operators, with their
supplements. Blocks never change, so the set does not depend on a Unicode version. The four defs
below take a symbol from the Mathematical Operators block, from Latin-1, from a supplement block
and from the Arrows block.

```flix
def ⊔(x: Int32, y: Int32): Int32 = if (x >= y) x else y

def ×(x: Int32, y: Int32): Int32 = x * y

def ⟂(x: Int32, y: Int32): Bool = x × y == 0

def ↦(k: String, v: Int32): (String, Int32) = (k, v)
```

#rulebox(3, [one symbol, one name])[A symbolic name is exactly one symbol character, optionally
  after a `_` that marks it as unused. Symbols never join with letters, digits, ASCII operator
  characters or each other.]

// Sticky: the paragraph stays on the page of the listing it introduces.
#block(sticky: true)[Because a symbol never joins with its neighbours, an expression written without
  spaces reads the way it looks. The body of `tokens` is the three tokens `a`, `∪` and `∅`.]

```flix
use Set.{union => ∪}

def tokens(a: Set[Int32]): Set[Int32] =
    let ∅ = Set#{};
    let _∆ = 0;
    a∪∅
```

#rulebox(4, [term level])[A symbolic name may appear wherever a `def` or a `let` can bind a name, and
  wherever such a name is referenced. Between two expressions, `a ⊕ b` is the call `⊕(a, b)`. It is
  never a type, a type variable, a record label, a tag, a module or an annotation.]

A symbol is declared and imported like any other def. It can name a local variable or a lambda
parameter, and it can be called infix, prefix and qualified. A qualified symbol is written infix
between backticks, which is how to say which module is meant when two modules define the same
symbol.

```flix
use Lattice.⊓

mod Lattice {
    pub def ⊓(x: Int32, y: Int32): Int32 = if (x <= y) x else y
}

def positions(a: Int32, b: Int32): Int32 =
    let ∆ = a ⊔ b;
    let m = ⊔(a, b);
    let f = ∂ -> ∂ + 1;
    let n = a ⊓ b;
    let q = Lattice.⊓(a, b);
    let r = a `Lattice.⊓` b;
    ∆ + m + f(n) + q + r
```

All symbols share one precedence level, which binds tighter than `*` and `+`. When two symbols
meet, the grouping is written with parentheses. A symbol has no prefix operator form, so a symbol
with one parameter is called with parentheses.

```flix
def four(): Int32 = 1 + 2 ⊔ 3                 // 1 + (2 ⊔ 3)

def √(x: Float64): Float64 = Float64.pow(base = x, 0.5)

def root(): Float64 = √(16.0)
```

A symbol has one meaning: it is an operator in expressions. A type variable that is not ASCII is a
Greek letter, by rule 1.

= Reserved symbols and whitespace

#rulebox(5, [lookalikes of syntax])[The three symbols `→`, `⇒` and `←` are neither names nor
  aliases of `->`, `=>` and `<-`. Nothing else is reserved.]

The split follows what the ASCII form is. `->` and `=>` are grammar, so a user-defined `→` would
hide a mistyped lambda. `<=` is a function call, so `≤` can be one too. The symbols that resemble
built-in operators are ordinary symbolic names. None is predefined, and a library defines each in
one line.

```flix
def ≤(x: Int32, y: Int32): Bool = x <= y

def ≠(x: a, y: a): Bool with Eq[a] = x != y

def ¬(x: Bool): Bool = not x

def check(): Bool = ¬(1 ≠ 2) or 1 ≤ 2
```

#rulebox(6, [whitespace])[Between tokens, whitespace is a space, a tab, a line feed or a carriage
  return. Inside string literals and comments every character is allowed.]

A no-break space or an em space pasted from a web page is invisible, so it is not accepted as
whitespace: the compiler names the character and asks for a space.

#pagebreak()

= A worked example

`Vec.flix` declares a module of two-dimensional vectors whose operations are symbols.

```flix
type alias Vec2 = (Float64, Float64)

mod Vec {
    pub def ⊕(u: Vec2, v: Vec2): Vec2 =
        let (a, b) = u;
        let (c, d) = v;
        (a + c, b + d)

    pub def ⊙(κ: Float64, v: Vec2): Vec2 =
        let (a, b) = v;
        (κ * a, κ * b)

    pub def ⋅(u: Vec2, v: Vec2): Float64 =
        let (a, b) = u;
        let (c, d) = v;
        a * c + b * d

    pub def ⟂(u: Vec2, v: Vec2): Bool = Float64.abs(u ⋅ v) < 1.0e-9
}
```

`Main.flix` imports three of the symbols and uses the fourth, `⋅`, qualified between backticks.

```flix
use Vec.{⊕, ⊙, ⟂}

def ∘(f: β -> γ, g: α -> β): α -> γ = x -> f(g(x))

def √(x: Float64): Float64 = Float64.pow(base = x, 0.5)

def fromPolar(p: {ρ = Float64, ω = Vec2}): Vec2 = p#ρ ⊙ p#ω

def rotate(ω: Vec2, v: Vec2): Vec2 =
    let (cosθ, sinθ) = ω;
    let (x, y) = v;
    (cosθ * x - sinθ * y, sinθ * x + cosθ * y)

def lerp(τ: Float64, u: Vec2, v: Vec2): Vec2 =
    ((1.0 - τ) ⊙ u) ⊕ (τ ⊙ v)

def main(): Unit \ IO =
    let dθ = (0.0, 1.0);
    let _ε = 1.0e-9;
    let ∆ = fromPolar({ρ = 1.0, ω = (1.0, 0.0)});
    let quarter = λ -> rotate(dθ, λ);
    let half = quarter ∘ quarter;
    println(quarter(∆) ⟂ ∆);                // true
    println(∆ `Vec.⋅` half(∆));             // -1.0
    println(lerp(0.25, ∆, (0.0, 4.0)));     // (0.75, 1.0)
    println(√(∆ `Vec.⋅` ∆));                // 1.0
    println(1.0 + 2.0 ⊙ ∆ `Vec.⋅` ∆)        // 3.0
```
