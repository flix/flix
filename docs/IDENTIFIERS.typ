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
#show raw.where(block: true): it => pad(left: 1.2em, block(inset: (y: 3pt), width: 100%, breakable: false, it))

// Syntax highlighting of Flix listings. The colours and the word lists follow the `flix` style of
// the LaTeX package at https://github.com/flix/latex-flix.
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
  show raw.line: line => flix-highlight(line.text)
  it
}
#let neutral = luma(244)
#let ink = luma(70)

// A numbered rule, set apart from the commentary on it.
#let rulebox(n, title, body) = pad(x: 1.2em, block(
  width: 100%,
  fill: neutral,
  stroke: (left: 2pt + ink),
  inset: (x: 8pt, y: 6.5pt),
  above: 0.9em,
  below: 0.9em,
)[#set text(size: 10.5pt); *Rule #n: #title.* #body])

#align(center)[
  #text(size: 15pt, weight: "bold")[Identifiers: ASCII Letters, Greek Letters and Math Symbols]
]

Flix identifiers can use ASCII characters, lowercase Greek letters, and math symbols.

```flix
def lerp(τ: Float64, u: Vec2, v: Vec2): Vec2 = ((1.0 - τ) ⊙ u) ⊕ (τ ⊙ v)
```

This example uses two distinct kinds of non-ASCII characters. The Greek letter `τ` behaves like an
ordinary lowercase letter. The symbols `⊙` and `⊕` are _symbolic names_: each is a single-character
token that can be written infix between its arguments. No character belongs to both categories.

= Names made of letters

#rulebox(1, [Letters])[A name starts with an ASCII letter or a lowercase Greek letter, and may
  continue with ASCII letters, lowercase Greek letters, digits, underscores (`_`), exclamation
  marks (`!`), or dollar signs (`$`).]

In Flix, uppercase and lowercase names serve different roles:
- *Uppercase* names are used for modules, types, tags, effects, and predicates.
- *Lowercase* names are used for functions, formal parameters, local variables, type variables,
  record labels, and struct fields.

Because only lowercase Greek letters are allowed, names starting with a Greek letter belong to the
latter category—for example, a type or module name cannot start with a Greek letter.

A Greek letter can name a formal parameter (lowercase), alongside uppercase type names like `Int32`:

```flix
def rotate(θ: Int32, p: Int32): Int32 = θ + p
```

It can name a function:

```flix
def σ(x: Int32): Int32 = x + 1
```

It can name a type variable (lowercase), in contrast to uppercase concrete types:

```flix
def id(x: α): α = x
```

It can also name record labels:

```flix
def area(r: {ρ = Int32, φ = Int32}): Int32 = r#ρ * r#φ
```

Greek letters, ASCII letters, and digits can be mixed freely within a name.

```flix
def step(dθ: Int32, θMax: Int32): Int32 = let θ1 = dθ + 1; θ1 + θMax
```

= Symbolic names

#rulebox(2, [The symbol set])[A symbol character is `¬`, `±`, `×`, `÷`, or any character from the
  Unicode arrows and mathematical operators blocks (including their supplements), excluding
  brackets and the reserved symbols in Rule 6.]

```flix
def ⊔(x: Int32, y: Int32): Int32 = if (x >= y) x else y

def ×(x: Int32, y: Int32): Int32 = x * y

def ⟂(x: Int32, y: Int32): Bool = x × y == 0

def ↦(k: String, v: Int32): (String, Int32) = (k, v)
```

#rulebox(3, [One symbol, one name])[A symbolic name consists of a single symbol character. Symbols
  never combine with letters, digits, ASCII operator characters, or other symbols.]

// Sticky: the paragraph stays on the page of the listing it introduces.
#block(sticky: true)[Because symbols never combine with neighbouring characters, spaces around them
  are optional. In `tokens`, `a∪∅` is parsed as three separate tokens: `a`, `∪`, and `∅`.]

```flix
use Set.{union => ∪}

def tokens(a: Set[Int32]): Set[Int32] =
    let ∅ = Set#{};
    a∪∅
```

#rulebox(4, [Term level])[A symbolic name can be bound and referenced at the term level (such as in
  `def`, `let`, and lambda parameters). Written between two expressions, `a ⊕ b` is shorthand for
  `⊕(a, b)`. Symbols cannot name modules, types, tags, effects, type variables, record labels,
  struct fields, or annotations.]

When two modules define the same symbol, you can disambiguate it with a module prefix. To write a
qualified symbol infix, wrap it in backticks. For example, suppose `Lattice.flix` declares `⊓`:

```flix
mod Lattice {
    pub def ⊓(x: Int32, y: Int32): Int32 = if (x <= y) x else y
}
```

`Main.flix` imports `⊓` and demonstrates each way to use `⊓` and `⊔`:

```flix
use Lattice.⊓

def positions(a: Int32, b: Int32): Int32 =
    let ∆ = a ⊔ b;
    let m = ⊔(a, b);
    let f = ∂ -> ∂ + 1;
    let n = a ⊓ b;
    let q = Lattice.⊓(a, b);
    let r = a `Lattice.⊓` b;
    ∆ + m + f(n) + q + r
```

#rulebox(5, [Precedence])[All symbols share a single precedence level that binds tighter than `*`
  and `+`. When an expression combines multiple symbols, parentheses are required to group them.]

Symbols cannot be used as prefix operators; a unary symbol is called like an ordinary function,
with parentheses around its argument.

```flix
def four(): Int32 = 1 + 2 ⊔ 3                 // 1 + (2 ⊔ 3)

def √(x: Float64): Float64 = Float64.pow(base = x, 0.5)

def root(): Float64 = √(16.0)
```

= Reserved symbols

#rulebox(6, [Syntax lookalikes])[The three symbols `→`, `⇒`, and `←` are reserved. They cannot be
  used as names, and they are not aliases for `->`, `=>`, and `<-`.]

This rule separates language syntax from operators. Because `->`, `=>`, and `<-` are part of Flix's
syntax, allowing `→`, `⇒`, or `←` as user-defined names could mask typos. By contrast, symbols that
resemble built-in operators—such as `≤`, `≠`, and `¬`—are ordinary symbolic names and can be
defined freely.

```flix
def ≤(x: Int32, y: Int32): Bool = x <= y

def ≠(x: a, y: a): Bool with Eq[a] = x != y

def ¬(x: Bool): Bool = not x

def check(): Bool = ¬(1 ≠ 2) or 1 ≤ 2
```

#pagebreak()

= A worked example

`Vec.flix` defines a module for two-dimensional vectors using symbolic names for its operations.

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

`Main.flix` imports three of these symbols at the top of the file and imports `⋅` locally inside
`main`.

```flix
use Vec.{⊕, ⊙, ⟂}

def ∘(f: β -> γ, g: α -> β): α -> γ = x -> f(g(x))

def fromPolar(p: {ρ = Float64, ω = Vec2}): Vec2 = p#ρ ⊙ p#ω

def rotate(ω: Vec2, v: Vec2): Vec2 =
    let (cosθ, sinθ) = ω;
    let (x, y) = v;
    (cosθ * x - sinθ * y, sinθ * x + cosθ * y)

def lerp(τ: Float64, u: Vec2, v: Vec2): Vec2 =
    ((1.0 - τ) ⊙ u) ⊕ (τ ⊙ v)

def main(): Unit \ IO =
    use Vec.⋅;
    let dθ = (0.0, 1.0);
    let ∆ = fromPolar({ρ = 1.0, ω = (1.0, 0.0)});
    let quarter = λ -> rotate(dθ, λ);
    let half = quarter ∘ quarter;
    println(quarter(∆) ⟂ ∆);                // true
    println(∆ ⋅ half(∆));                   // -1.0
    println(lerp(0.25, ∆, (0.0, 4.0)))      // (0.75, 1.0)
```
