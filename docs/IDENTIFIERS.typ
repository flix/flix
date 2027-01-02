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
  breakable: false,
)[#set text(size: 10.5pt); *Rule #n: #title.* #body])

#align(center)[
  #text(size: 15pt, weight: "bold")[Identifiers: ASCII Letters, Greek Letters and Math Symbols]
]

Flix identifiers come in three forms: letter names (ASCII and lowercase Greek), Unicode math
symbols, and user-defined ASCII operators.

```flix
def lerp(τ: Float64, u: Vec2, v: Vec2): Vec2 = ((1.0 - τ) ⊙ u) ⊕ (τ ⊙ v)
```

This example uses two distinct kinds of non-ASCII characters. The Greek letter `τ` behaves like an
ordinary lowercase letter. The symbols `⊙` and `⊕` are _symbolic names_: each is a single-character
token that can be written infix between its arguments. No character belongs to both categories.

= Names made of letters

#rulebox(1, [Letters])[A name starts with an ASCII letter or a lowercase Greek letter, and may
  continue with ASCII letters, lowercase Greek letters, digits, underscores (`_`), exclamation
  marks (`!`), or dollar signs (`$`). A name may be prefixed with a single underscore (Rule 8).]

In Flix, uppercase and lowercase names serve different roles:
- *Uppercase* names are used for modules, types, tags, effects, and predicates.
- *Lowercase* names are used for functions, formal parameters, local variables, type variables,
  record labels, and struct fields.

Because only lowercase Greek letters are allowed, names starting with a Greek letter belong to the
latter category—for example, a type or module name cannot start with a Greek letter.

For example, this function uses lowercase ASCII names for the function and its parameters, and
uppercase names for types:

```flix
def add(x: Int32, y: Int32): Int32 = x + y
```

Lowercase Greek letters can be used in any of those lowercase roles, such as function names and type
variables:

#grid(
  columns: (1fr, 1fr),
  ```flix
  def π(): Float64 = 3.14159
  ```,
  ```flix
  def id(x: α): α = x
  ```,
)

Greek letters, ASCII letters, and digits can be mixed freely within a name:

```flix
def rotate(θ0: Float64, dθ: Float64): Float64 = θ0 + dθ
```

= Symbolic names

#rulebox(2, [The symbol set])[A symbol character is any Unicode mathematical operator or arrow.]

A symbol can be a mathematical operator, such as `⊕` for exclusive-or or `⊔` for least upper bound:

```flix
def ⊕(x: Bool, y: Bool): Bool = x != y
def ⊔(x: Int32, y: Int32): Int32 = if (x >= y) x else y
```

It can also be an arrow, such as `↦` for pairing a key and value:

```flix
def ↦(k: String, v: Int32): (String, Int32) = (k, v)
```

#rulebox(3, [One symbol, one name])[A symbolic name consists of a single symbol character. Symbols
  never combine with letters, digits, ASCII operator characters, or other symbols.]

You cannot form multi-character symbolic names such as `⊕⊕` or `x⊕`.

#rulebox(4, [Functions and variables])[A symbolic name can only name a function, a local variable,
  or a parameter. Between two expressions, `a ⊕ b` is shorthand for `⊕(a, b)`.]

Using `⊕` from Rule 2, a binary symbolic function can be called infix:

```flix
def halfAdder(a: Bool, b: Bool): (Bool, Bool) = (a ⊕ b, a and b)
```

A symbolic function can be declared in a module just like any other function:

```flix
mod Lattice {
    pub def ⊔(x: Int32, y: Int32): Int32 = if (x >= y) x else y
}
```

Outside the module, it can be called with its module prefix:

```flix
Lattice.⊔(a, b)
```

To call a module-qualified symbol infix, wrap it in backticks:

```flix
a `Lattice.⊔` b
```

#rulebox(5, [Precedence])[All symbols share a single precedence level that binds tighter than
  every built-in binary operator, and backticked names and ASCII operators share that level. A
  symbol or a backticked name can be chained only with itself: next to a different user-defined
  operator it requires parentheses, and so does a symbol next to `+`, `-`, `*`, or `/`.]

For example, `⊔` binds tighter than `==` and can be chained with itself, while other combinations
require parentheses:

```flix
a ⊔ b == c       // parsed as (a ⊔ b) == c
a ⊔ b ⊔ c        // parsed as (a ⊔ b) ⊔ c
1 + (2 ⊔ 3)      // parentheses are required next to +, -, * and /
(τ ⊙ u) ⊕ v      // and between different symbols
```

= Reserved symbols

#rulebox(6, [Syntax lookalikes])[The three symbols `→`, `⇒`, and `←` are reserved. They cannot be
  used as names, and they are not aliases for `->`, `=>`, and `<-`.]

This rule separates language syntax from operators. Because `->`, `=>`, and `<-` are part of Flix's
syntax, allowing `→`, `⇒`, or `←` as user-defined names could mask typos.

= User-defined ASCII operators

#rulebox(7, [ASCII operators])[A user-defined ASCII operator is a sequence of characters from
  `+`, `-`, `*`, `<`, `>`, `=`, `!`, `&`, `|`, `^`, and `$` that is not a built-in operator or
  syntax token. It can only name a function.]

Unlike Unicode symbols, adjacent ASCII operator characters combine into a single token (such as
`+++`, `<*>`, or `>>=`). User-defined ASCII operators share the same precedence level as bare
Unicode symbols, and they can be imported and called infix or with a module prefix:

```flix
def +++(xs: List[a], ys: List[a]): List[a] = List.append(xs, ys)
def >>=(o: Option[a], f: a -> Option[b]): Option[b] = Option.flatMap(f, o)
```

= Wildcards

#rulebox(8, [Wildcards])[The underscore `_` on its own is the wildcard. A name prefixed with an
  underscore, such as `_x`, is a wildcard with a label: it matches anything, binds nothing, and
  cannot be used as an expression.]

A wildcard can stand for a pattern, a formal parameter, a term in the body of a Datalog rule, a
type, or a type parameter. The label says what is ignored, and a parameter written as a wildcard
is not reported as unused:

#grid(
  columns: (1fr, 1fr),
  ```flix
  def const(x: a, _y: b): a = x
  ```,
  ```flix
  case (x, _rest) => x
  ```,
)

Since a label binds nothing, it is not a way to refer to something twice. A label can occur at most
once in a pattern, in a parameter list, in a list of type parameters, in a rule, and in a
signature, whereas `_` itself can be repeated:

```flix
def f(_x: Int32, _x: String): Int32 = 0    // not allowed: `_x` occurs twice
Path(x, y) :- Edge(x, _z), Edge(_z, y).    // not allowed: `_z` does not join the two atoms
```

The underscore attaches to a letter name only. Before a math symbol or an ASCII operator it is a
wildcard of its own, so `_⊕` is two tokens (Rules 3 and 7). A record label or a struct field cannot
start with an underscore.

= Summary

In Flix, you can tell how a name works just by looking at its characters—there are no `infix` or
precedence declarations. The table below summarizes the three kinds of identifiers:

#table(
  columns: (auto, 1.35fr, 1.1fr, 0.95fr),
  inset: (x: 6pt, y: 5pt),
  stroke: (x: none, y: 0.5pt + luma(210)),
  fill: (_, y) => if y == 0 { neutral },
  align: left,
  table.header([], [*Letter names*], [*Math symbols*], [*ASCII operators*]),
  [*Characters*],
    [Optional leading `_`; ASCII letters, lowercase Greek; then digits, `_`, `!`, `$`],
    [Unicode math operators and arrows, except `→`, `⇒`, `←`],
    [`+ - * < > = ! & | ^ $`],
  [*Tokenization*],
    [Longest run],
    [One character, one token],
    [Longest run, minus built-ins],
  [*May name*],
    [By case of first letter: uppercase for types, modules, tags, effects, predicates; lowercase for functions, variables, parameters, type variables, labels],
    [Functions, local variables, parameters],
    [Functions],
  [*As operator*],
    [Only in backticks],
    [Infix by position],
    [Infix by position],
)

#pagebreak(weak: true)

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

`Main.flix` imports symbols from `Vec` and uses them alongside Greek letter names.

```flix
use Vec.{⊕, ⊙}

def ∘(f: β -> γ, g: α -> β): α -> γ = x -> f(g(x))

def fromPolar(p: {ρ = Float64, ω = Vec2}): Vec2 = p#ρ ⊙ p#ω

def rotate(ω: Vec2, v: Vec2): Vec2 =
    let (cosθ, sinθ) = ω;
    let (x, y) = v;
    (cosθ * x - sinθ * y, sinθ * x + cosθ * y)

def lerp(τ: Float64, u: Vec2, v: Vec2): Vec2 =
    ((1.0 - τ) ⊙ u) ⊕ (τ ⊙ v)
```
