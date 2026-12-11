// Type inference for the Read and Write heap effects.
//
// Compile with: typst compile docs/HEAP-EFFECT-INFERENCE.typ out/HEAP-EFFECT-INFERENCE.pdf
//
// The diagrams use the fletcher package, which typst downloads on the first compile.

#import "@preview/fletcher:0.5.8" as fletcher: diagram, node, edge

#set document(title: "Type Inference for the Read and Write Heap Effects")
#set page(paper: "a4", margin: (x: 1.9cm, top: 1.6cm, bottom: 1.7cm), numbering: "1")
#set text(size: 9.5pt)
#set par(justify: true, leading: 0.58em, spacing: 0.85em)
#set heading(numbering: "1.")
#show heading.where(level: 1): set text(size: 11pt)
#show heading.where(level: 1): set block(above: 1.15em, below: 0.6em)
#show raw: set text(size: 1.02em)
#show raw.where(block: false): it => box(it) // Inline code never breaks across lines.
#show raw.where(block: true): block.with(inset: (left: 2pt, y: 3pt), width: 100%)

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
  redef region restrictable run rvadd rvand rvnot rvsub sealed select solve spawn static Static
  struct super throw trait true try type unchecked_cast Univ unsafe use where with xor xvar yield
".split()

// The effects of the standard library, with `Read` and `Write` added.
#let flix-effects = "
  Abort AccessTime AppendBytes AppendFile AppendLines Assert Chan Clock Console CopyFile
  CreationTime Debug DeleteFile DirList Dns Env Exit FileExists FilePermission FileRead FileSize
  FileStat FileSystem FileTest FileTime FileWrite Glob Http Https IO IsDirectory IsExecutable
  IsReadable IsRegularFile IsSymbolicLink IsWritable KeyNotFound Logger MkDir MkDirs MkTempDir
  ModificationTime MoveFile NonDet OutOfBounds Ping Process Random Read ReadBytes ReadFile ReadLines
  Shuffle Sleep TcpAccept TcpBind TcpConnect Truncate Write WriteBytes WriteFile WriteLines
".split()

#let flix-types = "
  Unit Bool Char Float32 Float64 BigDecimal Int8 Int16 Int32 Int64 BigInt Null String Regex Region
".split()

// A token is a line comment, a string, a character, a word, white space, or any other character.
#let flix-token = regex("//.*|\"(?:[^\"\\\\]|\\\\.)*\"|'(?:[^'\\\\]|\\\\.)'|[A-Za-z_][A-Za-z0-9_]*|\\s+|.")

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
#show figure.caption: set text(size: 8.5pt)
#set figure(gap: 0.7em)
#set table(stroke: none, inset: (x: 5pt, y: 3.2pt))

// The two engines of the solver have one colour each, in every figure and table.
#let syntactic = rgb("#dce9f8") // Types and regions: syntactic unification.
#let setbased = rgb("#fde8cf") // Effects: set unification.
#let neutral = luma(244)
#let failure = rgb("#f9dddd")
#let ink = luma(70)

#let rule = table.hline(stroke: 0.5pt + ink)
#let thin = table.hline(stroke: 0.3pt + luma(190))

// The label of a diagram box: a bold title, the code it stands for, and a short description.
#let label(title, code, body) = {
  set par(justify: false, leading: 0.5em)
  set text(size: 8pt)
  text(size: 8.5pt, weight: "bold", title)
  if code != none {
    h(1fr)
    text(size: 7pt, fill: ink, raw(code))
  }
  linebreak()
  body
}

// A box of a diagram with a fixed size and its label in the top left corner.
#let box-node(pos, width, height, title, code, body, ..args) = node(
  pos,
  block(width: width, height: height, align(top + left, label(title, code, body))),
  ..args,
)

// A displayed equation: centred, with air above and below.
#let display(body) = block(width: 100%, above: 1.15em, below: 1.15em, align(center, body))

#let diagram-style = (
  node-stroke: 0.5pt + ink,
  node-corner-radius: 2pt,
  node-inset: 5.5pt,
  edge-stroke: 0.6pt + ink,
  mark-scale: 80%,
  label-size: 8pt,
)

#align(center)[
  #text(size: 15pt, weight: "bold")[Type Inference for the `Read` and `Write` Heap Effects]
  #v(-0.5em)
  #text(size: 9pt, fill: ink)[Design note for the branch `feat/read-write-heap-effects` #sym.dot.c 11 December 2026]
]

Access to mutable memory is tracked by two effects that are indexed by a region: `Read[r]` is the
effect of reading from the region `r`, and `Write[r]` is the effect of writing to it or allocating in
it. A region is not an effect. It has its own kind, `Region`, and `Read` and `Write` have the kind
`Region -> Eff`. This note explains how the type checker infers these effects.

```flix
def copyFirst(src: Array[Int32, r1], dst: Array[Int32, r2]): Unit \ Read[r1] + Write[r2] =
    Array.put(Array.get(0, src), 0, dst)
```

= Stratification: types determine regions, effects never do

A region is a region variable (`r`), the region symbol of a `region rc { ... }` scope, or the global
region `Global`. A region occurs in two places: in types, such as `Array[a, r]`, `Ref[a, r]` and
`Region[r]`, and in the heap effects `Read[r]` and `Write[r]`. Inference is _stratified_ into two
layers, and the two places are in different layers.

#figure(
  diagram(
    spacing: (9mm, 7mm),
    ..diagram-style,
    box-node((0, 0), 132mm, 10.5mm, "Layer 1: types and regions, by syntactic unification", "simplify, makeSubstitution",
      [`Array[a, x] ~ Array[Int32, rc]` gives `a ↦ Int32` and `x ↦ rc`, by the same rules. \
        A region is a type argument, so there is no order between types and regions.],
      fill: syntactic),
    edge("-|>", [regions], label-side: left),
    box-node((0, 1), 132mm, 10.5mm, "Layer 2: effects, by set unification", "EffUnification3.unifyAll",
      [`ef ~ Read[rc] + IO` gives `ef ↦ Read[rc] + IO`. `Read[rc]` is one element of a set, like `IO`. \
        Binds effect variables. Never binds a region.],
      fill: setbased),
  ),
  caption: [The two layers. An effect block enters layer 2 only when layer 1 has fixed every region
    in it.],
) <fig-layers>

Types and regions are one layer. A region is a type argument, so a region equation only ever comes
out of a type equation, and both are solved by the same syntactic rules in the same fixed point.
Effects are the second layer. Set unification treats `Read[r]` as one indivisible element of a set,
so it must know `r` to know which element it has, and it never binds `r`. Regions are thus not a
layer of their own, neither between the types and the effects nor after the effects:

#display[types and regions #h(0.9em) $<$ #h(0.9em) effects]

The layers say which way information flows, not that there are two passes. The solver alternates
between them until nothing changes (@fig-solver). What it guarantees is local: the effect block of a
scope is solved only when the first layer has fixed every region in the block. A block waits for
nothing else, so a type that is still unknown does not hold it back.

The design chooses these layers. To see why it puts the regions before the effects, take an effect
equation with an unknown region `x` and an unknown effect `ef`, where `r1` and `r2` are two
different regions that are known:

#display[`Read[x] + ef  ~  Read[r1] + Read[r2]`]

`Read[x]` must be one of the two effects on the right, and `ef` must then cover the other one. So
the equation can be solved in two ways:

#display(grid(
  columns: 3,
  column-gutter: 1.6em,
  row-gutter: 0.75em,
  align: left,
  [(A)], [`x ↦ r1`], [`ef ↦ Read[r2]`],
  [(B)], [`x ↦ r2`], [`ef ↦ Read[r1]`],
))

Both are correct, and they contradict each other on `x`: by (A) the unknown region is `r1`, and by
(B) it is `r2`. A most general solution would be one substitution that has both (A) and (B) as
instances. There is none. A substitution that leaves `x` open does not solve the equation, because
`x` could still become a third region, and one that binds `x` to `r1` rules out `r2`. A solver that
let effects determine regions would have to guess between (A) and (B). The guess would not stay
within the effects: `x` is also the region in the type of whatever is read, say `Array[a, x]`, so
guessing (A) for an array that turns out to be in `r2` reports a type error in a correct program.

The design avoids the guess. The solver waits until the types have fixed every region of an effect
equation before it solves the equation. Once the types have given `x ↦ r1`, the equation above is
`Read[r1] + ef ~ Read[r1] + Read[r2]`, a set equation in `ef` alone, and set unification finds a
most general solution of it. If the types never fix a region, the program is rejected.

An ordinary effect with a type parameter, such as `F[t]`, needs no such waiting. Within a def all
applications of `F` must agree, so `F[t1]` and `F[t2]` are made equal by the type equation
`t1 ~ t2` in the first layer (`canonicalizeEffectApplications`), and `F` is one element whatever
`t` is. `Read` and `Write` are exempt from that rule, because `Read[r1]` and `Read[r2]` are meant to
occur together.

= Architecture

#figure(
  diagram(
    spacing: (5.5mm, 4mm),
    ..diagram-style,
    box-node((0, 0), 34mm, 15mm, [Kinder], none, [Keeps the kinds `Region` and `Eff` apart.
      Rejects a region used as an effect, and an effect used as a region.], fill: neutral),
    edge("-|>"),
    box-node((1, 0), 34mm, 15mm, [ConstraintGen], none, [Emits `Read[x]` and `Write[x]`, where
      `x` is a fresh region variable tied to the type of the operand.], fill: neutral),
    edge("-|>"),
    box-node((2, 0), 43mm, 15mm, [ConstraintSolver2], none, [
      #v(-0.4em)
      #box(fill: syntactic, inset: 2.5pt, radius: 1.5pt, width: 100%)[Types and regions: \ syntactic unification]
      #v(-0.75em)
      #box(fill: setbased, inset: 2.5pt, radius: 1.5pt, width: 100%)[Effects: set unification, once the regions are known]
    ], fill: white),
    edge("-|>"),
    box-node((3, 0), 30mm, 15mm, [Monomorph], none, [Erases `Read[r]` and `Write[r]` to `IO`,
      and region symbols to `Global`.], fill: neutral),
  ),
  caption: [The phases that know about heap effects.],
) <fig-phases>

`Read` and `Write` are declared in the Prelude as effects without operations:

```flix
@Unhandleable
pub eff Read[r: Region]

@Unhandleable
pub eff Write[r: Region]
```

They are the only effects that may take a `Region` parameter, and they are `@Unhandleable`: `Safety`
rejects a handler for them.

= Region symbols and constraint generation

The region of a `region rc { ... }` scope is a region symbol (`Symbol.RegionSym`). It exists before
type inference starts: the `Namer` creates one for each `region` expression, next to the variable
symbol of `rc`. From then on the name `rc` means two things. In an expression it is the variable, a
value that is passed to allocations. In a type inside the body it is the region: the `Resolver`
resolves it to the constant `TypeConstructor.Region(sym)` of kind `Region`, so the body can mention
the type `Array[Int32, rc]`. Below, `c` is the region symbol of `rc`.

For `region rc { e }`, `ConstraintGen` enters the scope of `c`, gives the variable `rc` the type
`Region[c]`, generates the constraints `C` of `e` in that scope, and leaves the scope with the
constraint `Purification(c, ef, eff(e), C)`, where `ef` is a fresh effect variable for the effect of
the whole expression. Every heap access gets a fresh, flexible region variable `x` that is mentioned
twice: once in a type equation, which is what will determine it, and once in the effect of the
expression. A call is no different: the signature `def get(rf: Ref[a, r]): a \ Read[r]` is
instantiated with a fresh `x` for `r`. The region variables of the enclosing def are rigid, and
`Global` is a built-in constant.

#figure(
  table(
    columns: (auto, auto, auto),
    align: left,
    rule,
    table.header[*Expression*][*The type equation that ties the region*][*Effect or constraint*],
    rule,
    [allocation, as in `Array#{1, 2} @ rc`], [`rc : Region[x]`], [`Write[x]`],
    [read of an array element or `mut` field], [`e : Array[t, x]` or `e : S[x]`], [`Read[x]`],
    [write of an array element or field], [`e : Array[t, x]` or `e : S[x]`], [`Write[x]`],
    [call, as in `Ref.get(e)`], [`e : Ref[t, x]`], [`Read[x]`],
    thin,
    [`region rc { e }`], [`rc : Region[c]`], [`Purification(c, ef, eff(e), C)`],
    rule,
  ),
  caption: [What `ConstraintGen` emits. `C` holds the constraints generated for the body of the scope.],
) <tab-gen>

`spawn` requires the effect of its body to be within the primitive effects, `Read[Global]` and
`Write[Global]`, so of all regions a spawned thread can read and write only the global one.

= One round of the solver

#figure(
  diagram(
    spacing: (9mm, 5mm),
    ..diagram-style,
    node((0, 0), text(size: 8pt)[the constraints of a def], stroke: none, inset: 2pt),
    edge("-|>"),
    box-node((0, 1), 86mm, 10.5mm, "1. Syntactic rules, to a fixed point", "simplify, makeSubstitution",
      [Decompose `Array[a, x] ~ Array[Int32, rc]` into `x ~ rc`. Bind `x ↦ rc`.
        Reduce types. Purify a scope whose constraints are all solved.],
      fill: syntactic, name: <syn>),
    edge("-|>"),
    box-node((0, 2), 86mm, 10.5mm, "2. Effect block of each scope", "blockEffectUnification",
      [The effect equations and subeffect constraints of the scope. Does one of them have
        a heap effect with a flexible region variable, such as `Read[x]`?],
      fill: neutral, name: <blk>),
    edge("-|>", [no], label-side: left),
    box-node((0, 3), 86mm, 10.5mm, "3. Effect unification", "EffUnification3.unifyAll",
      [Atoms to set formulas, then set unification. Binds effect variables, \ never a region.],
      fill: setbased, name: <uni>),
    edge("-|>"),
    box-node((0, 4), 86mm, 7mm, "4. Remaining rules", "contextReduction, ...",
      [Case sets, Boolean formulas, context reduction. May add type equations.],
      fill: neutral, name: <rest>),
    box-node((1, 2), 37mm, 10.5mm, [Defer], none, [The whole block is kept as it is. No progress is recorded.],
      fill: neutral, name: <defer>),
    edge(<blk>, <defer>, "-|>", [yes]),
    edge(<defer>, (1, 4), <rest>, "-|>"),
    edge(<rest>, (-0.93, 4), (-0.93, 1), <syn>, "-|>", [a rule made progress: next round],
      label-angle: right, label-side: left, label-pos: 0.5),
    box-node((0, 5.25), 86mm, 14mm, [`solveAll`: the type checker], "reportUndeterminedRegions",
      [A block that is still deferred has a region that nothing determines. Its
        constraints are replaced by `UnpinnedRegion` errors, one for each region variable.],
      fill: failure, name: <all>),
    box-node((1, 5.25), 37mm, 14mm, [`solveAllTypes`: do types unify?], none,
      [Used by `fullyUnify`. Marks the regions rigid and solves again.],
      fill: neutral, name: <types>),
    edge(<rest>, <all>, "-|>", [no rule made progress], label-side: right, label-pos: 0.45),
    edge(<rest>, (0, 4.6), (1, 4.6), <types>, "-|>"),
  ),
  caption: [`ConstraintSolver2.solveOne` and the two ways out of its loop. Step 2 is the only step
    that is specific to heap effects.],
) <fig-solver>

@fig-solver shows one round. Step 1 is the first layer of @fig-layers, step 3 is the second, and
step 2 is the check that keeps them in order. `Kind.Region` is a syntactic kind, so step 1 solves regions with the
same rules that solve types. Step 1 runs to its own fixed point before step 2 looks at the effects,
so a region that is fixed by the type equations of constraint generation is known before the first
effect block is formed. A block is deferred only when the equation that fixes its region is not
there yet, for example because it comes out of context reduction in step 4, or is never there.
Deferral is all or nothing for a scope, because a block is solved as one system.

The loop has two ways out. For the type checker, a block that is still deferred is an error. For
`solveAllTypes`, which answers whether two types unify (instance matching, scheme comparison,
specialization), it is not: the regions are held fixed, and `ef ~ Read[x]` is solved by
`ef ↦ Read[x]`.

#figure(
  table(
    columns: (auto, 1fr),
    align: left,
    rule,
    table.header[*Effect in a constraint*][*Atom in the set formula*],
    rule,
    table.cell(fill: setbased)[flexible effect variable], table.cell(fill: setbased)[a variable],
    table.cell(fill: setbased)[rigid effect variable], table.cell(fill: setbased)[a constant],
    table.cell(fill: setbased)[`IO`, `F[t]`], table.cell(fill: setbased)[an element, one for each effect symbol],
    table.cell(fill: setbased)[`Read[r]`, `Write[r]`],
    table.cell(fill: setbased)[an element, one for each effect symbol and region: `Global`, a rigid variable, or a region symbol],
    thin,
    [`Read[x]`, where `x` is flexible], [none: the block is deferred in step 2],
    rule,
  ),
  caption: [How step 3 reads an effect (`EffAtom`, `RegionAtom`). `Read[r1]`, `Read[r2]`, `Write[r1]`
    and `IO` are four different elements.],
) <tab-atoms>

= Region scopes

The constraints `C` of `Purification(c, ef, eff(e), C)` are solved in the scope of `c`, where the variables of the enclosing scopes are rigid, so each scope has
its own effect block in step 2. When `C` is empty, step 1 turns the constraint into the equation
`ef ~ eff(e)` with `Read[c]` and `Write[c]` replaced by `Pure` (`Type.purifyRegion`). Only the heap
effects of `c` are removed. The effect `Read[r]` of an outer region stays in `ef`.

= Example

```flix
def f(a: Ref[Int32, r]): Int32 \ Read[r] = region rc {
    let b = Ref.fresh(rc, 1);
    Ref.get(a) + Ref.get(b)
}
```

#table(
  columns: (auto, auto, 1fr),
  align: left,
  inset: (x: 5pt, y: 3pt),
  rule,
  [], [*Generate*], [In the scope `c`: the type equations `Region[x1] ~ Region[c]`, `Ref[t2, x2] ~ Ref[Int32, r]` and
    `Ref[t3, x3] ~ Ref[Int32, x1]`, and the effect equations `e1 ~ Write[x1]`, `e2 ~ Read[x2]` and
    `e3 ~ Read[x3]`. \ Outside it: `Purification(c, ef, e1 + e2 + e3, C)` and, from the signature, `Read[r] ~ ef`.],
  thin,
  [Round 1], table.cell(fill: syntactic)[*Step 1*], table.cell(fill: syntactic)[`x1 ↦ c`, `x2 ↦ r`, `x3 ↦ c`. No heap effect has a flexible region any more.],
  [], table.cell(fill: setbased)[*Step 3*], table.cell(fill: setbased)[Top level: `ef ↦ Read[r]`. Scope `c`: `e1 ↦ Write[c]`, `e2 ↦ Read[r]`, `e3 ↦ Read[c]`.],
  thin,
  [Round 2], table.cell(fill: syntactic)[*Step 1*], table.cell(fill: syntactic)[The scope has no constraints left, so it is purified: `Read[r] ~ Pure + Read[r] + Pure`.],
  [], table.cell(fill: setbased)[*Step 3*], table.cell(fill: setbased)[The equation holds.],
  rule,
)

By contrast, in `let g = a -> Ref.get(a)` where `g` is never applied, the parameter has the type
`Ref[t, x]` and the body has the effect `Read[x]`. No other equation mentions `x`, so the block is
deferred in every round, and the type checker reports that it is unable to determine the region of
the effect at `Ref.get(a)`.

= Left to follow-ups

- A signature whose region variable occurs only in effects, such as `def f(): Unit \ Read[r]`, is
  accepted. Every call of it is rejected, because nothing determines `r` at the call. The check
  that rejects the signature itself, `KindError.UninferrableRegion`, is not raised yet.
- Effect provenance treats a heap effect as a constant without its region, so an effect error
  names `Write`, not `Write[r]`.
