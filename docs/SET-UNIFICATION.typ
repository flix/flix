// A walkthrough of `SetUnification2`, the clause-based solver for set equation systems.
//
// Compile with: typst compile docs/SET-UNIFICATION.typ out/SET-UNIFICATION.pdf

#set document(title: "SetUnification2: A Walkthrough")
#set page(paper: "a4", margin: (x: 1.9cm, top: 1.6cm, bottom: 1.7cm), numbering: "1")
#set text(size: 9.5pt)
#set par(justify: true, leading: 0.58em, spacing: 0.85em)
#show heading.where(level: 1): set text(size: 11pt)
#show heading.where(level: 1): set block(above: 1.15em, below: 0.6em)
#show heading.where(level: 2): set text(size: 10pt)
#show heading.where(level: 2): set block(above: 1.1em, below: 0.6em)
#show raw: set text(size: 1.02em)
#show raw.where(block: false): it => box(it) // Inline code never breaks across lines.
#show raw.where(block: true): block.with(inset: (left: 2pt, y: 3pt), width: 100%)
#show math.equation.where(block: false): it => box(it) // Nor does an inline formula.

// Syntax highlighting of Scala listings. The colours and the line numbers are those of the Flix
// listings in `HEAP-EFFECT-INFERENCE.typ`.
#let linenumber-color = rgb(170, 170, 170)
#let keyword-color = rgb(155, 70, 147)
#let type-color = rgb(72, 118, 158)

#let scala-keywords = "private val".split()
#let scala-types = "Int".split()

// A token is a word, white space, or any other character.
#let scala-token = regex("[A-Za-z_][A-Za-z0-9_]*|\\s+|.")

// Returns the given line of Scala code with each token in the colour of its class.
#let scala-highlight(line) = line.matches(scala-token).map(m => {
  let token = m.text
  if token in scala-keywords {
    text(fill: keyword-color, weight: "bold", token)
  } else if token in scala-types {
    text(fill: type-color, token)
  } else {
    token
  }
}).join()

#show raw.where(lang: "scala", block: true): it => {
  show raw.line: line => {
    box(width: 1.3em, align(right, text(size: 0.85em, fill: linenumber-color, str(line.number))))
    h(1.1em)
    scala-highlight(line.text)
  }
  it
}

#set table(stroke: none, inset: (x: 5pt, y: 3.2pt))

// A block quote: indented, with a bar on its left.
#show quote.where(block: true): it => block(
  above: 1.15em,
  below: 1.15em,
  inset: (left: 1em, y: 0.25em),
  stroke: (left: 1.2pt + luma(190)),
  it.body,
)

// A free step has one colour, in every table.
#let free = rgb("#dce9f8") // A constraint that is solved by a binding.
#let success = rgb("#dcefdc") // A ground constraint that holds.
#let ink = luma(70)

#let rule = table.hline(stroke: 0.5pt + ink)
#let thin = table.hline(stroke: 0.3pt + luma(190))

// The atoms of the worked example and the symbols of a set formula. A name is set letter by letter:
// set as a word, as in `not "IO"`, it would keep the space between it and the symbol before it.
#let ef = $e#h(-0.07em)f$ // A rigid effect variable: a constant.
#let IO = $upright(I O)$ // An element set.
#let Net = $upright(N e t)$ // An element set.
#let univ = $cal(U)$ // The universe.
#let sim = sym.tilde.op // The relation between the two sides of an equation.

// A displayed equation: centred, with air above and below.
#let display(body) = block(width: 100%, above: 1.15em, below: 1.15em, align(center, body))

// A remark on where an equation or a binding comes from.
#let note(body) = text(fill: ink, size: 0.93em, body)

// Equations or bindings set as aligned rows: left side, relation, right side, remark.
#let aligned(..cells) = grid(
  columns: 4,
  column-gutter: (0.55em, 0.55em, 1.8em),
  row-gutter: 0.62em,
  align: (right, center, left, left),
  ..cells,
)

// Named equations set as aligned rows: name, left side, relation, right side, remark.
#let named(..cells) = grid(
  columns: 5,
  column-gutter: (1.3em, 0.55em, 0.55em, 1.8em),
  row-gutter: 0.62em,
  align: (left, right, center, left, left),
  ..cells,
)

// The parts of an elimination step set as rows: what the part is, and its formula.
#let step(..cells) = grid(
  columns: 2,
  column-gutter: 1.6em,
  row-gutter: 0.75em,
  align: left,
  ..cells,
)

#align(center)[
  #text(size: 15pt, weight: "bold")[`SetUnification2`: A Walkthrough]
]

`SetUnification2` solves systems of set equations over effect formulas. It sits in front of the
Zhegalkin solver, and its relation to it is this:

#quote(block: true)[
  They are the same algorithm on two representations. The free-step solver is successive variable
  elimination restricted to the steps whose residual is syntactically empty, and the Zhegalkin
  solver is the same elimination with the residual kept and solved. Seeing the step in the ring
  makes the correspondence exact.
]

This document explains the four steps of the solver on a worked example, and then shows the step
in the ring.

= The example

The system below is one the Typer could produce for a function declared `\ ef + IO`, where $ef$ is
a rigid effect variable from its signature. Named effects such as $IO$ and $Net$ are element sets,
the rigid $ef$ is a constant, and $x_1$ to $x_4$ are flexible variables.

#display(named(
  [$E_1$], [$x_1$], [$sim$], [$x_2$],
  note[a lambda's arrow effect $x_1$ meets the callee's instantiated effect $x_2$],
  [$E_2$], [$x_3$], [$sim$], [$x_1 union IO$],
  note[the block's effect: that call plus a println],
  [$E_3$], [$(x_3 union x_4) inter not (ef union IO)$], [$sim$], [$emptyset$],
  note[the body must fit the declared effect `ef + IO`],
  [$E_4$], [$ef inter not x_4$], [$sim$], [$emptyset$],
  note[another part of the body calls the $ef$-effect parameter, so $ef subset.eq x_4$],
  [$E_5$], [$IO inter not x_1$], [$sim$], [$emptyset$],
  note[the lambda prints, so $IO subset.eq x_1$],
))

An equation with $emptyset$ on the right is an inclusion: $s inter not t sim emptyset$ says
$s subset.eq t$.

= The one rule

Read any equation as $q sim emptyset$. Solving it for a variable $x$ is one step of successive
variable elimination (SVE):

#display(step(
  [], [$a = q[x := emptyset]$ #h(2.4em) $t = q[x := univ]$],
  [binding], [$x |-> a union (x inter not t)$],
  [residual], [$a inter t sim emptyset$],
))

The step is _free_ when the residual is $emptyset$. Three shapes are always free, and they are the
whole solver:

#display(table(
  columns: 3,
  align: left,
  rule,
  table.header[*Shape*][*Binding*][*Why the residual is $emptyset$*],
  rule,
  [$x sim f$ with $x$ not in $f$], [$x |-> f$], [$a = f$, $t = not f$, so $a inter t = emptyset$],
  [$x inter g sim emptyset$ with $x$ not in $g$], [$x |-> x inter not g$], [$a = emptyset$],
  [$not x inter g sim emptyset$ with $x$ not in $g$], [$x |-> x union g$], [$t = emptyset$],
  rule,
))

Everything else is rearranged until one of these applies, or handed to the Zhegalkin SVE where the
residuals live. Set formulas (trees of unions and intersections) are linear on unions of variables
but blow up on residuals; Zhegalkin polynomials are the reverse. The solver takes the free steps on
trees and hands what remains to polynomials.

= Step 1: alias and define

The equations are first sorted by size, smallest first, which puts them in the order $E_1$, $E_2$,
$E_4$, $E_5$, $E_3$. When a variable has several definitions, the first one binds it and the others
become constraints, so this makes the smallest definition the one that is copied into every
occurrence of the variable. Equations of equal size keep their order.

The solver then passes over the equalities and binds whatever is a plain alias or definition,
applying the substitution so far to each equation before looking at it. One pass here:

#display(table(
  columns: 5,
  align: left,
  rule,
  [$E_1$], [$x_1 sim x_2$], table.cell(fill: free)[*alias*], table.cell(fill: free)[$x_1 |-> x_2$],
  note[the lower variable goes to the higher],
  [$E_2$], [$x_3 sim x_2 union IO$], table.cell(fill: free)[*define*],
  table.cell(fill: free)[$x_3 |-> x_2 union IO$],
  note[$x_1$ already replaced; $x_3$ is not on the right],
  table.cell(colspan: 2)[$E_4$, $E_5$, $E_3$], [*kept*], [], note[neither side is a bare variable],
  rule,
))

A second pass binds nothing, so the phase ends. Each binding removes its variable from the system,
so there is at most one pass per variable.

Doing this on the equalities, before anything is turned into inclusions, is what keeps ranges
small: $x_3$ leaves in one step as $x_2 union IO$, rather than as two inclusion constraints that
would each bind it halfway.

= Step 2: inclusions

Each remaining equation $f_1 sim f_2$ becomes two constraints, $f_1 inter not f_2 sim emptyset$ and
$not f_1 inter f_2 sim emptyset$. If a side is $emptyset$ or $univ$, one of the two simplifies to
$emptyset$ and is dropped, as here. Complements are pushed to the atoms by De Morgan, so every
constraint is an intersection of members:

#display(grid(
  columns: 3,
  column-gutter: (1.3em, 1.8em),
  row-gutter: 0.62em,
  align: left,
  [$C_4$], [$ef inter not x_4$], [],
  [$C_5$], [$IO inter not x_2$], note[from $E_5$ with $x_1$ replaced],
  [$C_3$], [$(x_2 union x_4) inter not ef inter not IO$],
  note[from $E_3$ with $x_3$ replaced; the $IO$ inside the union vanished],
))

// Sticky: the sentence stays on the page of the identity it introduces.
#block(sticky: true)[The vanishing $IO$ is the complement absorption]

#display[$not a inter (a union b) = not a inter b$,]

built into the formula constructors (`SetFormula.mkInterAll` and `mkUnionAll`).

Had $E_2$ not been a definition, say $x_3 union Net sim x_2 union IO$, it would have become the
pair

#display[
  $(x_3 union Net) inter not x_2 inter not IO sim emptyset$
  #h(0.9em) and #h(0.9em)
  $(x_2 union IO) inter not x_3 inter not Net sim emptyset$.
]

= Step 3: the worklist

Constraints sit on a stack, and those of the largest equation are pushed last, so the solver pops
$C_3$ first, then $C_5$, then $C_4$. A binding is applied to every waiting constraint when it is
made, so a popped constraint is up to date. One case applies to it. In the order of the checks:

+ It has a *free step* if a member $x$ or $not x$ has its variable in no other member.
+ It is *ground*, and goes to the emptiness test: it holds, or it is a conflict and the solve ends.
+ It has a *union member*, and is distributed: $(g_1 union g_2) inter h sim emptyset$ becomes
  $g_1 inter h sim emptyset$ and $g_2 inter h sim emptyset$. This is bounded by a budget on the
  constraints it creates.
+ Otherwise it is *left whole* for step 4.

On the example:

#display(table(
  columns: (auto, auto, 1fr, auto),
  align: left,
  rule,
  table.header[*Pop*][*Constraint*][*Case*][*Binding*],
  rule,
  [$C_3$], [$(x_2 union x_4) inter not ef inter not IO$],
  table.cell(colspan: 2)[no member is a bare variable; a union member exists: *distribute*,
    2 constraints created, budget 104],
  [], [$x_2 inter not ef inter not IO$],
  table.cell(fill: free)[*free step* on $x_2$, $g = not ef inter not IO$],
  table.cell(fill: free)[$x_2 |-> x_2 inter (ef union IO)$],
  [], [$x_4 inter not ef inter not IO$],
  table.cell(fill: free)[*free step* on $x_4$],
  table.cell(fill: free)[$x_4 |-> x_4 inter (ef union IO)$],
  thin,
  [$C_5$], [$IO inter (not x_2 union (not ef inter not IO))$],
  table.cell(colspan: 2)[$C_5$ with the binding of $x_2$ applied: *distribute*],
  [], [$not x_2 inter IO$],
  table.cell(fill: free)[*free step* on $not x_2$, $g = IO$],
  table.cell(fill: free)[$x_2 |-> x_2 union IO$],
  [], [$emptyset$],
  table.cell(colspan: 2, fill: success)[the other part, $IO inter not ef inter not IO$: *holds*],
  thin,
  [$C_4$], [$ef inter (not x_4 union (not ef inter not IO))$],
  table.cell(colspan: 2)[$C_4$ with the binding of $x_4$ applied: *distribute*],
  [], [$not x_4 inter ef$],
  table.cell(fill: free)[*free step* on $not x_4$, $g = ef$],
  table.cell(fill: free)[$x_4 |-> x_4 union ef$],
  [], [$emptyset$],
  table.cell(colspan: 2, fill: success)[the other part, $ef inter not ef inter not IO$: *holds*],
  rule,
))

The worklist is empty and nothing was left whole. Each binding is composed onto the substitution,
and the constructors keep the composed ranges flat:

#display(aligned(
  [$x_1, x_2$], [$|->$], [$(x_2 union IO) inter (ef union IO)$], note[$IO$, plus any part of $ef$],
  [$x_3$], [$|->$], [$((x_2 union IO) inter (ef union IO)) union IO$], note[the same set],
  [$x_4$], [$|->$], [$(x_4 union ef) inter (ef union IO)$], note[$ef$, plus any part of $IO$],
))

This is the most general unifier. The $x_2$ and $x_4$ on the right are free parameters: every
choice of them satisfies all five equations, and every solution is such a choice.

== Applying a binding once

A binding is applied to the waiting constraints when it is made, and never again. $C_5$ received
the binding $x_2 |-> x_2 inter (ef union IO)$ while it waited on the stack, and the parts split off
from it later start from that formula.

Bringing a constraint up to date with the whole substitution instead would be wrong, not just slow.
A range such as $x_4 |-> x_4 union ef$ keeps $x_4$ as its own parameter, so a second application
yields $(x_4 union ef) union ef$, and a part split off along such a union would be split again on
every visit.

== The split budget

Distribution is the only step that creates constraints, so it is bounded by a budget. Past the
budget, a constraint that would be split is set aside whole for step 4. See
#link(<split-budget>)[_What the split budget does_].

= Step 4: SVE on what remains

Here there is nothing left, which is the normal case: across a full standard library compile no
constraint reaches this step. Two things can:

- *Symmetric differences.* A constraint whose variables sit only inside symmetric differences has
  no free step and no union. If the system also had

  #display(named([$E_6$], [$x_5 xor x_6$], [$sim$], [$IO$], []))

  step 2 would give $(x_5 xor x_6) inter not IO sim emptyset$ and
  $not (x_5 xor x_6) inter IO sim emptyset$, and both are left whole.

- *Leftovers* of an exhausted split budget.

Step 4 converts them to Zhegalkin polynomials and calls `SveAlgorithm.sveAll` at the given
`SveMode`. For $E_6$ this returns a solution equivalent to $x_5 |-> x_6 xor IO$, which is composed
onto the substitution from step 3. The variable count is checked against the `maxVars` limit first.

Without symmetric differences the first three steps are complete on their own: a constraint with no
union member has only atoms as members, so a variable member either has a free step or the
constraint is ground.

= The same step in the ring

A Zhegalkin polynomial is a sum of monomials, each a coefficient from the cofinite sets intersected
with a product of variables. Rigid constants such as $ef$ are variables that are never eliminated,
element sets such as $IO$ are coefficients, and the only connectives are $xor$ and $inter$. Every
polynomial is linear in each variable, so for any $x$:

#display(step(
  [], [$q = a xor (x inter b)$ #h(2.4em) #note[$a$, $b$ free of $x$]],
  [], [$q[x := emptyset] = a$ #h(2.4em) $q[x := univ] = a xor b$],
  [binding], [$x |-> a union (x inter not (a xor b)) = a xor (x inter not a inter not b)$],
  [residual], [$a inter (a xor b) = a inter not b$],
))

The residual vanishes in exactly two cases. If $a = emptyset$ then $q = x inter b$, so $x$ is a
factor of the whole polynomial, and the binding collapses to $x |-> x inter not b$. If $b = a$ then
$q = a xor (x inter a) = a inter not x$, so $not x$ is a factor, and the binding collapses to
$x |-> x union a$. These are the two free shapes of step 3, with $g$ in the role of $b$ and of $a$.
A top-level member $x$ of an intersection is the tree's way of saying "$x$ divides $q$", and a
member $not x$ says "$not x$ divides $q$". The polynomial can express the same facts, as "every
monomial contains $x$" or "$q$ has the form $a xor x dot.op a$", but nothing in its normal form
points at them, and after one substitution of a range such as $x inter not g$ the factor structure
is spread over the monomials.

== Why two representations

The step is identical, so the whole difference is which operations the representation makes cheap.

The polynomial is canonical: two formulas are equal iff their polynomials are, and $q = emptyset$
is a syntactic check that all coefficients are zero. That is what makes the residual harmless
there, since $a inter not b$ is just another polynomial and the question "is it already solved" is
free. The price is union. $a union b$ is $a xor b xor (a inter b)$, so a union of $n$ variables has
$2^n - 1$ monomials, and $not$ is $univ xor dot.c$, which flips everything.

The tree is the reverse. A union of $n$ variables has $n$ leaves and a complement is one De Morgan
step, but there is no canonical form, so emptiness is not visible and a residual can only grow.
Normal forms such as NNF or DNF give the tree a canonical shape at the cost of the same exponential
the polynomial pays on products of unions. The present design stops trying: the tree solver never
produces a residual. Free steps have none, distribution is an equivalence, the ground test converts
to a polynomial where zero is syntactic, and whatever would have a residual is converted whole.

== Where the xor sits

The tree solver is "SVE without the xor" in two ways. First, $xor$ is the ring's addition, and
turning everything into a sum is precisely what buys canonicity and loses the factors. The tree
keeps $union$ as a connective, which keeps factors visible, which is what the free step needs.

Second, the fragment the tree solver handles is the monotone one: in an inclusion
$s inter not t sim emptyset$, every variable occurs under $inter$ and $union$ as $x$ or as $not x$,
and the constraint is monotone or antimonotone in each. A free step is an inclusion,
$x subset.eq not g$ or $g subset.eq x$. Symmetric difference is the one connective that is neither
monotone nor antimonotone in its arguments. $x xor c sim emptyset$ is not an inclusion but two,
$x subset.eq c$ and $c subset.eq x$, so a variable inside an xor is invisible to the free step and
the solver leaves the constraint whole.

It does not have to. The identity $a xor b = (a inter not b) union (not a inter b)$ says an xor
member is a union of two intersections, so it could be distributed like any other union, at the
cost of one split for a binary xor and $2^(n-1)$ parts for an $n$-ary one. The example of step 4
would become

#display(grid(
  columns: 4,
  column-gutter: (0.8em, 0.8em, 1.8em),
  row-gutter: 0.62em,
  align: left,
  [$(x_5 xor x_6) inter not IO sim emptyset$], [$->$], [$x_5 inter not x_6 inter not IO sim emptyset$],
  note[free: $x_5 |-> x_5 inter (x_6 union IO)$],
  [], [], [$not x_5 inter x_6 inter not IO sim emptyset$], note[free after substitution],
))

and the only remaining reason for a hand-off would be the split budget. The solver does not do this
because xor reaches it rarely, from `SymmetricDiff` types and from ranges converted back out of
Zhegalkin results, and the hand-off handles it correctly.

== Same answer, different syntax

Both solvers return reproductive solutions: the eliminated variable survives as the free parameter
of its own range, $a union (x inter not t)$. The Zhegalkin solver eliminates variables in a fixed
sequence, each residual feeding the next; the tree solver has no sequence and takes whichever free
step a constraint exposes, and because distribution preserves equivalence, the order changes only
the syntax of the result. The two results are equal as set functions, one written with unions, the
other with xors. This is why the printed types do not depend on which solver ran: the type
simplifier round-trips every effect through the polynomial anyway.

= Complexity

Let $n$ be the number of input equations and $v$ the number of variables they mention.

- *Step 1* makes passes over the equations until a pass binds nothing. Every binding removes its
  variable from the system, so there are at most $v + 1$ passes of $n$ substitutions each.
- *Step 2* turns every remaining equation into at most two constraints, so step 3 starts with at
  most $2n$ constraints.
- *Step 3* takes one constraint off the worklist at a time and does exactly one thing with it:
  closes it (ground and empty, or solved by a free step), splits it, sets it aside whole, or
  reports a conflict and stops. Only a split adds constraints, and the split budget caps how many,
  so step 3 sees at most $2n + B$ constraints in total, where $B$ is the budget below. A free step
  closes the constraint it comes from, so step 3 binds at most that many times, and every binding
  is applied to the constraints still waiting: quadratic in $2n + B$, which is itself linear in
  $n$. A ground constraint also pays for the emptiness test, which goes through a Zhegalkin
  polynomial and can be exponential in the rigid constants it mentions.
- *Step 4* is exponential in the variables of the constraints it receives. Before it runs, each
  constraint is checked against the `maxVars` limit (11 by default, or the argument of
  `@MaxEffVars` on the function), and a constraint with more variables is reported as too complex
  instead.

Steps 1 to 3 are therefore polynomial, and all the exponential cost sits in step 4 and in the
ground emptiness test. The split budget is what keeps step 3 polynomial: without it, a constraint
with $k$ unions of $m$ members each distributes into $m^k$ parts.

== What the split budget does <split-budget>

```scala
private val SplitBudgetPerEquation: Int = 8
private val SplitBudgetBase: Int = 64
```

The budget of one solve is $8n + 64$, so it grows with the size of the system and leaves room for a
few splits even in a system of one equation. It counts constraints created by distribution:
splitting a union of $k$ members adds $k$ to the count. The check comes before each split, so the
last split may overshoot the budget by the width of one union.

Once the budget is spent, distribution stops, but nothing else does. Free steps and ground tests
work as before. A constraint that would otherwise be split goes to step 4 whole, where unions cost
nothing and variables cost everything. The budget does not change the answer when step 4 can solve
what is set aside. It only moves work from step 3 to step 4, and the cost is that the `maxVars`
limit may now reject a system that distribution would have solved.

== How often the budget is hit

The numbers below come from counting every call to `SetUnification2.solve` on top of master
`cc1df68dc`, first while compiling the standard library (an empty program), then over one run of
the test suite.

#display(table(
  columns: 3,
  align: (left, right, right),
  rule,
  table.header[][*Standard library*][*Test suite*],
  rule,
  [Solves], [3,989], [354,874],
  [Equations per solve (median / p99 / max)], [3 / 43 / 125], [2 / 20 / 125],
  [Solves with no split at all], [3,863 (96.8%)], [350,642 (98.8%)],
  [Solves with more than 64 splits], [0], [4],
  [Most splits in one solve], [15], [120],
  [Most of its budget used by one solve], [17% (15 splits)], [34% (120 splits)],
  [Solves that exhaust the budget], [0], [0],
  [Solves that reach step 4], [0], [0],
  rule,
))

Distribution is rare: about one solve in thirty-two splits at all in the standard library, one in
eighty-four in the test suite, and no solve uses more than 35% of its budget. No solve in either run
reached step 4. On this code base the budget is a safety net against blow-up, not something
ordinary programs run into.
