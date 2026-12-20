# Towards a proof of optimality: shortcuts and lower bounds

Status: hand proofs, not yet formalised in Lean unless stated.

## Setting

* `δ(q, d) = (10 q + d) mod 7` is the residue automaton; `L` is the set of
  non-empty digit strings `w` with `δ(0, w) = 0`.
* Since `gcd(10, 7) = 1`, each digit acts on the residues as a permutation.
  Hence every word does: `δ(q, w) = δ(q', w)` implies `q = q'`. Everything
  below uses only this (so it applies to base `b` mod `n` whenever
  `gcd(b, n) = 1`, and fails otherwise: binary multiples of 2 are matched by
  `(1*0)+`, which is not of the form described here).
* Regexes: literal digits, bracket expressions of digits, `( )`, `|`
  (empty branches allowed), `*`, `+`, `?`. No empty-language construct
  exists, so every subexpression has a non-empty language. **Not yet covered:**
  intervals `{m,n}`, anchors and word-boundary assertions inside the pattern.
* A *position* of a regex `R` is an occurrence of a literal or bracket; its
  *label* is its set of digits. Standard (Glushkov) facts: a word
  `a1…ak` is in `L(R)` iff there are positions `p1…pk` with `ai ∈ label(pi)`,
  `p1 ∈ First(R)`, `p(i+1) ∈ Follow(pi)`, `pk ∈ Last(R)`. Because there is no
  empty-language construct, every position lies on such an accepting
  sequence (it is *useful*).

## Lemma 1 (positions have residues)

Let `L(R) = L`. For every position `p` there is a residue `ρ(p)` such that
every word spelled by a position sequence from `First(R)` ending in `p` has
residue `ρ(p)`.

*Proof.* Let `u, u'` be two such words. As `p` is useful there is a position
sequence from `p` to `Last(R)`, spelling some `v`. Then `uv, u'v ∈ L(R) = L`,
so `δ(δ(0,u), v) = 0 = δ(δ(0,u'), v)`, and `v` acts injectively. ∎

## Lemma 2 (brackets are single-class)

All digits in `label(p)` are congruent mod 7.

*Proof.* Take a sequence ending in `p` and replace its last letter `a` by
`a' ∈ label(p)`: both words reach `p`, so by Lemma 1
`δ(q, a) = δ(q, a')` for the residue `q` of the common prefix, i.e.
`a ≡ a' (mod 7)`. ∎

## Lemma 3 (every subexpression is typed)

For every subexpression occurrence `E` of `R` there are residues `in(E)`,
`out(E)` with `δ(in(E), w) = out(E)` for every `w ∈ L(E)`. Moreover
`in = out` whenever `E` is nullable, and for the operand of `*`, `+`.
For `E = A B`: `out(A) = in(B)`. For `E = A | B`: same type as `A` and `B`.

*Proof.* If `q ∈ Follow`-predecessors of `p`, then `ρ(p) = δ(ρ(q), a)` for
`a ∈ label(p)`, which determines `ρ(q)`. All positions in `First(E)` have the
same predecessors outside `E` (those the context puts before `E`, or the
start), so the residue before `E` is a single value `in(E)`. Symmetrically
all positions of `Last(E)` have the same successors outside `E` (or the end,
which forces residue 0), so words of `E` all end at one residue `out(E)`.
The remaining claims are immediate from which positions follow which. ∎

## Corollary 4 (coverage formulation)

Call an expression *well-typed of type (i, j)* if it satisfies the
constraints of Lemma 3 with `in = i`, `out = j` (atoms: a digit `d`, or a
bracket of digits of one class, has type `(i, δ(i,d))` for each `i`).
A well-typed `(0,0)` expression only matches words `w` with `δ(0,w) = 0`.
Therefore:

> The shortest regex for `L` is the cheapest well-typed `(0,0)` expression
> that is not nullable and whose language **contains** every non-empty
> closed walk at 0.

Extra coverage inside a subexpression never hurts: all operators are
monotone and well-typedness is preserved.

## Corollary 5 (dominance)

In a shortest regex, a subexpression may be replaced by any expression of
the same type and syntactic class (atom / concatenation operand / any) that
is no longer and covers a superset. A bottom-up search therefore only needs
the Pareto-maximal (length, language) entries per type and class.

## Lemma 6 (truncation)

For any `m`, `L(E) ∩ Σ^{≤m}` is determined by the truncations of the
subexpressions of `E`. So if no well-typed `(0,0)` expression of length
`≤ k` covers all closed walks at 0 of length `≤ m`, then every regex for `L`
is longer than `k`. As `m → ∞` these bounds converge to the true optimum of
the relaxed problem (empty word allowed or not), because for each length
there are finitely many expressions, each failing on some finite walk.

`typed_search.py` implements Corollaries 4, 5 and Lemma 6.

## A first explicit bound: at least 76 characters

*Atoms (70).* For each residue `r` and digit `d` there is a word ending in
`d` with residue `r`, extendable to a word of `L`; its position at that
letter has `ρ = r` and label containing `d`. Positions with different `ρ`
are different, and labels are single-class (Lemma 2). Covering the ten
digits at a fixed residue costs at least `1+1+1+1` (digits 3,4,5,6) plus at
least 2 for each of the classes {0,7}, {1,8}, {2,9} (two literals, or a
bracket costing 4). That is 10 characters per residue, 70 in total.

*Operators (6).* By induction on expressions,
`|First(E)| ≤ 1 + #| + #{*,?}` (and one less if `E` is nullable).
`First(R)` must contain positions for all seven classes, so `R` contains at
least 6 characters among `| * ?`. ∎

## Results of the typed search

| base, modulus | state-elimination optimum | proved lower bound | method |
|---|---|---|---|
| 2, 3 | 14 | 14 (optimal) | typed search, m = 9, 8 s |

(More rows to come.)
| 2, 5 | 36 | > 15 (search stopped) | typed search, m = 10; frontier grows about 1.65x per level |

## Symmetry (shortcut, class level only)

For a unit `u` mod 7 and any `t`, `q ↦ u q + t` together with the class map
`c ↦ u c − 2 t` is an automorphism of the residue automaton (42 maps; the 6
with `t = 0` fix state 0; `u = 6` is negation). They permute the digit
*classes*, but not the digits: classes 0, 1, 2 have two digits and 3..6 have
one, and only `u = 1` preserves that. So the symmetry applies to the
unit-cost core problem (one symbol per class), whose optimum is a lower bound
ingredient for the real one, and can cut that search by the group order.

## Sketch, not yet proved: at least 127 stars

Claim: for every non-empty set `S` of residues, `R` contains nested stars
whose labels (the residue at which the star body loops, Lemma 3) are exactly
the elements of `S`, with no star labelled outside `S` around them. Different
`S` then give different innermost stars, so `R` has at least `2^7 − 1 = 127`
stars, and most of them need parentheses and their own loop atoms, which
would push the bound into the hundreds.

Why it should hold: a walk that stays inside `S` can only enter a star
labelled in `S` (entering a star means being at its label). Walks that
repeat a cycle often enough must run around a star, and nesting the
repetitions as in Eggan's cycle-rank argument forces `|S|` nested stars with
distinct labels. The gap is the union step of that argument (if `A|B` covers
a rich family of walks, one branch covers a rich subfamily), which needs a
careful statement before this counts as a proof.

## The unit-cost core problem and its pattern

Core problem `K_n`: `n` residues, one symbol per (source, target) pair, i.e.
the complete digraph with loops, each edge its own letter of cost 1. For
`n = 7` with `δ(q,c) = 3q + c` this is our automaton with one symbol per
digit class; its optimum is a lower bound for the real problem (map each
digit to its class; lengths can only shrink).

State-elimination optima (`opt.py`, `mult=1` or `3`, same numbers):

| n | characters | positions |
|---|---|---|
| 2 | 9 | 4 |
| 3 | 35 | 16 |
| 4 | 139 | 64 |
| 7 | 8875 | 4096 |

Characters satisfy `c(n) = 4 c(n-1) - 1`; positions are `4^(n-1)`.
`typed_search.py` proves 9 optimal for `n = 2`; `width_search.py` (operators
free, loops starred for free) proves 4 positions optimal for `n = 2`.
For `n = 3` both searches still double their frontier per level and were
stopped (characters: no hit up to 9; positions: no hit up to 10), so plain
dominance is not enough beyond 3 or 4 states.

## Conjecture (the shortcut that would make the search finite and small)

Let `E` be well-typed and cover `P(i,T,j)` (`i, j ∉ T`). For a position `p`
let `Req(p)` be the set of `v ∈ T` that every run through `p` visits.

**Conjecture.** For every `Q ⊆ T` at least `3^|Q|` positions have
`Req(p) = Q`.

In the state-elimination expression this holds with equality (for each
required vertex a position is before its first visit, inside its loop, or
after its last visit), and `Σ_{Q ⊆ T} 3^|Q| = 4^|T|` recovers the position
count. For `|Q| ≤ 1` it is immediate (the edges into, at and out of `v`).
Known obstacle: expressions that share a prefix between walks that later
diverge (`M (N1 | N2)`) have positions with no single run avoiding several
vertices at once, so `Req` alone may be the wrong statistic; the first-step
factored expression for `|T| = 2` has 19 positions, 12 of them requiring
both vertices, so it does not beat 16 but shows the bookkeeping is subtle.

If a statement of this kind is proved, the position bound for 7 residues is
4096, and the same bookkeeping with operator and parenthesis counts is what
an exact proof of 8875 (core) and then 10791 (digits) would be built on.

## More small cases, and the literature

`width_search.py` with target `P(i, T, j)` (atoms restricted to the edges
such walks can use):

| intermediates | state elimination | proved minimum positions |
|---|---|---|
| 1 | 4 | 4 |
| 2 | 16 | 16 (m = 6, 8 s, frontier saturates at 1303 entries) |
| 3 | 64 | > 8 (stopped; frontier triples per level) |

The core problem is the one studied by Ehrenfeucht and Zeiger,
"Complexity Measures for Regular Expressions", JCSS 12 (1976) 134-146: all
paths between two nodes of the complete graph on `n` nodes with distinct arc
labels and self-loops. With `N` = number of symbol occurrences they prove

    2^(n-1) <= N <= 6 * 4^(n-2)

and star height exactly `n` (Cohen). Their lower bound (Theorem 4.1) is by
induction on `n`: a single heavily pumped loop `g` forces, in any "normal"
expression (their word for what Lemma 3 gives us for free), a minimal star
`F*` based at some node `j` and a disjoint star `G*` covering a loop that
misses `j`, each of size `2^(n-2)` by induction. That is a factor 2 per
node; state elimination pays a factor 4 (avoid / before first visit / loop /
after last visit). A search of later work (Gruber and Holzer 2008, Gelade
and Neven, and surveys) found improvements for small alphabets but nothing
closing this gap, so for 7 nodes the published bounds are 64 and, with our
construction for closed walks, 4096.

Consequence: an optimality proof for the golf needs a new lower-bound
argument that gets the full factor 4 (at least for `n = 7`), plus exact
accounting of operators, parentheses and the two-digit classes. The exact
small cases above (4 and 16) are consistent with `4^|T|` being the truth.

## Capacities: splitting the factor 4 into 1 + 3

Setting: complete graph with loops, one letter per edge, target `W(i,T,j)` =
all walks `i -> j` with intermediates in `T` (`i, j` outside `T`), atoms
restricted to edges with source in `T+{i}` and destination in `T+{j}`.  Give
each vertex of `T` a *capacity*: `inf` (any number of visits) or `1` (at most
one visit).  `G(caps)` is the least number of positions of a well-typed
expression covering every walk that respects the capacities.

**Lemma (outside the stars; proved).**  Let `E` be well-typed and `c` in `T`.
A walk that visits `c` at most once never uses a position lying inside a star
whose base point is `c`: a non-empty iteration of such a star is a closed walk
at `c`, so it is at `c` at two different times.  Hence the positions of `E`
outside all base-`c` stars already cover every walk visiting `c` at most once:

    #positions outside base-c stars  >=  G(caps with c := 1).

**Conjectural star step.**  For some `c` (chosen depending on `E`, as in
Ehrenfeucht-Zeiger's minimal star) the positions inside base-`c` stars number
at least `G(caps with c removed)`.  With it,

    G(inf^a, 1^b) >= G(inf^(a-1), 1^b) + G(inf^(a-1), 1^(b+1)),

so everything reduces to the star-free numbers `G(1^b)`: the least size of a
well-typed star-free expression covering all *simple* paths through `b`
vertices.  If `G(1^b) = 3^b` the recurrence gives `(1+3)^t = 4^t`.

**Warning: `G(1^b) = 3^b` is false for large `b`.**  A well-typed cover of all
simple paths is a monotone formula for s-t connectivity, and splitting paths at
their midpoint gives quasi-polynomial size `b^O(log b)`.  With `c(s,L)` = cover
number for paths of at most `L` edges through `s` vertices, elimination gives
`c(s,L) <= c(s-1,L) + 2 c(s-1,L-1)` and the midpoint split gives
`c(s,L) <= 1 + s (c(s-1,ceil(L/2)) + c(s-1,floor(L/2)))`.  The midpoint split
already wins for length-limited problems (`c(4,4) <= 57 < 65`), but for the
full problems up to `b = 6` elimination stays ahead in this family
(`729` against `853`).  So a proof of optimality at 7 states cannot be a
general induction; the base cases `G(1^b)`, `b <= 6`, are finite problems that
have to be settled individually.

Exact values found by `word_cover.py` (multi-walk mode): `G(1,1) = 9`,
`G(inf,1) = 12` (several structurally different optima, e.g.
`03 | 02 23 | (01|02 21)(11|12 21)*(13|12 23)`), consistent with the product
formula `prod(4 or 3)`.

## Machine-checked: 76 characters (Lean)

`lean/Div7/Lower.lean` proves, with only the three standard axioms and no
`native_decide`:

    theorem div7_lower (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 76 ≤ s.length

for *every* pattern string of the model in `Model.lean` (digits, bracket
expressions with ranges, `( )`, `|`, `*`, `+`, `?`), not only for those
produced by a construction.

The proof avoids automata.  The typing lemma is replaced by an induction over
the regex in which a subexpression `r` is considered inside a *rectangle* of
contexts `X × Y` (all `x ++ w ++ y` with `x ∈ X`, `w ∈ L(r)`, `y ∈ Y` are
multiples of 7).  The contexts of the operands of every operator again form
rectangles (`X × L(s)Y` and `X L(r) × Y` for a concatenation,
`X L(r*) × L(r*) Y` for a star), so the induction closes; a leaf in a rectangle
has one residue and one digit class, because digits permute residues.  The
counted quantities are the (residue, digit) pairs occurring inside words (70 in
total) and the ways a word can start (7 in total, each beyond the first costing
an operator character); a second induction over the fuel-based parser shows
that the pattern string is at least as long as the bound.

This rectangle induction is the vehicle for any stronger bound: a better
counting argument only has to be stated as an invariant of rectangles.

## Skeletons: where the count of 16 comes from

Setting as in the capacity section (`W(i,T,j)`, atoms restricted).  Call a star
of `E` *top-level* if it is not inside another star, and read `E` as a
star-free expression (the *skeleton*) over two kinds of tokens: leaves outside
all stars, and top-level stars.

**Lemma (proved).**  Every vertex of `T` is the base point of a top-level star.
*Proof.*  Let `B` be the set of base points of top-level stars.  A walk that
avoids `B` cannot use a non-empty iteration of a top-level star (an iteration
is at its base point), so it is spelt by leaf tokens only; the skeleton is
star-free, so it spells walks of bounded length.  If some `c` in `T` were not
in `B`, the walks `i c c ... c j` would be unboundedly long walks avoiding `B`.

**Lemma (proved).**  Leaves on edges touching `i` or `j` lie outside all stars.
A leaf on an edge `x -> c` or `c -> x` that is matched in a walk visiting `c`
only once lies outside all stars with base `c`.

For `T = {a, b}` these two lemmas already force the shape of the optimum by
hand: long alternating walks `i (a b)^m j` force a top-level star, say with
base `a`, whose body spells `a b^k a` for all `k`, hence contains a nested star
with base `b` (4 positions); the first lemma forces a top-level star with base
`b` as well; `i b a b j` then needs a second one after the `a`-star; the nine
leaves `ia ib aj bj ij ab ba` (+ a duplicated `ib`, `bj` or a duplicated
`a`-star) complete the count of 16.  The general problem therefore splits into
a star-free covering problem for the skeleton (of the same nature as the
simple-path problem above) and the same problem again for star bodies.  What
is missing for an induction is control over *which* loops a star body spells:
bodies need not spell all first-return loops at their base (`(11|12 21)*`
omits `1 2 2 1`), and a star with base `c'` nested inside a star with base `c`
may run through `c` again.

## A complete optimality proof for the smaller sibling (Lean)

For binary numerals divisible by 3 the whole programme goes through, end to
end, in `lean/Div7/Bin3Model.lean`, `Bin3Search.lean` and `Bin3.lean`:

    theorem bin3_optimal :
      (∀ w, GrepX best w ↔ IsDiv3 w) ∧
      ∀ s : String, (∀ w, GrepX s w ↔ IsDiv3 w) → best.length ≤ s.length

with `best = "(0|1(01*0)*1)+"` (14 characters). The grammar is the same as for
the decimal model, with the digits `0` and `1`.

The lower bound is a brute-force search with proven shortcuts, as suggested:

* **Abstraction.** A subexpression is replaced by the set of its words of
  length at most 5, stored as a bit mask. Concatenation, alternation and star
  are computed on masks (truncated).
* **Typing.** By the rectangle-of-contexts argument, a subexpression that sits
  in a correct pattern maps one residue to one residue. So entries are filed
  under (grammar class, entry residue, exit residue), 27 buckets, and only
  typed combinations are formed.
* **Dominance.** An entry is dropped if another entry of the same bucket costs
  no more and has a superset mask. This is sound because everything is
  monotone and the top-level question is "does the mask contain all short
  multiples of 3".
* **Budget.** The known upper bound 14 means costs above 13 are never needed.

The saturation that builds the table (about 4,400 entries) is untrusted. A
separate checker `closed` verifies that the table is closed under every
grammar rule up to cost 13 and that no entry of type (0,0) with cost at most
13 contains the target; `native_decide` runs it. The proved simulation
invariant `Sim` says: every subexpression of cost k ≤ 13 that occurs in a sound
typed rectangle is dominated by a table entry of its class and type. The
induction runs over the parser's fuel, exactly as for the 76 bound.

Axioms: `propext`, `Classical.choice`, `Quot.sound`, and three `native_decide`
instances (the table check, and the length and parse of the 14-character
string, where kernel evaluation runs out of memory).

Why this does not transfer directly to mod 7: the table would need entries up
to cost about 10,790, and dominance classes over words of bounded length
explode long before that. The sibling shows that the proof architecture is
right; the mod-7 case needs a far stronger shortcut than dominance.

## Status of the factor 4 (December 2026)

Nothing in this section is machine-checked.

**Literature.** No exact value, and not even the base of the exponential, is
known for the complete-graph walks language. Ehrenfeucht and Zeiger give
roughly 2^(n-1) from below and 6·4^(n-2) from above. Cseresnyes and Seiwert
(arXiv 2012.15617) bound the fixed-length binary divisibility languages, but
their method replaces stars by ε and cannot see the infinite language.
Vilander's game (arXiv 2109.08324) characterises regex size exactly and is
therefore equivalent to exhaustive search.

**Substitution is elimination.** Replacing every leaf x→y of an expression for
T−c by `(x→y | x→c (c→c)* c→y)` gives 4·N(T−c) positions. This is state
elimination with c removed first, so it is already inside the family that
`opt.py` optimises over.

**Intervals do not help.** In a typed expression `r{m,n}` with n ≥ 2 forces r
to be a loop, so its language is contained in `r*`, and the full language
never needs a bounded count.

**What a proof would need.** For a vertex c, positions inside base-c stars are
never used by walks that visit c at most once (an iteration is a non-empty
closed walk at c, hence two visits). So

    N(T) ≥ Cov(walks visiting c at most once) + (positions inside base-c stars).

Both elimination extremes give 3·N(T−c) for the first term and N(T−c) for the
second, for every c (in an elimination order c_1..c_t the base-c_k star bodies
have total size 4^(k-1)·4^(t-k)). Two statements would therefore suffice:

* (α) every typed expression whose language lies between "walks visiting c at
  most once" and all walks has at least 3·N(T−c) positions;
* (β) the base-c star bodies of a correct expression have total size at least
  N(T−c).

Neither is proved. Proving (α) by the same split on a second vertex produces
problems with two capped vertices, where the analogue of (β) is false (the
13-position example above), and after six levels it reaches simple-path covers
on six vertices, which no search here can settle.

**Counting by letter deletion is weak.** Deleting letters gives, for every
sub-digraph H, the constraint that the positions on letters of H number at
least N(H). With all 35 triangles of K7 (N = 16 on 9 letters) the linear
programme only yields about 65 positions, because the weight can sit on the
loops.

## Three further directions (December 2026)

**Annealing for a shorter expression.** `anneal/` (Rust) runs simulated
annealing over typed expression trees for "all walks from i to j through t
intermediate vertices". Types are pushed down from the root, so every tree is
sound and only completeness is tested (walks up to a length bound for the
energy, an exact subset construction on the Glushkov automaton for hits).
Calibration: for t = 2, from a random start it reaches 16 leaves and never 15,
matching the proven optimum. Results for t = 3 are recorded below.

**The Ehrenfeucht–Zeiger doubling would not raise the Lean bound.** Their
induction hypothesis is about expressions that generate one rich walk, and it
yields 2^(n-1) = 64 occurrences for n = 7. That is below the 70 already
proved by counting (residue, digit) pairs. The stronger base case (16 for two
intermediates) cannot be plugged in, because the inductive step only shows
that a star body generates a rich walk, not all walks: in the "c first" form
the base-c star bodies are single letters. So formalising it in Lean would
not improve on 76.

**Intersection and complement.** No expression shorter than 10,791 found.
The transformations x → 3x + d generate the affine group of order 42, which
acts 2-transitively on the residues, so there is no coarser automaton to
intersect. Rescaling by 3^(-i) turns the run into an additive counter modulo 7
whose increment depends on the digit and on i mod 6; counting it needs either

* three "bit" counters [M_b ≡ m] combined over 49 value pairs (each counter is
  linear in 7, but with position classes it costs on the order of a thousand
  characters, far too much in total), or
* two counters with increments {0,1,2} (weights u + 3v), 14 atoms, where each
  atom is itself a 42-state torus whose block-level graph is again complete
  on 7 states.

Both estimates come out well above 10,791. An exact optimum for this variant
looks harder than for plain expressions, not easier, because typedness of
subexpressions is lost.

## Binary divisibility by 5: a second complete optimality proof (Lean)

For binary numerals divisible by 5 the shortest pattern has 36 characters:

    theorem Bin5.optimal :
      (∀ w, GrepX best w ↔ IsDivN 5 w) ∧
      ∀ s : String, (∀ w, GrepX s w ↔ IsDivN 5 w) → best.length ≤ s.length

with `best = "(0|1(10)*(0|11)(01*0(01)*(1|00))*1)+"`. Axioms: the three
standard ones and four `native_decide` instances (the table check, the
equivalence certificate, and the length and parse of the string).

The 14-character proof for mod 3 abstracted a subexpression by its words of
length at most 5. That does not scale: for mod 5 a truncation at length 8 is
too weak (it admits a 35-character expression that is wrong on longer words)
and one at length 12 has millions of undominated entries by cost 20. Two new
shortcuts replace it. Both are generic in the modulus (`lean/Div7/BinGen.lean`,
`BinCheck.lean`, `BinCorrect.lean`); `Bin5.lean` only instantiates them.

**Test-word factors.** Fix a finite list of test words, each a multiple of n.
The abstract value of a subexpression of type (i, j) is the set of pairs
(i, u) it spells, where u is a factor of a test word that starts at residue i
inside that word and ends at residue j. Factors of factors are factors, so
this abstraction commutes with concatenation, alternation and star exactly.
A correct pattern must spell every test word, so the least cost at which a
table entry of type (0, 0) contains all test words is a lower bound, whatever
the test words are.

**Counterexample-guided choice of the test words** (`cegar.py` driving
`tsearch/src/bin/factors.rs`). Start from the short multiples. Whenever the
search finds an expression below the target that spells all test words, it is
either correct (then the target was wrong) or it misses some multiple; the
shortest missing multiples become new test words. For mod 5 this stops with
28 test words, and 20 of them suffice. The untrusted search is in Rust; the
Lean development rebuilds the table (about 25,000 entries) with an unverified
function and checks it with a verified Boolean checker under `native_decide`.

Correctness of the 36 characters is the Antimirov-derivative certificate
checker already used for the decimal expression, generalised to an arbitrary
transition function with a dead state.

State elimination gives 80 characters for binary mod 7:

    (0|1(1|0((0|11)(1|00))*(10|(0|11)01))(01*0(0|1((1|00)(0|11))*(01|(1|00)10)))*1)+

A subset construction against the residue automaton confirms that it is
correct. Whether 80 is optimal is the next question; see below.

## Does 10 = 2 · 5 split the decimal problem? (No.)

Two readings of the idea, neither of which helps.

*Intersection.* A split into a "base 2 part" and a "base 5 part" joined by
intersection would need two coarser conditions whose conjunction is
divisibility by 7. There are none: 7 is prime, and the digit maps
x → 3x + d generate a group that is 2-transitive on the residues, so the
residue automaton has no proper quotient.

*Composition.* A digit is d = 5a + b with a ∈ {0, 1} and b ∈ {0, …, 4}, and
one decimal step is x → 5(2x + a) + b: a binary step followed by a base-5
step. This is a 14-state automaton that reads a bit and a base-5 digit in
turn, and the decimal language is its image under (a, b) → 5a + b. But
eliminating the seven intermediate states gives back the decimal automaton,
and an expression over the alternating alphabet only translates to digits if
every subexpression spans whole pairs. So bounds for the binary automaton
x → 2x + b do not transfer.

## Doubling with a stronger base case: 144 positions (paper argument, not yet in Lean)

An earlier section dismissed the Ehrenfeucht–Zeiger doubling because their
final number, 2^(n-1) = 64 positions for n = 7, is below the 70 already
proved. That was too quick: the doubling step is a clean recurrence, and it
can be started from a better base.

Source for the structure of the proof: Gelade and Neven, "Succinctness of the
complement and intersection of regular expressions" (LMCS 4(1:4), 2008,
Section 3), who follow Ehrenfeucht and Zeiger. Adapted to typed expressions
(every subexpression of a correct pattern is typed, Lemma 3; a typed star
loops at one residue, which plays the role of their "sidekick"):

* E *covers* a walk w if w is a factor of a word of E. The index of w in E is
  the largest m such that E covers w^m, if there is one.
* Lemma (E–Z, cited by Gelade–Neven as Lemma 3.6; not re-proved here): if the
  index is finite, it is below twice the number of positions of E.
* Hypothesis H(k, f): for every set C of k residues and every i in C there is
  a closed walk at i inside C such that every typed expression covering it
  has at least f positions.
* Step: H(k-1, f) implies H(k, 2f). The walk is
  i → j1, w_1^m, j1 → j2, w_2^m, …, jk → i, where w_l is the walk for
  C minus one vertex, each vertex being left out once, and m ≥ 4f. An
  expression covering it either has finite index for some w_l (then the lemma
  gives 2f positions), or contains for each l a minimal starred subexpression
  of infinite index. Take one, s, that contains none of the others, with base
  residue j, and the one, s', for the walk that avoids j. They are disjoint,
  or s lies inside s' and can be cut out of it without harm because every
  iteration of s visits j. Either way there are two disjoint parts with f
  positions each.
* Base: a closed walk that uses all k^2 edges needs k^2 positions, so
  H(k, k^2) holds trivially.

Starting at k = 3: H(7, 9 · 2^4), that is **at least 144 atoms** in any
pattern for decimal divisibility by 7, and with the six operator characters
of the 76 argument at least 150 characters. Confidence: about 80 %; the step
was reconstructed from the Gelade–Neven text, and the index lemma is taken
from the literature.

The base is where the real gain is. H(3, f) and H(4, f) are finite search
problems (least number of positions of a typed expression on 3 or 4 residues
that covers one chosen walk as a factor; operators are free). If the values
are what state elimination suggests, about 16 and 64, the bound becomes
16 · 2^4 = 256 or 64 · 2^3 = 512 atoms. The upper bound for comparison is
4096 atoms, so the method cannot close the gap, but it can replace 76 by a
number in the hundreds.

## Machine-checked: 305 characters (Lean, doubling without an index lemma)

`lean/Div7/Size.lean`, `Double.lean` and `Levels.lean` prove, with only the
three standard axioms and no `native_decide`:

    theorem div7_lower_305 (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 305 ≤ s.length

This replaces 76 as the proved lower bound for decimal divisibility by 7. The
upper bound is still 10,791.

The argument is the doubling of the previous section, changed in three ways so
that it fits a structural induction.

**No index lemma.** A walk has to be covered to a power that depends on the
weight `k` of the expression (`thr k = 2k`). A power that is a factor of a
word of `F G` either lies in one side or splits into a power in `F` and one in
`G` whose exponents add up to one less, and `thr ka + thr kb ≤ thr (ka + kb)`.
So "covers a high power" is inherited by one operand of a concatenation or
union, and by the body of a star unless a point between two rounds lies inside
the power. The last case is the only one where something happens: the residue
of the star then lies on the walk.

**The invariant.** For a set `C` of residues let `w_l` (for `l ∈ C`) be a closed
walk inside `C` without `l` that is hard to cover. For every typed expression
`E` of weight `k`, either `E` covers no high power of any `w_l`, or there are a
residue `j ∈ C`, a residue `l0 ≠ j` and an expression `E'` (namely `E` with
one starred part `s`, looping at `j` and covering `w_l0`, replaced by the empty
word) such that every walk that avoids `j` and that `E` covers is covered by
`E'`, unless it lies inside one round of `s`; and high powers of `w_j` do not
lie inside one round of `s`. The invariant is created at the innermost star
whose body covers no high power, and is carried outwards through every
operator (`Rel.cat`, `Rel.alt`, `Rel.star` in `Double.lean`). At the root, `E`
covers a high power of `w_j`, so `E'` does, and `E'` and `s` are disjoint.

**More than doubling.** Weights are counted relative to a set of edges and
residues (`SzP P V E a k`: the atoms of `E` that read an edge in `P`, and the
`*` and `+` of the starred parts that loop at a residue in `V`, weigh at most
`k`; a bracket with two or more digits weighs 2). The part `s` is counted on
`C` without `l0`, the rest `E'` on `C` without `j`, and the digits that lead
from `l0` to `j` or back are in neither set, so they come on top:

    f(C) ≥ min over l0 ≠ j in C of  f(C - l0) + f(C - j) + #digits(l0 → j) + #digits(j → l0)
    f({i}) = (number of digits that loop at i) + 1

The 1 in the second line is a `*` or `+`: hardness is stated for high powers
of the walk (`HardC`), and a high power of a walk that stays at `i` is only
covered by an expression with a starred part looping at `i` (`star_needed`).
`hv` in `Levels.lean` is this recurrence, and the kernel evaluates it to 305
for the seven residues. For comparison: without the operator it gives 241;
unweighted, with every edge counted once, 3 · 2^6 - 2 = 190; plain doubling
from the nine edges of three residues 144.

What the 305 counts is the atoms and one operator per innermost star.

## Machine-checked: 368 characters (one more operator at every level)

    theorem div7_lower_368 (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 368 ≤ s.length

Same files, same three axioms. The recurrence gains a 1 at every step:

    f(C) ≥ min over l0 ≠ j in C of  f(C - l0) + f(C - j) + #digits(l0 → j) + #digits(j → l0) + 1

The 1 is the star around the level. The walk `W` of level `C` consists of a
block `w_l^M` for every `l ∈ C` and a tour through all edges, and hardness asks
for a high power of `W`. The step for 305 only used one copy of `W`. A high
power needs a star `Q*` whose body `Q` does not cover it (`top_all`: the same
descent through concatenation and union as before), and the claim is that `Q`
alone already weighs `f(C - l0) + f(C - j) + ...` (`star_step`), so that the
`*` comes on top.

The difficulty is that the rounds of `Q*` may cut every copy of `W`, at the
residue `c` where the star loops, so `Q` need not cover `W` once. What survives:

* the block `w_c^M` avoids `c`, so it lies inside one round, and `Q` covers a
  high power of some walk. The invariant then gives `j`, `l0`, the cut-out
  part `s` and the rest `Q'` of `Q`;
* `Q` reads every edge, because every round is a word of `Q`;
* if `Q` covers a high power of `w_j` (for instance when `c = j`), then `Q'`
  does, and `Q'` is hard for `C - j` as before;
* otherwise the rounds cut the block `w_j^M`. The complete rounds inside the
  block are words of `Q` that avoid `j`, so they are words of `Q'`. And `Q'`
  has a word that visits `j`, because `Q` reads an edge from `j` (new field
  `vis` of `Rel`: cutting out a part that loops at `j` keeps a visit to `j`).
  An expression with a word that avoids `j` and a word that visits `j` has a
  `|`, `?`, `*` or `+` that can be removed without losing any word that avoids
  `j` (`szp_drop`: follow the visiting word down to the innermost union or
  star where the two kinds of words separate, and drop that branch). The
  result `Q2` weighs one less than `Q'`, `Q2*` still covers the middle third
  of the block (`star_cut`, `star_rounds`), and `Q2*` weighs what `Q'` weighs.
  So `Q'` is as heavy as an expression that is hard for `C - j`.

In the example `(a|bc*d)*` this is the `|`: after cutting out `c*`, the body
`a|bd` has a round that stays at the first residue and one that visits the
second, and the outer star serves both as the star of the level and as the
innermost star of the first residue.

For this the weight had to count `|` and `?` as well (the parser gives one
character for each), and every operator wherever it sits (`V` is now always
true in `SzP`); the blocks have the power `3 · thr Fb`, so that the first and
last third absorb the two incomplete rounds.

`hv` now evaluates to 368 = 305 + 63: one for each of the 63 steps of the
recurrence. The upper bound is still 10,791.

## Machine-checked: 432 characters (the parentheses of the stars)

    theorem div7_lower_432 (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 432 ≤ s.length

Same three axioms; this theorem replaces `div7_lower_368` in `Levels.lean`.
The weight now also counts the two parentheses of a group
that carries a `*`, `+` or `?`. The parser gives them: a postfix operator
applies to a single character, a bracket, a group or another starred part,
and nothing else. `SzF` in `Size.lean` and `SzB` in `Double.lean` carry a flag
for "can take a postfix operator as it stands"; a concatenation or a union
gets the flag only by paying 2 (`par`).

The star of a level with two or more residues has a body that is not a single
character or bracket (the star of single characters stays at one residue), so
below the chain of `*`, `+`, `?` there is a group (`atom_step`). That would be
2 more at each of the 63 steps, 126 in all. It is only 64, and the loss is
real: in the case where the rounds of the star cut the block of `w_j`, the
same star serves the level `C` and the level `C - j`, and the two share one
pair of parentheses. `(a|bc*d)*` again: `(a)*` is what is hard for `C - j`,
and it borrows the parentheses of the outer group.

So hardness has two forms (`HardC`): every expression that covers a high
power of the walk weighs `f`, and every body of a star that covers the walk
once weighs `f - 3` (`f - 1` for a single residue, whose star may sit on a
bracket). The second is what the cut case uses for `C - j`, and it is what
`star_step` proves for `C`. The recurrence becomes

    f(C) ≥ min over l0 ≠ j of  f(C - l0) + g(C - j) + #digits(l0 → j) + #digits(j → l0) + 3
    g(D) = f(D) - 2  if D has two or more residues,  f(D) otherwise

One of the two parts keeps its parentheses, the other may share them. Against
368 that is +2 at every level of two residues (32 of them in the tree for
seven residues): 432. The upper bound is still 10,791.

The transformations of the proof (cutting out a starred part, dropping an
operator) keep the flag, because they replace a starred part by the empty
word or a starred part, and a union by one of its branches inside the same
group.

Not yet used: brackets (a bracket with two digits has four
characters and is counted as two), and a computed base case for three
residues. For the last one there is a search in the weight that the proof
counted before the parentheses (letters and stars 1, union and the empty word free;
`tsearch/src/bin/coverw.rs`). On a two-residue test walk it finds
`((00)? (01 (11)? (11)? 10)?)*` at cost 6: short runs are cheaper as `x?x?`
than as `x*`, so the walks have to be long before a computed base beats the
recurrence. The run for three residues on the 28-step walk was stopped at
cost 10 without a cover and is not finished.
