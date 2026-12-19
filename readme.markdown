Div7
====

Build with

> ghc --make Div7

and run Div7 to get a regular expression that checks if a decimal number is divisible by 7.
Run e.g.

> echo \<number\> | grep -x -E `./Div7`

to see the regular expression in action.

The file regex7 contains the output of the latest run on my machine,
in case you want the regular expression without building and running yourself.

`Griffin' has written a program that produces a shorter regular expression.  You can see their regex on http://codegolf.stackexchange.com/a/3505/32575

Verified version
----------------

The `optimal/` directory has tooling around the shortest known truly
regular answer, Anders Kaseorg's 10,791 characters
(http://codegolf.stackexchange.com/a/75326), which accepts leading zeros and
rejects the empty string.

* `optimal/check.py` decides whether an ERE matches exactly the multiples of
  7 (Thompson NFA times the mod-7 automaton), and prints a counterexample if
  it doesn't.
* `optimal/opt.py` searches all regexes obtainable by state elimination, with
  a different elimination choice allowed in every subproblem plus
  first-visit, last-visit and endpoint (`X*Y`, `XY*`, `X+`) forms.  It
  reproduces 10,791 exactly, so that is the optimum of this class.
  `optimal/factor.py` finds no further prefix/suffix factoring.
* `optimal/lean` is a Lean 4 model of the regular fragment of `grep -x -E`
  (syntax, parser, POSIX language semantics) together with a verified
  partial-derivative decision procedure.  `Div7.check_sound` is proved from
  the standard axioms only.  `Div7.kaseorg_correct` states that `grep -x -E`
  with the 10,791-character regex accepts a line iff it is a non-empty
  decimal numeral divisible by 7; its two computations run via
  `native_decide`.  Build with `lake build` inside `optimal/lean`.

Whether 10,791 is optimal among *all* regular expressions is open: no known
lower-bound technique comes anywhere near it.
