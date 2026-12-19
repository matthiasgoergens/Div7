/-!
# A model of `grep -x -E` restricted to the regular fragment we need

This file is the *trusted* part: everything else is proved against it.

* `Re` is the abstract syntax of POSIX extended regular expressions without
  back-references, anchors or `.` (none of which the golf answers use).
  `r+` and `r?` are desugared by the parser into `r r*` and `r|()`, which is
  exactly their POSIX meaning as sets of strings.
* `Matches r w` is the usual language semantics.  `grep -x` prints a line iff
  the *whole* line is in the language of the pattern, so `GrepX` is just
  membership.  (Leftmost-longest submatch rules only affect *which* match is
  reported, never whether one exists.)
* `parse` is a recursive-descent parser for the concrete syntax: literal
  digits, bracket expressions of digits (with digit ranges), `( )`, `|`, and
  postfix `*`, `+`, `?`.  Anything else is rejected (`none`), so a theorem
  about `parse s = some r` never silently misreads `s`.  It uses explicit fuel
  instead of `partial` so that its logical meaning is its code.
-/

namespace Div7

inductive Re where
  | set  : List Char → Re    -- one character from the list (literal or bracket)
  | eps  : Re                -- the empty word, e.g. `()` or an empty branch
  | cat  : Re → Re → Re
  | alt  : Re → Re → Re
  | star : Re → Re
  deriving Repr, Inhabited, DecidableEq

inductive Matches : Re → List Char → Prop
  | set {S : List Char} {c : Char} : c ∈ S → Matches (.set S) [c]
  | eps : Matches .eps []
  | cat {r s : Re} {u v : List Char} : Matches r u → Matches s v → Matches (.cat r s) (u ++ v)
  | altL {r s : Re} {w : List Char} : Matches r w → Matches (.alt r s) w
  | altR {r s : Re} {w : List Char} : Matches s w → Matches (.alt r s) w
  | starNil {r : Re} : Matches (.star r) []
  | starCons {r : Re} {u v : List Char} : Matches r u → Matches (.star r) v → Matches (.star r) (u ++ v)

def digits : List Char := "0123456789".toList

/-! ## Concrete syntax -/

/-- Characters of a bracket expression up to (and consuming) the closing `]`. -/
def parseBracket : List Char → List Char → Option (List Char × List Char)
  | acc, ']' :: rest => if acc.isEmpty then none else some (acc, rest)
  | acc, a :: '-' :: b :: rest =>
      if b ≠ ']' ∧ a ∈ digits ∧ b ∈ digits then
        parseBracket (acc ++ digits.filter (fun c => a ≤ c ∧ c ≤ b)) rest
      else if a ∈ digits then parseBracket (acc ++ [a]) ('-' :: b :: rest) else none
  | acc, a :: rest => if a ∈ digits then parseBracket (acc ++ [a]) rest else none
  | _, [] => none

mutual
def pAlt : Nat → List Char → Option (Re × List Char)
  | 0, _ => none
  | n+1, cs => do
      let (r, cs) ← pCat n none cs
      pAltRest n r cs

def pAltRest : Nat → Re → List Char → Option (Re × List Char)
  | 0, _, _ => none
  | n+1, acc, '|' :: cs => do
      let (r, cs) ← pCat n none cs
      pAltRest n (.alt acc r) cs
  | _+1, acc, cs => some (acc, cs)

/-- A (possibly empty) concatenation, left-associated, ending before `|`, `)` or the end. -/
def pCat : Nat → Option Re → List Char → Option (Re × List Char)
  | 0, _, _ => none
  | _+1, acc, [] => some (acc.getD .eps, [])
  | _+1, acc, '|' :: cs => some (acc.getD .eps, '|' :: cs)
  | _+1, acc, ')' :: cs => some (acc.getD .eps, ')' :: cs)
  | n+1, acc, cs => do
      let (a, cs) ← pAtom n cs
      let (p, cs) ← pPost n a cs
      pCat n (some (match acc with | none => p | some x => .cat x p)) cs

def pPost : Nat → Re → List Char → Option (Re × List Char)
  | 0, _, _ => none
  | n+1, a, '*' :: cs => pPost n (.star a) cs
  | n+1, a, '+' :: cs => pPost n (.cat a (.star a)) cs
  | n+1, a, '?' :: cs => pPost n (.alt a .eps) cs
  | _+1, a, cs => some (a, cs)

def pAtom : Nat → List Char → Option (Re × List Char)
  | 0, _ => none
  | n+1, '(' :: cs => do
      let (r, cs) ← pAlt n cs
      match cs with
      | ')' :: cs => some (r, cs)
      | _ => none
  | _+1, '[' :: cs => do
      let (S, cs) ← parseBracket [] cs
      some (.set S, cs)
  | _+1, c :: cs => if c ∈ digits then some (.set [c], cs) else none
  | _+1, [] => none
end

def parse (s : String) : Option Re :=
  match pAlt (4 * s.length + 8) s.toList with
  | some (r, []) => some r
  | _ => none

/-- `grep -x -E s` accepts the line `w`. -/
def GrepX (s : String) (w : List Char) : Prop :=
  ∃ r, parse s = some r ∧ Matches r w

/-! ## The specification -/

def digitVal (c : Char) : Nat := digits.idxOf c

def decVal (w : List Char) : Nat := w.foldl (fun n c => 10 * n + digitVal c) 0

/-- `w` is a non-empty decimal numeral (leading zeros allowed) whose value is
divisible by 7. -/
def IsDiv7 (w : List Char) : Prop :=
  w ≠ [] ∧ (∀ c ∈ w, c ∈ digits) ∧ decVal w % 7 = 0

end Div7
