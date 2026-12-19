import Div7.Model

/-!
# The small sibling: binary numerals divisible by 3

Same model of `grep -x -E` as `Model.lean` (it reuses `Re` and `Matches`), with
the digit alphabet `0`, `1`.  This file is the trusted statement of the
sibling problem; `Bin3.lean` proves that `(0|1(01*0)*1)+` is a correct pattern
and that no correct pattern is shorter.
-/

namespace Bin3

open Div7 (Re Matches)

def digits : List Char := ['0', '1']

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

def digitVal (c : Char) : Nat := digits.idxOf c

def binVal (w : List Char) : Nat := w.foldl (fun n c => 2 * n + digitVal c) 0

/-- `w` is a non-empty binary numeral (leading zeros allowed) divisible by 3. -/
def IsDiv3 (w : List Char) : Prop :=
  w ≠ [] ∧ (∀ c ∈ w, c ∈ digits) ∧ binVal w % 3 = 0

end Bin3
