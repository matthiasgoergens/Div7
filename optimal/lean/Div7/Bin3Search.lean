import Div7.Bin3Model

/-!
# The search behind the optimality proof for binary divisibility by 3

Abstract domain: a language is abstracted by the set of its words of length at
most `M`, stored as a bit mask indexed by `code`.  An *entry* is a pair
(cost, mask); entries live in buckets indexed by a syntactic class
(0 = atom, 1 = concatenation, 2 = anything) and a type (entry residue, exit
residue).

`table` is built by an *untrusted* saturation (`level`).  What is trusted is
only the checker `closed`: it verifies that the table contains (something
dominating) every atom and every result of an operator applied to table
entries, up to cost 13, and that no (0,0) entry of cost at most 13 covers all
multiples of 3 of length at most `M`.  `Bin3.lean` proves that this implies
that every correct pattern has at least 14 characters.
-/

namespace Bin3

def M : Nat := 5

def code (w : List Char) : Nat := w.foldl (fun n c => 2 * n + digitVal c) 1

def wordsOfLen : Nat → List (List Char)
  | 0 => [[]]
  | n+1 => (wordsOfLen n).flatMap fun w => ['0' :: w, '1' :: w]

def allWords (m : Nat) : List (List Char) := (List.range (m + 1)).flatMap wordsOfLen

def splits (w : List Char) : List (List Char × List Char) :=
  (List.range (w.length + 1)).map fun k => (w.take k, w.drop k)

def orBits (ks : List Nat) : Nat := ks.foldl (fun acc k => acc ||| 2 ^ k) 0

def sub (a b : Nat) : Bool := a &&& b == a

/-- For every word: its code and the codes of all its splits. -/
def splitTable : List (Nat × List (Nat × Nat)) :=
  (allWords M).map fun w => (code w, (splits w).map fun p => (code p.1, code p.2))

def catM (x y : Nat) : Nat :=
  orBits ((splitTable.filter fun t => t.2.any fun p => x.testBit p.1 && y.testBit p.2).map (·.1))

/-- Candidate for the star of `x`; the checker verifies that it is closed. -/
def starM (x : Nat) : Nat := (List.range (M + 1)).foldl (fun s _ => s ||| catM x s) 2

def delta (i : Nat) (d : Char) : Nat := (2 * i + digitVal d) % 3

abbrev Table := Array (List (Nat × Nat))

def keyOf (cls i j : Nat) : Nat := cls * 9 + i * 3 + j

def bkt (B : Table) (cls i j : Nat) : List (Nat × Nat) := B.getD (keyOf cls i j) []

def dom (B : Table) (cls i j cost lang : Nat) : Bool :=
  (bkt B cls i j).any fun e => decide (e.1 ≤ cost) && sub lang e.2

/-! ## Untrusted saturation -/

def ins1 (B : Table) (cls i j cost lang : Nat) : Table :=
  if dom B cls i j cost lang then B else B.modify (keyOf cls i j) fun l => (cost, lang) :: l

def ins (B : Table) (cls i j cost lang : Nat) : Table :=
  (List.range' cls (3 - cls)).foldl (fun B c => ins1 B c i j cost lang) B

def res3 : List Nat := [0, 1, 2]

def level (B : Table) (L : Nat) : Table := Id.run do
  let mut B := B
  if L == 0 then
    for i in res3 do
      B := ins B 1 i i 0 2
  if L == 1 then
    for i in res3 do
      for d in digits do
        B := ins B 0 i (delta i d) 1 (2 ^ code [d])
  for i in res3 do
    for j in res3 do
      for e in bkt B 2 i j do
        if e.1 + 2 == L then B := ins B 0 i j L e.2
  for i in res3 do
    for e in bkt B 0 i i do
      if e.1 + 1 == L then B := ins B 0 i i L (starM e.2)
  for i in res3 do
    for k in res3 do
      for j in res3 do
        for e1 in bkt B 1 i k do
          for e2 in bkt B 0 k j do
            if e1.1 + e2.1 == L then B := ins B 1 i j L (catM e1.2 e2.2)
  for i in res3 do
    for j in res3 do
      for e1 in bkt B 2 i j do
        for e2 in bkt B 1 i j do
          if e1.1 + e2.1 + 1 == L then B := ins B 2 i j L (e1.2 ||| e2.2)
  return B

def table : Table := (List.range 14).foldl level (Array.replicate 27 [])

/-! ## The checker -/

instance (w : List Char) : Decidable (IsDiv3 w) := by unfold IsDiv3; infer_instance

def targetWords : List (List Char) := (allWords M).filter fun w => decide (w.length ≤ M) && decide (IsDiv3 w)

def target : Nat := orBits (targetWords.map code)

def cAtoms (B : Table) : Bool :=
  res3.all fun i => digits.all fun d => dom B 0 i (delta i d) 1 (2 ^ code [d])

def cEps (B : Table) : Bool := res3.all fun i => dom B 1 i i 0 2

def cUp (B : Table) : Bool :=
  res3.all fun i => res3.all fun j =>
    ((bkt B 0 i j).all fun e => dom B 1 i j e.1 e.2) && ((bkt B 1 i j).all fun e => dom B 2 i j e.1 e.2)

def cParen (B : Table) : Bool :=
  res3.all fun i => res3.all fun j =>
    (bkt B 2 i j).all fun e => if e.1 + 2 ≤ 13 then dom B 0 i j (e.1 + 2) e.2 else true

def cStar (B : Table) : Bool :=
  res3.all fun i => (bkt B 0 i i).all fun e =>
    if e.1 + 1 ≤ 13 then
      (starM e.2).testBit 1 && sub (catM e.2 (starM e.2)) (starM e.2) && dom B 0 i i (e.1 + 1) (starM e.2)
    else true

def cCat (B : Table) : Bool :=
  res3.all fun i => res3.all fun k => res3.all fun j =>
    (bkt B 1 i k).all fun e1 => (bkt B 0 k j).all fun e2 =>
      if e1.1 + e2.1 ≤ 13 then dom B 1 i j (e1.1 + e2.1) (catM e1.2 e2.2) else true

def cAlt (B : Table) : Bool :=
  res3.all fun i => res3.all fun j =>
    (bkt B 2 i j).all fun e1 => (bkt B 1 i j).all fun e2 =>
      if e1.1 + e2.1 + 1 ≤ 13 then dom B 2 i j (e1.1 + e2.1 + 1) (e1.2 ||| e2.2) else true

def cNoHit (B : Table) : Bool :=
  (bkt B 2 0 0).all fun e => if e.1 ≤ 13 then !(sub target e.2) else true

def closed (B : Table) : Bool :=
  cAtoms B && cEps B && cUp B && cParen B && cStar B && cCat B && cAlt B && cNoHit B

end Bin3
