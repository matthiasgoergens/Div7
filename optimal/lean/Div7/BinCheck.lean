import Div7.BinGen

/-!
# A checker for the rules of `BinGen`, and an untrusted table builder

`check cf` is a Boolean function; `rules_of_check` proves that it implies
`Rules cf`.  `build n K tests` computes a configuration (typed factors of the
test words, split table, saturated table).  Nothing about `build` is proved:
its output is only ever used through `check`.
-/

namespace BinGen

open Div7 (Re Matches)
open Bin3 (digits digitVal binVal DW orBits sub splits mem_splits sub_imp)

/-! ## The checker -/

instance (n : Nat) (w : List Char) : Decidable (IsDivN n w) := by unfold IsDivN DW; infer_instance

def res (cf : Cfg) : List Nat := List.range cf.n

theorem mem_res {cf : Cfg} {i : Nat} (h : i < cf.n) : i ∈ res cf := List.mem_range.mpr h

def dom (cf : Cfg) (cls i j cost lang : Nat) : Bool :=
  (cf.B cls i j).any fun e => decide (e.1 ≤ cost) && sub lang e.2

theorem dom_spec {cf : Cfg} {cls i j cost lang : Nat} (h : dom cf cls i j cost lang = true) :
    Dom cf cls i j cost lang := by
  unfold dom at h
  rw [List.any_eq_true] at h
  obtain ⟨e, he, h⟩ := h
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  exact ⟨e, he, h.1, sub_imp h.2⟩

def cArith (cf : Cfg) : Bool :=
  decide (0 < cf.n) &&
  ((res cf).all fun a => (res cf).all fun b => [0, 1, 2].all fun d =>
    decide ((2 * a + d) % cf.n = (2 * b + d) % cf.n → a = b)) &&
  ((res cf).all fun a => decide ((2 * a) % cf.n ≠ (2 * a + 1) % cf.n))

def cSplit (cf : Cfg) : Bool :=
  (res cf).all fun i => (res cf).all fun j => (cf.F i j).all fun w => (splits w).all fun p =>
    decide (p.1 ∈ cf.F i (rs cf.n i p.1)) && decide (p.2 ∈ cf.F (rs cf.n i p.1) j) &&
      decide (((cf.F i (rs cf.n i p.1)).idxOf p.1, (cf.F (rs cf.n i p.1) j).idxOf p.2, (cf.F i j).idxOf w)
        ∈ cf.tri i (rs cf.n i p.1) j)

def cAtoms (cf : Cfg) : Bool :=
  (res cf).all fun i => digits.all fun d =>
    dom cf 0 i ((2 * i + digitVal d) % cf.n) 1 (bitOf (cf.F i ((2 * i + digitVal d) % cf.n)) [d])

def cEps (cf : Cfg) : Bool := (res cf).all fun i => dom cf 1 i i 0 (bitOf (cf.F i i) [])

def cUp01 (cf : Cfg) : Bool :=
  (res cf).all fun i => (res cf).all fun j => (cf.B 0 i j).all fun e => dom cf 1 i j e.1 e.2

def cUp12 (cf : Cfg) : Bool :=
  (res cf).all fun i => (res cf).all fun j => (cf.B 1 i j).all fun e => dom cf 2 i j e.1 e.2

def cParen (cf : Cfg) : Bool :=
  (res cf).all fun i => (res cf).all fun j => (cf.B 2 i j).all fun e =>
    if e.1 + 2 ≤ cf.K then dom cf 0 i j (e.1 + 2) e.2 else true

def cStar (cf : Cfg) : Bool :=
  (res cf).all fun i => (cf.B 0 i i).all fun e =>
    if e.1 + 1 ≤ cf.K then
      sub (bitOf (cf.F i i) []) (starM cf i e.2) &&
      sub (catM cf i i i e.2 (starM cf i e.2)) (starM cf i e.2) &&
      dom cf 0 i i (e.1 + 1) (starM cf i e.2)
    else true

def cCat (cf : Cfg) : Bool :=
  (res cf).all fun i => (res cf).all fun k => (res cf).all fun j =>
    (cf.B 1 i k).all fun e1 => (cf.B 0 k j).all fun e2 =>
      if e1.1 + e2.1 ≤ cf.K then dom cf 1 i j (e1.1 + e2.1) (catM cf i k j e1.2 e2.2) else true

def cAlt (cf : Cfg) : Bool :=
  (res cf).all fun i => (res cf).all fun j =>
    (cf.B 2 i j).all fun e1 => (cf.B 1 i j).all fun e2 =>
      if e1.1 + e2.1 + 1 ≤ cf.K then dom cf 2 i j (e1.1 + e2.1 + 1) (e1.2 ||| e2.2) else true

def cTarget (cf : Cfg) : Bool :=
  cf.target.all fun t => decide (t ∈ cf.F 0 0) && decide (IsDivN cf.n t)

def cNoHit (cf : Cfg) : Bool :=
  (cf.B 2 0 0).all fun e =>
    if e.1 ≤ cf.K then cf.target.any fun t => !(e.2.testBit ((cf.F 0 0).idxOf t)) else true

def check (cf : Cfg) : Bool :=
  cArith cf && cSplit cf && cAtoms cf && cEps cf && cUp01 cf && cUp12 cf && cParen cf && cStar cf &&
    cCat cf && cAlt cf && cTarget cf && cNoHit cf

variable {cf : Cfg}

theorem arith_spec (h : cArith cf = true) :
    0 < cf.n ∧
    (∀ a b d, a < cf.n → b < cf.n → d < 3 → (2 * a + d) % cf.n = (2 * b + d) % cf.n → a = b) ∧
    (∀ a, a < cf.n → (2 * a) % cf.n ≠ (2 * a + 1) % cf.n) := by
  simp only [cArith, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at h
  obtain ⟨⟨h1, h2⟩, h3⟩ := h
  refine ⟨h1, ?_, fun a ha => h3 a (mem_res ha)⟩
  intro a b d ha hb hd
  exact h2 a (mem_res ha) b (mem_res hb) d (by simp; omega)

theorem split_spec (h : cSplit cf = true) :
    ∀ i j k, i < cf.n → j < cf.n → k < cf.n → ∀ u v, u ++ v ∈ cf.F i j → rs cf.n i u = k →
    u ∈ cf.F i k ∧ v ∈ cf.F k j ∧
      ((cf.F i k).idxOf u, (cf.F k j).idxOf v, (cf.F i j).idxOf (u ++ v)) ∈ cf.tri i k j := by
  intro i j k hi hj _ u v huv hmid
  simp only [cSplit, List.all_eq_true] at h
  have := h i (mem_res hi) j (mem_res hj) (u ++ v) huv (u, v) (mem_splits u v)
  simp only [hmid, Bool.and_eq_true, decide_eq_true_eq] at this
  exact ⟨this.1.1, this.1.2, this.2⟩

theorem atoms_spec (h : cAtoms cf = true) : ∀ i d, i < cf.n → d ∈ digits →
    Dom cf 0 i ((2 * i + digitVal d) % cf.n) 1 (bitOf (cf.F i ((2 * i + digitVal d) % cf.n)) [d]) := by
  intro i d hi hd
  simp only [cAtoms, List.all_eq_true] at h
  exact dom_spec (h i (mem_res hi) d hd)

theorem eps_spec (h : cEps cf = true) : ∀ i, i < cf.n → Dom cf 1 i i 0 (bitOf (cf.F i i) []) := by
  intro i hi
  simp only [cEps, List.all_eq_true] at h
  exact dom_spec (h i (mem_res hi))

theorem up01_spec (h : cUp01 cf = true) :
    ∀ i j, i < cf.n → j < cf.n → ∀ e ∈ cf.B 0 i j, Dom cf 1 i j e.1 e.2 := by
  intro i j hi hj e he
  simp only [cUp01, List.all_eq_true] at h
  exact dom_spec (h i (mem_res hi) j (mem_res hj) e he)

theorem up12_spec (h : cUp12 cf = true) :
    ∀ i j, i < cf.n → j < cf.n → ∀ e ∈ cf.B 1 i j, Dom cf 2 i j e.1 e.2 := by
  intro i j hi hj e he
  simp only [cUp12, List.all_eq_true] at h
  exact dom_spec (h i (mem_res hi) j (mem_res hj) e he)

theorem paren_spec (h : cParen cf = true) :
    ∀ i j, i < cf.n → j < cf.n → ∀ e ∈ cf.B 2 i j, e.1 + 2 ≤ cf.K → Dom cf 0 i j (e.1 + 2) e.2 := by
  intro i j hi hj e he hc
  simp only [cParen, List.all_eq_true] at h
  have := h i (mem_res hi) j (mem_res hj) e he
  simp only [hc, if_true] at this
  exact dom_spec this

theorem star_spec (h : cStar cf = true) : ∀ i, i < cf.n → ∀ e ∈ cf.B 0 i i, e.1 + 1 ≤ cf.K →
    sub (bitOf (cf.F i i) []) (starM cf i e.2) = true ∧
    sub (catM cf i i i e.2 (starM cf i e.2)) (starM cf i e.2) = true ∧
    Dom cf 0 i i (e.1 + 1) (starM cf i e.2) := by
  intro i hi e he hc
  simp only [cStar, List.all_eq_true] at h
  have := h i (mem_res hi) e he
  simp only [hc, if_true, Bool.and_eq_true] at this
  exact ⟨this.1.1, this.1.2, dom_spec this.2⟩

theorem cat_spec (h : cCat cf = true) :
    ∀ i k j, i < cf.n → k < cf.n → j < cf.n → ∀ e1 ∈ cf.B 1 i k, ∀ e2 ∈ cf.B 0 k j,
    e1.1 + e2.1 ≤ cf.K → Dom cf 1 i j (e1.1 + e2.1) (catM cf i k j e1.2 e2.2) := by
  intro i k j hi hk hj e1 h1 e2 h2 hc
  simp only [cCat, List.all_eq_true] at h
  have := h i (mem_res hi) k (mem_res hk) j (mem_res hj) e1 h1 e2 h2
  simp only [hc, if_true] at this
  exact dom_spec this

theorem alt_spec (h : cAlt cf = true) :
    ∀ i j, i < cf.n → j < cf.n → ∀ e1 ∈ cf.B 2 i j, ∀ e2 ∈ cf.B 1 i j,
    e1.1 + e2.1 + 1 ≤ cf.K → Dom cf 2 i j (e1.1 + e2.1 + 1) (e1.2 ||| e2.2) := by
  intro i j hi hj e1 h1 e2 h2 hc
  simp only [cAlt, List.all_eq_true] at h
  have := h i (mem_res hi) j (mem_res hj) e1 h1 e2 h2
  simp only [hc, if_true] at this
  exact dom_spec this

theorem target_spec (h : cTarget cf = true) : ∀ t ∈ cf.target, t ∈ cf.F 0 0 ∧ IsDivN cf.n t := by
  intro t ht
  simp only [cTarget, List.all_eq_true, Bool.and_eq_true, decide_eq_true_eq] at h
  exact h t ht

theorem nohit_spec (h : cNoHit cf = true) :
    ∀ e ∈ cf.B 2 0 0, e.1 ≤ cf.K → ∃ t ∈ cf.target, e.2.testBit ((cf.F 0 0).idxOf t) = false := by
  intro e he hc
  simp only [cNoHit, List.all_eq_true] at h
  have := h e he
  simp only [hc, if_true, List.any_eq_true] at this
  obtain ⟨t, ht, hb⟩ := this
  exact ⟨t, ht, by simpa using hb⟩

theorem rules_of_check (h : check cf = true) : Rules cf := by
  simp only [check, Bool.and_eq_true] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨h1, h2⟩, h3⟩, h4⟩, h5⟩, h6⟩, h7⟩, h8⟩, h9⟩, h10⟩, h11⟩, h12⟩ := h
  obtain ⟨a1, a2, a3⟩ := arith_spec h1
  exact {
    hn := a1, inj := a2, distinct := a3
    split := split_spec h2
    atom := atoms_spec h3
    eps := eps_spec h4
    up01 := up01_spec h5
    up12 := up12_spec h6
    paren := paren_spec h7
    star := star_spec h8
    cat := cat_spec h9
    alt := alt_spec h10
    target_ok := target_spec h11
    nohit := nohit_spec h12 }

/-- What `native_decide` has to establish for a concrete configuration. -/
theorem lower_of_check (h : check cf = true) (s : String)
    (hs : ∀ w, Bin3.GrepX s w ↔ IsDivN cf.n w) : cf.K + 1 ≤ s.length :=
  lower (rules_of_check h) s hs

/-! ## Untrusted construction of a configuration -/

abbrev Table := Array (List (Nat × Nat))

def typedFactors (n : Nat) (tests : List (List Char)) : Array (List (List Char)) := Id.run do
  let mut A : Array (List (List Char)) := Array.replicate (n * n) []
  for t in tests do
    for a in List.range (t.length + 1) do
      for len in List.range (t.length + 1 - a) do
        let u := (t.drop a).take len
        let i := rs n 0 (t.take a)
        let key := i * n + rs n i u
        if !((A.getD key []).contains u) then
          A := A.modify key fun l => l ++ [u]
  return A

def mkTri (n : Nat) (Fa : Array (List (List Char))) : Array (List (Nat × Nat × Nat)) := Id.run do
  let F := fun i j => Fa.getD (i * n + j) []
  let mut T : Array (List (Nat × Nat × Nat)) := Array.replicate (n * n * n) []
  for i in List.range n do
    for j in List.range n do
      for w in F i j do
        for p in splits w do
          let k := rs n i p.1
          T := T.modify ((i * n + k) * n + j) fun l =>
            ((F i k).idxOf p.1, (F k j).idxOf p.2, (F i j).idxOf w) :: l
  return T

def mkCfg (n K : Nat) (tests : List (List Char)) (Fa : Array (List (List Char)))
    (tria : Array (List (Nat × Nat × Nat))) (table : Table) : Cfg where
  n := n
  K := K
  F := fun i j => Fa.getD (i * n + j) []
  tri := fun i k j => tria.getD ((i * n + k) * n + j) []
  target := tests
  B := fun cls i j => table.getD ((cls * n + i) * n + j) []

structure St where
  cum : Table                      -- all entries, keyed by (cls, i, j)
  lv : Array (Array (List Nat))    -- lv[cost][key]: masks of exactly that cost

def insert1 (n : Nat) (s : St) (cls i j cost lang : Nat) : St :=
  let key := (cls * n + i) * n + j
  if (s.cum.getD key []).any (fun e => decide (e.1 ≤ cost) && sub lang e.2) then s
  else
    { cum := s.cum.modify key fun l => (cost, lang) :: l.filter fun e => !(e.1 == cost && sub e.2 lang)
      lv := s.lv.modify cost fun t => t.modify key fun l => lang :: l.filter fun m => !(sub m lang) }

def insert (n : Nat) (s : St) (cls i j cost lang : Nat) : St :=
  (List.range' cls (3 - cls)).foldl (fun s c => insert1 n s c i j cost lang) s

def level (cf : Cfg) (s : St) (L : Nat) : St := Id.run do
  let n := cf.n
  let get := fun (s : St) (cost cls i j : Nat) => (s.lv.getD cost #[]).getD ((cls * n + i) * n + j) []
  let mut s := s
  if L == 0 then
    for i in List.range n do
      s := insert n s 1 i i 0 (bitOf (cf.F i i) [])
  if L == 1 then
    for i in List.range n do
      for d in digits do
        let j := (2 * i + digitVal d) % n
        s := insert n s 0 i j 1 (bitOf (cf.F i j) [d])
  if L ≥ 2 then
    for i in List.range n do
      for j in List.range n do
        for m in get s (L - 2) 2 i j do
          s := insert n s 0 i j L m
  if L ≥ 1 then
    for i in List.range n do
      for m in get s (L - 1) 0 i i do
        s := insert n s 0 i i L (starM cf i m)
  for a in List.range L do
    if a ≥ 1 then
      for i in List.range n do
        for k in List.range n do
          let xs := get s a 1 i k
          if !xs.isEmpty then
            for j in List.range n do
              let ys := get s (L - a) 0 k j
              for x in xs do
                for y in ys do
                  s := insert n s 1 i j L (catM cf i k j x y)
  for a in List.range L do
    for i in List.range n do
      for j in List.range n do
        let xs := get s a 2 i j
        let ys := get s (L - 1 - a) 1 i j
        for x in xs do
          for y in ys do
            s := insert n s 2 i j L (x ||| y)
  return s

def build (n K : Nat) (tests : List (List Char)) : Cfg :=
  let Fa := typedFactors n tests
  let tria := mkTri n Fa
  let base := mkCfg n K tests Fa tria #[]
  let s0 : St := { cum := Array.replicate (3 * n * n) [], lv := Array.replicate (K + 1) (Array.replicate (3 * n * n) []) }
  let s := (List.range (K + 1)).foldl (level base) s0
  mkCfg n K tests Fa tria s.cum

end BinGen
