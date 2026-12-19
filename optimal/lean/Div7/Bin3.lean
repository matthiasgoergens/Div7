import Div7.Bin3Search
import Div7.Lower

/-!
# `(0|1(01*0)*1)+` is a shortest pattern for binary multiples of 3

* `bin3_lower`: every pattern that `grep -x -E` matches exactly against the
  binary multiples of 3 has at least 14 characters.
* `bin3_correct`: the 14-character pattern `(0|1(01*0)*1)+` is such a pattern.

The lower bound is a brute-force search with proved shortcuts.  The shortcuts
are: typing (a subexpression in a rectangle of contexts has an entry and an
exit residue), dominance (only the cheapest entries with maximal languages are
kept) and truncation (languages are cut off at length `M`).  The search itself
is untrusted; the checker `closed` of `Bin3Search.lean` is run by
`native_decide`, and this file proves that a closed table simulates every
pattern of at most 13 characters.
-/

namespace Bin3

open Div7 (Re Matches matches_set_iff matches_eps_iff matches_cat_iff matches_alt_iff
  star_append star_single star_split star_sub star_dec plus_sub plus_dec star_cons_inv)

/-! ## Residues -/

def fstep (n : Nat) (c : Char) : Nat := 2 * n + digitVal c

def rs (q : Nat) (w : List Char) : Nat := (w.foldl fstep q) % 3

theorem foldl_mod (w : List Char) (n : Nat) : (w.foldl fstep n) % 3 = (w.foldl fstep (n % 3)) % 3 := by
  induction w generalizing n with
  | nil => simp
  | cons c w ih =>
    simp only [List.foldl]
    rw [ih, ih (fstep (n % 3) c)]
    unfold fstep
    congr 2
    omega

theorem rs_lt (q : Nat) (w : List Char) : rs q w < 3 := Nat.mod_lt _ (by decide)

theorem rs_nil (q : Nat) : rs q [] = q % 3 := rfl

theorem rs_append (q : Nat) (u v : List Char) : rs q (u ++ v) = rs (rs q u) v := by
  simp only [rs, List.foldl_append]
  exact foldl_mod v _

theorem rs_inj : ∀ (w : List Char) (q q' : Nat), rs q w = rs q' w → q % 3 = q' % 3 := by
  intro w
  induction w with
  | nil => intro q q' h; simpa [rs] using h
  | cons c w ih =>
    intro q q' h
    have h' : rs (fstep q c) w = rs (fstep q' c) w := h
    have := ih _ _ h'
    unfold fstep at this
    omega

theorem isDiv3_rs {w : List Char} (h : IsDiv3 w) : rs 0 w = 0 := h.2.2

/-! ## Rectangles of contexts and their types -/

abbrev Lang := List Char → Prop

def Sound (r : Re) (X Y : Lang) : Prop :=
  ∀ x, X x → ∀ w, Matches r w → ∀ y, Y y → IsDiv3 (x ++ w ++ y)

/-- `X × Y` is non-empty, every left context reaches residue `a`, every right
context leads from residue `b` to 0. -/
structure TY (X Y : Lang) (a b : Nat) : Prop where
  ha : a < 3
  hb : b < 3
  x0 : ∃ x, X x
  y0 : ∃ y, Y y
  hx : ∀ x, X x → rs 0 x = a
  hy : ∀ y, Y y → rs b y = 0

def DW (w : List Char) : Prop := ∀ c ∈ w, c ∈ digits

theorem word_ty {r : Re} {X Y : Lang} {a b : Nat} (hs : Sound r X Y) (ht : TY X Y a b)
    {w : List Char} (hw : Matches r w) : rs a w = b ∧ DW w := by
  obtain ⟨x, hx⟩ := ht.x0
  obtain ⟨y, hy⟩ := ht.y0
  have hd := hs x hx w hw y hy
  have h1 := isDiv3_rs hd
  rw [rs_append, rs_append, ht.hx x hx] at h1
  have h2 := ht.hy y hy
  have := rs_inj _ _ _ (h1.trans h2.symm)
  have l1 := rs_lt a w
  have l2 := ht.hb
  refine ⟨by omega, ?_⟩
  intro c hc
  exact hd.2.1 c (by simp [hc])

theorem loop_ty {r : Re} {X Y : Lang} {a b : Nat} (hs : Sound r X Y) (ht : TY X Y a b)
    (hn : Matches r []) : a = b := by
  have := (word_ty hs ht hn).1
  rw [rs_nil] at this
  have := ht.ha
  omega

def CtxR (s : Re) (Y : Lang) : Lang := fun z => ∃ v y, Matches s v ∧ Y y ∧ z = v ++ y
def CtxL (X : Lang) (r : Re) : Lang := fun z => ∃ x u, X x ∧ Matches r u ∧ z = x ++ u

theorem sound_cat_left {r s : Re} {X Y : Lang} (h : Sound (.cat r s) X Y) : Sound r X (CtxR s Y) := by
  intro x hx u hu z hz
  obtain ⟨v, y, hv, hy, rfl⟩ := hz
  have := h x hx (u ++ v) (.cat hu hv) y hy
  simpa [List.append_assoc] using this

theorem sound_cat_right {r s : Re} {X Y : Lang} (h : Sound (.cat r s) X Y) : Sound s (CtxL X r) Y := by
  intro z hz v hv y hy
  obtain ⟨x, u, hx, hu, rfl⟩ := hz
  have := h x hx (u ++ v) (.cat hu hv) y hy
  simpa [List.append_assoc] using this

/-- The junction residue of a concatenation. -/
theorem cat_ty {r s : Re} {X Y : Lang} {a b : Nat} (hs : Sound (.cat r s) X Y) (ht : TY X Y a b)
    (hr : ∃ u, Matches r u) (hs' : ∃ v, Matches s v) :
    ∃ c, TY X (CtxR s Y) a c ∧ TY (CtxL X r) Y c b := by
  obtain ⟨u0, hu0⟩ := hr
  obtain ⟨v0, hv0⟩ := hs'
  obtain ⟨x0, hx0⟩ := ht.x0
  obtain ⟨y0, hy0⟩ := ht.y0
  have key : ∀ u, Matches r u → ∀ v, Matches s v → ∀ y, Y y → rs (rs a u) (v ++ y) = 0 := by
    intro u hu v hv y hy
    have := isDiv3_rs (hs x0 hx0 (u ++ v) (.cat hu hv) y hy)
    rw [List.append_assoc, List.append_assoc, rs_append, rs_append, ht.hx x0 hx0] at this
    exact this
  refine ⟨rs a u0, ⟨ht.ha, rs_lt _ _, ht.x0, ⟨v0 ++ y0, v0, y0, hv0, hy0, rfl⟩, ht.hx, ?_⟩,
    ⟨rs_lt _ _, ht.hb, ⟨x0 ++ u0, x0, u0, hx0, hu0, rfl⟩, ht.y0, ?_, ht.hy⟩⟩
  · intro z hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz
    exact key u0 hu0 v hv y hy
  · intro z hz
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    rw [rs_append, ht.hx x hx]
    have := rs_inj _ _ _ ((key u hu v0 hv0 y0 hy0).trans (key u0 hu0 v0 hv0 y0 hy0).symm)
    have l1 := rs_lt a u
    have l2 := rs_lt a u0
    omega

def CtxSL (X : Lang) (r : Re) : Lang := fun z => ∃ x u, X x ∧ Matches (.star r) u ∧ z = x ++ u
def CtxSR (r : Re) (Y : Lang) : Lang := fun z => ∃ v y, Matches (.star r) v ∧ Y y ∧ z = v ++ y

/-- The body of a star or plus, in its rectangle, is a loop at `a`. -/
theorem body_ty {r R : Re} {X Y : Lang} {a : Nat}
    (hsub : ∀ u w v, Matches (.star r) u → Matches r w → Matches (.star r) v → Matches R (u ++ w ++ v))
    (hstar : ∀ u, Matches (.star r) u → rs a u = a)
    (hs : Sound R X Y) (ht : TY X Y a a) :
    Sound r (CtxSL X r) (CtxSR r Y) ∧ TY (CtxSL X r) (CtxSR r Y) a a := by
  obtain ⟨x0, hx0⟩ := ht.x0
  obtain ⟨y0, hy0⟩ := ht.y0
  refine ⟨?_, ht.ha, ht.ha, ⟨x0 ++ [], x0, [], hx0, .starNil, rfl⟩, ⟨[] ++ y0, [], y0, .starNil, hy0, rfl⟩, ?_, ?_⟩
  · intro z hz w hw z' hz'
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz'
    have := hs x hx (u ++ w ++ v) (hsub u w v hu hw hv) y hy
    simpa [List.append_assoc] using this
  · intro z hz
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    rw [rs_append, ht.hx x hx, hstar u hu]
  · intro z hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz
    rw [rs_append, hstar v hv, ht.hy y hy]

/-! ## Bit masks -/

theorem testBit_foldl_or (ks : List Nat) (acc i : Nat) :
    (ks.foldl (fun acc k => acc ||| 2 ^ k) acc).testBit i = (acc.testBit i || decide (i ∈ ks)) := by
  induction ks generalizing acc with
  | nil => simp
  | cons k t ih =>
    simp only [List.foldl]
    rw [ih, Nat.testBit_or, Nat.testBit_two_pow]
    by_cases h1 : i = k
    · subst h1; simp
    · have h1' : ¬ k = i := fun h => h1 h.symm
      simp [h1, h1']

theorem testBit_orBits (ks : List Nat) (i : Nat) : (orBits ks).testBit i = true ↔ i ∈ ks := by
  unfold orBits
  rw [testBit_foldl_or]
  simp

theorem sub_imp {a b : Nat} (h : sub a b = true) (k : Nat) (hk : a.testBit k = true) : b.testBit k = true := by
  have e : a &&& b = a := by simpa [sub] using h
  rw [← e, Nat.testBit_and] at hk
  simp at hk
  exact hk.2

theorem sub_of {a b : Nat} (h : ∀ k, a.testBit k = true → b.testBit k = true) : sub a b = true := by
  have e : a &&& b = a := by
    apply Nat.eq_of_testBit_eq
    intro i
    rw [Nat.testBit_and]
    cases ha : a.testBit i with
    | false => simp
    | true => simp [h i ha]
  simp [sub, e]

theorem mem_wordsOfLen : ∀ w : List Char, DW w → w ∈ wordsOfLen w.length := by
  intro w
  induction w with
  | nil => intro _; simp [wordsOfLen]
  | cons c w ih =>
    intro h
    have hc : c ∈ digits := h c (by simp)
    have hw : DW w := fun d hd => h d (by simp [hd])
    simp only [List.length_cons, wordsOfLen, List.mem_flatMap]
    refine ⟨w, ih hw, ?_⟩
    simp only [digits, List.mem_cons, List.not_mem_nil, or_false] at hc
    rcases hc with rfl | rfl <;> simp

theorem mem_allWords {w : List Char} {m : Nat} (h : DW w) (hl : w.length ≤ m) : w ∈ allWords m := by
  unfold allWords
  rw [List.mem_flatMap]
  exact ⟨w.length, by simp; omega, mem_wordsOfLen w h⟩

theorem mem_splits (u v : List Char) : (u, v) ∈ splits (u ++ v) := by
  unfold splits
  rw [List.mem_map]
  refine ⟨u.length, by rw [List.mem_range, List.length_append]; omega, ?_⟩
  simp

theorem catM_spec {x y : Nat} {u v : List Char} (hu : x.testBit (code u) = true) (hv : y.testBit (code v) = true)
    (hd : DW (u ++ v)) (hl : (u ++ v).length ≤ M) : (catM x y).testBit (code (u ++ v)) = true := by
  unfold catM
  rw [testBit_orBits, List.mem_map]
  refine ⟨(code (u ++ v), (splits (u ++ v)).map fun p => (code p.1, code p.2)), ?_, rfl⟩
  rw [List.mem_filter]
  constructor
  · unfold splitTable
    rw [List.mem_map]
    exact ⟨u ++ v, mem_allWords hd hl, rfl⟩
  · rw [List.any_eq_true]
    refine ⟨(code u, code v), ?_, by simp [hu, hv]⟩
    rw [List.mem_map]
    exact ⟨(u, v), mem_splits u v, rfl⟩

/-! ## What the checker guarantees -/

theorem table_closed : closed table = true := by native_decide

theorem mem_res3 {i : Nat} (h : i < 3) : i ∈ res3 := by
  simp only [res3, List.mem_cons, List.not_mem_nil, or_false]; omega

theorem closed_parts : cAtoms table = true ∧ cEps table = true ∧ cUp table = true ∧ cParen table = true ∧
    cStar table = true ∧ cCat table = true ∧ cAlt table = true ∧ cNoHit table = true := by
  have := table_closed
  simp only [closed, Bool.and_eq_true] at this
  obtain ⟨⟨⟨⟨⟨⟨⟨h1, h2⟩, h3⟩, h4⟩, h5⟩, h6⟩, h7⟩, h8⟩ := this
  exact ⟨h1, h2, h3, h4, h5, h6, h7, h8⟩

/-- An entry of the given bucket that costs at most `cost` and contains `lang`. -/
def Dom (cls i j cost lang : Nat) : Prop :=
  ∃ e ∈ bkt table cls i j, e.1 ≤ cost ∧ ∀ k, lang.testBit k = true → e.2.testBit k = true

theorem dom_spec {cls i j cost lang : Nat} (h : dom table cls i j cost lang = true) : Dom cls i j cost lang := by
  unfold dom at h
  rw [List.any_eq_true] at h
  obtain ⟨e, he, h⟩ := h
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  exact ⟨e, he, h.1, sub_imp h.2⟩

theorem rule_atom {i : Nat} (hi : i < 3) {d : Char} (hd : d ∈ digits) :
    Dom 0 i (delta i d) 1 (2 ^ code [d]) := by
  have h := closed_parts.1
  unfold cAtoms at h
  rw [List.all_eq_true] at h
  have h := h i (mem_res3 hi)
  rw [List.all_eq_true] at h
  exact dom_spec (h d hd)

theorem rule_eps {i : Nat} (hi : i < 3) : Dom 1 i i 0 2 := by
  have h := closed_parts.2.1
  unfold cEps at h
  rw [List.all_eq_true] at h
  exact dom_spec (h i (mem_res3 hi))

theorem rule_up {i j : Nat} (hi : i < 3) (hj : j < 3) :
    (∀ e ∈ bkt table 0 i j, Dom 1 i j e.1 e.2) ∧ (∀ e ∈ bkt table 1 i j, Dom 2 i j e.1 e.2) := by
  have h := closed_parts.2.2.1
  unfold cUp at h
  rw [List.all_eq_true] at h
  have h := h i (mem_res3 hi)
  rw [List.all_eq_true] at h
  have h := h j (mem_res3 hj)
  rw [Bool.and_eq_true, List.all_eq_true, List.all_eq_true] at h
  exact ⟨fun e he => dom_spec (h.1 e he), fun e he => dom_spec (h.2 e he)⟩

theorem rule_paren {i j : Nat} (hi : i < 3) (hj : j < 3) {e : Nat × Nat} (he : e ∈ bkt table 2 i j)
    (hc : e.1 + 2 ≤ 13) : Dom 0 i j (e.1 + 2) e.2 := by
  have h := closed_parts.2.2.2.1
  unfold cParen at h
  rw [List.all_eq_true] at h
  have h := h i (mem_res3 hi)
  rw [List.all_eq_true] at h
  have h := h j (mem_res3 hj)
  rw [List.all_eq_true] at h
  have h := h e he
  simp only [hc, if_true] at h
  exact dom_spec h

theorem rule_star {i : Nat} (hi : i < 3) {e : Nat × Nat} (he : e ∈ bkt table 0 i i) (hc : e.1 + 1 ≤ 13) :
    (starM e.2).testBit 1 = true ∧ sub (catM e.2 (starM e.2)) (starM e.2) = true ∧
      Dom 0 i i (e.1 + 1) (starM e.2) := by
  have h := closed_parts.2.2.2.2.1
  unfold cStar at h
  rw [List.all_eq_true] at h
  have h := h i (mem_res3 hi)
  rw [List.all_eq_true] at h
  have h := h e he
  simp only [hc, if_true, Bool.and_eq_true] at h
  exact ⟨h.1.1, h.1.2, dom_spec h.2⟩

theorem rule_cat {i k j : Nat} (hi : i < 3) (hk : k < 3) (hj : j < 3) {e1 e2 : Nat × Nat}
    (h1 : e1 ∈ bkt table 1 i k) (h2 : e2 ∈ bkt table 0 k j) (hc : e1.1 + e2.1 ≤ 13) :
    Dom 1 i j (e1.1 + e2.1) (catM e1.2 e2.2) := by
  have h := closed_parts.2.2.2.2.2.1
  unfold cCat at h
  rw [List.all_eq_true] at h
  have h := h i (mem_res3 hi)
  rw [List.all_eq_true] at h
  have h := h k (mem_res3 hk)
  rw [List.all_eq_true] at h
  have h := h j (mem_res3 hj)
  rw [List.all_eq_true] at h
  have h := h e1 h1
  rw [List.all_eq_true] at h
  have h := h e2 h2
  simp only [hc, if_true] at h
  exact dom_spec h

theorem rule_alt {i j : Nat} (hi : i < 3) (hj : j < 3) {e1 e2 : Nat × Nat}
    (h1 : e1 ∈ bkt table 2 i j) (h2 : e2 ∈ bkt table 1 i j) (hc : e1.1 + e2.1 + 1 ≤ 13) :
    Dom 2 i j (e1.1 + e2.1 + 1) (e1.2 ||| e2.2) := by
  have h := closed_parts.2.2.2.2.2.2.1
  unfold cAlt at h
  rw [List.all_eq_true] at h
  have h := h i (mem_res3 hi)
  rw [List.all_eq_true] at h
  have h := h j (mem_res3 hj)
  rw [List.all_eq_true] at h
  have h := h e1 h1
  rw [List.all_eq_true] at h
  have h := h e2 h2
  simp only [hc, if_true] at h
  exact dom_spec h

theorem rule_nohit {e : Nat × Nat} (he : e ∈ bkt table 2 0 0) (hc : e.1 ≤ 13) : sub target e.2 = false := by
  have h := closed_parts.2.2.2.2.2.2.2
  unfold cNoHit at h
  rw [List.all_eq_true] at h
  have h := h e he
  simp only [hc, if_true] at h
  simpa using h

/-! ## Simulation: every subexpression is dominated by a table entry -/

/-- In every typed rectangle, some table entry of class `cls` and of the same
type costs at most `k` and contains all words of `r` of length at most `M`. -/
def Sim (cls : Nat) (r : Re) (k : Nat) : Prop :=
  ∀ X Y a b, Sound r X Y → TY X Y a b → k ≤ 13 →
    ∃ e ∈ bkt table cls a b, e.1 ≤ k ∧ ∀ w, Matches r w → w.length ≤ M → e.2.testBit (code w) = true

def NEL (r : Re) : Prop := ∃ w, Matches r w

theorem sim_mono {cls : Nat} {r : Re} {k k' : Nat} (h : Sim cls r k) (hk : k ≤ k') : Sim cls r k' := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht (by omega)
  exact ⟨e, he, by omega, hl⟩

theorem sim_up01 {r : Re} {k : Nat} (h : Sim 0 r k) : Sim 1 r k := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht hc
  obtain ⟨e', he', hcost', hl'⟩ := (rule_up ht.ha ht.hb).1 e he
  exact ⟨e', he', by omega, fun w hw hlen => hl' _ (hl w hw hlen)⟩

theorem sim_up12 {r : Re} {k : Nat} (h : Sim 1 r k) : Sim 2 r k := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht hc
  obtain ⟨e', he', hcost', hl'⟩ := (rule_up ht.ha ht.hb).2 e he
  exact ⟨e', he', by omega, fun w hw hlen => hl' _ (hl w hw hlen)⟩

theorem sim_paren {r : Re} {k : Nat} (h : Sim 2 r k) : Sim 0 r (k + 2) := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht (by omega)
  obtain ⟨e', he', hcost', hl'⟩ := rule_paren ht.ha ht.hb he (by omega)
  exact ⟨e', he', by omega, fun w hw hlen => hl' _ (hl w hw hlen)⟩

theorem digit_cases {c : Char} (h : c ∈ digits) : c = '0' ∨ c = '1' := by
  simpa [digits] using h

theorem dv0 : digitVal '0' = 0 := by decide
theorem dv1 : digitVal '1' = 1 := by decide

theorem sim_set {S : List Char} (hS : S ≠ []) {k : Nat} (hk : 1 ≤ k) : Sim 0 (.set S) k := by
  intro X Y a b hs ht hc
  obtain ⟨c0, hc0⟩ := List.exists_mem_of_ne_nil S hS
  have t0 := word_ty hs ht (Matches.set hc0)
  have hd0 : c0 ∈ digits := t0.2 c0 (by simp)
  have hb : delta a c0 = b := by
    have := t0.1
    simpa [rs, fstep, delta] using this
  obtain ⟨e, he, hcost, hl⟩ := rule_atom ht.ha hd0
  rw [hb] at he
  refine ⟨e, he, by omega, ?_⟩
  intro w hw _
  obtain ⟨c, rfl, hcS⟩ := matches_set_iff.mp hw
  have t := word_ty hs ht (Matches.set hcS)
  have hd : c ∈ digits := t.2 c (by simp)
  have hcc : c = c0 := by
    have e1 : (2 * a + digitVal c) % 3 = b := by simpa [rs, fstep] using t.1
    have e2 : (2 * a + digitVal c0) % 3 = b := by simpa [rs, fstep] using t0.1
    rcases digit_cases hd with rfl | rfl <;> rcases digit_cases hd0 with rfl | rfl
    · rfl
    · simp only [dv0, dv1] at e1 e2; omega
    · simp only [dv0, dv1] at e1 e2; omega
    · rfl
  subst hcc
  apply hl
  rw [Nat.testBit_two_pow]
  simp

theorem sim_eps : Sim 1 .eps 0 := by
  intro X Y a b hs ht _
  have hab : a = b := loop_ty hs ht .eps
  subst hab
  obtain ⟨e, he, hcost, hl⟩ := rule_eps ht.ha
  refine ⟨e, he, hcost, ?_⟩
  intro w hw _
  have := matches_eps_iff.mp hw
  subst this
  exact hl 1 (by decide)

theorem sim_cat {r s : Re} {k1 k2 : Nat} (hr : Sim 1 r k1) (hs : Sim 0 s k2) (nr : NEL r) (ns : NEL s) :
    Sim 1 (.cat r s) (k1 + k2) := by
  intro X Y a b hsound ht hc
  obtain ⟨c, t1, t2⟩ := cat_ty hsound ht nr ns
  have s1 := sound_cat_left hsound
  have s2 := sound_cat_right hsound
  obtain ⟨e1, he1, hc1, hl1⟩ := hr X _ a c s1 t1 (by omega)
  obtain ⟨e2, he2, hc2, hl2⟩ := hs _ Y c b s2 t2 (by omega)
  obtain ⟨e, he, hcost, hl⟩ := rule_cat ht.ha t1.hb ht.hb he1 he2 (by omega)
  refine ⟨e, he, by omega, ?_⟩
  intro w hw hlen
  obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
  have hlu : u.length ≤ M := by simp at hlen; omega
  have hlv : v.length ≤ M := by simp at hlen; omega
  exact hl _ (catM_spec (hl1 u hu hlu) (hl2 v hv hlv) (word_ty hsound ht hw).2 hlen)

theorem sim_alt {r s : Re} {k1 k2 : Nat} (hr : Sim 2 r k1) (hs : Sim 1 s k2) :
    Sim 2 (.alt r s) (k1 + k2 + 1) := by
  intro X Y a b hsound ht hc
  have s1 : Sound r X Y := fun x hx w hw y hy => hsound x hx w (.altL hw) y hy
  have s2 : Sound s X Y := fun x hx w hw y hy => hsound x hx w (.altR hw) y hy
  obtain ⟨e1, he1, hc1, hl1⟩ := hr X Y a b s1 ht (by omega)
  obtain ⟨e2, he2, hc2, hl2⟩ := hs X Y a b s2 ht (by omega)
  obtain ⟨e, he, hcost, hl⟩ := rule_alt ht.ha ht.hb he1 he2 (by omega)
  refine ⟨e, he, by omega, ?_⟩
  intro w hw hlen
  apply hl
  rw [Nat.testBit_or]
  rcases matches_alt_iff.mp hw with h | h
  · simp [hl1 w h hlen]
  · simp [hl2 w h hlen]

/-- Words of a star, cut off at `M`, lie in any closed candidate. -/
theorem star_mem {r : Re} {x S : Nat}
    (hx : ∀ w, Matches r w → w.length ≤ M → x.testBit (code w) = true)
    (h1 : S.testBit 1 = true) (h2 : sub (catM x S) S = true) :
    ∀ {q : Re} {w : List Char}, Matches q w → q = .star r → DW w → w.length ≤ M → S.testBit (code w) = true := by
  intro q w h
  induction h with
  | set _ => intro hq; cases hq
  | eps => intro hq; cases hq
  | cat _ _ _ _ => intro hq; cases hq
  | altL _ _ => intro hq; cases hq
  | altR _ _ => intro hq; cases hq
  | starNil => intro _ _ _; exact h1
  | @starCons r' u v hu _ _ ih =>
    intro hq hd hlen
    cases hq
    have hlu : u.length ≤ M := by simp at hlen; omega
    have hlv : v.length ≤ M := by simp at hlen; omega
    have hdv : DW v := fun c hc => hd c (by simp [hc])
    exact sub_imp h2 _ (catM_spec (hx u hu hlu) (ih rfl hdv hlv) hd hlen)

/-- Star, plus and optional: all are contained in the star of the operand. -/
theorem sim_starlike {r R : Re} {k : Nat}
    (hsub : ∀ u w v, Matches (.star r) u → Matches r w → Matches (.star r) v → Matches R (u ++ w ++ v))
    (hin : ∀ w, Matches R w → Matches (.star r) w)
    (hloop : ∀ X Y a b, Sound R X Y → TY X Y a b → a = b ∧ ∀ u, Matches (.star r) u → rs a u = a)
    (hr : Sim 0 r k) : Sim 0 R (k + 1) := by
  intro X Y a b hs ht hc
  obtain ⟨hab, hstar⟩ := hloop X Y a b hs ht
  subst hab
  obtain ⟨s', t'⟩ := body_ty hsub hstar hs ht
  obtain ⟨e, he, hcost, hl⟩ := hr _ _ a a s' t' (by omega)
  obtain ⟨h1, h2, e', he', hcost', hl'⟩ := rule_star ht.ha he (by omega)
  refine ⟨e', he', by omega, ?_⟩
  intro w hw hlen
  exact hl' _ (star_mem hl h1 h2 (hin w hw) rfl (word_ty hs ht hw).2 hlen)

theorem star_rs {r : Re} {a : Nat} (ha : a < 3) (h : ∀ w, Matches r w → rs a w = a) :
    ∀ {q : Re} {u : List Char}, Matches q u → q = .star r → rs a u = a := by
  intro q u hm
  induction hm with
  | set _ => intro hq; cases hq
  | eps => intro hq; cases hq
  | cat _ _ _ _ => intro hq; cases hq
  | altL _ _ => intro hq; cases hq
  | altR _ _ => intro hq; cases hq
  | starNil => intro _; rw [rs_nil]; omega
  | @starCons r' u v hu _ _ ih =>
    intro hq
    cases hq
    rw [rs_append, h u hu, ih rfl]

theorem sim_star {r : Re} {k : Nat} (hr : Sim 0 r k) : Sim 0 (.star r) (k + 1) := by
  refine sim_starlike star_sub (fun w hw => hw) ?_ hr
  intro X Y a b hs ht
  have hab := loop_ty hs ht .starNil
  subst hab
  exact ⟨rfl, fun u hu => (word_ty hs ht hu).1⟩

theorem sim_plus {r : Re} {k : Nat} (hr : Sim 0 r k) (nr : NEL r) : Sim 0 (.cat r (.star r)) (k + 1) := by
  refine sim_starlike plus_sub ?_ ?_ hr
  · intro w hw
    obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
    exact .starCons hu hv
  · intro X Y a b hs ht
    obtain ⟨u0, hu0⟩ := nr
    have e1 := (word_ty hs ht (show Matches (.cat r (.star r)) (u0 ++ []) from .cat hu0 .starNil)).1
    have e2 := (word_ty hs ht (show Matches (.cat r (.star r)) (u0 ++ u0) from .cat hu0 (star_single hu0))).1
    rw [List.append_nil] at e1
    rw [rs_append, e1] at e2
    have := rs_inj _ _ _ (e1.trans e2.symm)
    have hab : a = b := by have := ht.ha; have := ht.hb; omega
    subst hab
    refine ⟨rfl, ?_⟩
    intro u hu
    have e3 := (word_ty hs ht (show Matches (.cat r (.star r)) (u0 ++ u) from .cat hu0 hu)).1
    rw [rs_append, e1] at e3
    exact e3

theorem sim_opt {r : Re} {k : Nat} (hr : Sim 0 r k) : Sim 0 (.alt r .eps) (k + 1) := by
  intro X Y a b hs ht hc
  have hab := loop_ty hs ht (.altR .eps)
  subst hab
  have s1 : Sound r X Y := fun x hx w hw y hy => hs x hx w (.altL hw) y hy
  obtain ⟨e, he, hcost, hl⟩ := hr X Y a a s1 ht (by omega)
  obtain ⟨h1, h2, e', he', hcost', hl'⟩ := rule_star ht.ha he (by omega)
  refine ⟨e', he', by omega, ?_⟩
  intro w hw hlen
  apply hl'
  rcases matches_alt_iff.mp hw with h | h
  · have := catM_spec (hl w h hlen) (show (starM e.2).testBit (code []) = true from h1)
      (by rw [List.append_nil]; exact (word_ty hs ht hw).2) (by simpa using hlen)
    rw [List.append_nil] at this
    exact sub_imp h2 _ this
  · have := matches_eps_iff.mp h
    subst this
    exact h1

/-! ## Induction over the parser -/

theorem parseBracket_spec : ∀ (n : Nat) (acc cs : List Char) (S rest : List Char),
    cs.length ≤ n → parseBracket acc cs = some (S, rest) → rest.length < cs.length ∧ S ≠ [] := by
  intro n
  induction n with
  | zero =>
    intro acc cs S rest hl h
    cases cs with
    | nil => simp [parseBracket] at h
    | cons c cs => simp at hl
  | succ n ih =>
    intro acc cs S rest hl h
    unfold parseBracket at h
    split at h
    · split at h
      · cases h
      · rename_i hne
        cases h
        refine ⟨by simp, ?_⟩
        intro e
        simp [e] at hne
    · split at h
      · have := ih _ _ _ _ (by simp only [List.length_cons] at hl; omega) h
        exact ⟨by simp only [List.length_cons]; omega, this.2⟩
      · split at h
        · have := ih _ _ _ _ (by simp only [List.length_cons] at hl ⊢; omega) h
          exact ⟨by simp only [List.length_cons] at this ⊢; omega, this.2⟩
        · cases h
    · split at h
      · have := ih _ _ _ _ (by simp only [List.length_cons] at hl; omega) h
        exact ⟨by simp only [List.length_cons]; omega, this.2⟩
      · cases h
    · cases h

def Pk (cls : Nat) (r : Re) (k : Nat) : Prop := NEL r ∧ Sim cls r k

def Res (cls : Nat) (r : Re) (rest : List Char) (budget : Nat) : Prop :=
  ∃ k, Pk cls r k ∧ k + rest.length ≤ budget

def Inv (n : Nat) : Prop :=
  (∀ cs r rest, pAlt n cs = some (r, rest) → Res 2 r rest cs.length) ∧
  (∀ acc ka cs r rest, Pk 2 acc ka → pAltRest n acc cs = some (r, rest) → Res 2 r rest (ka + cs.length)) ∧
  (∀ acc ka cs r rest, (∀ x, acc = some x → Pk 1 x ka) → pCat n acc cs = some (r, rest) →
    Res 1 r rest (ka + cs.length)) ∧
  (∀ a ka cs r rest, Pk 0 a ka → pPost n a cs = some (r, rest) → Res 0 r rest (ka + cs.length)) ∧
  (∀ cs r rest, pAtom n cs = some (r, rest) → Res 0 r rest cs.length)

theorem res_getD {acc : Option Re} {ka : Nat} (cs : List Char) (h : ∀ x, acc = some x → Pk 1 x ka) :
    Res 1 (acc.getD .eps) cs (ka + cs.length) := by
  cases acc with
  | none => exact ⟨0, ⟨⟨[], .eps⟩, sim_eps⟩, by omega⟩
  | some x => exact ⟨ka, h x rfl, by omega⟩

theorem pAtom_lit (n : Nat) (c : Char) (cs : List Char) (h1 : c ≠ '(') (h2 : c ≠ '[') :
    pAtom (n + 1) (c :: cs) = if c ∈ digits then some (.set [c], cs) else none := by
  unfold pAtom
  split <;> simp_all

theorem inv : ∀ n, Inv n := by
  intro n
  induction n with
  | zero =>
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · intro cs r rest h; simp [pAlt] at h
    · intro acc ka cs r rest _ h; simp [pAltRest] at h
    · intro acc ka cs r rest _ h; simp [pCat] at h
    · intro a ka cs r rest _ h; simp [pPost] at h
    · intro cs r rest h; simp [pAtom] at h
  | succ n ih =>
    obtain ⟨iAlt, iRest, iCat, iPost, iAtom⟩ := ih
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · -- pAlt
      intro cs r rest h
      unfold pAlt at h
      cases hc : pCat n none cs with
      | none => simp [hc] at h
      | some pr =>
        obtain ⟨r1, cs1⟩ := pr
        simp [hc] at h
        obtain ⟨k1, g1, l1⟩ := iCat none 0 cs r1 cs1 (by intro x hx; cases hx) hc
        obtain ⟨k, g, l⟩ := iRest r1 k1 cs1 r rest ⟨g1.1, sim_up12 g1.2⟩ h
        exact ⟨k, g, by omega⟩
    · -- pAltRest
      intro acc ka cs r rest hacc h
      cases cs with
      | nil =>
        simp [pAltRest] at h
        obtain ⟨rfl, rfl⟩ := h
        exact ⟨ka, hacc, by omega⟩
      | cons c cs' =>
        by_cases hbar : c = '|'
        · subst hbar
          simp only [pAltRest] at h
          cases hc : pCat n none cs' with
          | none => simp [hc] at h
          | some pr =>
            obtain ⟨r1, cs1⟩ := pr
            simp [hc] at h
            obtain ⟨k1, g1, l1⟩ := iCat none 0 cs' r1 cs1 (by intro x hx; cases hx) hc
            obtain ⟨w0, hw0⟩ := hacc.1
            obtain ⟨k, g, l⟩ := iRest (.alt acc r1) (ka + k1 + 1) cs1 r rest
              ⟨⟨w0, .altL hw0⟩, sim_alt hacc.2 g1.2⟩ h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · simp [pAltRest, hbar] at h
          obtain ⟨rfl, rfl⟩ := h
          exact ⟨ka, hacc, by omega⟩
    · -- pCat
      intro acc ka cs r rest hacc h
      cases cs with
      | nil =>
        simp [pCat] at h
        obtain ⟨rfl, rfl⟩ := h
        exact res_getD _ hacc
      | cons c cs' =>
        by_cases hbar : c = '|'
        · subst hbar
          simp [pCat] at h
          obtain ⟨rfl, rfl⟩ := h
          exact res_getD _ hacc
        · by_cases hpar : c = ')'
          · subst hpar
            simp [pCat] at h
            obtain ⟨rfl, rfl⟩ := h
            exact res_getD _ hacc
          · cases ha : pAtom n (c :: cs') with
            | none => simp [pCat, hbar, hpar, ha] at h
            | some pr =>
              obtain ⟨a, cs1⟩ := pr
              cases hp : pPost n a cs1 with
              | none => simp [pCat, hbar, hpar, ha, hp] at h
              | some pr2 =>
                obtain ⟨p, cs2⟩ := pr2
                simp [pCat, hbar, hpar, ha, hp] at h
                obtain ⟨k1, g1, l1⟩ := iAtom _ a cs1 ha
                obtain ⟨k2, g2, l2⟩ := iPost a k1 cs1 p cs2 g1 hp
                cases acc with
                | none =>
                  obtain ⟨k, g, l⟩ := iCat (some p) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx; exact ⟨g2.1, sim_mono (sim_up01 g2.2) (by omega)⟩) h
                  exact ⟨k, g, by omega⟩
                | some y =>
                  obtain ⟨k, g, l⟩ := iCat (some (.cat y p)) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx
                        obtain ⟨u0, hu0⟩ := (hacc y rfl).1
                        obtain ⟨v0, hv0⟩ := g2.1
                        exact ⟨⟨u0 ++ v0, .cat hu0 hv0⟩, sim_cat (hacc y rfl).2 g2.2 (hacc y rfl).1 g2.1⟩) h
                  exact ⟨k, g, by omega⟩
    · -- pPost
      intro a ka cs r rest ha h
      cases cs with
      | nil =>
        simp [pPost] at h
        obtain ⟨rfl, rfl⟩ := h
        exact ⟨ka, ha, by omega⟩
      | cons c cs' =>
        by_cases h1 : c = '*'
        · subst h1
          simp only [pPost] at h
          obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest ⟨⟨[], .starNil⟩, sim_star ha.2⟩ h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨u0, hu0⟩ := ha.1
            obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
              ⟨⟨u0 ++ [], .cat hu0 .starNil⟩, sim_plus ha.2 ha.1⟩ h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest ⟨⟨[], .altR .eps⟩, sim_opt ha.2⟩ h
              exact ⟨k, g, by simp only [List.length_cons]; omega⟩
            · simp [pPost, h1, h2, h3] at h
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨ka, ha, by omega⟩
    · -- pAtom
      intro cs r rest h
      cases cs with
      | nil => simp [pAtom] at h
      | cons c cs' =>
        by_cases h1 : c = '('
        · subst h1
          simp only [pAtom] at h
          cases hc : pAlt n cs' with
          | none => simp [hc] at h
          | some pr =>
            obtain ⟨r1, cs1⟩ := pr
            simp [hc] at h
            split at h
            · simp at h
              obtain ⟨rfl, rfl⟩ := h
              obtain ⟨k, g, l⟩ := iAlt cs' _ _ hc
              exact ⟨k + 2, ⟨g.1, sim_paren g.2⟩, by simp only [List.length_cons] at l ⊢; omega⟩
            · simp at h
        · by_cases h2 : c = '['
          · subst h2
            simp only [pAtom] at h
            cases hc : parseBracket [] cs' with
            | none => simp [hc] at h
            | some pr =>
              obtain ⟨S, cs1⟩ := pr
              simp [hc] at h
              obtain ⟨rfl, rfl⟩ := h
              have hb := parseBracket_spec _ [] cs' S cs1 (Nat.le_refl _) hc
              obtain ⟨c0, hc0⟩ := List.exists_mem_of_ne_nil S hb.2
              exact ⟨1, ⟨⟨[c0], .set hc0⟩, sim_set hb.2 (Nat.le_refl _)⟩,
                by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · simp at h
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨1, ⟨⟨[c], .set (by simp)⟩, sim_set (by simp) (Nat.le_refl _)⟩,
                by simp only [List.length_cons]; omega⟩
            · simp at h

theorem parse_pk {s : String} {r : Re} (h : parse s = some r) : ∃ k, Pk 2 r k ∧ k ≤ s.toList.length := by
  unfold parse at h
  split at h
  · rename_i r' heq
    cases h
    obtain ⟨k, g, l⟩ := (inv _).1 _ _ _ heq
    exact ⟨k, g, by simpa using l⟩
  · cases h

/-! ## The lower bound -/

/-- Every pattern that `grep -x -E` matches exactly against the binary
multiples of 3 has at least 14 characters. -/
theorem bin3_lower (s : String) (h : ∀ w, GrepX s w ↔ IsDiv3 w) : 14 ≤ s.length := by
  have h0 : IsDiv3 ['0'] :=
    ⟨by simp, by intro c hc; simp at hc; subst hc; simp [digits], by simp [binVal, dv0]⟩
  obtain ⟨r, hp, _⟩ := (h _).mpr h0
  have hr : ∀ w, Matches r w ↔ IsDiv3 w := by
    intro w
    constructor
    · intro hm; exact (h w).mp ⟨r, hp, hm⟩
    · intro hd
      obtain ⟨r', hp', hm⟩ := (h w).mpr hd
      rw [hp] at hp'
      cases hp'
      exact hm
  obtain ⟨k, ⟨_, hsim⟩, hk⟩ := parse_pk hp
  have hlen : s.toList.length = s.length := String.length_toList
  false_or_by_contra
  rename_i hcon
  have hs : Sound r (fun z => z = []) (fun z => z = []) := by
    intro x hx w hw y hy
    subst hx; subst hy
    simpa using (hr w).mp hw
  have ht : TY (fun z => z = []) (fun z => z = []) 0 0 :=
    ⟨by decide, by decide, ⟨[], rfl⟩, ⟨[], rfl⟩, fun x hx => by subst hx; rfl, fun y hy => by subst hy; rfl⟩
  obtain ⟨e, he, hcost, hl⟩ := hsim _ _ 0 0 hs ht (by omega)
  have h1 := rule_nohit he (by omega)
  have h2 : sub target e.2 = true := by
    apply sub_of
    intro i hi
    rw [target, testBit_orBits, List.mem_map] at hi
    obtain ⟨w, hw, rfl⟩ := hi
    rw [targetWords, List.mem_filter] at hw
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hw
    exact hl w ((hr w).mpr hw.2.2) hw.2.1
  rw [h1] at h2
  cases h2

/-! ## The 14-character pattern is correct -/

def best : String := "(0|1(01*0)*1)+"

def o : Re := .set ['0']
def l : Re := .set ['1']
def A : Re := .cat (.cat o (.star l)) o
def body : Re := .alt o (.cat (.cat l (.star A)) l)
def bestRe : Re := .cat body (.star body)

theorem best_length : best.length = 14 := by native_decide

theorem best_parse : parse best = some bestRe := by native_decide

def Maps (r : Re) (a b : Nat) : Prop := ∀ w, Matches r w → DW w ∧ rs a w = b

theorem maps_o (a : Nat) : Maps o a ((2 * a) % 3) := by
  intro w hw
  obtain ⟨c, rfl, hc⟩ := matches_set_iff.mp hw
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
  subst hc
  exact ⟨by intro c hc; simp at hc; subst hc; decide, by simp [rs, fstep, dv0]⟩

theorem maps_l (a : Nat) : Maps l a ((2 * a + 1) % 3) := by
  intro w hw
  obtain ⟨c, rfl, hc⟩ := matches_set_iff.mp hw
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
  subst hc
  exact ⟨by intro c hc; simp at hc; subst hc; decide, by simp [rs, fstep, dv1]⟩

theorem maps_cat {r s : Re} {a c b : Nat} (hr : Maps r a c) (hs : Maps s c b) : Maps (.cat r s) a b := by
  intro w hw
  obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
  refine ⟨?_, by rw [rs_append, (hr u hu).2, (hs v hv).2]⟩
  intro c hc
  rcases List.mem_append.mp hc with h | h
  · exact (hr u hu).1 c h
  · exact (hs v hv).1 c h

theorem maps_alt {r s : Re} {a b : Nat} (hr : Maps r a b) (hs : Maps s a b) : Maps (.alt r s) a b := by
  intro w hw
  rcases matches_alt_iff.mp hw with h | h
  · exact hr w h
  · exact hs w h

theorem maps_star {r : Re} {a : Nat} (ha : a < 3) (hr : Maps r a a) : Maps (.star r) a a := by
  have key : ∀ {q : Re} {u : List Char}, Matches q u → q = .star r → DW u ∧ rs a u = a := by
    intro q u hm
    induction hm with
    | set _ => intro hq; cases hq
    | eps => intro hq; cases hq
    | cat _ _ _ _ => intro hq; cases hq
    | altL _ _ => intro hq; cases hq
    | altR _ _ => intro hq; cases hq
    | starNil => intro _; exact ⟨by intro c hc; simp at hc, by rw [rs_nil]; omega⟩
    | @starCons r' u v hu _ _ ih =>
      intro hq
      cases hq
      refine ⟨?_, by rw [rs_append, (hr u hu).2, (ih rfl).2]⟩
      intro c hc
      rcases List.mem_append.mp hc with h | h
      · exact (hr u hu).1 c h
      · exact (ih rfl).1 c h
  intro w hw
  exact key hw rfl

theorem maps_body : Maps body 0 0 := by
  have hl22 : Maps (.star l) 2 2 := maps_star (by decide) (maps_l 2)
  have hA : Maps A 1 1 := maps_cat (maps_cat (maps_o 1) hl22) (maps_o 2)
  have hA' : Maps (.star A) 1 1 := maps_star (by decide) hA
  exact maps_alt (maps_o 0) (maps_cat (maps_cat (maps_l 0) hA') (maps_l 1))

theorem body_ne {u : List Char} (h : Matches body u) : u ≠ [] := by
  rcases matches_alt_iff.mp h with h | h
  · obtain ⟨c, rfl, _⟩ := matches_set_iff.mp h
    simp
  · obtain ⟨x, z, rfl, hx, _⟩ := matches_cat_iff.mp h
    obtain ⟨y, y', rfl, hy, _⟩ := matches_cat_iff.mp hx
    obtain ⟨c, rfl, _⟩ := matches_set_iff.mp hy
    simp

def P0 (w : List Char) : Prop := Matches (.star body) w
def P1 (w : List Char) : Prop := ∃ x y, w = x ++ '1' :: y ∧ Matches (.star A) x ∧ Matches (.star body) y
def P2 (w : List Char) : Prop :=
  ∃ p x y, w = p ++ '0' :: (x ++ '1' :: y) ∧ Matches (.star l) p ∧ Matches (.star A) x ∧ Matches (.star body) y

theorem m_o : Matches o ['0'] := .set (by simp)
theorem m_l : Matches l ['1'] := .set (by simp)

theorem c00 {w : List Char} (h : P0 w) : P0 ('0' :: w) :=
  Matches.starCons (u := ['0']) (.altL m_o) h

theorem c01 {w : List Char} (h : P1 w) : P0 ('1' :: w) := by
  obtain ⟨x, y, rfl, hx, hy⟩ := h
  have hb : Matches body ((['1'] ++ x) ++ ['1']) := .altR (.cat (.cat m_l hx) m_l)
  have := Matches.starCons hb hy
  simpa [P0] using this

theorem c10 {w : List Char} (h : P0 w) : P1 ('1' :: w) := ⟨[], w, rfl, .starNil, h⟩

theorem c12 {w : List Char} (h : P2 w) : P1 ('0' :: w) := by
  obtain ⟨p, x, y, rfl, hp, hx, hy⟩ := h
  have hA : Matches A ((['0'] ++ p) ++ ['0']) := .cat (.cat m_o hp) m_o
  refine ⟨((['0'] ++ p) ++ ['0']) ++ x, y, by simp, .starCons hA hx, hy⟩

theorem c21 {w : List Char} (h : P1 w) : P2 ('0' :: w) := by
  obtain ⟨x, y, rfl, hx, hy⟩ := h
  exact ⟨[], x, y, rfl, .starNil, hx, hy⟩

theorem c22 {w : List Char} (h : P2 w) : P2 ('1' :: w) := by
  obtain ⟨p, x, y, rfl, hp, hx, hy⟩ := h
  exact ⟨['1'] ++ p, x, y, by simp, .starCons m_l hp, hx, hy⟩

theorem rs_mod (q : Nat) (w : List Char) : rs q w = rs (q % 3) w := foldl_mod w q

theorem reach : ∀ w : List Char, DW w →
    (rs 0 w = 0 → P0 w) ∧ (rs 1 w = 0 → P1 w) ∧ (rs 2 w = 0 → P2 w) := by
  intro w
  induction w with
  | nil =>
    intro _
    refine ⟨fun _ => .starNil, ?_, ?_⟩
    · intro h; simp [rs_nil] at h
    · intro h; simp [rs_nil] at h
  | cons c w ih =>
    intro hd
    have hc : c ∈ digits := hd c (by simp)
    obtain ⟨i0, i1, i2⟩ := ih (fun d hdm => hd d (by simp [hdm]))
    have step : ∀ q, rs q (c :: w) = rs (fstep q c) w := fun _ => rfl
    rcases digit_cases hc with rfl | rfl
    · refine ⟨?_, ?_, ?_⟩
      · intro h
        rw [step, rs_mod] at h
        exact c00 (i0 (by simpa [fstep, dv0] using h))
      · intro h
        rw [step, rs_mod] at h
        exact c12 (i2 (by simpa [fstep, dv0] using h))
      · intro h
        rw [step, rs_mod] at h
        exact c21 (i1 (by simpa [fstep, dv0] using h))
    · refine ⟨?_, ?_, ?_⟩
      · intro h
        rw [step, rs_mod] at h
        exact c01 (i1 (by simpa [fstep, dv1] using h))
      · intro h
        rw [step, rs_mod] at h
        exact c10 (i0 (by simpa [fstep, dv1] using h))
      · intro h
        rw [step, rs_mod] at h
        exact c22 (i2 (by simpa [fstep, dv1] using h))

theorem bestRe_correct (w : List Char) : Matches bestRe w ↔ IsDiv3 w := by
  constructor
  · intro h
    obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp h
    have hm := maps_cat maps_body (maps_star (by decide) maps_body) _ h
    refine ⟨?_, hm.1, hm.2⟩
    intro e
    exact body_ne hu (List.append_eq_nil_iff.mp e).1
  · intro h
    have hp := (reach w h.2.1).1 h.2.2
    cases w with
    | nil => exact absurd rfl h.1
    | cons a w' =>
      obtain ⟨u, v, rfl, hu, hv⟩ := star_cons_inv hp rfl rfl
      have := Matches.cat hu hv
      simpa [bestRe] using this

/-- `(0|1(01*0)*1)+` matches exactly the binary multiples of 3. -/
theorem bin3_correct (w : List Char) : GrepX best w ↔ IsDiv3 w := by
  constructor
  · rintro ⟨r, hp, hm⟩
    rw [best_parse] at hp
    cases hp
    exact (bestRe_correct w).mp hm
  · intro h
    exact ⟨bestRe, best_parse, (bestRe_correct w).mpr h⟩

/-- The pattern `(0|1(01*0)*1)+` is correct, and no correct pattern is shorter. -/
theorem bin3_optimal :
    (∀ w, GrepX best w ↔ IsDiv3 w) ∧ ∀ s : String, (∀ w, GrepX s w ↔ IsDiv3 w) → best.length ≤ s.length := by
  refine ⟨bin3_correct, ?_⟩
  intro s h
  rw [best_length]
  exact bin3_lower s h

end Bin3
