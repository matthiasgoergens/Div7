import Div7.Bin3

/-!
# Lower bounds for binary divisibility by `n` from a checked table

This generalises `Bin3.lean`.  The abstract value of a subexpression of type
(entry residue `i`, exit residue `j`) is the set of those words of a fixed
finite list `F i j` that it spells, as a bit mask indexed by position in the
list.  The lists are meant to be the typed factors of a few test words; what
the proof needs is only that they are closed under splitting (`Rules.split`).

A configuration `Cfg` bundles the modulus, the budget `K`, the lists, a table
of splits, the test words and a table `B` of entries (cost, mask).  `Rules`
states that the table is closed under every grammar rule up to cost `K` and
that no entry of type (0,0) and cost at most `K` contains all test words.

`lower`: under `Rules`, every pattern for the binary multiples of `n` has at
least `K + 1` characters.
-/

namespace BinGen

open Div7 (Re Matches matches_set_iff matches_eps_iff matches_cat_iff matches_alt_iff
  star_append star_single star_split star_sub star_dec plus_sub plus_dec star_cons_inv)
open Bin3 (digits digitVal binVal parse GrepX pAlt pAltRest pCat pPost pAtom parseBracket
  fstep DW orBits sub testBit_orBits sub_imp sub_of digit_cases dv0 dv1 parseBracket_spec pAtom_lit
  Lang CtxR CtxL CtxSL CtxSR NEL)

def IsDivN (n : Nat) (w : List Char) : Prop := w ≠ [] ∧ DW w ∧ binVal w % n = 0

/-! ## Residues -/

def rs (n q : Nat) (w : List Char) : Nat := (w.foldl fstep q) % n

theorem step_mod (m x d : Nat) : (2 * (x % m) + d) % m = (2 * x + d) % m := by
  conv => rhs; rw [← Nat.mod_add_div x m]
  rw [Nat.mul_add, Nat.add_right_comm, Nat.mul_left_comm, Nat.add_mul_mod_self_left]

theorem foldl_mod (m : Nat) (w : List Char) (q : Nat) :
    (w.foldl fstep q) % m = (w.foldl fstep (q % m)) % m := by
  induction w generalizing q with
  | nil => simp
  | cons c w ih =>
    simp only [List.foldl]
    rw [ih, ih (fstep (q % m) c)]
    unfold fstep
    rw [step_mod]

theorem rs_lt {n : Nat} (hn : 0 < n) (q : Nat) (w : List Char) : rs n q w < n := Nat.mod_lt _ hn

theorem rs_nil (n q : Nat) : rs n q [] = q % n := rfl

theorem rs_append (n q : Nat) (u v : List Char) : rs n q (u ++ v) = rs n (rs n q u) v := by
  simp only [rs, List.foldl_append]
  exact foldl_mod n v _

theorem digitVal_lt (c : Char) : digitVal c < 3 := by
  have h : digits.idxOf c ≤ digits.length := List.idxOf_le_length
  have hl : digits.length = 2 := rfl
  unfold digitVal
  omega

theorem rs_inj {n : Nat} (hn : 0 < n)
    (inj : ∀ a b d, a < n → b < n → d < 3 → (2 * a + d) % n = (2 * b + d) % n → a = b) :
    ∀ (w : List Char) (q q' : Nat), rs n q w = rs n q' w → q % n = q' % n := by
  intro w
  induction w with
  | nil => intro q q' h; simpa [rs] using h
  | cons c w ih =>
    intro q q' h
    have h' : rs n (fstep q c) w = rs n (fstep q' c) w := h
    have := ih _ _ h'
    unfold fstep at this
    rw [← step_mod n q, ← step_mod n q'] at this
    exact inj _ _ _ (Nat.mod_lt _ hn) (Nat.mod_lt _ hn) (digitVal_lt c) this

/-! ## Configurations -/

structure Cfg where
  n : Nat
  K : Nat
  F : Nat → Nat → List (List Char)
  tri : Nat → Nat → Nat → List (Nat × Nat × Nat)
  target : List (List Char)
  B : Nat → Nat → Nat → List (Nat × Nat)

def bitOf (L : List (List Char)) (u : List Char) : Nat := if u ∈ L then 2 ^ L.idxOf u else 0

theorem bitOf_bit {L : List (List Char)} {u : List Char} (h : u ∈ L) :
    (bitOf L u).testBit (L.idxOf u) = true := by
  simp [bitOf, h, Nat.testBit_two_pow]

/-- Concatenation of masks.  A part that is not listed has the length of its list as index
(`List.idxOf`), and counts as spelled. -/
def catM (cf : Cfg) (i k j x y : Nat) : Nat :=
  orBits (((cf.tri i k j).filter fun t =>
    (t.1 == (cf.F i k).length || x.testBit t.1) && (t.2.1 == (cf.F k j).length || y.testBit t.2.1)).map (·.2.2))

/-- Candidate for the star of `x` at type `(i, i)`; the rules ask that it is closed. -/
def starM (cf : Cfg) (i x : Nat) : Nat :=
  (List.range ((cf.F i i).length + 1)).foldl (fun s _ => s ||| catM cf i i i x s) (bitOf (cf.F i i) [])

/-- An entry of the given bucket that costs at most `cost` and contains `lang`. -/
def Dom (cf : Cfg) (cls i j cost lang : Nat) : Prop :=
  ∃ e ∈ cf.B cls i j, e.1 ≤ cost ∧ ∀ k, lang.testBit k = true → e.2.testBit k = true

structure Rules (cf : Cfg) : Prop where
  hn : 0 < cf.n
  inj : ∀ a b d, a < cf.n → b < cf.n → d < 3 → (2 * a + d) % cf.n = (2 * b + d) % cf.n → a = b
  distinct : ∀ a, a < cf.n → (2 * a) % cf.n ≠ (2 * a + 1) % cf.n
  split : ∀ i j k, i < cf.n → j < cf.n → k < cf.n → ∀ u v, u ++ v ∈ cf.F i j → rs cf.n i u = k →
      ((cf.F i k).idxOf u, (cf.F k j).idxOf v, (cf.F i j).idxOf (u ++ v)) ∈ cf.tri i k j
  atom : ∀ i d, i < cf.n → d ∈ digits →
    Dom cf 0 i ((2 * i + digitVal d) % cf.n) 1 (bitOf (cf.F i ((2 * i + digitVal d) % cf.n)) [d])
  eps : ∀ i, i < cf.n → Dom cf 1 i i 0 (bitOf (cf.F i i) [])
  up01 : ∀ i j, i < cf.n → j < cf.n → ∀ e ∈ cf.B 0 i j, Dom cf 1 i j e.1 e.2
  up12 : ∀ i j, i < cf.n → j < cf.n → ∀ e ∈ cf.B 1 i j, Dom cf 2 i j e.1 e.2
  paren : ∀ i j, i < cf.n → j < cf.n → ∀ e ∈ cf.B 2 i j, e.1 + 2 ≤ cf.K → Dom cf 0 i j (e.1 + 2) e.2
  star : ∀ i, i < cf.n → ∀ e ∈ cf.B 0 i i, e.1 + 1 ≤ cf.K →
    sub (bitOf (cf.F i i) []) (starM cf i e.2) = true ∧
    sub (catM cf i i i e.2 (starM cf i e.2)) (starM cf i e.2) = true ∧
    Dom cf 0 i i (e.1 + 1) (starM cf i e.2)
  cat : ∀ i k j, i < cf.n → k < cf.n → j < cf.n → ∀ e1 ∈ cf.B 1 i k, ∀ e2 ∈ cf.B 0 k j,
    e1.1 + e2.1 ≤ cf.K → Dom cf 1 i j (e1.1 + e2.1) (catM cf i k j e1.2 e2.2)
  alt : ∀ i j, i < cf.n → j < cf.n → ∀ e1 ∈ cf.B 2 i j, ∀ e2 ∈ cf.B 1 i j,
    e1.1 + e2.1 + 1 ≤ cf.K → Dom cf 2 i j (e1.1 + e2.1 + 1) (e1.2 ||| e2.2)
  target_ok : ∀ t ∈ cf.target, t ∈ cf.F 0 0 ∧ IsDivN cf.n t
  nohit : ∀ e ∈ cf.B 2 0 0, e.1 ≤ cf.K → ∃ t ∈ cf.target, e.2.testBit ((cf.F 0 0).idxOf t) = false

variable {cf : Cfg}

/-! ## Rectangles of contexts and their types -/

def Sound (cf : Cfg) (r : Re) (X Y : Lang) : Prop :=
  ∀ x, X x → ∀ w, Matches r w → ∀ y, Y y → IsDivN cf.n (x ++ w ++ y)

structure TY (cf : Cfg) (X Y : Lang) (a b : Nat) : Prop where
  ha : a < cf.n
  hb : b < cf.n
  x0 : ∃ x, X x
  y0 : ∃ y, Y y
  hx : ∀ x, X x → rs cf.n 0 x = a
  hy : ∀ y, Y y → rs cf.n b y = 0

theorem word_ty (R : Rules cf) {r : Re} {X Y : Lang} {a b : Nat} (hs : Sound cf r X Y) (ht : TY cf X Y a b)
    {w : List Char} (hw : Matches r w) : rs cf.n a w = b ∧ DW w := by
  obtain ⟨x, hx⟩ := ht.x0
  obtain ⟨y, hy⟩ := ht.y0
  have hd := hs x hx w hw y hy
  have h1 : rs cf.n 0 (x ++ w ++ y) = 0 := hd.2.2
  rw [rs_append, rs_append, ht.hx x hx] at h1
  have h2 := ht.hy y hy
  have := rs_inj R.hn R.inj _ _ _ (h1.trans h2.symm)
  rw [Nat.mod_eq_of_lt (rs_lt R.hn a w), Nat.mod_eq_of_lt ht.hb] at this
  exact ⟨this, fun ch hc => hd.2.1 ch (by simp [hc])⟩

theorem loop_ty (R : Rules cf) {r : Re} {X Y : Lang} {a b : Nat} (hs : Sound cf r X Y) (ht : TY cf X Y a b)
    (hn : Matches r []) : a = b := by
  have := (word_ty R hs ht hn).1
  rw [rs_nil, Nat.mod_eq_of_lt ht.ha] at this
  exact this

theorem sound_cat_left {r s : Re} {X Y : Lang} (h : Sound cf (.cat r s) X Y) : Sound cf r X (CtxR s Y) := by
  intro x hx u hu z hz
  obtain ⟨v, y, hv, hy, rfl⟩ := hz
  have := h x hx (u ++ v) (.cat hu hv) y hy
  simpa [List.append_assoc] using this

theorem sound_cat_right {r s : Re} {X Y : Lang} (h : Sound cf (.cat r s) X Y) : Sound cf s (CtxL X r) Y := by
  intro z hz v hv y hy
  obtain ⟨x, u, hx, hu, rfl⟩ := hz
  have := h x hx (u ++ v) (.cat hu hv) y hy
  simpa [List.append_assoc] using this

theorem cat_ty (R : Rules cf) {r s : Re} {X Y : Lang} {a b : Nat} (hs : Sound cf (.cat r s) X Y)
    (ht : TY cf X Y a b) (hr : ∃ u, Matches r u) (hs' : ∃ v, Matches s v) :
    ∃ c, TY cf X (CtxR s Y) a c ∧ TY cf (CtxL X r) Y c b := by
  obtain ⟨u0, hu0⟩ := hr
  obtain ⟨v0, hv0⟩ := hs'
  obtain ⟨x0, hx0⟩ := ht.x0
  obtain ⟨y0, hy0⟩ := ht.y0
  have key : ∀ u, Matches r u → ∀ v, Matches s v → ∀ y, Y y → rs cf.n (rs cf.n a u) (v ++ y) = 0 := by
    intro u hu v hv y hy
    have : rs cf.n 0 (x0 ++ (u ++ v) ++ y) = 0 := (hs x0 hx0 (u ++ v) (.cat hu hv) y hy).2.2
    rw [List.append_assoc, List.append_assoc, rs_append, rs_append, ht.hx x0 hx0] at this
    exact this
  refine ⟨rs cf.n a u0, ⟨ht.ha, rs_lt R.hn _ _, ht.x0, ⟨v0 ++ y0, v0, y0, hv0, hy0, rfl⟩, ht.hx, ?_⟩,
    ⟨rs_lt R.hn _ _, ht.hb, ⟨x0 ++ u0, x0, u0, hx0, hu0, rfl⟩, ht.y0, ?_, ht.hy⟩⟩
  · intro z hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz
    exact key u0 hu0 v hv y hy
  · intro z hz
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    rw [rs_append, ht.hx x hx]
    have := rs_inj R.hn R.inj _ _ _ ((key u hu v0 hv0 y0 hy0).trans (key u0 hu0 v0 hv0 y0 hy0).symm)
    rw [Nat.mod_eq_of_lt (rs_lt R.hn a u), Nat.mod_eq_of_lt (rs_lt R.hn a u0)] at this
    exact this

theorem body_ty {r Rr : Re} {X Y : Lang} {a : Nat}
    (hsub : ∀ u w v, Matches (.star r) u → Matches r w → Matches (.star r) v → Matches Rr (u ++ w ++ v))
    (hstar : ∀ u, Matches (.star r) u → rs cf.n a u = a)
    (hs : Sound cf Rr X Y) (ht : TY cf X Y a a) :
    Sound cf r (CtxSL X r) (CtxSR r Y) ∧ TY cf (CtxSL X r) (CtxSR r Y) a a := by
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

/-! ## Concatenation of masks -/

theorem catM_spec (R : Rules cf) {i k j : Nat} (hi : i < cf.n) (hk : k < cf.n) (hj : j < cf.n)
    {x y : Nat} {u v : List Char} (huv : u ++ v ∈ cf.F i j) (hmid : rs cf.n i u = k)
    (hu : u ∈ cf.F i k → x.testBit ((cf.F i k).idxOf u) = true)
    (hv : v ∈ cf.F k j → y.testBit ((cf.F k j).idxOf v) = true) :
    (catM cf i k j x y).testBit ((cf.F i j).idxOf (u ++ v)) = true := by
  have m3 := R.split i j k hi hj hk u v huv hmid
  unfold catM
  rw [testBit_orBits, List.mem_map]
  refine ⟨((cf.F i k).idxOf u, (cf.F k j).idxOf v, (cf.F i j).idxOf (u ++ v)), ?_, rfl⟩
  rw [List.mem_filter]
  refine ⟨m3, ?_⟩
  have a1 : ((cf.F i k).idxOf u == (cf.F i k).length || x.testBit ((cf.F i k).idxOf u)) = true := by
    by_cases m : u ∈ cf.F i k
    · simp [hu m]
    · simp [List.idxOf_eq_length m]
  have a2 : ((cf.F k j).idxOf v == (cf.F k j).length || y.testBit ((cf.F k j).idxOf v)) = true := by
    by_cases m : v ∈ cf.F k j
    · simp [hv m]
    · simp [List.idxOf_eq_length m]
  simp only [a1, a2, Bool.and_self]

/-! ## Simulation: every subexpression is dominated by a table entry -/

/-- The mask contains every listed word of type `(a, b)` that `r` spells. -/
def Rep (cf : Cfg) (a b : Nat) (r : Re) (m : Nat) : Prop :=
  ∀ u ∈ cf.F a b, Matches r u → m.testBit ((cf.F a b).idxOf u) = true

def Sim (cf : Cfg) (cls : Nat) (r : Re) (k : Nat) : Prop :=
  ∀ X Y a b, Sound cf r X Y → TY cf X Y a b → k ≤ cf.K →
    ∃ e ∈ cf.B cls a b, e.1 ≤ k ∧ Rep cf a b r e.2

theorem sim_mono {cls : Nat} {r : Re} {k k' : Nat} (h : Sim cf cls r k) (hk : k ≤ k') : Sim cf cls r k' := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht (by omega)
  exact ⟨e, he, by omega, hl⟩

theorem sim_up01 (R : Rules cf) {r : Re} {k : Nat} (h : Sim cf 0 r k) : Sim cf 1 r k := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht hc
  obtain ⟨e', he', hcost', hl'⟩ := R.up01 a b ht.ha ht.hb e he
  exact ⟨e', he', by omega, fun u hu hm => hl' _ (hl u hu hm)⟩

theorem sim_up12 (R : Rules cf) {r : Re} {k : Nat} (h : Sim cf 1 r k) : Sim cf 2 r k := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht hc
  obtain ⟨e', he', hcost', hl'⟩ := R.up12 a b ht.ha ht.hb e he
  exact ⟨e', he', by omega, fun u hu hm => hl' _ (hl u hu hm)⟩

theorem sim_paren (R : Rules cf) {r : Re} {k : Nat} (h : Sim cf 2 r k) : Sim cf 0 r (k + 2) := by
  intro X Y a b hs ht hc
  obtain ⟨e, he, hcost, hl⟩ := h X Y a b hs ht (by omega)
  obtain ⟨e', he', hcost', hl'⟩ := R.paren a b ht.ha ht.hb e he (by omega)
  exact ⟨e', he', by omega, fun u hu hm => hl' _ (hl u hu hm)⟩

theorem sim_set (R : Rules cf) {S : List Char} (hS : S ≠ []) {k : Nat} (hk : 1 ≤ k) : Sim cf 0 (.set S) k := by
  intro X Y a b hs ht hc
  obtain ⟨c0, hc0⟩ := List.exists_mem_of_ne_nil S hS
  have t0 := word_ty R hs ht (Matches.set hc0)
  have hd0 : c0 ∈ digits := t0.2 c0 (by simp)
  have hb : (2 * a + digitVal c0) % cf.n = b := by simpa [rs, fstep] using t0.1
  obtain ⟨e, he, hcost, hl⟩ := R.atom a c0 ht.ha hd0
  rw [hb] at he hl
  refine ⟨e, he, by omega, ?_⟩
  intro u hu hm
  obtain ⟨ch, rfl, hcS⟩ := matches_set_iff.mp hm
  have t := word_ty R hs ht (Matches.set hcS)
  have hd : ch ∈ digits := t.2 ch (by simp)
  have e1 : (2 * a + digitVal ch) % cf.n = b := by simpa [rs, fstep] using t.1
  have hcc : ch = c0 := by
    rcases digit_cases hd with rfl | rfl <;> rcases digit_cases hd0 with rfl | rfl
    · rfl
    · exfalso
      rw [dv0] at e1
      rw [dv1] at hb
      exact R.distinct a ht.ha (by simpa using e1.trans hb.symm)
    · exfalso
      rw [dv1] at e1
      rw [dv0] at hb
      exact R.distinct a ht.ha (by simpa using hb.trans e1.symm)
    · rfl
  subst hcc
  exact hl _ (bitOf_bit hu)

theorem sim_eps (R : Rules cf) : Sim cf 1 .eps 0 := by
  intro X Y a b hs ht _
  have hab : a = b := loop_ty R hs ht .eps
  subst hab
  obtain ⟨e, he, hcost, hl⟩ := R.eps a ht.ha
  refine ⟨e, he, hcost, ?_⟩
  intro u hu hm
  have := matches_eps_iff.mp hm
  subst this
  exact hl _ (bitOf_bit hu)

theorem sim_cat (R : Rules cf) {r s : Re} {k1 k2 : Nat} (hr : Sim cf 1 r k1) (hs : Sim cf 0 s k2)
    (nr : NEL r) (ns : NEL s) : Sim cf 1 (.cat r s) (k1 + k2) := by
  intro X Y a b hsound ht hc
  obtain ⟨c, t1, t2⟩ := cat_ty R hsound ht nr ns
  have s1 := sound_cat_left hsound
  have s2 := sound_cat_right hsound
  obtain ⟨e1, he1, hc1, hl1⟩ := hr X _ a c s1 t1 (by omega)
  obtain ⟨e2, he2, hc2, hl2⟩ := hs _ Y c b s2 t2 (by omega)
  obtain ⟨e, he, hcost, hl⟩ := R.cat a c b ht.ha t1.hb ht.hb e1 he1 e2 he2 (by omega)
  refine ⟨e, he, by omega, ?_⟩
  intro w hwF hw
  obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
  exact hl _ (catM_spec R ht.ha t1.hb ht.hb hwF (word_ty R s1 t1 hu).1
    (fun m => hl1 u m hu) (fun m => hl2 v m hv))

theorem sim_alt (R : Rules cf) {r s : Re} {k1 k2 : Nat} (hr : Sim cf 2 r k1) (hs : Sim cf 1 s k2) :
    Sim cf 2 (.alt r s) (k1 + k2 + 1) := by
  intro X Y a b hsound ht hc
  have s1 : Sound cf r X Y := fun x hx w hw y hy => hsound x hx w (.altL hw) y hy
  have s2 : Sound cf s X Y := fun x hx w hw y hy => hsound x hx w (.altR hw) y hy
  obtain ⟨e1, he1, hc1, hl1⟩ := hr X Y a b s1 ht (by omega)
  obtain ⟨e2, he2, hc2, hl2⟩ := hs X Y a b s2 ht (by omega)
  obtain ⟨e, he, hcost, hl⟩ := R.alt a b ht.ha ht.hb e1 he1 e2 he2 (by omega)
  refine ⟨e, he, by omega, ?_⟩
  intro w hwF hw
  apply hl
  rw [Nat.testBit_or]
  rcases matches_alt_iff.mp hw with h | h
  · simp [hl1 w hwF h]
  · simp [hl2 w hwF h]

/-- Listed words of a star lie in any closed candidate. -/
theorem star_mem (R : Rules cf) {a : Nat} (ha : a < cf.n) {r : Re} {x S : Nat}
    (hx : Rep cf a a r x) (hloop : ∀ w, Matches r w → rs cf.n a w = a)
    (h1 : sub (bitOf (cf.F a a) []) S = true) (h2 : sub (catM cf a a a x S) S = true) :
    ∀ {q : Re} {w : List Char}, Matches q w → q = .star r → w ∈ cf.F a a →
      S.testBit ((cf.F a a).idxOf w) = true := by
  intro q w h
  induction h with
  | set _ => intro hq; cases hq
  | eps => intro hq; cases hq
  | cat _ _ _ _ => intro hq; cases hq
  | altL _ _ => intro hq; cases hq
  | altR _ _ => intro hq; cases hq
  | starNil => intro _ hw; exact sub_imp h1 _ (bitOf_bit hw)
  | @starCons r' u v hu _ _ ih =>
    intro hq hw
    cases hq
    have hk := hloop u hu
    exact sub_imp h2 _ (catM_spec R ha ha ha hw hk (fun m => hx u m hu) (fun m => ih rfl m))

/-- Star, plus and optional: all are contained in the star of the operand. -/
theorem sim_starlike (R : Rules cf) {r Rr : Re} {k : Nat}
    (hsub : ∀ u w v, Matches (.star r) u → Matches r w → Matches (.star r) v → Matches Rr (u ++ w ++ v))
    (hin : ∀ w, Matches Rr w → Matches (.star r) w)
    (hloop : ∀ X Y a b, Sound cf Rr X Y → TY cf X Y a b → a = b ∧ ∀ u, Matches (.star r) u → rs cf.n a u = a)
    (hr : Sim cf 0 r k) : Sim cf 0 Rr (k + 1) := by
  intro X Y a b hs ht hc
  obtain ⟨hab, hstar⟩ := hloop X Y a b hs ht
  subst hab
  obtain ⟨s', t'⟩ := body_ty hsub hstar hs ht
  obtain ⟨e, he, hcost, hl⟩ := hr _ _ a a s' t' (by omega)
  obtain ⟨h1, h2, e', he', hcost', hl'⟩ := R.star a ht.ha e he (by omega)
  refine ⟨e', he', by omega, ?_⟩
  intro w hwF hw
  exact hl' _ (star_mem R ht.ha hl (fun w hw => (word_ty R s' t' hw).1) h1 h2 (hin w hw) rfl hwF)

theorem sim_star (R : Rules cf) {r : Re} {k : Nat} (hr : Sim cf 0 r k) : Sim cf 0 (.star r) (k + 1) := by
  refine sim_starlike R star_sub (fun w hw => hw) ?_ hr
  intro X Y a b hs ht
  have hab := loop_ty R hs ht .starNil
  subst hab
  exact ⟨rfl, fun u hu => (word_ty R hs ht hu).1⟩

theorem sim_plus (R : Rules cf) {r : Re} {k : Nat} (hr : Sim cf 0 r k) (nr : NEL r) :
    Sim cf 0 (.cat r (.star r)) (k + 1) := by
  refine sim_starlike R plus_sub ?_ ?_ hr
  · intro w hw
    obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
    exact .starCons hu hv
  · intro X Y a b hs ht
    obtain ⟨u0, hu0⟩ := nr
    have e1 := (word_ty R hs ht (show Matches (.cat r (.star r)) (u0 ++ []) from .cat hu0 .starNil)).1
    have e2 := (word_ty R hs ht (show Matches (.cat r (.star r)) (u0 ++ u0) from .cat hu0 (star_single hu0))).1
    rw [List.append_nil] at e1
    rw [rs_append, e1] at e2
    have := rs_inj R.hn R.inj _ _ _ (e1.trans e2.symm)
    rw [Nat.mod_eq_of_lt ht.ha, Nat.mod_eq_of_lt ht.hb] at this
    subst this
    refine ⟨rfl, ?_⟩
    intro u hu
    have e3 := (word_ty R hs ht (show Matches (.cat r (.star r)) (u0 ++ u) from .cat hu0 hu)).1
    rw [rs_append, e1] at e3
    exact e3

theorem sim_opt (R : Rules cf) {r : Re} {k : Nat} (hr : Sim cf 0 r k) : Sim cf 0 (.alt r .eps) (k + 1) := by
  intro X Y a b hs ht hc
  have hab := loop_ty R hs ht (.altR .eps)
  subst hab
  have s1 : Sound cf r X Y := fun x hx w hw y hy => hs x hx w (.altL hw) y hy
  obtain ⟨e, he, hcost, hl⟩ := hr X Y a a s1 ht (by omega)
  obtain ⟨h1, h2, e', he', hcost', hl'⟩ := R.star a ht.ha e he (by omega)
  refine ⟨e', he', by omega, ?_⟩
  intro w hwF hw
  apply hl'
  rcases matches_alt_iff.mp hw with h | h
  · have hw' : w ++ [] ∈ cf.F a a := by simpa using hwF
    have hk : rs cf.n a w = a := (word_ty R s1 ht h).1
    have := catM_spec R ht.ha ht.ha ht.ha hw' hk (fun m => hl w m h) (fun m => sub_imp h1 _ (bitOf_bit m))
    rw [List.append_nil] at this
    exact sub_imp h2 _ this
  · have := matches_eps_iff.mp h
    subst this
    exact sub_imp h1 _ (bitOf_bit hwF)

/-! ## Induction over the parser -/

def Pk (cf : Cfg) (cls : Nat) (r : Re) (k : Nat) : Prop := NEL r ∧ Sim cf cls r k

def Res (cf : Cfg) (cls : Nat) (r : Re) (rest : List Char) (budget : Nat) : Prop :=
  ∃ k, Pk cf cls r k ∧ k + rest.length ≤ budget

def Inv (cf : Cfg) (n : Nat) : Prop :=
  (∀ cs r rest, pAlt n cs = some (r, rest) → Res cf 2 r rest cs.length) ∧
  (∀ acc ka cs r rest, Pk cf 2 acc ka → pAltRest n acc cs = some (r, rest) → Res cf 2 r rest (ka + cs.length)) ∧
  (∀ acc ka cs r rest, (∀ x, acc = some x → Pk cf 1 x ka) → pCat n acc cs = some (r, rest) →
    Res cf 1 r rest (ka + cs.length)) ∧
  (∀ a ka cs r rest, Pk cf 0 a ka → pPost n a cs = some (r, rest) → Res cf 0 r rest (ka + cs.length)) ∧
  (∀ cs r rest, pAtom n cs = some (r, rest) → Res cf 0 r rest cs.length)

theorem res_getD (R : Rules cf) {acc : Option Re} {ka : Nat} (cs : List Char) (h : ∀ x, acc = some x → Pk cf 1 x ka) :
    Res cf 1 (acc.getD .eps) cs (ka + cs.length) := by
  cases acc with
  | none => exact ⟨0, ⟨⟨[], .eps⟩, sim_eps R⟩, by omega⟩
  | some x => exact ⟨ka, h x rfl, by omega⟩

theorem inv (R : Rules cf) : ∀ n, Inv cf n := by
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
        obtain ⟨k, g, l⟩ := iRest r1 k1 cs1 r rest ⟨g1.1, sim_up12 R g1.2⟩ h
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
              ⟨⟨w0, .altL hw0⟩, sim_alt R hacc.2 g1.2⟩ h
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
        exact res_getD R _ hacc
      | cons c cs' =>
        by_cases hbar : c = '|'
        · subst hbar
          simp [pCat] at h
          obtain ⟨rfl, rfl⟩ := h
          exact res_getD R _ hacc
        · by_cases hpar : c = ')'
          · subst hpar
            simp [pCat] at h
            obtain ⟨rfl, rfl⟩ := h
            exact res_getD R _ hacc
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
                    (by intro x hx; cases hx; exact ⟨g2.1, sim_mono (sim_up01 R g2.2) (by omega)⟩) h
                  exact ⟨k, g, by omega⟩
                | some y =>
                  obtain ⟨k, g, l⟩ := iCat (some (.cat y p)) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx
                        obtain ⟨u0, hu0⟩ := (hacc y rfl).1
                        obtain ⟨v0, hv0⟩ := g2.1
                        exact ⟨⟨u0 ++ v0, .cat hu0 hv0⟩, sim_cat R (hacc y rfl).2 g2.2 (hacc y rfl).1 g2.1⟩) h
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
          obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest ⟨⟨[], .starNil⟩, sim_star R ha.2⟩ h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨u0, hu0⟩ := ha.1
            obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
              ⟨⟨u0 ++ [], .cat hu0 .starNil⟩, sim_plus R ha.2 ha.1⟩ h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest ⟨⟨[], .altR .eps⟩, sim_opt R ha.2⟩ h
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
              exact ⟨k + 2, ⟨g.1, sim_paren R g.2⟩, by simp only [List.length_cons] at l ⊢; omega⟩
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
              exact ⟨1, ⟨⟨[c0], .set hc0⟩, sim_set R hb.2 (Nat.le_refl _)⟩,
                by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · simp at h
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨1, ⟨⟨[c], .set (by simp)⟩, sim_set R (by simp) (Nat.le_refl _)⟩,
                by simp only [List.length_cons]; omega⟩
            · simp at h

theorem parse_pk (R : Rules cf) {s : String} {r : Re} (h : parse s = some r) : ∃ k, Pk cf 2 r k ∧ k ≤ s.toList.length := by
  unfold parse at h
  split at h
  · rename_i r' heq
    cases h
    obtain ⟨k, g, l⟩ := (inv R _).1 _ _ _ heq
    exact ⟨k, g, by simpa using l⟩
  · cases h

/-! ## The lower bound -/

theorem lower (R : Rules cf) (s : String) (h : ∀ w, GrepX s w ↔ IsDivN cf.n w) : cf.K + 1 ≤ s.length := by
  have h0 : IsDivN cf.n ['0'] :=
    ⟨by simp, by intro ch hc; simp at hc; subst hc; simp [digits], by simp [binVal, dv0]⟩
  obtain ⟨r, hp, _⟩ := (h _).mpr h0
  have hr : ∀ w, Matches r w ↔ IsDivN cf.n w := by
    intro w
    constructor
    · intro hm; exact (h w).mp ⟨r, hp, hm⟩
    · intro hd
      obtain ⟨r', hp', hm⟩ := (h w).mpr hd
      rw [hp] at hp'
      cases hp'
      exact hm
  obtain ⟨k, ⟨_, hsim⟩, hk⟩ := parse_pk R hp
  have hlen : s.toList.length = s.length := String.length_toList
  false_or_by_contra
  rename_i hcon
  have hs : Sound cf r (fun z => z = []) (fun z => z = []) := by
    intro x hx w hw y hy
    subst hx; subst hy
    simpa using (hr w).mp hw
  have ht : TY cf (fun z => z = []) (fun z => z = []) 0 0 :=
    ⟨R.hn, R.hn, ⟨[], rfl⟩, ⟨[], rfl⟩, fun x hx => by subst hx; simp [rs], fun y hy => by subst hy; simp [rs]⟩
  obtain ⟨e, he, hcost, hl⟩ := hsim _ _ 0 0 hs ht (by omega)
  obtain ⟨t, ht1, ht2⟩ := R.nohit e he (by omega)
  obtain ⟨tF, tD⟩ := R.target_ok t ht1
  have := hl t tF ((hr t).mpr tD)
  rw [this] at ht2
  cases ht2

end BinGen
