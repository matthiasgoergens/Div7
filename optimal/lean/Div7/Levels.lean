import Div7.Double

/-!
# From the doubling step to a bound for the whole pattern

`HypC C f`: for every `i ∈ C` there is a closed walk at `i` inside `C` such
that every typed expression covering it has weight at least `f` on the edges
inside `C`.

* `hypC_single`: for one residue, the number of digits that loop there.
* `hypC_step`: `f(C) ≥ f(C - l0) + f(C - j) + (digits leading from l0 to j or back)`
  for some `l0 ≠ j` in `C`.
* `hv`: the least value that this recurrence allows; `hv_seven`: it is 241 for
  the seven residues.
* `div7_lower_241`: every pattern for the multiples of 7 has at least 241
  characters.
-/

namespace Div7

def Inside (C : List Nat) (i : Nat) (w : List Char) : Prop := ∀ u v, w = u ++ v → rs i u ∈ C

structure Walk (C : List Nat) (i : Nat) (w : List Char) : Prop where
  ne : w ≠ []
  dig : ∀ c ∈ w, c ∈ digits
  closed : rs i w = i
  inside : Inside C i w

theorem edge_fin : ∀ p ∈ List.range 7, ∀ q ∈ List.range 7, ∃ d ∈ digits, rs p [d] = q := by
  decide

theorem edge {p q : Nat} (hp : p < 7) (hq : q < 7) : ∃ d, d ∈ digits ∧ rs p [d] = q :=
  edge_fin p (List.mem_range.mpr hp) q (List.mem_range.mpr hq)

theorem inside_append {C : List Nat} {i : Nat} {w1 w2 : List Char} (h1 : Inside C i w1)
    (h2 : Inside C (rs i w1) w2) : Inside C i (w1 ++ w2) := by
  intro u v h
  rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, _⟩
  · rw [e1, rs_append]
    exact h2 a' v e2
  · exact h1 u c' e1

theorem inside_single {C : List Nat} {i : Nat} {d : Char} (hi : i ∈ C) (hi7 : i < 7)
    (h : rs i [d] ∈ C) : Inside C i [d] := by
  intro u v e
  cases u with
  | nil => rw [rs_nil hi7]; exact hi
  | cons c u' =>
    simp only [List.cons_append, List.cons.injEq] at e
    obtain ⟨rfl, e2⟩ := e
    have : u' = [] := by
      have := e2.symm
      simp at this
      exact this.1
    subst this
    exact h

theorem inside_nil {C : List Nat} {i : Nat} (hi : i ∈ C) (hi7 : i < 7) : Inside C i [] := by
  intro u v e
  have : u = [] := by
    have := e.symm
    simp at this
    exact this.1
  subst this
  rw [rs_nil hi7]; exact hi

theorem inside_pw {C : List Nat} {i : Nat} {w : List Char} (hi7 : i < 7) (hw : rs i w = i)
    (h : Inside C i w) (M : Nat) : Inside C i (pw w M) := by
  intro u1 u2 e
  obtain ⟨t1, t2, ht, hr⟩ := pw_states hi7 hw M u1 u2 e
  rw [hr]
  exact h t1 t2 ht

theorem dig_pw {w : List Char} (h : ∀ c ∈ w, c ∈ digits) : ∀ M, ∀ c ∈ pw w M, c ∈ digits := by
  intro M
  induction M with
  | zero => intro c hc; simp [pw] at hc
  | succ M ih =>
    intro c hc
    simp only [pw, List.mem_append] at hc
    rcases hc with hc | hc
    · exact h c hc
    · exact ih c hc

/-! ## Walks -/

/-- A closed walk at `i` inside `C` that reads every given (state, digit) pair. -/
theorem tour {C : List Nat} {i : Nat} (hi : i ∈ C) (h7 : ∀ c ∈ C, c < 7) :
    ∀ L : List (Nat × Char), (∀ p ∈ L, p.1 ∈ C ∧ p.2 ∈ digits ∧ rs p.1 [p.2] ∈ C) →
      ∃ W : List Char, (∀ c ∈ W, c ∈ digits) ∧ rs i W = i ∧ Inside C i W ∧ (L ≠ [] → W ≠ []) ∧
        ∀ p ∈ L, ∃ x y, W = x ++ p.2 :: y ∧ rs i x = p.1 := by
  have hi7 := h7 i hi
  intro L
  induction L with
  | nil =>
    intro _
    exact ⟨[], by simp, rs_nil hi7, inside_nil hi hi7, fun h => absurd rfl h, by simp⟩
  | cons e L ih =>
    intro hL
    obtain ⟨W0, hd0, hc0, hin0, _, hm0⟩ := ih (fun e' he' => hL e' (by simp [he']))
    obtain ⟨hs, hd2, ht⟩ := hL e (by simp)
    have hs7 := h7 _ hs
    have ht7 := h7 _ ht
    obtain ⟨d1, hd1, h1⟩ := edge hi7 hs7
    obtain ⟨d3, hd3, h3⟩ := edge ht7 hi7
    have h12 : rs i ([d1] ++ [e.2]) = rs e.1 [e.2] := by rw [rs_append, h1]
    have hpre : rs i ([d1] ++ [e.2] ++ [d3]) = i := by rw [rs_append, h12, h3]
    refine ⟨[d1] ++ [e.2] ++ [d3] ++ W0, ?_, ?_, ?_, ?_, ?_⟩
    · intro c hc
      simp only [List.mem_append, List.mem_singleton] at hc
      rcases hc with ((rfl | rfl) | rfl) | hc
      · exact hd1
      · exact hd2
      · exact hd3
      · exact hd0 c hc
    · rw [rs_append, hpre, hc0]
    · refine inside_append (inside_append (inside_append
        (inside_single hi hi7 (by rw [h1]; exact hs)) ?_) ?_) ?_
      · rw [h1]; exact inside_single hs hs7 ht
      · rw [h12]; exact inside_single ht ht7 (by rw [h3]; exact hi)
      · rw [hpre]; exact hin0
    · intro _; simp
    · intro e' he'
      rcases List.mem_cons.mp he' with rfl | he'
      · exact ⟨[d1], [d3] ++ W0, by simp, h1⟩
      · obtain ⟨x, y, hW, hx⟩ := hm0 e' he'
        refine ⟨[d1] ++ [e.2] ++ [d3] ++ x, y, ?_, ?_⟩
        · rw [hW]; simp
        · rw [rs_append, hpre, hx]

/-- The walk of the next level: a given walk, preceded by a high power of each `wk l`. -/
theorem build {C : List Nat} {fv : Nat → Nat} {i : Nat} {an : Nat → Nat} {wk : Nat → List Char}
    (M : Nat) (hi : i ∈ C) (hi7 : i < 7)
    (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) (hdig : ∀ l ∈ C, ∀ c ∈ wk l, c ∈ digits)
    {Wb : List Char} (hbd : ∀ c ∈ Wb, c ∈ digits) (hbc : rs i Wb = i) (hbi : Inside C i Wb) :
    ∀ L : List Nat, (∀ l ∈ L, l ∈ C) →
      ∃ W : List Char, (∀ c ∈ W, c ∈ digits) ∧ rs i W = i ∧ Inside C i W ∧ (L ≠ [] → W ≠ []) ∧
        (∃ pre, W = pre ++ Wb ∧ rs i pre = i) ∧
        ∀ l ∈ L, ∃ p q, W = p ++ pw (wk l) M ++ q ∧ rs i p = an l := by
  intro L
  induction L with
  | nil =>
    intro _
    exact ⟨Wb, hbd, hbc, hbi, fun h => absurd rfl h, ⟨[], by simp, rs_nil hi7⟩, by simp⟩
  | cons l L ih =>
    intro hL
    obtain ⟨W0, hd0, hc0, hin0, _, ⟨pre0, hpre0, hpre0s⟩, hm0⟩ :=
      ih (fun l' hl' => hL l' (by simp [hl']))
    have hl : l ∈ C := hL l (by simp)
    have g := hyp l hl
    obtain ⟨d1, hd1, h1⟩ := edge hi7 g.lt
    obtain ⟨d2, hd2, h2⟩ := edge g.lt hi7
    have hanC : an l ∈ C := by
      have := (g.inside [] (wk l) rfl).1
      rwa [rs_nil g.lt] at this
    have hpre : rs i ([d1] ++ (pw (wk l) M ++ [d2])) = i := by
      rw [rs_append, h1, rs_append, rs_pw g.lt g.closed, h2]
    refine ⟨[d1] ++ (pw (wk l) M ++ [d2]) ++ W0, ?_, ?_, ?_, ?_, ?_, ?_⟩
    · intro c hc
      simp only [List.mem_append, List.mem_singleton] at hc
      rcases hc with (rfl | hc | rfl) | hc
      · exact hd1
      · exact dig_pw (hdig l hl) M c hc
      · exact hd2
      · exact hd0 c hc
    · rw [rs_append, hpre, hc0]
    · refine inside_append (inside_append (inside_single hi hi7 (by rw [h1]; exact hanC)) ?_) ?_
      · rw [h1]
        refine inside_append (inside_pw g.lt g.closed (fun u v e => (g.inside u v e).1) M) ?_
        rw [rs_pw g.lt g.closed]
        exact inside_single hanC g.lt (by rw [h2]; exact hi)
      · rw [hpre]; exact hin0
    · intro _; simp
    · refine ⟨[d1] ++ (pw (wk l) M ++ [d2]) ++ pre0, ?_, ?_⟩
      · rw [hpre0]; simp [List.append_assoc]
      · rw [rs_append, hpre, hpre0s]
    · intro l' hl'
      rcases List.mem_cons.mp hl' with rfl | hl'
      · exact ⟨[d1], [d2] ++ W0, by simp [List.append_assoc], h1⟩
      · obtain ⟨p, q, hW, hp⟩ := hm0 l' hl'
        refine ⟨[d1] ++ (pw (wk l) M ++ [d2]) ++ p, q, ?_, ?_⟩
        · rw [hW]; simp [List.append_assoc]
        · rw [rs_append, hpre, hp]

/-! ## Levels -/

def HypC (C : List Nat) (f : Nat) : Prop := ∀ i ∈ C, ∃ w, Walk C i w ∧ HardC C f i w

theorem hypC_step {C : List Nat} (hnd : C.Nodup) (h7 : ∀ c ∈ C, c < 7) (hlen : 2 ≤ C.length)
    (fv : Nat → Nat) (hrec : ∀ l ∈ C, HypC (C.erase l) (fv l)) {Fb : Nat}
    (hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → Fb ≤ fv l0 + fv j + (rpairs l0 j).length) :
    HypC C Fb := by
  intro i hi
  have ex : ∀ l, ∃ x : Nat × List Char,
      l ∈ C → GoodC C (fv l) l x.1 x.2 ∧ ∀ c ∈ x.2, c ∈ digits := by
    intro l
    by_cases hl : l ∈ C
    · have hlen' : 1 ≤ (C.erase l).length := by
        rw [List.length_erase_of_mem hl]; omega
      cases hC' : C.erase l with
      | nil => rw [hC'] at hlen'; simp at hlen'
      | cons i0 rest =>
        have hi0 : i0 ∈ C.erase l := by rw [hC']; simp
        have hi0C : i0 ∈ C := List.mem_of_mem_erase hi0
        obtain ⟨w, hw, hh⟩ := hrec l hl i0 hi0
        refine ⟨(i0, w), fun _ => ⟨⟨h7 i0 hi0C, hw.ne, hw.closed, ?_, hh⟩, hw.dig⟩⟩
        intro u v e
        have := hnd.mem_erase_iff.mp (hw.inside u v e)
        exact ⟨this.2, this.1⟩
    · exact ⟨(0, []), fun hl' => absurd hl' hl⟩
  let an : Nat → Nat := fun l => (Classical.choose (ex l)).1
  let wk : Nat → List Char := fun l => (Classical.choose (ex l)).2
  have hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l) :=
    fun l hl => (Classical.choose_spec (ex l) hl).1
  have hdig : ∀ l ∈ C, ∀ c ∈ wk l, c ∈ digits := fun l hl => (Classical.choose_spec (ex l) hl).2
  have hCne : C ≠ [] := by
    intro hC; rw [hC] at hi; simp at hi
  -- a walk through all pairs on edges between two residues of `C`
  let allp : List (Nat × Char) := C.flatMap (fun l0 => C.flatMap (fun j => rpairs l0 j))
  have hallp : ∀ p ∈ allp, p.1 ∈ C ∧ p.2 ∈ digits ∧ rs p.1 [p.2] ∈ C := by
    intro p hp
    obtain ⟨l0, hl0, hp⟩ := List.mem_flatMap.mp hp
    obtain ⟨j, hj, hp⟩ := List.mem_flatMap.mp hp
    rcases rpairs_mem hp with ⟨h1, h2, h3⟩ | ⟨h1, h2, h3⟩
    · exact ⟨by rw [h1]; exact hl0, h2, by rw [h1, h3]; exact hj⟩
    · exact ⟨by rw [h1]; exact hj, h2, by rw [h1, h3]; exact hl0⟩
  obtain ⟨Wb, hbd, hbc, hbi, _, hbm⟩ := tour hi h7 allp hallp
  obtain ⟨W, hd, hc, hin, hne, ⟨pre, hpre, hpres⟩, hm⟩ :=
    build (thr Fb) hi (h7 i hi) hyp hdig hbd hbc hbi C (fun _ hl => hl)
  refine ⟨W, ⟨hne hCne, hd, hc, hin⟩, ?_⟩
  intro E k a b hs ha ht hcov
  by_cases hk : Fb ≤ k
  · exact hk
  · obtain ⟨p0, q0, hmt, hp0⟩ := hcov
    refine main_step hnd h7 hyp hCne hFb hs ha ht (fun l hl => ?_) (fun l0 hl0 j hj p hp => ?_)
    · obtain ⟨p, q, hW, hp⟩ := hm l hl
      have hc2 : Cov E a (an l) (pw (wk l) (thr Fb)) := by
        refine ⟨p0 ++ p, q ++ q0, ?_, by rw [rs_append, hp0, hp]⟩
        rw [hW] at hmt
        simpa [List.append_assoc] using hmt
      exact cov_pw_le hc2 (thr_mono (by omega))
    · have hpa : p ∈ allp :=
        List.mem_flatMap.mpr ⟨l0, hl0, List.mem_flatMap.mpr ⟨j, hj, hp⟩⟩
      obtain ⟨x, y, hWb, hx⟩ := hbm p hpa
      refine ⟨p0 ++ pre ++ x, y ++ q0, ?_, ?_⟩
      · rw [hpre, hWb] at hmt
        simpa [List.append_assoc] using hmt
      · rw [List.append_assoc, rs_append, hp0, rs_append, hpres, hx]

/-- The loops at `c`, as (state, digit) pairs. -/
def loops (c : Nat) : List (Nat × Char) :=
  (digits.filter (fun d => rs c [d] = c)).map (fun d => (c, d))

theorem loops_fin : ∀ c ∈ List.range 7, (loops c).Nodup ∧ loops c ≠ [] := by decide

theorem hypC_single {c : Nat} (hc : c < 7) : HypC [c] (loops c).length := by
  intro i hi
  have hic : i = c := by simpa using hi
  subst hic
  have hfin := loops_fin i (List.mem_range.mpr hc)
  have hmem : ∀ p ∈ loops i, p.1 = i ∧ p.2 ∈ digits ∧ rs i [p.2] = i := by
    intro p hp
    obtain ⟨d, hd, rfl⟩ := List.mem_map.mp hp
    have := List.mem_filter.mp hd
    exact ⟨rfl, this.1, by simpa using this.2⟩
  obtain ⟨W, hd, hcl, hin, hne, hm⟩ := tour hi (fun c hc' => by
    have : c = i := by simpa using hc'
    rw [this]; exact hc) (loops i) (fun p hp => by
      obtain ⟨h1, h2, h3⟩ := hmem p hp
      exact ⟨by rw [h1]; simp, h2, by rw [h1, h3]; simp⟩)
  refine ⟨W, ⟨hne hfin.2, hd, hcl, hin⟩, ?_⟩
  intro E k a b hs ha ht hcov
  obtain ⟨p0, q0, hmt, hp0⟩ := hcov
  refine szp_pairs hs b ha ht (loops i) hfin.1 (fun p hp => ?_)
  obtain ⟨h1, _, h3⟩ := hmem p hp
  obtain ⟨x, y, hW, hx⟩ := hm p hp
  refine ⟨⟨p0 ++ x, y ++ q0, ?_, by rw [rs_append, hp0, hx]⟩, ?_⟩
  · rw [hW] at hmt
    simpa [List.append_assoc] using hmt
  · rw [h1, h3]; exact ⟨by simp, by simp⟩

/-! ## The bound as a function of the set of residues -/

def lmin : List Nat → Nat
  | [] => 0
  | [x] => x
  | x :: y :: xs => min x (lmin (y :: xs))

theorem lmin_le : ∀ (L : List Nat) (x : Nat), x ∈ L → lmin L ≤ x := by
  intro L
  induction L with
  | nil => intro x hx; simp at hx
  | cons a t ih =>
    intro x hx
    cases t with
    | nil =>
      have : x = a := by simpa using hx
      rw [this]; simp [lmin]
    | cons b t' =>
      simp only [lmin]
      rcases List.mem_cons.mp hx with rfl | hx
      · exact Nat.min_le_left _ _
      · exact Nat.le_trans (Nat.min_le_right _ _) (ih x hx)

/-- All sums `f(C - l0) + f(C - j) + (pairs between l0 and j)`. -/
def terms (gs : List (Nat × Nat)) : List Nat :=
  gs.flatMap (fun a => (gs.filter (fun b => b.1 != a.1)).map
    (fun b => a.2 + b.2 + (rpairs a.1 b.1).length))

def hv : Nat → List Nat → Nat
  | 0, _ => 0
  | n + 1, C =>
    if C.length ≤ 1 then (loops (C.headD 0)).length
    else lmin (terms (C.map (fun l => (l, hv n (C.erase l)))))

theorem hv_hyp : ∀ (n : Nat) (C : List Nat), C.Nodup → (∀ c ∈ C, c < 7) → C.length = n + 1 →
    HypC C (hv (n + 1) C) := by
  intro n
  induction n with
  | zero =>
    intro C _ h7 hlen
    match C, hlen, h7 with
    | [c], _, h7 =>
      have : hv 1 [c] = (loops c).length := by simp [hv]
      rw [this]
      exact hypC_single (h7 c (by simp))
  | succ n ih =>
    intro C hnd h7 hlen
    refine hypC_step hnd h7 (by omega) (fun l => hv (n + 1) (C.erase l)) (fun l hl => ?_) ?_
    · exact ih (C.erase l) (hnd.erase l) (fun c hc => h7 c (List.mem_of_mem_erase hc))
        (by rw [List.length_erase_of_mem hl]; omega)
    · intro l0 hl0 j hj hne
      have hlen2 : ¬ C.length ≤ 1 := by omega
      have : hv (n + 1 + 1) C =
          lmin (terms (C.map (fun l => (l, hv (n + 1) (C.erase l))))) := by
        simp [hv, hlen2]
      rw [this]
      refine lmin_le _ _ ?_
      refine List.mem_flatMap.mpr ⟨(l0, hv (n + 1) (C.erase l0)),
        List.mem_map.mpr ⟨l0, hl0, rfl⟩, ?_⟩
      refine List.mem_map.mpr ⟨(j, hv (n + 1) (C.erase j)), List.mem_filter.mpr
        ⟨List.mem_map.mpr ⟨j, hj, rfl⟩, by simpa using fun h => hne h.symm⟩, rfl⟩

/-! ## The whole pattern -/

theorem lower_of_hyp {f : Nat} (hyp : HypC (List.range 7) f) (s : String)
    (h : ∀ w, GrepX s w ↔ IsDiv7 w) : f ≤ s.length := by
  have h0 : IsDiv7 ['0'] := by decide
  obtain ⟨r, hp, _⟩ := (h _).mpr h0
  have hr : ∀ w, Matches r w ↔ IsDiv7 w := by
    intro w
    constructor
    · intro hm; exact (h w).mp ⟨r, hp, hm⟩
    · intro hd
      obtain ⟨r', hp', hm⟩ := (h w).mpr hd
      rw [hp] at hp'
      cases hp'
      exact hm
  obtain ⟨k, hs, hk⟩ := parse_sz hp
  obtain ⟨W, hW, hard⟩ := hyp 0 (by decide)
  have hdiv : IsDiv7 W := ⟨hW.ne, hW.dig, hW.closed⟩
  have ht : Typed r 0 0 := fun w hw => isDiv7_rs ((hr w).mp hw)
  have := hard r k 0 0 (szp_of_sz hs 0 0 (by decide) ht) (by decide) ht
    ⟨[], [], by simpa using (hr W).mpr hdiv, rs_nil (by decide)⟩
  omega

set_option maxRecDepth 100000 in
theorem hv_seven : hv 7 (List.range 7) = 241 := by decide +kernel

/-- Every pattern that `grep -x -E` matches exactly against the multiples of 7
has at least 241 characters. -/
theorem div7_lower_241 (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 241 ≤ s.length := by
  have := hv_hyp 6 (List.range 7) (by decide) (fun c hc => List.mem_range.mp hc) (by decide)
  rw [hv_seven] at this
  exact lower_of_hyp this s h

end Div7
