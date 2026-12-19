import Div7.Double

/-!
# From the doubling step to a bound for the whole pattern

`Hyp n f`: for every set `C` of `n` residues and every `i ∈ C` there is a
closed walk at `i` inside `C` such that every typed expression covering it has
at least `f` atoms.

* `hyp_step`: `Hyp n f → Hyp (n + 1) (2 * f)`.
* `hyp_one`: `Hyp 1 1`.
* `hyp_three`: `Hyp 3 9` (a walk through all nine edges needs nine atoms).
* `lower_of_hyp`: `Hyp 7 f` gives `f ≤` length of every pattern for the
  multiples of 7.
* `div7_lower_144`: at least 144 characters.
-/

namespace Div7

def Inside (C : List Nat) (i : Nat) (w : List Char) : Prop := ∀ u v, w = u ++ v → rs i u ∈ C

structure Walk (C : List Nat) (i : Nat) (w : List Char) : Prop where
  ne : w ≠ []
  dig : ∀ c ∈ w, c ∈ digits
  closed : rs i w = i
  inside : Inside C i w

def Hyp (n f : Nat) : Prop :=
  ∀ C : List Nat, C.Nodup → C.length = n → (∀ c ∈ C, c < 7) → ∀ i ∈ C,
    ∃ w, Walk C i w ∧ Hard f i w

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

/-! ## The walk of the next level -/

theorem build {C : List Nat} {f i : Nat} {an : Nat → Nat} {wk : Nat → List Char} (M : Nat)
    (hi : i ∈ C) (hi7 : i < 7)
    (hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l)) (hdig : ∀ l ∈ C, ∀ c ∈ wk l, c ∈ digits) :
    ∀ L : List Nat, (∀ l ∈ L, l ∈ C) →
      ∃ W : List Char, (∀ c ∈ W, c ∈ digits) ∧ rs i W = i ∧ Inside C i W ∧ (L ≠ [] → W ≠ []) ∧
        ∀ l ∈ L, ∃ p q, W = p ++ pw (wk l) M ++ q ∧ rs i p = an l := by
  intro L
  induction L with
  | nil =>
    intro _
    exact ⟨[], by simp, rs_nil hi7, inside_nil hi hi7, fun h => absurd rfl h, by simp⟩
  | cons l L ih =>
    intro hL
    obtain ⟨W0, hd0, hc0, hin0, _, hm0⟩ := ih (fun l' hl' => hL l' (by simp [hl']))
    have hl : l ∈ C := hL l (by simp)
    have g := hyp l hl
    obtain ⟨d1, hd1, h1⟩ := edge hi7 g.lt
    obtain ⟨d2, hd2, h2⟩ := edge g.lt hi7
    have hanC : an l ∈ C := by
      have := (g.inside [] (wk l) rfl).1
      rwa [rs_nil g.lt] at this
    have hpre : rs i ([d1] ++ (pw (wk l) M ++ [d2])) = i := by
      rw [rs_append, h1, rs_append, rs_pw g.lt g.closed, h2]
    refine ⟨[d1] ++ (pw (wk l) M ++ [d2]) ++ W0, ?_, ?_, ?_, ?_, ?_⟩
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
    · intro l' hl'
      rcases List.mem_cons.mp hl' with rfl | hl'
      · exact ⟨[d1], [d2] ++ W0, by simp [List.append_assoc], h1⟩
      · obtain ⟨p, q, hW, hp⟩ := hm0 l' hl'
        refine ⟨[d1] ++ (pw (wk l) M ++ [d2]) ++ p, q, ?_, ?_⟩
        · rw [hW]; simp [List.append_assoc]
        · rw [rs_append, hpre, hp]

theorem hyp_step {n f : Nat} (hn : 1 ≤ n) (h : Hyp n f) : Hyp (n + 1) (2 * f) := by
  intro C hnd hlen h7 i hi
  have ex : ∀ l, ∃ x : Nat × List Char,
      l ∈ C → Good1 C f l x.1 x.2 ∧ ∀ c ∈ x.2, c ∈ digits := by
    intro l
    by_cases hl : l ∈ C
    · have hlen' : (C.erase l).length = n := by
        rw [List.length_erase_of_mem hl]; omega
      cases hC' : C.erase l with
      | nil => rw [hC'] at hlen'; simp at hlen'; omega
      | cons i0 rest =>
        have hi0 : i0 ∈ C.erase l := by rw [hC']; simp
        have hi0C : i0 ∈ C := List.mem_of_mem_erase hi0
        obtain ⟨w, hw, hh⟩ := h (C.erase l) (hnd.erase l) hlen'
          (fun c hc => h7 c (List.mem_of_mem_erase hc)) i0 hi0
        refine ⟨(i0, w), fun _ => ⟨⟨h7 i0 hi0C, hw.ne, hw.closed, ?_, hh⟩, hw.dig⟩⟩
        intro u v e
        have := hnd.mem_erase_iff.mp (hw.inside u v e)
        exact ⟨this.2, this.1⟩
    · exact ⟨(0, []), fun hl' => absurd hl' hl⟩
  let an : Nat → Nat := fun l => (Classical.choose (ex l)).1
  let wk : Nat → List Char := fun l => (Classical.choose (ex l)).2
  have hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l) := fun l hl => (Classical.choose_spec (ex l) hl).1
  have hdig : ∀ l ∈ C, ∀ c ∈ wk l, c ∈ digits := fun l hl => (Classical.choose_spec (ex l) hl).2
  have hCne : C ≠ [] := by
    intro hC; rw [hC] at hi; simp at hi
  obtain ⟨W, hd, hc, hin, hne, hm⟩ :=
    build (thr (2 * f)) hi (h7 i hi) hyp hdig C (fun _ hl => hl)
  refine ⟨W, ⟨hne hCne, hd, hc, hin⟩, ?_⟩
  intro E k a b hs ha ht hcov
  by_cases hk : 2 * f ≤ k
  · exact hk
  · refine main_step hyp hCne hs ha ht (fun l hl => ?_)
    obtain ⟨p0, q0, hmt, hp0⟩ := hcov
    obtain ⟨p, q, hW, hp⟩ := hm l hl
    have hc2 : Cov E a (an l) (pw (wk l) (thr (2 * f))) := by
      refine ⟨p0 ++ p, q ++ q0, ?_, by rw [rs_append, hp0, hp]⟩
      rw [hW] at hmt
      simpa [List.append_assoc] using hmt
    exact cov_pw_le hc2 (thr_mono (by omega))

/-! ## Base cases -/

theorem hyp_one : Hyp 1 1 := by
  intro C _ hlen h7 i hi
  have hi7 := h7 i hi
  obtain ⟨d, hd, h1⟩ := edge hi7 hi7
  refine ⟨[d], ⟨by simp, by simpa using hd, h1, inside_single hi hi7 (by rw [h1]; exact hi)⟩, ?_⟩
  intro E k a b hs _ _ hcov
  obtain ⟨p, q, hm, _⟩ := hcov
  by_cases hk : k = 0
  · have := sz_zero hs hk _ hm
    simp at this
  · omega

/-- The edge `(s, t)` is used by a word of `E` started in `a`. -/
def Edge (E : Re) (a : Nat) (e : Nat × Nat) : Prop :=
  ∃ x c y, Matches E (x ++ c :: y) ∧ rs a x = e.1 ∧ rs a (x ++ [c]) = e.2

theorem edges_le : ∀ {E : Re} {k : Nat}, Sz E k → ∀ a b, a < 7 → Typed E a b →
    ∀ L : List (Nat × Nat), L.Nodup → (∀ e ∈ L, Edge E a e) → L.length ≤ k := by
  intro E k h
  induction h with
  | eps =>
    intro a b _ _ L _ hL
    cases L with
    | nil => simp
    | cons e _ =>
      obtain ⟨x, c, y, hm, _⟩ := hL e (by simp)
      have := matches_eps_iff.mp hm
      simp at this
  | set S =>
    intro a b ha ht L hnd hL
    have hall : ∀ e ∈ L, e = (a, b) := by
      intro e he
      obtain ⟨x, c, y, hm, h1, h2⟩ := hL e he
      obtain ⟨c', hw, hc'⟩ := matches_set_iff.mp hm
      have hx : x = [] := by
        cases x with
        | nil => rfl
        | cons _ _ => simp at hw
      subst hx
      simp only [List.nil_append, List.cons.injEq] at hw
      obtain ⟨rfl, rfl⟩ := hw
      rw [rs_nil ha] at h1
      have := ht _ hm
      simp only [List.nil_append] at h2 this
      rw [this] at h2
      exact Prod.ext h1.symm h2.symm
    cases L with
    | nil => simp
    | cons e1 L1 =>
      cases L1 with
      | nil => simp
      | cons e2 _ =>
        have h1 := hall e1 (by simp)
        have h2 := hall e2 (by simp)
        rw [h1, h2] at hnd
        simp at hnd
  | @cat F G ka kb _ _ ihF ihG =>
    intro a b ha ht L hnd hL
    by_cases hFn : ∃ x, Matches F x
    · by_cases hGn : ∃ y, Matches G y
      · obtain ⟨k, hk7, hF, hG⟩ := typed_cat_split ht hFn hGn
        refine split_count (Edge F a) (Edge G k) ka kb
          (fun G' hG' hA => ihF a k ha hF G' hG' hA)
          (fun G' hG' hB => ihG k b hk7 hG G' hG' hB) L hnd (fun e he => ?_)
        obtain ⟨x, c, y, hm, h1, h2⟩ := hL e he
        obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hm
        have hk : rs a u = k := hF u hu
        rcases List.append_eq_append_iff.mp huv with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
        · -- u = x ++ a', c :: y = a' ++ v
          cases a' with
          | nil =>
            simp only [List.append_nil, List.nil_append] at e1 e2
            right
            refine ⟨[], c, y, by rw [List.nil_append, e2]; exact hv, ?_, ?_⟩
            · rw [rs_nil hk7, ← hk, e1]; exact h1
            · rw [rs_append] at h2
              rw [List.nil_append, ← hk, e1]; exact h2
          | cons c2 a'' =>
            simp only [List.cons_append, List.cons.injEq] at e2
            obtain ⟨rfl, _⟩ := e2
            left
            exact ⟨x, c, a'', by rw [← e1]; exact hu, h1, h2⟩
        · -- x = u ++ c', v = c' ++ c :: y
          right
          refine ⟨c', c, y, by rw [← e2]; exact hv, ?_, ?_⟩
          · rw [← hk, ← rs_append, ← e1]; exact h1
          · rw [← hk, ← rs_append, ← List.append_assoc, ← e1]; exact h2
      · cases L with
        | nil => simp
        | cons e _ =>
          obtain ⟨x, c, y, hm, _⟩ := hL e (by simp)
          obtain ⟨u, v, _, _, hv⟩ := matches_cat_iff.mp hm
          exact absurd ⟨v, hv⟩ hGn
    · cases L with
      | nil => simp
      | cons e _ =>
        obtain ⟨x, c, y, hm, _⟩ := hL e (by simp)
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hm
        exact absurd ⟨u, hu⟩ hFn
  | @alt F G ka kb _ _ ihF ihG =>
    intro a b ha ht L hnd hL
    refine split_count (Edge F a) (Edge G a) ka kb
      (fun G' hG' hA => ihF a b ha (fun w hw => ht w (.altL hw)) G' hG' hA)
      (fun G' hG' hB => ihG a b ha (fun w hw => ht w (.altR hw)) G' hG' hB) L hnd (fun e he => ?_)
    obtain ⟨x, c, y, hm, h1, h2⟩ := hL e he
    rcases matches_alt_iff.mp hm with hm | hm
    · exact .inl ⟨x, c, y, hm, h1, h2⟩
    · exact .inr ⟨x, c, y, hm, h1, h2⟩
  | @star F k _ ihF =>
    intro a b ha ht L hnd hL
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    refine ihF b b ha hF L hnd (fun e he => ?_)
    obtain ⟨x, c, y, hm, h1, h2⟩ := hL e he
    obtain ⟨u, a', b', v, hu, hab, _, e1, _⟩ := star_dec x c y hm
    have hu' : rs b u = b := ht u hu
    refine ⟨a', c, b', hab, ?_, ?_⟩
    · rw [← h1, e1, rs_append, hu']
    · rw [← h2, e1, List.append_assoc, rs_append b u, hu']
  | @plus F k _ ihF =>
    intro a b ha ht L hnd hL
    cases L with
    | nil => simp
    | cons e0 L0 =>
      have hFn : ∃ x, Matches F x := by
        obtain ⟨x, c, y, hm, _⟩ := hL e0 (by simp)
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hm
        exact ⟨u, hu⟩
      obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      refine ihF b b ha hF _ hnd (fun e he => ?_)
      obtain ⟨x, c, y, hm, h1, h2⟩ := hL e he
      obtain ⟨u, a', b', v, hu, hab, _, e1, _⟩ := plus_dec x c y hm
      have hu' : rs b u = b := typed_star_mk ha hF u hu
      refine ⟨a', c, b', hab, ?_, ?_⟩
      · rw [← h1, e1, rs_append, hu']
      · rw [← h2, e1, List.append_assoc, rs_append b u, hu']
  | @mono E k k' _ hle ih =>
    intro a b ha ht L hnd hL
    exact Nat.le_trans (ih a b ha ht L hnd hL) hle

/-- A closed walk through a given list of edges. -/
theorem tour {C : List Nat} {i : Nat} (hi : i ∈ C) (h7 : ∀ c ∈ C, c < 7) :
    ∀ L : List (Nat × Nat), (∀ e ∈ L, e.1 ∈ C ∧ e.2 ∈ C) →
      ∃ W : List Char, (∀ c ∈ W, c ∈ digits) ∧ rs i W = i ∧ Inside C i W ∧ (L ≠ [] → W ≠ []) ∧
        ∀ e ∈ L, ∃ x c y, W = x ++ c :: y ∧ rs i x = e.1 ∧ rs i (x ++ [c]) = e.2 := by
  have hi7 := h7 i hi
  intro L
  induction L with
  | nil =>
    intro _
    exact ⟨[], by simp, rs_nil hi7, inside_nil hi hi7, fun h => absurd rfl h, by simp⟩
  | cons e L ih =>
    intro hL
    obtain ⟨W0, hd0, hc0, hin0, _, hm0⟩ := ih (fun e' he' => hL e' (by simp [he']))
    obtain ⟨hs, ht⟩ := hL e (by simp)
    have hs7 := h7 _ hs
    have ht7 := h7 _ ht
    obtain ⟨d1, hd1, h1⟩ := edge hi7 hs7
    obtain ⟨d2, hd2, h2⟩ := edge hs7 ht7
    obtain ⟨d3, hd3, h3⟩ := edge ht7 hi7
    have h12 : rs i ([d1] ++ [d2]) = e.2 := by rw [rs_append, h1, h2]
    have hpre : rs i ([d1] ++ [d2] ++ [d3]) = i := by rw [rs_append, h12, h3]
    refine ⟨[d1] ++ [d2] ++ [d3] ++ W0, ?_, ?_, ?_, ?_, ?_⟩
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
      · rw [h1]; exact inside_single hs hs7 (by rw [h2]; exact ht)
      · rw [h12]; exact inside_single ht ht7 (by rw [h3]; exact hi)
      · rw [hpre]; exact hin0
    · intro _; simp
    · intro e' he'
      rcases List.mem_cons.mp he' with rfl | he'
      · exact ⟨[d1], d2, [d3] ++ W0, by simp, h1, h12⟩
      · obtain ⟨x, c, y, hW, hx, hxc⟩ := hm0 e' he'
        refine ⟨[d1] ++ [d2] ++ [d3] ++ x, c, y, ?_, ?_, ?_⟩
        · rw [hW]; simp
        · rw [rs_append, hpre, hx]
        · rw [List.append_assoc, rs_append, hpre, hxc]

theorem hyp_three : Hyp 3 9 := by
  intro C hnd hlen h7 i hi
  match C, hnd, hlen, h7, hi with
  | [c1, c2, c3], hnd, _, h7, hi =>
    have hne : c1 ≠ c2 ∧ c1 ≠ c3 ∧ c2 ≠ c3 := by
      simp at hnd
      omega
    let L : List (Nat × Nat) :=
      [(c1, c1), (c1, c2), (c1, c3), (c2, c1), (c2, c2), (c2, c3), (c3, c1), (c3, c2), (c3, c3)]
    have hLnd : L.Nodup := by
      simp [L]
      omega
    have hLC : ∀ e ∈ L, e.1 ∈ [c1, c2, c3] ∧ e.2 ∈ [c1, c2, c3] := by
      intro e he
      simp [L] at he
      rcases he with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;> simp
    obtain ⟨W, hd, hc, hin, hne', hm⟩ := tour hi h7 L hLC
    refine ⟨W, ⟨hne' (by simp [L]), hd, hc, hin⟩, ?_⟩
    intro E k a b hs ha ht hcov
    obtain ⟨p0, q0, hmt, hp0⟩ := hcov
    have := edges_le hs a b ha ht L hLnd (fun e he => by
      obtain ⟨x, c, y, hW, hx, hxc⟩ := hm e he
      refine ⟨p0 ++ x, c, y ++ q0, ?_, by rw [rs_append, hp0, hx], ?_⟩
      · rw [hW] at hmt
        simpa [List.append_assoc] using hmt
      · rw [List.append_assoc, rs_append, hp0, hxc])
    simpa [L] using this

/-! ## The whole pattern -/

theorem lower_of_hyp {f : Nat} (hyp : Hyp 7 f) (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) :
    f ≤ s.length := by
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
  obtain ⟨W, hW, hard⟩ := hyp (List.range 7) (by decide) (by decide)
    (fun c hc => List.mem_range.mp hc) 0 (by decide)
  have hdiv : IsDiv7 W := ⟨hW.ne, hW.dig, hW.closed⟩
  have ht : Typed r 0 0 := fun w hw => isDiv7_rs ((hr w).mp hw)
  have := hard r k 0 0 hs (by decide) ht ⟨[], [], by simpa using (hr W).mpr hdiv, rs_nil (by decide)⟩
  omega

theorem hyp_seven_64 : Hyp 7 64 :=
  hyp_step (by decide) (hyp_step (by decide) (hyp_step (by decide) (hyp_step (by decide)
    (hyp_step (by decide) (hyp_step (by decide) hyp_one)))))

theorem hyp_seven_144 : Hyp 7 144 :=
  hyp_step (by decide) (hyp_step (by decide) (hyp_step (by decide) (hyp_step (by decide) hyp_three)))

/-- Every pattern that `grep -x -E` matches exactly against the multiples of 7
has at least 144 atoms, hence at least 144 characters. -/
theorem div7_lower_144 (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 144 ≤ s.length :=
  lower_of_hyp hyp_seven_144 s h

end Div7
