import Div7.Double

/-!
# From the doubling step to a bound for the whole pattern

`HypC C f`: for every `i ∈ C` there is a closed walk at `i` inside `C` such
that every typed expression covering it has weight at least `f` on the edges
inside `C`.

* `hypC_single`: for one residue, the number of digits that loop there, plus one for the `*`.
* `star_step`, `body_step`: the body of a star that covers the walk of the level already
  has the weight of the two parts and the edges between them.
* `atom_step`, `top_all`: that body is a group, so the star costs one operator and two
  parentheses that neither part has counted, unless the same star is also the star of
  the part without `j`; then the two share the parentheses.
* `hypC_step`: `f(C) ≥ f(C - l0) + g(C - j) + (digits leading from l0 to j or back) + 3`
  for some `l0 ≠ j` in `C`, where `g` is `f` less the two parentheses when the part has
  more than one residue.
* `hv`: the least value that this recurrence allows, less two; `hv_seven`: it is 430 for
  the seven residues.
* `div7_lower_432`: every pattern for the multiples of 7 has at least 432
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

/-! ## One more operator for every level -/

section Top

variable {C : List Nat} {fv : Nat → Nat} {an : Nat → Nat} {wk : Nat → List Char}

/-- The body of a star that covers a block of every walk of the level below and reads all the
edges already has the weight of the two parts and the edges between them.  When the rounds
of the star cut the block of `wk j`, the body without the cut-out part has rounds that avoid
`j` and a word that visits `j`, so it has an operator to spare (`szb_drop`). -/
theorem star_step (hnd : C.Nodup) (h7 : ∀ c ∈ C, c < 7)
    (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) (hC : C ≠ []) {Fb e : Nat}
    (he : ∀ j ∈ C, (if (C.erase j).length ≤ 1 then 1 else 3) ≤ e + 1)
    (hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → Fb + e ≤ fv l0 + fv j + (rpairs l0 j).length)
    {t : Bool} {Q : Re} {q c : Nat} (hs : SzB (inC C) t Q c q) (hc : c < 7)
    (ht : Typed Q c c)
    (hbig : ∀ l ∈ C, Cov (.star Q) c (an l) (pw (wk l) (3 * thr Fb)))
    (huse : ∀ l0 ∈ C, ∀ j ∈ C, ∀ p ∈ rpairs l0 j, PairUse Q c p) : Fb ≤ q := by
  by_cases hq : Fb ≤ q
  · exact hq
  have hqT : thr q ≤ thr Fb := thr_mono (by omega)
  -- a block that avoids the residue of the star lies inside one round
  have inone : ∀ l ∈ C, (c = l ∨ c ∉ C) → Big an wk Q c q l := by
    intro l hl hcl
    have g := hyp l hl
    obtain ⟨p, q', hm, hp⟩ := hbig l hl
    rcases star_factor hc ht hm rfl p _ q' rfl with ⟨p1, q1, hm1, hs1⟩ | ⟨u1, u2, hu, hs1⟩
    · exact cov_pw_le ⟨p1, q1, hm1, hs1.trans hp⟩ (by omega)
    · obtain ⟨t1, t2, ht12, hr12⟩ := pw_states g.lt g.closed _ u1 u2 hu
      rw [rs_append, hp, hr12] at hs1
      have hin := g.inside t1 t2 ht12
      rw [hs1] at hin
      rcases hcl with h | h
      · exact absurd h hin.2
      · exact absurd hin.1 h
  have big1 : ∃ l, l ∈ C ∧ Big an wk Q c q l := by
    by_cases hcC : c ∈ C
    · exact ⟨c, hcC, inone c hcC (.inl rfl)⟩
    · obtain ⟨l1, hl1⟩ : ∃ l1, l1 ∈ C := by
        cases C with
        | nil => exact absurd rfl hC
        | cons x _ => exact ⟨x, by simp⟩
      exact ⟨l1, hl1, inone l1 hl1 (.inr hcC)⟩
  rcases inv_all hnd hyp hs c hc ht with h |
    ⟨j, l0, Q', D, U, k1, k2, hj, hl0, hne, hsum, hs', hr, hu, hpart, hd⟩
  · obtain ⟨l, hl, hb⟩ := big1
    exact absurd hb (h l hl)
  · have gj := hyp j hj
    obtain ⟨k1a, k1b, hsum1, hsa, hsb⟩ := szb_split (P := inC C) (P1 := inC (C.erase j))
      (P2 := R l0 j)
      (fun q t h => ⟨List.mem_of_mem_erase h.1, List.mem_of_mem_erase h.2⟩)
      (fun q t h => by
        rcases h with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
        · exact ⟨hl0, hj⟩
        · exact ⟨hj, hl0⟩)
      (fun q t h1 h2 => by
        have hq := (hnd.mem_erase_iff.mp h1.1).1
        have ht := (hnd.mem_erase_iff.mp h1.2).1
        rcases h2 with ⟨_, rfl⟩ | ⟨rfl, _⟩
        · exact ht rfl
        · exact hq rfl)
      hs' c hc hr.ty
    have havb : ∀ M, Av j (an j) (pw (wk j) M) := by
      intro M u1 u2 hu
      obtain ⟨t1, t2, ht12, hr12⟩ := pw_states gj.lt gj.closed _ u1 u2 hu
      rw [hr12]
      exact (gj.inside t1 t2 ht12).2
    have key : fv j ≤ k1a + e := by
      by_cases hbj : Big an wk Q c q j
      · obtain ⟨p, q', hm, hp⟩ := hbj
        have hav : Av j (rs c p) (pw (wk j) (thr q)) := by rw [hp]; exact havb _
        rcases hr.inn p _ q' hm hav with ⟨p', q'', hm', hs2⟩ | hdd
        · exact Nat.le_trans (gj.hard.1 t Q' k1a c c hsa hc hr.ty
            (cov_pw_le ⟨p', q'', hm', hs2.trans hp⟩ (thr_mono (by omega)))) (Nat.le_add_right _ _)
        · rw [hp] at hdd
          exact absurd hdd (hd _ (Nat.le_refl _))
      · -- the rounds cut the block of `wk j`
        have e3 : pw (wk j) (3 * thr Fb) =
            pw (wk j) (thr Fb) ++ pw (wk j) (thr Fb) ++ pw (wk j) (thr Fb) := by
          rw [show 3 * thr Fb = thr Fb + thr Fb + thr Fb by omega, pw_add, pw_add]
        have hclosed : rs (an j) (pw (wk j) (thr Fb)) = an j := rs_pw gj.lt gj.closed _
        have hBne : pw (wk j) (thr Fb) ≠ [] := pw_ne hyp hj (thr_pos Fb)
        have hnoc : ∀ p1 q1, Matches Q (p1 ++ pw (wk j) (thr Fb) ++ q1) → rs c p1 = an j → False :=
          fun p1 q1 hm1 hs1 => hbj (cov_pw_le ⟨p1, q1, hm1, hs1⟩ hqT)
        have hav3 := havb (3 * thr Fb)
        rw [e3] at hav3
        obtain ⟨p, q', hm, hp⟩ := hbig j hj
        rw [e3] at hm
        obtain ⟨B, hB⟩ : ∃ B, pw (wk j) (thr Fb) = B := ⟨_, rfl⟩
        rw [hB] at hm hclosed hBne hnoc hav3
        rcases star_cut hc ht hm rfl p B (B ++ B ++ q') (by simp [List.append_assoc]) with
          ⟨p1, q1, hm1, hs1⟩ | ⟨A1, A2, hA, hsA, hrest⟩
        · exact (hnoc p1 q1 hm1 (hs1.trans hp)).elim
        · have hA2 : rs c A2 = an j := by
            have h1 : rs c (p ++ B) = an j := by rw [rs_append, hp, hclosed]
            rw [hA, ← List.append_assoc, rs_append, hsA] at h1
            exact h1
          have hA1 : rs (an j) A1 = c := by rw [← hp, ← rs_append]; exact hsA
          have hU : rs c (A2 ++ B) = an j := by rw [rs_append, hA2, hclosed]
          have e5 : B ++ B ++ B = A1 ++ (A2 ++ B ++ B) := by
            have : B ++ B ++ B = (A1 ++ A2) ++ B ++ B := by rw [← hA]
            rw [this]
            simp [List.append_assoc]
          have hround : ∀ r x1 y1, A2 ++ B ++ B = x1 ++ r ++ y1 → rs c x1 = c → Av j c r := by
            intro r x1 y1 e hsx
            have h1 := hav3
            have e4 : B ++ B ++ B = (A1 ++ x1) ++ (r ++ y1) := by
              rw [e5, e]
              simp [List.append_assoc]
            rw [e4] at h1
            have h2 := av_left (av_right h1)
            rw [rs_append, hA1, hsx] at h2
            exact h2
          have hno2 : ¬ ∃ p1 q1, Matches Q (p1 ++ B ++ q1) ∧ rs c p1 = rs c (A2 ++ B) := by
            rintro ⟨p1, q1, hm1, hs1⟩
            exact hnoc p1 q1 hm1 (hs1.trans hU)
          have hrest' : Matches (.star Q) (A2 ++ B ++ B ++ q') := by
            simpa [List.append_assoc] using hrest
          -- a word of what is left that visits `j`
          obtain ⟨d, hd1, hd2⟩ := edge (h7 j hj) (h7 l0 hl0)
          have hmem : (j, d) ∈ rpairs l0 j := by
            unfold rpairs
            exact List.mem_append.mpr (.inr (List.mem_map.mpr
              ⟨d, List.mem_filter.mpr ⟨hd1, by simpa using hd2⟩, rfl⟩))
          obtain ⟨x, y, hxy, hx⟩ := huse l0 hl0 j hj (j, d) hmem
          obtain ⟨pv, qv, hmv, hsv⟩ := hr.vis x (d :: y) hxy hx
          by_cases hav2 : ∃ u, Matches Q' u ∧ Av j c u
          · obtain ⟨Q2, k', hk', hs2, hsub, hall⟩ :=
              szb_drop hsa c hc hr.ty hav2 ⟨pv, qv, hmv, hsv⟩
            obtain ⟨y2, y2', _, hm2⟩ := star_rounds (F' := Q2) hc ht hrest' rfl (A2 ++ B) B q' rfl
              hno2 (fun r hr' x1 y1 e hsx =>
                hall r (hr.all r hr' (hround r x1 y1 e hsx)) (hround r x1 y1 e hsx))
            have hcov : Cov (.star Q2) c (an j) (pw (wk j) (thr Fb)) := by
              rw [hB]
              exact ⟨A2, y2, hm2, hA2⟩
            have h := gj.hard.2 t Q2 k' c hs2 hc (fun w hw => hr.ty w (hsub w hw))
              (cov_pw_one hcov (thr_pos _))
            have he' := he j hj
            generalize (if (C.erase j).length ≤ 1 then 1 else 3) = z at h he'
            omega
          · obtain ⟨y2, y2', _, hm2⟩ := star_rounds (F' := .eps) hc ht hrest' rfl (A2 ++ B) B q'
              rfl hno2 (fun r hr' x1 y1 e hsx =>
                absurd ⟨r, hr.all r hr' (hround r x1 y1 e hsx), hround r x1 y1 e hsx⟩ hav2)
            have h0 := star_nil_of (fun w hw => matches_eps_iff.mp hw) hm2 rfl
            exact absurd (List.append_eq_nil_iff.mp (List.append_eq_nil_iff.mp h0).1).2 hBne
    have hRnd := rpairs_nodup_fin l0 (List.mem_range.mpr (h7 l0 hl0)) j
      (List.mem_range.mpr (h7 j hj)) hne
    have hR : ∀ p ∈ rpairs l0 j, R l0 j p.1 (rs p.1 [p.2]) := by
      intro p hp
      rcases rpairs_mem hp with ⟨h1, _, h3⟩ | ⟨h1, _, h3⟩
      · exact .inl ⟨h1, by rw [h1]; exact h3⟩
      · exact .inr ⟨h1, by rw [h1]; exact h3⟩
    obtain ⟨G, H, hG, hH, hGA, hHB, hlen⟩ := split_lists (fun p => p ∈ rpairs l0 j ∧ PairUse Q' c p)
      (fun p => p ∈ rpairs l0 j ∧ U p) (rpairs l0 j) hRnd (fun p hp => by
        rcases hu p (huse l0 hl0 j hj p hp) with h | h
        · exact .inl ⟨hp, h⟩
        · exact .inr ⟨hp, h⟩)
    have h2 := szp_pairs hsb c hc hr.ty G hG (fun p hp => ⟨(hGA p hp).2, hR p (hGA p hp).1⟩)
    have h3 := hpart H hH (fun p hp => ⟨(hHB p hp).2, hR p (hHB p hp).1⟩)
    have h4 := hFb l0 hl0 j hj hne
    omega

/-- Words of the star of an expression whose words lie in a star lie in that star. -/
theorem star_into {F G : Re} (h : ∀ u, Matches F u → Matches (.star G) u) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → Matches (.star G) w := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil => intro _; exact .starNil
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx
    cases hx
    exact star_append (h x h1) rfl (ih2 rfl)

/-- The body of a star that covers the walk of the level. -/
theorem body_step (hnd : C.Nodup) (h7 : ∀ c ∈ C, c < 7)
    (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) (hC : C ≠ []) {Fb e : Nat}
    (he : ∀ j ∈ C, (if (C.erase j).length ≤ 1 then 1 else 3) ≤ e + 1)
    (hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → Fb + e ≤ fv l0 + fv j + (rpairs l0 j).length)
    {i : Nat} {W : List Char}
    (hblocks : ∀ l ∈ C, ∃ p q, W = p ++ pw (wk l) (3 * thr Fb) ++ q ∧ rs i p = an l)
    (htour : ∀ l0 ∈ C, ∀ j ∈ C, ∀ p ∈ rpairs l0 j, ∃ x y, W = x ++ p.2 :: y ∧ rs i x = p.1)
    {t : Bool} {F : Re} {a k : Nat} (hsF : SzB (inC C) t F a k) (ha : a < 7) (hF : Typed F a a)
    (hcov : Cov (.star F) a i W) : Fb ≤ k := by
  obtain ⟨p0, q0, hmt, hp0⟩ := hcov
  refine star_step hnd h7 hyp hC he hFb hsF ha hF (fun l hl => ?_) (fun l0 hl0 j hj p hp => ?_)
  · obtain ⟨p, q, hW, hp⟩ := hblocks l hl
    refine ⟨p0 ++ p, q ++ q0, ?_, by rw [rs_append, hp0, hp]⟩
    rw [hW] at hmt
    simpa [List.append_assoc] using hmt
  · obtain ⟨x, y, hW, hx⟩ := htour l0 hl0 j hj p hp
    refine pairuse_star ha hF ⟨p0 ++ x, y ++ q0, ?_, by rw [rs_append, hp0, hx]⟩
    rw [hW] at hmt
    simpa [List.append_assoc] using hmt

/-- A body that can take the star as it stands is a group, with its two parentheses, or a
starred part whose own body is one. -/
theorem atom_step (hnd : C.Nodup) (h7 : ∀ c ∈ C, c < 7)
    (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) (hC : C ≠ []) {Fb e : Nat}
    (he : ∀ j ∈ C, (if (C.erase j).length ≤ 1 then 1 else 3) ≤ e + 1)
    (hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → Fb + e ≤ fv l0 + fv j + (rpairs l0 j).length)
    (hC2 : ∃ l0 ∈ C, ∃ j ∈ C, l0 ≠ j)
    {i : Nat} {W : List Char}
    (hblocks : ∀ l ∈ C, ∃ p q, W = p ++ pw (wk l) (3 * thr Fb) ++ q ∧ rs i p = an l)
    (htour : ∀ l0 ∈ C, ∀ j ∈ C, ∀ p ∈ rpairs l0 j, ∃ x y, W = x ++ p.2 :: y ∧ rs i x = p.1) :
    ∀ {t : Bool} {F : Re} {a k : Nat}, SzB (inC C) t F a k → t = true → a < 7 → Typed F a a →
      Cov (.star F) a i W → Fb + 2 ≤ k := by
  -- the star of single characters stays at one residue
  have hshort : ∀ {F : Re} {a : Nat}, a < 7 → Typed F a a → (∀ w, Matches F w → w.length ≤ 1) →
      ¬ Cov (.star F) a i W := by
    intro F a ha hF hlen ⟨p0, q0, hmt, hp0⟩
    have hv : ∀ x, x ≠ a → ∀ pr : Nat × Char, pr.1 = x →
        (∃ x' y, W = x' ++ pr.2 :: y ∧ rs i x' = pr.1) → False := by
      intro x hxa pr hpr ⟨x', y, hW, hx'⟩
      rw [hW] at hmt
      obtain ⟨p1, q1, h1, hs1⟩ := star_vis hF (fun h => hxa h.symm) ha hmt rfl (p0 ++ x')
        (pr.2 :: y ++ q0) (by simp [List.append_assoc]) (by rw [rs_append, hp0, hx', hpr])
      have hl := hlen _ h1
      cases p1 with
      | nil =>
        rw [rs_nil ha] at hs1
        exact hxa hs1.symm
      | cons c p1' =>
        have hq : p1' ++ q1 = [] := by
          simp only [List.cons_append, List.length_cons] at hl
          exact List.eq_nil_of_length_eq_zero (by omega)
        obtain ⟨rfl, rfl⟩ := List.append_eq_nil_iff.mp hq
        have h2 := hF _ h1
        rw [List.append_nil] at h2
        exact hxa (hs1.symm.trans h2)
    obtain ⟨l0, hl0, j, hj, hne⟩ := hC2
    by_cases hl0a : l0 = a
    · obtain ⟨d, hd1, hd2⟩ := edge (h7 j hj) (h7 l0 hl0)
      have hmem : (j, d) ∈ rpairs l0 j := by
        unfold rpairs
        exact List.mem_append.mpr (.inr (List.mem_map.mpr
          ⟨d, List.mem_filter.mpr ⟨hd1, by simpa using hd2⟩, rfl⟩))
      exact hv j (fun h => hne (hl0a.trans h.symm)) (j, d) rfl (htour l0 hl0 j hj (j, d) hmem)
    · obtain ⟨d, hd1, hd2⟩ := edge (h7 l0 hl0) (h7 j hj)
      have hmem : (l0, d) ∈ rpairs l0 j := by
        unfold rpairs
        exact List.mem_append.mpr (.inl (List.mem_map.mpr
          ⟨d, List.mem_filter.mpr ⟨hd1, by simpa using hd2⟩, rfl⟩))
      exact hv l0 hl0a (l0, d) rfl (htour l0 hl0 j hj (l0, d) hmem)
  intro t F a k h
  induction h with
  | emp hE =>
    intro _ ha hF hcov
    exact absurd hcov (hshort ha hF (fun w hw => absurd hw (hE w)))
  | eps =>
    intro _ ha hF hcov
    exact absurd hcov (hshort ha hF (fun w hw => by rw [matches_eps_iff.mp hw]; simp))
  | setIn S _ =>
    intro _ ha hF hcov
    exact absurd hcov (hshort ha hF (fun w hw => by
      obtain ⟨c, rfl, _⟩ := matches_set_iff.mp hw
      simp))
  | setOut S _ =>
    intro _ ha hF hcov
    exact absurd hcov (hshort ha hF (fun w hw => by
      obtain ⟨c, rfl, _⟩ := matches_set_iff.mp hw
      simp))
  | cat _ _ _ _ _ => intro ht; cases ht
  | alt _ _ _ _ => intro ht; cases ht
  | opt _ ih =>
    intro _ ha hF ⟨p, q, hm, hp⟩
    have := ih rfl ha (fun w hw => hF w (.altL hw)) ⟨p, q, star_into (fun u hu => by
      rcases matches_alt_iff.mp hu with h | h
      · exact star_single h
      · rw [matches_eps_iff.mp h]; exact .starNil) hm rfl, hp⟩
    omega
  | star _ ih =>
    intro _ ha hF ⟨p, q, hm, hp⟩
    obtain ⟨_, hF1⟩ := typed_star ha hF
    have := ih rfl ha hF1 ⟨p, q, star_into (fun u hu => hu) hm rfl, hp⟩
    omega
  | @plus F a k _ ih =>
    intro _ ha hF ⟨p, q, hm, hp⟩
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨_, hF1⟩ := typed_plus ha hF hFn
      have := ih rfl ha hF1 ⟨p, q, star_into (fun u hu => by
        obtain ⟨u1, u2, rfl, h1, h2⟩ := matches_cat_iff.mp hu
        exact .starCons h1 h2) hm rfl, hp⟩
      omega
    · exact absurd ⟨p, q, hm, hp⟩ (hshort ha hF (fun w hw => by
        obtain ⟨u1, u2, _, h1, _⟩ := matches_cat_iff.mp hw
        exact absurd ⟨u1, h1⟩ hFn))
  | par hs _ =>
    intro _ ha hF hcov
    have := body_step hnd h7 hyp hC he hFb hblocks htour hs ha hF hcov
    omega
  | weak _ _ => intro ht; cases ht
  | mono _ hle ih =>
    intro ht ha hF hcov
    have := ih ht ha hF hcov
    omega

/-- Covering a high power of the walk of the level needs a star around a body as in
`star_step`: one operator more, and the parentheses of the body. -/
theorem top_all (hnd : C.Nodup) (h7 : ∀ c ∈ C, c < 7)
    (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) (hC : C ≠ []) {Fb e : Nat}
    (he : ∀ j ∈ C, (if (C.erase j).length ≤ 1 then 1 else 3) ≤ e + 1)
    (hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → Fb + e ≤ fv l0 + fv j + (rpairs l0 j).length)
    (hC2 : ∃ l0 ∈ C, ∃ j ∈ C, l0 ≠ j)
    {i : Nat} {W : List Char} (hi : i < 7) (hWc : rs i W = i) (hWin : Inside C i W)
    (hWlen : 2 ≤ W.length)
    (hblocks : ∀ l ∈ C, ∃ p q, W = p ++ pw (wk l) (3 * thr Fb) ++ q ∧ rs i p = an l)
    (htour : ∀ l0 ∈ C, ∀ j ∈ C, ∀ p ∈ rpairs l0 j, ∃ x y, W = x ++ p.2 :: y ∧ rs i x = p.1) :
    ∀ {t : Bool} {E : Re} {a k : Nat}, SzB (inC C) t E a k → ∀ b, a < 7 → Typed E a b →
      Cov E a i (pw W (thr k)) → Fb + 3 ≤ k := by
  have hedge : ∀ M u1 c u2, pw W M = u1 ++ c :: u2 → inC C (rs i u1) (rs (rs i u1) [c]) := by
    intro M u1 c u2 e
    have hin := inside_pw hi hWc hWin M
    refine ⟨hin u1 (c :: u2) e, ?_⟩
    rw [← rs_append]
    exact hin (u1 ++ [c]) u2 (by rw [e]; simp)
  have hpwne : ∀ M, 1 ≤ M → pw W M ≠ [] := by
    intro M hM h
    have h1 := congrArg List.length h
    simp only [pw_length, List.length_nil] at h1
    have : 1 * 2 ≤ M * W.length := Nat.mul_le_mul hM hWlen
    omega
  intro t E a k h
  induction h with
  | emp hE =>
    intro b _ _ ⟨p, q, hm, _⟩
    exact absurd hm (hE _)
  | eps =>
    intro b _ _ ⟨p, q, hm, _⟩
    have h1 := congrArg List.length (matches_eps_iff.mp hm)
    simp only [List.length_append, pw_length, List.length_nil] at h1
    have : 1 * 2 ≤ thr 0 * W.length := Nat.mul_le_mul (thr_pos 0) hWlen
    omega
  | setIn S _ =>
    intro b _ _ ⟨p, q, hm, _⟩
    obtain ⟨c, hw, _⟩ := matches_set_iff.mp hm
    have h1 := congrArg List.length hw
    simp only [List.length_append, pw_length, List.length_cons, List.length_nil] at h1
    have : 1 * 2 ≤ thr (wt S) * W.length := Nat.mul_le_mul (thr_pos _) hWlen
    omega
  | setOut S _ =>
    intro b _ _ ⟨p, q, hm, _⟩
    obtain ⟨c, hw, _⟩ := matches_set_iff.mp hm
    have h1 := congrArg List.length hw
    simp only [List.length_append, pw_length, List.length_cons, List.length_nil] at h1
    have : 1 * 2 ≤ thr 0 * W.length := Nat.mul_le_mul (thr_pos _) hWlen
    omega
  | @cat t1 t2 F G a m ka kb hsF hF hsG ihF ihG =>
    intro b ha ht hb
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨x0, hx0⟩ := hFn
      obtain ⟨hm7, hG⟩ := cat_typed_right hF ht hx0
      by_cases hka : ka = 0
      · subst hka
        rw [Nat.zero_add] at hb
        have := ihG b hm7 hG (cov_cat_left0 hi hF (szp_zero (szb_forget hsF) ha hF) (hedge _)
          (hpwne _ (thr_pos _)) hb)
        omega
      · by_cases hkb : kb = 0
        · subst hkb
          rw [Nat.add_zero] at hb
          have := ihF m ha hF (cov_cat_right0 hi hF (szp_zero (szb_forget hsG) hm7 hG) (hedge _)
            (hpwne _ (thr_pos _)) hb)
          omega
        · rcases cov_cat hi hWc hF (thr_add hka hkb) hb with h | h
          · have := ihF m ha hF h
            omega
          · have := ihG b hm7 hG h
            omega
    · obtain ⟨p, q, hm, _⟩ := hb
      obtain ⟨x, y, _, hx, _⟩ := matches_cat_iff.mp hm
      exact absurd ⟨x, hx⟩ hFn
  | @alt t1 t2 F G a ka kb hsF hsG ihF ihG =>
    intro b ha ht ⟨p, q, hm, hp⟩
    rcases matches_alt_iff.mp hm with hm | hm
    · have := ihF b ha (fun w hw => ht w (.altL hw))
        (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega)))
      omega
    · have := ihG b ha (fun w hw => ht w (.altR hw))
        (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega)))
      omega
  | @opt F a k hsF ih =>
    intro b ha ht ⟨p, q, hm, hp⟩
    rcases matches_alt_iff.mp hm with hm | hm
    · have := ih b ha (fun w hw => ht w (.altL hw))
        (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega)))
      omega
    · have h0 := matches_eps_iff.mp hm
      exact absurd (List.append_eq_nil_iff.mp (List.append_eq_nil_iff.mp h0).1).2
        (hpwne _ (thr_pos _))
  | @star F a k hsF _ =>
    intro b ha ht hb
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    have := atom_step hnd h7 hyp hC he hFb hC2 hblocks htour hsF rfl ha hF
      (cov_pw_one hb (thr_pos _))
    omega
  | @plus F a k hsF _ =>
    intro b ha ht hb
    obtain ⟨p, q, hm, hp⟩ := cov_pw_one hb (thr_pos _)
    obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hm
    obtain ⟨rfl, hF⟩ := typed_plus ha ht ⟨u, hu⟩
    have := atom_step hnd h7 hyp hC he hFb hC2 hblocks htour hsF rfl ha hF
      ⟨p, q, by rw [huv]; exact .starCons hu hv, hp⟩
    omega
  | @par E a k _ ih =>
    intro b ha ht hb
    have := ih b ha ht (cov_pw_le hb (thr_mono (by omega)))
    omega
  | @weak E a k _ ih =>
    intro b ha ht hb
    exact ih b ha ht hb
  | @mono t E a k k' _ hle ih =>
    intro b ha ht hb
    have := ih b ha ht (cov_pw_le hb (thr_mono hle))
    omega

end Top

/-! ## Levels -/

def HypC (C : List Nat) (f : Nat) : Prop := ∀ i ∈ C, ∃ w, Walk C i w ∧ HardC C f i w

theorem hypC_step {C : List Nat} (hnd : C.Nodup) (h7 : ∀ c ∈ C, c < 7) (hlen : 2 ≤ C.length)
    (fv : Nat → Nat) (hrec : ∀ l ∈ C, HypC (C.erase l) (fv l)) {Fb e : Nat}
    (he : ∀ j ∈ C, (if (C.erase j).length ≤ 1 then 1 else 3) ≤ e + 1)
    (hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → Fb + e ≤ fv l0 + fv j + (rpairs l0 j).length) :
    HypC C (Fb + 3) := by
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
    build (3 * thr Fb) hi (h7 i hi) hyp hdig hbd hbc hbi C (fun _ hl => hl)
  refine ⟨W, ⟨hne hCne, hd, hc, hin⟩, ?_⟩
  have hWlen : 2 ≤ W.length := by
    obtain ⟨p, q, hW, _⟩ := hm i hi
    have h1 := congrArg List.length hW
    simp only [List.length_append, pw_length] at h1
    have h2 := wk_len hyp hi
    have h3 := thr_pos Fb
    have : 3 * 1 * 1 ≤ 3 * thr Fb * (wk i).length :=
      Nat.mul_le_mul (Nat.mul_le_mul (Nat.le_refl 3) h3) h2
    omega
  have htour : ∀ l0 ∈ C, ∀ j ∈ C, ∀ p ∈ rpairs l0 j, ∃ x y, W = x ++ p.2 :: y ∧ rs i x = p.1 := by
    intro l0 hl0 j hj p hp
    have hpa : p ∈ allp :=
      List.mem_flatMap.mpr ⟨l0, hl0, List.mem_flatMap.mpr ⟨j, hj, hp⟩⟩
    obtain ⟨x, y, hWb, hx⟩ := hbm p hpa
    refine ⟨pre ++ x, y, ?_, by rw [rs_append, hpres, hx]⟩
    rw [hpre, hWb]
    simp [List.append_assoc]
  have hC2 : ∃ l0 ∈ C, ∃ j ∈ C, l0 ≠ j := by
    have hl : 1 ≤ (C.erase i).length := by rw [List.length_erase_of_mem hi]; omega
    cases hC' : C.erase i with
    | nil => rw [hC'] at hl; simp at hl
    | cons i0 rest =>
      have hi0 : i0 ∈ C.erase i := by rw [hC']; simp
      exact ⟨i0, List.mem_of_mem_erase hi0, i, hi, (hnd.mem_erase_iff.mp hi0).1⟩
  refine ⟨?_, ?_⟩
  · intro t E k a b hs ha ht hcov
    exact top_all hnd h7 hyp hCne he hFb hC2 (h7 i hi) hc hin hWlen hm htour hs b ha ht hcov
  · intro t Q q c hs hc' ht hcov
    have h := body_step hnd h7 hyp hCne he hFb hm htour hs hc' ht hcov
    have hl : ¬ C.length ≤ 1 := by omega
    rw [if_neg hl]
    omega

/-- The loops at `c`, as (state, digit) pairs. -/
def loops (c : Nat) : List (Nat × Char) :=
  (digits.filter (fun d => rs c [d] = c)).map (fun d => (c, d))

theorem loops_fin : ∀ c ∈ List.range 7, (loops c).Nodup ∧ loops c ≠ [] := by decide

/-- A high power of a walk that stays at `i` is only covered by an expression with a starred
part that loops at `i`: without its `*` the weight is smaller. -/
theorem star_needed {C : List Nat} {i : Nat} {w : List Char} (hi7 : i < 7) (hiC : i ∈ C)
    (hw : w ≠ []) (hcl : rs i w = i)
    (hst : ∀ M u1 u2, pw w M = u1 ++ u2 → rs i u1 = i) :
    ∀ {E : Re} {a k : Nat}, SzP (inC C) (fun _ => True) E a k → ∀ b, a < 7 → Typed E a b →
      ¬ Cov E a i (pw w (thr k)) ∨ ∃ k', k' + 1 ≤ k ∧ SzP (inC C) (fun _ => False) E a k' := by
  have hu : ∀ M u1 c u2, pw w M = u1 ++ c :: u2 → inC C (rs i u1) (rs (rs i u1) [c]) := by
    intro M u1 c u2 h
    have h1 := hst M u1 (c :: u2) h
    have h2 := hst M (u1 ++ [c]) u2 (by simpa using h)
    rw [rs_append] at h2
    rw [h2, h1]
    exact ⟨hiC, hiC⟩
  have hlen : 1 ≤ w.length := by
    cases w with
    | nil => exact absurd rfl hw
    | cons _ _ => simp
  have hpne : ∀ M, 1 ≤ M → pw w M ≠ [] := by
    intro M hM h
    have h1 := congrArg List.length h
    simp only [pw_length, List.length_nil] at h1
    have : 1 * 1 ≤ M * w.length := Nat.mul_le_mul hM hlen
    omega
  intro E a k h
  induction h with
  | emp hE =>
    intro b _ _
    exact .inl (fun ⟨p, q, hm, _⟩ => hE _ hm)
  | eps =>
    intro b _ _
    refine .inl (fun ⟨p, q, hm, _⟩ => ?_)
    have := matches_eps_iff.mp hm
    simp at this
    exact hpne _ (thr_pos 0) this.2.1
  | @setIn a S hd =>
    intro b _ _
    refine .inl (fun ⟨p, q, hm, _⟩ => ?_)
    obtain ⟨c, hc, _⟩ := matches_set_iff.mp hm
    have h1 := congrArg List.length hc
    have h2 : 2 ≤ thr (wt S) := thr_two (by unfold wt; split <;> omega)
    simp only [List.length_append, pw_length, List.length_cons, List.length_nil] at h1
    have : 2 * 1 ≤ thr (wt S) * w.length := Nat.mul_le_mul h2 hlen
    omega
  | @setOut a S hout =>
    intro b ha _
    refine .inl (fun ⟨p, q, hm, hp⟩ => ?_)
    obtain ⟨c, hwd, hc⟩ := matches_set_iff.mp hm
    cases hpu : pw w (thr 0) with
    | nil => exact hpne _ (thr_pos 0) hpu
    | cons c1 u' =>
      rw [hpu] at hwd
      cases p with
      | nil =>
        simp only [List.nil_append, List.cons_append, List.cons.injEq] at hwd
        have h1 := hu (thr 0) [] c1 u' hpu
        rw [rs_nil ha] at hp
        rw [rs_nil hi7, ← hp, hwd.1] at h1
        exact hout c hc h1
      | cons _ _ => simp at hwd
  | @cat F G a m ka kb hsF hF hsG ihF ihG =>
    intro b ha ht
    by_cases hcov : Cov (.cat F G) a i (pw w (thr (ka + kb)))
    · obtain ⟨p, q, hm, hp⟩ := hcov
      obtain ⟨x0, y0, _, hx0, _⟩ := matches_cat_iff.mp hm
      obtain ⟨hm7, hG⟩ := cat_typed_right hF ht hx0
      have cov : Cov F a i (pw w (thr ka)) ∨ Cov G m i (pw w (thr kb)) := by
        by_cases hka : ka = 0
        · right
          subst hka
          have hb : Cov (.cat F G) a i (pw w (thr kb)) := by
            rw [Nat.zero_add] at hm; exact ⟨p, q, hm, hp⟩
          exact cov_cat_left0 hi7 hF (szp_zero hsF ha hF) (hu _) (hpne _ (thr_pos _)) hb
        · by_cases hkb : kb = 0
          · left
            subst hkb
            have hb : Cov (.cat F G) a i (pw w (thr ka)) := by
              rw [Nat.add_zero] at hm; exact ⟨p, q, hm, hp⟩
            exact cov_cat_right0 hi7 hF (szp_zero hsG hm7 hG) (hu _) (hpne _ (thr_pos _)) hb
          · exact cov_cat hi7 hcl hF (thr_add hka hkb) ⟨p, q, hm, hp⟩
      rcases cov with hb | hb
      · rcases ihF m ha hF with h | ⟨k', hk', hs'⟩
        · exact absurd hb h
        · exact .inr ⟨k' + kb, by omega, .cat hs' hF (szp_noV hsG)⟩
      · rcases ihG b hm7 hG with h | ⟨k', hk', hs'⟩
        · exact absurd hb h
        · exact .inr ⟨ka + k', by omega, .cat (szp_noV hsF) hF hs'⟩
    · exact .inl hcov
  | @altIn F G a ka kb hsF hsG ihF ihG =>
    intro b ha ht
    by_cases hcov : Cov (.alt F G) a i (pw w (thr (ka + kb + 1)))
    · obtain ⟨p, q, hm, hp⟩ := hcov
      rcases matches_alt_iff.mp hm with hm | hm
      · rcases ihF b ha (fun w hw => ht w (.altL hw)) with h | ⟨k', hk', hs'⟩
        · exact absurd (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega))) h
        · exact .inr ⟨k' + kb, by omega, .altOut (fun h => h) hs' (szp_noV hsG)⟩
      · rcases ihG b ha (fun w hw => ht w (.altR hw)) with h | ⟨k', hk', hs'⟩
        · exact absurd (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega))) h
        · exact .inr ⟨ka + k', by omega, .altOut (fun h => h) (szp_noV hsF) hs'⟩
    · exact .inl hcov
  | @altOut F G a ka kb hnv hsF hsG ihF ihG =>
    intro b ha ht
    by_cases hcov : Cov (.alt F G) a i (pw w (thr (ka + kb)))
    · obtain ⟨p, q, hm, hp⟩ := hcov
      rcases matches_alt_iff.mp hm with hm | hm
      · rcases ihF b ha (fun w hw => ht w (.altL hw)) with h | ⟨k', hk', hs'⟩
        · exact absurd (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega))) h
        · exact .inr ⟨k' + kb, by omega, .altOut (fun h => h) hs' (szp_noV hsG)⟩
      · rcases ihG b ha (fun w hw => ht w (.altR hw)) with h | ⟨k', hk', hs'⟩
        · exact absurd (cov_pw_le ⟨p, q, hm, hp⟩ (thr_mono (by omega))) h
        · exact .inr ⟨ka + k', by omega, .altOut (fun h => h) (szp_noV hsF) hs'⟩
    · exact .inl hcov
  | @starIn F a k hsF _ =>
    intro b _ _
    exact .inr ⟨k, by omega, .starOut (fun h => h) (szp_noV hsF)⟩
  | @starOut F a k hnv hsF ihF =>
    intro b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    by_cases hcov : Cov (.star F) b i (pw w (thr k))
    · obtain ⟨p, q, hm, hp⟩ := hcov
      rcases star_factor ha hF hm rfl p _ q rfl with ⟨p1, q1, hm1, hs⟩ | ⟨u1, u2, hu12, hs⟩
      · rcases ihF b ha hF with h | ⟨k', hk', hs'⟩
        · exact absurd ⟨p1, q1, hm1, hs.trans hp⟩ h
        · exact .inr ⟨k', hk', .starOut (fun h => h) hs'⟩
      · exact absurd trivial hnv
    · exact .inl hcov
  | @plusIn F a k hsF _ =>
    intro b _ _
    exact .inr ⟨k, by omega, .plusOut (fun h => h) (szp_noV hsF)⟩
  | @plusOut F a k hnv hsF ihF =>
    intro b ha ht
    by_cases hcov : Cov (.cat F (.star F)) a i (pw w (thr k))
    · obtain ⟨p, q, hm, hp⟩ := hcov
      obtain ⟨x0, y0, hxy, hx0, hy0⟩ := matches_cat_iff.mp hm
      obtain ⟨rfl, hF⟩ := typed_plus ha ht ⟨x0, hx0⟩
      have hm' : Matches (.star F) (p ++ pw w (thr k) ++ q) := by
        rw [hxy]; exact .starCons hx0 hy0
      rcases star_factor ha hF hm' rfl p _ q rfl with ⟨p1, q1, hm1, hs⟩ | ⟨u1, u2, hu12, hs⟩
      · rcases ihF b ha hF with h | ⟨k', hk', hs'⟩
        · exact absurd ⟨p1, q1, hm1, hs.trans hp⟩ h
        · exact .inr ⟨k', hk', .plusOut (fun h => h) hs'⟩
      · exact absurd trivial hnv
    · exact .inl hcov
  | @mono E a k k' _ hle ih =>
    intro b ha ht
    rcases ih b ha ht with h | ⟨k1, hk1, hs'⟩
    · exact .inl (fun hc => h (cov_pw_le hc (thr_mono hle)))
    · exact .inr ⟨k1, by omega, hs'⟩

theorem hypC_single {c : Nat} (hc : c < 7) : HypC [c] ((loops c).length + 1) := by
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
  have hWne := hne hfin.2
  refine ⟨W, ⟨hWne, hd, hcl, hin⟩, ?_, ?_⟩
  · intro t E k a b hs0 ha ht hcov
    have hs := szb_forget hs0
    have hst : ∀ M u1 u2, pw W M = u1 ++ u2 → rs i u1 = i := by
      intro M u1 u2 h
      obtain ⟨t1, t2, ht12, hr⟩ := pw_states hc hcl M u1 u2 h
      have := hin t1 t2 ht12
      rw [hr]
      simpa using this
    rcases star_needed hc hi hWne hcl hst hs b ha ht with h | ⟨k', hk', hs'⟩
    · exact absurd hcov h
    · obtain ⟨p0, q0, hmt, hp0⟩ := cov_pw_one hcov (thr_pos k)
      have := szp_pairs hs' b ha ht (loops i) hfin.1 (fun p hp => by
        obtain ⟨h1, _, h3⟩ := hmem p hp
        obtain ⟨x, y, hW, hx⟩ := hm p hp
        refine ⟨⟨p0 ++ x, y ++ q0, ?_, by rw [rs_append, hp0, hx]⟩, ?_⟩
        · rw [hW] at hmt
          simpa [List.append_assoc] using hmt
        · rw [h1, h3]; exact ⟨by simp, by simp⟩)
      omega
  · intro t Q q c' hs0 hc' ht ⟨p0, q0, hmt, hp0⟩
    have := szp_pairs (szb_forget hs0) c' hc' ht (loops i) hfin.1 (fun p hp => by
      obtain ⟨h1, _, h3⟩ := hmem p hp
      obtain ⟨x, y, hW, hx⟩ := hm p hp
      refine ⟨pairuse_star hc' ht ⟨p0 ++ x, y ++ q0, ?_, by rw [rs_append, hp0, hx]⟩, ?_⟩
      · rw [hW] at hmt
        simpa [List.append_assoc] using hmt
      · rw [h1, h3]; exact ⟨by simp, by simp⟩)
    show (loops i).length + 1 ≤ q + 1
    omega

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
def terms (rl : Nat → Nat → Nat) (e : Nat) (gs : List (Nat × Nat)) : List Nat :=
  gs.flatMap (fun a => (gs.filter (fun b => b.1 != a.1)).map (fun b => a.2 + b.2 + rl a.1 b.1 + e))

/-- The recurrence, for a lower estimate `rl` of the number of pairs between two residues and
`lp` of the bound for one residue.  For more than one residue the value is the bound less the
two parentheses of the star of the level, which the level above may share; the parts of a
level of three or more residues are of that kind, and one of the two keeps its parentheses. -/
def hv (rl : Nat → Nat → Nat) (lp : Nat → Nat) : Nat → List Nat → Nat
  | 0, _ => 0
  | n + 1, C =>
    if C.length ≤ 1 then lp (C.headD 0)
    else lmin (terms rl (if C.length ≤ 2 then 0 else 2)
      (C.map (fun l => (l, hv rl lp n (C.erase l)))))

theorem hypC_mono {C : List Nat} {f f' : Nat} (h : HypC C f) (hle : f' ≤ f) : HypC C f' := by
  intro i hi
  obtain ⟨w, hw, hh⟩ := h i hi
  exact ⟨w, hw, fun t E k a b hs ha ht hc => Nat.le_trans hle (hh.1 t E k a b hs ha ht hc),
    fun t Q q c hs hc ht hcov => Nat.le_trans hle (hh.2 t Q q c hs hc ht hcov)⟩

theorem hv_hyp {rl : Nat → Nat → Nat} {lp : Nat → Nat}
    (hrl : ∀ l0, l0 < 7 → ∀ j, j < 7 → rl l0 j ≤ (rpairs l0 j).length + 1)
    (hlp : ∀ c, c < 7 → lp c ≤ (loops c).length + 1) :
    ∀ (n : Nat) (C : List Nat), C.Nodup → (∀ c ∈ C, c < 7) → C.length = n + 1 →
      HypC C (hv rl lp (n + 1) C + (if C.length ≤ 1 then 0 else 2)) := by
  intro n
  induction n with
  | zero =>
    intro C _ h7 hlen
    match C, hlen, h7 with
    | [c], _, h7 =>
      have : hv rl lp 1 [c] = lp c := by simp [hv]
      rw [this]
      refine hypC_mono (hypC_single (h7 c (by simp))) ?_
      show lp c + 0 ≤ _
      exact hlp c (h7 c (by simp))
  | succ n ih =>
    intro C hnd h7 hlen
    have hlen1 : ¬ C.length ≤ 1 := by omega
    have hel : ∀ l ∈ C, (C.erase l).length = n + 1 := by
      intro l hl
      rw [List.length_erase_of_mem hl]
      omega
    obtain ⟨e, he⟩ : ∃ e, e = (if C.length ≤ 2 then 0 else 2) := ⟨_, rfl⟩
    have hee : ∀ l ∈ C, (if (C.erase l).length ≤ 1 then 0 else 2) = e := by
      intro l hl
      rw [hel l hl, he, hlen]
      split <;> split <;> omega
    have he1 : ∀ j ∈ C, (if (C.erase j).length ≤ 1 then 1 else 3) ≤ e + 1 := by
      intro l hl
      rw [hel l hl, he, hlen]
      split <;> split <;> omega
    have hFb : ∀ l0 ∈ C, ∀ j ∈ C, l0 ≠ j → hv rl lp (n + 1 + 1) C - 1 + e ≤
        (hv rl lp (n + 1) (C.erase l0) + (if (C.erase l0).length ≤ 1 then 0 else 2)) +
        (hv rl lp (n + 1) (C.erase j) + (if (C.erase j).length ≤ 1 then 0 else 2)) +
        (rpairs l0 j).length := by
      intro l0 hl0 j hj hne
      rw [hee l0 hl0, hee j hj]
      have : hv rl lp (n + 1 + 1) C =
          lmin (terms rl e (C.map (fun l => (l, hv rl lp (n + 1) (C.erase l))))) := by
        rw [he]
        simp [hv, hlen1]
      rw [this]
      have h1 := lmin_le (terms rl e (C.map (fun l => (l, hv rl lp (n + 1) (C.erase l)))))
        (hv rl lp (n + 1) (C.erase l0) + hv rl lp (n + 1) (C.erase j) + rl l0 j + e)
        (List.mem_flatMap.mpr ⟨(l0, hv rl lp (n + 1) (C.erase l0)),
          List.mem_map.mpr ⟨l0, hl0, rfl⟩,
          List.mem_map.mpr ⟨(j, hv rl lp (n + 1) (C.erase j)), List.mem_filter.mpr
            ⟨List.mem_map.mpr ⟨j, hj, rfl⟩, by simpa using fun h => hne h.symm⟩, rfl⟩⟩)
      have h2 := hrl l0 (h7 l0 hl0) j (h7 j hj)
      omega
    have hstep := hypC_step hnd h7 (by omega)
      (fun l => hv rl lp (n + 1) (C.erase l) + (if (C.erase l).length ≤ 1 then 0 else 2))
      (fun l hl => by
        have := ih (C.erase l) (hnd.erase l) (fun c hc => h7 c (List.mem_of_mem_erase hc))
          (by rw [List.length_erase_of_mem hl]; omega)
        exact this) he1 hFb
    rw [if_neg hlen1]
    exact hypC_mono hstep (by omega)

/-- Number of digits that lead from `q` to `t`. -/
def wq (q t : Nat) : Nat := if (t + 21 - 3 * q) % 7 < 3 then 2 else 1

theorem wq_rpairs : ∀ l0 ∈ List.range 7, ∀ j ∈ List.range 7,
    wq l0 j + wq j l0 ≤ (rpairs l0 j).length := by decide

theorem wq_loops : ∀ c ∈ List.range 7, wq c c + 1 ≤ (loops c).length + 1 := by decide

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
  obtain ⟨k, hs, hk⟩ := parse_szf hp
  obtain ⟨W, hW, hard⟩ := hyp 0 (by decide)
  have hne : pw W (thr k) ≠ [] := by
    have h1 := thr_pos k
    cases hk' : thr k with
    | zero => omega
    | succ n =>
      simp only [pw]
      intro h
      have := List.append_eq_nil_iff.mp h
      exact hW.ne this.1
  have hdiv : IsDiv7 (pw W (thr k)) :=
    ⟨hne, dig_pw hW.dig _, rs_pw (by decide) hW.closed _⟩
  have ht : Typed r 0 0 := fun w hw => isDiv7_rs ((hr w).mp hw)
  have := hard.1 false r k 0 0 (szb_of_szf hs 0 0 (by decide) ht) (by decide) ht
    ⟨[], [], by simpa using (hr _).mpr hdiv, rs_nil (by decide)⟩
  omega

set_option maxRecDepth 100000 in
theorem hv_seven :
    hv (fun l0 j => wq l0 j + wq j l0 + 1) (fun c => wq c c + 1) 7 (List.range 7) = 430 := by
  decide +kernel

/-- Every pattern that `grep -x -E` matches exactly against the multiples of 7
has at least 432 characters. -/
theorem div7_lower_432 (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 432 ≤ s.length := by
  have := hv_hyp (rl := fun l0 j => wq l0 j + wq j l0 + 1) (lp := fun c => wq c c + 1)
    (fun l0 h0 j hj => Nat.add_le_add_right
      (wq_rpairs l0 (List.mem_range.mpr h0) j (List.mem_range.mpr hj)) 1)
    (fun c hc => wq_loops c (List.mem_range.mpr hc))
    6 (List.range 7) (by decide) (fun c hc => List.mem_range.mp hc) (by decide)
  rw [hv_seven] at this
  exact lower_of_hyp (hypC_mono this (by decide)) s h

end Div7
