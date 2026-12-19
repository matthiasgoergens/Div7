import Div7.Size

/-!
# The doubling step (after Ehrenfeucht and Zeiger), without an index lemma

Residues are states, a word read from a state is a walk.  `Typed e a b`: every
word of `e` leads from `a` to `b`.  `Cov e a i u`: started in `a`, the
expression `e` has a word in which `u` is read starting from state `i`.

For a set `C` of residues suppose that for every `l ∈ C` there is a closed walk
`wk l` at `an l` that stays inside `C` without `l`, and that every typed
expression covering it has at least `f` atoms.  Then a typed expression with
`k` atoms that covers a high power of every `wk l` has `2 * f ≤ k`
(`main_step`).

The proof is an induction over the expression.  The invariant (`DInv`) says:
either `2 * f ≤ k`, or no high power is covered, or there is a residue `j ∈ C`
and an expression `E'` with `f` atoms fewer (the original with one starred part
that loops at `j` cut out) which still covers every walk that avoids `j` and
that the original covers, except walks lying inside one round of the part cut
out (`D`), and those are not high powers of `wk j`.
-/

namespace Div7

/-! ## Residues, types, covering -/

theorem rs_nil {a : Nat} (h : a < 7) : rs a [] = a := by
  simp [rs, Nat.mod_eq_of_lt h]

def Typed (e : Re) (a b : Nat) : Prop := ∀ w, Matches e w → rs a w = b

def Cov (e : Re) (a i : Nat) (u : List Char) : Prop :=
  ∃ p q, Matches e (p ++ u ++ q) ∧ rs a p = i

/-- Read from `i`, the word `u` never visits `j` (end points included). -/
def Av (j i : Nat) (u : List Char) : Prop := ∀ u1 u2, u = u1 ++ u2 → rs i u1 ≠ j

def pw (w : List Char) : Nat → List Char
  | 0 => []
  | n + 1 => w ++ pw w n

theorem pw_add (w : List Char) (m n : Nat) : pw w (m + n) = pw w m ++ pw w n := by
  induction m with
  | zero => simp [pw]
  | succ m ih =>
    have : m + 1 + n = (m + n) + 1 := by omega
    rw [this]
    simp [pw, ih]

theorem rs_pw {i : Nat} {w : List Char} (hi : i < 7) (hw : rs i w = i) : ∀ m, rs i (pw w m) = i := by
  intro m
  induction m with
  | zero => exact rs_nil hi
  | succ m ih => simp only [pw]; rw [rs_append, hw, ih]

theorem av_left {j i : Nat} {u1 u2 : List Char} (h : Av j i (u1 ++ u2)) : Av j i u1 := by
  intro s t hst
  exact h s (t ++ u2) (by rw [hst, List.append_assoc])

theorem av_right {j i : Nat} {u1 u2 : List Char} (h : Av j i (u1 ++ u2)) : Av j (rs i u1) u2 := by
  intro s t hst
  rw [← rs_append]
  exact h (u1 ++ s) t (by rw [hst, List.append_assoc])

theorem typed_cat_mk {F G : Re} {a k b : Nat} (hF : Typed F a k) (hG : Typed G k b) :
    Typed (.cat F G) a b := by
  intro w hw
  obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
  rw [rs_append, hF u hu, hG v hv]

theorem typed_cat_split {F G : Re} {a b : Nat} (h : Typed (.cat F G) a b)
    (hF : ∃ x, Matches F x) (hG : ∃ y, Matches G y) :
    ∃ k, k < 7 ∧ Typed F a k ∧ Typed G k b := by
  obtain ⟨x0, hx0⟩ := hF
  obtain ⟨y0, hy0⟩ := hG
  refine ⟨rs a x0, rs_lt _ _, ?_, ?_⟩
  · intro x hx
    have h1 := h _ (Matches.cat hx hy0)
    have h2 := h _ (Matches.cat hx0 hy0)
    rw [rs_append] at h1 h2
    have := rs_inj y0 _ _ (h1.trans h2.symm)
    have := rs_lt a x
    have := rs_lt a x0
    omega
  · intro y hy
    have := h _ (Matches.cat hx0 hy)
    rwa [rs_append] at this

theorem typed_star_mk {F : Re} {a : Nat} (ha : a < 7) (hF : Typed F a a) : Typed (.star F) a a := by
  have key : ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → rs a w = a := by
    intro x w hm
    induction hm with
    | set _ => intro hx; cases hx
    | eps => intro hx; cases hx
    | cat _ _ _ _ => intro hx; cases hx
    | altL _ _ => intro hx; cases hx
    | altR _ _ => intro hx; cases hx
    | starNil => intro _; exact rs_nil ha
    | @starCons r' u v h1 _ _ ih2 =>
      intro hx
      cases hx
      rw [rs_append, hF u h1, ih2 rfl]
  intro w hw
  exact key hw rfl

theorem typed_star {F : Re} {a b : Nat} (ha : a < 7) (h : Typed (.star F) a b) :
    b = a ∧ Typed F a a := by
  have hb : b = a := by
    have := h [] Matches.starNil
    rw [rs_nil ha] at this
    exact this.symm
  subst hb
  exact ⟨rfl, fun w hw => h w (star_single hw)⟩

theorem typed_plus {F : Re} {a b : Nat} (ha : a < 7) (h : Typed (.cat F (.star F)) a b)
    (hF : ∃ x, Matches F x) : b = a ∧ Typed F a a := by
  obtain ⟨x, hx⟩ := hF
  have h1 : rs a x = b := by
    have := h _ (Matches.cat hx Matches.starNil)
    simpa using this
  have h2 := h _ (Matches.cat hx (star_single hx))
  rw [rs_append, h1] at h2
  have := rs_inj x _ _ (h2.trans h1.symm)
  have hb : b < 7 := by rw [← h1]; exact rs_lt _ _
  have hb : b = a := by omega
  subst hb
  refine ⟨rfl, fun w hw => ?_⟩
  have := h _ (Matches.cat hw Matches.starNil)
  simpa using this

theorem cov_pw_le {e : Re} {a i : Nat} {w : List Char} {m M : Nat} (h : Cov e a i (pw w M))
    (hm : m ≤ M) : Cov e a i (pw w m) := by
  obtain ⟨p, q, hmt, hp⟩ := h
  have : M = m + (M - m) := by omega
  rw [this, pw_add] at hmt
  exact ⟨p, pw w (M - m) ++ q, by simpa [List.append_assoc] using hmt, hp⟩

theorem cov_pw_one {e : Re} {a i : Nat} {w : List Char} {M : Nat} (h : Cov e a i (pw w M))
    (hm : 1 ≤ M) : Cov e a i w := by
  have := cov_pw_le h hm
  simpa [pw] using this

/-- The states visited by a power of a closed walk are states visited by the walk. -/
theorem pw_states {i : Nat} {w : List Char} (hi : i < 7) (hw : rs i w = i) :
    ∀ (M : Nat) (u1 u2 : List Char), pw w M = u1 ++ u2 →
      ∃ t1 t2, w = t1 ++ t2 ∧ rs i u1 = rs i t1 := by
  intro M
  induction M with
  | zero =>
    intro u1 u2 h
    have : u1 = [] := by
      have := h.symm
      simp [pw] at this
      exact this.1
    subst this
    exact ⟨[], w, rfl, rfl⟩
  | succ M ih =>
    intro u1 u2 h
    simp only [pw] at h
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, _⟩
    · obtain ⟨t1, t2, ht, hr⟩ := ih a' u2 e2
      refine ⟨t1, t2, ht, ?_⟩
      rw [e1, rs_append, hw, hr]
    · exact ⟨u1, c', e1, rfl⟩

/-- Cutting a power in two leaves all but one of the factors whole. -/
theorem pw_split {i : Nat} {w : List Char} (hi : i < 7) (hw : rs i w = i) :
    ∀ (M : Nat) (u1 u2 : List Char), pw w M = u1 ++ u2 →
      ∃ m1 m2 t1 t2, u1 = pw w m1 ++ t1 ∧ u2 = t2 ++ pw w m2 ∧ M ≤ m1 + m2 + 1 ∧
        rs i (t1 ++ t2) = i := by
  intro M
  induction M with
  | zero =>
    intro u1 u2 h
    have := h.symm
    simp [pw] at this
    obtain ⟨rfl, rfl⟩ := this
    exact ⟨0, 0, [], [], by simp [pw], by simp [pw], by omega, rs_nil hi⟩
  | succ M ih =>
    intro u1 u2 h
    simp only [pw] at h
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · obtain ⟨m1, m2, t1, t2, h1, h2, h3, h4⟩ := ih a' u2 e2
      refine ⟨m1 + 1, m2, t1, t2, ?_, h2, by omega, h4⟩
      rw [e1, h1]
      simp [pw, List.append_assoc]
    · refine ⟨0, M, u1, c', by simp [pw], e2, by omega, ?_⟩
      rw [← e1]; exact hw

/-- A factor of a concatenation that is a high power: one side has a high power. -/
theorem cov_cat {F G : Re} {a k i : Nat} {w : List Char} {ga gb M : Nat}
    (hi : i < 7) (hw : rs i w = i) (hF : Typed F a k) (hM : ga + gb ≤ M)
    (h : Cov (.cat F G) a i (pw w M)) : Cov F a i (pw w ga) ∨ Cov G k i (pw w gb) := by
  obtain ⟨p, q, hm, hp⟩ := h
  obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
  have hk : rs a x = k := hF x hx
  rw [List.append_assoc] at hxy
  rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
  · -- x = p ++ a', pw ++ q = a' ++ y
    rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, e4⟩ | ⟨c'', e3, e4⟩
    · -- a' = pw ++ a'': the power lies inside x
      left
      refine cov_pw_le ⟨p, a'', ?_, hp⟩ (by omega : ga ≤ M)
      rw [e1, e3] at hx
      simpa [List.append_assoc] using hx
    · -- pw = a' ++ c'', y = c'' ++ q: the power straddles
      obtain ⟨m1, m2, t1, t2, h1, h2, h3, h4⟩ := pw_split hi hw M a' c'' e3
      by_cases hga : ga ≤ m1
      · left
        refine cov_pw_le ⟨p, t1, ?_, hp⟩ hga
        rw [e1, h1] at hx
        simpa [List.append_assoc] using hx
      · right
        refine cov_pw_le ⟨t2, q, ?_, ?_⟩ (by omega : gb ≤ m2)
        · rw [e4, h2] at hy
          simpa [List.append_assoc] using hy
        · have : k = rs i t1 := by
            rw [← hk, e1, h1, rs_append, hp, rs_append, rs_pw hi hw]
          rw [this, ← rs_append, h4]
  · -- p = x ++ c', y = c' ++ pw ++ q
    right
    refine cov_pw_le ⟨c', q, ?_, ?_⟩ (by omega : gb ≤ M)
    · rw [e2] at hy
      simpa [List.append_assoc] using hy
    · rw [← hp, e1, rs_append, hk]

/-- A factor of a word of a star lies inside one round, or contains a point between rounds. -/
theorem star_factor {F : Re} {a : Nat} (ha : a < 7) (hF : Typed F a a) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ p u q, w = p ++ u ++ q →
      (∃ p1 q1, Matches F (p1 ++ u ++ q1) ∧ rs a p1 = rs a p) ∨
      (∃ u1 u2, u = u1 ++ u2 ∧ rs a (p ++ u1) = a) := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ p u q h
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl, rfl⟩ := this
    exact .inr ⟨[], [], rfl, by simpa using rs_nil ha⟩
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx p u q h
    cases hx
    have hxa : rs a x = a := hF x h1
    rw [List.append_assoc] at h
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- p = x ++ a', rest = a' ++ (u ++ q)
      rcases ih2 rfl a' u q (by rw [e2, List.append_assoc]) with ⟨p1, q1, hm1, hs⟩ | ⟨u1, u2, hu, hs⟩
      · exact .inl ⟨p1, q1, hm1, by rw [hs, e1, rs_append, hxa]⟩
      · exact .inr ⟨u1, u2, hu, by rw [e1, List.append_assoc, rs_append, hxa, hs]⟩
    · -- x = p ++ c', u ++ q = c' ++ rest
      rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, _⟩ | ⟨c'', e3, _⟩
      · -- c' = u ++ a''
        refine .inl ⟨p, a'', ?_, rfl⟩
        rw [e1, e3] at h1
        simpa [List.append_assoc] using h1
      · -- u = c' ++ c''
        exact .inr ⟨c', c'', e3, by rw [← e1]; exact hxa⟩

/-! ## Cutting a part out: the relation between an expression and what is left -/

structure Rel (D : Nat → List Char → Prop) (E E' : Re) (a b j : Nat) : Prop where
  ne : (∃ x, Matches E x) → ∃ x, Matches E' x
  ty : Typed E' a b
  all : ∀ u, Matches E u → Av j a u → Matches E' u
  pre : ∀ u q, Matches E (u ++ q) → Av j a u → ∃ q', Matches E' (u ++ q')
  suf : ∀ p u, Matches E (p ++ u) → Av j (rs a p) u →
    ∃ p', Matches E' (p' ++ u) ∧ rs a p' = rs a p
  inn : ∀ p u q, Matches E (p ++ u ++ q) → Av j (rs a p) u →
    (∃ p' q', Matches E' (p' ++ u ++ q') ∧ rs a p' = rs a p) ∨ D (rs a p) u

theorem Rel.refl {D : Nat → List Char → Prop} {E : Re} {a b j : Nat} (h : Typed E a b) :
    Rel D E E a b j where
  ne := id
  ty := h
  all := fun _ hu _ => hu
  pre := fun _ q hm _ => ⟨q, hm⟩
  suf := fun p _ hm _ => ⟨p, hm, rfl⟩
  inn := fun p _ q hm _ => .inl ⟨p, q, hm, rfl⟩

theorem Rel.alt {D : Nat → List Char → Prop} {F F' G G' : Re} {a b j : Nat}
    (rF : Rel D F F' a b j) (rG : Rel D G G' a b j) : Rel D (.alt F G) (.alt F' G') a b j where
  ne := by
    rintro ⟨x, hx⟩
    rcases matches_alt_iff.mp hx with hx | hx
    · obtain ⟨x', hx'⟩ := rF.ne ⟨x, hx⟩
      exact ⟨x', .altL hx'⟩
    · obtain ⟨x', hx'⟩ := rG.ne ⟨x, hx⟩
      exact ⟨x', .altR hx'⟩
  ty := by
    intro w hw
    rcases matches_alt_iff.mp hw with hw | hw
    · exact rF.ty w hw
    · exact rG.ty w hw
  all := by
    intro u hu hav
    rcases matches_alt_iff.mp hu with hu | hu
    · exact .altL (rF.all u hu hav)
    · exact .altR (rG.all u hu hav)
  pre := by
    intro u q hm hav
    rcases matches_alt_iff.mp hm with hm | hm
    · obtain ⟨q', h⟩ := rF.pre u q hm hav
      exact ⟨q', .altL h⟩
    · obtain ⟨q', h⟩ := rG.pre u q hm hav
      exact ⟨q', .altR h⟩
  suf := by
    intro p u hm hav
    rcases matches_alt_iff.mp hm with hm | hm
    · obtain ⟨p', h, hs⟩ := rF.suf p u hm hav
      exact ⟨p', .altL h, hs⟩
    · obtain ⟨p', h, hs⟩ := rG.suf p u hm hav
      exact ⟨p', .altR h, hs⟩
  inn := by
    intro p u q hm hav
    rcases matches_alt_iff.mp hm with hm | hm
    · rcases rF.inn p u q hm hav with ⟨p', q', h, hs⟩ | hd
      · exact .inl ⟨p', q', .altL h, hs⟩
      · exact .inr hd
    · rcases rG.inn p u q hm hav with ⟨p', q', h, hs⟩ | hd
      · exact .inl ⟨p', q', .altR h, hs⟩
      · exact .inr hd

theorem Rel.cat {D : Nat → List Char → Prop} {F F' G G' : Re} {a k b j : Nat}
    (hF : Typed F a k) (rF : Rel D F F' a k j) (rG : Rel D G G' k b j) :
    Rel D (.cat F G) (.cat F' G') a b j where
  ne := by
    rintro ⟨w, hw⟩
    obtain ⟨x, y, _, hx, hy⟩ := matches_cat_iff.mp hw
    obtain ⟨x', hx'⟩ := rF.ne ⟨x, hx⟩
    obtain ⟨y', hy'⟩ := rG.ne ⟨y, hy⟩
    exact ⟨x' ++ y', .cat hx' hy'⟩
  ty := typed_cat_mk rF.ty rG.ty
  all := by
    intro u hu hav
    obtain ⟨x, y, rfl, hx, hy⟩ := matches_cat_iff.mp hu
    have h2 := av_right hav
    rw [hF x hx] at h2
    exact .cat (rF.all x hx (av_left hav)) (rG.all y hy h2)
  pre := by
    intro u q hm hav
    obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
    rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- x = u ++ a', q = a' ++ y
      rw [e1] at hx
      obtain ⟨q1, h1⟩ := rF.pre u a' hx hav
      obtain ⟨y', hy'⟩ := rG.ne ⟨y, hy⟩
      exact ⟨q1 ++ y', by simpa [List.append_assoc] using Matches.cat h1 hy'⟩
    · -- u = x ++ c', y = c' ++ q
      rw [e1] at hav
      have h2 := av_right hav
      rw [hF x hx] at h2
      rw [e2] at hy
      obtain ⟨q', h3⟩ := rG.pre c' q hy h2
      refine ⟨q', ?_⟩
      rw [e1]
      simpa [List.append_assoc] using Matches.cat (rF.all x hx (av_left hav)) h3
  suf := by
    intro p u hm hav
    obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
    have hk : rs a x = k := hF x hx
    rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- x = p ++ a', u = a' ++ y
      rw [e1] at hx
      rw [e2] at hav
      obtain ⟨p', h1, hs⟩ := rF.suf p a' hx (av_left hav)
      have h2 := av_right hav
      rw [← rs_append, ← e1, hk] at h2
      refine ⟨p', ?_, hs⟩
      rw [e2]
      simpa [List.append_assoc] using Matches.cat h1 (rG.all y hy h2)
    · -- p = x ++ c', y = c' ++ u
      rw [e2] at hy
      have hpc : rs a p = rs k c' := by rw [e1, rs_append, hk]
      rw [hpc] at hav
      obtain ⟨p', h1, hs⟩ := rG.suf c' u hy hav
      obtain ⟨x', hx'⟩ := rF.ne ⟨x, hx⟩
      refine ⟨x' ++ p', by simpa [List.append_assoc] using Matches.cat hx' h1, ?_⟩
      rw [rs_append, rF.ty x' hx', hs, hpc]
  inn := by
    intro p u q hm hav
    obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
    have hk : rs a x = k := hF x hx
    rw [List.append_assoc] at hxy
    rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- x = p ++ a', u ++ q = a' ++ y
      rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, e4⟩ | ⟨c'', e3, e4⟩
      · -- a' = u ++ a'', q = a'' ++ y
        rw [e1, e3, ← List.append_assoc] at hx
        obtain ⟨y', hy'⟩ := rG.ne ⟨y, hy⟩
        rcases rF.inn p u a'' hx hav with ⟨p', q', h1, hs⟩ | hd
        · exact .inl ⟨p', q' ++ y', by simpa [List.append_assoc] using Matches.cat h1 hy', hs⟩
        · exact .inr hd
      · -- u = a' ++ c'', y = c'' ++ q
        rw [e1] at hx
        rw [e3] at hav
        obtain ⟨p', h1, hs⟩ := rF.suf p a' hx (av_left hav)
        have h2 := av_right hav
        rw [← rs_append, ← e1, hk] at h2
        rw [e4] at hy
        obtain ⟨q', h3⟩ := rG.pre c'' q hy h2
        refine .inl ⟨p', q', ?_, hs⟩
        rw [e3]
        simpa [List.append_assoc] using Matches.cat h1 h3
    · -- p = x ++ c', y = c' ++ (u ++ q)
      rw [e2, ← List.append_assoc] at hy
      have hpc : rs a p = rs k c' := by rw [e1, rs_append, hk]
      rw [hpc] at hav ⊢
      obtain ⟨x', hx'⟩ := rF.ne ⟨x, hx⟩
      rcases rG.inn c' u q hy hav with ⟨p', q', h1, hs⟩ | hd
      · refine .inl ⟨x' ++ p', q', by simpa [List.append_assoc] using Matches.cat hx' h1, ?_⟩
        rw [rs_append, rF.ty x' hx', hs]
      · exact .inr hd

section Star

variable {D : Nat → List Char → Prop} {F F' : Re} {a j : Nat}

theorem star_all (hF : Typed F a a) (r : Rel D F F' a a j) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → Av j a w → Matches (.star F') w := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil => intro _ _; exact .starNil
  | @starCons r' u v h1 _ _ ih2 =>
    intro hx hav
    cases hx
    have h2 := av_right hav
    rw [hF u h1] at h2
    exact .starCons (r.all u h1 (av_left hav)) (ih2 rfl h2)

theorem star_pre (hF : Typed F a a) (r : Rel D F F' a a j) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ u q, w = u ++ q → Av j a u →
      ∃ q', Matches (.star F') (u ++ q') := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ u q h _
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl⟩ := this
    exact ⟨[], .starNil⟩
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx u q h hav
    cases hx
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, _⟩
    · -- u = x ++ a', rest = a' ++ q
      rw [e1] at hav
      have h3 := av_right hav
      rw [hF x h1] at h3
      obtain ⟨q', h4⟩ := ih2 rfl a' q e2 h3
      refine ⟨q', ?_⟩
      rw [e1]
      simpa [List.append_assoc] using Matches.starCons (r.all x h1 (av_left hav)) h4
    · -- x = u ++ c'
      rw [e1] at h1
      obtain ⟨q1, h3⟩ := r.pre u c' h1 hav
      exact ⟨q1, star_single h3⟩

theorem star_suf (hF : Typed F a a) (r : Rel D F F' a a j) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ p u, w = p ++ u →
      Av j (rs a p) u → ∃ p', Matches (.star F') (p' ++ u) ∧ rs a p' = rs a p := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ p u h _
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl⟩ := this
    exact ⟨[], .starNil, rfl⟩
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx p u h hav
    cases hx
    have hxa : rs a x = a := hF x h1
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- p = x ++ a', rest = a' ++ u
      have hp : rs a p = rs a a' := by rw [e1, rs_append, hxa]
      rw [hp] at hav ⊢
      exact ih2 rfl a' u e2 hav
    · -- x = p ++ c', u = c' ++ rest
      rw [e1] at h1
      rw [e2] at hav
      obtain ⟨p', h3, hs⟩ := r.suf p c' h1 (av_left hav)
      have h4 := av_right hav
      rw [← rs_append, ← e1, hxa] at h4
      refine ⟨p', ?_, hs⟩
      rw [e2]
      simpa [List.append_assoc] using Matches.starCons h3 (star_all hF r h2 rfl h4)

theorem star_inn (hF : Typed F a a) (r : Rel D F F' a a j) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ p u q, w = p ++ u ++ q →
      Av j (rs a p) u →
      (∃ p' q', Matches (.star F') (p' ++ u ++ q') ∧ rs a p' = rs a p) ∨ D (rs a p) u := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ p u q h _
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl, rfl⟩ := this
    exact .inl ⟨[], [], .starNil, rfl⟩
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx p u q h hav
    cases hx
    have hxa : rs a x = a := hF x h1
    rw [List.append_assoc] at h
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- p = x ++ a', rest = a' ++ (u ++ q)
      have hp : rs a p = rs a a' := by rw [e1, rs_append, hxa]
      rw [hp] at hav ⊢
      exact ih2 rfl a' u q (by rw [e2, List.append_assoc]) hav
    · -- x = p ++ c', u ++ q = c' ++ rest
      rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, _⟩ | ⟨c'', e3, e4⟩
      · -- c' = u ++ a''
        rw [e1, e3, ← List.append_assoc] at h1
        rcases r.inn p u a'' h1 hav with ⟨p', q', h3, hs⟩ | hd
        · exact .inl ⟨p', q', star_single h3, hs⟩
        · exact .inr hd
      · -- u = c' ++ c'', rest = c'' ++ q
        rw [e1] at h1
        rw [e3] at hav
        obtain ⟨p', h3, hs⟩ := r.suf p c' h1 (av_left hav)
        have h4 := av_right hav
        rw [← rs_append, ← e1, hxa] at h4
        obtain ⟨q', h5⟩ := star_pre hF r h2 rfl c'' q e4 h4
        refine .inl ⟨p', q', ?_, hs⟩
        rw [e3]
        simpa [List.append_assoc] using Matches.starCons h3 h5

theorem Rel.star (ha : a < 7) (hF : Typed F a a) (r : Rel D F F' a a j) :
    Rel D (.star F) (.star F') a a j where
  ne := fun _ => ⟨[], .starNil⟩
  ty := typed_star_mk ha r.ty
  all := fun _ hu hav => star_all hF r hu rfl hav
  pre := fun u q hm hav => star_pre hF r hm rfl u q rfl hav
  suf := fun p u hm hav => star_suf hF r hm rfl p u rfl hav
  inn := fun p u q hm hav => star_inn hF r hm rfl p u q rfl hav

end Star

/-! ## The invariant -/

/-- Power to which a walk has to be covered by an expression with `k` atoms. -/
def thr (k : Nat) : Nat := if k = 0 then 1 else 2 * k

theorem thr_pos (k : Nat) : 1 ≤ thr k := by unfold thr; split <;> omega
theorem thr_mono {k k' : Nat} (h : k ≤ k') : thr k ≤ thr k' := by unfold thr; split <;> split <;> omega
theorem thr_add {a b : Nat} (ha : a ≠ 0) (hb : b ≠ 0) : thr a + thr b ≤ thr (a + b) := by
  unfold thr
  rw [if_neg ha, if_neg hb, if_neg (by omega)]
  omega
theorem thr_two {k : Nat} (h : k ≠ 0) : 2 ≤ thr k := by unfold thr; split <;> omega

/-- Every typed expression covering `w` from `i` has at least `f` atoms. -/
def Hard (f i : Nat) (w : List Char) : Prop :=
  ∀ (E : Re) (k a b : Nat), Sz E k → a < 7 → Typed E a b → Cov E a i w → f ≤ k

structure Good1 (C : List Nat) (f l i : Nat) (w : List Char) : Prop where
  lt : i < 7
  ne : w ≠ []
  closed : rs i w = i
  inside : ∀ u v, w = u ++ v → rs i u ∈ C ∧ rs i u ≠ l
  hard : Hard f i w

section Step

variable (C : List Nat) (f : Nat) (an : Nat → Nat) (wk : Nat → List Char)

def Big (E : Re) (a k l : Nat) : Prop := Cov E a (an l) (pw (wk l) (thr k))

def DInv (E : Re) (k a b : Nat) : Prop :=
  2 * f ≤ k ∨ (∀ l ∈ C, ¬ Big an wk E a k l) ∨
  ∃ (j : Nat) (E' : Re) (D : Nat → List Char → Prop),
    j ∈ C ∧ f ≤ k ∧ Sz E' (k - f) ∧ Rel D E E' a b j ∧
    ∀ M, thr k ≤ M → ¬ D (an j) (pw (wk j) M)

variable {C f an wk}

theorem big_mono {E : Re} {a k k' l : Nat} (h : Big an wk E a k' l) (hk : k ≤ k') :
    Big an wk E a k l := cov_pw_le h (thr_mono hk)

theorem inv_mono {E : Re} {k k' a b : Nat} (h : DInv C f an wk E k a b) (hk : k ≤ k') :
    DInv C f an wk E k' a b := by
  rcases h with h | h | ⟨j, E', D, hj, hf, hs, hr, hd⟩
  · exact .inl (by omega)
  · exact .inr (.inl (fun l hl hb => h l hl (big_mono hb hk)))
  · exact .inr (.inr ⟨j, E', D, hj, by omega, Sz.mono hs (by omega), hr,
      fun M hM => hd M (Nat.le_trans (thr_mono hk) hM)⟩)

theorem pw_length (w : List Char) (n : Nat) : (pw w n).length = n * w.length := by
  induction n with
  | zero => simp [pw]
  | succ n ih => simp [pw, ih, Nat.succ_mul]; omega

theorem no_big_of_short {E : Re} {a k : Nat} (hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l))
    (hk : k ≠ 0) (hE : ∀ w, Matches E w → w.length ≤ 1) : ∀ l ∈ C, ¬ Big an wk E a k l := by
  intro l hl ⟨p, q, hm, _⟩
  have h1 := hE _ hm
  have h2 := thr_two hk
  have h3 : 1 ≤ (wk l).length := by
    cases hw : wk l with
    | nil => exact absurd hw (hyp l hl).ne
    | cons _ _ => simp
  simp only [List.length_append, pw_length] at h1
  have : 2 * 1 ≤ thr k * (wk l).length := Nat.mul_le_mul h2 h3
  omega

theorem no_big_of_empty {E : Re} {a k : Nat} (hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l))
    (hE : ∀ w, Matches E w → w = []) : ∀ l ∈ C, ¬ Big an wk E a k l := by
  intro l hl ⟨p, q, hm, _⟩
  have h1 := congrArg List.length (hE _ hm)
  have h2 := thr_pos k
  have h3 : 1 ≤ (wk l).length := by
    cases hw : wk l with
    | nil => exact absurd hw (hyp l hl).ne
    | cons _ _ => simp
  simp only [List.length_append, pw_length, List.length_nil] at h1
  have : 1 * 1 ≤ thr k * (wk l).length := Nat.mul_le_mul h2 h3
  omega

/-- A star (or plus) none of whose rounds covers a high power, but which covers one itself. -/
theorem create {F E : Re} {k a : Nat} (hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l))
    (hsub : ∀ w, Matches E w → Matches (.star F) w) (hk : Sz E k) (ha : a < 7)
    (hF : Typed F a a) (hnone : ∀ l ∈ C, ¬ Big an wk F a k l)
    {l0 : Nat} (hl0 : l0 ∈ C) (hbig : Big an wk E a k l0) : DInv C f an wk E k a a := by
  have hE : Typed E a a := fun w hw => typed_star_mk ha hF w (hsub w hw)
  have g0 := hyp l0 hl0
  -- the residue of the star lies on the walk, so in `C`
  have haC : a ∈ C := by
    obtain ⟨p, q, hm, hp⟩ := hbig
    rcases star_factor ha hF (hsub _ hm) rfl p _ q rfl with ⟨p1, q1, hm1, hs⟩ | ⟨u1, u2, hu, hs⟩
    · exact absurd ⟨p1, q1, hm1, hs.trans hp⟩ (hnone l0 hl0)
    · obtain ⟨t1, t2, ht, hr⟩ := pw_states g0.lt g0.closed _ u1 u2 hu
      rw [rs_append, hp, hr] at hs
      rw [← hs]
      exact (g0.inside t1 t2 ht).1
  have hf : f ≤ k := g0.hard E k a a hk ha hE (cov_pw_one hbig (thr_pos k))
  refine .inr (.inr ⟨a, .eps, fun i u => Cov F a i u, haC, hf, Sz.mono Sz.eps (Nat.zero_le _), ?_, ?_⟩)
  · refine ⟨fun _ => ⟨[], .eps⟩, ?_, ?_, ?_, ?_, ?_⟩
    · intro w hw
      rw [matches_eps_iff.mp hw]
      exact rs_nil ha
    · intro u _ hav
      exact absurd (rs_nil ha) (hav [] u rfl)
    · intro u q _ hav
      exact absurd (rs_nil ha) (hav [] u rfl)
    · intro p u hm hav
      refine absurd ?_ (hav u [] (by simp))
      rw [← rs_append]
      exact hE _ hm
    · intro p u q hm hav
      rcases star_factor ha hF (hsub _ hm) rfl p u q rfl with ⟨p1, q1, hm1, hs⟩ | ⟨u1, u2, hu, hs⟩
      · exact .inr ⟨p1, q1, hm1, hs⟩
      · rw [rs_append] at hs
        exact absurd hs (hav u1 u2 hu)
  · intro M hM hd
    exact hnone a haC (cov_pw_le hd hM)

theorem inv_all (hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l)) :
    ∀ {E : Re} {k : Nat}, Sz E k → ∀ a b, a < 7 → Typed E a b → DInv C f an wk E k a b := by
  intro E k h
  induction h with
  | eps =>
    intro a b _ _
    exact .inr (.inl (no_big_of_empty hyp (fun w hw => matches_eps_iff.mp hw)))
  | set S =>
    intro a b _ _
    refine .inr (.inl (no_big_of_short hyp (by omega) ?_))
    intro w hw
    obtain ⟨c, rfl, _⟩ := matches_set_iff.mp hw
    simp
  | @cat F G ka kb hsF hsG ihF ihG =>
    intro a b ha ht
    by_cases hFn : ∃ x, Matches F x
    · by_cases hGn : ∃ y, Matches G y
      · obtain ⟨k, hk7, hF, hG⟩ := typed_cat_split ht hFn hGn
        have cov : ∀ l ∈ C, Big an wk (.cat F G) a (ka + kb) l →
            Big an wk F a ka l ∨ Big an wk G k kb l := by
          intro l hl hb
          have gl := hyp l hl
          by_cases hka : ka = 0
          · right
            obtain ⟨p, q, hm, hp⟩ := hb
            obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
            have hx0 := sz_zero hsF hka x hx
            subst hx0
            have hak : k = a := by
              have := hF [] hx
              rw [rs_nil ha] at this
              exact this.symm
            subst hak
            simp only [List.nil_append] at hxy
            rw [← hxy] at hy
            rw [hka, Nat.zero_add] at hy
            exact ⟨p, q, hy, hp⟩
          · by_cases hkb : kb = 0
            · left
              obtain ⟨p, q, hm, hp⟩ := hb
              obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
              have hy0 := sz_zero hsG hkb y hy
              subst hy0
              simp only [List.append_nil] at hxy
              rw [← hxy] at hx
              rw [hkb, Nat.add_zero] at hx
              exact ⟨p, q, hx, hp⟩
            · exact cov_cat gl.lt gl.closed hF (thr_add hka hkb) hb
        rcases ihF a k ha hF with h1 | h1 | ⟨j, F', D, hj, hf, hs, hr, hd⟩
        · exact .inl (by omega)
        · rcases ihG k b hk7 hG with h2 | h2 | ⟨j, G', D, hj, hf, hs, hr, hd⟩
          · exact .inl (by omega)
          · refine .inr (.inl (fun l hl hb => ?_))
            rcases cov l hl hb with hb | hb
            · exact h1 l hl hb
            · exact h2 l hl hb
          · exact .inr (.inr ⟨j, .cat F G', D, hj, by omega,
              Sz.mono (Sz.cat hsF hs) (by omega), Rel.cat hF (Rel.refl hF) hr,
              fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩)
        · rcases ihG k b hk7 hG with h2 | h2 | ⟨j2, G', D2, _, hf2, _, _, _⟩
          · exact .inl (by omega)
          · exact .inr (.inr ⟨j, .cat F' G, D, hj, by omega,
              Sz.mono (Sz.cat hs hsG) (by omega), Rel.cat hF hr (Rel.refl hG),
              fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩)
          · exact .inl (by omega)
      · refine .inr (.inl (fun l _ hb => ?_))
        obtain ⟨p, q, hm, _⟩ := hb
        obtain ⟨x, y, _, _, hy⟩ := matches_cat_iff.mp hm
        exact hGn ⟨y, hy⟩
    · refine .inr (.inl (fun l _ hb => ?_))
      obtain ⟨p, q, hm, _⟩ := hb
      obtain ⟨x, y, _, hx, _⟩ := matches_cat_iff.mp hm
      exact hFn ⟨x, hx⟩
  | @alt F G ka kb hsF hsG ihF ihG =>
    intro a b ha ht
    have hF : Typed F a b := fun w hw => ht w (.altL hw)
    have hG : Typed G a b := fun w hw => ht w (.altR hw)
    have cov : ∀ l ∈ C, Big an wk (.alt F G) a (ka + kb) l →
        Big an wk F a ka l ∨ Big an wk G a kb l := by
      intro l hl hb
      obtain ⟨p, q, hm, hp⟩ := hb
      rcases matches_alt_iff.mp hm with hm | hm
      · exact .inl (big_mono ⟨p, q, hm, hp⟩ (by omega))
      · exact .inr (big_mono ⟨p, q, hm, hp⟩ (by omega))
    rcases ihF a b ha hF with h1 | h1 | ⟨j, F', D, hj, hf, hs, hr, hd⟩
    · exact .inl (by omega)
    · rcases ihG a b ha hG with h2 | h2 | ⟨j, G', D, hj, hf, hs, hr, hd⟩
      · exact .inl (by omega)
      · refine .inr (.inl (fun l hl hb => ?_))
        rcases cov l hl hb with hb | hb
        · exact h1 l hl hb
        · exact h2 l hl hb
      · exact .inr (.inr ⟨j, .alt F G', D, hj, by omega,
          Sz.mono (Sz.alt hsF hs) (by omega), Rel.alt (Rel.refl hF) hr,
          fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩)
    · rcases ihG a b ha hG with h2 | h2 | ⟨j2, G', D2, _, hf2, _, _, _⟩
      · exact .inl (by omega)
      · exact .inr (.inr ⟨j, .alt F' G, D, hj, by omega,
          Sz.mono (Sz.alt hs hsG) (by omega), Rel.alt hr (Rel.refl hG),
          fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩)
      · exact .inl (by omega)
  | @star F k hsF ihF =>
    intro a b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    rcases ihF b b ha hF with h1 | h1 | ⟨j, F', D, hj, hf, hs, hr, hd⟩
    · exact .inl h1
    · by_cases hb : ∀ l ∈ C, ¬ Big an wk (.star F) b k l
      · exact .inr (.inl hb)
      · have : ∃ l, l ∈ C ∧ Big an wk (.star F) b k l := Classical.byContradiction (fun hn =>
          hb (fun l hl hbl => hn ⟨l, hl, hbl⟩))
        obtain ⟨l0, hl0, hbig⟩ := this
        exact create hyp (fun _ hw => hw) (Sz.star hsF) ha hF h1 hl0 hbig
    · exact .inr (.inr ⟨j, .star F', D, hj, hf, Sz.star hs, Rel.star ha hF hr, hd⟩)
  | @plus F k hsF ihF =>
    intro a b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      rcases ihF b b ha hF with h1 | h1 | ⟨j, F', D, hj, hf, hs, hr, hd⟩
      · exact .inl h1
      · by_cases hb : ∀ l ∈ C, ¬ Big an wk (.cat F (.star F)) b k l
        · exact .inr (.inl hb)
        · have : ∃ l, l ∈ C ∧ Big an wk (.cat F (.star F)) b k l :=
            Classical.byContradiction (fun hn => hb (fun l hl hbl => hn ⟨l, hl, hbl⟩))
          obtain ⟨l0, hl0, hbig⟩ := this
          refine create hyp ?_ (Sz.plus hsF) ha hF h1 hl0 hbig
          intro w hw
          obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
          exact .starCons hu hv
      · exact .inr (.inr ⟨j, .cat F' (.star F'), D, hj, hf, Sz.plus hs,
          Rel.cat hF hr (Rel.star ha hF hr), hd⟩)
    · refine .inr (.inl (fun l _ hb => ?_))
      obtain ⟨p, q, hm, _⟩ := hb
      obtain ⟨x, y, _, hx, _⟩ := matches_cat_iff.mp hm
      exact hFn ⟨x, hx⟩
  | @mono E k k' _ hle ih =>
    intro a b ha ht
    exact inv_mono (ih a b ha ht) hle

/-- The doubling step for one expression. -/
theorem main_step (hyp : ∀ l ∈ C, Good1 C f l (an l) (wk l)) (hC : C ≠ [])
    {E : Re} {k a b : Nat} (hs : Sz E k) (ha : a < 7) (ht : Typed E a b)
    (hbig : ∀ l ∈ C, Big an wk E a k l) : 2 * f ≤ k := by
  rcases inv_all hyp hs a b ha ht with h | h | ⟨j, E', D, hj, hf, hs', hr, hd⟩
  · exact h
  · cases C with
    | nil => exact absurd rfl hC
    | cons c _ => exact absurd (hbig c (by simp)) (h c (by simp))
  · have gj := hyp j hj
    obtain ⟨p, q, hm, hp⟩ := hbig j hj
    have hav : Av j (rs a p) (pw (wk j) (thr k)) := by
      intro u1 u2 hu
      obtain ⟨t1, t2, ht12, hr12⟩ := pw_states gj.lt gj.closed _ u1 u2 hu
      rw [hp, hr12]
      exact (gj.inside t1 t2 ht12).2
    rcases hr.inn p _ q hm hav with ⟨p', q', hm', hs2⟩ | hdd
    · have hc : Cov E' a (an j) (wk j) := cov_pw_one ⟨p', q', hm', hs2.trans hp⟩ (thr_pos k)
      have := gj.hard E' (k - f) a b hs' ha hr.ty hc
      omega
    · rw [hp] at hdd
      exact absurd hdd (hd _ (Nat.le_refl _))

end Step

end Div7
