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
(`star_step` in `Levels.lean` is the form of this step that is used).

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
theorem pw_states {i : Nat} {w : List Char} (_hi : i < 7) (hw : rs i w = i) :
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
  vis : ∀ p q, Matches E (p ++ q) → rs a p = j → ∃ p' q', Matches E' (p' ++ q') ∧ rs a p' = j

theorem Rel.refl {D : Nat → List Char → Prop} {E : Re} {a b j : Nat} (h : Typed E a b) :
    Rel D E E a b j where
  ne := id
  ty := h
  all := fun _ hu _ => hu
  pre := fun _ q hm _ => ⟨q, hm⟩
  suf := fun p _ hm _ => ⟨p, hm, rfl⟩
  inn := fun p _ q hm _ => .inl ⟨p, q, hm, rfl⟩
  vis := fun p q hm hp => ⟨p, q, hm, hp⟩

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
  vis := by
    intro p q hm hp
    rcases matches_alt_iff.mp hm with hm | hm
    · obtain ⟨p', q', h, hs⟩ := rF.vis p q hm hp
      exact ⟨p', q', .altL h, hs⟩
    · obtain ⟨p', q', h, hs⟩ := rG.vis p q hm hp
      exact ⟨p', q', .altR h, hs⟩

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
  vis := by
    intro p q hm hp
    obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
    have hk : rs a x = k := hF x hx
    rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- x = p ++ a', q = a' ++ y
      rw [e1] at hx
      obtain ⟨p', q', h1, hs⟩ := rF.vis p a' hx hp
      obtain ⟨y', hy'⟩ := rG.ne ⟨y, hy⟩
      exact ⟨p', q' ++ y', by simpa [List.append_assoc] using Matches.cat h1 hy', hs⟩
    · -- p = x ++ c', y = c' ++ q
      rw [e2] at hy
      have hpc : rs k c' = j := by rw [← hp, e1, rs_append, hk]
      obtain ⟨p', q', h1, hs⟩ := rG.vis c' q hy hpc
      obtain ⟨x', hx'⟩ := rF.ne ⟨x, hx⟩
      exact ⟨x' ++ p', q', by simpa [List.append_assoc] using Matches.cat hx' h1,
        by rw [rs_append, rF.ty x' hx', hs]⟩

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

/-- A word of a star that visits `j` has a round that visits `j`. -/
theorem star_vis (hF : Typed F a a) (hne : a ≠ j) (ha : a < 7) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ p q, w = p ++ q → rs a p = j →
      ∃ p1 q1, Matches F (p1 ++ q1) ∧ rs a p1 = j := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ p q h hp
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl⟩ := this
    rw [rs_nil ha] at hp
    exact absurd hp hne
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx p q h hp
    cases hx
    have hxa : rs a x = a := hF x h1
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · exact ih2 rfl a' q e2 (by rw [← hp, e1, rs_append, hxa])
    · exact ⟨p, c', by rw [← e1]; exact h1, hp⟩

/-- The rounds that avoid `j` can be taken from another expression. -/
theorem star_av (hF : Typed F a a) (hall : ∀ u, Matches F u → Av j a u → Matches F' u) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → Av j a w → Matches (.star F') w := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil => intro _ _; exact .starNil
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx hav
    cases hx
    have h3 := av_right hav
    rw [hF x h1] at h3
    exact .starCons (hall x h1 (av_left hav)) (ih2 rfl h3)

theorem star_mono (h : ∀ u, Matches F' u → Matches F u) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F' → Matches (.star F) w := by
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
    exact .starCons (h x h1) (ih2 rfl)

/-- A factor of a word of a star lies inside one round, or a round ends inside it. -/
theorem star_cut (ha : a < 7) (hF : Typed F a a) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ p A r, w = p ++ A ++ r →
      (∃ p1 q1, Matches F (p1 ++ A ++ q1) ∧ rs a p1 = rs a p) ∨
      (∃ A1 A2, A = A1 ++ A2 ∧ rs a (p ++ A1) = a ∧ Matches (.star F) (A2 ++ r)) := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ p A r h
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl, rfl⟩ := this
    exact .inr ⟨[], [], rfl, by simpa using rs_nil ha, .starNil⟩
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx p A r h
    cases hx
    have hxa : rs a x = a := hF x h1
    rw [List.append_assoc] at h
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- p = x ++ a', rest = a' ++ (A ++ r)
      rcases ih2 rfl a' A r (by rw [e2, List.append_assoc]) with
        ⟨p1, q1, hm1, hs⟩ | ⟨A1, A2, hA, hs, hrest⟩
      · exact .inl ⟨p1, q1, hm1, by rw [hs, e1, rs_append, hxa]⟩
      · exact .inr ⟨A1, A2, hA, by rw [e1, List.append_assoc, rs_append, hxa, hs], hrest⟩
    · -- x = p ++ c', A ++ r = c' ++ rest
      rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, _⟩ | ⟨c'', e3, e4⟩
      · -- c' = A ++ a''
        refine .inl ⟨p, a'', ?_, rfl⟩
        rw [e1, e3] at h1
        simpa [List.append_assoc] using h1
      · -- A = c' ++ c'', rest = c'' ++ r
        exact .inr ⟨c', c'', e3, by rw [← e1]; exact hxa, by rw [← e4]; exact h2⟩

/-- From a point between rounds: the rounds up to the end of `U`, if no round covers `A`. -/
theorem star_rounds (ha : a < 7) (hF : Typed F a a) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star F → ∀ U A q, w = U ++ A ++ q →
      (¬ ∃ p1 q1, Matches F (p1 ++ A ++ q1) ∧ rs a p1 = rs a U) →
      (∀ r, Matches F r → ∀ x1 y1, U ++ A = x1 ++ r ++ y1 → rs a x1 = a → Matches F' r) →
      ∃ y y', A ++ q = y ++ y' ∧ Matches (.star F') (U ++ y) := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil =>
    intro _ U A q h _ _
    have := h.symm
    simp at this
    obtain ⟨rfl, rfl, rfl⟩ := this
    exact ⟨[], [], rfl, .starNil⟩
  | @starCons r' x rest h1 h2 _ ih2 =>
    intro hx U A q h hno hgood
    cases hx
    have hxa : rs a x = a := hF x h1
    rw [List.append_assoc] at h
    rcases List.append_eq_append_iff.mp h with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- U = x ++ a', rest = a' ++ (A ++ q)
      have hx' : Matches F' x :=
        hgood x h1 [] (a' ++ A) (by rw [e1]; simp [List.append_assoc]) (rs_nil ha)
      have hUa : rs a U = rs a a' := by rw [e1, rs_append, hxa]
      obtain ⟨y, y', hy, hm'⟩ := ih2 rfl a' A q (by rw [e2, List.append_assoc])
        (fun ⟨p1, q1, hm1, hs1⟩ => hno ⟨p1, q1, hm1, hs1.trans hUa.symm⟩)
        (fun r hr x1 y1 e hs => hgood r hr (x ++ x1) y1
          (by rw [e1, List.append_assoc, e]; simp [List.append_assoc])
          (by rw [rs_append, hxa, hs]))
      refine ⟨y, y', hy, ?_⟩
      rw [e1, List.append_assoc]
      exact .starCons hx' hm'
    · -- x = U ++ c', A ++ q = c' ++ rest
      rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, _⟩ | ⟨c'', e3, _⟩
      · -- c' = A ++ a''
        refine absurd ⟨U, a'', ?_, rfl⟩ hno
        rw [e1, e3] at h1
        simpa [List.append_assoc] using h1
      · -- A = c' ++ c''
        have hx' : Matches F' x :=
          hgood x h1 [] c'' (by rw [e1, e3]; simp [List.append_assoc]) (rs_nil ha)
        refine ⟨c', c'' ++ q, by rw [e3, List.append_assoc], ?_⟩
        rw [← e1]
        simpa using Matches.starCons hx' (Matches.starNil (r := F'))

theorem Rel.star (ha : a < 7) (hF : Typed F a a) (r : Rel D F F' a a j) :
    Rel D (.star F) (.star F') a a j where
  ne := fun _ => ⟨[], .starNil⟩
  ty := typed_star_mk ha r.ty
  all := fun _ hu hav => star_all hF r hu rfl hav
  pre := fun u q hm hav => star_pre hF r hm rfl u q rfl hav
  suf := fun p u hm hav => star_suf hF r hm rfl p u rfl hav
  inn := fun p u q hm hav => star_inn hF r hm rfl p u q rfl hav
  vis := by
    intro p q hm hp
    by_cases hj : a = j
    · exact ⟨[], [], .starNil, by rw [rs_nil ha]; exact hj⟩
    · obtain ⟨p1, q1, h1, hs⟩ := star_vis hF hj ha hm rfl p q rfl hp
      obtain ⟨p', q', h2, hs'⟩ := r.vis p1 q1 h1 hs
      exact ⟨p', q', star_single h2, hs'⟩

end Star

/-! ## The invariant -/

/-- Power to which a walk has to be covered by an expression with `k` atoms. -/
def thr (k : Nat) : Nat := if k = 0 then 1 else 2 * k

theorem thr_pos (k : Nat) : 1 ≤ thr k := by unfold thr; split <;> omega
theorem thr_mono {k k' : Nat} (h : k ≤ k') : thr k ≤ thr k' := by unfold thr; split <;> split <;> omega
theorem thr_add {a b : Nat} (ha : a ≠ 0) (hb : b ≠ 0) : thr a + thr b ≤ thr (a + b) := by
  unfold thr
  simp only [ha, hb, show ¬ (a + b = 0) by omega, if_false]
  omega
theorem thr_two {k : Nat} (h : k ≠ 0) : 2 ≤ thr k := by unfold thr; split <;> omega

/-! ## Counting atoms relative to a set of edges -/

/-- Both ends of the edge lie in `C`. -/
def inC (C : List Nat) (q t : Nat) : Prop := q ∈ C ∧ t ∈ C

/-- The two edges between `l0` and `j`. -/
def R (l0 j q t : Nat) : Prop := (q = l0 ∧ t = j) ∨ (q = j ∧ t = l0)

/-- `SzP P V E a k`: started in `a`, the atoms of `E` that read an edge in `P`,
together with the `*`, `+`, `|` and `?` of the parts that start at a residue in
`V`, have total weight at most `k`. -/
inductive SzP (P : Nat → Nat → Prop) (V : Nat → Prop) : Re → Nat → Nat → Prop
  | emp {E : Re} {a : Nat} : (∀ w, ¬ Matches E w) → SzP P V E a 0
  | eps {a : Nat} : SzP P V .eps a 0
  | setIn {a : Nat} (S : List Char) : (∀ c ∈ S, c ∈ digits) → SzP P V (.set S) a (wt S)
  | setOut {a : Nat} (S : List Char) : (∀ c ∈ S, ¬ P a (rs a [c])) → SzP P V (.set S) a 0
  | cat {F G : Re} {a m ka kb : Nat} : SzP P V F a ka → Typed F a m → SzP P V G m kb →
      SzP P V (.cat F G) a (ka + kb)
  | altIn {F G : Re} {a ka kb : Nat} : SzP P V F a ka → SzP P V G a kb →
      SzP P V (.alt F G) a (ka + kb + 1)
  | altOut {F G : Re} {a ka kb : Nat} : ¬ V a → SzP P V F a ka → SzP P V G a kb →
      SzP P V (.alt F G) a (ka + kb)
  | starIn {F : Re} {a k : Nat} : SzP P V F a k → SzP P V (.star F) a (k + 1)
  | starOut {F : Re} {a k : Nat} : ¬ V a → SzP P V F a k → SzP P V (.star F) a k
  | plusIn {F : Re} {a k : Nat} : SzP P V F a k → SzP P V (.cat F (.star F)) a (k + 1)
  | plusOut {F : Re} {a k : Nat} : ¬ V a → SzP P V F a k → SzP P V (.cat F (.star F)) a k
  | mono {E : Re} {a k k' : Nat} : SzP P V E a k → k ≤ k' → SzP P V E a k'

theorem cat_typed_right {F G : Re} {a m b : Nat} (hF : Typed F a m) (h : Typed (.cat F G) a b)
    {x0 : List Char} (hx0 : Matches F x0) : m < 7 ∧ Typed G m b := by
  have hm : rs a x0 = m := hF x0 hx0
  refine ⟨by rw [← hm]; exact rs_lt _ _, fun y hy => ?_⟩
  have := h _ (Matches.cat hx0 hy)
  rwa [rs_append, hm] at this

theorem szp_of_sz {P : Nat → Nat → Prop} {V : Nat → Prop} : ∀ {E : Re} {k : Nat}, Sz E k →
    ∀ a b, a < 7 → Typed E a b → SzP P V E a k := by
  intro E k h
  induction h with
  | eps => intro a b _ _; exact .eps
  | set S hd => intro a b _ _; exact .setIn S hd
  | @cat F G ka kb _ _ ihF ihG =>
    intro a b ha ht
    by_cases hFn : ∃ x, Matches F x
    · by_cases hGn : ∃ y, Matches G y
      · obtain ⟨m, hm7, hF, hG⟩ := typed_cat_split ht hFn hGn
        exact .cat (ihF a m ha hF) hF (ihG m b hm7 hG)
      · refine .mono (.emp (fun w hw => ?_)) (Nat.zero_le _)
        obtain ⟨u, v, _, _, hv⟩ := matches_cat_iff.mp hw
        exact hGn ⟨v, hv⟩
    · refine .mono (.emp (fun w hw => ?_)) (Nat.zero_le _)
      obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
      exact hFn ⟨u, hu⟩
  | @alt F G ka kb _ _ ihF ihG =>
    intro a b ha ht
    exact .altIn (ihF a b ha (fun w hw => ht w (.altL hw))) (ihG a b ha (fun w hw => ht w (.altR hw)))
  | @star F k _ ihF =>
    intro a b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    exact .starIn (ihF b b ha hF)
  | @plus F k _ ihF =>
    intro a b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      exact .plusIn (ihF b b ha hF)
    · refine .mono (.emp (fun w hw => ?_)) (Nat.zero_le _)
      obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
      exact hFn ⟨u, hu⟩
  | @mono E k k' _ hle ih =>
    intro a b ha ht
    exact .mono (ih a b ha ht) hle

/-- Started in `a`, some word of `E` reads the character `p.2` in state `p.1`. -/
def PairUse (E : Re) (a : Nat) (p : Nat × Char) : Prop :=
  ∃ x y, Matches E (x ++ p.2 :: y) ∧ rs a x = p.1

theorem pairuse_cat {F G : Re} {a m : Nat} {p : Nat × Char} (hF : Typed F a m) (hm : m < 7)
    (h : PairUse (.cat F G) a p) : PairUse F a p ∨ PairUse G m p := by
  obtain ⟨x, y, hmt, hx⟩ := h
  obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hmt
  have hk : rs a u = m := hF u hu
  rcases List.append_eq_append_iff.mp huv with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
  · -- u = x ++ a', p.2 :: y = a' ++ v
    cases a' with
    | nil =>
      simp only [List.append_nil, List.nil_append] at e1 e2
      right
      refine ⟨[], y, by rw [List.nil_append, e2]; exact hv, ?_⟩
      rw [rs_nil hm, ← hk, e1]; exact hx
    | cons c2 a'' =>
      simp only [List.cons_append, List.cons.injEq] at e2
      obtain ⟨e3, _⟩ := e2
      left
      exact ⟨x, a'', by rw [e3, ← e1]; exact hu, hx⟩
  · -- x = u ++ c', v = c' ++ p.2 :: y
    right
    refine ⟨c', y, by rw [← e2]; exact hv, ?_⟩
    rw [← hk, ← rs_append, ← e1]; exact hx

theorem pairuse_star {F : Re} {a : Nat} {p : Nat × Char} (ha : a < 7) (hF : Typed F a a)
    (h : PairUse (.star F) a p) : PairUse F a p := by
  obtain ⟨x, y, hmt, hx⟩ := h
  obtain ⟨u, a', b', v, hu, hab, _, e1, _⟩ := star_dec x p.2 y hmt
  have hu' : rs a u = a := typed_star_mk ha hF u hu
  exact ⟨a', b', hab, by rw [← hx, e1, rs_append, hu']⟩

theorem pairuse_plus {F : Re} {a : Nat} {p : Nat × Char} (ha : a < 7) (hF : Typed F a a)
    (h : PairUse (.cat F (.star F)) a p) : PairUse F a p := by
  obtain ⟨x, y, hmt, hx⟩ := h
  obtain ⟨u, a', b', v, hu, hab, _, e1, _⟩ := plus_dec x p.2 y hmt
  have hu' : rs a u = a := typed_star_mk ha hF u hu
  exact ⟨a', b', hab, by rw [← hx, e1, rs_append, hu']⟩

/-- Distinct (state, digit) pairs read on edges of `P` need that much weight. -/
theorem szp_pairs {P : Nat → Nat → Prop} {V : Nat → Prop} : ∀ {E : Re} {a k : Nat},
    SzP P V E a k →
    ∀ b, a < 7 → Typed E a b → ∀ L : List (Nat × Char), L.Nodup →
      (∀ p ∈ L, PairUse E a p ∧ P p.1 (rs p.1 [p.2])) → L.length ≤ k := by
  intro E a k h
  induction h with
  | emp hE =>
    intro b _ _ L _ hL
    cases L with
    | nil => simp
    | cons p _ =>
      obtain ⟨⟨x, y, hm, _⟩, _⟩ := hL p (by simp)
      exact absurd hm (hE _)
  | eps =>
    intro b _ _ L _ hL
    cases L with
    | nil => simp
    | cons p _ =>
      obtain ⟨⟨x, y, hm, _⟩, _⟩ := hL p (by simp)
      have := matches_eps_iff.mp hm
      simp at this
  | @setIn a S hd =>
    intro b ha ht L hnd hL
    have hL' : ∀ p ∈ L, p.1 = a ∧ p.2 ∈ S := by
      intro p hp
      obtain ⟨⟨x, y, hm, hx⟩, _⟩ := hL p hp
      obtain ⟨c, hw, hc⟩ := matches_set_iff.mp hm
      cases x with
      | nil =>
        simp only [List.nil_append, List.cons.injEq] at hw
        rw [rs_nil ha] at hx
        exact ⟨hx.symm, by rw [hw.1]; exact hc⟩
      | cons _ _ => simp at hw
    have hinj : ∀ p ∈ L, ∀ q ∈ L, p.2 = q.2 → p = q := by
      intro p hp q hq h
      exact Prod.ext ((hL' p hp).1.trans (hL' q hq).1.symm) h
    have hlenS : L.length ≤ S.length :=
      length_le_of_injOn Prod.snd L S hnd hinj (fun p hp => (hL' p hp).2)
    have hlen2 : L.length ≤ 2 := by
      cases L with
      | nil => simp
      | cons p0 t =>
        have hc7 : digitVal p0.2 % 7 < 7 := Nat.mod_lt _ (by decide)
        refine Nat.le_trans ?_ (class_small ⟨digitVal p0.2 % 7, hc7⟩)
        refine length_le_of_injOn Prod.snd _ _ hnd hinj ?_
        intro q hq
        have h0 := hL' p0 (by simp)
        have hq' := hL' q hq
        have h1 := ht [p0.2] (.set h0.2)
        have h2 := ht [q.2] (.set hq'.2)
        have := h1.trans h2.symm
        simp only [rs, List.foldl, fstep] at this
        refine List.mem_filter.mpr ⟨hd _ hq'.2, ?_⟩
        simp only [decide_eq_true_eq]
        omega
    unfold wt
    split <;> omega
  | @setOut a S hout =>
    intro b ha _ L _ hL
    cases L with
    | nil => simp
    | cons p _ =>
      obtain ⟨⟨x, y, hm, hx⟩, hP⟩ := hL p (by simp)
      obtain ⟨c, hw, hc⟩ := matches_set_iff.mp hm
      cases x with
      | nil =>
        simp only [List.nil_append, List.cons.injEq] at hw
        rw [rs_nil ha] at hx
        rw [← hx, hw.1] at hP
        exact absurd hP (hout c hc)
      | cons _ _ => simp at hw
  | @cat F G a m ka kb _ hF _ ihF ihG =>
    intro b ha ht L hnd hL
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨x0, hx0⟩ := hFn
      obtain ⟨hm7, hG⟩ := cat_typed_right hF ht hx0
      refine split_count (fun p => PairUse F a p ∧ P p.1 (rs p.1 [p.2]))
        (fun p => PairUse G m p ∧ P p.1 (rs p.1 [p.2])) ka kb
        (fun G' hG' hA => ihF m ha hF G' hG' hA)
        (fun G' hG' hB => ihG b hm7 hG G' hG' hB) L hnd (fun p hp => ?_)
      obtain ⟨hu, hP⟩ := hL p hp
      rcases pairuse_cat hF hm7 hu with h | h
      · exact .inl ⟨h, hP⟩
      · exact .inr ⟨h, hP⟩
    · cases L with
      | nil => simp
      | cons p _ =>
        obtain ⟨⟨x, y, hm, _⟩, _⟩ := hL p (by simp)
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hm
        exact absurd ⟨u, hu⟩ hFn
  | @altIn F G a ka kb _ _ ihF ihG =>
    intro b ha ht L hnd hL
    refine Nat.le_succ_of_le (split_count (fun p => PairUse F a p ∧ P p.1 (rs p.1 [p.2]))
      (fun p => PairUse G a p ∧ P p.1 (rs p.1 [p.2])) ka kb
      (fun G' hG' hA => ihF b ha (fun w hw => ht w (.altL hw)) G' hG' hA)
      (fun G' hG' hB => ihG b ha (fun w hw => ht w (.altR hw)) G' hG' hB) L hnd (fun p hp => ?_))
    obtain ⟨⟨x, y, hm, hx⟩, hP⟩ := hL p hp
    rcases matches_alt_iff.mp hm with hm | hm
    · exact .inl ⟨⟨x, y, hm, hx⟩, hP⟩
    · exact .inr ⟨⟨x, y, hm, hx⟩, hP⟩
  | @altOut F G a ka kb _ _ _ ihF ihG =>
    intro b ha ht L hnd hL
    refine id (split_count (fun p => PairUse F a p ∧ P p.1 (rs p.1 [p.2]))
      (fun p => PairUse G a p ∧ P p.1 (rs p.1 [p.2])) ka kb
      (fun G' hG' hA => ihF b ha (fun w hw => ht w (.altL hw)) G' hG' hA)
      (fun G' hG' hB => ihG b ha (fun w hw => ht w (.altR hw)) G' hG' hB) L hnd (fun p hp => ?_))
    obtain ⟨⟨x, y, hm, hx⟩, hP⟩ := hL p hp
    rcases matches_alt_iff.mp hm with hm | hm
    · exact .inl ⟨⟨x, y, hm, hx⟩, hP⟩
    · exact .inr ⟨⟨x, y, hm, hx⟩, hP⟩
  | @starIn F a k _ ihF =>
    intro b ha ht L hnd hL
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    exact Nat.le_succ_of_le
      (ihF b ha hF L hnd (fun p hp => ⟨pairuse_star ha hF (hL p hp).1, (hL p hp).2⟩))
  | @starOut F a k _ _ ihF =>
    intro b ha ht L hnd hL
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    exact ihF b ha hF L hnd (fun p hp => ⟨pairuse_star ha hF (hL p hp).1, (hL p hp).2⟩)
  | @plusIn F a k _ ihF =>
    intro b ha ht L hnd hL
    cases L with
    | nil => simp
    | cons p0 L0 =>
      have hFn : ∃ x, Matches F x := by
        obtain ⟨⟨x, y, hm, _⟩, _⟩ := hL p0 (by simp)
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hm
        exact ⟨u, hu⟩
      obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      exact Nat.le_succ_of_le
        (ihF b ha hF _ hnd (fun p hp => ⟨pairuse_plus ha hF (hL p hp).1, (hL p hp).2⟩))
  | @plusOut F a k _ _ ihF =>
    intro b ha ht L hnd hL
    cases L with
    | nil => simp
    | cons p0 L0 =>
      have hFn : ∃ x, Matches F x := by
        obtain ⟨⟨x, y, hm, _⟩, _⟩ := hL p0 (by simp)
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hm
        exact ⟨u, hu⟩
      obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      exact ihF b ha hF _ hnd (fun p hp => ⟨pairuse_plus ha hF (hL p hp).1, (hL p hp).2⟩)
  | @mono E a k k' _ hle ih =>
    intro b ha ht L hnd hL
    exact Nat.le_trans (ih b ha ht L hnd hL) hle

/-- Without weight on `P`, no edge of `P` is read. -/
theorem szp_zero {P : Nat → Nat → Prop} {V : Nat → Prop} {E : Re} {a b : Nat}
    (h : SzP P V E a 0) (ha : a < 7)
    (ht : Typed E a b) (x : List Char) (c : Char) (y : List Char) (hm : Matches E (x ++ c :: y)) :
    ¬ P (rs a x) (rs (rs a x) [c]) := by
  intro hP
  have := szp_pairs h b ha ht [(rs a x, c)] (by simp) (by
    intro p hp
    rw [List.mem_singleton.mp hp]
    exact ⟨⟨x, y, hm, rfl⟩, hP⟩)
  simp at this

/-- The weight on two disjoint sets of edges adds up. -/
theorem szp_split {P P1 P2 : Nat → Nat → Prop} {V V1 V2 : Nat → Prop}
    (h1 : ∀ q t, P1 q t → P q t)
    (h2 : ∀ q t, P2 q t → P q t) (hdis : ∀ q t, P1 q t → P2 q t → False)
    (hv1 : ∀ v, V1 v → V v) (hv2 : ∀ v, V2 v → V v) (hvdis : ∀ v, V1 v → V2 v → False) :
    ∀ {E : Re} {a k : Nat}, SzP P V E a k → ∀ b, a < 7 → Typed E a b →
      ∃ k1 k2, k1 + k2 ≤ k ∧ SzP P1 V1 E a k1 ∧ SzP P2 V2 E a k2 := by
  intro E a k h
  induction h with
  | emp hE => intro b _ _; exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | eps => intro b _ _; exact ⟨0, 0, by omega, .eps, .eps⟩
  | @setIn a S hd =>
    intro b _ ht
    by_cases hout : ∀ c ∈ S, ¬ P1 a (rs a [c])
    · exact ⟨0, wt S, by omega, .setOut S hout, .setIn S hd⟩
    · have : ∃ c, c ∈ S ∧ P1 a (rs a [c]) := Classical.byContradiction (fun hn =>
        hout (fun c hc hp => hn ⟨c, hc, hp⟩))
      obtain ⟨c0, hc0, hp0⟩ := this
      refine ⟨wt S, 0, by omega, .setIn S hd, .setOut S (fun c hc hp2 => ?_)⟩
      rw [ht [c0] (.set hc0)] at hp0
      rw [ht [c] (.set hc)] at hp2
      exact hdis _ _ hp0 hp2
  | @setOut a S hout =>
    intro b _ _
    exact ⟨0, 0, by omega, .setOut S (fun c hc hp => hout c hc (h1 _ _ hp)),
      .setOut S (fun c hc hp => hout c hc (h2 _ _ hp))⟩
  | @cat F G a m ka kb _ hF _ ihF ihG =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨x0, hx0⟩ := hFn
      obtain ⟨hm7, hG⟩ := cat_typed_right hF ht hx0
      obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF m ha hF
      obtain ⟨b1, b2, hb12, ht1, ht2⟩ := ihG b hm7 hG
      exact ⟨a1 + b1, a2 + b2, by omega, .cat hs1 hF ht1, .cat hs2 hF ht2⟩
    · have hE : ∀ w, ¬ Matches (.cat F G) w := by
        intro w hw
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
        exact hFn ⟨u, hu⟩
      exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | @altIn F G a ka kb _ _ ihF ihG =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha (fun w hw => ht w (.altL hw))
    obtain ⟨b1, b2, hb12, ht1, ht2⟩ := ihG b ha (fun w hw => ht w (.altR hw))
    by_cases hv : V1 a
    · exact ⟨a1 + b1 + 1, a2 + b2, by omega, .altIn hs1 ht1,
        .altOut (fun h => hvdis a hv h) hs2 ht2⟩
    · exact ⟨a1 + b1, a2 + b2 + 1, by omega, .altOut hv hs1 ht1, .altIn hs2 ht2⟩
  | @altOut F G a ka kb hnv _ _ ihF ihG =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha (fun w hw => ht w (.altL hw))
    obtain ⟨b1, b2, hb12, ht1, ht2⟩ := ihG b ha (fun w hw => ht w (.altR hw))
    exact ⟨a1 + b1, a2 + b2, by omega, .altOut (fun h => hnv (hv1 a h)) hs1 ht1,
      .altOut (fun h => hnv (hv2 a h)) hs2 ht2⟩
  | @starIn F a k _ ihF =>
    intro b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha hF
    by_cases hv : V1 b
    · exact ⟨a1 + 1, a2, by omega, .starIn hs1, .starOut (fun h => hvdis b hv h) hs2⟩
    · exact ⟨a1, a2 + 1, by omega, .starOut hv hs1, .starIn hs2⟩
  | @starOut F a k hnv _ ihF =>
    intro b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha hF
    exact ⟨a1, a2, ha12, .starOut (fun h => hnv (hv1 b h)) hs1,
      .starOut (fun h => hnv (hv2 b h)) hs2⟩
  | @plusIn F a k _ ihF =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha hF
      by_cases hv : V1 b
      · exact ⟨a1 + 1, a2, by omega, .plusIn hs1, .plusOut (fun h => hvdis b hv h) hs2⟩
      · exact ⟨a1, a2 + 1, by omega, .plusOut hv hs1, .plusIn hs2⟩
    · have hE : ∀ w, ¬ Matches (.cat F (.star F)) w := by
        intro w hw
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
        exact hFn ⟨u, hu⟩
      exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | @plusOut F a k hnv _ ihF =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha hF
      exact ⟨a1, a2, ha12, .plusOut (fun h => hnv (hv1 b h)) hs1,
        .plusOut (fun h => hnv (hv2 b h)) hs2⟩
    · have hE : ∀ w, ¬ Matches (.cat F (.star F)) w := by
        intro w hw
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
        exact hFn ⟨u, hu⟩
      exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | @mono E a k k' _ hle ih =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ih b ha ht
    exact ⟨a1, a2, by omega, hs1, hs2⟩

/-- Forget the operator characters. -/
theorem szp_noV {P : Nat → Nat → Prop} {V : Nat → Prop} : ∀ {E : Re} {a k : Nat},
    SzP P V E a k → SzP P (fun _ => False) E a k := by
  intro E a k h
  induction h with
  | emp hE => exact .emp hE
  | eps => exact .eps
  | setIn S hd => exact .setIn S hd
  | setOut S hout => exact .setOut S hout
  | cat _ hF _ ihF ihG => exact .cat ihF hF ihG
  | altIn _ _ ihF ihG => exact .altIn ihF ihG
  | altOut _ _ _ ihF ihG => exact .altOut (fun h => h) ihF ihG
  | starIn _ ihF => exact .starIn ihF
  | starOut _ _ ihF => exact .starOut (fun h => h) ihF
  | plusIn _ ihF => exact .plusIn ihF
  | plusOut _ _ ihF => exact .plusOut (fun h => h) ihF
  | mono _ hle ih => exact .mono ih hle

/-! ## The weight with the parentheses of starred groups

`SzB P t E a k`: as `SzP` with all operators counted, and the body of a `*`, `+` or `?` that is
not a single character, a bracket or another starred part costs two more (its parentheses).
The flag `t` says that `E` can take such an operator as it stands. -/

inductive SzB (P : Nat → Nat → Prop) : Bool → Re → Nat → Nat → Prop
  | emp {t : Bool} {E : Re} {a : Nat} : (∀ w, ¬ Matches E w) → SzB P t E a 0
  | eps {t : Bool} {a : Nat} : SzB P t .eps a 0
  | setIn {t : Bool} {a : Nat} (S : List Char) : (∀ c ∈ S, c ∈ digits) → SzB P t (.set S) a (wt S)
  | setOut {t : Bool} {a : Nat} (S : List Char) : (∀ c ∈ S, ¬ P a (rs a [c])) →
      SzB P t (.set S) a 0
  | cat {t1 t2 : Bool} {F G : Re} {a m ka kb : Nat} : SzB P t1 F a ka → Typed F a m →
      SzB P t2 G m kb → SzB P false (.cat F G) a (ka + kb)
  | alt {t1 t2 : Bool} {F G : Re} {a ka kb : Nat} : SzB P t1 F a ka → SzB P t2 G a kb →
      SzB P false (.alt F G) a (ka + kb + 1)
  | opt {F : Re} {a k : Nat} : SzB P true F a k → SzB P true (.alt F .eps) a (k + 1)
  | star {F : Re} {a k : Nat} : SzB P true F a k → SzB P true (.star F) a (k + 1)
  | plus {F : Re} {a k : Nat} : SzB P true F a k → SzB P true (.cat F (.star F)) a (k + 1)
  | par {E : Re} {a k : Nat} : SzB P false E a k → SzB P true E a (k + 2)
  | weak {E : Re} {a k : Nat} : SzB P true E a k → SzB P false E a k
  | mono {t : Bool} {E : Re} {a k k' : Nat} : SzB P t E a k → k ≤ k' → SzB P t E a k'

theorem SzB.low {P : Nat → Nat → Prop} {t : Bool} {E : Re} {a k : Nat} (h : SzB P t E a k) :
    SzB P false E a k := by
  cases t with
  | false => exact h
  | true => exact .weak h

/-- Forget the parentheses. -/
theorem szb_forget {P : Nat → Nat → Prop} : ∀ {t : Bool} {E : Re} {a k : Nat},
    SzB P t E a k → SzP P (fun _ => True) E a k := by
  intro t E a k h
  induction h with
  | emp hE => exact .emp hE
  | eps => exact .eps
  | setIn S hd => exact .setIn S hd
  | setOut S hout => exact .setOut S hout
  | cat _ hF _ ihF ihG => exact .cat ihF hF ihG
  | alt _ _ ihF ihG => exact .altIn ihF ihG
  | opt _ ih => exact .mono (.altIn ih .eps) (by omega)
  | star _ ih => exact .starIn ih
  | plus _ ih => exact .plusIn ih
  | par _ ih => exact .mono ih (by omega)
  | weak _ ih => exact ih
  | mono _ hle ih => exact .mono ih hle

theorem szb_of_szf {P : Nat → Nat → Prop} : ∀ {t : Bool} {E : Re} {k : Nat}, SzF t E k →
    ∀ a b, a < 7 → Typed E a b → SzB P t E a k := by
  intro t E k h
  induction h with
  | eps => intro a b _ _; exact .eps
  | set S hd => intro a b _ _; exact .setIn S hd
  | @cat t1 t2 F G ka kb _ _ ihF ihG =>
    intro a b ha ht
    by_cases hFn : ∃ x, Matches F x
    · by_cases hGn : ∃ y, Matches G y
      · obtain ⟨m, hm7, hF, hG⟩ := typed_cat_split ht hFn hGn
        exact .cat (ihF a m ha hF) hF (ihG m b hm7 hG)
      · refine .mono (.emp (fun w hw => ?_)) (Nat.zero_le _)
        obtain ⟨u, v, _, _, hv⟩ := matches_cat_iff.mp hw
        exact hGn ⟨v, hv⟩
    · refine .mono (.emp (fun w hw => ?_)) (Nat.zero_le _)
      obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
      exact hFn ⟨u, hu⟩
  | @alt t1 t2 F G ka kb _ _ ihF ihG =>
    intro a b ha ht
    exact .alt (ihF a b ha (fun w hw => ht w (.altL hw))) (ihG a b ha (fun w hw => ht w (.altR hw)))
  | @opt F k _ ihF =>
    intro a b ha ht
    exact .opt (ihF a b ha (fun w hw => ht w (.altL hw)))
  | @star F k _ ihF =>
    intro a b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    exact .star (ihF b b ha hF)
  | @plus F k _ ihF =>
    intro a b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      exact .plus (ihF b b ha hF)
    · refine .mono (.emp (fun w hw => ?_)) (Nat.zero_le _)
      obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
      exact hFn ⟨u, hu⟩
  | @par E k _ ih =>
    intro a b ha ht
    exact .par (ih a b ha ht)
  | @weak E k _ ih =>
    intro a b ha ht
    exact .weak (ih a b ha ht)
  | @mono t E k k' _ hle ih =>
    intro a b ha ht
    exact .mono (ih a b ha ht) hle

/-- The weight on two disjoint sets of edges adds up; the operators and parentheses stay with
the first. -/
theorem szb_split {P P1 P2 : Nat → Nat → Prop}
    (h1 : ∀ q t, P1 q t → P q t)
    (h2 : ∀ q t, P2 q t → P q t) (hdis : ∀ q t, P1 q t → P2 q t → False) :
    ∀ {t : Bool} {E : Re} {a k : Nat}, SzB P t E a k → ∀ b, a < 7 → Typed E a b →
      ∃ k1 k2, k1 + k2 ≤ k ∧ SzB P1 t E a k1 ∧ SzP P2 (fun _ => False) E a k2 := by
  intro t E a k h
  induction h with
  | emp hE => intro b _ _; exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | eps => intro b _ _; exact ⟨0, 0, by omega, .eps, .eps⟩
  | @setIn t a S hd =>
    intro b _ ht
    by_cases hout : ∀ c ∈ S, ¬ P1 a (rs a [c])
    · exact ⟨0, wt S, by omega, .setOut S hout, .setIn S hd⟩
    · have : ∃ c, c ∈ S ∧ P1 a (rs a [c]) := Classical.byContradiction (fun hn =>
        hout (fun c hc hp => hn ⟨c, hc, hp⟩))
      obtain ⟨c0, hc0, hp0⟩ := this
      refine ⟨wt S, 0, by omega, .setIn S hd, .setOut S (fun c hc hp2 => ?_)⟩
      rw [ht [c0] (.set hc0)] at hp0
      rw [ht [c] (.set hc)] at hp2
      exact hdis _ _ hp0 hp2
  | @setOut t a S hout =>
    intro b _ _
    exact ⟨0, 0, by omega, .setOut S (fun c hc hp => hout c hc (h1 _ _ hp)),
      .setOut S (fun c hc hp => hout c hc (h2 _ _ hp))⟩
  | @cat t1 t2 F G a m ka kb _ hF _ ihF ihG =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨x0, hx0⟩ := hFn
      obtain ⟨hm7, hG⟩ := cat_typed_right hF ht hx0
      obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF m ha hF
      obtain ⟨b1, b2, hb12, ht1, ht2⟩ := ihG b hm7 hG
      exact ⟨a1 + b1, a2 + b2, by omega, .cat hs1 hF ht1, .cat hs2 hF ht2⟩
    · have hE : ∀ w, ¬ Matches (.cat F G) w := by
        intro w hw
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
        exact hFn ⟨u, hu⟩
      exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | @alt t1 t2 F G a ka kb _ _ ihF ihG =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha (fun w hw => ht w (.altL hw))
    obtain ⟨b1, b2, hb12, ht1, ht2⟩ := ihG b ha (fun w hw => ht w (.altR hw))
    exact ⟨a1 + b1 + 1, a2 + b2, by omega, .alt hs1 ht1, .altOut (fun h => h) hs2 ht2⟩
  | @opt F a k _ ihF =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha (fun w hw => ht w (.altL hw))
    exact ⟨a1 + 1, a2 + 0, by omega, .opt hs1, .altOut (fun h => h) hs2 .eps⟩
  | @star F a k _ ihF =>
    intro b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha hF
    exact ⟨a1 + 1, a2, by omega, .star hs1, .starOut (fun h => h) hs2⟩
  | @plus F a k _ ihF =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ihF b ha hF
      exact ⟨a1 + 1, a2, by omega, .plus hs1, .plusOut (fun h => h) hs2⟩
    · have hE : ∀ w, ¬ Matches (.cat F (.star F)) w := by
        intro w hw
        obtain ⟨u, v, _, hu, _⟩ := matches_cat_iff.mp hw
        exact hFn ⟨u, hu⟩
      exact ⟨0, 0, by omega, .emp hE, .emp hE⟩
  | @par E a k _ ih =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ih b ha ht
    exact ⟨a1 + 2, a2, by omega, .par hs1, hs2⟩
  | @weak E a k _ ih =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ih b ha ht
    exact ⟨a1, a2, ha12, .weak hs1, hs2⟩
  | @mono t E a k k' _ hle ih =>
    intro b ha ht
    obtain ⟨a1, a2, ha12, hs1, hs2⟩ := ih b ha ht
    exact ⟨a1, a2, by omega, hs1, hs2⟩

/-! ## Pairs read by the expression and by what is left of it -/

/-- An expression with a word that avoids `j` and a word that visits `j` has an operator
that can be taken away without losing a word that avoids `j`. -/
theorem szb_drop {P : Nat → Nat → Prop} {j : Nat} : ∀ {t : Bool} {E : Re} {a k : Nat},
    SzB P t E a k → ∀ b, a < 7 → Typed E a b →
    (∃ u, Matches E u ∧ Av j a u) → (∃ p q, Matches E (p ++ q) ∧ rs a p = j) →
    ∃ (E' : Re) (k' : Nat), k' + 1 ≤ k ∧ SzB P t E' a k' ∧
      (∀ u, Matches E' u → Matches E u) ∧ (∀ u, Matches E u → Av j a u → Matches E' u) := by
  intro t E a k h
  induction h with
  | emp hE =>
    intro b _ _ ⟨u, hu, _⟩ _
    exact absurd hu (hE u)
  | eps =>
    intro b _ _ ⟨u, _, hav⟩ ⟨p, q, hm, hp⟩
    have h0 := matches_eps_iff.mp hm
    have hp0 : p = [] := (List.append_eq_nil_iff.mp h0).1
    rw [hp0] at hp
    exact absurd hp (hav [] u rfl)
  | @setIn t a S _ =>
    intro b _ ht ⟨u, hu, hav⟩ ⟨p, q, hm, hp⟩
    obtain ⟨c, hpc, hc⟩ := matches_set_iff.mp hm
    obtain ⟨c0, rfl, _⟩ := matches_set_iff.mp hu
    cases p with
    | nil => exact absurd hp (hav [] [c0] rfl)
    | cons x p' =>
      simp at hpc
      obtain ⟨hx, hp', _⟩ := hpc
      rw [hp', hx] at hp
      have h1 : rs a [c] = b := ht _ (Matches.set hc)
      have h2 : rs a [c0] = b := ht _ hu
      exact absurd (by rw [h2, ← h1]; exact hp) (hav [c0] [] (by simp))
  | @setOut t a S _ =>
    intro b _ ht ⟨u, hu, hav⟩ ⟨p, q, hm, hp⟩
    obtain ⟨c, hpc, hc⟩ := matches_set_iff.mp hm
    obtain ⟨c0, rfl, _⟩ := matches_set_iff.mp hu
    cases p with
    | nil => exact absurd hp (hav [] [c0] rfl)
    | cons x p' =>
      simp at hpc
      obtain ⟨hx, hp', _⟩ := hpc
      rw [hp', hx] at hp
      have h1 : rs a [c] = b := ht _ (Matches.set hc)
      have h2 : rs a [c0] = b := ht _ hu
      exact absurd (by rw [h2, ← h1]; exact hp) (hav [c0] [] (by simp))
  | @cat t1 t2 F G a m ka kb hsF hF hsG ihF ihG =>
    intro b ha ht ⟨u, hu, hav⟩ ⟨p, q, hm, hp⟩
    obtain ⟨uF, uG, rfl, huF, huG⟩ := matches_cat_iff.mp hu
    obtain ⟨hm7, hG⟩ := cat_typed_right hF ht huF
    have havF := av_left hav
    have havG := av_right hav
    rw [hF uF huF] at havG
    obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
    have hk : rs a x = m := hF x hx
    rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- x = p ++ a'
      rw [e1] at hx
      obtain ⟨F', k', hk', hs', hsub, hall⟩ := ihF m ha hF ⟨uF, huF, havF⟩ ⟨p, a', hx, hp⟩
      refine ⟨.cat F' G, k' + kb, by omega, .cat hs' (fun w hw => hF w (hsub w hw)) hsG, ?_, ?_⟩
      · intro w hw
        obtain ⟨w1, w2, rfl, h1, h2⟩ := matches_cat_iff.mp hw
        exact .cat (hsub w1 h1) h2
      · intro w hw hav'
        obtain ⟨w1, w2, rfl, h1, h2⟩ := matches_cat_iff.mp hw
        exact .cat (hall w1 h1 (av_left hav')) h2
    · -- p = x ++ c', y = c' ++ q
      rw [e2] at hy
      have hpc : rs m c' = j := by rw [← hp, e1, rs_append, hk]
      obtain ⟨G', k', hk', hs', hsub, hall⟩ := ihG b hm7 hG ⟨uG, huG, havG⟩ ⟨c', q, hy, hpc⟩
      refine ⟨.cat F G', ka + k', by omega, .cat hsF hF hs', ?_, ?_⟩
      · intro w hw
        obtain ⟨w1, w2, rfl, h1, h2⟩ := matches_cat_iff.mp hw
        exact .cat h1 (hsub w2 h2)
      · intro w hw hav'
        obtain ⟨w1, w2, rfl, h1, h2⟩ := matches_cat_iff.mp hw
        have h3 := av_right hav'
        rw [hF w1 h1] at h3
        exact .cat h1 (hall w2 h2 h3)
  | @alt t1 t2 F G a ka kb hsF hsG ihF ihG =>
    intro b ha ht _ hvis
    have htF : Typed F a b := fun w hw => ht w (.altL hw)
    have htG : Typed G a b := fun w hw => ht w (.altR hw)
    by_cases hF2 : (∃ u, Matches F u ∧ Av j a u) ∧ (∃ p q, Matches F (p ++ q) ∧ rs a p = j)
    · obtain ⟨F', k', hk', hs', hsub, hall⟩ := ihF b ha htF hF2.1 hF2.2
      refine ⟨.alt F' G, k' + kb + 1, by omega, .alt hs' hsG, ?_, ?_⟩
      · intro w hw
        rcases matches_alt_iff.mp hw with hw | hw
        · exact .altL (hsub w hw)
        · exact .altR hw
      · intro w hw hav'
        rcases matches_alt_iff.mp hw with hw | hw
        · exact .altL (hall w hw hav')
        · exact .altR hw
    · by_cases hG2 : (∃ u, Matches G u ∧ Av j a u) ∧ (∃ p q, Matches G (p ++ q) ∧ rs a p = j)
      · obtain ⟨G', k', hk', hs', hsub, hall⟩ := ihG b ha htG hG2.1 hG2.2
        refine ⟨.alt F G', ka + k' + 1, by omega, .alt hsF hs', ?_, ?_⟩
        · intro w hw
          rcases matches_alt_iff.mp hw with hw | hw
          · exact .altL hw
          · exact .altR (hsub w hw)
        · intro w hw hav'
          rcases matches_alt_iff.mp hw with hw | hw
          · exact .altL hw
          · exact .altR (hall w hw hav')
      · obtain ⟨p, q, hm, hp⟩ := hvis
        rcases matches_alt_iff.mp hm with hm | hm
        · refine ⟨G, kb, by omega, hsG.low, fun w hw => .altR hw, ?_⟩
          intro w hw hav'
          rcases matches_alt_iff.mp hw with hw | hw
          · exact absurd ⟨⟨w, hw, hav'⟩, ⟨p, q, hm, hp⟩⟩ hF2
          · exact hw
        · refine ⟨F, ka, by omega, hsF.low, fun w hw => .altL hw, ?_⟩
          intro w hw hav'
          rcases matches_alt_iff.mp hw with hw | hw
          · exact hw
          · exact absurd ⟨⟨w, hw, hav'⟩, ⟨p, q, hm, hp⟩⟩ hG2
  | @star F a k hsF ihF =>
    intro b ha ht ⟨u, hu, hav⟩ ⟨p, q, hm, hp⟩
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    have hne : b ≠ j := by
      have := hav [] u rfl
      rwa [rs_nil ha] at this
    obtain ⟨p1, q1, h1, hs1⟩ := star_vis hF hne ha hm rfl p q rfl hp
    by_cases hav2 : ∃ u, Matches F u ∧ Av j b u
    · obtain ⟨F', k', hk', hs', hsub, hall⟩ := ihF b ha hF hav2 ⟨p1, q1, h1, hs1⟩
      refine ⟨.star F', k' + 1, by omega, .star hs', ?_, ?_⟩
      · intro w hw
        exact star_mono hsub hw rfl
      · intro w hw hav'
        exact star_av hF hall hw rfl hav'
    · refine ⟨.eps, 0, by omega, .eps, ?_, ?_⟩
      · intro w hw
        rw [matches_eps_iff.mp hw]
        exact .starNil
      · intro w hw hav'
        cases hw with
        | starNil => exact .eps
        | starCons h1' h2' => exact absurd ⟨_, h1', av_left hav'⟩ hav2
  | @plus F a k hsF ihF =>
    intro b ha ht ⟨u, hu, hav⟩ ⟨p, q, hm, hp⟩
    obtain ⟨u1, u2, rfl, hu1, hu2⟩ := matches_cat_iff.mp hu
    obtain ⟨rfl, hF⟩ := typed_plus ha ht ⟨u1, hu1⟩
    have hne : b ≠ j := by
      have := hav [] (u1 ++ u2) rfl
      rwa [rs_nil ha] at this
    have hvisF : ∃ p1 q1, Matches F (p1 ++ q1) ∧ rs b p1 = j := by
      obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
      rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
      · rw [e1] at hx
        exact ⟨p, a', hx, hp⟩
      · rw [e2] at hy
        exact star_vis hF hne ha hy rfl c' q rfl (by rw [← hp, e1, rs_append, hF x hx])
    obtain ⟨F', k', hk', hs', hsub, hall⟩ := ihF b ha hF ⟨u1, hu1, av_left hav⟩ hvisF
    refine ⟨.cat F' (.star F'), k' + 1, by omega, .plus hs', ?_, ?_⟩
    · intro w hw
      obtain ⟨w1, w2, rfl, h1, h2⟩ := matches_cat_iff.mp hw
      exact .cat (hsub w1 h1) (star_mono hsub h2 rfl)
    · intro w hw hav'
      obtain ⟨w1, w2, rfl, h1, h2⟩ := matches_cat_iff.mp hw
      have h3 := av_right hav'
      rw [hF w1 h1] at h3
      exact .cat (hall w1 h1 (av_left hav')) (star_av hF hall h2 rfl h3)
  | @opt F a k hsF ihF =>
    intro b ha ht ⟨u, hu, hav⟩ ⟨p, q, hm, hp⟩
    have htF : Typed F a b := fun w hw => ht w (.altL hw)
    have hne : a ≠ j := by
      have := hav [] u rfl
      rwa [rs_nil ha] at this
    have hvisF : ∃ p q, Matches F (p ++ q) ∧ rs a p = j := by
      rcases matches_alt_iff.mp hm with hm | hm
      · exact ⟨p, q, hm, hp⟩
      · have h0 := matches_eps_iff.mp hm
        have hp0 : p = [] := (List.append_eq_nil_iff.mp h0).1
        rw [hp0, rs_nil ha] at hp
        exact absurd hp hne
    by_cases hav2 : ∃ u, Matches F u ∧ Av j a u
    · obtain ⟨F', k', hk', hs', hsub, hall⟩ := ihF b ha htF hav2 hvisF
      refine ⟨.alt F' .eps, k' + 1, by omega, .opt hs', ?_, ?_⟩
      · intro w hw
        rcases matches_alt_iff.mp hw with hw | hw
        · exact .altL (hsub w hw)
        · exact .altR hw
      · intro w hw hav'
        rcases matches_alt_iff.mp hw with hw | hw
        · exact .altL (hall w hw hav')
        · exact .altR hw
    · refine ⟨.eps, 0, by omega, .eps, fun w hw => .altR hw, ?_⟩
      intro w hw hav'
      rcases matches_alt_iff.mp hw with hw | hw
      · exact absurd ⟨w, hw, hav'⟩ hav2
      · exact hw
  | @par E a k _ ih =>
    intro b ha ht h1 h2
    obtain ⟨E', k', hk, hs', r⟩ := ih b ha ht h1 h2
    exact ⟨E', k' + 2, by omega, .par hs', r⟩
  | @weak E a k _ ih =>
    intro b ha ht h1 h2
    obtain ⟨E', k', hk, hs', r⟩ := ih b ha ht h1 h2
    exact ⟨E', k', hk, .weak hs', r⟩
  | @mono t E a k k' _ hle ih =>
    intro b ha ht h1 h2
    obtain ⟨E', k'', hk, r⟩ := ih b ha ht h1 h2
    exact ⟨E', k'', by omega, r⟩

def UseRel (U : Nat × Char → Prop) (E E' : Re) (a : Nat) : Prop :=
  ∀ p, PairUse E a p → PairUse E' a p ∨ U p

theorem use_refl {U : Nat × Char → Prop} {E : Re} {a : Nat} : UseRel U E E a := fun _ h => .inl h

theorem use_alt {U : Nat × Char → Prop} {F F' G G' : Re} {a : Nat} (uF : UseRel U F F' a)
    (uG : UseRel U G G' a) : UseRel U (.alt F G) (.alt F' G') a := by
  intro p ⟨x, y, hm, hx⟩
  rcases matches_alt_iff.mp hm with hm | hm
  · rcases uF p ⟨x, y, hm, hx⟩ with ⟨x', y', hm', hx'⟩ | h
    · exact .inl ⟨x', y', .altL hm', hx'⟩
    · exact .inr h
  · rcases uG p ⟨x, y, hm, hx⟩ with ⟨x', y', hm', hx'⟩ | h
    · exact .inl ⟨x', y', .altR hm', hx'⟩
    · exact .inr h

theorem use_cat {D : Nat → List Char → Prop} {U : Nat × Char → Prop} {F F' G G' : Re}
    {a m b j : Nat} (hF : Typed F a m) (hm : m < 7) (rF : Rel D F F' a m j)
    (rG : Rel D G G' m b j) (uF : UseRel U F F' a) (uG : UseRel U G G' m) :
    UseRel U (.cat F G) (.cat F' G') a := by
  intro p h
  have ⟨x, y, hmt, _⟩ := h
  obtain ⟨u, v, _, hu, hv⟩ := matches_cat_iff.mp hmt
  obtain ⟨u', hu'⟩ := rF.ne ⟨u, hu⟩
  obtain ⟨v', hv'⟩ := rG.ne ⟨v, hv⟩
  rcases pairuse_cat hF hm h with h | h
  · rcases uF p h with ⟨x', y', hm', hx'⟩ | h
    · exact .inl ⟨x', y' ++ v', by simpa [List.append_assoc] using Matches.cat hm' hv', hx'⟩
    · exact .inr h
  · rcases uG p h with ⟨x', y', hm', hx'⟩ | h
    · refine .inl ⟨u' ++ x', y', by simpa [List.append_assoc] using Matches.cat hu' hm', ?_⟩
      rw [rs_append, rF.ty u' hu', hx']
    · exact .inr h

theorem use_star {U : Nat × Char → Prop} {F F' : Re} {a : Nat} (ha : a < 7) (hF : Typed F a a)
    (u : UseRel U F F' a) : UseRel U (.star F) (.star F') a := by
  intro p h
  rcases u p (pairuse_star ha hF h) with ⟨x', y', hm', hx'⟩ | h
  · exact .inl ⟨x', y', star_single hm', hx'⟩
  · exact .inr h

/-! ## The invariant -/

/-- Every typed expression that covers a high power of `w` from `i` has weight at least `f`
on the edges inside `C`.  And the body of a star that covers `w` has all of that weight but
the star and, for more than one residue, the parentheses. -/
def HardC (C : List Nat) (f i : Nat) (w : List Char) : Prop :=
  (∀ (t : Bool) (E : Re) (k a b : Nat), SzB (inC C) t E a k → a < 7 → Typed E a b →
    Cov E a i (pw w (thr k)) → f ≤ k) ∧
  (∀ (t : Bool) (Q : Re) (q c : Nat), SzB (inC C) t Q c q → c < 7 → Typed Q c c →
    Cov (.star Q) c i w → f ≤ q + (if C.length ≤ 1 then 1 else 3))

structure GoodC (C : List Nat) (f l i : Nat) (w : List Char) : Prop where
  lt : i < 7
  ne : w ≠ []
  closed : rs i w = i
  inside : ∀ u v, w = u ++ v → rs i u ∈ C ∧ rs i u ≠ l
  hard : HardC (C.erase l) f i w

/-- The pairs (state, digit) on the two edges between `l0` and `j`. -/
def rpairs (l0 j : Nat) : List (Nat × Char) :=
  (digits.filter (fun d => rs l0 [d] = j)).map (fun d => (l0, d)) ++
  (digits.filter (fun d => rs j [d] = l0)).map (fun d => (j, d))

theorem rpairs_nodup_fin : ∀ l0 ∈ List.range 7, ∀ j ∈ List.range 7, l0 ≠ j → (rpairs l0 j).Nodup := by
  decide

theorem rpairs_mem {l0 j : Nat} {p : Nat × Char} (h : p ∈ rpairs l0 j) :
    (p.1 = l0 ∧ p.2 ∈ digits ∧ rs l0 [p.2] = j) ∨ (p.1 = j ∧ p.2 ∈ digits ∧ rs j [p.2] = l0) := by
  unfold rpairs at h
  rcases List.mem_append.mp h with h | h
  · obtain ⟨d, hd, rfl⟩ := List.mem_map.mp h
    have := List.mem_filter.mp hd
    exact .inl ⟨rfl, this.1, by simpa using this.2⟩
  · obtain ⟨d, hd, rfl⟩ := List.mem_map.mp h
    have := List.mem_filter.mp hd
    exact .inr ⟨rfl, this.1, by simpa using this.2⟩

section Step

variable (C : List Nat) (fv : Nat → Nat) (an : Nat → Nat) (wk : Nat → List Char)

def Big (E : Re) (a k l : Nat) : Prop := Cov E a (an l) (pw (wk l) (thr k))

def DInv (t : Bool) (E : Re) (k a b : Nat) : Prop :=
  (∀ l ∈ C, ¬ Big an wk E a k l) ∨
  ∃ (j l0 : Nat) (E' : Re) (D : Nat → List Char → Prop) (U : Nat × Char → Prop) (k1 k2 : Nat),
    j ∈ C ∧ l0 ∈ C ∧ l0 ≠ j ∧ k1 + k2 ≤ k ∧ SzB (inC C) t E' a k1 ∧
    Rel D E E' a b j ∧
    UseRel U E E' a ∧
    (∀ L : List (Nat × Char), L.Nodup → (∀ p ∈ L, U p ∧ R l0 j p.1 (rs p.1 [p.2])) →
      fv l0 + L.length ≤ k2) ∧
    ∀ M, thr k ≤ M → ¬ D (an j) (pw (wk j) M)

variable {C fv an wk}

theorem big_mono {E : Re} {a k k' l : Nat} (h : Big an wk E a k' l) (hk : k ≤ k') :
    Big an wk E a k l := cov_pw_le h (thr_mono hk)

theorem inv_mono {t : Bool} {E : Re} {k k' a b : Nat} (h : DInv C fv an wk t E k a b)
    (hk : k ≤ k') : DInv C fv an wk t E k' a b := by
  rcases h with h | ⟨j, l0, E', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
  · exact .inl (fun l hl hb => h l hl (big_mono hb hk))
  · exact .inr ⟨j, l0, E', D, U, k1, k2, hj, hl0, hne, by omega, hs, hr, hu, hpart,
      fun M hM => hd M (Nat.le_trans (thr_mono hk) hM)⟩

theorem pw_length (w : List Char) (n : Nat) : (pw w n).length = n * w.length := by
  induction n with
  | zero => simp [pw]
  | succ n ih => simp [pw, ih, Nat.succ_mul]; omega

theorem wk_len (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) {l : Nat} (hl : l ∈ C) :
    1 ≤ (wk l).length := by
  cases hw : wk l with
  | nil => exact absurd hw (hyp l hl).ne
  | cons _ _ => simp

theorem no_big_of_short {E : Re} {a k : Nat} (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l))
    (hk : k ≠ 0) (hE : ∀ w, Matches E w → w.length ≤ 1) : ∀ l ∈ C, ¬ Big an wk E a k l := by
  intro l hl ⟨p, q, hm, _⟩
  have h1 := hE _ hm
  have h2 := thr_two hk
  have h3 := wk_len hyp hl
  simp only [List.length_append, pw_length] at h1
  have : 2 * 1 ≤ thr k * (wk l).length := Nat.mul_le_mul h2 h3
  omega

theorem no_big_of_empty {E : Re} {a k : Nat} (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l))
    (hE : ∀ w, Matches E w → w = []) : ∀ l ∈ C, ¬ Big an wk E a k l := by
  intro l hl ⟨p, q, hm, _⟩
  have h1 := congrArg List.length (hE _ hm)
  have h2 := thr_pos k
  have h3 := wk_len hyp hl
  simp only [List.length_append, pw_length, List.length_nil] at h1
  have : 1 * 1 ≤ thr k * (wk l).length := Nat.mul_le_mul h2 h3
  omega

/-- Every step of a power of the walk is an edge inside `C`. -/
theorem walk_edge (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) {l : Nat} (hl : l ∈ C) (M : Nat)
    (u1 : List Char) (c : Char) (u2 : List Char) (h : pw (wk l) M = u1 ++ c :: u2) :
    inC C (rs (an l) u1) (rs (rs (an l) u1) [c]) := by
  have g := hyp l hl
  constructor
  · obtain ⟨t1, t2, ht, hr⟩ := pw_states g.lt g.closed M u1 (c :: u2) h
    rw [hr]; exact (g.inside t1 t2 ht).1
  · obtain ⟨t1, t2, ht, hr⟩ := pw_states g.lt g.closed M (u1 ++ [c]) u2 (by simpa using h)
    rw [← rs_append, hr]; exact (g.inside t1 t2 ht).1

theorem pw_ne (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) {l : Nat} (hl : l ∈ C) {M : Nat}
    (hM : 1 ≤ M) : pw (wk l) M ≠ [] := by
  intro h
  have h1 := congrArg List.length h
  have h3 := wk_len hyp hl
  simp only [pw_length, List.length_nil] at h1
  have : 1 * 1 ≤ M * (wk l).length := Nat.mul_le_mul hM h3
  omega

/-- If the left part reads no edge inside `C`, a walk inside `C` is covered by the right part. -/
theorem cov_cat_left0 {F G : Re} {a m i : Nat} {u : List Char} (hi : i < 7)
    (hF : Typed F a m)
    (hno : ∀ x c y, Matches F (x ++ c :: y) → ¬ inC C (rs a x) (rs (rs a x) [c]))
    (hu : ∀ u1 c u2, u = u1 ++ c :: u2 → inC C (rs i u1) (rs (rs i u1) [c])) (hne : u ≠ [])
    (h : Cov (.cat F G) a i u) : Cov G m i u := by
  obtain ⟨p, q, hm, hp⟩ := h
  obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
  have hk : rs a x = m := hF x hx
  rw [List.append_assoc] at hxy
  rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
  · -- x = p ++ a', u ++ q = a' ++ y
    cases a' with
    | nil =>
      simp only [List.append_nil, List.nil_append] at e1 e2
      have hmi : m = i := by rw [← hk, e1, hp]
      refine ⟨[], q, by rw [List.nil_append, e2]; exact hy, ?_⟩
      rw [hmi]; exact rs_nil hi
    | cons c0 a'' =>
      cases u with
      | nil => exact absurd rfl hne
      | cons c1 u' =>
        simp only [List.cons_append, List.cons.injEq] at e2
        have := hu [] c1 u' rfl
        rw [rs_nil hi] at this
        rw [e1] at hx
        have h2 := hno p c0 a'' hx
        rw [hp, ← e2.1] at h2
        exact absurd this h2
  · -- p = x ++ c', y = c' ++ (u ++ q)
    refine ⟨c', q, by rw [e2] at hy; simpa [List.append_assoc] using hy, ?_⟩
    rw [← hp, e1, rs_append, hk]

/-- If the right part reads no edge inside `C`, a walk inside `C` is covered by the left part. -/
theorem cov_cat_right0 {F G : Re} {a m i : Nat} {u : List Char} (hi : i < 7)
    (hF : Typed F a m)
    (hno : ∀ x c y, Matches G (x ++ c :: y) → ¬ inC C (rs m x) (rs (rs m x) [c]))
    (hu : ∀ u1 c u2, u = u1 ++ c :: u2 → inC C (rs i u1) (rs (rs i u1) [c])) (hne : u ≠ [])
    (h : Cov (.cat F G) a i u) : Cov F a i u := by
  obtain ⟨p, q, hm, hp⟩ := h
  obtain ⟨x, y, hxy, hx, hy⟩ := matches_cat_iff.mp hm
  have hk : rs a x = m := hF x hx
  have hm7 : m < 7 := by rw [← hk]; exact rs_lt _ _
  rw [List.append_assoc] at hxy
  rcases List.append_eq_append_iff.mp hxy with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
  · -- x = p ++ a', u ++ q = a' ++ y
    rcases List.append_eq_append_iff.mp e2 with ⟨a'', e3, _⟩ | ⟨c'', e3, e4⟩
    · -- a' = u ++ a''
      refine ⟨p, a'', by rw [e1, e3] at hx; simpa [List.append_assoc] using hx, hp⟩
    · -- u = a' ++ c'', y = c'' ++ q
      cases c'' with
      | nil =>
        simp only [List.append_nil] at e3
        refine ⟨p, [], by rw [e1, ← e3] at hx; simpa using hx, hp⟩
      | cons c1 c3 =>
        have h1 := hu a' c1 c3 e3
        rw [e4] at hy
        have h2 := hno [] c1 (c3 ++ q) (by simpa using hy)
        have hmi : m = rs i a' := by rw [← hk, e1, rs_append, hp]
        rw [rs_nil hm7, hmi] at h2
        exact absurd h1 h2
  · -- p = x ++ c', y = c' ++ (u ++ q)
    cases u with
    | nil => exact absurd rfl hne
    | cons c1 u' =>
      have h1 := hu [] c1 u' rfl
      rw [rs_nil hi] at h1
      rw [e2] at hy
      have h2 := hno c' c1 (u' ++ q) (by simpa [List.append_assoc] using hy)
      have : rs m c' = i := by rw [← hp, e1, rs_append, hk]
      rw [this] at h2
      exact absurd h1 h2

/-- A star (or plus) none of whose rounds covers a high power, but which covers one itself. -/
theorem create {t : Bool} {F E : Re} {k a : Nat} (hnd : C.Nodup)
    (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l))
    (hsub : ∀ w, Matches E w → Matches (.star F) w) (hk : SzB (inC C) t E a k)
    (ha : a < 7)
    (hF : Typed F a a) (hnone : ∀ l ∈ C, ¬ Big an wk F a k l)
    {l0 : Nat} (hl0 : l0 ∈ C) (hbig : Big an wk E a k l0) : DInv C fv an wk t E k a a := by
  have hE : Typed E a a := fun w hw => typed_star_mk ha hF w (hsub w hw)
  have g0 := hyp l0 hl0
  -- the residue of the star lies on the walk, so in `C` and different from `l0`
  have haC : a ∈ C ∧ a ≠ l0 := by
    obtain ⟨p, q, hm, hp⟩ := hbig
    rcases star_factor ha hF (hsub _ hm) rfl p _ q rfl with ⟨p1, q1, hm1, hs⟩ | ⟨u1, u2, hu, hs⟩
    · exact absurd ⟨p1, q1, hm1, hs.trans hp⟩ (hnone l0 hl0)
    · obtain ⟨t1, t2, ht, hr⟩ := pw_states g0.lt g0.closed _ u1 u2 hu
      rw [rs_append, hp, hr] at hs
      rw [← hs]
      exact g0.inside t1 t2 ht
  have hpart : ∀ L : List (Nat × Char), L.Nodup →
      (∀ p ∈ L, PairUse E a p ∧ R l0 a p.1 (rs p.1 [p.2])) → fv l0 + L.length ≤ k := by
    intro L hLnd hL
    obtain ⟨k1, k2, hsum, hs1, hs2⟩ := szb_split (P := inC C) (P1 := inC (C.erase l0))
      (P2 := R l0 a)
      (fun q t h => ⟨List.mem_of_mem_erase h.1, List.mem_of_mem_erase h.2⟩)
      (fun q t h => by
        rcases h with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
        · exact ⟨hl0, haC.1⟩
        · exact ⟨haC.1, hl0⟩)
      (fun q t h1 h2 => by
        have hq := (hnd.mem_erase_iff.mp h1.1).1
        have ht := (hnd.mem_erase_iff.mp h1.2).1
        rcases h2 with ⟨rfl, _⟩ | ⟨_, rfl⟩
        · exact hq rfl
        · exact ht rfl)
      hk a ha hE
    have h1 := g0.hard.1 t E k1 a a hs1 ha hE (cov_pw_le hbig (thr_mono (by omega)))
    have h2 := szp_pairs hs2 a ha hE L hLnd hL
    omega
  refine .inr ⟨a, l0, .eps, fun i u => Cov F a i u, PairUse E a, 0, k, haC.1, hl0,
    fun h => haC.2 h.symm, by omega, .eps, ?_, fun p hp => .inr hp, hpart, ?_⟩
  · refine ⟨fun _ => ⟨[], .eps⟩, ?_, ?_, ?_, ?_, ?_, fun _ _ _ _ => ⟨[], [], .eps, rs_nil ha⟩⟩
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
    exact hnone a haC.1 (cov_pw_le hd hM)

/-- The invariant passes from the branches of a union to the union. -/
theorem inv_alt {t1 t2 : Bool} {F G : Re} {a b ka kb : Nat}
    (hsF : SzB (inC C) t1 F a ka) (hsG : SzB (inC C) t2 G a kb)
    (ihF : DInv C fv an wk t1 F ka a b) (ihG : DInv C fv an wk t2 G kb a b)
    (ha : a < 7) (ht : Typed (.alt F G) a b) :
    DInv C fv an wk false (.alt F G) (ka + kb + 1) a b := by
  have hF : Typed F a b := fun w hw => ht w (.altL hw)
  have hG : Typed G a b := fun w hw => ht w (.altR hw)
  have cov : ∀ l ∈ C, Big an wk (.alt F G) a (ka + kb + 1) l →
      Big an wk F a ka l ∨ Big an wk G a kb l := by
    intro l hl hb
    obtain ⟨p, q, hm, hp⟩ := hb
    rcases matches_alt_iff.mp hm with hm | hm
    · exact .inl (big_mono ⟨p, q, hm, hp⟩ (by omega))
    · exact .inr (big_mono ⟨p, q, hm, hp⟩ (by omega))
  rcases ihF with h1 | ⟨j, l0, F', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
  · rcases ihG with h2 | ⟨j, l0, G', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
    · refine .inl (fun l hl hb => ?_)
      rcases cov l hl hb with hb | hb
      · exact h1 l hl hb
      · exact h2 l hl hb
    · exact .inr ⟨j, l0, .alt F G', D, U, ka + k1 + 1, k2, hj, hl0, hne, by omega,
        .alt hsF hs, Rel.alt (Rel.refl hF) hr, use_alt use_refl hu, hpart,
        fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩
  · exact .inr ⟨j, l0, .alt F' G, D, U, k1 + kb + 1, k2, hj, hl0, hne, by omega,
      .alt hs hsG, Rel.alt hr (Rel.refl hG), use_alt hu use_refl, hpart,
      fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩

/-- The same for `F?`. -/
theorem inv_opt (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) {F : Re} {a b k : Nat}
    (ihF : DInv C fv an wk true F k a b) (ha : a < 7) (ht : Typed (.alt F .eps) a b) :
    DInv C fv an wk true (.alt F .eps) (k + 1) a b := by
  have hF : Typed F a b := fun w hw => ht w (.altL hw)
  have hG : Typed .eps a b := fun w hw => ht w (.altR hw)
  rcases ihF with h1 | ⟨j, l0, F', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
  · refine .inl (fun l hl hb => ?_)
    obtain ⟨p, q, hm, hp⟩ := hb
    rcases matches_alt_iff.mp hm with hm | hm
    · exact h1 l hl (big_mono ⟨p, q, hm, hp⟩ (by omega))
    · exact no_big_of_empty (k := k + 1) hyp (fun w hw => matches_eps_iff.mp hw) l hl
        ⟨p, q, hm, hp⟩
  · exact .inr ⟨j, l0, .alt F' .eps, D, U, k1 + 1, k2, hj, hl0, hne, by omega,
      .opt hs, Rel.alt hr (Rel.refl hG), use_alt hu use_refl, hpart,
      fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩

/-- The invariant passes from the body of a star to the star. -/
theorem inv_star (hnd : C.Nodup) (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l))
    {F : Re} {a k : Nat} (hsE : SzB (inC C) true (.star F) a (k + 1))
    (ha : a < 7) (hF : Typed F a a) (ih : DInv C fv an wk true F k a a) :
    DInv C fv an wk true (.star F) (k + 1) a a := by
  rcases ih with h1 | ⟨j, l0, F', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
  · by_cases hb : ∀ l ∈ C, ¬ Big an wk (.star F) a (k + 1) l
    · exact .inl hb
    · have : ∃ l, l ∈ C ∧ Big an wk (.star F) a (k + 1) l := Classical.byContradiction (fun hn =>
        hb (fun l hl hbl => hn ⟨l, hl, hbl⟩))
      obtain ⟨l0, hl0, hbig⟩ := this
      exact create hnd hyp (fun _ hw => hw) hsE ha hF
        (fun l hl hbl => h1 l hl (big_mono hbl (by omega))) hl0 hbig
  · exact .inr ⟨j, l0, .star F', D, U, k1 + 1, k2, hj, hl0, hne, by omega, .star hs,
      Rel.star ha hF hr, use_star ha hF hu, hpart,
      fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩

/-- The same for `F+`. -/
theorem inv_plus (hnd : C.Nodup) (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l))
    {F : Re} {a k : Nat} (hsE : SzB (inC C) true (.cat F (.star F)) a (k + 1))
    (ha : a < 7) (hF : Typed F a a) (ih : DInv C fv an wk true F k a a) :
    DInv C fv an wk true (.cat F (.star F)) (k + 1) a a := by
  rcases ih with h1 | ⟨j, l0, F', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
  · by_cases hb : ∀ l ∈ C, ¬ Big an wk (.cat F (.star F)) a (k + 1) l
    · exact .inl hb
    · have : ∃ l, l ∈ C ∧ Big an wk (.cat F (.star F)) a (k + 1) l :=
        Classical.byContradiction (fun hn => hb (fun l hl hbl => hn ⟨l, hl, hbl⟩))
      obtain ⟨l0, hl0, hbig⟩ := this
      refine create hnd hyp ?_ hsE ha hF
        (fun l hl hbl => h1 l hl (big_mono hbl (by omega))) hl0 hbig
      intro w hw
      obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
      exact .starCons hu hv
  · exact .inr ⟨j, l0, .cat F' (.star F'), D, U, k1 + 1, k2, hj, hl0, hne, by omega, .plus hs,
      Rel.cat hF hr (Rel.star ha hF hr),
      use_cat hF ha hr (Rel.star ha hF hr) hu (use_star ha hF hu), hpart,
      fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩

/-- The invariant passes through parentheses and the like. -/
theorem inv_wrap {t t' : Bool} {E : Re} {k d a b : Nat}
    (mk : ∀ E' k1, SzB (inC C) t E' a k1 → SzB (inC C) t' E' a (k1 + d))
    (h : DInv C fv an wk t E k a b) : DInv C fv an wk t' E (k + d) a b := by
  rcases h with h | ⟨j, l0, E', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
  · exact .inl (fun l hl hb => h l hl (big_mono hb (by omega)))
  · exact .inr ⟨j, l0, E', D, U, k1 + d, k2, hj, hl0, hne, by omega, mk E' k1 hs, hr, hu, hpart,
      fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩

theorem inv_all (hnd : C.Nodup) (hyp : ∀ l ∈ C, GoodC C (fv l) l (an l) (wk l)) :
    ∀ {t : Bool} {E : Re} {a k : Nat}, SzB (inC C) t E a k → ∀ b, a < 7 → Typed E a b →
      DInv C fv an wk t E k a b := by
  intro t E a k h
  induction h with
  | emp hE =>
    intro b _ _
    exact .inl (fun l _ ⟨p, q, hm, _⟩ => hE _ hm)
  | eps =>
    intro b _ _
    exact .inl (no_big_of_empty hyp (fun w hw => matches_eps_iff.mp hw))
  | @setIn t a S hd =>
    intro b _ _
    refine .inl (no_big_of_short hyp (by unfold wt; split <;> omega) ?_)
    intro w hw
    obtain ⟨c, rfl, _⟩ := matches_set_iff.mp hw
    simp
  | @setOut t a S hout =>
    intro b ha _
    refine .inl (fun l hl hb => ?_)
    obtain ⟨p, q, hm, hp⟩ := hb
    obtain ⟨c, hw, hc⟩ := matches_set_iff.mp hm
    cases hu : pw (wk l) (thr 0) with
    | nil => exact pw_ne hyp hl (thr_pos 0) hu
    | cons c1 u' =>
      rw [hu] at hw
      cases p with
      | nil =>
        simp only [List.nil_append, List.cons_append, List.cons.injEq] at hw
        have h1 := walk_edge hyp hl (thr 0) [] c1 u' hu
        rw [rs_nil ha] at hp
        rw [rs_nil (hyp l hl).lt, ← hp, hw.1] at h1
        exact hout c hc h1
      | cons _ _ => simp at hw
  | @cat t1 t2 F G a m ka kb hsF hF hsG ihF ihG =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨x0, hx0⟩ := hFn
      obtain ⟨hm7, hG⟩ := cat_typed_right hF ht hx0
      have cov : ∀ l ∈ C, Big an wk (.cat F G) a (ka + kb) l →
          Big an wk F a ka l ∨ Big an wk G m kb l := by
        intro l hl hb
        have gl := hyp l hl
        by_cases hka : ka = 0
        · right
          subst hka
          rw [Nat.zero_add] at hb
          exact cov_cat_left0 gl.lt hF (szp_zero (szb_forget hsF) ha hF)
            (walk_edge hyp hl _) (pw_ne hyp hl (thr_pos _)) hb
        · by_cases hkb : kb = 0
          · left
            subst hkb
            rw [Nat.add_zero] at hb
            exact cov_cat_right0 gl.lt hF (szp_zero (szb_forget hsG) hm7 hG)
              (walk_edge hyp hl _) (pw_ne hyp hl (thr_pos _)) hb
          · exact cov_cat gl.lt gl.closed hF (thr_add hka hkb) hb
      rcases ihF m ha hF with h1 | ⟨j, l0, F', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
      · rcases ihG b hm7 hG with h2 | ⟨j, l0, G', D, U, k1, k2, hj, hl0, hne, hsum, hs, hr, hu, hpart, hd⟩
        · refine .inl (fun l hl hb => ?_)
          rcases cov l hl hb with hb | hb
          · exact h1 l hl hb
          · exact h2 l hl hb
        · exact .inr ⟨j, l0, .cat F G', D, U, ka + k1, k2, hj, hl0, hne, by omega,
            .cat hsF hF hs, Rel.cat hF (Rel.refl hF) hr,
            use_cat hF hm7 (Rel.refl (D := D) (j := j) hF) hr use_refl hu, hpart,
            fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩
      · exact .inr ⟨j, l0, .cat F' G, D, U, k1 + kb, k2, hj, hl0, hne, by omega,
          .cat hs hr.ty hsG, Rel.cat hF hr (Rel.refl hG),
          use_cat hF hm7 hr (Rel.refl (D := D) (j := j) hG) hu use_refl, hpart,
          fun M hM => hd M (Nat.le_trans (thr_mono (by omega)) hM)⟩
    · refine .inl (fun l _ hb => ?_)
      obtain ⟨p, q, hm, _⟩ := hb
      obtain ⟨x, y, _, hx, _⟩ := matches_cat_iff.mp hm
      exact hFn ⟨x, hx⟩
  | @alt t1 t2 F G a ka kb hsF hsG ihF ihG =>
    intro b ha ht
    exact inv_alt hsF hsG
      (ihF b ha (fun w hw => ht w (.altL hw))) (ihG b ha (fun w hw => ht w (.altR hw))) ha ht
  | @opt F a k hsF ihF =>
    intro b ha ht
    exact inv_opt hyp (ihF b ha (fun w hw => ht w (.altL hw))) ha ht
  | @star F a k hsF ihF =>
    intro b ha ht
    obtain ⟨rfl, hF⟩ := typed_star ha ht
    exact inv_star hnd hyp (.star hsF) ha hF (ihF b ha hF)
  | @plus F a k hsF ihF =>
    intro b ha ht
    by_cases hFn : ∃ x, Matches F x
    · obtain ⟨rfl, hF⟩ := typed_plus ha ht hFn
      exact inv_plus hnd hyp (.plus hsF) ha hF (ihF b ha hF)
    · refine .inl (fun l _ hb => ?_)
      obtain ⟨p, q, hm, _⟩ := hb
      obtain ⟨x, y, _, hx, _⟩ := matches_cat_iff.mp hm
      exact hFn ⟨x, hx⟩
  | @par E a k _ ih =>
    intro b ha ht
    exact inv_wrap (d := 2) (fun _ _ h => .par h) (ih b ha ht)
  | @weak E a k _ ih =>
    intro b ha ht
    exact inv_wrap (d := 0) (fun _ _ h => .weak h) (ih b ha ht)
  | @mono t E a k k' _ hle ih =>
    intro b ha ht
    exact inv_mono (ih b ha ht) hle

end Step

end Div7
