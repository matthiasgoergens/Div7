import Div7.Check

/-!
# A lower bound over *all* regexes of the model

`div7_lower`: every string `s` that `grep -x -E` (as modelled in `Model.lean`)
matches exactly against the multiples of 7 has at least 76 characters.

The proof does not go through automata.  For a subexpression `r` used in a
*rectangle* of contexts `X × Y` (every `x ++ w ++ y` with `x ∈ X`, `w ∈ L(r)`,
`y ∈ Y` is a multiple of 7) we count the pairs (residue reached just before a
digit, that digit) over all digit occurrences inside words of `L(r)`.
`Good r k` says there are at most `k` such pairs, whatever the rectangle.

* A leaf has one residue (all left contexts are forced to agree, because digits
  permute residues) and all its digits lie in one class mod 7, so it has at
  most `min (number of its digits) 2` pairs.
* Union and concatenation add the bounds; star, `+` and `?` keep them, because
  the contexts of the operand again form a rectangle.
* The parser consumes at least as many characters as the bound it produces.
* For the whole language all 7 × 10 pairs occur.
* A second invariant also counts operators: a regex must be able to start in
  7 different ways, and each way beyond the first costs an operator character.
-/

namespace Div7

/-! ## Residues -/

def rs (q : Nat) (w : List Char) : Nat := (w.foldl fstep q) % 7

theorem rs_lt (q : Nat) (w : List Char) : rs q w < 7 := Nat.mod_lt _ (by decide)

theorem rs_append (q : Nat) (u v : List Char) : rs q (u ++ v) = rs (rs q u) v := by
  simp only [rs, List.foldl_append]
  exact foldl_mod v _

theorem rs_inj : ∀ (w : List Char) (q q' : Nat), rs q w = rs q' w → q % 7 = q' % 7 := by
  intro w
  induction w with
  | nil => intro q q' h; simpa [rs] using h
  | cons c w ih =>
    intro q q' h
    have h' : rs (fstep q c) w = rs (fstep q' c) w := h
    have := ih _ _ h'
    unfold fstep at this
    omega

theorem isDiv7_rs {w : List Char} (h : IsDiv7 w) : rs 0 w = 0 := h.2.2

/-! ## Counting lemmas for lists -/

theorem length_le_of_injOn {α β : Type} [DecidableEq β] (f : α → β) :
    ∀ (L1 : List α) (L2 : List β), L1.Nodup →
      (∀ a ∈ L1, ∀ b ∈ L1, f a = f b → a = b) → (∀ a ∈ L1, f a ∈ L2) → L1.length ≤ L2.length := by
  intro L1
  induction L1 with
  | nil => intro _ _ _ _; simp
  | cons a t ih =>
    intro L2 hnd hinj hsub
    have ha : f a ∈ L2 := hsub a (by simp)
    have hnd' := List.nodup_cons.mp hnd
    have := ih (L2.erase (f a)) hnd'.2
      (fun x hx y hy => hinj x (by simp [hx]) y (by simp [hy]))
      (fun x hx => by
        have hne : f x ≠ f a := by
          intro he
          have := hinj x (by simp [hx]) a (by simp) he
          subst this
          exact hnd'.1 hx
        exact (List.mem_erase_of_ne hne).mpr (hsub x (by simp [hx])))
    rw [List.length_erase_of_mem ha] at this
    have hpos : 0 < L2.length := List.length_pos_of_mem ha
    simp only [List.length_cons]
    omega

theorem split_count {α : Type} (A B : α → Prop) (m n : Nat)
    (hA : ∀ G : List α, G.Nodup → (∀ p ∈ G, A p) → G.length ≤ m)
    (hB : ∀ G : List α, G.Nodup → (∀ p ∈ G, B p) → G.length ≤ n) :
    ∀ F : List α, F.Nodup → (∀ p ∈ F, A p ∨ B p) → F.length ≤ m + n := by
  have key : ∀ F : List α, F.Nodup → (∀ p ∈ F, A p ∨ B p) →
      ∃ G H : List α, G.Nodup ∧ H.Nodup ∧ (∀ p ∈ G, A p ∧ p ∈ F) ∧ (∀ p ∈ H, B p ∧ p ∈ F) ∧
        F.length = G.length + H.length := by
    intro F
    induction F with
    | nil => intro _ _; exact ⟨[], [], List.nodup_nil, List.nodup_nil, by simp, by simp, rfl⟩
    | cons p t ih =>
      intro hnd h
      have hnd' := List.nodup_cons.mp hnd
      obtain ⟨G, H, hG, hH, hGA, hHB, hlen⟩ := ih hnd'.2 (fun q hq => h q (by simp [hq]))
      rcases h p (by simp) with hp | hp
      · refine ⟨p :: G, H, ?_, hH, ?_, ?_, ?_⟩
        · exact List.nodup_cons.mpr ⟨fun hm => hnd'.1 (hGA p hm).2, hG⟩
        · intro q hq
          rcases List.mem_cons.mp hq with rfl | hq
          · exact ⟨hp, by simp⟩
          · exact ⟨(hGA q hq).1, by simp [(hGA q hq).2]⟩
        · intro q hq; exact ⟨(hHB q hq).1, by simp [(hHB q hq).2]⟩
        · simp only [List.length_cons]; omega
      · refine ⟨G, p :: H, hG, ?_, ?_, ?_, ?_⟩
        · exact List.nodup_cons.mpr ⟨fun hm => hnd'.1 (hHB p hm).2, hH⟩
        · intro q hq; exact ⟨(hGA q hq).1, by simp [(hGA q hq).2]⟩
        · intro q hq
          rcases List.mem_cons.mp hq with rfl | hq
          · exact ⟨hp, by simp⟩
          · exact ⟨(hHB q hq).1, by simp [(hHB q hq).2]⟩
        · simp only [List.length_cons]; omega
  intro F hnd h
  obtain ⟨G, H, hG, hH, hGA, hHB, hlen⟩ := key F hnd h
  have := hA G hG (fun p hp => (hGA p hp).1)
  have := hB H hH (fun p hp => (hHB p hp).1)
  omega

/-! ## Rectangles of contexts -/

abbrev Lang := List Char → Prop

def Sound (r : Re) (X Y : Lang) : Prop :=
  ∀ x, X x → ∀ w, Matches r w → ∀ y, Y y → IsDiv7 (x ++ w ++ y)

/-- The pair (residue before the digit, digit) occurs inside a word of `r` in a context from `X × Y`. -/
def InPairs (r : Re) (X Y : Lang) (p : Nat × Char) : Prop :=
  ∃ x w1 w2 y, X x ∧ Y y ∧ Matches r (w1 ++ p.2 :: w2) ∧ rs 0 (x ++ w1) = p.1

def Good (r : Re) (k : Nat) : Prop :=
  ∀ X Y : Lang, Sound r X Y → ∀ F : List (Nat × Char), F.Nodup → (∀ p ∈ F, InPairs r X Y p) → F.length ≤ k

theorem good_of_embed {r a : Re} {k : Nat}
    (h : ∀ X Y : Lang, Sound r X Y → ∃ X' Y' : Lang, Sound a X' Y' ∧ ∀ p, InPairs r X Y p → InPairs a X' Y' p)
    (ha : Good a k) : Good r k := by
  intro X Y hs F hnd hF
  obtain ⟨X', Y', hs', hemb⟩ := h X Y hs
  exact ha X' Y' hs' F hnd (fun p hp => hemb p (hF p hp))

theorem good_eps : Good .eps 0 := by
  intro X Y _ F _ hF
  cases F with
  | nil => simp
  | cons p t =>
    obtain ⟨x, w1, w2, y, _, _, hm, _⟩ := hF p (by simp)
    have := matches_eps_iff.mp hm
    simp at this

theorem good_alt {r s : Re} {k1 k2 : Nat} (hr : Good r k1) (hs : Good s k2) : Good (.alt r s) (k1 + k2) := by
  intro X Y hsound F hnd hF
  have sr : Sound r X Y := fun x hx w hw y hy => hsound x hx w (.altL hw) y hy
  have ss : Sound s X Y := fun x hx w hw y hy => hsound x hx w (.altR hw) y hy
  refine split_count (InPairs r X Y) (InPairs s X Y) k1 k2 (hr X Y sr) (hs X Y ss) F hnd ?_
  intro p hp
  obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hF p hp
  rcases matches_alt_iff.mp hm with hm | hm
  · exact .inl ⟨x, w1, w2, y, hx, hy, hm, hres⟩
  · exact .inr ⟨x, w1, w2, y, hx, hy, hm, hres⟩

theorem good_cat {r s : Re} {k1 k2 : Nat} (hr : Good r k1) (hs : Good s k2) : Good (.cat r s) (k1 + k2) := by
  intro X Y hsound F hnd hF
  let Yr : Lang := fun z => ∃ v y, Matches s v ∧ Y y ∧ z = v ++ y
  let Xs : Lang := fun z => ∃ x u, X x ∧ Matches r u ∧ z = x ++ u
  have sr : Sound r X Yr := by
    intro x hx u hu z hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz
    have := hsound x hx (u ++ v) (.cat hu hv) y hy
    simpa [List.append_assoc] using this
  have ss : Sound s Xs Y := by
    intro z hz v hv y hy
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    have := hsound x hx (u ++ v) (.cat hu hv) y hy
    simpa [List.append_assoc] using this
  refine split_count (InPairs r X Yr) (InPairs s Xs Y) k1 k2 (hr X Yr sr) (hs Xs Y ss) F hnd ?_
  intro p hp
  obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hF p hp
  obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hm
  rcases List.append_eq_append_iff.mp huv with ⟨a', h1, h2⟩ | ⟨c', h1, h2⟩
  · -- u = w1 ++ a', p.2 :: w2 = a' ++ v
    cases a' with
    | nil =>
      simp only [List.append_nil, List.nil_append] at h1 h2
      subst h1
      refine .inr ⟨x ++ u, [], w2, y, ⟨x, u, hx, hu, rfl⟩, hy, ?_, ?_⟩
      · simpa [← h2] using hv
      · simpa using hres
    | cons e t =>
      simp only [List.cons_append, List.cons.injEq] at h2
      obtain ⟨rfl, rfl⟩ := h2
      subst h1
      exact .inl ⟨x, w1, t, v ++ y, hx, ⟨v, y, hv, hy, rfl⟩, hu, hres⟩
  · -- w1 = u ++ c', v = c' ++ p.2 :: w2
    subst h1
    refine .inr ⟨x ++ u, c', w2, y, ⟨x, u, hx, hu, rfl⟩, hy, ?_, ?_⟩
    · rw [h2] at hv; exact hv
    · simpa [List.append_assoc] using hres

/-! ## Star -/

theorem star_append {r : Re} : ∀ {x : Re} {u : List Char}, Matches x u → x = .star r →
    ∀ {v : List Char}, Matches (.star r) v → Matches (.star r) (u ++ v) := by
  intro x u h
  induction h with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil => intro _ v hv; simpa using hv
  | @starCons r' u1 u2 h1 _ _ ih2 =>
    intro hx v hv
    cases hx
    have := Matches.starCons h1 (ih2 rfl hv)
    simpa [List.append_assoc] using this

theorem star_single {r : Re} {w : List Char} (h : Matches r w) : Matches (.star r) w := by
  have := Matches.starCons h (Matches.starNil (r := r))
  simpa using this

theorem star_split {r : Re} : ∀ {x : Re} {w' : List Char}, Matches x w' → x = .star r →
    ∀ (w1 : List Char) (d : Char) (w2 : List Char), w' = w1 ++ d :: w2 →
    ∃ u a b v, Matches (.star r) u ∧ Matches r (a ++ d :: b) ∧ Matches (.star r) v ∧
      w1 = u ++ a ∧ w2 = b ++ v := by
  intro x w' h
  induction h with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil => intro _ w1 d w2 hw; simp at hw
  | @starCons r' u0 v0 h1 h2 _ ih2 =>
    intro hx w1 d w2 hw
    cases hx
    rcases List.append_eq_append_iff.mp hw with ⟨a', e1, e2⟩ | ⟨c', e1, e2⟩
    · -- w1 = u0 ++ a', v0 = a' ++ d :: w2
      obtain ⟨u, a, b, v, hu, ha, hv, e3, e4⟩ := ih2 rfl a' d w2 e2
      refine ⟨u0 ++ u, a, b, v, .starCons h1 hu, ha, hv, ?_, e4⟩
      rw [e1, e3, List.append_assoc]
    · -- u0 = w1 ++ c', d :: w2 = c' ++ v0
      cases c' with
      | nil =>
        simp only [List.append_nil, List.nil_append] at e1 e2
        obtain ⟨u, a, b, v, hu, ha, hv, e3, e4⟩ := ih2 rfl [] d w2 e2.symm
        refine ⟨u0 ++ u, a, b, v, .starCons h1 hu, ha, hv, ?_, e4⟩
        have : u = [] ∧ a = [] := by simpa using e3.symm
        rw [this.1, this.2, e1]; simp
      | cons e t =>
        simp only [List.cons_append, List.cons.injEq] at e2
        obtain ⟨rfl, rfl⟩ := e2
        exact ⟨[], w1, t, v0, .starNil, by rw [← e1]; exact h1, h2, by simp, rfl⟩

/-- Contexts of the operand of a star (or plus) again form a rectangle. -/
theorem embed_star {r R : Re}
    (hsub : ∀ u w v, Matches (.star r) u → Matches r w → Matches (.star r) v → Matches R (u ++ w ++ v))
    (hdec : ∀ w1 d w2, Matches R (w1 ++ d :: w2) →
      ∃ u a b v, Matches (.star r) u ∧ Matches r (a ++ d :: b) ∧ Matches (.star r) v ∧ w1 = u ++ a ∧ w2 = b ++ v)
    (X Y : Lang) (hs : Sound R X Y) :
    ∃ X' Y' : Lang, Sound r X' Y' ∧ ∀ p, InPairs R X Y p → InPairs r X' Y' p := by
  refine ⟨fun z => ∃ x u, X x ∧ Matches (.star r) u ∧ z = x ++ u,
          fun z => ∃ v y, Matches (.star r) v ∧ Y y ∧ z = v ++ y, ?_, ?_⟩
  · intro z hz w hw z' hz'
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz'
    have := hs x hx (u ++ w ++ v) (hsub u w v hu hw hv) y hy
    simpa [List.append_assoc] using this
  · intro p hp
    obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hp
    obtain ⟨u, a, b, v, hu, ha, hv, e1, e2⟩ := hdec w1 p.2 w2 hm
    refine ⟨x ++ u, a, b, v ++ y, ⟨x, u, hx, hu, rfl⟩, ⟨v, y, hv, hy, rfl⟩, ha, ?_⟩
    rw [e1] at hres
    simpa [List.append_assoc] using hres

theorem star_sub {r : Re} (u w v : List Char) (hu : Matches (.star r) u) (hw : Matches r w)
    (hv : Matches (.star r) v) : Matches (.star r) (u ++ w ++ v) := by
  have := star_append hu rfl (star_append (star_single hw) rfl hv)
  simpa [List.append_assoc] using this

theorem star_dec {r : Re} (w1 : List Char) (d : Char) (w2 : List Char) (hm : Matches (.star r) (w1 ++ d :: w2)) :
    ∃ u a b v, Matches (.star r) u ∧ Matches r (a ++ d :: b) ∧ Matches (.star r) v ∧ w1 = u ++ a ∧ w2 = b ++ v :=
  star_split hm rfl w1 d w2 rfl

theorem plus_sub {r : Re} (u w v : List Char) (hu : Matches (.star r) u) (hw : Matches r w)
    (hv : Matches (.star r) v) : Matches (.cat r (.star r)) (u ++ w ++ v) := by
  cases hu with
  | starNil => simpa using Matches.cat hw hv
  | @starCons _ u1 u2 h1 h2 =>
    have h3 : Matches (.star r) (u2 ++ (w ++ v)) := star_append h2 rfl (star_append (star_single hw) rfl hv)
    have := Matches.cat h1 h3
    simpa [List.append_assoc] using this

theorem plus_dec {r : Re} (w1 : List Char) (d : Char) (w2 : List Char)
    (hm : Matches (.cat r (.star r)) (w1 ++ d :: w2)) :
    ∃ u a b v, Matches (.star r) u ∧ Matches r (a ++ d :: b) ∧ Matches (.star r) v ∧ w1 = u ++ a ∧ w2 = b ++ v := by
  obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hm
  rcases List.append_eq_append_iff.mp huv with ⟨a', h1, h2⟩ | ⟨c', h1, h2⟩
  · cases a' with
    | nil =>
      simp only [List.append_nil, List.nil_append] at h1 h2
      obtain ⟨u', a, b, v', hu', ha, hv', e3, e4⟩ := star_split hv rfl [] d w2 h2.symm
      have : u' = [] ∧ a = [] := by simpa using e3.symm
      refine ⟨u, [], b, v', star_single hu, ?_, hv', by simp [h1], e4⟩
      rw [this.2] at ha; exact ha
    | cons e t =>
      simp only [List.cons_append, List.cons.injEq] at h2
      obtain ⟨rfl, rfl⟩ := h2
      exact ⟨[], w1, t, v, .starNil, by rw [← h1]; exact hu, hv, by simp, rfl⟩
  · obtain ⟨u', a, b, v', hu', ha, hv', e3, e4⟩ := star_split hv rfl c' d w2 h2
    refine ⟨u ++ u', a, b, v', .starCons hu hu', ha, hv', ?_, e4⟩
    rw [h1, e3, List.append_assoc]

theorem good_star {r : Re} {k : Nat} (hr : Good r k) : Good (.star r) k :=
  good_of_embed (fun X Y hs => embed_star star_sub star_dec X Y hs) hr

theorem good_plus {r : Re} {k : Nat} (hr : Good r k) : Good (.cat r (.star r)) k :=
  good_of_embed (fun X Y hs => embed_star plus_sub plus_dec X Y hs) hr

theorem good_opt {r : Re} {k : Nat} (hr : Good r k) : Good (.alt r .eps) k := by
  have := good_alt hr good_eps
  simpa using this

/-! ## Leaves -/

def wt (S : List Char) : Nat := if S.length ≤ 1 then 1 else 2

theorem class_small : ∀ c : Fin 7, (digits.filter (fun e => digitVal e % 7 = c.val)).length ≤ 2 := by
  decide

theorem good_set (S : List Char) : Good (.set S) (wt S) := by
  intro X Y hs F hnd hF
  -- unpack every pair
  have hF' : ∀ p ∈ F, ∃ x y, X x ∧ Y y ∧ p.2 ∈ S ∧ rs 0 x = p.1 := by
    intro p hp
    obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hF p hp
    obtain ⟨c, hc, hcS⟩ := matches_set_iff.mp hm
    cases w1 with
    | nil =>
      simp only [List.nil_append, List.cons.injEq] at hc
      refine ⟨x, y, hx, hy, by rw [hc.1]; exact hcS, by simpa using hres⟩
    | cons e t => simp at hc
  have hfst : ∀ p ∈ F, ∀ q ∈ F, p.1 = q.1 := by
    intro p hp q hq
    obtain ⟨x, y, hx, hy, hpS, hpr⟩ := hF' p hp
    obtain ⟨x', y', hx', _, _, hqr⟩ := hF' q hq
    have h1 := isDiv7_rs (hs x hx [p.2] (.set hpS) y hy)
    have h2 := isDiv7_rs (hs x' hx' [p.2] (.set hpS) y hy)
    rw [List.append_assoc, rs_append] at h1 h2
    have := rs_inj _ _ _ (h1.trans h2.symm)
    have l1 := rs_lt 0 x
    have l2 := rs_lt 0 x'
    omega
  have hinj : ∀ p ∈ F, ∀ q ∈ F, p.2 = q.2 → p = q := by
    intro p hp q hq h
    exact Prod.ext (hfst p hp q hq) h
  have hlenS : F.length ≤ S.length :=
    length_le_of_injOn Prod.snd F S hnd hinj (fun p hp => by
      obtain ⟨_, _, _, _, h, _⟩ := hF' p hp; exact h)
  have hlen2 : F.length ≤ 2 := by
    cases F with
    | nil => simp
    | cons p0 t =>
      have hc7 : digitVal p0.2 % 7 < 7 := Nat.mod_lt _ (by decide)
      refine Nat.le_trans ?_ (class_small ⟨digitVal p0.2 % 7, hc7⟩)
      refine length_le_of_injOn Prod.snd _ _ hnd hinj ?_
      intro q hq
      obtain ⟨x, y, hx, hy, hpS, _⟩ := hF' p0 (by simp)
      obtain ⟨_, _, _, _, hqS, _⟩ := hF' q hq
      have d1 := hs x hx [p0.2] (.set hpS) y hy
      have d2 := hs x hx [q.2] (.set hqS) y hy
      have hqd : q.2 ∈ digits := d2.2.1 q.2 (by simp)
      have h1 := isDiv7_rs d1
      have h2 := isDiv7_rs d2
      rw [rs_append] at h1 h2
      have := rs_inj _ _ _ (h1.trans h2.symm)
      rw [rs_append, rs_append] at this
      simp only [rs, List.foldl, fstep] at this
      refine List.mem_filter.mpr ⟨hqd, ?_⟩
      simp only [decide_eq_true_eq]
      omega
  unfold wt
  split <;> omega

/-! ## Counting operators as well

`InFirst r X Y q`: some word of `r` starts with a digit that leads to residue
`q`.  A leaf can start in only one way; every further way costs an operator
character (`|`, `*`, `+` or `?`).  `Good2 r k` bounds pairs plus starts by
`k + 1`, and by `k` when `r` matches the empty word.
-/

def InFirst (r : Re) (X Y : Lang) (q : Nat) : Prop :=
  ∃ x d w2 y, X x ∧ Y y ∧ Matches r (d :: w2) ∧ rs 0 (x ++ [d]) = q

def Good2 (r : Re) (k : Nat) : Prop :=
  ∀ X Y : Lang, Sound r X Y →
    ∀ F : List (Nat × Char), F.Nodup → (∀ p ∈ F, InPairs r X Y p) →
    ∀ Q : List Nat, Q.Nodup → (∀ q ∈ Q, InFirst r X Y q) →
      F.length + Q.length ≤ k + 1 ∧ (Matches r [] → F.length + Q.length ≤ k)

theorem good2_mono {r : Re} {k k' : Nat} (h : Good2 r k) (hk : k ≤ k') : Good2 r k' := by
  intro X Y hs F hF hFp Q hQ hQp
  have := h X Y hs F hF hFp Q hQ hQp
  exact ⟨by omega, fun hn => by have := this.2 hn; omega⟩

theorem split_lists {α : Type} (A B : α → Prop) :
    ∀ F : List α, F.Nodup → (∀ p ∈ F, A p ∨ B p) →
      ∃ G H : List α, G.Nodup ∧ H.Nodup ∧ (∀ p ∈ G, A p) ∧ (∀ p ∈ H, B p) ∧
        F.length = G.length + H.length := by
  have key : ∀ F : List α, F.Nodup → (∀ p ∈ F, A p ∨ B p) →
      ∃ G H : List α, G.Nodup ∧ H.Nodup ∧ (∀ p ∈ G, A p ∧ p ∈ F) ∧ (∀ p ∈ H, B p ∧ p ∈ F) ∧
        F.length = G.length + H.length := by
    intro F
    induction F with
    | nil => intro _ _; exact ⟨[], [], List.nodup_nil, List.nodup_nil, by simp, by simp, rfl⟩
    | cons p t ih =>
      intro hnd h
      have hnd' := List.nodup_cons.mp hnd
      obtain ⟨G, H, hG, hH, hGA, hHB, hlen⟩ := ih hnd'.2 (fun q hq => h q (by simp [hq]))
      rcases h p (by simp) with hp | hp
      · refine ⟨p :: G, H, ?_, hH, ?_, ?_, ?_⟩
        · exact List.nodup_cons.mpr ⟨fun hm => hnd'.1 (hGA p hm).2, hG⟩
        · intro q hq
          rcases List.mem_cons.mp hq with rfl | hq
          · exact ⟨hp, by simp⟩
          · exact ⟨(hGA q hq).1, by simp [(hGA q hq).2]⟩
        · intro q hq; exact ⟨(hHB q hq).1, by simp [(hHB q hq).2]⟩
        · simp only [List.length_cons]; omega
      · refine ⟨G, p :: H, hG, ?_, ?_, ?_, ?_⟩
        · exact List.nodup_cons.mpr ⟨fun hm => hnd'.1 (hHB p hm).2, hH⟩
        · intro q hq; exact ⟨(hGA q hq).1, by simp [(hGA q hq).2]⟩
        · intro q hq
          rcases List.mem_cons.mp hq with rfl | hq
          · exact ⟨hp, by simp⟩
          · exact ⟨(hHB q hq).1, by simp [(hHB q hq).2]⟩
        · simp only [List.length_cons]; omega
  intro F hnd h
  obtain ⟨G, H, hG, hH, hGA, hHB, hlen⟩ := key F hnd h
  exact ⟨G, H, hG, hH, fun p hp => (hGA p hp).1, fun p hp => (hHB p hp).1, hlen⟩

theorem good2_eps : Good2 .eps 0 := by
  intro X Y _ F _ hF Q _ hQ
  have hF0 : F = [] := by
    cases F with
    | nil => rfl
    | cons p t =>
      obtain ⟨x, w1, w2, y, _, _, hm, _⟩ := hF p (by simp)
      have := matches_eps_iff.mp hm
      simp at this
  have hQ0 : Q = [] := by
    cases Q with
    | nil => rfl
    | cons q t =>
      obtain ⟨x, d, w2, y, _, _, hm, _⟩ := hQ q (by simp)
      have := matches_eps_iff.mp hm
      simp at this
  subst hF0; subst hQ0
  simp

theorem good2_set (S : List Char) : Good2 (.set S) (wt S) := by
  intro X Y hs F hF hFp Q hQ hQp
  have h1 := good_set S X Y hs F hF hFp
  have h2 : Q.length ≤ 1 := by
    cases Q with
    | nil => simp
    | cons q0 t =>
      refine Nat.le_trans (length_le_of_injOn (fun _ => ()) (q0 :: t) [()] hQ ?_ (by simp)) (by simp)
      intro a ha b hb _
      obtain ⟨x, d, w2, y, hx, hy, hm, hr⟩ := hQp a ha
      obtain ⟨x', d', w2', y', hx', _, hm', hr'⟩ := hQp b hb
      obtain ⟨c, hc, hcS⟩ := matches_set_iff.mp hm
      obtain ⟨c', hc', hcS'⟩ := matches_set_iff.mp hm'
      simp only [List.cons.injEq] at hc hc'
      obtain ⟨rfl, _⟩ := hc
      obtain ⟨rfl, _⟩ := hc'
      have e1 := isDiv7_rs (hs x hx [d] (.set hcS) y hy)
      have e2 := isDiv7_rs (hs x' hx' [d'] (.set hcS') y hy)
      rw [rs_append] at e1 e2
      have := rs_inj _ _ _ (e1.trans e2.symm)
      have l1 := rs_lt 0 (x ++ [d])
      have l2 := rs_lt 0 (x' ++ [d'])
      omega
  refine ⟨by omega, ?_⟩
  intro hn
  obtain ⟨c, hc, _⟩ := matches_set_iff.mp hn
  simp at hc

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

theorem cat_pairs {r s : Re} {X Y : Lang} {p : Nat × Char} (hp : InPairs (.cat r s) X Y p) :
    InPairs r X (CtxR s Y) p ∨ InPairs s (CtxL X r) Y p := by
  obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hp
  obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hm
  rcases List.append_eq_append_iff.mp huv with ⟨a', h1, h2⟩ | ⟨c', h1, h2⟩
  · cases a' with
    | nil =>
      simp only [List.append_nil, List.nil_append] at h1 h2
      subst h1
      refine .inr ⟨x ++ u, [], w2, y, ⟨x, u, hx, hu, rfl⟩, hy, ?_, ?_⟩
      · simpa [← h2] using hv
      · simpa using hres
    | cons e t =>
      simp only [List.cons_append, List.cons.injEq] at h2
      obtain ⟨rfl, rfl⟩ := h2
      subst h1
      exact .inl ⟨x, w1, t, v ++ y, hx, ⟨v, y, hv, hy, rfl⟩, hu, hres⟩
  · subst h1
    refine .inr ⟨x ++ u, c', w2, y, ⟨x, u, hx, hu, rfl⟩, hy, ?_, ?_⟩
    · rw [h2] at hv; exact hv
    · simpa [List.append_assoc] using hres

theorem cat_first {r s : Re} {X Y : Lang} {q : Nat} (hq : InFirst (.cat r s) X Y q) :
    InFirst r X (CtxR s Y) q ∨ (Matches r [] ∧ InFirst s (CtxL X r) Y q) := by
  obtain ⟨x, d, w2, y, hx, hy, hm, hres⟩ := hq
  obtain ⟨u, v, huv, hu, hv⟩ := matches_cat_iff.mp hm
  cases u with
  | nil =>
    simp only [List.nil_append] at huv
    subst huv
    exact .inr ⟨hu, x ++ [], d, w2, y, ⟨x, [], hx, hu, rfl⟩, hy, hv, by simpa using hres⟩
  | cons e t =>
    simp only [List.cons_append, List.cons.injEq] at huv
    obtain ⟨rfl, rfl⟩ := huv
    exact .inl ⟨x, d, t, v ++ y, hx, ⟨v, y, hv, hy, rfl⟩, hu, hres⟩

theorem good2_cat {r s : Re} {k1 k2 : Nat} (hr2 : Good2 r k1) (hs : Good s k2) (hs2 : Good2 s k2) :
    Good2 (.cat r s) (k1 + k2) := by
  intro X Y hsound F hF hFp Q hQ hQp
  have sr := sound_cat_left hsound
  have ss := sound_cat_right hsound
  obtain ⟨F1, F2, hF1, hF2, hF1p, hF2p, hFl⟩ :=
    split_lists (InPairs r X (CtxR s Y)) (InPairs s (CtxL X r) Y) F hF (fun p hp => cat_pairs (hFp p hp))
  by_cases hn : Matches r []
  · obtain ⟨Q1, Q2, hQ1, hQ2, hQ1p, hQ2p, hQl⟩ :=
      split_lists (InFirst r X (CtxR s Y)) (InFirst s (CtxL X r) Y) Q hQ (fun q hq => by
        rcases cat_first (hQp q hq) with h | h
        · exact .inl h
        · exact .inr h.2)
    have a := (hr2 X _ sr F1 hF1 hF1p Q1 hQ1 hQ1p).2 hn
    have b := hs2 _ Y ss F2 hF2 hF2p Q2 hQ2 hQ2p
    refine ⟨by omega, ?_⟩
    intro hcat
    obtain ⟨u, v, huv, _, hv⟩ := matches_cat_iff.mp hcat
    have hv0 : v = [] := by
      cases u with
      | nil => simpa using huv.symm
      | cons e t => simp at huv
    subst hv0
    have := b.2 hv
    omega
  · have a := (hr2 X _ sr F1 hF1 hF1p Q hQ (fun q hq => by
      rcases cat_first (hQp q hq) with h | h
      · exact h
      · exact absurd h.1 hn)).1
    have b := hs _ Y ss F2 hF2 hF2p
    refine ⟨by omega, ?_⟩
    intro hcat
    obtain ⟨u, v, huv, hu, _⟩ := matches_cat_iff.mp hcat
    have hu0 : u = [] := by
      cases u with
      | nil => rfl
      | cons e t => simp at huv
    subst hu0
    exact absurd hu hn

theorem good2_alt {r s : Re} {k1 k2 : Nat} (hr2 : Good2 r k1) (hs2 : Good2 s k2) :
    Good2 (.alt r s) (k1 + k2 + 1) := by
  intro X Y hsound F hF hFp Q hQ hQp
  have sr : Sound r X Y := fun x hx w hw y hy => hsound x hx w (.altL hw) y hy
  have ss : Sound s X Y := fun x hx w hw y hy => hsound x hx w (.altR hw) y hy
  obtain ⟨F1, F2, hF1, hF2, hF1p, hF2p, hFl⟩ :=
    split_lists (InPairs r X Y) (InPairs s X Y) F hF (fun p hp => by
      obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hFp p hp
      rcases matches_alt_iff.mp hm with hm | hm
      · exact .inl ⟨x, w1, w2, y, hx, hy, hm, hres⟩
      · exact .inr ⟨x, w1, w2, y, hx, hy, hm, hres⟩)
  obtain ⟨Q1, Q2, hQ1, hQ2, hQ1p, hQ2p, hQl⟩ :=
    split_lists (InFirst r X Y) (InFirst s X Y) Q hQ (fun q hq => by
      obtain ⟨x, d, w2, y, hx, hy, hm, hres⟩ := hQp q hq
      rcases matches_alt_iff.mp hm with hm | hm
      · exact .inl ⟨x, d, w2, y, hx, hy, hm, hres⟩
      · exact .inr ⟨x, d, w2, y, hx, hy, hm, hres⟩)
  have a := hr2 X Y sr F1 hF1 hF1p Q1 hQ1 hQ1p
  have b := hs2 X Y ss F2 hF2 hF2p Q2 hQ2 hQ2p
  refine ⟨by omega, ?_⟩
  intro hn
  rcases matches_alt_iff.mp hn with hn | hn
  · have := a.2 hn; omega
  · have := b.2 hn; omega

theorem good2_opt {r : Re} {k : Nat} (h : Good2 r k) : Good2 (.alt r .eps) (k + 1) := by
  intro X Y hsound F hF hFp Q hQ hQp
  have sr : Sound r X Y := fun x hx w hw y hy => hsound x hx w (.altL hw) y hy
  have a := (h X Y sr F hF (fun p hp => by
      obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hFp p hp
      rcases matches_alt_iff.mp hm with hm | hm
      · exact ⟨x, w1, w2, y, hx, hy, hm, hres⟩
      · have := matches_eps_iff.mp hm
        simp at this) Q hQ (fun q hq => by
      obtain ⟨x, d, w2, y, hx, hy, hm, hres⟩ := hQp q hq
      rcases matches_alt_iff.mp hm with hm | hm
      · exact ⟨x, d, w2, y, hx, hy, hm, hres⟩
      · have := matches_eps_iff.mp hm
        simp at this)).1
  exact ⟨by omega, fun _ => a⟩

/-- Star and plus: one more character, and both counts move to the operand. -/
theorem good2_embed {r R : Re} {k : Nat}
    (hsub : ∀ u w v, Matches (.star r) u → Matches r w → Matches (.star r) v → Matches R (u ++ w ++ v))
    (hdec : ∀ w1 d w2, Matches R (w1 ++ d :: w2) →
      ∃ u a b v, Matches (.star r) u ∧ Matches r (a ++ d :: b) ∧ Matches (.star r) v ∧ w1 = u ++ a ∧ w2 = b ++ v)
    (hr : Good2 r k) : Good2 R (k + 1) := by
  intro X Y hs F hF hFp Q hQ hQp
  let X' : Lang := fun z => ∃ x u, X x ∧ Matches (.star r) u ∧ z = x ++ u
  let Y' : Lang := fun z => ∃ v y, Matches (.star r) v ∧ Y y ∧ z = v ++ y
  have hs' : Sound r X' Y' := by
    intro z hz w hw z' hz'
    obtain ⟨x, u, hx, hu, rfl⟩ := hz
    obtain ⟨v, y, hv, hy, rfl⟩ := hz'
    have := hs x hx (u ++ w ++ v) (hsub u w v hu hw hv) y hy
    simpa [List.append_assoc] using this
  have a := (hr X' Y' hs' F hF (fun p hp => by
      obtain ⟨x, w1, w2, y, hx, hy, hm, hres⟩ := hFp p hp
      obtain ⟨u, a, b, v, hu, ha, hv, e1, e2⟩ := hdec w1 p.2 w2 hm
      refine ⟨x ++ u, a, b, v ++ y, ⟨x, u, hx, hu, rfl⟩, ⟨v, y, hv, hy, rfl⟩, ha, ?_⟩
      rw [e1] at hres
      simpa [List.append_assoc] using hres) Q hQ (fun q hq => by
      obtain ⟨x, d, w2, y, hx, hy, hm, hres⟩ := hQp q hq
      obtain ⟨u, a, b, v, hu, ha, hv, e1, e2⟩ := hdec [] d w2 hm
      have hua : u = [] ∧ a = [] := by simpa using e1.symm
      refine ⟨x ++ [], d, b, v ++ y, ⟨x, [], hx, .starNil, rfl⟩, ⟨v, y, hv, hy, rfl⟩, ?_, by simpa using hres⟩
      rw [hua.2] at ha
      simpa using ha)).1
  exact ⟨by omega, fun _ => a⟩

theorem good2_star {r : Re} {k : Nat} (hr : Good2 r k) : Good2 (.star r) (k + 1) :=
  good2_embed star_sub star_dec hr

theorem good2_plus {r : Re} {k : Nat} (hr : Good2 r k) : Good2 (.cat r (.star r)) (k + 1) :=
  good2_embed plus_sub plus_dec hr

/-! ## The parser consumes at least as many characters as its bound -/

theorem parseBracket_lt : ∀ (n : Nat) (acc cs : List Char) (S rest : List Char),
    cs.length ≤ n → parseBracket acc cs = some (S, rest) → rest.length < cs.length := by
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
      · cases h; simp
    · split at h
      · have := ih _ _ _ _ (by simp only [List.length_cons] at hl; omega) h
        simp only [List.length_cons]; omega
      · split at h
        · have := ih _ _ _ _ (by simp only [List.length_cons] at hl ⊢; omega) h
          simp only [List.length_cons] at this ⊢; omega
        · cases h
    · split at h
      · have := ih _ _ _ _ (by simp only [List.length_cons] at hl; omega) h
        simp only [List.length_cons]; omega
      · cases h
    · cases h

theorem good_mono {r : Re} {k k' : Nat} (h : Good r k) (hk : k ≤ k') : Good r k' :=
  fun X Y hs F hnd hF => Nat.le_trans (h X Y hs F hnd hF) hk

theorem wt_le (S : List Char) : wt S ≤ 2 := by unfold wt; split <;> omega

def Both (r : Re) (k : Nat) : Prop := Good r k ∧ Good2 r k

def Res (r : Re) (rest : List Char) (budget : Nat) : Prop :=
  ∃ k, Both r k ∧ k + rest.length ≤ budget

def Inv (n : Nat) : Prop :=
  (∀ cs r rest, pAlt n cs = some (r, rest) → Res r rest cs.length) ∧
  (∀ acc ka cs r rest, Both acc ka → pAltRest n acc cs = some (r, rest) → Res r rest (ka + cs.length)) ∧
  (∀ acc ka cs r rest, (∀ x, acc = some x → Both x ka) → pCat n acc cs = some (r, rest) →
    Res r rest (ka + cs.length)) ∧
  (∀ a ka cs r rest, Both a ka → pPost n a cs = some (r, rest) → Res r rest (ka + cs.length)) ∧
  (∀ cs r rest, pAtom n cs = some (r, rest) → Res r rest cs.length)

theorem both_mono {r : Re} {k k' : Nat} (h : Both r k) (hk : k ≤ k') : Both r k' :=
  ⟨good_mono h.1 hk, good2_mono h.2 hk⟩

theorem res_getD {acc : Option Re} {ka : Nat} (cs : List Char) (h : ∀ x, acc = some x → Both x ka) :
    Res (acc.getD .eps) cs (ka + cs.length) := by
  cases acc with
  | none => exact ⟨0, ⟨good_eps, good2_eps⟩, by omega⟩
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
        obtain ⟨k, g, l⟩ := iRest r1 k1 cs1 r rest g1 h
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
            obtain ⟨k, g, l⟩ := iRest (.alt acc r1) (ka + k1 + 1) cs1 r rest
              ⟨good_mono (good_alt hacc.1 g1.1) (by omega), good2_alt hacc.2 g1.2⟩ h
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
                    (by intro x hx; cases hx; exact both_mono g2 (by omega)) h
                  exact ⟨k, g, by omega⟩
                | some y =>
                  obtain ⟨k, g, l⟩ := iCat (some (.cat y p)) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx
                        exact ⟨good_cat (hacc y rfl).1 g2.1, good2_cat (hacc y rfl).2 g2.1 g2.2⟩) h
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
          obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
            ⟨good_mono (good_star ha.1) (by omega), good2_star ha.2⟩ h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
              ⟨good_mono (good_plus ha.1) (by omega), good2_plus ha.2⟩ h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
                ⟨good_mono (good_opt ha.1) (by omega), good2_opt ha.2⟩ h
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
              exact ⟨k, g, by simp only [List.length_cons] at l ⊢; omega⟩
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
              have := parseBracket_lt _ [] cs' S cs1 (Nat.le_refl _) hc
              have := wt_le S
              exact ⟨wt S, ⟨good_set S, good2_set S⟩, by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · simp at h
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨1, ⟨good_set _, good2_set _⟩, by simp only [List.length_cons]; omega⟩
            · simp at h

theorem parse_good {s : String} {r : Re} (h : parse s = some r) : ∃ k, Both r k ∧ k ≤ s.toList.length := by
  unfold parse at h
  split at h
  · rename_i r' heq
    cases h
    obtain ⟨k, g, l⟩ := (inv _).1 _ _ _ heq
    exact ⟨k, g, by simpa using l⟩
  · cases h

/-! ## All 70 pairs occur -/

instance (w : List Char) : Decidable (IsDiv7 w) := by unfold IsDiv7; infer_instance

def allPairs : List (Nat × Char) := (List.range 7).flatMap (fun a => digits.map (fun d => (a, d)))

def pre (p : Nat × Char) : List Char := [digits.getD p.1 '0']

def suf (p : Nat × Char) : List Char :=
  [digits.getD ((7 - (3 * ((3 * p.1 + digitVal p.2) % 7)) % 7) % 7) '0']

theorem allPairs_nodup : allPairs.Nodup := by decide

theorem allPairs_length : allPairs.length = 70 := by decide

theorem allPairs_wit : ∀ p ∈ allPairs, IsDiv7 (pre p ++ p.2 :: suf p) ∧ rs 0 (pre p) = p.1 := by decide

def allFirst : List Nat := List.range 7

def firstDigit (q : Nat) : Char := digits.getD q '0'

def firstSuf (q : Nat) : List Char := [digits.getD ((7 - (3 * q) % 7) % 7) '0']

theorem allFirst_wit : ∀ q ∈ allFirst, IsDiv7 (firstDigit q :: firstSuf q) ∧ rs 0 [firstDigit q] = q := by decide

theorem sound_top {r : Re} (h : ∀ w, Matches r w ↔ IsDiv7 w) : Sound r (fun z => z = []) (fun z => z = []) := by
  intro x hx w hw y hy
  subst hx; subst hy
  simpa using (h w).mp hw

theorem pairs_top {r : Re} (h : ∀ w, Matches r w ↔ IsDiv7 w) :
    ∀ p ∈ allPairs, InPairs r (fun z => z = []) (fun z => z = []) p := by
  intro p hp
  obtain ⟨hd, hr⟩ := allPairs_wit p hp
  exact ⟨[], pre p, suf p, [], rfl, rfl, (h _).mpr hd, by simpa using hr⟩

theorem good_lower {r : Re} {k : Nat} (hg : Good r k) (h : ∀ w, Matches r w ↔ IsDiv7 w) : 70 ≤ k := by
  have := hg _ _ (sound_top h) allPairs allPairs_nodup (pairs_top h)
  rw [allPairs_length] at this
  exact this

theorem good2_lower {r : Re} {k : Nat} (hg : Good2 r k) (h : ∀ w, Matches r w ↔ IsDiv7 w) : 76 ≤ k := by
  have := (hg _ _ (sound_top h) allPairs allPairs_nodup (pairs_top h) allFirst (by decide) (fun q hq => by
    obtain ⟨hd, hr⟩ := allFirst_wit q hq
    exact ⟨[], firstDigit q, firstSuf q, [], rfl, rfl, (h _).mpr hd, by simpa using hr⟩)).1
  rw [allPairs_length] at this
  have hl : allFirst.length = 7 := by decide
  omega

/-- Every pattern that `grep -x -E` matches exactly against the multiples of 7
has at least 76 characters. -/
theorem div7_lower (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 76 ≤ s.length := by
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
  obtain ⟨k, g, l⟩ := parse_good hp
  have := good2_lower g.2 hr
  have hl : s.toList.length = s.length := String.length_toList
  omega

end Div7
