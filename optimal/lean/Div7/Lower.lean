import Div7.Check

/-!
# A lower bound over *all* regexes of the model

`div7_lower`: every string `s` that `grep -x -E` (as modelled in `Model.lean`)
matches exactly against the multiples of 7 has at least 70 characters.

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

theorem good_star {r : Re} {k : Nat} (hr : Good r k) : Good (.star r) k := by
  refine good_of_embed (fun X Y hs => embed_star ?_ ?_ X Y hs) hr
  · intro u w v hu hw hv
    have := star_append hu rfl (star_append (star_single hw) rfl hv)
    simpa [List.append_assoc] using this
  · intro w1 d w2 hm
    exact star_split hm rfl w1 d w2 rfl

theorem good_plus {r : Re} {k : Nat} (hr : Good r k) : Good (.cat r (.star r)) k := by
  refine good_of_embed (fun X Y hs => embed_star ?_ ?_ X Y hs) hr
  · intro u w v hu hw hv
    cases hu with
    | starNil => simpa using Matches.cat hw hv
    | @starCons _ u1 u2 h1 h2 =>
      have h3 : Matches (.star r) (u2 ++ (w ++ v)) := star_append h2 rfl (star_append (star_single hw) rfl hv)
      have := Matches.cat h1 h3
      simpa [List.append_assoc] using this
  · intro w1 d w2 hm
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

def Res (r : Re) (rest : List Char) (budget : Nat) : Prop :=
  ∃ k, Good r k ∧ k + rest.length ≤ budget

def Inv (n : Nat) : Prop :=
  (∀ cs r rest, pAlt n cs = some (r, rest) → Res r rest cs.length) ∧
  (∀ acc ka cs r rest, Good acc ka → pAltRest n acc cs = some (r, rest) → Res r rest (ka + cs.length)) ∧
  (∀ acc ka cs r rest, (∀ x, acc = some x → Good x ka) → pCat n acc cs = some (r, rest) →
    Res r rest (ka + cs.length)) ∧
  (∀ a ka cs r rest, Good a ka → pPost n a cs = some (r, rest) → Res r rest (ka + cs.length)) ∧
  (∀ cs r rest, pAtom n cs = some (r, rest) → Res r rest cs.length)

theorem res_getD {acc : Option Re} {ka : Nat} (cs : List Char) (h : ∀ x, acc = some x → Good x ka) :
    Res (acc.getD .eps) cs (ka + cs.length) := by
  cases acc with
  | none => exact ⟨0, good_eps, by omega⟩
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
            obtain ⟨k, g, l⟩ := iRest (.alt acc r1) (ka + k1) cs1 r rest (good_alt hacc g1) h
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
                    (by intro x hx; cases hx; exact good_mono g2 (by omega)) h
                  exact ⟨k, g, by omega⟩
                | some y =>
                  obtain ⟨k, g, l⟩ := iCat (some (.cat y p)) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx; exact good_cat (hacc y rfl) g2) h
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
          obtain ⟨k, g, l⟩ := iPost _ ka _ r rest (good_star ha) h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨k, g, l⟩ := iPost _ ka _ r rest (good_plus ha) h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ ka _ r rest (good_opt ha) h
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
              exact ⟨wt S, good_set S, by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · simp at h
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨1, good_set _, by simp only [List.length_cons]; omega⟩
            · simp at h

theorem parse_good {s : String} {r : Re} (h : parse s = some r) : ∃ k, Good r k ∧ k ≤ s.toList.length := by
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

theorem good_lower {r : Re} {k : Nat} (hg : Good r k) (h : ∀ w, Matches r w ↔ IsDiv7 w) : 70 ≤ k := by
  have hs : Sound r (fun z => z = []) (fun z => z = []) := by
    intro x hx w hw y hy
    subst hx; subst hy
    simpa using (h w).mp hw
  have := hg _ _ hs allPairs allPairs_nodup (fun p hp => by
    obtain ⟨hd, hr⟩ := allPairs_wit p hp
    exact ⟨[], pre p, suf p, [], rfl, rfl, (h _).mpr hd, by simpa using hr⟩)
  rw [allPairs_length] at this
  exact this

/-- Every pattern that `grep -x -E` matches exactly against the multiples of 7
has at least 70 characters. -/
theorem div7_lower (s : String) (h : ∀ w, GrepX s w ↔ IsDiv7 w) : 70 ≤ s.length := by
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
  have := good_lower g hr
  have hl : s.toList.length = s.length := String.length_toList
  omega

end Div7
