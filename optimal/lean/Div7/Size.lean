import Div7.Lower

/-!
# Size of a pattern: the number of its atoms

`Sz r k`: the atoms of `r` (literal digits and bracket expressions of digits)
and its `*`, `+`, `|` and `?` have total weight at most `k`, where a bracket with two or
more digits weighs 2 and `x+` counts the atoms of `x` once even though the
parser expands it to `x x*`.  `parse_sz`: a pattern has at least as many characters as that weight.
-/

namespace Div7

inductive Sz : Re → Nat → Prop
  | eps : Sz .eps 0
  | set (S : List Char) : (∀ c ∈ S, c ∈ digits) → Sz (.set S) (wt S)
  | cat {r s : Re} {a b : Nat} : Sz r a → Sz s b → Sz (.cat r s) (a + b)
  | alt {r s : Re} {a b : Nat} : Sz r a → Sz s b → Sz (.alt r s) (a + b + 1)
  | star {r : Re} {a : Nat} : Sz r a → Sz (.star r) (a + 1)
  | plus {r : Re} {a : Nat} : Sz r a → Sz (.cat r (.star r)) (a + 1)
  | mono {r : Re} {a b : Nat} : Sz r a → a ≤ b → Sz r b

theorem star_nil_of {r : Re} (h : ∀ w, Matches r w → w = []) :
    ∀ {x : Re} {w : List Char}, Matches x w → x = .star r → w = [] := by
  intro x w hm
  induction hm with
  | set _ => intro hx; cases hx
  | eps => intro hx; cases hx
  | cat _ _ _ _ => intro hx; cases hx
  | altL _ _ => intro hx; cases hx
  | altR _ _ => intro hx; cases hx
  | starNil => intro _; rfl
  | @starCons r' u v h1 _ _ ih2 =>
    intro hx
    cases hx
    rw [h u h1, ih2 rfl]
    rfl

/-- An expression without atoms matches at most the empty word. -/
theorem sz_zero : ∀ {r : Re} {k : Nat}, Sz r k → k = 0 → ∀ w, Matches r w → w = [] := by
  intro r k h
  induction h with
  | eps => intro _ w hw; cases hw; rfl
  | set S _ => intro h; unfold wt at h; split at h <;> omega
  | cat _ _ ih1 ih2 =>
    intro hk w hw
    obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
    rw [ih1 (by omega) u hu, ih2 (by omega) v hv]
    rfl
  | alt _ _ _ _ => intro hk; omega
  | star _ _ => intro hk; omega
  | plus _ _ => intro hk; omega
  | mono _ hle ih => intro hk; exact ih (by omega)

/-! ## The parser consumes at least one character per atom -/

theorem parseBracket_digits : ∀ (n : Nat) (acc cs : List Char) (S rest : List Char),
    cs.length ≤ n → (∀ c ∈ acc, c ∈ digits) → parseBracket acc cs = some (S, rest) →
    ∀ c ∈ S, c ∈ digits := by
  intro n
  induction n with
  | zero =>
    intro acc cs S rest hl _ h
    cases cs with
    | nil => simp [parseBracket] at h
    | cons c cs => simp at hl
  | succ n ih =>
    intro acc cs S rest hl hacc h
    unfold parseBracket at h
    split at h
    · split at h
      · cases h
      · cases h; exact hacc
    · split at h
      · rename_i hc
        refine ih _ _ _ _ (by simp only [List.length_cons] at hl; omega) ?_ h
        intro c hcm
        rcases List.mem_append.mp hcm with hcm | hcm
        · exact hacc c hcm
        · exact (List.mem_filter.mp hcm).1
      · split at h
        · rename_i hc
          refine ih _ _ _ _ (by simp only [List.length_cons] at hl ⊢; omega) ?_ h
          intro c hcm
          rcases List.mem_append.mp hcm with hcm | hcm
          · exact hacc c hcm
          · rw [List.mem_singleton.mp hcm]; exact hc
        · cases h
    · split at h
      · rename_i hc
        refine ih _ _ _ _ (by simp only [List.length_cons] at hl; omega) ?_ h
        intro c hcm
        rcases List.mem_append.mp hcm with hcm | hcm
        · exact hacc c hcm
        · rw [List.mem_singleton.mp hcm]; exact hc
      · cases h
    · cases h

def ResS (r : Re) (rest : List Char) (budget : Nat) : Prop :=
  ∃ k, Sz r k ∧ k + rest.length ≤ budget

def InvS (n : Nat) : Prop :=
  (∀ cs r rest, pAlt n cs = some (r, rest) → ResS r rest cs.length) ∧
  (∀ acc ka cs r rest, Sz acc ka → pAltRest n acc cs = some (r, rest) → ResS r rest (ka + cs.length)) ∧
  (∀ acc ka cs r rest, (∀ x, acc = some x → Sz x ka) → pCat n acc cs = some (r, rest) →
    ResS r rest (ka + cs.length)) ∧
  (∀ a ka cs r rest, Sz a ka → pPost n a cs = some (r, rest) → ResS r rest (ka + cs.length)) ∧
  (∀ cs r rest, pAtom n cs = some (r, rest) → ResS r rest cs.length)

theorem resS_getD {acc : Option Re} {ka : Nat} (cs : List Char) (h : ∀ x, acc = some x → Sz x ka) :
    ResS (acc.getD .eps) cs (ka + cs.length) := by
  cases acc with
  | none => exact ⟨0, Sz.eps, by omega⟩
  | some x => exact ⟨ka, h x rfl, by omega⟩

theorem invS : ∀ n, InvS n := by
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
              (Sz.alt hacc g1) h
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
        exact resS_getD _ hacc
      | cons c cs' =>
        by_cases hbar : c = '|'
        · subst hbar
          simp [pCat] at h
          obtain ⟨rfl, rfl⟩ := h
          exact resS_getD _ hacc
        · by_cases hpar : c = ')'
          · subst hpar
            simp [pCat] at h
            obtain ⟨rfl, rfl⟩ := h
            exact resS_getD _ hacc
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
                    (by intro x hx; cases hx; exact Sz.mono g2 (by omega)) h
                  exact ⟨k, g, by omega⟩
                | some y =>
                  obtain ⟨k, g, l⟩ := iCat (some (.cat y p)) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx
                        exact Sz.cat (hacc y rfl) g2) h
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
            (Sz.star ha) h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
              (Sz.plus ha) h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
                (Sz.alt ha Sz.eps) h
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
              exact ⟨wt S, Sz.set S (parseBracket_digits _ [] cs' S cs1 (Nat.le_refl _) (by simp) hc), by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · rename_i hcd
              simp at h
              obtain ⟨rfl, rfl⟩ := h
              have hw : wt [c] = 1 := by simp [wt]
              exact ⟨wt [c], Sz.set [c] (by simpa using hcd), by simp only [List.length_cons]; omega⟩
            · simp at h

theorem parse_sz {s : String} {r : Re} (h : parse s = some r) : ∃ k, Sz r k ∧ k ≤ s.length := by
  unfold parse at h
  split at h
  · rename_i r' heq
    cases h
    obtain ⟨k, g, l⟩ := (invS _).1 _ _ _ heq
    have hl : s.toList.length = s.length := String.length_toList
    exact ⟨k, g, by simp at l; omega⟩
  · cases h

/-! ## The same weight with the parentheses around the body of a star

`SzF t r k`: as `Sz`, and a `*`, `+` or `?` behind something that is not a single
character, a bracket, a group or another starred part costs the two parentheses of the
group as well.  The flag `t` says that `r` can take such an operator as it stands. -/

inductive SzF : Bool → Re → Nat → Prop
  | eps {t : Bool} : SzF t .eps 0
  | set {t : Bool} (S : List Char) : (∀ c ∈ S, c ∈ digits) → SzF t (.set S) (wt S)
  | cat {t1 t2 : Bool} {r s : Re} {a b : Nat} : SzF t1 r a → SzF t2 s b → SzF false (.cat r s) (a + b)
  | alt {t1 t2 : Bool} {r s : Re} {a b : Nat} : SzF t1 r a → SzF t2 s b →
      SzF false (.alt r s) (a + b + 1)
  | opt {r : Re} {a : Nat} : SzF true r a → SzF true (.alt r .eps) (a + 1)
  | star {r : Re} {a : Nat} : SzF true r a → SzF true (.star r) (a + 1)
  | plus {r : Re} {a : Nat} : SzF true r a → SzF true (.cat r (.star r)) (a + 1)
  | par {r : Re} {a : Nat} : SzF false r a → SzF true r (a + 2)
  | weak {r : Re} {a : Nat} : SzF true r a → SzF false r a
  | mono {t : Bool} {r : Re} {a b : Nat} : SzF t r a → a ≤ b → SzF t r b

def ResF (t : Bool) (r : Re) (rest : List Char) (budget : Nat) : Prop :=
  ∃ k, SzF t r k ∧ k + rest.length ≤ budget

def InvF (n : Nat) : Prop :=
  (∀ cs r rest, pAlt n cs = some (r, rest) → ResF false r rest cs.length) ∧
  (∀ acc ka cs r rest, SzF false acc ka → pAltRest n acc cs = some (r, rest) →
    ResF false r rest (ka + cs.length)) ∧
  (∀ acc ka cs r rest, (∀ x, acc = some x → SzF false x ka) → pCat n acc cs = some (r, rest) →
    ResF false r rest (ka + cs.length)) ∧
  (∀ a ka cs r rest, SzF true a ka → pPost n a cs = some (r, rest) →
    ResF true r rest (ka + cs.length)) ∧
  (∀ cs r rest, pAtom n cs = some (r, rest) → ResF true r rest cs.length)

theorem resF_getD {acc : Option Re} {ka : Nat} (cs : List Char)
    (h : ∀ x, acc = some x → SzF false x ka) : ResF false (acc.getD .eps) cs (ka + cs.length) := by
  cases acc with
  | none => exact ⟨0, SzF.eps, by omega⟩
  | some x => exact ⟨ka, h x rfl, by omega⟩

theorem invF : ∀ n, InvF n := by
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
              (SzF.alt hacc g1) h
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
        exact resF_getD _ hacc
      | cons c cs' =>
        by_cases hbar : c = '|'
        · subst hbar
          simp [pCat] at h
          obtain ⟨rfl, rfl⟩ := h
          exact resF_getD _ hacc
        · by_cases hpar : c = ')'
          · subst hpar
            simp [pCat] at h
            obtain ⟨rfl, rfl⟩ := h
            exact resF_getD _ hacc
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
                    (by intro x hx; cases hx; exact SzF.weak (SzF.mono g2 (by omega))) h
                  exact ⟨k, g, by omega⟩
                | some y =>
                  obtain ⟨k, g, l⟩ := iCat (some (.cat y p)) (ka + k2) cs2 r rest
                    (by intro x hx; cases hx
                        exact SzF.cat (hacc y rfl) g2) h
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
            (SzF.star ha) h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
              (SzF.plus ha) h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
                (SzF.opt ha) h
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
              exact ⟨k + 2, SzF.par g, by simp only [List.length_cons] at l ⊢; omega⟩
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
              exact ⟨wt S, SzF.set S (parseBracket_digits _ [] cs' S cs1 (Nat.le_refl _) (by simp) hc), by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · rename_i hcd
              simp at h
              obtain ⟨rfl, rfl⟩ := h
              have hw : wt [c] = 1 := by simp [wt]
              exact ⟨wt [c], SzF.set [c] (by simpa using hcd), by simp only [List.length_cons]; omega⟩
            · simp at h

theorem parse_szf {s : String} {r : Re} (h : parse s = some r) : ∃ k, SzF false r k ∧ k ≤ s.length := by
  unfold parse at h
  split at h
  · rename_i r' heq
    cases h
    obtain ⟨k, g, l⟩ := (invF _).1 _ _ _ heq
    have hl : s.toList.length = s.length := String.length_toList
    exact ⟨k, g, by simp at l; omega⟩
  · cases h

end Div7
