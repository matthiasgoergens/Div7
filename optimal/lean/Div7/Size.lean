import Div7.Lower

/-!
# Size of a pattern: the number of its atoms

`Sz r k`: the expression `r` can be written with at most `k` atoms (literal
digits or bracket expressions), where `x+` counts the atoms of `x` once even
though the parser expands it to `x x*`.  `parse_sz`: a pattern has at least as
many characters as atoms.
-/

namespace Div7

inductive Sz : Re → Nat → Prop
  | eps : Sz .eps 0
  | set (S : List Char) : Sz (.set S) 1
  | cat {r s : Re} {a b : Nat} : Sz r a → Sz s b → Sz (.cat r s) (a + b)
  | alt {r s : Re} {a b : Nat} : Sz r a → Sz s b → Sz (.alt r s) (a + b)
  | star {r : Re} {a : Nat} : Sz r a → Sz (.star r) a
  | plus {r : Re} {a : Nat} : Sz r a → Sz (.cat r (.star r)) a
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
  | set S => intro h; cases h
  | cat _ _ ih1 ih2 =>
    intro hk w hw
    obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
    rw [ih1 (by omega) u hu, ih2 (by omega) v hv]
    rfl
  | alt _ _ ih1 ih2 =>
    intro hk w hw
    rcases matches_alt_iff.mp hw with hw | hw
    · exact ih1 (by omega) w hw
    · exact ih2 (by omega) w hw
  | star _ ih => intro hk w hw; exact star_nil_of (ih hk) hw rfl
  | plus _ ih =>
    intro hk w hw
    obtain ⟨u, v, rfl, hu, hv⟩ := matches_cat_iff.mp hw
    rw [ih hk u hu, star_nil_of (ih hk) hv rfl]
    rfl
  | mono _ hle ih => intro hk; exact ih (by omega)

/-! ## The parser consumes at least one character per atom -/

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
              (Sz.mono (Sz.alt hacc g1) (by omega)) h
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
            (Sz.mono (Sz.star ha) (by omega)) h
          exact ⟨k, g, by simp only [List.length_cons]; omega⟩
        · by_cases h2 : c = '+'
          · subst h2
            simp only [pPost] at h
            obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
              (Sz.mono (Sz.plus ha) (by omega)) h
            exact ⟨k, g, by simp only [List.length_cons]; omega⟩
          · by_cases h3 : c = '?'
            · subst h3
              simp only [pPost] at h
              obtain ⟨k, g, l⟩ := iPost _ (ka + 1) _ r rest
                (Sz.mono (Sz.alt ha Sz.eps) (by omega)) h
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
              exact ⟨1, Sz.set S, by simp only [List.length_cons]; omega⟩
          · rw [pAtom_lit n c cs' h1 h2] at h
            split at h
            · simp at h
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨1, Sz.set _, by simp only [List.length_cons]; omega⟩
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

end Div7
