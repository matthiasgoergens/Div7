import Div7.BinCorrect

/-!
# `(0|1(10)*(0|11)(01*0(01)*(1|00))*1)+` is a shortest pattern for binary multiples of 5

* `lower`: every pattern that `grep -x -E` matches exactly against the binary
  multiples of 5 has at least 36 characters (`BinGen.lower`, with a table
  built from 20 test words and checked by `native_decide`).
* `correct`: the 36-character pattern is such a pattern (the verified
  equivalence checker of `Check.lean`).

The test words were found by the counterexample-guided search `cegar.py`.
-/

namespace Bin5

open BinGen

def tests : List (List Char) := [
  ['0'],
  ['0', '0'],
  ['1', '0', '1'],
  ['0', '1', '0', '1'],
  ['1', '0', '1', '0'],
  ['1', '1', '1', '1'],
  ['1', '1', '0', '0', '1'],
  ['1', '0', '0', '0', '1', '1'],
  ['1', '1', '0', '1', '1', '1'],
  ['1', '0', '0', '0', '0', '0', '1'],
  ['1', '0', '0', '1', '0', '1', '1'],
  ['1', '1', '0', '1', '0', '0', '1'],
  ['1', '1', '1', '0', '0', '1', '1'],
  ['1', '0', '0', '0', '0', '1', '1', '1'],
  ['1', '0', '0', '1', '0', '0', '0', '1'],
  ['1', '1', '1', '0', '0', '0', '0', '1'],
  ['1', '1', '0', '0', '0', '0', '1', '1'],
  ['1', '1', '0', '1', '0', '1', '1', '1'],
  ['1', '0', '0', '0', '0', '1', '0', '0', '1'],
  ['1', '0', '0', '0', '1', '0', '0', '1', '1']]

def cfg : Cfg := build 5 35 tests

theorem cfg_check : check cfg = true := by native_decide

theorem cfg_n : cfg.n = 5 := rfl

theorem cfg_K : cfg.K = 35 := rfl

/-- Every pattern for the binary multiples of 5 has at least 36 characters. -/
theorem lower (s : String) (h : ∀ w, Bin3.GrepX s w ↔ IsDivN 5 w) : 36 ≤ s.length := by
  have := lower_of_check cfg_check s (by rw [cfg_n]; exact h)
  rw [cfg_K] at this
  exact this

def best : String := "(0|1(10)*(0|11)(01*0(01)*(1|00))*1)+"

theorem best_length : best.length = 36 := by native_decide

theorem best_parses : (Bin3.parse best).isSome = true := by native_decide

theorem best_check :
    Div7.checkT (bStep 5) ((Bin3.parse best).getD .eps) (Div7.genCertT (bStep 5) ((Bin3.parse best).getD .eps)) = true := by
  native_decide

/-- The pattern matches exactly the binary multiples of 5. -/
theorem correct (w : List Char) : Bin3.GrepX best w ↔ IsDivN 5 w := by
  obtain ⟨r, hr⟩ := Option.isSome_iff_exists.mp best_parses
  have hc := best_check
  rw [hr] at hc
  simp only [Option.getD_some] at hc
  exact correct_of_check (by decide) (by decide) hr hc w

/-- The pattern is correct, and no correct pattern is shorter. -/
theorem optimal :
    (∀ w, Bin3.GrepX best w ↔ IsDivN 5 w) ∧
    ∀ s : String, (∀ w, Bin3.GrepX s w ↔ IsDivN 5 w) → best.length ≤ s.length := by
  refine ⟨correct, ?_⟩
  intro s h
  rw [best_length]
  exact lower s h

end Bin5
