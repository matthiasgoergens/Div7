import Div7.BinCorrect

/-!
# An 80-character pattern for binary multiples of 7

* `correct`: the pattern below, which state elimination finds, matches exactly
  the binary numerals divisible by 7 (the verified equivalence checker of
  `Check.lean`).
* `lower`: every such pattern has at least 50 characters (`BinGen.lower`, with
  a table built from 18 test words and checked by `native_decide`).

Whether 80 characters are optimal is open; see `LOWER_BOUNDS.md` for the
stronger bounds that the unverified search gives.
-/

namespace Bin7

open BinGen

/-- Test words for the lower bound, found by the counterexample-guided search `cegar.py`. -/
def tests : List (List Char) := [
  ['0'],
  ['0', '0'],
  ['0', '0', '0'],
  ['1', '1', '1'],
  ['0', '0', '0', '0'],
  ['0', '1', '1', '1'],
  ['1', '1', '1', '0'],
  ['1', '0', '1', '0', '1'],
  ['1', '0', '0', '0', '1', '1'],
  ['1', '1', '0', '0', '0', '1'],
  ['1', '0', '0', '1', '1', '0', '1'],
  ['1', '0', '1', '1', '0', '1', '1'],
  ['1', '1', '0', '1', '0', '0', '1'],
  ['1', '0', '0', '0', '0', '1', '0', '1'],
  ['1', '0', '0', '1', '0', '0', '1', '1'],
  ['1', '0', '1', '0', '0', '0', '0', '1'],
  ['1', '0', '1', '1', '1', '1', '0', '1'],
  ['1', '1', '0', '0', '1', '0', '1', '1']]

def cfg : Cfg := build 7 49 tests

theorem cfg_check : check cfg = true := by native_decide

theorem cfg_n : cfg.n = 7 := rfl

theorem cfg_K : cfg.K = 49 := rfl

/-- Every pattern for the binary multiples of 7 has at least 50 characters. -/
theorem lower (s : String) (h : ∀ w, Bin3.GrepX s w ↔ IsDivN 7 w) : 50 ≤ s.length := by
  have := lower_of_check cfg_check s (by rw [cfg_n]; exact h)
  rw [cfg_K] at this
  exact this

def best : String :=
  "(0|1(1|0((0|11)(1|00))*(10|(0|11)01))(01*0(0|1((1|00)(0|11))*(01|(1|00)10)))*1)+"

theorem best_length : best.length = 80 := by native_decide

theorem best_parses : (Bin3.parse best).isSome = true := by native_decide

theorem best_check :
    Div7.checkT (bStep 7) ((Bin3.parse best).getD .eps) (Div7.genCertT (bStep 7) ((Bin3.parse best).getD .eps)) = true := by
  native_decide

/-- The pattern matches exactly the binary multiples of 7. -/
theorem correct (w : List Char) : Bin3.GrepX best w ↔ IsDivN 7 w := by
  obtain ⟨r, hr⟩ := Option.isSome_iff_exists.mp best_parses
  have hc := best_check
  rw [hr] at hc
  simp only [Option.getD_some] at hc
  exact correct_of_check (by decide) (by decide) hr hc w

end Bin7
