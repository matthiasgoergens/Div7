import Div7.BinCorrect

/-!
# An 80-character pattern for binary multiples of 7

`correct`: the pattern below, which state elimination finds, matches exactly
the binary numerals divisible by 7 (the verified equivalence checker of
`Check.lean`).  Whether 80 characters are optimal is open; see
`LOWER_BOUNDS.md` for the bounds that the search gives.
-/

namespace Bin7

open BinGen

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
