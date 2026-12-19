import Div7.BinCheck
import Div7.Gen

/-!
# Correctness of a pattern for binary divisibility by `n ≤ 7`

The verified equivalence checker of `Check.lean` works for any target
automaton with start state 7, accepting state 0 and absorbing state 8.  Here
it is instantiated with the automaton for binary numerals modulo `n`.
-/

namespace BinGen

open Div7 (Re Matches)
open Bin3 (digitVal binVal DW fstep)

def bStep (n q : Nat) (c : Char) : Nat :=
  if q = 8 ∨ c ∉ Bin3.digits then 8 else (2 * (if q = 7 then 0 else q) + digitVal c) % n

theorem bStep_dead (n : Nat) (w : List Char) : w.foldl (bStep n) 8 = 8 := by
  induction w with
  | nil => rfl
  | cons c w ih =>
    rw [List.foldl_cons]
    have : bStep n 8 c = 8 := by simp [bStep]
    rw [this, ih]

theorem bin_sub_dec {a : Char} (h : a ∈ Bin3.digits) : a ∈ Div7.digits := by
  simp only [Bin3.digits, List.mem_cons, List.not_mem_nil, or_false] at h
  rcases h with rfl | rfl <;> simp [Div7.digits]

theorem bStep_nondigit (n q : Nat) (a : Char) (h : a ∉ Div7.digits) : bStep n q a = 8 := by
  have : a ∉ Bin3.digits := fun h' => h (bin_sub_dec h')
  simp [bStep, this]

theorem bStep_bad (n : Nat) (w : List Char) (q : Nat) (h : ∃ c ∈ w, c ∉ Bin3.digits) :
    w.foldl (bStep n) q = 8 := by
  induction w generalizing q with
  | nil => simp at h
  | cons c w ih =>
    rw [List.foldl_cons]
    by_cases hc : c ∈ Bin3.digits
    · apply ih
      obtain ⟨d, hd, hnd⟩ := h
      simp only [List.mem_cons] at hd
      rcases hd with rfl | hd
      · exact absurd hc hnd
      · exact ⟨d, hd, hnd⟩
    · have : bStep n q c = 8 := by simp [bStep, hc]
      rw [this, bStep_dead]

theorem bStep_digits {n : Nat} (hn : 0 < n) (hn7 : n ≤ 7) (w : List Char) (hw : DW w) :
    ∀ q, q < n → w.foldl (bStep n) q = rs n q w := by
  induction w with
  | nil => intro q hq; simp [rs, Nat.mod_eq_of_lt hq]
  | cons c w ih =>
    intro q hq
    have hc : c ∈ Bin3.digits := hw c (by simp)
    rw [List.foldl_cons]
    have h8 : q ≠ 8 := by omega
    have h7 : q ≠ 7 := by omega
    have ht : bStep n q c = fstep q c % n := by simp [bStep, hc, h8, h7, fstep]
    rw [ht, ih (fun d hd => hw d (by simp [hd])) _ (Nat.mod_lt _ hn)]
    show rs n (fstep q c % n) w = rs n (fstep q c) w
    unfold rs
    rw [← foldl_mod]

theorem bStep_spec {n : Nat} (hn : 0 < n) (hn7 : n ≤ 7) (w : List Char) :
    w.foldl (bStep n) 7 = 0 ↔ IsDivN n w := by
  unfold IsDivN
  by_cases hall : DW w
  · cases w with
    | nil => simp
    | cons c w =>
      have hc : c ∈ Bin3.digits := hall c (by simp)
      have hw : DW w := fun d hd => hall d (by simp [hd])
      rw [List.foldl_cons]
      have ht : bStep n 7 c = fstep 0 c % n := by simp [bStep, hc, fstep]
      rw [ht, bStep_digits hn hn7 w hw _ (Nat.mod_lt _ hn)]
      have e : rs n (fstep 0 c % n) w = binVal (c :: w) % n := by
        unfold rs
        rw [← foldl_mod]
        rfl
      rw [e]
      constructor
      · intro h; exact ⟨by simp, hall, h⟩
      · intro h; exact h.2.2
  · have : ∃ c ∈ w, c ∉ Bin3.digits := by
      false_or_by_contra
      rename_i h
      apply hall
      intro c hc
      false_or_by_contra
      exact h ⟨c, hc, ‹_›⟩
    rw [bStep_bad n w 7 this]
    simp [hall]

/-- A pattern whose certificate passes the check matches exactly the binary multiples of `n`. -/
theorem correct_of_check {n : Nat} (hn : 0 < n) (hn7 : n ≤ 7) {s : String} {r : Re}
    (hp : Bin3.parse s = some r) (hc : Div7.checkT (bStep n) r (Div7.genCertT (bStep n) r) = true)
    (w : List Char) : Bin3.GrepX s w ↔ IsDivN n w := by
  unfold Bin3.GrepX
  rw [hp]
  simp only [Option.some.injEq, exists_eq_left']
  rw [Div7.checkT_sound (bStep n) (bStep_dead n) (bStep_nondigit n) r _ hc w]
  exact bStep_spec hn hn7 w

end BinGen
