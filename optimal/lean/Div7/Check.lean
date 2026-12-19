import Div7.Model

/-!
# A verified decision procedure: `Matches r w ↔ IsDiv7 w` for all `w`

The regex is stored as a hash-consed DAG (`Array Node`, children before
parents); `toRe` reads it back as a tree, and the checker confirms
`toRe G root = r`.  States of the subset automaton are finite sets of stacks of
node indices (Antimirov partial derivatives).  An untrusted certificate lists
the reachable (state, target-DFA-state) pairs and their successors; `check`
verifies that it is closed and consistent, and `check_sound` turns that into
the language equality.
-/

namespace Div7

/-! ## Basic facts about `Matches` -/

theorem matches_set_iff {S w} : Matches (.set S) w ↔ ∃ c, w = [c] ∧ c ∈ S := by
  constructor
  · intro h; cases h; exact ⟨_, rfl, ‹_›⟩
  · rintro ⟨c, rfl, h⟩; exact .set h

theorem matches_eps_iff {w} : Matches .eps w ↔ w = [] := by
  constructor
  · intro h; cases h; rfl
  · rintro rfl; exact .eps

theorem matches_cat_iff {r s w} : Matches (.cat r s) w ↔ ∃ u v, w = u ++ v ∧ Matches r u ∧ Matches s v := by
  constructor
  · intro h; cases h; exact ⟨_, _, rfl, ‹_›, ‹_›⟩
  · rintro ⟨u, v, rfl, h1, h2⟩; exact .cat h1 h2

theorem matches_alt_iff {r s w} : Matches (.alt r s) w ↔ Matches r w ∨ Matches s w := by
  constructor
  · intro h; cases h
    · exact .inl ‹_›
    · exact .inr ‹_›
  · rintro (h | h)
    · exact .altL h
    · exact .altR h

theorem star_cons_inv {r : Re} : ∀ {x : Re} {w' : List Char}, Matches x w' →
    ∀ {a : Char} {w : List Char}, x = .star r → w' = a :: w →
    ∃ u v, w = u ++ v ∧ Matches r (a :: u) ∧ Matches (.star r) v := by
  intro x w' h
  induction h with
  | set _ => intro _ _ hx; cases hx
  | eps => intro _ _ hx; cases hx
  | cat _ _ _ _ => intro _ _ hx; cases hx
  | altL _ _ => intro _ _ hx; cases hx
  | altR _ _ => intro _ _ hx; cases hx
  | starNil => intro _ _ _ hw; cases hw
  | @starCons r' u v h1 h2 _ ih2 =>
    intro a w hx hw
    cases hx
    cases u with
    | nil => exact ih2 rfl (by simpa using hw)
    | cons b u' =>
      simp only [List.cons_append, List.cons.injEq] at hw
      obtain ⟨rfl, rfl⟩ := hw
      exact ⟨u', v, rfl, h1, h2⟩

theorem matches_star_cons_iff {r a w} :
    Matches (.star r) (a :: w) ↔ ∃ u v, w = u ++ v ∧ Matches r (a :: u) ∧ Matches (.star r) v := by
  constructor
  · intro h; exact star_cons_inv h rfl rfl
  · rintro ⟨u, v, rfl, h1, h2⟩
    have := Matches.starCons h1 h2
    simpa using this

def nullable : Re → Bool
  | .set _ => false
  | .eps => true
  | .cat r s => nullable r && nullable s
  | .alt r s => nullable r || nullable s
  | .star _ => true

theorem nullable_iff (r : Re) : nullable r = true ↔ Matches r [] := by
  induction r with
  | set S => simp [nullable, matches_set_iff]
  | eps => simp [nullable, matches_eps_iff]
  | cat r s ihr ihs =>
    simp only [nullable, Bool.and_eq_true, ihr, ihs, matches_cat_iff]
    constructor
    · rintro ⟨h1, h2⟩; exact ⟨[], [], rfl, h1, h2⟩
    · rintro ⟨u, v, h, h1, h2⟩
      have hu : u = [] := (List.append_eq_nil_iff.mp h.symm).1
      have hv : v = [] := (List.append_eq_nil_iff.mp h.symm).2
      subst hu; subst hv; exact ⟨h1, h2⟩
  | alt r s ihr ihs => simp [nullable, ihr, ihs, matches_alt_iff]
  | star r => simp only [nullable, true_iff]; exact .starNil

/-! ## Sequences (stacks) of regexes -/

def MatchesSeq : List Re → List Char → Prop
  | [], w => w = []
  | r :: k, w => ∃ u v, w = u ++ v ∧ Matches r u ∧ MatchesSeq k v

theorem seq_append (st k : List Re) (w : List Char) :
    MatchesSeq (st ++ k) w ↔ ∃ u v, w = u ++ v ∧ MatchesSeq st u ∧ MatchesSeq k v := by
  induction st generalizing w with
  | nil =>
    simp only [List.nil_append, MatchesSeq]
    constructor
    · intro h; exact ⟨[], w, rfl, rfl, h⟩
    · rintro ⟨u, v, rfl, rfl, h⟩; simpa using h
  | cons r st ih =>
    simp only [List.cons_append, MatchesSeq]
    constructor
    · rintro ⟨u, v, rfl, h1, h2⟩
      obtain ⟨v1, v2, rfl, h3, h4⟩ := (ih v).mp h2
      exact ⟨u ++ v1, v2, by simp, ⟨u, v1, rfl, h1, h3⟩, h4⟩
    · rintro ⟨u, v, rfl, ⟨u1, u2, rfl, h1, h2⟩, h3⟩
      exact ⟨u1, u2 ++ v, by simp, h1, (ih _).mpr ⟨u2, v, rfl, h2, h3⟩⟩

theorem seq_single (r : Re) (w : List Char) : MatchesSeq [r] w ↔ Matches r w := by
  simp only [MatchesSeq]
  constructor
  · rintro ⟨u, v, rfl, h, rfl⟩; simpa using h
  · intro h; exact ⟨w, [], by simp, h, rfl⟩

theorem seq_nil_iff (st : List Re) : MatchesSeq st [] ↔ ∀ r ∈ st, nullable r = true := by
  induction st with
  | nil => simp [MatchesSeq]
  | cons r st ih =>
    simp only [MatchesSeq, List.mem_cons, forall_eq_or_imp]
    constructor
    · rintro ⟨u, v, h, h1, h2⟩
      have hu : u = [] := (List.append_eq_nil_iff.mp h.symm).1
      have hv : v = [] := (List.append_eq_nil_iff.mp h.symm).2
      subst hu; subst hv
      exact ⟨(nullable_iff r).mpr h1, ih.mp h2⟩
    · rintro ⟨h1, h2⟩
      exact ⟨[], [], rfl, (nullable_iff r).mp h1, ih.mpr h2⟩

/-! ## The regex as a DAG of nodes -/

inductive Node where
  | set  : List Char → Node
  | eps  : Node
  | cat  : Nat → Nat → Node
  | alt  : Nat → Nat → Node
  | star : Nat → Node
  deriving Repr, Inhabited, DecidableEq, Hashable

section Graph
variable (G : Array Node)

def toRe (i : Nat) : Re :=
  match G[i]? with
  | some (.set S) => .set S
  | some .eps => .eps
  | some (.cat x y) => if h : x < i ∧ y < i then .cat (toRe x) (toRe y) else .eps
  | some (.alt x y) => if h : x < i ∧ y < i then .alt (toRe x) (toRe y) else .eps
  | some (.star x) => if h : x < i then .star (toRe x) else .eps
  | none => .eps
termination_by i

/-- Local nullability, given the claimed nullability `nul` of the children. -/
def localNul (nul : Array Bool) (i : Nat) : Bool :=
  match G[i]? with
  | some (.set _) => false
  | some .eps => true
  | some (.cat x y) => if x < i ∧ y < i then nul.getD x false && nul.getD y false else true
  | some (.alt x y) => if x < i ∧ y < i then nul.getD x false || nul.getD y false else true
  | some (.star _) => true
  | none => true

def pdIdx (nul : Array Bool) (a : Char) (i : Nat) : List (List Nat) :=
  match G[i]? with
  | some (.set S) => if a ∈ S then [[]] else []
  | some .eps => []
  | some (.cat x y) =>
      if h : x < i ∧ y < i then
        (pdIdx nul a x).map (· ++ [y]) ++ (if nul.getD x false then pdIdx nul a y else [])
      else []
  | some (.alt x y) => if h : x < i ∧ y < i then pdIdx nul a x ++ pdIdx nul a y else []
  | some (.star x) => if h : x < i then (pdIdx nul a x).map (· ++ [i]) else []
  | none => []
termination_by i

def pdSeqIdx (nul : Array Bool) (a : Char) : List Nat → List (List Nat)
  | [] => []
  | i :: k => (pdIdx G nul a i).map (· ++ k) ++ (if nul.getD i false then pdSeqIdx nul a k else [])

end Graph

/-- Lexicographic `≤` on stacks, used only to put sets in a canonical order. -/
def lexLe : List Nat → List Nat → Bool
  | [], _ => true
  | _ :: _, [] => false
  | a :: as, b :: bs => a < b || (a == b && lexLe as bs)

def dedupSorted : List (List Nat) → List (List Nat)
  | [] => []
  | [x] => [x]
  | x :: y :: l => if x = y then dedupSorted (y :: l) else x :: dedupSorted (y :: l)

theorem mem_dedupSorted (l : List (List Nat)) (s : List Nat) : s ∈ dedupSorted l ↔ s ∈ l := by
  induction l with
  | nil => simp [dedupSorted]
  | cons x l ih =>
    cases l with
    | nil => simp [dedupSorted]
    | cons y l =>
      simp only [dedupSorted]
      split
      · rename_i h; subst h; rw [ih]; simp
      · simp only [List.mem_cons, ih] at *

def canon (l : List (List Nat)) : List (List Nat) := dedupSorted (l.mergeSort lexLe)

theorem mem_canon (l : List (List Nat)) (s : List Nat) : s ∈ canon l ↔ s ∈ l := by
  unfold canon
  rw [mem_dedupSorted]
  exact (List.mergeSort_perm l lexLe).mem_iff

def stepIdx (G : Array Node) (nul : Array Bool) (a : Char) (X : List (List Nat)) : List (List Nat) :=
  canon (X.flatMap (pdSeqIdx G nul a))

/-! ## The target automaton: 7 = nothing read yet, 0..6 = value mod 7, 8 = dead -/

def tStep (q : Nat) (c : Char) : Nat :=
  if q = 8 ∨ c ∉ digits then 8 else (10 * (if q = 7 then 0 else q) + digitVal c) % 7

def run (q : Nat) (w : List Char) : Nat := w.foldl tStep q

/-! ## The certificate check -/

structure Cert where
  G : Array Node
  root : Nat
  nul : Array Bool
  states : Array (List (List Nat) × Nat)
  succ : Array (Array Nat)

def digitOnly (G : Array Node) : Bool :=
  G.all fun n => match n with
    | .set S => S.all (· ∈ digits)
    | _ => true

def stateOkT (ts : Nat → Char → Nat) (c : Cert) (i : Nat) : Bool :=
  match c.states[i]?, c.succ[i]? with
  | some (X, q), some sc =>
      decide (q < 9) &&
      X.all (fun st => st.all (· < c.G.size)) &&
      (X.any (fun st => st.all (fun j => c.nul.getD j false)) == (q == 0)) &&
      (List.range 10).all fun d =>
        match sc[d]? with
        | some j => c.states[j]? == some (stepIdx c.G c.nul (digits.getD d ' ') X, ts q (digits.getD d ' '))
        | none => false
  | _, _ => false

def checkT (ts : Nat → Char → Nat) (r : Re) (c : Cert) : Bool :=
  decide (c.root < c.G.size) &&
  (toRe c.G c.root == r) &&
  (c.nul.size == c.G.size) &&
  (List.range c.G.size).all (fun i => c.nul.getD i false == localNul c.G c.nul i) &&
  digitOnly c.G &&
  (c.states[0]? == some ([[c.root]], 7)) &&
  (List.range c.states.size).all (stateOkT ts c)

/-- The check against the decimal mod-7 automaton. -/
def check (r : Re) (c : Cert) : Bool := checkT tStep r c

/-! ## Soundness -/

section Sound
variable {G : Array Node} {nul : Array Bool}

theorem toRe_eq (i : Nat) : toRe G i =
    match G[i]? with
    | some (.set S) => .set S
    | some .eps => .eps
    | some (.cat x y) => if x < i ∧ y < i then .cat (toRe G x) (toRe G y) else .eps
    | some (.alt x y) => if x < i ∧ y < i then .alt (toRe G x) (toRe G y) else .eps
    | some (.star x) => if x < i then .star (toRe G x) else .eps
    | none => .eps := by
  rw [toRe]
  split <;> simp

theorem pdIdx_eq (a : Char) (i : Nat) : pdIdx G nul a i =
    match G[i]? with
    | some (.set S) => if a ∈ S then [[]] else []
    | some .eps => []
    | some (.cat x y) =>
        if x < i ∧ y < i then
          (pdIdx G nul a x).map (· ++ [y]) ++ (if nul.getD x false then pdIdx G nul a y else [])
        else []
    | some (.alt x y) => if x < i ∧ y < i then pdIdx G nul a x ++ pdIdx G nul a y else []
    | some (.star x) => if x < i then (pdIdx G nul a x).map (· ++ [i]) else []
    | none => [] := by
  rw [pdIdx]
  split <;> simp

/-- The claimed nullabilities are right, given the local check. -/
theorem nul_correct (hloc : ∀ i < G.size, nul.getD i false = localNul G nul i) :
    ∀ i, i < G.size → nul.getD i false = nullable (toRe G i) := by
  intro i
  induction i using Nat.strongRecOn with
  | ind i ih =>
    intro hi
    rw [hloc i hi, toRe_eq]
    unfold localNul
    split
    · rfl
    · rfl
    · rename_i x y _
      by_cases h : x < i ∧ y < i
      · simp only [h, and_self, if_true, nullable]
        rw [ih x h.1 (by omega), ih y h.2 (by omega)]
      · simp [h, nullable]
    · rename_i x y _
      by_cases h : x < i ∧ y < i
      · simp only [h, and_self, if_true, nullable]
        rw [ih x h.1 (by omega), ih y h.2 (by omega)]
      · simp [h, nullable]
    · rename_i x _
      by_cases h : x < i
      · simp [h, nullable]
      · simp [h, nullable]
    · rfl

variable (hnul : ∀ i, i < G.size → nul.getD i false = nullable (toRe G i))
include hnul

theorem pdIdx_correct (a : Char) :
    ∀ i, i < G.size → ∀ w, Matches (toRe G i) (a :: w) ↔
      ∃ st ∈ pdIdx G nul a i, MatchesSeq (st.map (toRe G)) w := by
  intro i
  induction i using Nat.strongRecOn with
  | ind i ih =>
    intro hi w
    rw [toRe_eq, pdIdx_eq]
    split
    · rename_i S _
      rw [matches_set_iff]
      by_cases ha : a ∈ S
      · simp only [ha, if_true, List.mem_singleton, exists_eq_left, List.map_nil, MatchesSeq,
          List.cons.injEq]
        constructor
        · rintro ⟨c, ⟨rfl, h⟩, _⟩; exact h
        · intro h; exact ⟨a, ⟨rfl, h⟩, ha⟩
      · simp only [ha, if_false, List.not_mem_nil, false_and, exists_false, iff_false]
        rintro ⟨c, h, hc⟩
        simp only [List.cons.injEq] at h
        obtain ⟨rfl, -⟩ := h
        exact ha hc
    · simp [matches_eps_iff]
    · rename_i x y _
      by_cases h : x < i ∧ y < i
      · simp only [h, and_self, if_true, matches_cat_iff]
        have ihx := ih x h.1 (by omega)
        have ihy := ih y h.2 (by omega)
        constructor
        · rintro ⟨u, v, huv, h1, h2⟩
          cases u with
          | nil =>
            simp only [List.nil_append] at huv
            subst huv
            have hn : nul.getD x false = true := by
              rw [hnul x (by omega)]; exact (nullable_iff _).mpr h1
            obtain ⟨st, hst, hm⟩ := (ihy w).mp h2
            exact ⟨st, by simp [hn, hst], hm⟩
          | cons b u' =>
            simp only [List.cons_append, List.cons.injEq] at huv
            obtain ⟨rfl, rfl⟩ := huv
            obtain ⟨st, hst, hm⟩ := (ihx u').mp h1
            refine ⟨st ++ [y], by simp [hst], ?_⟩
            rw [List.map_append, seq_append]
            exact ⟨u', v, rfl, hm, (seq_single _ _).mpr h2⟩
        · rintro ⟨st, hst, hm⟩
          simp only [List.mem_append, List.mem_map] at hst
          rcases hst with ⟨st', hst', rfl⟩ | hst
          · rw [List.map_append, seq_append] at hm
            obtain ⟨u, v, rfl, h1, h2⟩ := hm
            exact ⟨a :: u, v, rfl, (ihx u).mpr ⟨st', hst', h1⟩, (seq_single _ _).mp h2⟩
          · by_cases hn : nul.getD x false = true
            · simp only [hn, if_true] at hst
              refine ⟨[], a :: w, rfl, ?_, (ihy w).mpr ⟨st, hst, hm⟩⟩
              rw [← nullable_iff, ← hnul x (by omega)]; exact hn
            · simp [hn] at hst
      · simp [h, matches_eps_iff]
    · rename_i x y _
      by_cases h : x < i ∧ y < i
      · simp only [h, and_self, if_true, matches_alt_iff, List.mem_append]
        rw [ih x h.1 (by omega), ih y h.2 (by omega)]
        constructor
        · rintro (⟨st, hst, hm⟩ | ⟨st, hst, hm⟩)
          · exact ⟨st, .inl hst, hm⟩
          · exact ⟨st, .inr hst, hm⟩
        · rintro ⟨st, hst | hst, hm⟩
          · exact .inl ⟨st, hst, hm⟩
          · exact .inr ⟨st, hst, hm⟩
      · simp [h, matches_eps_iff]
    · rename_i x hx
      by_cases h : x < i
      · simp only [h, if_true, matches_star_cons_iff]
        have ihx := ih x h (by omega)
        have hti : toRe G i = .star (toRe G x) := by rw [toRe_eq, hx]; simp [h]
        constructor
        · rintro ⟨u, v, rfl, h1, h2⟩
          obtain ⟨st, hst, hm⟩ := (ihx u).mp h1
          refine ⟨st ++ [i], by simp [hst], ?_⟩
          rw [List.map_append, seq_append]
          refine ⟨u, v, rfl, hm, ?_⟩
          simp only [List.map_cons, List.map_nil, seq_single, hti]
          exact h2
        · rintro ⟨st, hst, hm⟩
          simp only [List.mem_map] at hst
          obtain ⟨st', hst', rfl⟩ := hst
          rw [List.map_append, seq_append] at hm
          obtain ⟨u, v, rfl, h1, h2⟩ := hm
          simp only [List.map_cons, List.map_nil, seq_single, hti] at h2
          exact ⟨u, v, rfl, (ihx u).mpr ⟨st', hst', h1⟩, h2⟩
      · simp [h, matches_eps_iff]
    · simp [matches_eps_iff]

omit hnul in
theorem pdIdx_mem_lt (a : Char) :
    ∀ i, i < G.size → ∀ st ∈ pdIdx G nul a i, ∀ j ∈ st, j < G.size := by
  intro i
  induction i using Nat.strongRecOn with
  | ind i ih =>
    intro hi st hst j hj
    rw [pdIdx_eq] at hst
    split at hst
    · split at hst <;> simp_all
    · simp at hst
    · rename_i x y _
      by_cases h : x < i ∧ y < i
      · simp only [h, and_self, if_true, List.mem_append, List.mem_map] at hst
        rcases hst with ⟨st', hst', rfl⟩ | hst
        · simp only [List.mem_append, List.mem_singleton] at hj
          rcases hj with hj | rfl
          · exact ih x h.1 (by omega) st' hst' j hj
          · omega
        · split at hst
          · exact ih y h.2 (by omega) st hst j hj
          · simp at hst
      · simp [h] at hst
    · rename_i x y _
      by_cases h : x < i ∧ y < i
      · simp only [h, and_self, if_true, List.mem_append] at hst
        rcases hst with hst | hst
        · exact ih x h.1 (by omega) st hst j hj
        · exact ih y h.2 (by omega) st hst j hj
      · simp [h] at hst
    · rename_i x _
      by_cases h : x < i
      · simp only [h, if_true, List.mem_map] at hst
        obtain ⟨st', hst', rfl⟩ := hst
        simp only [List.mem_append, List.mem_singleton] at hj
        rcases hj with hj | rfl
        · exact ih x h (by omega) st' hst' j hj
        · exact hi
      · simp [h] at hst
    · simp at hst

theorem pdSeqIdx_correct (a : Char) :
    ∀ st : List Nat, (∀ j ∈ st, j < G.size) → ∀ w,
      MatchesSeq (st.map (toRe G)) (a :: w) ↔
        ∃ st' ∈ pdSeqIdx G nul a st, MatchesSeq (st'.map (toRe G)) w := by
  intro st
  induction st with
  | nil => intro _ w; simp [MatchesSeq, pdSeqIdx]
  | cons i k ih =>
    intro hv w
    have hi : i < G.size := hv i (by simp)
    have hk : ∀ j ∈ k, j < G.size := fun j hj => hv j (by simp [hj])
    simp only [List.map_cons, MatchesSeq, pdSeqIdx, List.mem_append, List.mem_map]
    constructor
    · rintro ⟨u, v, huv, h1, h2⟩
      cases u with
      | nil =>
        simp only [List.nil_append] at huv
        subst huv
        have hn : nul.getD i false = true := by rw [hnul i hi]; exact (nullable_iff _).mpr h1
        obtain ⟨st', hst', hm⟩ := (ih hk w).mp h2
        exact ⟨st', .inr (by simp [hn, hst']), hm⟩
      | cons b u' =>
        simp only [List.cons_append, List.cons.injEq] at huv
        obtain ⟨rfl, rfl⟩ := huv
        obtain ⟨st, hst, hm⟩ := (pdIdx_correct hnul a i hi u').mp h1
        refine ⟨st ++ k, .inl ⟨st, hst, rfl⟩, ?_⟩
        rw [List.map_append, seq_append]
        exact ⟨u', v, rfl, hm, h2⟩
    · rintro ⟨st', hst' | hst', hm⟩
      · obtain ⟨st, hst, rfl⟩ := hst'
        rw [List.map_append, seq_append] at hm
        obtain ⟨u, v, rfl, h1, h2⟩ := hm
        exact ⟨a :: u, v, rfl, (pdIdx_correct hnul a i hi u).mpr ⟨st, hst, h1⟩, h2⟩
      · by_cases hn : nul.getD i false = true
        · simp only [hn, if_true] at hst'
          refine ⟨[], a :: w, rfl, ?_, (ih hk w).mpr ⟨st', hst', hm⟩⟩
          rw [← nullable_iff, ← hnul i hi]; exact hn
        · simp [hn] at hst'

def LangIdx (G : Array Node) (X : List (List Nat)) (w : List Char) : Prop :=
  ∃ st ∈ X, MatchesSeq (st.map (toRe G)) w

theorem step_correct (a : Char) (X : List (List Nat)) (hv : ∀ st ∈ X, ∀ j ∈ st, j < G.size)
    (w : List Char) : LangIdx G X (a :: w) ↔ LangIdx G (stepIdx G nul a X) w := by
  unfold LangIdx stepIdx
  constructor
  · rintro ⟨st, hst, hm⟩
    obtain ⟨st', hst', hm'⟩ := (pdSeqIdx_correct hnul a st (hv st hst) w).mp hm
    exact ⟨st', (mem_canon _ _).mpr (List.mem_flatMap.mpr ⟨st, hst, hst'⟩), hm'⟩
  · rintro ⟨st', hst', hm'⟩
    obtain ⟨st, hst, hst''⟩ := List.mem_flatMap.mp ((mem_canon _ _).mp hst')
    exact ⟨st, hst, (pdSeqIdx_correct hnul a st (hv st hst) w).mpr ⟨st', hst'', hm'⟩⟩

end Sound

/-! ## Non-digits are never matched -/

theorem pdIdx_nondigit {G : Array Node} {nul : Array Bool} (hd : digitOnly G = true)
    (a : Char) (ha : a ∉ digits) : ∀ i, pdIdx G nul a i = [] := by
  intro i
  induction i using Nat.strongRecOn with
  | ind i ih =>
    rw [pdIdx_eq]
    split
    · rename_i S hS
      have : ∀ c ∈ S, c ∈ digits := by
        unfold digitOnly at hd
        rw [Array.all_eq_true] at hd
        have hi : i < G.size := by
          rcases Nat.lt_or_ge i G.size with h | h
          · exact h
          · simp [Array.getElem?_eq_none h] at hS
        have := hd i hi
        rw [Array.getElem?_eq_getElem hi] at hS
        simp only [Option.some.injEq] at hS
        rw [hS] at this
        simpa using this
      have : a ∉ S := fun h => ha (this a h)
      simp [this]
    · rfl
    · rename_i x y _
      split
      · rename_i h; rw [ih x h.1, ih y h.2]; simp
      · rfl
    · rename_i x y _
      split
      · rename_i h; rw [ih x h.1, ih y h.2]; simp
      · rfl
    · rename_i x _
      split
      · rename_i h; rw [ih x h]; simp
      · rfl
    · rfl

theorem pdSeqIdx_nondigit {G : Array Node} {nul : Array Bool} (hd : digitOnly G = true)
    (a : Char) (ha : a ∉ digits) : ∀ st, pdSeqIdx G nul a st = [] := by
  intro st
  induction st with
  | nil => rfl
  | cons i k ih => simp [pdSeqIdx, pdIdx_nondigit hd a ha, ih]

/-! ## The target automaton recognises `IsDiv7` -/

theorem run_dead (w : List Char) : run 8 w = 8 := by
  induction w with
  | nil => rfl
  | cons c w ih => simp [run, List.foldl, tStep] at *; exact ih

theorem run_cons (q : Nat) (c : Char) (w : List Char) : run q (c :: w) = run (tStep q c) w := rfl

theorem run_nondigit (q : Nat) (w : List Char) (h : ∃ c ∈ w, c ∉ digits) : run q w = 8 := by
  induction w generalizing q with
  | nil => simp at h
  | cons c w ih =>
    rw [run_cons]
    by_cases hc : c ∈ digits
    · apply ih
      obtain ⟨d, hd, hnd⟩ := h
      simp only [List.mem_cons] at hd
      rcases hd with rfl | hd
      · exact absurd hc hnd
      · exact ⟨d, hd, hnd⟩
    · have : tStep q c = 8 := by simp [tStep, hc]
      rw [this, run_dead]

def fstep (n : Nat) (c : Char) : Nat := 10 * n + digitVal c

theorem foldl_mod (w : List Char) (n : Nat) : (w.foldl fstep n) % 7 = (w.foldl fstep (n % 7)) % 7 := by
  induction w generalizing n with
  | nil => simp
  | cons c w ih =>
    simp only [List.foldl]
    rw [ih, ih (fstep (n % 7) c)]
    unfold fstep
    congr 2
    omega

theorem run_digits (w : List Char) (hw : ∀ c ∈ w, c ∈ digits) :
    ∀ q, q < 7 → run q w = (w.foldl fstep q) % 7 := by
  induction w with
  | nil => intro q hq; simp [run]; omega
  | cons c w ih =>
    intro q hq
    have hc : c ∈ digits := hw c (by simp)
    rw [run_cons]
    have ht : tStep q c = fstep q c % 7 := by
      simp [tStep, hc, fstep]
      have : q ≠ 8 := by omega
      have : q ≠ 7 := by omega
      simp [*]
    rw [ht, ih (fun d hd => hw d (by simp [hd])) _ (Nat.mod_lt _ (by decide))]
    simp only [List.foldl]
    rw [← foldl_mod]

theorem run_spec (w : List Char) : run 7 w = 0 ↔ IsDiv7 w := by
  unfold IsDiv7
  by_cases hall : ∀ c ∈ w, c ∈ digits
  · cases w with
    | nil => simp [run]
    | cons c w =>
      have hc : c ∈ digits := hall c (by simp)
      have hw : ∀ d ∈ w, d ∈ digits := fun d hd => hall d (by simp [hd])
      rw [run_cons]
      have ht : tStep 7 c = digitVal c % 7 := by simp [tStep, hc]
      rw [ht, run_digits w hw _ (Nat.mod_lt _ (by decide)), ← foldl_mod]
      have : decVal (c :: w) = w.foldl fstep (digitVal c) := by
        simp [decVal, List.foldl]; rfl
      rw [this]
      constructor
      · intro h; exact ⟨by simp, hall, h⟩
      · intro h; exact h.2.2
  · have : ∃ c ∈ w, c ∉ digits := by
      false_or_by_contra
      rename_i h
      apply hall
      intro c hc
      false_or_by_contra
      exact h ⟨c, hc, ‹_›⟩
    rw [run_nondigit 7 w this]
    simp [hall]

/-! ## Main soundness theorem -/

/-- Soundness for any target automaton with start state 7, accepting state 0
and absorbing state 8 that every non-digit leads to. -/
theorem checkT_sound (ts : Nat → Char → Nat) (hdead : ∀ w : List Char, w.foldl ts 8 = 8)
    (hnd : ∀ q a, a ∉ digits → ts q a = 8) (r : Re) (c : Cert) (h : checkT ts r c = true) :
    ∀ w, Matches r w ↔ w.foldl ts 7 = 0 := by
  simp only [checkT, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, List.all_eq_true,
    List.mem_range] at h
  obtain ⟨⟨⟨⟨⟨⟨hroot, htoRe⟩, hnsz⟩, hloc⟩, hdig⟩, h0⟩, hst⟩ := h
  have hnul := nul_correct (G := c.G) (nul := c.nul) (fun i hi => by have := hloc i hi; simpa using this)
  -- the invariant, by induction on the word
  have key : ∀ w, ∀ i (hi : i < c.states.size),
      LangIdx c.G c.states[i].1 w ↔ w.foldl ts c.states[i].2 = 0 := by
    intro w
    induction w with
    | nil =>
      intro i hi
      have hs := hst i hi
      unfold stateOkT at hs
      rw [Array.getElem?_eq_getElem hi] at hs
      split at hs
      · rename_i X q sc hX hsc
        simp only [Option.some.injEq] at hX
        simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, beq_iff_eq] at hs
        obtain ⟨⟨⟨hq, hv⟩, hacc⟩, -⟩ := hs
        rw [hX]
        simp only [LangIdx, List.foldl]
        rw [← beq_iff_eq, ← hacc]
        simp only [List.any_eq_true, List.all_eq_true]
        constructor
        · rintro ⟨st, hst, hm⟩
          refine ⟨st, hst, fun j hj => ?_⟩
          rw [seq_nil_iff] at hm
          rw [hnul j (hv st hst j hj)]
          exact hm _ (List.mem_map_of_mem hj)
        · rintro ⟨st, hst, hall⟩
          refine ⟨st, hst, ?_⟩
          rw [seq_nil_iff]
          intro r hr
          obtain ⟨j, hj, rfl⟩ := List.mem_map.mp hr
          rw [← hnul j (hv st hst j hj)]
          exact hall j hj
      · simp at hs
    | cons a w ih =>
      intro i hi
      have hs := hst i hi
      unfold stateOkT at hs
      rw [Array.getElem?_eq_getElem hi] at hs
      split at hs
      · rename_i X q sc hX hsc
        simp only [Option.some.injEq] at hX
        simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, beq_iff_eq,
          List.mem_range] at hs
        obtain ⟨⟨⟨hq, hv⟩, _⟩, hsucc⟩ := hs
        rw [hX]
        simp only
        rw [List.foldl_cons]
        by_cases ha : a ∈ digits
        · obtain ⟨d, hd, hda⟩ := List.mem_iff_getElem.mp ha
          have hd10 : d < 10 := by simpa [digits] using hd
          have hs' := hsucc d hd10
          split at hs'
          · rename_i j _
            have hj : j < c.states.size := by
              rcases Nat.lt_or_ge j c.states.size with h | h
              · exact h
              · simp [Array.getElem?_eq_none h] at hs'
            rw [Array.getElem?_eq_getElem hj] at hs'
            simp only [beq_iff_eq, Option.some.injEq] at hs'
            have hgd : digits.getD d ' ' = a := by
              rw [List.getD_eq_getElem?_getD, List.getElem?_eq_getElem hd]; simpa using hda
            rw [hgd] at hs'
            rw [step_correct hnul a X (fun st hst j hj => hv st hst j hj) w]
            have := ih j hj
            rw [hs'] at this
            exact this
          · simp at hs'
        · have hnone : ¬ LangIdx c.G X (a :: w) := by
            rw [step_correct hnul a X (fun st hst j hj => hv st hst j hj) w]
            have hz : pdSeqIdx c.G c.nul a = fun _ => [] := funext (pdSeqIdx_nondigit hdig a ha)
            have hnil : stepIdx c.G c.nul a X = [] := by
              unfold stepIdx canon
              rw [hz]
              have : X.flatMap (fun _ => ([] : List (List Nat))) = [] := by
                induction X with
                | nil => rfl
                | cons _ _ ih => simp
              rw [this]; simp [List.mergeSort_nil, dedupSorted]
            simp [LangIdx, hnil]
          have : ts q a = 8 := hnd q a ha
          rw [this, hdead]
          simp [hnone]
      · simp at hs
  intro w
  have hs0 : 0 < c.states.size := by
    rcases Nat.lt_or_ge 0 c.states.size with h | h
    · exact h
    · simp [Array.getElem?_eq_none h] at h0
  have hk := key w 0 hs0
  rw [Array.getElem?_eq_getElem hs0, Option.some.injEq] at h0
  rw [h0] at hk
  simp only [LangIdx, List.mem_singleton, exists_eq_left, List.map_cons, List.map_nil,
    seq_single, htoRe] at hk
  exact hk

theorem check_sound (r : Re) (c : Cert) (h : check r c = true) :
    ∀ w, Matches r w ↔ IsDiv7 w := by
  intro w
  rw [checkT_sound tStep run_dead (fun q a ha => by simp [tStep, ha]) r c h w]
  exact run_spec w

end Div7
