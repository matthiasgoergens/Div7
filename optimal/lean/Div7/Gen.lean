import Div7.Check
import Std.Data.HashMap

/-!
# Untrusted certificate generation

Nothing here needs to be correct: `check_sound` holds for every certificate.
The functions are nevertheless total (fuel, no `partial`), so that
`native_decide` only ever evaluates ordinary definitions.
-/

namespace Div7
open Std

def intern (n : Node) : StateM (Array Node × HashMap Node Nat) Nat := do
  let (G, m) ← get
  match m[n]? with
  | some i => pure i
  | none =>
    set (G.push n, m.insert n G.size)
    pure G.size

/-- Hash-consing translation of a tree into a DAG with children before parents. -/
def compileAux : Re → StateM (Array Node × HashMap Node Nat) Nat
  | .set S => intern (.set S)
  | .eps => intern .eps
  | .cat a b => do
      let x ← compileAux a
      let y ← compileAux b
      intern (.cat x y)
  | .alt a b => do
      let x ← compileAux a
      let y ← compileAux b
      intern (.alt x y)
  | .star a => do
      let x ← compileAux a
      intern (.star x)

def genCertT (ts : Nat → Char → Nat) (r : Re) (fuel : Nat := 1000000) : Cert := Id.run do
  let (root, (G, _)) := (compileAux r).run (#[], {})
  let mut nul : Array Bool := #[]
  for i in [0:G.size] do
    nul := nul.push (localNul G nul i)
  let init : List (List Nat) × Nat := ([[root]], 7)
  let mut states := #[init]
  let mut index : HashMap (List (List Nat) × Nat) Nat := (∅ : HashMap _ _).insert init 0
  let mut succ : Array (Array Nat) := #[]
  let mut i := 0
  for _ in [0:fuel] do
    if h : i < states.size then
      let (X, q) := states[i]
      let mut row : Array Nat := #[]
      for d in [0:10] do
        let ch := digits.getD d ' '
        let s := (stepIdx G nul ch X, ts q ch)
        match index[s]? with
        | some j => row := row.push j
        | none =>
          index := index.insert s states.size
          row := row.push states.size
          states := states.push s
      succ := succ.push row
      i := i + 1
    else
      break
  return { G, root, nul, states, succ }

def genCert (r : Re) (fuel : Nat := 1000000) : Cert := genCertT tStep r fuel

/-- Convenience for experiments: parse, generate, check. -/
def checkString (s : String) : Bool :=
  match parse s with
  | some r => check r (genCert r)
  | none => false

end Div7
