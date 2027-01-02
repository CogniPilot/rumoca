/-
Copyright Rumoca contributors.
SPDX-License-Identifier: Apache-2.0

Finite half-open ordinal ranges. This checks a mathematical certificate model,
not the Rust implementation, emitted floating-point code, or arbitrary source
placement derivations.
-/
import Std.Tactic

set_option warningAsError true

namespace Rumoca.ExactCover

abbrev Run := Nat × Nat

/-- Multiplicity matters: duplicate/overlapping ranges must not pass. -/
def hits (x : Nat) : List Run → Nat
  | [] => 0
  | (lo, hi) :: rest => (if lo ≤ x ∧ x < hi then 1 else 0) + hits x rest

/-- Streaming check of the sorted runs, with no scan over scalar ordinals. -/
def checkFrom (expected start : Nat) : List Run → Bool
  | [] => decide (start = expected)
  | (lo, hi) :: rest =>
    decide (lo = start ∧ lo < hi ∧ hi ≤ expected) && checkFrom expected hi rest

def check (expected : Nat) (runs : List Run) : Bool :=
  checkFrom expected 0 runs

/-- Positive, endpoint-adjacent ranges from start to finish. -/
inductive Tiling : Nat → List Run → Nat → Prop
  | nil (a) : Tiling a [] a
  | cons {a b c : Nat} {rest : List Run}
      (positive : a < b) (tail : Tiling b rest c) :
      Tiling a ((a, b) :: rest) c

theorem tiling_order {a b : Nat} {runs : List Run}
    (h : Tiling a runs b) : a ≤ b := by
  induction h with
  | nil => omega
  | cons positive tail ih => omega

theorem checker_sound (expected start : Nat) (runs : List Run)
    (ok : checkFrom expected start runs = true) :
    Tiling start runs expected := by
  induction runs generalizing start with
  | nil =>
    simp [checkFrom] at ok
    subst start
    exact Tiling.nil expected
  | cons r rest ih =>
    obtain ⟨lo, hi⟩ := r
    simp [checkFrom] at ok
    obtain ⟨⟨same, positive, _⟩, tail⟩ := ok
    subst lo
    exact Tiling.cons positive (ih hi tail)

theorem tiling_multiplicity {a b : Nat} {runs : List Run}
    (h : Tiling a runs b) (x : Nat) :
    hits x runs = (if a ≤ x ∧ x < b then 1 else 0) := by
  induction h with
  | nil =>
    simp [hits]
  | @cons a mid b rest positive tail ih =>
    have ordered := tiling_order tail
    simp only [hits, ih]
    split <;> split <;> split <;> omega

/-- Accepted certificate gives exact one-write coverage in-range and zero
outside, with no bound on expected, length or range widths. -/
theorem exact_cover (expected : Nat) (runs : List Run)
    (ok : check expected runs = true) (x : Nat) :
    hits x runs = (if x < expected then 1 else 0) := by
  have tiled := checker_sound expected 0 runs ok
  simpa using tiling_multiplicity tiled x

-- Each is an independent concrete executable control of the checker.
example : check 8 [(0, 3), (3, 8)] = true := by decide
example : check 8 [(0, 3), (4, 8)] = false := by decide
example : check 8 [(0, 4), (3, 8)] = false := by decide
example : check 8 [(0, 8), (0, 8)] = false := by decide
example : check 8 [(0, 9)] = false := by decide
example : check 0 [] = true := by decide
example : check 0 [(0, 0)] = false := by decide

#print axioms exact_cover

end Rumoca.ExactCover
