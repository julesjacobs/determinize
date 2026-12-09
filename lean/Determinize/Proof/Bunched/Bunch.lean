import Determinize.Spec.Bunched

/-!
# Bunches

Facts about the bunches of `Spec/Bunched.lean` that the soundness proof of bunched inference
uses: the bindings of `Γ[Γ₁/x]` (`Bunch.substHead`), undoing a shift, and that a bunch without
bindings is equivalent to the empty bunch.

Part of the experimental bunched extension: nothing outside `Proof/Bunched/` imports it.
-/

namespace Determinize.Proof.Bunched
open Spec.Paper Spec.Paper.Bunched

/-- A binding of `Γ[Γ₁/x]` is a binding of `Γ` other than `x`, lowered, or one of `Γ₁` where `x`
occurs in `Γ`. -/
theorem mem_bindings_substHead {g b : Bunch} {p : Nat × Ty} (h : p ∈ (g.substHead b).bindings) :
    (p.1 + 1, p.2) ∈ g.bindings ∨ (∃ t, (0, t) ∈ g.bindings) ∧ p ∈ b.bindings := by
  induction g with
  | empty => simp [Bunch.substHead, Bunch.bindings] at h
  | bind i t =>
    cases i with
    | zero => exact .inr ⟨⟨t, by simp [Bunch.bindings]⟩, by simpa [Bunch.substHead] using h⟩
    | succ i =>
      simp only [Bunch.substHead, Bunch.bindings, List.mem_singleton] at h
      subst h
      exact .inl (by simp [Bunch.bindings])
  | add l r ihl ihr | sep l r ihl ihr =>
    simp only [Bunch.substHead, Bunch.bindings, List.mem_append] at h ⊢
    rcases h with h | h
    · rcases ihl h with h | ⟨⟨t, ht⟩, h⟩
      · exact .inl (.inl h)
      · exact .inr ⟨⟨t, .inl ht⟩, h⟩
    · rcases ihr h with h | ⟨⟨t, ht⟩, h⟩
      · exact .inl (.inr h)
      · exact .inr ⟨⟨t, .inr ht⟩, h⟩

/-- Without `x`, `Γ[∅/x]` lowers the other variables, and shifting undoes it. -/
theorem shift_substHead {g : Bunch} (h : ∀ t, (0, t) ∉ g.bindings) :
    (g.substHead .empty).shift = g := by
  induction g with
  | empty => rfl
  | bind i t =>
    cases i with
    | zero => exact absurd (by simp [Bunch.bindings]) (h t)
    | succ i => rfl
  | add l r ihl ihr | sep l r ihl ihr =>
    simp only [Bunch.bindings, List.mem_append, not_or] at h
    simp only [Bunch.substHead, Bunch.shift, ihl fun t ↦ (h t).1, ihr fun t ↦ (h t).2]

/-- A bunch without bindings is equivalent to the empty bunch. -/
theorem equiv_empty {g : Bunch} (h : g.bindings = []) : Bunch.Equiv g .empty := by
  induction g with
  | empty => exact .refl
  | bind i t => simp [Bunch.bindings] at h
  | add l r ihl ihr =>
    simp only [Bunch.bindings, List.append_eq_nil_iff] at h
    exact .trans (.addCongr (ihl h.1) (ihr h.2)) .addUnit
  | sep l r ihl ihr =>
    simp only [Bunch.bindings, List.append_eq_nil_iff] at h
    exact .trans (.sepCongr (ihl h.1) (ihr h.2)) .sepUnit

end Determinize.Proof.Bunched
