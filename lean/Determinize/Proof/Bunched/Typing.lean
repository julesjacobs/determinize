import Determinize.Proof.Bunched.Bunch

/-!
# Derived bunched typing rules

Subtyping facts and derived structural rules of `Spec.Paper.Bunched.Typed` that the soundness
proof of bunched inference uses. `toG` is the type a value takes when it is shared: a float
becomes G; a Boolean or unit is unchanged.

Part of the experimental bunched extension: nothing outside `Proof/Bunched/` imports it.
-/

namespace Determinize.Proof.Bunched
open Spec.Paper Spec.Paper.Bunched

/-- The G version of a type, at which a value without E dependencies is shared. -/
def toG : Ty → Ty
  | .float _ => .float .G
  | t => t

theorem Sub.trans {a b c : Ty} (h₁ : Sub a b) (h₂ : Sub b c) : Sub a c := by
  cases h₁ with
  | refl => exact h₂
  | general => cases h₂ with
    | refl => exact .general

/-- Structural subtyping between scalars is bunched subtyping. -/
theorem sub_of_tySub {A B : Ty} (s : Ty.Sub A B) (h : scalar A = true) :
    scalar B = true ∧ Sub A B := by
  cases s with
  | unit | bool | float => exact ⟨h, .refl h⟩
  | general => exact ⟨rfl, .general⟩
  | _ => simp [scalar] at h

theorem toG_tySub {A B : Ty} (s : Ty.Sub A B) (h : scalar A = true) : toG A = toG B := by
  cases s with
  | unit | bool | float | general => rfl
  | _ => simp [scalar] at h

theorem toG_sub {A : Ty} (h : scalar A = true) : Sub (toG A) A := by
  match A, h with
  | .float .G, _ => exact .refl rfl
  | .float .E, _ => exact .general
  | .bool, _ => exact .refl rfl
  | .unit, _ => exact .refl rfl

theorem shareable_toG {A : Ty} (h : scalar A = true) : shareable (toG A) = true := by
  match A, h with
  | .float _, _ | .bool, _ | .unit, _ => rfl

theorem weakenLeft {S : Shared} {g x : Bunch} {e : Expr} {T : Ty} (t : Typed S g e T)
    (wf : contextWF S (.add g x) = true) : Typed S (.add g x) e T :=
  Typed.weakening (outer := .hole) t wf

theorem weakenRight {S : Shared} {g x : Bunch} {e : Expr} {T : Ty} (t : Typed S g e T)
    (wf : contextWF S (.add g x) = true) : Typed S (.add x g) e T :=
  .equiv .addComm (weakenLeft t wf)

/-- What is typed in the empty bunch is typed in every well-formed bunch. -/
theorem weakenEmpty {S : Shared} {g : Bunch} {e : Expr} {T : Ty} (t : Typed S .empty e T)
    (wf : contextWF S (.add .empty g) = true) : Typed S g e T :=
  .equiv (.trans .addComm .addUnit) (weakenLeft t wf)

end Determinize.Proof.Bunched
