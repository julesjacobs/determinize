import Determinize.Spec.Inference
import Determinize.Frontend.Infer

/-! `Annotation`, `UnionOfAnnotations` and `AffinityLE` on two small inputs. For `branches`,
`infer` returns the program whose sites are all E. It is the union of two typed annotations,
in each of which one factor of the product is G. In every typed annotation of `comparison`, the
site that requests E is G, and `infer` rejects it. -/

namespace Determinize.Tests.Completions
open Determinize.Spec Determinize.Spec.Paper

/-- The elaboration of `if true then uniform(0,1) else uniform(0,1) * uniform(0,1)`. -/
private def branches : Input :=
  .ite (.bool true) (.uniform none (.real 0) (.real 1))
    (.mul (.uniform none (.real 0) (.real 1)) (.uniform none (.real 0) (.real 1)))

/-- `branches` with the given affinities of the factors of its product. -/
private def annotated (left right : Affinity) : Annotated :=
  .ite (.bool true) (.uniform .E (.real 0) (.real 1))
    (.mul (.uniform left (.real 0) (.real 1)) (.uniform right (.real 0) (.real 1)))

-- `infer` makes both factors E.
#guard match Frontend.infer branches with
  | .ok (program, ty) => program == annotated .E .E && ty == .float .E
  | .error _ => false

example : Annotation branches (annotated .G .E) :=
  ⟨by unfold Input.Admits; decide, .float .E,
    .ite .bool (.uniform .real .real) (.mul (.uniform .real .real) (.uniform .real .real))⟩

example : Annotation branches (annotated .E .G) :=
  ⟨by unfold Input.Admits; decide, .float .E,
    .ite .bool (.uniform .real .real) (.mulRight (.uniform .real .real) (.uniform .real .real))⟩

/-- The program with two E factors is the join of the annotations with one. -/
example : interpret (annotated .E .E) =
    ([annotated .E .G].map fun annotation : Annotated ↦ interpret annotation).foldl Expr.join
      (interpret (annotated .G .E)) := rfl

/-- An annotation with one G factor lies strictly below the inferred program. -/
example : AffinityLE (annotated .G .E) (annotated .E .E) ∧
    ¬ AffinityLE (annotated .E .E) (annotated .G .E) := by
  refine ⟨⟨rfl, ⟨.float .E, rfl, rfl⟩, ⟨.general, rfl, rfl⟩, .float .E, rfl, rfl⟩, ?_⟩
  rintro ⟨-, -, ⟨below, -⟩, -⟩
  cases below

/-- The elaboration of `uniform[E](0,1) < 0.5`. A comparison needs G operands. -/
private def comparison : Input :=
  .lt (.uniform (some .E) (.real 0) (.real 1)) (.real (1 / 2))

#guard !(Frontend.infer comparison).isOk

/-- The site of `comparison` requests E, and is G in every typed annotation. -/
example : comparison.sites[0]? = some (some .E) ∧
    ∀ annotation, Annotation comparison annotation → annotation.sites[0]? = some .G := by
  refine ⟨rfl, ?_⟩
  rintro program ⟨aligned, ty, typed⟩
  -- An annotation has the constructors of the input.
  obtain ⟨affinity, lower, upper, right, rfl⟩ :
      ∃ affinity lower upper right, program = .lt (.uniform affinity lower upper) right := by
    cases program <;> simp only [comparison, Input.Admits, Expr.Sitewise] at aligned
    rename_i left right
    obtain ⟨aligned, -⟩ := aligned
    cases left <;> simp only [Expr.Sitewise] at aligned
    exact ⟨_, _, _, _, rfl⟩
  cases affinity with
  | G => rfl
  | E =>
    -- A comparison needs a G operand, and an E site is not G.
    have left : ∀ {context program ty}, Typed context program ty →
        ∀ {left right}, program = .lt left right → Typed context left (.float .G) := by
      intro context program ty typed
      induction typed with
      | lt typedLeft _ => intro _ _ equal; cases equal; exact typedLeft
      | sub _ _ ih => exact ih
      | _ => intro _ _ equal; cases equal
    have sampleE : ∀ {context program ty}, Typed context program ty →
        ∀ {lower upper}, program = .uniform (.sample .E) lower upper → Ty.Sub (.float .E) ty := by
      intro context program ty typed
      induction typed with
      | uniform => intro _ _ equal; cases equal; exact .float .E
      | sub _ sub ih => intro _ _ equal; cases ih equal; exact sub
      | _ => intro _ _ equal; cases equal
    cases sampleE (left typed rfl) rfl

end Determinize.Tests.Completions
