import Determinize.Proof.Bunched.Soundness

/-!
# Soundness of bunched inference

If `Frontend.Bunched.infer` succeeds, the annotated program it returns is typed by
`Spec.Paper.Bunched.Typed`, with no shared variables and the empty bunch, at the type it returns.
This is the soundness part of the original `Theorems.inference_correctness`, for the bunched
extension; optimality and completeness are left for later.

The proof follows `Proof.Frontend.solveInput_typed`: the most general shapes and the greatest
solution of the constraints give a ground substitution that solves the subtyping constraints of the
draft and satisfies the recorded ones, so generation types the read-back program
(`generate_sound`).

Part of the experimental bunched extension: nothing outside `Proof/Bunched/` imports it.
-/

namespace Determinize.Proof.Bunched
open Determinize.Frontend Determinize.Proof.Frontend Spec.Paper Ground
open Spec.Paper.Bunched (Bunch)

theorem solveInput_ok {input : Input} {s : Solution}
    (h : Frontend.Bunched.solveInput input = .ok s) :
    ∃ B R' n',
      ((Frontend.Bunched.generate [] input).run []).run 0 = .ok (((s.draft, B), R'), n') ∧
      unify (shapeEquations s.draft) = some s.shapes ∧
      solveAffinities (affinityConstraints s.draft s.shapes ++ R') = some s.affinities := by
  unfold Frontend.Bunched.solveInput at h
  simp only [StateT.run', bind_eq_ok] at h
  obtain ⟨⟨⟨d, B⟩, R'⟩, hg, h⟩ := h
  obtain ⟨n', hrun⟩ : ∃ n', ((Frontend.Bunched.generate [] input).run []).run 0 =
      .ok (((d, B), R'), n') := by
    change Prod.fst <$> ((Frontend.Bunched.generate [] input).run []).run 0 = _ at hg
    cases hr : ((Frontend.Bunched.generate [] input).run []).run 0 with
    | error => simp [hr, Functor.map, Except.map] at hg
    | ok p =>
      simp only [hr, Functor.map, Except.map, Except.ok.injEq] at hg
      exact ⟨p.2, by rw [← hg]⟩
  split at h
  · rename_i θ hu
    split at h
    · rename_i ρ ha
      rw [pure_eq_ok] at h
      subst h
      exact ⟨B, R', n', hrun, hu, ha⟩
    · cases h
  · cases h

theorem infer_ok {input : Input} {program : Annotated} {ty : Ty}
    (h : Frontend.Bunched.infer input = .ok (program, ty)) : ∃ s,
      Frontend.Bunched.solveInput input = .ok s ∧ program = s.draft.program s.affinities ∧
        ty = s.type s.draft.ty := by
  simp only [Frontend.Bunched.infer, bind_eq_ok, pure_eq_ok, Prod.mk.injEq] at h
  obtain ⟨s, hs, h₁, h₂⟩ := h
  exact ⟨s, hs, h₁.symm, h₂.symm⟩

/-- A bunch of the empty environment has no bindings, so it is equivalent to the empty one. -/
theorem equiv_empty_of_good {σ : Ground} {g : Bunch} (h : Good σ [] g) : Bunch.Equiv g .empty :=
  equiv_empty (List.eq_nil_iff_forall_not_mem.2 fun p hp ↦ by
    obtain ⟨t, B, hi, -⟩ := good_binding h hp
    simp at hi)

/-- Soundness of bunched inference.
This says that whenever the inference algorithm successfully produces an annotated program and a type, the resulting program has a valid typing derivation under the bunched type system. -/
theorem infer_sound (input : Input) {program : Annotated} {ty : Ty}
    (h : Frontend.Bunched.infer input = .ok (program, ty)) :
    Spec.Paper.Bunched.Typed [] .empty (interpret program) ty := by
  obtain ⟨s, hs, rfl, rfl⟩ := infer_ok h
  obtain ⟨B, R', n', hg, hu, ha⟩ := solveInput_ok hs
  -- The ground substitution of the solution, as in `solveInput_typed`.
  let σ : Ground := ⟨fun α ↦ ((UType.var α).decorate s.shapes).instantiate (fun _ ↦ .unit)
    s.affinities, s.affinities⟩
  have inst : ∀ u, σ.inst u = (u.decorate s.shapes).instantiate (fun _ ↦ .unit) s.affinities :=
    fun u ↦ (instantiate_decorate _ _ _ u).symm
  have sat := solveAffinities_sound ha
  have solves : σ.Solves s.draft.relations := by
    intro p mem
    rw [inst, inst]
    refine decompose_sound _ s.affinities _ _ ?_ ?_
    · rw [shape_decorate, shape_decorate]
      exact unify_sound hu (p.1.shape, p.2.shape) (List.mem_map.2 ⟨p, mem, rfl⟩)
    · exact fun c hc ↦ sat c (List.mem_append_left _ (List.mem_flatMap.2 ⟨p, mem, hc⟩))
  have r := (generate_sound σ input [] [] 0 s.draft B R' n' hg).2
    (fun c hc ↦ sat c (List.mem_append_right _ hc)) solves (fun _ _ _ h ↦ by simp at h)
  obtain ⟨g, hgood, -, -, t⟩ := r.typed
  have t' := Spec.Paper.Bunched.Typed.equiv (equiv_empty_of_good hgood)
    (.sub t (tyAt_sub r.isScalar))
  rw [inst] at t'
  exact t'

end Determinize.Proof.Bunched
