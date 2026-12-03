import Determinize.Proof.Rounds.Relabel
import Determinize.Proof.Normalization

/-!
# Soundness of repeated determinization

`Sound source target` collects what one determinization guarantees of its result. It holds
between annotations of one program, since the semantics ignores the affinities of samples, and
it is transitive. Hence it holds along `Rounds`.

The second part shows that typed annotations of one program can be determinized one after the
other. A typed program stays typed when sample sites become means, because a mean is typed by
the premises of its sample. So what is left of an annotation after another has been
determinized is typed, and determinizing it yields the means of their join.
-/

namespace Determinize.Proof.Rounds

open MeasureTheory ProbabilityTheory
open Determinize.Spec Determinize.Spec.Paper
open scoped ENNReal

/-- The guarantees of determinization, of `target` relative to `source`. -/
structure Sound (source target : Expr) : Prop where
  safe : DomainSafe target
  mass : returnProbability target = returnProbability source
  divergence : divergenceProbability target = divergenceProbability source
  expectation : 0 < returnProbability source → HasExpectation (bigStepMeasure source) →
    HasExpectation (bigStepMeasure target) ∧
      returnedExpectation target = returnedExpectation source
  variance : 0 < returnProbability source → MemLp id 2 (bigStepMeasure source) →
    MemLp id 2 (bigStepMeasure target) ∧ returnedVariance target ≤ returnedVariance source
  convex : ∀ φ : ℝ → ℝ, ConvexOn ℝ Set.univ φ → (∀ value, 0 ≤ φ value) →
    ∫⁻ value, ENNReal.ofReal (φ value) ∂bigStepMeasure target ≤
      ∫⁻ value, ENNReal.ofReal (φ value) ∂bigStepMeasure source

theorem Sound.of_relabels {source target : Expr} (same : Relabels source target)
    (safe : DomainSafe source) : Sound source target := by
  have law : bigStepMeasure target = bigStepMeasure source := (relabels_bigStepMeasure_eq same).symm
  have mass : returnProbability target = returnProbability source := by
    simp only [returnProbability, law]
  refine ⟨(relabels_domainSafe_iff same).mp safe, mass,
    (relabels_divergenceProbability_eq same).symm, ?_, ?_, ?_⟩
  · intro _ defined
    exact ⟨law ▸ defined, by simp only [returnedExpectation, mass, law]⟩
  · intro _ moment
    exact ⟨law ▸ moment, by simp only [returnedVariance, returnedLaw, mass, law, le_refl]⟩
  · intro φ _ _
    rw [law]

theorem Sound.of_determinize {program : Expr} (typed : Typed [] program (.float .E))
    (safe : DomainSafe program) : Sound program program.determinize := by
  obtain ⟨targetSafe, -, mass, divergence⟩ := Paper.probability_preservation program typed safe
  refine ⟨targetSafe, mass, divergence, ?_, ?_, ?_⟩
  · intro positive defined
    exact (Paper.conditional_extended_expectation_soundness program typed safe positive
      defined).2
  · intro positive moment
    exact (Paper.conditional_variance_soundness program typed safe positive moment).2
  · exact Paper.jensen_soundness program typed safe

theorem Sound.trans {first second third : Expr} (left : Sound first second)
    (right : Sound second third) : Sound first third := by
  refine ⟨right.safe, right.mass.trans left.mass, right.divergence.trans left.divergence,
    ?_, ?_, ?_⟩
  · intro positive defined
    obtain ⟨defined', equal⟩ := left.expectation positive defined
    obtain ⟨defined'', equal'⟩ := right.expectation (left.mass ▸ positive) defined'
    exact ⟨defined'', equal'.trans equal⟩
  · intro positive moment
    obtain ⟨moment', le⟩ := left.variance positive moment
    obtain ⟨moment'', le'⟩ := right.variance (left.mass ▸ positive) moment'
    exact ⟨moment'', le'.trans le⟩
  · intro φ convex nonneg
    exact (right.convex φ convex nonneg).trans (left.convex φ convex nonneg)

/-- Rounds of determinization keep the guarantees of a single one. -/
theorem rounds_sound {source target : Expr} (rounds : Rounds source target)
    (safe : DomainSafe source) : Sound source target := by
  induction rounds with
  | done same => exact .of_relabels same safe
  | round same typed _ ih =>
    have relabelled := Sound.of_relabels same safe
    have determinized := Sound.of_determinize typed relabelled.safe
    exact relabelled.trans (determinized.trans (ih determinized.safe))

/-! ## Annotations can be determinized one after the other -/

set_option hygiene false in
/-- A typing rule without a site: rebuilt from the induction hypotheses where the other program
has the same head, and the given derivation elsewhere. -/
local macro "zip_rule " rebuilt:term " | " original:term : tactic =>
  `(tactic| (cases other <;> simp only [Expr.zipSites] <;>
      first | exact $rebuilt | exact $original))

set_option hygiene false in
/-- A typing rule of a site with one operand: the site stays, or becomes a mean. -/
local macro "zip_site " sample:term " | " mean:term " | " original:term : tactic =>
  `(tactic| (cases other <;> simp only [Expr.zipSites] <;> first
      | exact $original
      | (rename_i action _
         rcases action with (_ | _) | _ <;> first | exact $sample | exact $mean)))

set_option hygiene false in
/-- A typing rule of a site with two operands. -/
local macro "zip_site₂ " sample:term " | " mean:term " | " original:term : tactic =>
  `(tactic| (cases other <;> simp only [Expr.zipSites] <;> first
      | exact $original
      | (rename_i action _ _
         rcases action with (_ | _) | _ <;> first | exact $sample | exact $mean)))

/-- A typed program stays typed when sample sites become means. -/
theorem typed_meansWhere {rule : Bool} {context : List Ty} {program : Expr} {ty : Ty}
    (typed : TypedWith rule context program ty) (other : Expr) :
    TypedWith rule context (program.meansWhere other) ty := by
  unfold Expr.meansWhere
  induction typed generalizing other with
  | sub _ sub ih => exact (ih other).sub sub
  | bvar h => zip_rule .bvar h | .bvar h
  | reject => zip_rule .reject | .reject
  | unit => zip_rule .unit | .unit
  | bool => zip_rule .bool | .bool
  | real => zip_rule .real | .real
  | nil => zip_rule .nil | .nil
  | lam h ih => zip_rule .lam (ih _) | .lam h
  | fix h ih => zip_rule .fix (ih _) | .fix h
  | app hf hx ihf ihx => zip_rule .app (ihf _) (ihx _) | .app hf hx
  | pair hl hr ihl ihr => zip_rule .pair (ihl _) (ihr _) | .pair hl hr
  | fst h ih => zip_rule .fst (ih _) | .fst h
  | snd h ih => zip_rule .snd (ih _) | .snd h
  | inl h ih => zip_rule .inl (ih _) | .inl h
  | inr h ih => zip_rule .inr (ih _) | .inr h
  | matchSum hs hl hr ihs ihl ihr =>
    zip_rule .matchSum (ihs _) (ihl _) (ihr _) | .matchSum hs hl hr
  | cons hh ht ihh iht => zip_rule .cons (ihh _) (iht _) | .cons hh ht
  | matchList hs hn hc ihs ihn ihc =>
    zip_rule .matchList (ihs _) (ihn _) (ihc _) | .matchList hs hn hc
  | ite hc ht he ihc iht ihe => zip_rule .ite (ihc _) (iht _) (ihe _) | .ite hc ht he
  | letE hv hb ihv ihb => zip_rule .letE (ihv _) (ihb _) | .letE hv hb
  | neg h ih => zip_rule .neg (ih _) | .neg h
  | add hl hr ihl ihr => zip_rule .add (ihl _) (ihr _) | .add hl hr
  | mul hl hr ihl ihr => zip_rule .mul (ihl _) (ihr _) | .mul hl hr
  | mulRight symmetric hl hr ihl ihr =>
    zip_rule .mulRight symmetric (ihl _) (ihr _) | .mulRight symmetric hl hr
  | div hl hr ihl ihr => zip_rule .div (ihl _) (ihr _) | .div hl hr
  | lt hl hr ihl ihr => zip_rule .lt (ihl _) (ihr _) | .lt hl hr
  | uniform hl hr ihl ihr =>
    zip_site₂ .uniform (ihl _) (ihr _) | .uniformMean (ihl _) (ihr _) | .uniform hl hr
  | uniformMean hl hr ihl ihr =>
    zip_site₂ .uniformMean (ihl _) (ihr _) | .uniformMean (ihl _) (ihr _) | .uniformMean hl hr
  | gaussian hl hr ihl ihr =>
    zip_site₂ .gaussian (ihl _) (ihr _) | .gaussianMean (ihl _) (ihr _) | .gaussian hl hr
  | gaussianMean hl hr ihl ihr =>
    zip_site₂ .gaussianMean (ihl _) (ihr _) | .gaussianMean (ihl _) (ihr _) | .gaussianMean hl hr
  | poisson h ih => zip_site .poisson (ih _) | .poissonMean (ih _) | .poisson h
  | poissonMean h ih => zip_site .poissonMean (ih _) | .poissonMean (ih _) | .poissonMean h
  | discrete h ih => zip_site .discrete (ih _) | .discreteMean (ih _) | .discrete h
  | discreteMean h ih => zip_site .discreteMean (ih _) | .discreteMean (ih _) | .discreteMean h
  | bernoulli h ih => zip_site .bernoulli (ih _) | .bernoulliMean (ih _) | .bernoulli h
  | bernoulliMean h ih =>
    zip_site .bernoulliMean (ih _) | .bernoulliMean (ih _) | .bernoulliMean h
  | exponential h ih => zip_site .exponential (ih _) | .exponentialMean (ih _) | .exponential h
  | exponentialMean h ih =>
    zip_site .exponentialMean (ih _) | .exponentialMean (ih _) | .exponentialMean h
  | beta hl hr ihl ihr =>
    zip_site₂ .beta (ihl _) (ihr _) | .betaMean (ihl _) (ihr _) | .beta hl hr
  | betaMean hl hr ihl ihr =>
    zip_site₂ .betaMean (ihl _) (ihr _) | .betaMean (ihl _) (ihr _) | .betaMean hl hr
  | gamma hl hr ihl ihr =>
    zip_site₂ .gamma (ihl _) (ihr _) | .gammaMean (ihl _) (ihr _) | .gamma hl hr
  | gammaMean hl hr ihl ihr =>
    zip_site₂ .gammaMean (ihl _) (ihr _) | .gammaMean (ihl _) (ihr _) | .gammaMean hl hr

theorem forget_join_site (action other : DistributionAction) :
    (action.join other).forget = action.forget := by
  rcases action with (_ | _) | _ <;> rcases other with (_ | _) | _ <;> rfl

theorem forget_meanWhere_site {action other : DistributionAction}
    (same : other.forget = action.forget) :
    (action.meanWhere other).forget = other.determinize.forget := by
  rcases action with (_ | _) | _ <;> rcases other with (_ | _) | _ <;> first | rfl | cases same

theorem determinize_meanWhere_site {action other : DistributionAction}
    (same : other.forget = action.forget) :
    (action.meanWhere other).determinize = (other.join action).determinize := by
  rcases action with (_ | _) | _ <;> rcases other with (_ | _) | _ <;> first | rfl | cases same

/-- The join of two annotations is an annotation of the same program. -/
theorem forget_join (left right : Expr) : (left.join right).forget = left.forget := by
  unfold Expr.join
  induction left generalizing right <;> cases right <;> try rfl
  all_goals simp_all [Expr.forget, Expr.map, Expr.zipSites, forget_join_site]

set_option maxHeartbeats 1000000 in
-- One `simp_all` for each constructor of a program.
/-- What is left of an annotation after another has been determinized is an annotation of the
determinized program. -/
theorem forget_meansWhere {program other : Expr} (same : Relabels other program) :
    (program.meansWhere other).forget = other.determinize.forget := by
  unfold Relabels at same
  unfold Expr.meansWhere
  induction other generalizing program <;> cases program <;>
    first | rfl | (cases same; done) | skip
  all_goals
    simp_all [Expr.forget, Expr.map, Expr.zipSites, Expr.determinize, forget_meanWhere_site]

set_option maxHeartbeats 1000000 in
-- One `simp_all` for each constructor of a program.
/-- Determinizing what is left of an annotation yields the means of the join. -/
theorem determinize_meansWhere {program other : Expr} (same : Relabels other program) :
    (program.meansWhere other).determinize = (other.join program).determinize := by
  unfold Relabels at same
  unfold Expr.meansWhere Expr.join
  induction other generalizing program <;> cases program <;>
    first | rfl | (cases same; done) | skip
  all_goals
    simp_all [Expr.forget, Expr.map, Expr.zipSites, Expr.determinize,
      determinize_meanWhere_site]

/-- After any annotation has been determinized, a typed one can still be: a round leads to the
means of their join. -/
theorem round_after {first second : Expr} (same : Relabels first second)
    (typed : Typed [] second (.float .E)) (target : Expr)
    (rest : Rounds (first.join second).determinize target) :
    Rounds first.determinize target :=
  .round (annotated := second.meansWhere first) (forget_meansWhere same).symm
    (typed_meansWhere typed first) (determinize_meansWhere same ▸ rest)

theorem rounds_join (first : Expr) (rest : List Expr)
    (typed : ∀ annotation ∈ rest, Relabels first annotation ∧ Typed [] annotation (.float .E)) :
    Rounds first.determinize (rest.foldl Expr.join first).determinize := by
  induction rest generalizing first with
  | nil => exact .done rfl
  | cons second rest ih =>
    obtain ⟨same, secondTyped⟩ := typed second (List.mem_cons_self ..)
    refine round_after same secondTyped _ (ih (first.join second) fun annotation member ↦ ?_)
    obtain ⟨same', annotationTyped⟩ := typed annotation (List.mem_cons_of_mem _ member)
    exact ⟨(forget_join first second).trans same', annotationTyped⟩

/-- Typed annotations of one program: rounds lead from the program to the means of all the
sites that are E in any of them. -/
theorem rounds_of_annotations (source first : Expr) (rest : List Expr)
    (typed : ∀ annotation ∈ first :: rest,
      Relabels source annotation ∧ Typed [] annotation (.float .E)) :
    Rounds source (rest.foldl Expr.join first).determinize := by
  obtain ⟨same, firstTyped⟩ := typed first (List.mem_cons_self ..)
  refine .round same firstTyped (rounds_join first rest fun annotation member ↦ ?_)
  obtain ⟨same', annotationTyped⟩ := typed annotation (List.mem_cons_of_mem _ member)
  exact ⟨same.symm.trans same', annotationTyped⟩

end Determinize.Proof.Rounds
