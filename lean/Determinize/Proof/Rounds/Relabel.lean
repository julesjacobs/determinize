import Determinize.Spec.Rounds

/-!
# The semantics does not depend on the affinities of samples

`reduce` reads the affinity of a sample only to label its action; the fibers of a G and of an E
sample are equal. Hence forgetting the affinities commutes with reduction, and the output law,
the divergence probability and domain safety of a program are those of its forgetful image.
-/

namespace Determinize.Proof.Rounds

open MeasureTheory ProbabilityTheory
open Determinize.Spec.Paper

local notation "forgetSites" => Expr.map (Literal := ℝ) (Literal' := ℝ) id DistributionAction.forget

theorem forget_eq (expression : Expr) : expression.forget = forgetSites expression := rfl

theorem forget_shift (amount cutoff : Nat) (expression : Expr) :
    forgetSites (expression.shift amount cutoff) =
      (forgetSites expression).shift amount cutoff := by
  induction sizeEq : sizeOf expression using Nat.strong_induction_on
      generalizing expression cutoff with
  | h size ih =>
    have recurse (child : Expr) (childCutoff : Nat)
        (smaller : sizeOf child < sizeOf expression) :
        forgetSites (child.shift amount childCutoff) =
          (forgetSites child).shift amount childCutoff :=
      ih (sizeOf child) (sizeEq ▸ smaller) childCutoff child rfl
    cases expression
    all_goals
      simp (disch := simp_wf <;> omega) only [Expr.shift, Expr.mapVars, Expr.map, recurse, id_eq]

theorem forget_substAt (depth : Nat) (replacement expression : Expr) :
    forgetSites (Expr.substAt depth replacement expression) =
      Expr.substAt depth (forgetSites replacement) (forgetSites expression) := by
  induction sizeEq : sizeOf expression using Nat.strong_induction_on
      generalizing expression depth with
  | h size ih =>
    have recurse (child : Expr) (childDepth : Nat)
        (smaller : sizeOf child < sizeOf expression) :
        forgetSites (Expr.substAt childDepth replacement child) =
          Expr.substAt childDepth (forgetSites replacement) (forgetSites child) :=
      ih (sizeOf child) (by rwa [← sizeEq]) childDepth child rfl
    cases expression with
    | bvar index =>
      simp only [Expr.substAt, Expr.mapVars, Expr.map]
      split <;> simp_all only [Expr.map, forget_shift]
    | _ =>
      simp (disch := simp_wf <;> omega) only
        [Expr.substAt, Expr.mapVars, Expr.map, recurse, id_eq]

theorem forget_substHead (body replacement : Expr) :
    forgetSites (body.substHead replacement) =
      (forgetSites body).substHead (forgetSites replacement) :=
  forget_substAt 0 replacement body

theorem forget_substTwo (body argument function : Expr) :
    forgetSites (body.substTwo argument function) =
      (forgetSites body).substTwo (forgetSites argument) (forgetSites function) := by
  simp only [Expr.substTwo, forget_substAt]

@[simp] theorem forget_isValue (expression : Expr) :
    (forgetSites expression).isValue = expression.isValue := by
  induction expression <;> simp_all [Expr.map, Expr.isValue]

@[simp] theorem forget_realValue? (expression : Expr) :
    realValue? (forgetSites expression) = realValue? expression := by
  cases expression <;> simp [Expr.map, realValue?]

@[simp] theorem forget_realListValue? (expression : Expr) :
    realListValue? (forgetSites expression) = realListValue? expression := by
  induction expression <;> simp_all [Expr.map, realListValue?]

/-- An action without the affinities of the samples in its label and its successors. -/
def forgetAction : Action → Action
  | .next expression => .next (forgetSites expression)
  | .sample site fiber continuation =>
    .sample (site.1.forget, site.2) fiber fun value ↦ forgetSites (continuation value)
  | .stuck => .stuck

theorem forgetAction_wrap (context context' : Expr → Expr)
    (commute : ∀ expression, forgetSites (context expression) = context' (forgetSites expression))
    (action : Action) :
    forgetAction (action.wrap context) = (forgetAction action).wrap context' := by
  cases action <;> simp [forgetAction, Action.wrap, commute, Function.comp_def]

@[simp] theorem uniformFiber_forget (action : DistributionAction) :
    uniformFiber action.forget = uniformFiber action := by
  cases action <;> rfl

@[simp] theorem gaussianFiber_forget (action : DistributionAction) :
    gaussianFiber action.forget = gaussianFiber action := by
  cases action <;> rfl

@[simp] theorem poissonFiber_forget (action : DistributionAction) :
    poissonFiber action.forget = poissonFiber action := by
  cases action <;> rfl

@[simp] theorem discreteFiber_forget (action : DistributionAction) :
    discreteFiber action.forget = discreteFiber action := by
  cases action <;> rfl

@[simp] theorem bernoulliFiber_forget (action : DistributionAction) :
    bernoulliFiber action.forget = bernoulliFiber action := by
  cases action <;> rfl

@[simp] theorem exponentialFiber_forget (action : DistributionAction) :
    exponentialFiber action.forget = exponentialFiber action := by
  cases action <;> rfl

@[simp] theorem betaFiber_forget (action : DistributionAction) :
    betaFiber action.forget = betaFiber action := by
  cases action <;> rfl

@[simp] theorem gammaFiber_forget (action : DistributionAction) :
    gammaFiber action.forget = gammaFiber action := by
  cases action <;> rfl

/-- Forgetting the affinities commutes with reduction. -/
theorem reduce_forget (expression : Expr) :
    reduce (forgetSites expression) = forgetAction (reduce expression) := by
  induction expression with
  | bvar | reject | unit | bool | real | lam | fix | nil =>
    simp [Expr.map, reduce, forgetAction]
  | pair left right ihl ihr =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · simp [forgetAction, Expr.map]
    · rw [ihr, forgetAction_wrap]; intro next; simp [Expr.map]
    · rw [ihl, forgetAction_wrap]; intro next; simp [Expr.map]
  | cons left right ihl ihr =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · simp [forgetAction, Expr.map]
    · rw [ihr, forgetAction_wrap]; intro next; simp [Expr.map]
    · rw [ihl, forgetAction_wrap]; intro next; simp [Expr.map]
  | inl operand ih | inr operand ih =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · simp [forgetAction, Expr.map]
    · rw [ih, forgetAction_wrap]; intro next; simp [Expr.map]
  | app function argument ihf iha =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · cases function <;>
        simp [forgetAction, Expr.map, forget_substHead, forget_substTwo]
    · rw [iha, forgetAction_wrap]; intro next; simp [Expr.map]
    · rw [ihf, forgetAction_wrap]; intro next; simp [Expr.map]
  | fst pair ih | snd pair ih =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · cases pair <;> simp [forgetAction, Expr.map]
    · rw [ih, forgetAction_wrap]; intro next; simp [Expr.map]
  | matchSum scrutinee left right ihs _ _ =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · cases scrutinee <;> simp [forgetAction, Expr.map, forget_substHead]
    · rw [ihs, forgetAction_wrap]; intro next; simp [Expr.map]
  | matchList scrutinee nilCase consCase ihs _ _ =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · cases scrutinee <;> simp [forgetAction, Expr.map, forget_substTwo]
    · rw [ihs, forgetAction_wrap]; intro next; simp [Expr.map]
  | ite condition thenBranch elseBranch ihc _ _ =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · cases condition with
      | bool value => cases value <;> simp [forgetAction, Expr.map]
      | _ => simp [forgetAction, Expr.map]
    · rw [ihc, forgetAction_wrap]; intro next; simp [Expr.map]
  | letE value body ihv _ =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · simp [forgetAction, forget_substHead]
    · rw [ihv, forgetAction_wrap]; intro next; simp [Expr.map]
  | neg body ih =>
    simp only [Expr.map, reduce, forget_isValue]
    split_ifs
    · cases body <;> simp [forgetAction, Expr.map]
    · rw [ih, forgetAction_wrap]; intro next; simp [Expr.map]
  | add left right ihl ihr | mul left right ihl ihr | div left right ihl ihr
  | lt left right ihl ihr =>
    simp only [Expr.map, reduce, forget_isValue, forget_realValue?]
    split_ifs
    · cases realValue? left <;> cases realValue? right <;> simp [forgetAction, Expr.map]
      try split_ifs <;> simp [Expr.map]
    · rw [ihr, forgetAction_wrap]; intro next; simp [Expr.map]
    · rw [ihl, forgetAction_wrap]; intro next; simp [Expr.map]
  | uniform action left right ihl ihr | gaussian action left right ihl ihr
  | beta action left right ihl ihr | gamma action left right ihl ihr =>
    simp only [Expr.map, reduce, forget_isValue, forget_realValue?]
    split_ifs
    · cases realValue? left <;> cases realValue? right <;>
        simp [forgetAction, Expr.map]
    · rw [ihr, forgetAction_wrap]; intro next; simp [Expr.map]
    · rw [ihl, forgetAction_wrap]; intro next; simp [Expr.map]
  | poisson action operand ih | bernoulli action operand ih | exponential action operand ih =>
    simp only [Expr.map, reduce, forget_isValue, forget_realValue?]
    split_ifs
    · cases realValue? operand <;> simp [forgetAction, Expr.map]
    · rw [ih, forgetAction_wrap]; intro next; simp [Expr.map]
  | discrete action operand ih =>
    simp only [Expr.map, reduce, forget_isValue, forget_realListValue?]
    split_ifs
    · cases realListValue? operand <;> simp [forgetAction, Expr.map]
    · rw [ih, forgetAction_wrap]; intro next; simp [Expr.map]

theorem outputMeasureAt_forget (depth : Nat) (expression : Expr) :
    outputMeasureAt depth (forgetSites expression) = outputMeasureAt depth expression := by
  induction depth generalizing expression with
  | zero => cases expression <;> simp [Expr.map, outputMeasureAt]
  | succ depth ih =>
    rw [outputMeasureAt, outputMeasureAt, forget_isValue, reduce_forget]
    cases reduce expression <;> simp [forgetAction, ih]

theorem runningProbabilityAt_forget (depth : Nat) (expression : Expr) :
    runningProbabilityAt depth (forgetSites expression) =
      runningProbabilityAt depth expression := by
  induction depth generalizing expression with
  | zero => simp [runningProbabilityAt]
  | succ depth ih =>
    rw [runningProbabilityAt, runningProbabilityAt, forget_isValue, reduce_forget]
    cases reduce expression <;> simp [forgetAction, ih]

theorem domainSafeAt_forget (fuel : Nat) (expression : Expr) :
    DomainSafeAt fuel (forgetSites expression) ↔ DomainSafeAt fuel expression := by
  induction fuel generalizing expression with
  | zero => simp [DomainSafeAt]
  | succ fuel ih =>
    rw [DomainSafeAt, DomainSafeAt, forget_isValue, reduce_forget]
    cases reduce expression <;> simp [forgetAction, ih]

theorem bigStepMeasure_forget (program : Expr) :
    bigStepMeasure program.forget = bigStepMeasure program := by
  simp only [bigStepMeasure, forget_eq, outputMeasureAt_forget]

theorem divergenceProbability_forget (program : Expr) :
    divergenceProbability program.forget = divergenceProbability program := by
  simp only [divergenceProbability, forget_eq, runningProbabilityAt_forget]

theorem domainSafe_forget (program : Expr) :
    DomainSafe program.forget ↔ DomainSafe program := by
  simp only [DomainSafe, forget_eq, domainSafeAt_forget]

/-- Annotations of the same program have the same output law. -/
theorem relabels_bigStepMeasure_eq {left right : Expr} (same : Relabels left right) :
    bigStepMeasure left = bigStepMeasure right := by
  rw [← bigStepMeasure_forget left, same, bigStepMeasure_forget]

theorem relabels_divergenceProbability_eq {left right : Expr} (same : Relabels left right) :
    divergenceProbability left = divergenceProbability right := by
  rw [← divergenceProbability_forget left, same, divergenceProbability_forget]

theorem relabels_domainSafe_iff {left right : Expr} (same : Relabels left right) :
    DomainSafe left ↔ DomainSafe right := by
  rw [← domainSafe_forget left, same, domainSafe_forget]

end Determinize.Proof.Rounds
