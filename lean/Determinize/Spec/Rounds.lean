import Determinize.Spec.Semantics

/-!
# Repeated determinization

The symmetric product rule of `Typed` asks for one G factor, whichever. Under it a program
need not have a greatest typed annotation: in `uniform(0, 1) * uniform(1, 2)` either draw may
be E, but not both. Determinization can instead be repeated. A round annotates the sample sites
of a program such that it is typed, and determinizes it. The means it leaves behind are typed
G when their parameters are, so sites that had to stay G in one round may be E in the next.

`Rounds source target` holds when rounds lead from `source` to `target`. The theorems on a
single determinization extend to it (`Theorems.rounds_*`). Typed annotations of one program can
always be determinized one after the other (`Theorems.round_after`), so that the sites which are
E in any of them all become means (`Theorems.rounds_of_annotations`).
-/

namespace Determinize.Spec.Paper

/-- A site without the affinity of its sample: every sample is G, a mean stays a mean. -/
def DistributionAction.forget : DistributionAction → DistributionAction
  | .sample _ => .sample .G
  | .mean => .mean

/-- The larger of two affinities in the order `G ≤ E`. -/
def Affinity.join : Affinity → Affinity → Affinity
  | .G, affinity => affinity
  | .E, _ => .E

/-- A sample site is E in the join when it is E on either side. -/
def DistributionAction.join : DistributionAction → DistributionAction → DistributionAction
  | .sample left, .sample right => .sample (left.join right)
  | action, _ => action

/-- The site `action`, or its mean where the site `other` is an E sample. -/
def DistributionAction.meanWhere (action other : DistributionAction) : DistributionAction :=
  match other with
  | .sample .E => .mean
  | _ => action

namespace Expr

/-- Combine the sites of two programs of the same shape with `site`. Where the shapes differ,
the result is the first program. -/
def zipSites (site : DistributionAction → DistributionAction → DistributionAction) :
    Expr → Expr → Expr
  | .lam body, .lam body' => .lam (zipSites site body body')
  | .fix body, .fix body' => .fix (zipSites site body body')
  | .app function argument, .app function' argument' =>
    .app (zipSites site function function') (zipSites site argument argument')
  | .pair left right, .pair left' right' =>
    .pair (zipSites site left left') (zipSites site right right')
  | .fst operand, .fst operand' => .fst (zipSites site operand operand')
  | .snd operand, .snd operand' => .snd (zipSites site operand operand')
  | .inl operand, .inl operand' => .inl (zipSites site operand operand')
  | .inr operand, .inr operand' => .inr (zipSites site operand operand')
  | .matchSum scrutinee left right, .matchSum scrutinee' left' right' =>
    .matchSum (zipSites site scrutinee scrutinee') (zipSites site left left')
      (zipSites site right right')
  | .cons head tail, .cons head' tail' =>
    .cons (zipSites site head head') (zipSites site tail tail')
  | .matchList scrutinee nilCase consCase, .matchList scrutinee' nilCase' consCase' =>
    .matchList (zipSites site scrutinee scrutinee') (zipSites site nilCase nilCase')
      (zipSites site consCase consCase')
  | .ite condition thenBranch elseBranch, .ite condition' thenBranch' elseBranch' =>
    .ite (zipSites site condition condition') (zipSites site thenBranch thenBranch')
      (zipSites site elseBranch elseBranch')
  | .letE value body, .letE value' body' =>
    .letE (zipSites site value value') (zipSites site body body')
  | .neg body, .neg body' => .neg (zipSites site body body')
  | .add left right, .add left' right' =>
    .add (zipSites site left left') (zipSites site right right')
  | .mul left right, .mul left' right' =>
    .mul (zipSites site left left') (zipSites site right right')
  | .div left right, .div left' right' =>
    .div (zipSites site left left') (zipSites site right right')
  | .lt left right, .lt left' right' =>
    .lt (zipSites site left left') (zipSites site right right')
  | .uniform action lower upper, .uniform action' lower' upper' =>
    .uniform (site action action') (zipSites site lower lower') (zipSites site upper upper')
  | .gaussian action mean variance, .gaussian action' mean' variance' =>
    .gaussian (site action action') (zipSites site mean mean')
      (zipSites site variance variance')
  | .poisson action rate, .poisson action' rate' =>
    .poisson (site action action') (zipSites site rate rate')
  | .discrete action probabilities, .discrete action' probabilities' =>
    .discrete (site action action') (zipSites site probabilities probabilities')
  | .bernoulli action probability, .bernoulli action' probability' =>
    .bernoulli (site action action') (zipSites site probability probability')
  | .exponential action rate, .exponential action' rate' =>
    .exponential (site action action') (zipSites site rate rate')
  | .beta action alpha betaArg, .beta action' alpha' betaArg' =>
    .beta (site action action') (zipSites site alpha alpha') (zipSites site betaArg betaArg')
  | .gamma action shape rate, .gamma action' shape' rate' =>
    .gamma (site action action') (zipSites site shape shape') (zipSites site rate rate')
  | expression, _ => expression

/-- The program without the affinities of its samples. -/
def forget (program : Expr) : Expr := program.map id DistributionAction.forget

/-- Two annotations of one program: a sample site is E where it is E in either. -/
def join (left right : Expr) : Expr := zipSites DistributionAction.join left right

/-- `program`, with the mean at every site that is an E sample in `other`: what is left of the
annotation `program` once `other` has been determinized. -/
def meansWhere (program other : Expr) : Expr :=
  zipSites DistributionAction.meanWhere program other

end Expr

/-- The two programs differ only in the affinities of their samples: they are annotations of
the same program. The semantics does not depend on these affinities
(`Theorems.relabelling_preserves_semantics`). -/
def Relabels (left right : Expr) : Prop := left.forget = right.forget

/-- Rounds of determinization lead from `source` to `target`. Each round annotates the samples
of the program it starts from such that the program is typed, and determinizes it. -/
inductive Rounds : Expr → Expr → Prop
  | done : Relabels source target → Rounds source target
  | round : Relabels source annotated → Typed [] annotated (.float .E) →
      Rounds annotated.determinize target → Rounds source target

end Determinize.Spec.Paper
