import Determinize.Spec.Primitives
import Determinize.Spec.Types
import Mathlib.Tactic.DeriveCountable

/-!
# Reviewer-facing paper syntax

Only sample sites carry affinity labels; subtyping is silent; literals and arithmetic
are unannotated, as in the paper's grammar, and a literal types at either affinity. Types are
assigned separately by `Typed`; no expression constructor contains a type annotation.
Each primitive distribution is its own constructor with the paper's operands and a site. In
the paper syntax (`Expr` with its default parameters), a site samples with an E/G affinity or
computes the primitive’s mean without an affinity annotation. Programs may contain both sampling
and mean sites; their operands may be arbitrary expressions. `Spec/Frontend.lean` reuses the
constructors with rational literals and other sites for the programs of the front end.
-/

namespace Determinize.Spec.Paper

/-- Untyped paper expressions with de Bruijn variables. `Site` is the annotation of a
primitive distribution; in the paper syntax it is a `DistributionAction`. -/
inductive Expr (Literal : Type := ℝ) (Site : Type := DistributionAction) where
  | bvar (index : Nat)
  | reject
  | unit | bool (value : Bool) | real (value : Literal)
  | lam (body : Expr Literal Site)
  | fix (body : Expr Literal Site)
  | app (function argument : Expr Literal Site)
  | pair (left right : Expr Literal Site) | fst (pair : Expr Literal Site)
  | snd (pair : Expr Literal Site) | inl (operand : Expr Literal Site)
  | inr (operand : Expr Literal Site)
  | matchSum (scrutinee left right : Expr Literal Site)
  | nil | cons (head tail : Expr Literal Site)
  | matchList (scrutinee nilCase consCase : Expr Literal Site)
  | ite (condition thenBranch elseBranch : Expr Literal Site)
  | letE (value body : Expr Literal Site)
  | neg (body : Expr Literal Site)
  | add (left right : Expr Literal Site) | mul (left right : Expr Literal Site)
  | div (left right : Expr Literal Site) | lt (left right : Expr Literal Site)
  | uniform (site : Site) (lower upper : Expr Literal Site)
  | gaussian (site : Site) (mean variance : Expr Literal Site)
  | poisson (site : Site) (rate : Expr Literal Site)
  | discrete (site : Site) (probabilities : Expr Literal Site)
  | bernoulli (site : Site) (probability : Expr Literal Site)
  | exponential (site : Site) (rate : Expr Literal Site)
  | beta (site : Site) (alpha beta : Expr Literal Site)
  | gamma (site : Site) (shape rate : Expr Literal Site)

deriving instance Repr, DecidableEq, Inhabited for Expr

namespace Expr

/-- Whether an expression is a value: a literal, a function, the empty list, or a pair,
injection or list cell of values. -/
def isValue {Literal : Type} : Expr Literal → Bool
  | .unit | .bool _ | .real _ | .lam _ | .fix _ | .nil => true
  | .pair left right | .cons left right => left.isValue && right.isValue
  | .inl operand | .inr operand => operand.isValue
  | _ => false

/-- Apply `replace depth index` to variables, increasing `depth` beneath binders. -/
def mapVars {Literal Site : Type} (replace : Nat → Nat → Expr Literal Site) (depth : Nat) :
    Expr Literal Site → Expr Literal Site
  | .bvar index => replace depth index
  | .unit => .unit
  | .reject => .reject
  | .discrete action d => .discrete action (d.mapVars replace depth)
  | .bool value => .bool value
  | .real value => .real value
  | .lam body => .lam (body.mapVars replace (depth + 1))
  | .fix body => .fix (body.mapVars replace (depth + 2))
  | .app f x => .app (f.mapVars replace depth) (x.mapVars replace depth)
  | .pair l r => .pair (l.mapVars replace depth) (r.mapVars replace depth)
  | .fst x => .fst (x.mapVars replace depth)
  | .snd x => .snd (x.mapVars replace depth)
  | .inl x => .inl (x.mapVars replace depth)
  | .inr x => .inr (x.mapVars replace depth)
  | .matchSum x l r => .matchSum (x.mapVars replace depth)
      (l.mapVars replace (depth + 1)) (r.mapVars replace (depth + 1))
  | .nil => .nil
  | .cons h t => .cons (h.mapVars replace depth) (t.mapVars replace depth)
  | .matchList x n c => .matchList (x.mapVars replace depth)
      (n.mapVars replace depth) (c.mapVars replace (depth + 2))
  | .ite c t e => .ite (c.mapVars replace depth) (t.mapVars replace depth)
      (e.mapVars replace depth)
  | .letE x b => .letE (x.mapVars replace depth)
      (b.mapVars replace (depth + 1))
  | .neg x => .neg (x.mapVars replace depth)
  | .add l r => .add (l.mapVars replace depth) (r.mapVars replace depth)
  | .mul l r => .mul (l.mapVars replace depth) (r.mapVars replace depth)
  | .div l r => .div (l.mapVars replace depth) (r.mapVars replace depth)
  | .lt l r => .lt (l.mapVars replace depth) (r.mapVars replace depth)
  | .uniform k l r => .uniform k (l.mapVars replace depth) (r.mapVars replace depth)
  | .gaussian k l r => .gaussian k (l.mapVars replace depth) (r.mapVars replace depth)
  | .poisson k x => .poisson k (x.mapVars replace depth)
  | .bernoulli k x => .bernoulli k (x.mapVars replace depth)
  | .exponential k x => .exponential k (x.mapVars replace depth)
  | .beta k l r => .beta k (l.mapVars replace depth) (r.mapVars replace depth)
  | .gamma k l r => .gamma k (l.mapVars replace depth) (r.mapVars replace depth)

/-- Add `amount` to every variable index that is at least `cutoff`. -/
abbrev shift {Literal Site : Type} (amount cutoff : Nat) : Expr Literal Site → Expr Literal Site :=
  mapVars (fun cutoff index ↦ .bvar (if cutoff ≤ index then index + amount else index)) cutoff

/-- Substitute `replacement` for the variable `depth` and lower the indices above it. -/
abbrev substAt {Literal Site : Type} (depth : Nat) (replacement : Expr Literal Site) :
    Expr Literal Site → Expr Literal Site :=
  mapVars (fun depth index ↦ if index = depth then replacement.shift depth 0
    else .bvar (if depth < index then index - 1 else index)) depth

/-- Substitute `replacement` for the innermost variable of `body`. -/
def substHead {Literal Site : Type} (body replacement : Expr Literal Site) : Expr Literal Site :=
  substAt 0 replacement body

/-- Substitute `argument` for the innermost variable of `body` and `function` for the next one,
as when a recursive function is applied. -/
def substTwo {Literal Site : Type} (body argument function : Expr Literal Site) :
    Expr Literal Site :=
  substAt 0 argument (substAt 1 function body)

/-- Replace E stochastic samples by their atomic means. -/
def determinize {Literal : Type} : Expr Literal → Expr Literal
  | .bvar index => .bvar index
  | .unit => .unit
  | .reject => .reject
  | .bool value => .bool value
  | .real value => .real value
  | .lam body => .lam body.determinize
  | .fix body => .fix body.determinize
  | .app function argument => .app function.determinize argument.determinize
  | .pair left right => .pair left.determinize right.determinize
  | .fst pairValue => .fst pairValue.determinize
  | .snd pairValue => .snd pairValue.determinize
  | .inl operand => .inl operand.determinize
  | .inr operand => .inr operand.determinize
  | .matchSum scrutinee left right =>
    .matchSum scrutinee.determinize left.determinize right.determinize
  | .nil => .nil
  | .cons head tail => .cons head.determinize tail.determinize
  | .matchList scrutinee nilCase consCase =>
    .matchList scrutinee.determinize nilCase.determinize consCase.determinize
  | .ite condition thenBranch elseBranch =>
    .ite condition.determinize thenBranch.determinize elseBranch.determinize
  | .letE value body => .letE value.determinize body.determinize
  | .neg body => .neg body.determinize
  | .add left right => .add left.determinize right.determinize
  | .mul left right => .mul left.determinize right.determinize
  | .div left right => .div left.determinize right.determinize
  | .lt left right => .lt left.determinize right.determinize
  | .uniform action lower upper =>
    .uniform action.determinize lower.determinize upper.determinize
  | .gaussian action mean variance =>
    .gaussian action.determinize mean.determinize variance.determinize
  | .poisson action rate => .poisson action.determinize rate.determinize
  | .bernoulli action probability => .bernoulli action.determinize probability.determinize
  | .discrete action d => .discrete action.determinize d.determinize
  | .exponential action rate =>
    .exponential action.determinize rate.determinize
  | .beta action left right =>
    .beta action.determinize left.determinize right.determinize
  | .gamma action shape rate =>
    .gamma action.determinize shape.determinize rate.determinize

/-- Apply `literal` to every literal and `site` to every site. -/
def map {Literal Literal' Site Site' : Type} (literal : Literal → Literal') (site : Site → Site') :
    Expr Literal Site → Expr Literal' Site'
  | .bvar index => .bvar index
  | .unit => .unit
  | .reject => .reject
  | .bool value => .bool value
  | .real value => .real (literal value)
  | .lam body => .lam (body.map literal site)
  | .fix body => .fix (body.map literal site)
  | .app function argument => .app (function.map literal site) (argument.map literal site)
  | .pair left right => .pair (left.map literal site) (right.map literal site)
  | .fst pairValue => .fst (pairValue.map literal site)
  | .snd pairValue => .snd (pairValue.map literal site)
  | .inl value => .inl (value.map literal site)
  | .inr value => .inr (value.map literal site)
  | .matchSum scrutinee left right =>
    .matchSum (scrutinee.map literal site) (left.map literal site) (right.map literal site)
  | .nil => .nil
  | .cons head tail => .cons (head.map literal site) (tail.map literal site)
  | .matchList scrutinee nilCase consCase =>
    .matchList (scrutinee.map literal site) (nilCase.map literal site) (consCase.map literal site)
  | .ite condition thenBranch elseBranch =>
    .ite (condition.map literal site) (thenBranch.map literal site) (elseBranch.map literal site)
  | .letE value body => .letE (value.map literal site) (body.map literal site)
  | .neg body => .neg (body.map literal site)
  | .add left right => .add (left.map literal site) (right.map literal site)
  | .mul left right => .mul (left.map literal site) (right.map literal site)
  | .div left right => .div (left.map literal site) (right.map literal site)
  | .lt left right => .lt (left.map literal site) (right.map literal site)
  | .uniform s lower upper => .uniform (site s) (lower.map literal site) (upper.map literal site)
  | .gaussian s mean variance =>
    .gaussian (site s) (mean.map literal site) (variance.map literal site)
  | .poisson s rate => .poisson (site s) (rate.map literal site)
  | .discrete s probabilities => .discrete (site s) (probabilities.map literal site)
  | .bernoulli s probability => .bernoulli (site s) (probability.map literal site)
  | .exponential s rate => .exponential (site s) (rate.map literal site)
  | .beta s alpha betaArg => .beta (site s) (alpha.map literal site) (betaArg.map literal site)
  | .gamma s shape rate => .gamma (site s) (shape.map literal site) (rate.map literal site)

end Expr

/-- Typing of de Bruijn variables in a paper context. -/
inductive HasVar : List Ty → Nat → Ty → Prop
  | head : HasVar (ty :: context) 0 ty
  | tail : HasVar context index ty → HasVar (head :: context) (index + 1) ty

/-- Core typing with affinity-annotated sample sites and silent structural subtyping.

The parameter selects the product rules. Every system has `mul`, whose left factor is G. With
`symmetric = true` there is also `mulRight`, whose right factor is G: a product then needs one
G factor, whichever. `Typed` is the symmetric system and `LeftTyped` the one without
`mulRight`. -/
inductive TypedWith (symmetric : Bool) : List Ty → Expr → Ty → Prop
  | bvar : HasVar context index ty → TypedWith symmetric context (.bvar index) ty
  | reject : TypedWith symmetric context .reject ty
  | unit : TypedWith symmetric context .unit .unit
  | bool : TypedWith symmetric context (.bool value) .bool
  | real : TypedWith symmetric context (.real value) (.float affinity)
  | lam : TypedWith symmetric (argument :: context) body result →
      TypedWith symmetric context (.lam body) (.arr argument result)
  | fix : TypedWith symmetric (argument :: .arr argument result :: context) body result →
      TypedWith symmetric context (.fix body) (.arr argument result)
  | app : TypedWith symmetric context function (.arr argument result) →
      TypedWith symmetric context operand argument →
      TypedWith symmetric context (.app function operand) result
  | pair : TypedWith symmetric context left leftTy → TypedWith symmetric context right rightTy →
      TypedWith symmetric context (.pair left right) (.prod leftTy rightTy)
  | fst : TypedWith symmetric context pair (.prod leftTy rightTy) →
      TypedWith symmetric context (.fst pair) leftTy
  | snd : TypedWith symmetric context pair (.prod leftTy rightTy) →
      TypedWith symmetric context (.snd pair) rightTy
  | inl : TypedWith symmetric context operand leftTy →
      TypedWith symmetric context (.inl operand) (.sum leftTy rightTy)
  | inr : TypedWith symmetric context operand rightTy →
      TypedWith symmetric context (.inr operand) (.sum leftTy rightTy)
  | matchSum : TypedWith symmetric context scrutinee (.sum leftTy rightTy) →
      TypedWith symmetric (leftTy :: context) left result →
      TypedWith symmetric (rightTy :: context) right result →
      TypedWith symmetric context (.matchSum scrutinee left right) result
  | nil : TypedWith symmetric context .nil (.list element)
  | cons : TypedWith symmetric context head element →
      TypedWith symmetric context tail (.list element) →
      TypedWith symmetric context (.cons head tail) (.list element)
  | matchList : TypedWith symmetric context scrutinee (.list element) →
      TypedWith symmetric context nilCase result →
      TypedWith symmetric (element :: .list element :: context) consCase result →
      TypedWith symmetric context (.matchList scrutinee nilCase consCase) result
  | ite : TypedWith symmetric context condition .bool →
      TypedWith symmetric context thenBranch result →
      TypedWith symmetric context elseBranch result →
      TypedWith symmetric context (.ite condition thenBranch elseBranch) result
  | letE : TypedWith symmetric context value valueTy →
      TypedWith symmetric (valueTy :: context) body result →
      TypedWith symmetric context (.letE value body) result
  | sub : TypedWith symmetric context value a → Ty.Sub a b → TypedWith symmetric context value b
  | neg : TypedWith symmetric context operand (.float affinity) →
      TypedWith symmetric context (.neg operand) (.float affinity)
  | add : TypedWith symmetric context left (.float affinity) →
      TypedWith symmetric context right (.float affinity) →
      TypedWith symmetric context (.add left right) (.float affinity)
  | mul : TypedWith symmetric context left (.float .G) →
      TypedWith symmetric context right (.float affinity) →
      TypedWith symmetric context (.mul left right) (.float affinity)
  | mulRight : symmetric = true → TypedWith symmetric context left (.float affinity) →
      TypedWith symmetric context right (.float .G) →
      TypedWith symmetric context (.mul left right) (.float affinity)
  | div : TypedWith symmetric context left (.float affinity) →
      TypedWith symmetric context right (.float .G) →
      TypedWith symmetric context (.div left right) (.float affinity)
  | lt : TypedWith symmetric context left (.float .G) →
      TypedWith symmetric context right (.float .G) →
      TypedWith symmetric context (.lt left right) .bool
  | uniform : TypedWith symmetric context lower (.float affinity) →
      TypedWith symmetric context upper (.float affinity) →
      TypedWith symmetric context (.uniform (.sample affinity) lower upper) (.float affinity)
  | uniformMean : TypedWith symmetric context lower (.float affinity) →
      TypedWith symmetric context upper (.float affinity) →
      TypedWith symmetric context (.uniform .mean lower upper) (.float affinity)
  | gaussian : TypedWith symmetric context mean (.float affinity) →
      TypedWith symmetric context variance (.float .G) →
      TypedWith symmetric context (.gaussian (.sample affinity) mean variance) (.float affinity)
  | gaussianMean : TypedWith symmetric context mean (.float affinity) →
      TypedWith symmetric context variance (.float .G) →
      TypedWith symmetric context (.gaussian .mean mean variance) (.float affinity)
  | poisson : TypedWith symmetric context rate (.float affinity) →
      TypedWith symmetric context (.poisson (.sample affinity) rate) (.float affinity)
  | poissonMean : TypedWith symmetric context rate (.float affinity) →
      TypedWith symmetric context (.poisson .mean rate) (.float affinity)
  | discrete : TypedWith symmetric context probabilities (.list (.float affinity)) →
      TypedWith symmetric context (.discrete (.sample affinity) probabilities) (.float affinity)
  | discreteMean : TypedWith symmetric context probabilities (.list (.float affinity)) →
      TypedWith symmetric context (.discrete .mean probabilities) (.float affinity)
  | bernoulli : TypedWith symmetric context probability (.float affinity) →
      TypedWith symmetric context (.bernoulli (.sample affinity) probability) (.float affinity)
  | bernoulliMean : TypedWith symmetric context probability (.float affinity) →
      TypedWith symmetric context (.bernoulli .mean probability) (.float affinity)
  | exponential : TypedWith symmetric context rate (.float .G) →
      TypedWith symmetric context (.exponential (.sample affinity) rate) (.float affinity)
  | exponentialMean : TypedWith symmetric context rate (.float .G) →
      TypedWith symmetric context (.exponential .mean rate) (.float affinity)
  | beta : TypedWith symmetric context alpha (.float .G) →
      TypedWith symmetric context beta (.float .G) →
      TypedWith symmetric context (.beta (.sample affinity) alpha beta) (.float affinity)
  | betaMean : TypedWith symmetric context alpha (.float .G) →
      TypedWith symmetric context beta (.float .G) →
      TypedWith symmetric context (.beta .mean alpha beta) (.float affinity)
  | gamma : TypedWith symmetric context shape (.float affinity) →
      TypedWith symmetric context rate (.float .G) →
      TypedWith symmetric context (.gamma (.sample affinity) shape rate) (.float affinity)
  | gammaMean : TypedWith symmetric context shape (.float affinity) →
      TypedWith symmetric context rate (.float .G) →
      TypedWith symmetric context (.gamma .mean shape rate) (.float affinity)

/-- Typing with the symmetric product rule: a product needs one G factor, whichever. -/
abbrev Typed : List Ty → Expr → Ty → Prop := TypedWith true

/-- Typing whose only product rule requires a G left factor. Affinity inference
(`Spec/Inference.lean`) is stated for this system. -/
abbrev LeftTyped : List Ty → Expr → Ty → Prop := TypedWith false

end Determinize.Spec.Paper
