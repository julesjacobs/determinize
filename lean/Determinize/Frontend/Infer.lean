import Determinize.Frontend.Syntax
import Determinize.Frontend.Unify
import Determinize.Frontend.Affinity

/-!
# Affinity inference

`infer` fills the omitted sample affinities of a resolved program. A product needs one G factor,
whichever, so the typed annotations of a program need not have a greatest one: in
`uniform(0, 1) * uniform(1, 2)` either draw may be E, but not both. `infer` returns their
union, the program whose sites are E where some typed annotation has an E. Determinizing it is
what rounds of determinization reach (`Spec/Rounds.lean`). It works in phases:

1. *Generation* (`generate`): give every node a type over type variables and affinity variables,
   and record every use of subsumption as a cast in a `Draft`. The casts are the subtyping
   constraints, and the right factor of a product also records that one factor is G
   (`Draft.relations`). A sample site gets a fresh affinity variable, or `general` if G is
   requested; an operand that the typing rules require to be G gets `general`.
2. *Shapes* (`unify`): unify the shapes of the two sides of every constraint. Structural subtyping
   relates only types of the same shape.
3. *Decoration* (`UType.decorate`): replace every type variable `α` by its most general shape,
   with the affinity variable `leaf α position` at each float. The remaining shape variables are
   unconstrained; read-back sets them to `unit`. Type variables with equal shapes still get
   different affinity variables.
4. *Decomposition* (`decompose`): split every constraint between decorated types into atomic
   constraints between affinities: covariant, except in function arguments.
5. *Shared sites* (`sharedSites`): a site is shared if some product has two factors that can
   both be E, and the site is G whenever either of them is. No typed annotation has an E
   there, since one factor of the product is G in it.
6. *Affinities* (`solveAffinities`): the greatest solution of the atomic constraints in which
   the shared sites are G. It need not have a G factor in every product.
7. *Read-back* (`Draft.program`, `Solution.type`): the input with every site annotated by the
   solution, and the draft's type under it. `infer` fails if a site that requests E is G.

`Spec/Inference.lean` states what `infer` guarantees. Every definition here is total, so that
the proofs can unfold them.
-/

namespace Determinize.Frontend
open Spec.Paper

/-- Affinity variables: one for each float created during generation, and one for each float in
the decorated shape of a type variable. -/
inductive AffinityVar where
  | generated (index : Nat)
  | leaf (typeVar : Nat) (position : List Nat)
deriving DecidableEq, Repr

/-- Types during inference, over type variables and affinity terms. -/
inductive UType where
  | var (index : Nat)
  | unit | bool | float (affinity : AffinityTerm AffinityVar)
  | prod (a b : UType) | sum (a b : UType) | list (a : UType) | arr (a b : UType)
deriving Repr, Inhabited

/-- The type of a shape, with the affinity variable `leaf position` at the float at each position
(the list of child indices from the root). Shape variables stay type variables. -/
def Shape.decorate (leaf : List Nat → AffinityVar) : Shape → UType
  | .var i => .var i
  | .unit => .unit
  | .bool => .bool
  | .float => .float (.var (leaf []))
  | .prod a b => .prod (a.decorate (leaf <| 0 :: ·)) (b.decorate (leaf <| 1 :: ·))
  | .sum a b => .sum (a.decorate (leaf <| 0 :: ·)) (b.decorate (leaf <| 1 :: ·))
  | .list a => .list (a.decorate (leaf <| 0 :: ·))
  | .arr a b => .arr (a.decorate (leaf <| 0 :: ·)) (b.decorate (leaf <| 1 :: ·))

namespace UType

def shape : UType → Shape
  | var i => .var i
  | unit => .unit
  | bool => .bool
  | float _ => .float
  | prod a b => .prod a.shape b.shape
  | sum a b => .sum a.shape b.shape
  | list a => .list a.shape
  | arr a b => .arr a.shape b.shape

/-- Replace every type variable `α` by its shape `θ α`, decorated with the affinity variables
of `α`. -/
def decorate (θ : Nat → Shape) : UType → UType
  | var α => (θ α).decorate (.leaf α)
  | unit => unit
  | bool => bool
  | float a => float a
  | prod a b => prod (a.decorate θ) (b.decorate θ)
  | sum a b => sum (a.decorate θ) (b.decorate θ)
  | list a => list (a.decorate θ)
  | arr a b => arr (a.decorate θ) (b.decorate θ)

/-- The type with every type variable and every affinity variable replaced. -/
def instantiate (types : Nat → Ty) (affinities : AffinityVar → Affinity) : UType → Ty
  | var α => types α
  | unit => .unit
  | bool => .bool
  | float a => .float (a.eval affinities)
  | prod a b => .prod (a.instantiate types affinities) (b.instantiate types affinities)
  | sum a b => .sum (a.instantiate types affinities) (b.instantiate types affinities)
  | list a => .list (a.instantiate types affinities)
  | arr a b => .arr (a.instantiate types affinities) (b.instantiate types affinities)

/-- The affinity of a float type under `ρ`. Sample sites have float types; other types give G. -/
def affinity (ρ : AffinityVar → Affinity) : UType → Affinity
  | float a => a.eval ρ
  | _ => .G

end UType

/-- The atomic constraints under which the first of two types of the same shape is a subtype of
the second. -/
def decompose : UType → UType → List (AffinityConstraint AffinityVar)
  | .float a, .float b => [(a, b)]
  | .prod a b, .prod c d | .sum a b, .sum c d => decompose a c ++ decompose b d
  | .list a, .list b => decompose a b
  | .arr a b, .arr c d => decompose c a ++ decompose b d
  | _, _ => []
termination_by a b => sizeOf a + sizeOf b

/-- A constraint of a draft: `lower` is a subtype of `upper`, or the float types `left` and
`right` of the factors of a product are not both E. -/
inductive Relation where
  | sub (lower upper : UType)
  | product (left right : UType)

/-- The program with a type for every node, and a cast wherever its typing uses subsumption.
The right factor of a product is a cast that also records the type `other` of the left factor
before its cast. -/
inductive Draft where
  | node (expression : Input) (ty : UType) (children : List Draft)
  | cast (body : Draft) (ty : UType)
  | factor (body : Draft) (ty : UType) (other : UType)

/-- Whether the node is a sample site. -/
def isSite : Input → Bool
  | .uniform .. | .gaussian .. | .poisson .. | .discrete .. | .bernoulli .. | .exponential ..
  | .beta .. | .gamma .. => true
  | _ => false

namespace Draft

def ty : Draft → UType
  | node _ t _ | cast _ t | factor _ t _ => t

/-- The constraints: the type of every cast body is a subtype of the cast type, and the two
factors of a product are not both E. -/
def relations : Draft → List Relation
  | node _ _ children => children.flatMap relations
  | cast body t => .sub body.ty t :: body.relations
  | factor body t other => .sub body.ty t :: .product other body.ty :: body.relations

/-- The types of the sample sites. -/
def siteTypes : Draft → List UType
  | node e t children => (if isSite e then [t] else []) ++ children.flatMap siteTypes
  | cast body _ | factor body _ _ => body.siteTypes

end Draft

/-! ## Generation -/

/-- Generation draws type and affinity variables from one counter. It fails only on an unbound
variable. -/
abbrev Generate := StateT Nat (Except String)

def fresh : Generate UType :=
  modifyGet fun n ↦ (.var n, n + 1)

def freshFloat : Generate UType :=
  modifyGet fun n ↦ (.float (.var (.generated n)), n + 1)

/-- The type of an operand that the typing rules require to be G. -/
def general : UType := .float (.fixed .G)

/-- The type of a sample site: G if requested, and a fresh variable otherwise. A site that
requests E has a variable too: `infer` checks at the end that it is E. -/
def site : Option Affinity → Generate UType
  | some .G => pure general
  | some .E => freshFloat
  | none => freshFloat

/-- Phase 1: the draft of `e` in the context `Γ`. -/
def generate (Γ : List UType) (e : Input) : Generate Draft := do
  let node := fun t children ↦ Draft.node e t children
  match e with
  | .bvar i =>
    let some t := Γ[i]? | throw s!"unbound core variable {i}"
    return node t []
  | .reject => return node (← fresh) []
  | .unit => return node .unit []
  | .bool _ => return node .bool []
  | .real _ => return node (← freshFloat) []
  | .lam b =>
    let a ← fresh
    let b ← generate (a :: Γ) b
    return node (.arr a b.ty) [b]
  | .fix b =>
    let a ← fresh; let r ← fresh
    let b ← generate (a :: .arr a r :: Γ) b
    return node (.arr a r) [b.cast r]
  | .app f x =>
    let f ← generate Γ f; let x ← generate Γ x
    let a ← fresh; let r ← fresh
    return node r [f.cast (.arr a r), x.cast a]
  | .pair a b =>
    let a ← generate Γ a; let b ← generate Γ b
    return node (.prod a.ty b.ty) [a, b]
  | .fst p | .snd p =>
    let a ← fresh; let b ← fresh
    let p ← generate Γ p
    return node (match e with | .fst _ => a | _ => b) [p.cast (.prod a b)]
  | .inl v | .inr v =>
    let v ← generate Γ v; let other ← fresh
    return node (match e with | .inl _ => .sum v.ty other | _ => .sum other v.ty) [v]
  | .matchSum s a b =>
    let l ← fresh; let r ← fresh; let t ← fresh
    let s ← generate Γ s
    let a ← generate (l :: Γ) a
    let b ← generate (r :: Γ) b
    return node t [s.cast (.sum l r), a.cast t, b.cast t]
  | .nil => return node (.list (← fresh)) []
  | .cons h t =>
    let a ← fresh
    let h ← generate Γ h; let t ← generate Γ t
    return node (.list a) [h.cast a, t.cast (.list a)]
  | .matchList s n c =>
    let a ← fresh; let t ← fresh
    let s ← generate Γ s
    let n ← generate Γ n
    let c ← generate (a :: .list a :: Γ) c
    return node t [s.cast (.list a), n.cast t, c.cast t]
  | .ite c a b =>
    let t ← fresh
    let c ← generate Γ c; let a ← generate Γ a; let b ← generate Γ b
    return node t [c.cast .bool, a.cast t, b.cast t]
  | .letE v b =>
    let v ← generate Γ v; let b ← generate (v.ty :: Γ) b
    return node b.ty [v, b]
  | .neg b =>
    let t ← freshFloat
    let b ← generate Γ b
    return node t [b.cast t]
  | .mul a b =>
    let t ← freshFloat
    let a ← generate Γ a; let b ← generate Γ b
    return node t [a.cast t, b.factor t a.ty]
  | .add a b | .div a b | .lt a b =>
    let t ← freshFloat
    let ta := match e with | .lt .. => general | _ => t
    let tb := match e with | .div .. | .lt .. => general | _ => t
    let a ← generate Γ a; let b ← generate Γ b
    return node (match e with | .lt .. => .bool | _ => t) [a.cast ta, b.cast tb]
  | .uniform requested a b | .gaussian requested a b | .beta requested a b
  | .gamma requested a b =>
    let t ← site requested
    let ta := match e with | .beta .. => general | _ => t
    let tb := match e with | .uniform .. => t | _ => general
    let a ← generate Γ a; let b ← generate Γ b
    return node t [a.cast ta, b.cast tb]
  | .discrete requested probabilities =>
    let t ← site requested
    let probabilities ← generate Γ probabilities
    return node t [probabilities.cast (.list t)]
  | .poisson requested a | .bernoulli requested a | .exponential requested a =>
    let t ← site requested
    let ta := match e with | .poisson .. | .bernoulli .. => t | _ => general
    let a ← generate Γ a
    return node t [a.cast ta]

/-! ## Read-back -/

namespace Draft

/-- The annotated node for the input node `e` with the given children, sampling at affinity `m`
if it is a sample site. -/
def rebuild (e : Input) (m : Affinity) : List Annotated → Annotated
  | [] => match e with
    | .bvar i => .bvar i
    | .reject => .reject
    | .unit => .unit
    | .bool b => .bool b
    | .real q => .real q
    | .nil => .nil
    | _ => .unit
  | [b] => match e with
    | .lam _ => .lam b
    | .fix _ => .fix b
    | .fst _ => .fst b
    | .snd _ => .snd b
    | .inl _ => .inl b
    | .inr _ => .inr b
    | .neg _ => .neg b
    | .poisson .. => .poisson m b
    | .discrete .. => .discrete m b
    | .bernoulli .. => .bernoulli m b
    | .exponential .. => .exponential m b
    | _ => .unit
  | [a, b] => match e with
    | .app .. => .app a b
    | .pair .. => .pair a b
    | .cons .. => .cons a b
    | .letE .. => .letE a b
    | .add .. => .add a b
    | .mul .. => .mul a b
    | .div .. => .div a b
    | .lt .. => .lt a b
    | .uniform .. => .uniform m a b
    | .gaussian .. => .gaussian m a b
    | .beta .. => .beta m a b
    | .gamma .. => .gamma m a b
    | _ => .unit
  | [a, b, c] => match e with
    | .matchSum .. => .matchSum a b c
    | .matchList .. => .matchList a b c
    | .ite .. => .ite a b c
    | _ => .unit
  -- `generate` gives every node the children listed above.
  | _ => .unit

/-- The input with every sample site annotated by the affinity of its type under `ρ`. -/
def program (ρ : AffinityVar → Affinity) : Draft → Annotated
  | cast body _ | factor body _ _ => body.program ρ
  | node e t children => rebuild e (t.affinity ρ) (children.map (program ρ))

end Draft

/-! ## Inference -/

/-- The shape equations of a constraint. Structural subtyping relates types of the same shape. -/
def Relation.shapes : Relation → List (Shape × Shape)
  | .sub lower upper => [(lower.shape, upper.shape)]
  | .product .. => []

/-- The atomic affinity constraints of a constraint under the shapes `θ`. -/
def Relation.constraints (θ : Nat → Shape) : Relation → List (AffinityConstraint AffinityVar)
  | .sub lower upper => decompose (lower.decorate θ) (upper.decorate θ)
  | .product .. => []

/-- The decorated types of the two factors of a product. -/
def Relation.factors (θ : Nat → Shape) : Relation → List (UType × UType)
  | .sub .. => []
  | .product left right => [(left.decorate θ, right.decorate θ)]

/-- Under `ρ`, both factors of some product are E. -/
def violated (products : List (UType × UType)) (ρ : AffinityVar → Affinity) : Bool :=
  products.any fun p ↦ p.1.affinity ρ == .E && p.2.affinity ρ == .E

/-- The affinity variables of the sample sites. -/
def siteVars (d : Draft) : List AffinityVar :=
  d.siteTypes.filterMap fun
    | .float (.var v) => some v
    | _ => none

/-- The affinity term of a float type. Another type counts as G, as for `UType.affinity`. -/
def UType.term : UType → AffinityTerm AffinityVar
  | .float a => a
  | _ => .fixed .G

/-- The greatest solution in which the factor type `t` is G, if there is one. -/
def whereGeneral (constraints : List (AffinityConstraint AffinityVar)) (t : UType) :
    Option (AffinityVar → Affinity) :=
  solveAffinities ((t.term, .fixed .G) :: constraints)

/-- Whether the variable `s` is G in the solution `forced`. Without a solution, every variable
counts as G. -/
def generalIn (forced : Option (AffinityVar → Affinity)) (s : AffinityVar) : Bool :=
  match forced with
  | some ρ => ρ s == .G
  | none => true

/-- Whether the variable `s` is G in every solution in which the factor type `t` is G. -/
abbrev forcedBy (constraints : List (AffinityConstraint AffinityVar)) (t : UType)
    (s : AffinityVar) : Bool :=
  generalIn (whereGeneral constraints t) s

/-- The sites that are G in every typed annotation. Take a product whose factors are both E in
the greatest solution; in the others, one factor is G in every solution. A typed annotation
has a G factor in it, so a site that is G whenever either factor is G is G there. -/
def sharedSites (sites : List AffinityVar) (products : List (UType × UType))
    (constraints : List (AffinityConstraint AffinityVar)) : List AffinityVar :=
  match solveAffinities constraints with
  | none => []
  | some greatest =>
    let hot := products.filter fun p ↦ p.1.affinity greatest == .E && p.2.affinity greatest == .E
    -- One solution for each factor, shared by all sites.
    let forced := hot.map fun p ↦ (whereGeneral constraints p.1, whereGeneral constraints p.2)
    sites.filter fun s ↦ forced.any fun f ↦ generalIn f.1 s && generalIn f.2 s

/-- The site `s` is G. -/
abbrev keeps (s : AffinityVar) : AffinityConstraint AffinityVar := (.var s, .fixed .G)

/-- The outcome of phases 1 to 6: the draft, the most general shapes of its type variables, and
the greatest solution of the affinity constraints in which the shared sites are G. -/
structure Solution where
  draft : Draft
  shapes : Nat → Shape
  affinities : AffinityVar → Affinity

/-- The type of a draft type in the solution. The shape variables left after decoration are
unconstrained and become `unit`. -/
def Solution.type (s : Solution) (t : UType) : Ty :=
  (t.decorate s.shapes).instantiate (fun _ ↦ .unit) s.affinities

/-- Phases 1 to 6. Fails on an unbound variable, if the shapes have no unifier, or if no
assignment of affinities gives every product a G factor. -/
def solveInput (input : Input) : Except String Solution := do
  let (draft, _) ← (generate [] input).run 0
  let relations := draft.relations
  let some shapes := unify (relations.flatMap Relation.shapes)
    | throw "incompatible or infinite type shapes"
  let constraints := relations.flatMap (·.constraints shapes)
  let products := relations.flatMap (·.factors shapes)
  let some least := leastAffinities constraints
    | throw "inconsistent E/G constraints"
  let shared := sharedSites (siteVars draft) products constraints
  let some affinities :=
      if violated products least then none
      else solveAffinities (shared.map keeps ++ constraints)
    | throw "inconsistent E/G constraints"
  return { draft, shapes, affinities }

/-- The annotated program, and the type of the draft under the solution.
`Spec/Inference.lean` states what the program guarantees. -/
def infer (input : Input) : Except String (Annotated × Ty) := do
  let s ← solveInput input
  let program := s.draft.program s.affinities
  if input.Matches program then return (program, s.type s.draft.ty)
  else throw "inconsistent E/G constraints"

end Determinize.Frontend
