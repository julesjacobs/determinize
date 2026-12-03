import Determinize.Proof.Frontend.Soundness
import Determinize.Proof.Frontend.Completeness
import Determinize.Proof.Frontend.Decompose
import Determinize.Proof.Frontend.Unify
import Determinize.Proof.Frontend.Union
import Determinize.Proof.Rounds.Soundness

/-!
# Correctness of affinity inference

The proof of `Theorems.inference_correctness`, assembled from the lemmas of the other files in
`Proof/Frontend/`. Fix a draft with its most general shapes `θ`, its atomic affinity constraints
and the decorated factor types of its products. An assignment of affinities is *good* if it
satisfies the constraints and gives every product a G factor.

* `annotation_of_satisfies` (Lemmas S′ and S): the read-back program of a good assignment is a
  typed annotation.
* `satisfies_of_annotation` (Lemmas C and C′): every typed annotation is the read-back program
  of a good assignment.
* A shared site is G in every good assignment: it is G whenever either factor of some product
  is G, and one of them is (`satisfies_keeps`). Hence the solution that `solveInput` returns,
  the greatest one in which the shared sites are G, lies above every good assignment
  (`Solved.above`).
* That solution is the join, on the sites, of the least solution and of the least solutions in
  which one of its E sites is E (`Solved.joined`). These are good: if such a least solution had
  a product of two E factors, its site would be G whenever one of the two is, hence shared
  (`shared_of_violated`).
  Read-back commutes with joins, so the returned program is the union of their annotations
  (`Solved.union`), and rounds of determinization lead from it to its determinization
  (`Solved.rounds`).
* `solveInput` succeeds if the input has a typed annotation (`solveInput_complete`). Then
  `infer` fails only if a site that requests E is G in the returned program, and so in every
  typed annotation below it.
-/

namespace Determinize.Proof.Frontend
open Determinize.Frontend Spec Spec.Paper Ground

/-! ## The phases of inference -/

/-- The shape equations of a draft. -/
abbrev shapeEquations (d : Draft) : List (Shape × Shape) :=
  d.relations.flatMap Relation.shapes

/-- The atomic affinity constraints of a draft under the shapes `θ`. -/
abbrev affinityConstraints (d : Draft) (θ : Nat → Shape) : List (AffinityConstraint AffinityVar) :=
  d.relations.flatMap (·.constraints θ)

/-- The decorated types of the factors of the products of a draft. -/
abbrev products (d : Draft) (θ : Nat → Shape) : List (UType × UType) :=
  d.relations.flatMap (·.factors θ)

/-- The shared sites of a draft. -/
abbrev shared (d : Draft) (θ : Nat → Shape) : List AffinityVar :=
  sharedSites (siteVars d) (products d θ) (affinityConstraints d θ)

theorem solveInput_ok {input : Input} {s : Solution} (h : solveInput input = .ok s) :
    ∃ n' least, (generate [] input).run 0 = .ok (s.draft, n') ∧
      unify (shapeEquations s.draft) = some s.shapes ∧
      leastAffinities (affinityConstraints s.draft s.shapes) = some least ∧
      violated (products s.draft s.shapes) least = false ∧
      solveAffinities ((shared s.draft s.shapes).map keeps ++
        affinityConstraints s.draft s.shapes) = some s.affinities := by
  unfold solveInput at h
  simp only [bind_eq_ok] at h
  obtain ⟨⟨d, n'⟩, hg, h⟩ := h
  split at h
  · rename_i θ hu
    split at h
    · rename_i least hl
      split at h
      · rename_i ρ ha
        rw [pure_eq_ok] at h
        subst h
        split at ha
        · cases ha
        · rename_i ok
          exact ⟨n', least, hg, hu, hl, by simpa using ok, ha⟩
      · cases h
    · cases h
  · cases h

theorem solveInput_of {input : Input} {d : Draft} {n' : Nat} {θ : Nat → Shape}
    {least ρ : AffinityVar → Affinity} (hg : (generate [] input).run 0 = .ok (d, n'))
    (hu : unify (shapeEquations d) = some θ)
    (hl : leastAffinities (affinityConstraints d θ) = some least)
    (ok : violated (products d θ) least = false)
    (ha : solveAffinities ((shared d θ).map keeps ++ affinityConstraints d θ) = some ρ) :
    solveInput input = .ok ⟨d, θ, ρ⟩ := by
  unfold solveInput
  simp only [hg, ok_bind]
  simp only [shapeEquations, affinityConstraints, products, shared] at hu hl ok ha
  simp only [hu, hl, ok, ha]
  rfl

theorem infer_ok {input : Input} {program : Annotated} {ty : Ty} :
    Frontend.infer input = .ok (program, ty) ↔ ∃ s, solveInput input = .ok s ∧
      program = s.draft.program s.affinities ∧ ty = s.type s.draft.ty ∧
      input.Matches program := by
  simp only [Frontend.infer, bind_eq_ok]
  constructor
  · rintro ⟨s, hs, h⟩
    split at h
    · rename_i hm
      rw [pure_eq_ok, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact ⟨s, hs, rfl, rfl, hm⟩
    · cases h
  · rintro ⟨s, hs, rfl, rfl, hm⟩
    exact ⟨s, hs, by simp only [hm, ↓reduceIte]; rfl⟩

/-! ## Annotations and good assignments -/

theorem affinity_of_instantiate {u : UType} {ρ : AffinityVar → Affinity} {m : Affinity}
    (h : u.instantiate (fun _ ↦ .unit) ρ = .float m) : u.affinity ρ = m := by
  cases u <;> simp_all [UType.instantiate, UType.affinity]

theorem float_E_of_approx {u : UType} {ρ : AffinityVar → Affinity} {T : Ty} (h : Approx ρ u T)
    (e : u.affinity ρ = .E) : T = .float .E := by
  cases u <;> simp_all [Approx, UType.affinity]

theorem eq_E_of_sub_float_E {m : Affinity} (h : Ty.Sub (.float .E) (.float m)) : m = .E := by
  rcases sub_float_iff.1 h with h | ⟨h, -⟩
  · exact h.symm
  · cases h

theorem violated_eq_true {products : List (UType × UType)} {ρ : AffinityVar → Affinity} :
    violated products ρ = true ↔ ∃ p ∈ products, p.1.affinity ρ = .E ∧ p.2.affinity ρ = .E := by
  simp only [violated, List.any_eq_true, Bool.and_eq_true, beq_iff_eq]

/-- Larger affinities keep a product of two E factors. -/
theorem violated_mono {products : List (UType × UType)} {ρ ρ' : AffinityVar → Affinity}
    (le : ∀ v, Ty.Sub (.float (ρ v)) (.float (ρ' v))) (h : violated products ρ = true) :
    violated products ρ' = true := by
  rw [violated_eq_true] at h ⊢
  obtain ⟨p, mem, el, er⟩ := h
  have above : ∀ t : UType, t.affinity ρ = .E → t.affinity ρ' = .E := fun t e ↦ by
    have := affinity_le le t
    rw [e] at this
    exact eq_E_of_sub_float_E this
  exact ⟨p, mem, above _ el, above _ er⟩

/-- Lemmas S′ and S: the read-back program of a good assignment is typed, at the draft's type
under the assignment. -/
theorem typed_of_satisfies {input : Input} {d : Draft} {n' : Nat} {θ : Nat → Shape}
    {ρ : AffinityVar → Affinity} (hg : (generate [] input).run 0 = .ok (d, n'))
    (hu : unify (shapeEquations d) = some θ) (sat : Satisfies ρ (affinityConstraints d θ))
    (ok : violated (products d θ) ρ = false) :
    Typed [] (interpret (d.program ρ)) ((d.ty.decorate θ).instantiate (fun _ ↦ .unit) ρ) := by
  let σ : Ground := ⟨fun α ↦ ((UType.var α).decorate θ).instantiate (fun _ ↦ .unit) ρ, ρ⟩
  have inst : ∀ u, σ.inst u = (u.decorate θ).instantiate (fun _ ↦ .unit) ρ :=
    fun u ↦ (instantiate_decorate _ _ _ u).symm
  have solves : σ.Solves d.relations := by
    intro r mem
    cases r with
    | sub lower upper =>
      rw [meets_sub, inst, inst]
      refine decompose_sound _ ρ _ _ ?_ ?_
      · rw [shape_decorate, shape_decorate]
        exact unify_sound hu (lower.shape, upper.shape)
          (List.mem_flatMap.2 ⟨_, mem, by simp [Relation.shapes]⟩)
      · exact fun c hc ↦ sat c (List.mem_flatMap.2 ⟨_, mem, hc⟩)
    | product left right =>
      rw [meets_product, inst, inst]
      rintro ⟨el, er⟩
      have bad : violated (products d θ) ρ = true :=
        violated_eq_true.2 ⟨(left.decorate θ, right.decorate θ),
          List.mem_flatMap.2 ⟨_, mem, by simp [Relation.factors]⟩,
          affinity_of_instantiate el, affinity_of_instantiate er⟩
      rw [ok] at bad
      cases bad
  have typed := generate_sound σ input [] 0 d n' hg solves
  rwa [inst] at typed

/-- The read-back program of a good assignment is a typed annotation. -/
theorem annotation_of_satisfies {input : Input} {d : Draft} {n' : Nat} {θ : Nat → Shape}
    {ρ : AffinityVar → Affinity} (hg : (generate [] input).run 0 = .ok (d, n'))
    (hu : unify (shapeEquations d) = some θ) (sat : Satisfies ρ (affinityConstraints d θ))
    (ok : violated (products d θ) ρ = false) : Annotation input (d.program ρ) :=
  ⟨generate_admits input [] 0 d n' hg ρ, _, typed_of_satisfies hg hu sat ok⟩

/-- The read-back programs of a draft annotate the same program. -/
theorem relabels_program (d : Draft) (ρ ρ' : AffinityVar → Affinity) :
    Relabels (interpret (d.program ρ)) (interpret (d.program ρ')) := by
  have left := Rounds.forget_join (interpret (d.program ρ)) (interpret (d.program ρ'))
  have right := Rounds.forget_join (interpret (d.program ρ')) (interpret (d.program ρ))
  rw [← interpret_program_join] at left right
  have comm : joinAffinities ρ' ρ = joinAffinities ρ ρ' := by
    funext v
    unfold joinAffinities
    cases ρ v <;> cases ρ' v <;> rfl
  rw [comm] at right
  exact left.symm.trans right

/-- Lemmas C and C′: a typed annotation is the read-back program of a good assignment. -/
theorem satisfies_of_annotation {input : Input} {annotation : Annotated}
    (h : Annotation input annotation) :
    ∃ d n' θ ρ, (generate [] input).run 0 = .ok (d, n') ∧ unify (shapeEquations d) = some θ ∧
      Satisfies ρ (affinityConstraints d θ) ∧ violated (products d θ) ρ = false ∧
      d.program ρ = annotation := by
  obtain ⟨hm, T, ht⟩ := h
  -- Lemma C: the annotation solves the constraints.
  obtain ⟨d, n', hg, -, σ₁, -, F⟩ := generate_complete input [] [] 0 ⟨fun _ ↦ .unit, fun _ ↦ .G⟩
    annotation T (fun _ _ ↦ List.Forall₂.nil) hm ht
  -- Its shapes unify the shape equations.
  let δ : Nat → Shape := fun α ↦ shapeOf (σ₁.types α)
  obtain ⟨S₁, -, -⟩ := F σ₁ (Agree.refl _ _)
  have unifies : Unifies δ (shapeEquations d) := by
    intro e he
    obtain ⟨r, mem, hr⟩ := List.mem_flatMap.1 he
    cases r with
    | sub lower upper =>
      simp only [Relation.shapes, List.mem_singleton] at hr
      subst hr
      have := shapeOf_sub ((meets_sub _ _ _).1 (S₁ _ mem))
      rwa [Ground.inst, Ground.inst, shape_instantiate, shape_instantiate] at this
    | product left right => simp [Relation.shapes] at hr
  obtain ⟨θ, hu⟩ := unify_complete unifies
  have factor := unify_mostGeneral hu unifies
  -- Its affinities, read off at the leaves, solve the atomic constraints.
  let ρ : AffinityVar → Affinity := fun
    | .generated j => σ₁.affinities (.generated j)
    | .leaf α p => affinityAt (σ₁.types α) p
  let σ₂ : Ground := ⟨σ₁.types, ρ⟩
  obtain ⟨S₂, -, program⟩ := F σ₂ fun _ _ ↦ ⟨rfl, rfl⟩
  have approx := approx_decorate (θ := θ) (types := σ₁.types) (ρ := ρ) factor fun _ _ ↦ rfl
  have satisfies : Satisfies ρ (affinityConstraints d θ) := by
    intro c hc'
    obtain ⟨r, mem, hc⟩ := List.mem_flatMap.1 hc'
    cases r with
    | sub lower upper =>
      exact decompose_complete ((meets_sub _ _ _).1 (S₂ _ mem)) _ _ (approx lower) (approx upper)
        c hc
    | product left right => simp [Relation.constraints] at hc
  -- A factor that is E in the decorated draft is E in the derivation, where one factor is G.
  have ok : violated (products d θ) ρ = false := by
    rw [Bool.eq_false_iff, Ne, violated_eq_true]
    rintro ⟨p, mem, el, er⟩
    obtain ⟨r, memr, hp⟩ := List.mem_flatMap.1 mem
    cases r with
    | sub lower upper => simp [Relation.factors] at hp
    | product left right =>
      simp only [Relation.factors, List.mem_singleton] at hp
      subst hp
      exact (meets_product _ _ _).1 (S₂ _ memr)
        ⟨float_E_of_approx (approx left) el, float_E_of_approx (approx right) er⟩
  exact ⟨d, n', θ, ρ, hg, hu, satisfies, ok, program⟩

/-! ## Shared sites -/

/-- The site `s` is E in an assignment. -/
abbrev expects (s : AffinityVar) : AffinityConstraint AffinityVar := (.fixed .E, .var s)

theorem affinity_eq_term (t : UType) (ρ : AffinityVar → Affinity) :
    t.affinity ρ = t.term.eval ρ := by
  cases t <;> rfl

theorem mem_sharedSites {sites : List AffinityVar} {products : List (UType × UType)}
    {constraints : List (AffinityConstraint AffinityVar)} {s : AffinityVar} :
    s ∈ sharedSites sites products constraints ↔ s ∈ sites ∧
      ∃ greatest, solveAffinities constraints = some greatest ∧ ∃ p ∈ products,
        p.1.affinity greatest = .E ∧ p.2.affinity greatest = .E ∧
        forcedBy constraints p.1 s = true ∧ forcedBy constraints p.2 s = true := by
  unfold sharedSites
  cases hg : solveAffinities constraints with
  | none => simp
  | some greatest =>
    simp only [List.mem_filter, List.any_map, List.any_eq_true, Function.comp_apply,
      Bool.and_eq_true, beq_iff_eq, Option.some.injEq, exists_eq_left', and_assoc]

/-- A good assignment is G on the shared sites. -/
theorem satisfies_keeps {sites : List AffinityVar} {products : List (UType × UType)}
    {constraints : List (AffinityConstraint AffinityVar)} {ρ : AffinityVar → Affinity}
    (sat : Satisfies ρ constraints) (ok : violated products ρ = false) :
    Satisfies ρ ((sharedSites sites products constraints).map keeps ++ constraints) := by
  rw [satisfies_append]
  refine ⟨fun c mem ↦ ?_, sat⟩
  obtain ⟨s, shared, rfl⟩ := List.mem_map.1 mem
  obtain ⟨-, greatest, -, p, memp, -, -, left, right⟩ := mem_sharedSites.1 shared
  change Ty.Sub (.float (ρ s)) (.float .G)
  -- A site that is G whenever the factor `t` is G is G in `ρ` if `t` is.
  have forced : ∀ t : UType, t.affinity ρ = .G → forcedBy constraints t s = true →
      Ty.Sub (.float (ρ s)) (.float .G) := fun t isG forced ↦ by
    have here : Satisfies ρ ((t.term, .fixed .G) :: constraints) := by
      intro c mem
      rcases List.mem_cons.1 mem with rfl | mem
      · change Ty.Sub (.float (t.term.eval ρ)) (.float .G)
        rw [← affinity_eq_term, isG]
        exact .float _
      · exact sat c mem
    obtain ⟨ρ', solved⟩ := solveAffinities_complete here
    have le := solveAffinities_greatest solved here s
    simp only [forcedBy, whereGeneral, solved, generalIn, beq_iff_eq] at forced
    rwa [forced] at le
  -- One factor of the product is G.
  cases left' : p.1.affinity ρ with
  | G => exact forced _ left' left
  | E =>
    cases right' : p.2.affinity ρ with
    | G => exact forced _ right' right
    | E =>
      rw [violated_eq_true.2 ⟨p, memp, left', right'⟩] at ok
      cases ok

/-- If the least solution in which a site is E has a product of two E factors, the site is
shared. -/
theorem shared_of_violated {sites : List AffinityVar} {products : List (UType × UType)}
    {constraints : List (AffinityConstraint AffinityVar)} {s : AffinityVar}
    {least greatest : AffinityVar → Affinity} (mem : s ∈ sites)
    (hl : leastAffinities (expects s :: constraints) = some least)
    (hg : solveAffinities constraints = some greatest) (bad : violated products least = true) :
    s ∈ sharedSites sites products constraints := by
  obtain ⟨p, memp, left, right⟩ := violated_eq_true.1 bad
  have sat : Satisfies least constraints :=
    fun c mem ↦ leastAffinities_sound hl c (List.mem_cons_of_mem _ mem)
  have above : ∀ {ρ : AffinityVar → Affinity}, (∀ v, Ty.Sub (.float (least v)) (.float (ρ v))) →
      ∀ t : UType, t.affinity least = .E → t.affinity ρ = .E := fun le t e ↦ by
    have := affinity_le le t
    rw [e] at this
    exact eq_E_of_sub_float_E this
  -- In a solution in which a factor is G, the site is G: otherwise the solution lies above
  -- `least`, in which the factor is E.
  have forced : ∀ t : UType, t.affinity least = .E → forcedBy constraints t s = true :=
    fun t e ↦ by
      unfold forcedBy whereGeneral generalIn
      cases solved : solveAffinities ((t.term, .fixed .G) :: constraints) with
      | none => rfl
      | some ρ =>
        have here := solveAffinities_sound solved
        simp only [beq_iff_eq]
        cases hs : ρ s with
        | G => rfl
        | E =>
          have expected : Satisfies ρ (expects s :: constraints) := by
            intro c mem
            rcases List.mem_cons.1 mem with rfl | mem
            · change Ty.Sub (.float .E) (.float (ρ s))
              rw [hs]
              exact .float _
            · exact here c (List.mem_cons_of_mem _ mem)
          have bound := here (t.term, .fixed .G) List.mem_cons_self
          change Ty.Sub (.float (t.term.eval ρ)) (.float .G) at bound
          rw [← affinity_eq_term, above (leastAffinities_least hl expected) t e] at bound
          cases bound
  exact mem_sharedSites.2 ⟨mem, greatest, hg, p, memp,
    above (solveAffinities_greatest hg sat) _ left, above (solveAffinities_greatest hg sat) _ right,
    forced _ left, forced _ right⟩

/-! ## The returned solution -/

/-- The facts about a successful `solveInput`. -/
structure Solved (input : Input) (d : Draft) (θ : Nat → Shape)
    (least ρ : AffinityVar → Affinity) : Prop where
  generated : ∃ n', (generate [] input).run 0 = .ok (d, n')
  unified : unify (shapeEquations d) = some θ
  leastSolution : leastAffinities (affinityConstraints d θ) = some least
  ok : violated (products d θ) least = false
  greatest : solveAffinities ((shared d θ).map keeps ++ affinityConstraints d θ) = some ρ

theorem Solved.of_ok {input : Input} {s : Solution} (h : solveInput input = .ok s) :
    ∃ least, Solved input s.draft s.shapes least s.affinities := by
  obtain ⟨n', least, hg, hu, hl, ok, ha⟩ := solveInput_ok h
  exact ⟨least, ⟨n', hg⟩, hu, hl, ok, ha⟩

namespace Solved

variable {input : Input} {d : Draft} {θ : Nat → Shape} {least ρ : AffinityVar → Affinity}

theorem satisfies (h : Solved input d θ least ρ) : Satisfies ρ (affinityConstraints d θ) :=
  (satisfies_append.1 (solveAffinities_sound h.greatest)).2

theorem keeps (h : Solved input d θ least ρ) {s : AffinityVar} (mem : s ∈ shared d θ) :
    ρ s = .G :=
  eq_G_of_sub_float_G
    ((satisfies_append.1 (solveAffinities_sound h.greatest)).1 _ (List.mem_map.2 ⟨s, mem, rfl⟩))

/-- The returned solution lies above every typed annotation. -/
theorem above (h : Solved input d θ least ρ) {annotation : Annotated}
    (typed : Annotation input annotation) : AffinityLE annotation (d.program ρ) := by
  obtain ⟨d', n'', θ', ρ', hg', hu', sat, ok, rfl⟩ := satisfies_of_annotation typed
  obtain ⟨n', hg⟩ := h.generated
  obtain ⟨rfl, -⟩ := Prod.mk.inj (Except.ok.inj (hg'.symm.trans hg))
  obtain rfl := Option.some.inj (hu'.symm.trans h.unified)
  exact program_le (solveAffinities_greatest h.greatest (satisfies_keeps sat ok)) d'

/-- The least solution in which the site `s` is E, or the least solution if there is none. -/
noncomputable def siteSolution (d : Draft) (θ : Nat → Shape) (least : AffinityVar → Affinity)
    (s : AffinityVar) : AffinityVar → Affinity :=
  (leastAffinities (expects s :: affinityConstraints d θ)).getD least

/-- The least solution in which an E site of the returned solution is E is good, lies below the
returned solution, and is E at that site. -/
theorem siteSolution_good (h : Solved input d θ least ρ) {s : AffinityVar}
    (mem : s ∈ siteVars d) (e : ρ s = .E) :
    Satisfies (siteSolution d θ least s) (affinityConstraints d θ) ∧
      violated (products d θ) (siteSolution d θ least s) = false ∧
      (∀ v, Ty.Sub (.float (siteSolution d θ least s v)) (.float (ρ v))) ∧
      siteSolution d θ least s s = .E := by
  have expected : Satisfies ρ (expects s :: affinityConstraints d θ) := by
    intro c mem
    rcases List.mem_cons.1 mem with rfl | mem
    · change Ty.Sub (.float .E) (.float (ρ s))
      rw [e]
      exact .float _
    · exact h.satisfies c mem
  obtain ⟨ρ', hl⟩ := leastAffinities_complete expected
  have sound := leastAffinities_sound hl
  have eq : siteSolution d θ least s = ρ' := by rw [siteSolution, hl]; rfl
  rw [eq]
  refine ⟨fun c mem ↦ sound c (List.mem_cons_of_mem _ mem), ?_, leastAffinities_least hl expected,
    ?_⟩
  · -- Otherwise the site is shared, and G in the returned solution.
    cases bad : violated (products d θ) ρ' with
    | false => rfl
    | true =>
      obtain ⟨greatest, hg⟩ := solveAffinities_complete h.satisfies
      rw [h.keeps (shared_of_violated mem hl hg bad)] at e
      cases e
  · exact eq_E_of_sub_float_E (sound (expects s) List.mem_cons_self)

/-- The returned solution is the join, on the sites, of good assignments: the least solution,
and the least solutions in which one of its E sites is E. -/
theorem joined (h : Solved input d θ least ρ) :
    ∃ solutions : List (AffinityVar → Affinity),
      (∀ ρ' ∈ least :: solutions, Satisfies ρ' (affinityConstraints d θ) ∧
        violated (products d θ) ρ' = false) ∧
      d.program ρ = d.program (solutions.foldl joinAffinities least) := by
  have leastSat := leastAffinities_sound h.leastSolution
  have leastLe := leastAffinities_least h.leastSolution h.satisfies
  let sites := (siteVars d).filter fun s ↦ ρ s == .E
  have site : ∀ s ∈ sites, s ∈ siteVars d ∧ ρ s = .E := fun s mem ↦ by
    simpa [sites] using mem
  let solutions := sites.map (siteSolution d θ least)
  refine ⟨solutions, ?_, ?_⟩
  · intro ρ' mem
    rcases List.mem_cons.1 mem with rfl | mem
    · exact ⟨leastSat, h.ok⟩
    · obtain ⟨s, mems, rfl⟩ := List.mem_map.1 mem
      obtain ⟨sat, ok, -, -⟩ := h.siteSolution_good (site s mems).1 (site s mems).2
      exact ⟨sat, ok⟩
  · refine program_congr d fun t mem ↦ ?_
    cases t with
    | float a =>
      cases a with
      | fixed m => rfl
      | var v =>
        have memv : v ∈ siteVars d := List.mem_filterMap.2 ⟨_, mem, rfl⟩
        change ρ v = solutions.foldl joinAffinities least v
        cases e : ρ v with
        | E =>
          have mems : v ∈ sites := by simp [sites, memv, e]
          exact ((foldl_join_eq_E _ _ _).2 (.inr ⟨_, List.mem_map.2 ⟨v, mems, rfl⟩,
            (h.siteSolution_good memv e).2.2.2⟩)).symm
        | G =>
          cases joined : solutions.foldl joinAffinities least v with
          | G => rfl
          | E =>
            -- Every joined solution lies below the returned one.
            rcases (foldl_join_eq_E _ _ _).1 joined with here | ⟨ρ', mem', here⟩
            · have := leastLe v
              rw [here, e] at this
              cases this
            · obtain ⟨s, mems, rfl⟩ := List.mem_map.1 mem'
              have := (h.siteSolution_good (site s mems).1 (site s mems).2).2.2.1 v
              rw [here, e] at this
              cases this
    | _ => rfl

/-- The returned program is the union of typed annotations. -/
theorem union (h : Solved input d θ least ρ) : UnionOfAnnotations input (d.program ρ) := by
  obtain ⟨n', hg⟩ := h.generated
  obtain ⟨solutions, good, eq⟩ := h.joined
  refine ⟨d.program least, solutions.map (d.program ·), ?_, ?_⟩
  · intro annotation mem
    rcases List.mem_cons.1 mem with rfl | mem
    · exact annotation_of_satisfies hg h.unified (good _ List.mem_cons_self).1
        (good _ List.mem_cons_self).2
    · obtain ⟨ρ', mem', rfl⟩ := List.mem_map.1 mem
      exact annotation_of_satisfies hg h.unified (good _ (List.mem_cons_of_mem _ mem')).1
        (good _ (List.mem_cons_of_mem _ mem')).2
  · rw [List.map_map, eq]
    exact (interpret_program_foldl d least solutions).symm

/-- If the draft's type is a float type under the returned solution, rounds of determinization
lead from the returned program to its determinization. -/
theorem rounds (h : Solved input d θ least ρ) {m : Affinity}
    (float : (d.ty.decorate θ).instantiate (fun _ ↦ .unit) ρ = .float m) :
    Rounds (interpret (d.program ρ)) (interpret (d.program ρ)).determinize := by
  obtain ⟨n', hg⟩ := h.generated
  obtain ⟨solutions, good, eq⟩ := h.joined
  -- Every good assignment types its program at a float type.
  have typed : ∀ ρ' ∈ least :: solutions,
      Typed [] (interpret (d.program ρ')) (.float .E) := fun ρ' mem ↦ by
    have typed := typed_of_satisfies hg h.unified (good ρ' mem).1 (good ρ' mem).2
    cases shape : d.ty.decorate θ <;>
      simp only [shape, UType.instantiate, reduceCtorEq] at float typed
    exact typed.sub (sub_float_E _)
  have rounds := Rounds.rounds_of_annotations (interpret (d.program ρ))
    (interpret (d.program least)) (solutions.map fun ρ' ↦ interpret (d.program ρ'))
    fun annotation mem ↦ by
      rcases List.mem_cons.1 mem with rfl | mem
      · exact ⟨relabels_program d ρ least, typed _ List.mem_cons_self⟩
      · obtain ⟨ρ', mem', rfl⟩ := List.mem_map.1 mem
        exact ⟨relabels_program d ρ ρ', typed _ (List.mem_cons_of_mem _ mem')⟩
  rwa [interpret_program_foldl, ← eq] at rounds

end Solved

/-! ## Completeness -/

/-- `solveInput` succeeds on an input with a typed annotation. -/
theorem solveInput_complete {input : Input} {annotation : Annotated}
    (typed : Annotation input annotation) : ∃ s, solveInput input = .ok s := by
  obtain ⟨d, n', θ, ρ, hg, hu, sat, ok, -⟩ := satisfies_of_annotation typed
  obtain ⟨least, hl⟩ := leastAffinities_complete sat
  have leastOk : violated (products d θ) least = false := by
    cases bad : violated (products d θ) least with
    | false => rfl
    | true =>
      rw [violated_mono (leastAffinities_least hl sat) bad] at ok
      cases ok
  obtain ⟨ρmax, ha⟩ := solveAffinities_complete
    (satisfies_keeps (sites := siteVars d) sat ok)
  exact ⟨_, solveInput_of hg hu hl leastOk ha⟩

/-! ## The statement -/

theorem infer_correct (input : Input) :
    match infer input with
    | .error _ =>
      (¬ ∃ annotation, Annotation input annotation) ∨
        ∃ index : Nat, input.sites[index]? = some (some .E) ∧
          ∀ annotation, Annotation input annotation → annotation.sites[index]? = some .G
    | .ok (program, _) =>
      input.Matches program ∧ UnionOfAnnotations input program ∧
        ∀ annotation, Annotation input annotation → AffinityLE annotation program := by
  split
  · rename_i message failed
    by_cases typed : ∃ annotation, Annotation input annotation
    · right
      obtain ⟨annotation, typed⟩ := typed
      obtain ⟨s, hs⟩ := solveInput_complete typed
      obtain ⟨least, solved⟩ := Solved.of_ok hs
      obtain ⟨n', hg⟩ := solved.generated
      -- The returned program annotates the input, but does not fill it: a site that requests
      -- E is G.
      have admits := generate_admits input [] 0 s.draft n' hg s.affinities
      have unmatched : ¬ input.Matches (s.draft.program s.affinities) := fun hm ↦ by
        rw [infer_ok.2 ⟨s, hs, rfl, rfl, hm⟩] at failed
        cases failed
      obtain ⟨index, requested, affinity, hr, ha, admitted, notMatched⟩ :=
        exists_index_of_not_forall₂ (sitewise_sites admits)
          (fun sites ↦ unmatched ((sitewise_iff_sites admits).2 sites))
      obtain ⟨rfl, rfl⟩ : requested = some .E ∧ affinity = .G := by
        rcases requested with _ | _ | _ <;> cases affinity <;> simp_all
      refine ⟨index, hr, fun other typed' ↦ ?_⟩
      obtain ⟨affinity', ha', le⟩ := forall₂_getElem? (sitewise_sites (solved.above typed')) ha
      rw [ha', eq_G_of_sub_float_G le]
    · exact .inl typed
  · rename_i program ty h
    obtain ⟨s, hs, rfl, rfl, hm⟩ := infer_ok.1 h
    obtain ⟨least, solved⟩ := Solved.of_ok hs
    exact ⟨hm, solved.union, fun _ typed ↦ solved.above typed⟩

/-- If inference returns a float type, rounds of determinization lead from the returned program to
its determinization. -/
theorem infer_rounds {input : Input} {program : Annotated} {affinity : Affinity}
    (h : infer input = .ok (program, .float affinity)) :
    Rounds (interpret program) (interpret program).determinize := by
  obtain ⟨s, hs, rfl, float, -⟩ := infer_ok.1 h
  obtain ⟨least, solved⟩ := Solved.of_ok hs
  exact solved.rounds float.symm

end Determinize.Proof.Frontend
