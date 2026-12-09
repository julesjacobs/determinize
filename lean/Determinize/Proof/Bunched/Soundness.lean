import Determinize.Frontend.Bunched
import Determinize.Proof.Bunched.Typing
import Determinize.Proof.Frontend.Inference

/-!
# Soundness of bunched generation

Under a ground substitution `σ` that solves the subtyping constraints and satisfies the recorded
constraints, every node that `Frontend.Bunched.generate` produces is typed by
`Spec.Paper.Bunched.Typed` (`generate_sound`).

The contexts come from the inference environment. A variable is *clean* when it depends on no E
site under `σ`: it is shared, at its G type (`sharedOf`, Let-G). The others go to the bunch
(Let-E). A node is typed in a bunch built from its children's: `;` where the children share it,
`,` for a product of E factors (Mul-Ind), and `Γ[Γ₁/x]` for a let. `Good` says that a bunch
holds only such variables at their inferred types, and that the two sides of every `,` have no E
site in common; `Covered` that its variables' E sites are among the node's dependencies. The
`sep` constraints of products make the factors' E sites disjoint, so `Good` holds, and `Good`
bunches are well formed.

Part of the experimental bunched extension: nothing outside `Proof/Bunched/` imports it.
-/

namespace Determinize.Proof.Bunched
open Determinize.Frontend Determinize.Proof.Frontend Spec.Paper Ground
open Spec.Paper.Bunched (Bunch Sub scalar shareable contextWF shiftShared Shared)

/-- The inference environment: the type and dependencies of each variable. -/
abbrev Env := List (UType × List AffinityVar)

variable (σ : Ground)

/-! ## Contexts from the environment -/

/-- No dependency on an E site. -/
def clean (B : List AffinityVar) : Bool := B.all fun a ↦ σ.affinities a == .G

def deps (env : Env) (i : Nat) : List AffinityVar := ((env[i]?).map Prod.snd).getD []

/-- The variables `i` and `j` have no E site in common. -/
def Apart (env : Env) (i j : Nat) : Prop :=
  ∀ a ∈ deps env i, σ.affinities a = .E → a ∉ deps env j

/-- The bunch holds variables that are not clean, at their inferred types, and the sides of every
`,` are apart. -/
def Good (env : Env) : Bunch → Prop
  | .empty => True
  | .bind i T => ∃ t B, env[i]? = some (t, B) ∧ T = σ.inst t ∧ clean σ B = false
  | .add l r => Good env l ∧ Good env r
  | .sep l r => Good env l ∧ Good env r ∧
      ∀ p ∈ l.bindings, ∀ q ∈ r.bindings, Apart σ env p.1 q.1

/-- The E sites of the bunch's variables are among `B`. -/
def Covered (env : Env) (B : List AffinityVar) (g : Bunch) : Prop :=
  ∀ p ∈ g.bindings, ∀ a ∈ deps env p.1, σ.affinities a = .E → a ∈ B

/-- The clean variables, at their G types. -/
def sharedOf : Env → Shared
  | [] => []
  | (t, B) :: env =>
    (if clean σ B then [(0, toG (σ.inst t))] else []) ++ shiftShared (sharedOf env)

/-- Every variable has a scalar type, and the type of one that is not clean is E. -/
def EnvOK (env : Env) : Prop :=
  ∀ (i : Nat) (t : UType) (B : List AffinityVar), env[i]? = some (t, B) →
    scalar (σ.inst t) = true ∧ (clean σ B = false → σ.inst t = .float .E)

/-- The type at which a node with dependencies `B` is typed: its G type if it is clean. -/
def tyAt (B : List AffinityVar) (T : Ty) : Ty := if clean σ B then toG T else T

/-- What `generate_sound` establishes for a node of type `T` with dependencies `B`. -/
structure Result (env : Env) (e : Expr) (T : Ty) (B : List AffinityVar) : Prop where
  isScalar : scalar T = true
  dirty : clean σ B = false → T = .float .E
  typed : ∃ g, Good σ env g ∧ Covered σ env B g ∧ (clean σ B = true → g = .empty) ∧
    Bunched.Typed (sharedOf σ env) g e (tyAt σ B T)

variable {σ}

theorem clean_iff {B : List AffinityVar} : clean σ B = true ↔ ∀ a ∈ B, σ.affinities a = .G := by
  simp [clean]

theorem clean_eq_false {B : List AffinityVar} :
    clean σ B = false ↔ ∃ a ∈ B, σ.affinities a = .E := by
  rw [← Bool.not_eq_true, clean_iff]
  simp only [not_forall, exists_prop]
  constructor <;> rintro ⟨a, h, h'⟩ <;> refine ⟨a, h, ?_⟩ <;> revert h' <;>
    cases σ.affinities a <;> simp

theorem clean_mono {B D : List AffinityVar} (s : ∀ a ∈ B, a ∈ D) (h : clean σ D = true) :
    clean σ B = true :=
  clean_iff.2 fun a ha ↦ clean_iff.1 h a (s a ha)

theorem tyAt_sub {B : List AffinityVar} {T : Ty} (h : scalar T = true) : Sub (tyAt σ B T) T := by
  unfold tyAt; split
  · exact toG_sub h
  · exact .refl h

theorem tyAt_of_clean {B : List AffinityVar} {T : Ty} (h : clean σ B = true) :
    tyAt σ B T = toG T := by simp [tyAt, h]

theorem tyAt_of_dirty {B : List AffinityVar} {T : Ty} (h : clean σ B = false) :
    tyAt σ B T = T := by simp [tyAt, h]

@[simp] theorem deps_zero {env : Env} {t : UType} {B : List AffinityVar} :
    deps ((t, B) :: env) 0 = B := rfl

@[simp] theorem deps_succ {env : Env} {p : UType × List AffinityVar} {i : Nat} :
    deps (p :: env) (i + 1) = deps env i := rfl

theorem deps_of {env : Env} {i : Nat} {t : UType} {B : List AffinityVar}
    (h : env[i]? = some (t, B)) : deps env i = B := by simp [deps, h]

theorem good_binding {env : Env} {g : Bunch} (h : Good σ env g) {p : Nat × Ty}
    (hp : p ∈ g.bindings) :
    ∃ t B, env[p.1]? = some (t, B) ∧ p.2 = σ.inst t ∧ clean σ B = false := by
  induction g with
  | empty => simp [Bunch.bindings] at hp
  | bind i T =>
    simp only [Bunch.bindings, List.mem_singleton] at hp
    subst hp; exact h
  | add l r ihl ihr =>
    simp only [Bunch.bindings, List.mem_append] at hp
    exact hp.elim (ihl h.1) (ihr h.2)
  | sep l r ihl ihr =>
    simp only [Bunch.bindings, List.mem_append] at hp
    exact hp.elim (ihl h.1) (ihr h.2.1)

/-- A variable that is not clean is not apart from itself. -/
theorem not_apart_self {env : Env} {i : Nat} {t : UType} {B : List AffinityVar}
    (hi : env[i]? = some (t, B)) (hc : clean σ B = false) : ¬ Apart σ env i i := by
  obtain ⟨a, ha, hE⟩ := clean_eq_false.1 hc
  intro h
  exact h a (by rw [deps_of hi]; exact ha) hE (by rw [deps_of hi]; exact ha)

theorem good_wf {env : Env} {g : Bunch} (h : Good σ env g) : g.wf = true := by
  induction g with
  | empty | bind => rfl
  | add l r ihl ihr =>
    simp only [Bunch.wf, ihl h.1, ihr h.2, Bool.true_and, List.all_eq_true]
    rintro ⟨i, T⟩ hp ⟨j, U⟩ hq
    obtain ⟨t, B, hi, rfl, -⟩ := good_binding h.1 hp
    obtain ⟨t', B', hj, rfl, -⟩ := good_binding h.2 hq
    by_cases e : i = j
    · subst e; rw [hi, Option.some.injEq, Prod.mk.injEq] at hj; obtain ⟨rfl, -⟩ := hj; simp
    · simp [e]
  | sep l r ihl ihr =>
    simp only [Bunch.wf, ihl h.1, ihr h.2.1, Bool.true_and, List.all_eq_true, bne_iff_ne]
    rintro ⟨i, T⟩ hp ⟨j, U⟩ hq e
    simp only at e; subst e
    obtain ⟨t, B, hi, -, hc⟩ := good_binding h.1 hp
    exact not_apart_self hi hc (h.2.2 (i, T) hp (i, U) hq)

theorem sharedOf_mem {env : Env} {p : Nat × Ty} :
    p ∈ sharedOf σ env ↔ ∃ t B, env[p.1]? = some (t, B) ∧ clean σ B = true ∧
      p.2 = toG (σ.inst t) := by
  induction env generalizing p with
  | nil => simp [sharedOf]
  | cons x env ih =>
    obtain ⟨t, B⟩ := x
    obtain ⟨i, T⟩ := p
    have shifted : (i, T) ∈ shiftShared (sharedOf σ env) ↔
        ∃ j, i = j + 1 ∧ (j, T) ∈ sharedOf σ env := by
      simp only [shiftShared, List.mem_map, Prod.mk.injEq]
      constructor
      · rintro ⟨⟨j, U⟩, h, rfl, rfl⟩; exact ⟨j, rfl, h⟩
      · rintro ⟨j, rfl, h⟩; exact ⟨(j, T), h, rfl, rfl⟩
    simp only [sharedOf, List.mem_append, shifted]
    cases i with
    | zero => by_cases c : clean σ B = true <;> simp [c]
    | succ i =>
      have : (∃ j, i + 1 = j + 1 ∧ (j, T) ∈ sharedOf σ env) ↔ (i, T) ∈ sharedOf σ env :=
        ⟨fun ⟨j, e, h⟩ ↦ by rwa [Nat.succ.inj e], fun h ↦ ⟨i, rfl, h⟩⟩
      rw [this, ih]
      have : (i + 1, T) ∉ (if clean σ B then [(0, toG (σ.inst t))] else []) := by
        split <;> simp
      simp [this]

theorem sharedOf_sorted (env : Env) : ((sharedOf σ env).map Prod.fst).Pairwise (· < ·) := by
  induction env with
  | nil => simp [sharedOf]
  | cons x env ih =>
    obtain ⟨t, B⟩ := x
    simp only [sharedOf, shiftShared, List.map_append, List.map_map, List.pairwise_append]
    refine ⟨by split <;> simp, ?_, ?_⟩
    · rw [List.pairwise_map] at ih ⊢
      exact ih.imp fun h ↦ by simpa using h
    · intro a ha b hb
      split at ha
      · simp only [List.map_cons, List.map_nil, List.mem_singleton] at ha
        subst ha
        obtain ⟨⟨j, U⟩, -, rfl⟩ := List.mem_map.1 hb
        exact Nat.succ_pos j
      · simp at ha

theorem contextWF_good {env : Env} {g : Bunch} (ok : EnvOK σ env) (h : Good σ env g) :
    contextWF (sharedOf σ env) g = true := by
  simp only [contextWF, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq]
  refine ⟨⟨⟨good_wf h, (sharedOf_sorted env).imp Nat.ne_of_lt⟩, ?_⟩, ?_⟩
  · rintro ⟨i, T⟩ hp
    obtain ⟨t, B, hi, -, rfl⟩ := sharedOf_mem.1 hp
    exact shareable_toG (ok i t B hi).1
  · rintro ⟨i, T⟩ hp ⟨j, U⟩ hq
    obtain ⟨t, B, hi, hc, -⟩ := sharedOf_mem.1 hp
    obtain ⟨t', B', hj, -, hc'⟩ := good_binding h hq
    simp only [bne_iff_ne, ne_eq]
    rintro rfl
    rw [hi, Option.some.injEq, Prod.mk.injEq] at hj
    obtain ⟨-, rfl⟩ := hj
    simp [hc] at hc'

theorem EnvOK.cons {env : Env} {e : Expr} {t : UType} {B : List AffinityVar} (ok : EnvOK σ env)
    (r : Result σ env e (σ.inst t) B) : EnvOK σ ((t, B) :: env) := by
  rintro (_ | i) t' B' h
  · simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨r.isScalar, r.dirty⟩
  · exact ok i t' B' (by simpa using h)

theorem false_imp {P : Prop} : false = true → P := fun h ↦ nomatch h

theorem covered_empty {env : Env} {B : List AffinityVar} : Covered σ env B .empty :=
  fun _ h ↦ by simp [Bunch.bindings] at h

theorem covered_mono {env : Env} {B D : List AffinityVar} {g : Bunch} (h : Covered σ env B g)
    (s : ∀ a ∈ B, a ∈ D) : Covered σ env D g :=
  fun p hp a ha hE ↦ s a (h p hp a ha hE)

theorem covered_pair {env : Env} {D : List AffinityVar} {l r : Bunch} (hl : Covered σ env D l)
    (hr : Covered σ env D r) {p : Nat × Ty} (hp : p ∈ l.bindings ++ r.bindings) :
    ∀ a ∈ deps env p.1, σ.affinities a = .E → a ∈ D :=
  (List.mem_append.1 hp).elim (hl p) (hr p)

/-! ## Let: `Γ[Γ₁/x]` -/

theorem good_substHead {env : Env} {t : UType} {B : List AffinityVar} {gb gv : Bunch}
    (hb : Good σ ((t, B) :: env) gb) (hv : Good σ env gv) (cv : Covered σ env B gv) :
    Good σ env (gb.substHead gv) := by
  induction gb with
  | empty => trivial
  | bind i T =>
    cases i with
    | zero => exact hv
    | succ i => simpa [Good, Bunch.substHead] using hb
  | add l r ihl ihr => exact ⟨ihl hb.1, ihr hb.2⟩
  | sep l r ihl ihr =>
    refine ⟨ihl hb.1, ihr hb.2.1, fun p hp q hq a ha hE ha' ↦ ?_⟩
    have apart := hb.2.2
    rcases mem_bindings_substHead hp with hp | ⟨⟨u, hu⟩, hp⟩ <;>
    rcases mem_bindings_substHead hq with hq | ⟨⟨u', hu'⟩, hq⟩
    · exact apart _ hp _ hq a (by simpa using ha) hE (by simpa using ha')
    · exact apart _ hp _ hu' a (by simpa using ha) hE (by simpa using cv q hq a ha' hE)
    · exact apart _ hu _ hq a (by simpa using cv p hp a ha hE) hE (by simpa using ha')
    · obtain ⟨t₀, B₀, h₀, -, hc⟩ := good_binding hb.1 hu
      exact not_apart_self h₀ hc (apart (0, u) hu (0, u') hu')

theorem covered_substHead {env : Env} {t : UType} {B D : List AffinityVar} {gb gv : Bunch}
    (hb : Covered σ ((t, B) :: env) D gb) (cv : Covered σ env B gv) :
    Covered σ env D (gb.substHead gv) := by
  intro p hp a ha hE
  rcases mem_bindings_substHead hp with hp | ⟨⟨u, hu⟩, hp⟩
  · exact hb _ hp a (by simpa using ha) hE
  · exact hb _ hu a (by simpa using cv p hp a ha hE) hE

/-! ## The typing of each construct -/

theorem Result.cast {env : Env} {e : Expr} {T T' : Ty} {B : List AffinityVar}
    (r : Result σ env e T B) (s : Ty.Sub T T') : Result σ env e T' B where
  isScalar := (sub_of_tySub s r.isScalar).1
  dirty h := by rw [r.dirty h] at s; cases s; rfl
  typed := by
    obtain ⟨g, hg, hc, he, t⟩ := r.typed
    refine ⟨g, hg, hc, he, ?_⟩
    cases c : clean σ B
    · rw [tyAt_of_dirty c] at t ⊢; exact .sub t (sub_of_tySub s r.isScalar).2
    · rw [tyAt_of_clean c] at t ⊢; rwa [← toG_tySub s r.isScalar]

/-- A node typed at the G version of a scalar type in the empty bunch, with clean dependencies. -/
theorem Result.ofEmpty {env : Env} {e : Expr} {T : Ty} {B : List AffinityVar}
    (hT : scalar T = true) (hB : clean σ B = true)
    (t : Bunched.Typed (sharedOf σ env) .empty e (toG T) ) : Result σ env e T B where
  isScalar := hT
  dirty h := by simp [hB] at h
  typed := ⟨.empty, trivial, covered_empty, fun _ ↦ rfl, by rwa [tyAt_of_clean hB]⟩

/-- A node whose type is not an E float has no E dependencies. -/
theorem Result.isClean {env : Env} {e : Expr} {T : Ty} {B : List AffinityVar}
    (r : Result σ env e T B) (hT : T ≠ .float .E) : clean σ B = true := by
  cases h : clean σ B with
  | false => exact absurd (r.dirty h) hT
  | true => rfl

/-- A child's typing, in a bunch for the dependencies `D ⊇ B` of its parent. -/
theorem Result.lift {env : Env} {e : Expr} {T : Ty} {B D : List AffinityVar}
    (r : Result σ env e T B) (s : ∀ a ∈ B, a ∈ D) :
    ∃ g, Good σ env g ∧ Covered σ env D g ∧ (clean σ D = true → g = .empty) ∧
      Bunched.Typed (sharedOf σ env) g e (tyAt σ D T) := by
  obtain ⟨g, hg, hc, he, t⟩ := r.typed
  cases cD : clean σ D
  · exact ⟨g, hg, covered_mono hc s, false_imp,
      by rw [tyAt_of_dirty cD]; exact .sub t (tyAt_sub r.isScalar)⟩
  · have cB := clean_mono s cD
    obtain rfl := he cB
    exact ⟨.empty, trivial, covered_empty, fun _ ↦ rfl,
      by rwa [tyAt_of_clean cD, ← tyAt_of_clean cB]⟩

/-- Two children typed in one bunch, as Add, If and Uniform require. -/
theorem share {env : Env} {e₁ e₂ : Expr} {T : Ty} {B₁ B₂ D : List AffinityVar} (ok : EnvOK σ env)
    (r₁ : Result σ env e₁ T B₁) (r₂ : Result σ env e₂ T B₂) (s₁ : ∀ a ∈ B₁, a ∈ D)
    (s₂ : ∀ a ∈ B₂, a ∈ D) :
    ∃ g, Good σ env g ∧ Covered σ env D g ∧ (clean σ D = true → g = .empty) ∧
      Bunched.Typed (sharedOf σ env) g e₁ (tyAt σ D T) ∧
      Bunched.Typed (sharedOf σ env) g e₂ (tyAt σ D T) := by
  obtain ⟨g₁, hg₁, hc₁, he₁, t₁⟩ := r₁.lift s₁
  obtain ⟨g₂, hg₂, hc₂, he₂, t₂⟩ := r₂.lift s₂
  cases cD : clean σ D
  · have good : Good σ env (.add g₁ g₂) := ⟨hg₁, hg₂⟩
    exact ⟨.add g₁ g₂, good, fun _ hp ↦ covered_pair hc₁ hc₂ hp, false_imp,
      weakenLeft t₁ (contextWF_good ok good),
      weakenRight t₂ (contextWF_good ok (show Good σ env (.add g₂ g₁) from ⟨hg₂, hg₁⟩))⟩
  · obtain rfl := he₁ cD
    obtain rfl := he₂ cD
    exact ⟨.empty, trivial, covered_empty, fun _ ↦ rfl, t₁, t₂⟩

theorem tyAt_float {B : List AffinityVar} {m : Affinity} :
    tyAt σ B (.float m) = .float (if clean σ B then .G else m) := by
  unfold tyAt; split <;> rfl

theorem dirty_union {B₁ B₂ : List AffinityVar} (h : clean σ (B₁ ∪ B₂) = false) :
    clean σ B₁ = false ∨ clean σ B₂ = false := by
  obtain ⟨a, ha, hE⟩ := clean_eq_false.1 h
  rcases List.mem_union_iff.1 ha with ha | ha
  · exact .inl (clean_eq_false.2 ⟨a, ha, hE⟩)
  · exact .inr (clean_eq_false.2 ⟨a, ha, hE⟩)

theorem var_result {env : Env} {i : Nat} {t : UType} {B : List AffinityVar} (ok : EnvOK σ env)
    (hi : env[i]? = some (t, B)) : Result σ env (.bvar i) (σ.inst t) B where
  isScalar := (ok i t B hi).1
  dirty := (ok i t B hi).2
  typed := by
    cases c : clean σ B
    · have good : Good σ env (.bind i (σ.inst t)) := ⟨t, B, hi, rfl, c⟩
      refine ⟨_, good, fun p hp a ha _ ↦ ?_, false_imp, ?_⟩
      · simp only [Bunch.bindings, List.mem_singleton] at hp
        subst hp; rwa [deps_of hi] at ha
      · rw [tyAt_of_dirty c]; exact .varBunch (contextWF_good ok good)
    · exact ⟨.empty, trivial, covered_empty, fun _ ↦ rfl, by
        rw [tyAt_of_clean c]
        exact .varShared (contextWF_good ok trivial) (sharedOf_mem.2 ⟨t, B, hi, c, rfl⟩)⟩

theorem let_result {env : Env} {ev eb : Expr} {t : UType} {T : Ty} {Bv Bb : List AffinityVar}
    (ok : EnvOK σ env) (rv : Result σ env ev (σ.inst t) Bv)
    (rb : Result σ ((t, Bv) :: env) eb T Bb) : Result σ env (.letE ev eb) T Bb where
  isScalar := rb.isScalar
  dirty := rb.dirty
  typed := by
    obtain ⟨gb, hgb, hcb, heb, tb⟩ := rb.typed
    obtain ⟨gv, hgv, hcv, hev, tv⟩ := rv.typed
    have good := good_substHead hgb hgv hcv
    refine ⟨gb.substHead gv, good, covered_substHead hcb hcv,
      fun h ↦ (by rw [heb h]; rfl), ?_⟩
    cases cv : clean σ Bv
    · -- Let-E: the value's bunch replaces every occurrence of the variable.
      rw [tyAt_of_dirty cv] at tv
      simp only [sharedOf, cv, Bool.false_eq_true, ↓reduceIte, List.nil_append] at tb
      refine .letE tv tb (fun u hu ↦ ?_) (contextWF_good ok good)
      obtain ⟨t₀, B₀, h₀, rfl, -⟩ := good_binding hgb hu
      simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at h₀
      rw [h₀.1]
    · -- Let-G: the variable is shared, so it does not occur in the bunch.
      obtain rfl := hev cv
      rw [tyAt_of_clean cv] at tv
      simp only [sharedOf, cv, ↓reduceIte, List.singleton_append] at tb
      have absent : ∀ u, (0, u) ∉ gb.bindings := fun u hu ↦ by
        obtain ⟨t₀, B₀, h₀, -, hc⟩ := good_binding hgb hu
        simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at h₀
        rw [← h₀.2, cv] at hc; cases hc
      exact .letG (shareable_toG rv.isScalar) tv (by rwa [shift_substHead absent])

theorem add_result {env : Env} {e₁ e₂ : Expr} {m : Affinity} {B₁ B₂ : List AffinityVar}
    (ok : EnvOK σ env) (r₁ : Result σ env e₁ (.float m) B₁) (r₂ : Result σ env e₂ (.float m) B₂) :
    Result σ env (.add e₁ e₂) (.float m) (B₁ ∪ B₂) where
  isScalar := rfl
  dirty h := (dirty_union h).elim r₁.dirty r₂.dirty
  typed := by
    obtain ⟨g, hg, hc, he, t₁, t₂⟩ := share ok r₁ r₂ (fun _ h ↦ List.mem_union_left h _)
      (fun _ ↦ List.mem_union_right _)
    rw [tyAt_float] at t₁ t₂ ⊢
    exact ⟨g, hg, hc, he, .add t₁ t₂⟩

theorem mul_result {env : Env} {e₁ e₂ : Expr} {m : Affinity} {B₁ B₂ : List AffinityVar}
    (ok : EnvOK σ env) (r₁ : Result σ env e₁ (.float m) B₁) (r₂ : Result σ env e₂ (.float m) B₂)
    (apart : ∀ a ∈ B₁, σ.affinities a = .E → a ∉ B₂) :
    Result σ env (.mul e₁ e₂) (.float m) (B₁ ∪ B₂) where
  isScalar := rfl
  dirty h := (dirty_union h).elim r₁.dirty r₂.dirty
  typed := by
    cases c : clean σ (B₁ ∪ B₂)
    · -- Mul-Ind: the factors' bunches are separate.
      have hm : m = .E := by
        have := (dirty_union c).elim r₁.dirty r₂.dirty; cases this; rfl
      subst hm
      obtain ⟨g₁, hg₁, hc₁, -, t₁⟩ := r₁.typed
      obtain ⟨g₂, hg₂, hc₂, -, t₂⟩ := r₂.typed
      have good : Good σ env (.sep g₁ g₂) := ⟨hg₁, hg₂, fun p hp q hq a ha hE ha' ↦
        apart a (hc₁ p hp a ha hE) hE (hc₂ q hq a ha' hE)⟩
      refine ⟨_, good, fun _ hp ↦ covered_pair (covered_mono hc₁ fun _ h ↦ List.mem_union_left h _)
        (covered_mono hc₂ fun _ ↦ List.mem_union_right _) hp, false_imp, ?_⟩
      rw [tyAt_of_dirty c]
      exact .mulInd (.sub t₁ (tyAt_sub rfl)) (.sub t₂ (tyAt_sub rfl)) (contextWF_good ok good)
    · -- Mul-G: both factors are clean.
      obtain ⟨g, -, -, he, t₁, t₂⟩ := share ok r₁ r₂ (fun _ h ↦ List.mem_union_left h _)
        (fun _ ↦ List.mem_union_right _)
      obtain rfl := he c
      rw [tyAt_float, c] at t₁ t₂ ⊢
      exact ⟨.empty, trivial, covered_empty, fun _ ↦ rfl, .mulG t₁ t₂⟩

theorem lt_result {env : Env} {e₁ e₂ : Expr} {B₁ B₂ : List AffinityVar}
    (r₁ : Result σ env e₁ (.float .G) B₁) (r₂ : Result σ env e₂ (.float .G) B₂) :
    Result σ env (.lt e₁ e₂) .bool (B₁ ∪ B₂) := by
  have c₁ := r₁.isClean (by simp)
  have c₂ := r₂.isClean (by simp)
  have c : clean σ (B₁ ∪ B₂) = true := clean_iff.2 fun a ha ↦
    (List.mem_union_iff.1 ha).elim (clean_iff.1 c₁ a) (clean_iff.1 c₂ a)
  obtain ⟨g₁, -, -, he₁, t₁⟩ := r₁.typed
  obtain ⟨g₂, -, -, he₂, t₂⟩ := r₂.typed
  obtain rfl := he₁ c₁
  obtain rfl := he₂ c₂
  rw [tyAt_of_clean c₁] at t₁
  rw [tyAt_of_clean c₂] at t₂
  exact .ofEmpty rfl c (.lt t₁ t₂)

theorem ite_result {env : Env} {c a b : Expr} {T : Ty} {B₀ B₁ B₂ : List AffinityVar}
    (ok : EnvOK σ env) (r₀ : Result σ env c .bool B₀) (r₁ : Result σ env a T B₁)
    (r₂ : Result σ env b T B₂) : Result σ env (.ite c a b) T (B₀ ∪ B₁ ∪ B₂) where
  isScalar := r₁.isScalar
  dirty h := by
    rcases dirty_union h with h | h
    · rcases dirty_union h with h | h
      · cases r₀.dirty h
      · exact r₁.dirty h
    · exact r₂.dirty h
  typed := by
    have c₀ := r₀.isClean (by simp)
    obtain ⟨g₀, -, -, he₀, t₀⟩ := r₀.typed
    obtain rfl := he₀ c₀
    rw [tyAt_of_clean c₀] at t₀
    obtain ⟨g, hg, hc, he, t₁, t₂⟩ := share ok r₁ r₂
      (fun _ h ↦ List.mem_union_left (List.mem_union_right _ h) _)
      (fun _ ↦ List.mem_union_right _)
    exact ⟨g, hg, hc, he, .ite t₀ t₁ t₂⟩

/-- A site's type, at its own affinity, is its type in a bunch that depends on it. -/
theorem tyAt_site {B : List AffinityVar} {a : AffinityVar} (ha : a ∈ B) :
    tyAt σ B (.float (σ.affinities a)) = .float (σ.affinities a) := by
  rw [tyAt_float]
  split
  · rename_i c; rw [clean_iff.1 c a ha]
  · rfl

theorem site_dirty {B₁ B₂ : List AffinityVar} {a : AffinityVar} {T : Ty}
    (d₁ : clean σ B₁ = false → T = .float .E) (d₂ : clean σ B₂ = false → T = .float .E)
    (hT : T = .float (σ.affinities a)) (h : clean σ (B₁ ∪ B₂ ∪ [a]) = false) :
    T = .float .E := by
  rcases dirty_union h with h | h
  · exact (dirty_union h).elim d₁ d₂
  · obtain ⟨x, hx, hE⟩ := clean_eq_false.1 h
    simp only [List.mem_singleton] at hx
    subst hx; rw [hT, hE]

theorem uniform_result {env : Env} {e₁ e₂ : Expr} {a : AffinityVar} {B₁ B₂ : List AffinityVar}
    (ok : EnvOK σ env) (r₁ : Result σ env e₁ (.float (σ.affinities a)) B₁)
    (r₂ : Result σ env e₂ (.float (σ.affinities a)) B₂) :
    Result σ env (.uniform (.sample (σ.affinities a)) e₁ e₂) (.float (σ.affinities a))
      (B₁ ∪ B₂ ∪ [a]) where
  isScalar := rfl
  dirty := site_dirty r₁.dirty r₂.dirty rfl
  typed := by
    obtain ⟨g, hg, hc, he, t₁, t₂⟩ := share ok r₁ r₂
      (fun _ h ↦ List.mem_union_left (List.mem_union_left h _) _)
      (fun _ h ↦ List.mem_union_left (List.mem_union_right _ h) _)
    rw [tyAt_site (List.mem_union_right _ (List.mem_singleton_self a))] at t₁ t₂ ⊢
    exact ⟨g, hg, hc, he, .uniform t₁ t₂⟩

theorem gaussian_result {env : Env} {e₁ e₂ : Expr} {a : AffinityVar} {B₁ B₂ : List AffinityVar}
    (ok : EnvOK σ env) (r₁ : Result σ env e₁ (.float (σ.affinities a)) B₁)
    (r₂ : Result σ env e₂ (.float .G) B₂) :
    Result σ env (.gaussian (.sample (σ.affinities a)) e₁ e₂) (.float (σ.affinities a))
      (B₁ ∪ B₂ ∪ [a]) where
  isScalar := rfl
  dirty := site_dirty r₁.dirty (fun h ↦ by cases r₂.dirty h) rfl
  typed := by
    have c₂ := r₂.isClean (by simp)
    obtain ⟨g₂, -, -, he₂, t₂⟩ := r₂.typed
    obtain rfl := he₂ c₂
    rw [tyAt_of_clean c₂] at t₂
    obtain ⟨g, hg, hc, he, t₁⟩ := r₁.lift
      (fun _ h ↦ List.mem_union_left (List.mem_union_left h _) _)
    rw [tyAt_site (List.mem_union_right _ (List.mem_singleton_self a))] at t₁ ⊢
    exact ⟨g, hg, hc, he,
      .gaussian t₁ (weakenEmpty t₂ (contextWF_good ok (show Good σ env (.add .empty g) from
        ⟨trivial, hg⟩)))⟩

theorem bernoulli_result {env : Env} {e : Expr} {a : AffinityVar} {B : List AffinityVar}
    (r : Result σ env e (.float (σ.affinities a)) B) :
    Result σ env (.bernoulli (.sample (σ.affinities a)) e) (.float (σ.affinities a)) (B ∪ [a])
    where
  isScalar := rfl
  dirty h := by
    rcases dirty_union h with h | h
    · exact r.dirty h
    · obtain ⟨x, hx, hE⟩ := clean_eq_false.1 h
      simp only [List.mem_singleton] at hx
      subst hx; rw [hE]
  typed := by
    obtain ⟨g, hg, hc, he, t⟩ := r.lift fun _ h ↦ List.mem_union_left h _
    rw [tyAt_site (List.mem_union_right _ (List.mem_singleton_self a))] at t ⊢
    exact ⟨g, hg, hc, he, .bernoulli t⟩

/-! ## Generation -/

/-- Unfold one call of `Frontend.Bunched.generate` in a hypothesis
`((generate Δ e).run R).run n = .ok (((d, B), R'), n')` into the successful runs of its steps. -/
macro "unfold_bunched" h:ident : tactic => `(tactic| (
  rw [Frontend.Bunched.generate] at $h:ident
  simp only [StateT.run_bind, StateT.run_pure, StateT.run_monadLift, Frontend.Bunched.require,
    Frontend.Bunched.site, StateT.run_modify, fresh, freshFloat, StateT.run_modifyGet, pure_bind,
    bind_assoc, bind_eq_ok, pure_eq_ok, Prod.mk.injEq, monadLift, MonadLift.monadLift,
    StateT.lift, ↓reduceIte, Frontend.Bunched.equal] at $h:ident))

/-- The read-back of a draft node, with its type instantiated. -/
macro "read_back_inst" : tactic => `(tactic| (
  read_back
  try simp only [inst_float, inst_var, inst_bool, inst_unit, UType.affinity, AffinityTerm.eval]))

/-- Constraints recorded by `generate` stay recorded. -/
abbrev Keeps (R R' : List (AffinityConstraint AffinityVar)) : Prop := ∀ c ∈ R, c ∈ R'

theorem satisfies_of {R R' : List (AffinityConstraint AffinityVar)} (k : Keeps R R')
    (h : Satisfies σ.affinities R') : Satisfies σ.affinities R := fun c hc ↦ h c (k c hc)

variable (σ) in
/-- Lemma S for bunched generation. -/
theorem generate_sound : ∀ (e : Input) (env : Env) (R : List (AffinityConstraint AffinityVar))
    (n : Nat) (d : Draft) (B : List AffinityVar) (R' : List (AffinityConstraint AffinityVar))
    (n' : Nat), ((Frontend.Bunched.generate env e).run R).run n = .ok (((d, B), R'), n') →
    Keeps R R' ∧ (Satisfies σ.affinities R' → σ.Solves d.relations → EnvOK σ env →
      Result σ env (interpret (d.program σ.affinities)) (σ.inst d.ty) B) := by
  intro e
  induction e with
  | bvar i =>
    intro env R n d B R' n' h
    rw [Frontend.Bunched.generate] at h
    cases hi : env[i]? with
    | none => simp [hi, throw, throwThe, MonadExceptOf.throw, StateT.run, StateT.lift,
        StateT.bind, bind, Except.bind] at h
    | some p =>
      obtain ⟨t, D⟩ := p
      simp only [hi, StateT.run_pure, pure_eq_ok, Prod.mk.injEq] at h
      obtain ⟨⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
      refine ⟨fun _ h ↦ h, fun _ _ ok ↦ ?_⟩
      read_back
      exact var_result ok hi
  | unit =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    refine ⟨fun _ h ↦ h, fun _ _ ok ↦ ?_⟩
    read_back_inst
    exact .ofEmpty rfl rfl (.unit (contextWF_good ok trivial))
  | bool b =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    refine ⟨fun _ h ↦ h, fun _ _ ok ↦ ?_⟩
    read_back_inst
    exact .ofEmpty rfl rfl (.bool (contextWF_good ok trivial))
  | real q =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    refine ⟨fun _ h ↦ h, fun _ _ ok ↦ ?_⟩
    read_back_inst
    exact .ofEmpty rfl rfl (.real (contextWF_good ok trivial))
  | letE v b ihv ihb =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨⟨dv, Bv⟩, R₁⟩, n₁⟩, hv, ⟨⟨⟨db, Bb⟩, R₂⟩, n₂⟩, hb, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    obtain ⟨kv, fv⟩ := ihv _ _ _ _ _ _ _ hv
    obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
    refine ⟨fun c hc ↦ kb c (kv c hc), fun sat hσ ok ↦ ?_⟩
    relations at hσ
    have rv := fv (satisfies_of kb sat) hσ.1 ok
    read_back_inst
    exact let_result ok rv (fb sat hσ.2 (ok.cons rv))
  | ite c a b ihc iha ihb =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨⟨dc, Bc⟩, R₁⟩, n₁⟩, hc, ⟨⟨⟨da, Ba⟩, R₂⟩, n₂⟩, ha, ⟨⟨⟨db, Bb⟩, R₃⟩, n₃⟩, hb,
      ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    obtain ⟨kc, fc⟩ := ihc _ _ _ _ _ _ _ hc
    obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
    obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
    refine ⟨fun c hc ↦ kb c (ka c (kc c hc)), fun sat hσ ok ↦ ?_⟩
    relations at hσ
    obtain ⟨⟨sc, hσc⟩, ⟨sa, hσa⟩, sb, hσb⟩ := hσ
    read_back_inst
    exact ite_result ok
      ((fc (satisfies_of (fun c h ↦ kb c (ka c h)) sat) hσc ok).cast sc)
      ((fa (satisfies_of kb sat) hσa ok).cast sa) ((fb sat hσb ok).cast sb)
  | add a b iha ihb =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨⟨da, Ba⟩, R₁⟩, n₁⟩, ha, ⟨⟨⟨db, Bb⟩, R₂⟩, n₂⟩, hb, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
    obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
    refine ⟨fun c hc ↦ kb c (ka c hc), fun sat hσ ok ↦ ?_⟩
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
    read_back_inst
    exact add_result ok ((fa (satisfies_of kb sat) hσa ok).cast sa) ((fb sat hσb ok).cast sb)
  | mul a b iha ihb =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨⟨da, Ba⟩, R₁⟩, n₁⟩, ha, ⟨⟨⟨db, Bb⟩, R₂⟩, n₂⟩, hb, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
    obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
    refine ⟨fun c hc ↦ List.mem_append_left _ (kb c (ka c hc)), fun sat hσ ok ↦ ?_⟩
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
    have sat₂ := satisfies_of (fun c ↦ List.mem_append_left _) sat
    -- The separation constraints: a site of both factors is G.
    have apart : ∀ x ∈ Ba, σ.affinities x = .E → x ∉ Bb := fun x hx hE hx' ↦ by
      have := sat _ (List.mem_append_right _ (List.mem_map.2 ⟨x, List.mem_inter_iff.2 ⟨hx, hx'⟩,
        rfl⟩))
      simp only [AffinityTerm.eval, hE, sub_float_iff] at this
      simp at this
    read_back_inst
    exact mul_result ok ((fa (satisfies_of kb sat₂) hσa ok).cast sa) ((fb sat₂ hσb ok).cast sb)
      apart
  | lt a b iha ihb =>
    intro env R n d B R' n' h
    unfold_bunched h
    obtain ⟨⟨⟨⟨da, Ba⟩, R₁⟩, n₁⟩, ha, ⟨⟨⟨db, Bb⟩, R₂⟩, n₂⟩, hb, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
    obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
    obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
    refine ⟨fun c hc ↦ kb c (ka c hc), fun sat hσ ok ↦ ?_⟩
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
    read_back_inst
    exact lt_result ((fa (satisfies_of kb sat) hσa ok).cast sa) ((fb sat hσb ok).cast sb)
  | uniform r a b iha ihb =>
    intro env R n d B R' n' h
    cases r <;>
    · unfold_bunched h
      obtain ⟨⟨⟨⟨da, Ba⟩, R₁⟩, n₁⟩, ha, ⟨⟨⟨db, Bb⟩, R₂⟩, n₂⟩, hb, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
      obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
      obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
      refine ⟨fun c hc ↦ kb c (ka c (by simp [hc])), fun sat hσ ok ↦ ?_⟩
      relations at hσ
      obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
      read_back_inst
      exact uniform_result ok ((fa (satisfies_of kb sat) hσa ok).cast sa)
        ((fb sat hσb ok).cast sb)
  | gaussian r a b iha ihb =>
    intro env R n d B R' n' h
    cases r <;>
    · unfold_bunched h
      obtain ⟨⟨⟨⟨da, Ba⟩, R₁⟩, n₁⟩, ha, ⟨⟨⟨db, Bb⟩, R₂⟩, n₂⟩, hb, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
      obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
      obtain ⟨kb, fb⟩ := ihb _ _ _ _ _ _ _ hb
      refine ⟨fun c hc ↦ kb c (ka c (by simp [hc])), fun sat hσ ok ↦ ?_⟩
      relations at hσ
      obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
      read_back_inst
      exact gaussian_result ok ((fa (satisfies_of kb sat) hσa ok).cast sa)
        ((fb sat hσb ok).cast sb)
  | bernoulli r a iha =>
    intro env R n d B R' n' h
    cases r <;>
    · unfold_bunched h
      obtain ⟨⟨⟨⟨da, Ba⟩, R₁⟩, n₁⟩, ha, ⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
      obtain ⟨ka, fa⟩ := iha _ _ _ _ _ _ _ ha
      refine ⟨fun c hc ↦ ka c (by simp [hc]), fun sat hσ ok ↦ ?_⟩
      relations at hσ
      obtain ⟨sa, hσa⟩ := hσ
      read_back_inst
      exact bernoulli_result ((fa sat hσa ok).cast sa)
  | _ =>
    intro env R n d B R' n' h
    rw [Frontend.Bunched.generate] at h
    simp [throw, throwThe, MonadExceptOf.throw, StateT.run, StateT.lift, bind] at h
    -- The remaining goals are the error run and the side conditions of the catch-all match.
    all_goals first | simp [StateT.bind, StateT.lift, bind, Except.bind] at h | simp

end Determinize.Proof.Bunched
