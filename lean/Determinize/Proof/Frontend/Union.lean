import Determinize.Proof.Frontend.Ground
import Determinize.Proof.Frontend.Affinity
import Determinize.Spec.Inference

/-!
# Read-back of joins, and the sites of a program

The union of annotations is read back from the join of their affinities: read-back depends on
the affinities of the site types only (`program_congr`) and commutes with joins
(`interpret_program_join`). Two programs with the same constructors are related site by site
exactly when their lists of sites are related (`sitewise_iff_sites`).
-/

namespace Determinize.Proof.Frontend
open Determinize.Frontend Spec Spec.Paper

/-! ## Read-back depends on the sites only -/

theorem rebuild_congr (e : Input) (m m' : Affinity) (children : List Annotated)
    (h : isSite e = true → m = m') : Draft.rebuild e m children = Draft.rebuild e m' children := by
  by_cases site : isSite e = true
  · rw [h site]
  · match children with
    | [] | [_] | [_, _] | [_, _, _] | _ :: _ :: _ :: _ :: _ =>
      cases e <;> simp_all [Draft.rebuild, isSite]

/-- Affinities that agree on the types of the sites give the same program. -/
theorem program_congr {ρ ρ' : AffinityVar → Affinity} (d : Draft)
    (h : ∀ t ∈ d.siteTypes, t.affinity ρ = t.affinity ρ') : d.program ρ = d.program ρ' := by
  induction d using Draft.induction with
  | node e t children ih =>
    simp only [Draft.siteTypes, List.mem_append, List.mem_flatMap] at h
    rw [Draft.program, Draft.program]
    have same : children.map (Draft.program ρ) = children.map (Draft.program ρ') :=
      List.map_congr_left fun c mem ↦ ih c mem fun t ht ↦ h t (.inr ⟨c, mem, ht⟩)
    rw [same]
    exact rebuild_congr e _ _ _ fun site ↦ h t (.inl (by simp [site]))
  | cast body t ih =>
    rw [Draft.program, Draft.program]
    exact ih (by simpa only [Draft.siteTypes] using h)
  | factor body t other ih =>
    rw [Draft.program, Draft.program]
    exact ih (by simpa only [Draft.siteTypes] using h)

/-! ## Read-back of a join -/

/-- The pointwise maximum of two assignments. -/
def joinAffinities (ρ ρ' : AffinityVar → Affinity) : AffinityVar → Affinity :=
  fun v ↦ affinityJoin (ρ v) (ρ' v)

theorem affinity_join (ρ ρ' : AffinityVar → Affinity) (t : UType) :
    t.affinity (joinAffinities ρ ρ') = affinityJoin (t.affinity ρ) (t.affinity ρ') := by
  cases t with
  | float a => exact eval_join ρ ρ' a
  | _ => rfl

theorem interpret_rebuild_join (e : Input) (m m' : Affinity) (f g h : Draft → Annotated)
    (children : List Draft)
    (ih : ∀ c ∈ children, interpret (h c) = (interpret (f c)).join (interpret (g c))) :
    interpret (Draft.rebuild e (affinityJoin m m') (children.map h)) =
      (interpret (Draft.rebuild e m (children.map f))).join
        (interpret (Draft.rebuild e m' (children.map g))) := by
  have site : DistributionAction.sample (affinityJoin m m') =
      (DistributionAction.sample m).join (.sample m') := by
    cases m <;> cases m' <;> rfl
  match children, ih with
  | [], _ => cases e <;> rfl
  | [a], ih =>
    have ha := ih a (by simp)
    simp only [interpret, Annotated.toCore, Expr.join] at ha
    cases e <;>
      simp only [Draft.rebuild, List.map, interpret, Annotated.toCore, Expr.map, Expr.join,
        Expr.zipSites, id_eq, site, ha]
  | [a, b], ih =>
    have ha := ih a (by simp)
    have hb := ih b (by simp)
    simp only [interpret, Annotated.toCore, Expr.join] at ha hb
    cases e <;>
      simp only [Draft.rebuild, List.map, interpret, Annotated.toCore, Expr.map, Expr.join,
        Expr.zipSites, id_eq, site, ha, hb]
  | [a, b, c], ih =>
    have ha := ih a (by simp)
    have hb := ih b (by simp)
    have hc := ih c (by simp)
    simp only [interpret, Annotated.toCore, Expr.join] at ha hb hc
    cases e <;>
      simp only [Draft.rebuild, List.map, interpret, Annotated.toCore, Expr.map, Expr.join,
        Expr.zipSites, ha, hb, hc]
  | _ :: _ :: _ :: _ :: _, _ => rfl

/-- The program of a join of affinities is the join of the programs. -/
theorem interpret_program_join (ρ ρ' : AffinityVar → Affinity) (d : Draft) :
    interpret (d.program (joinAffinities ρ ρ')) =
      (interpret (d.program ρ)).join (interpret (d.program ρ')) := by
  induction d using Draft.induction with
  | node e t children ih =>
    rw [Draft.program, Draft.program, Draft.program, affinity_join]
    exact interpret_rebuild_join e _ _ _ _ _ children ih
  | cast body t ih => rw [Draft.program, Draft.program, Draft.program]; exact ih
  | factor body t other ih => rw [Draft.program, Draft.program, Draft.program]; exact ih

theorem interpret_program_foldl (d : Draft) (ρ₀ : AffinityVar → Affinity)
    (ρs : List (AffinityVar → Affinity)) :
    (ρs.map fun ρ ↦ interpret (d.program ρ)).foldl Expr.join (interpret (d.program ρ₀)) =
      interpret (d.program (ρs.foldl joinAffinities ρ₀)) := by
  induction ρs generalizing ρ₀ with
  | nil => rfl
  | cons ρ ρs ih =>
    rw [List.map_cons, List.foldl_cons, List.foldl_cons, ← interpret_program_join, ih]

/-- A join of assignments is E at a variable exactly where one of them is. -/
theorem foldl_join_eq_E (ρ₀ : AffinityVar → Affinity) (ρs : List (AffinityVar → Affinity))
    (v : AffinityVar) :
    (ρs.foldl joinAffinities ρ₀) v = .E ↔ ρ₀ v = .E ∨ ∃ ρ ∈ ρs, ρ v = .E := by
  induction ρs generalizing ρ₀ with
  | nil => simp
  | cons ρ ρs ih =>
    have head : joinAffinities ρ₀ ρ v = .E ↔ ρ₀ v = .E ∨ ρ v = .E := by
      unfold joinAffinities
      cases ρ₀ v <;> cases ρ v <;> simp [affinityJoin]
    rw [List.foldl_cons, ih, head]
    simp only [List.mem_cons, exists_eq_or_imp, or_assoc]

/-! ## Sites -/

private theorem forall₂_append_iff {α β : Type} {R : α → β → Prop} {l₁ l₂ : List α}
    {l₁' l₂' : List β} (h : l₁.length = l₁'.length) :
    List.Forall₂ R (l₁ ++ l₂) (l₁' ++ l₂') ↔ List.Forall₂ R l₁ l₁' ∧ List.Forall₂ R l₂ l₂' := by
  induction l₁ generalizing l₁' with
  | nil => cases l₁' <;> simp_all
  | cons a l₁ ih =>
    cases l₁' with
    | nil => simp at h
    | cons b l₁' =>
      simp only [List.cons_append, List.forall₂_cons, ih (by simpa using h), and_assoc]

theorem sitewise_length {Literal Site Site' : Type} {R : Site → Site' → Prop} :
    ∀ {a : Expr Literal Site} {b : Expr Literal Site'},
      a.Sitewise R b → a.sites.length = b.sites.length := by
  intro a
  induction a with
  | bvar | reject | unit | bool | real | nil =>
    intro b h
    cases b <;> simp_all [Expr.Sitewise, Expr.sites]
  | lam a ih | fix a ih | fst a ih | snd a ih | inl a ih | inr a ih | neg a ih =>
    intro b h
    cases b <;> simp only [Expr.Sitewise] at h
    all_goals simpa only [Expr.sites] using ih h
  | app a b iha ihb | pair a b iha ihb | cons a b iha ihb | letE a b iha ihb | add a b iha ihb
  | mul a b iha ihb | div a b iha ihb | lt a b iha ihb =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h
    all_goals simp only [Expr.sites, List.length_append, iha h.1, ihb h.2]
  | matchSum a b c iha ihb ihc | matchList a b c iha ihb ihc | ite a b c iha ihb ihc =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h
    all_goals simp only [Expr.sites, List.length_append, iha h.1, ihb h.2.1, ihc h.2.2]
  | poisson s a ih | discrete s a ih | bernoulli s a ih | exponential s a ih =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h
    all_goals simp only [Expr.sites, List.length_cons, ih h.2]
  | uniform s a b iha ihb | gaussian s a b iha ihb | beta s a b iha ihb | gamma s a b iha ihb =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h
    all_goals simp only [Expr.sites, List.length_cons, List.length_append, iha h.2.1, ihb h.2.2]

/-- Between programs with the same constructors, a relation holds site by site exactly when it
holds between the lists of their sites. -/
theorem sitewise_iff_sites {Literal Site Site' : Type} {R R' : Site → Site' → Prop} :
    ∀ {a : Expr Literal Site} {b : Expr Literal Site'},
      a.Sitewise R b → (a.Sitewise R' b ↔ List.Forall₂ R' a.sites b.sites) := by
  intro a
  induction a with
  | bvar | reject | unit | bool | real | nil =>
    intro b h
    cases b <;> simp_all [Expr.Sitewise, Expr.sites]
  | lam a ih | fix a ih | fst a ih | snd a ih | inl a ih | inr a ih | neg a ih =>
    intro b h
    cases b <;> simp only [Expr.Sitewise] at h ⊢
    all_goals simpa only [Expr.sites] using ih h
  | app a b iha ihb | pair a b iha ihb | cons a b iha ihb | letE a b iha ihb | add a b iha ihb
  | mul a b iha ihb | div a b iha ihb | lt a b iha ihb =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h ⊢
    all_goals
      simp only [Expr.sites, forall₂_append_iff (sitewise_length h.1), iha h.1, ihb h.2]
  | matchSum a b c iha ihb ihc | matchList a b c iha ihb ihc | ite a b c iha ihb ihc =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h ⊢
    all_goals
      simp only [Expr.sites]
      rw [forall₂_append_iff (by
          simp only [List.length_append, sitewise_length h.1, sitewise_length h.2.1]),
        forall₂_append_iff (sitewise_length h.1), iha h.1, ihb h.2.1, ihc h.2.2, and_assoc]
  | poisson s a ih | discrete s a ih | bernoulli s a ih | exponential s a ih =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h ⊢
    all_goals simp only [Expr.sites, List.forall₂_cons, ih h.2]
  | uniform s a b iha ihb | gaussian s a b iha ihb | beta s a b iha ihb | gamma s a b iha ihb =>
    intro e h
    cases e <;> simp only [Expr.Sitewise] at h ⊢
    all_goals
      simp only [Expr.sites, List.forall₂_cons, forall₂_append_iff (sitewise_length h.2.1),
        iha h.2.1, ihb h.2.2]

theorem sitewise_sites {Literal Site Site' : Type} {R : Site → Site' → Prop}
    {a : Expr Literal Site} {b : Expr Literal Site'} (h : a.Sitewise R b) :
    List.Forall₂ R a.sites b.sites :=
  (sitewise_iff_sites h).1 h

/-- Lists related by `R` but not by `R'` differ at some index. -/
theorem exists_index_of_not_forall₂ {α β : Type} {R R' : α → β → Prop} {l : List α}
    {l' : List β} (h : List.Forall₂ R l l') (not : ¬ List.Forall₂ R' l l') :
    ∃ (index : Nat) (a : α) (b : β),
      l[index]? = some a ∧ l'[index]? = some b ∧ R a b ∧ ¬ R' a b := by
  induction h with
  | nil => exact (not .nil).elim
  | @cons a b l l' head _ ih =>
    by_cases here : R' a b
    · obtain ⟨index, a', b', ha, hb, r, r'⟩ := ih fun tail ↦ not (.cons here tail)
      exact ⟨index + 1, a', b', by simpa using ha, by simpa using hb, r, r'⟩
    · exact ⟨0, a, b, rfl, rfl, head, here⟩

/-- Related lists are related at every index of the second. -/
theorem forall₂_getElem? {α β : Type} {R : α → β → Prop} {l : List α} {l' : List β}
    (h : List.Forall₂ R l l') {index : Nat} {b : β} (hb : l'[index]? = some b) :
    ∃ a, l[index]? = some a ∧ R a b := by
  induction h generalizing index with
  | nil => simp at hb
  | @cons a b' l l' head _ ih =>
    cases index with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at hb
      subst hb
      exact ⟨a, rfl, head⟩
    | succ index => exact ih (by simpa using hb)

end Determinize.Proof.Frontend
