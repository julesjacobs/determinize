import Determinize.Proof.Frontend.Ground
import Determinize.Proof.Frontend.Typing

/-!
# Soundness of generation (Lemma S)

Every ground substitution that solves the constraints of a draft types its read-back program at
the instance of the draft's type. Each cast becomes one subsumption step, and a product is
typed by the rule of its G factor. The read-back program under any affinities is an annotation
of the input: it keeps the input's constructors, and a site that requests G is G
(`generate_admits`).
-/

namespace Determinize.Proof.Frontend
open Determinize.Frontend Spec.Paper Ground

/-- The read-back program of a draft annotates the input, whatever the affinities. -/
theorem generate_admits : ∀ (e : Input) (Γ : List UType) (n : Nat) (d : Draft) (n' : Nat),
    (generate Γ e).run n = .ok (d, n') → ∀ ρ, e.Admits (d.program ρ) := by
  intro e
  induction e with
  | bvar i =>
    intro Γ n d n' h ρ
    rw [generate] at h
    cases hi : Γ[i]? with
    | none => simp [hi, throw, throwThe, MonadExceptOf.throw, StateT.run, StateT.lift, bind,
        Except.bind] at h
    | some t =>
      simp only [hi, StateT.run_pure, pure_eq_ok, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      read_back
      exact rfl
  | reject =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact trivial
  | unit =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact trivial
  | bool b =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact rfl
  | real q =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact rfl
  | nil =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact trivial
  | lam b ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨db, n₁⟩, hb, rfl, rfl⟩ := h
    have mb := ih _ _ _ _ hb ρ
    read_back
    exact mb
  | fix b ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨db, n₁⟩, hb, rfl, rfl⟩ := h
    have mb := ih _ _ _ _ hb ρ
    read_back
    exact mb
  | app f x ihf ihx =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨df, n₁⟩, hf, ⟨dx, n₂⟩, hx, rfl, rfl⟩ := h
    have mf := ihf _ _ _ _ hf ρ
    have mx := ihx _ _ _ _ hx ρ
    read_back
    exact ⟨mf, mx⟩
  | pair a b iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨ma, mb⟩
  | fst p ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dp, n₁⟩, hp, rfl, rfl⟩ := h
    have mp := ih _ _ _ _ hp ρ
    read_back
    exact mp
  | snd p ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dp, n₁⟩, hp, rfl, rfl⟩ := h
    have mp := ih _ _ _ _ hp ρ
    read_back
    exact mp
  | inl v ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dv, n₁⟩, hv, rfl, rfl⟩ := h
    have mv := ih _ _ _ _ hv ρ
    read_back
    exact mv
  | inr v ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dv, n₁⟩, hv, rfl, rfl⟩ := h
    have mv := ih _ _ _ _ hv ρ
    read_back
    exact mv
  | matchSum s a b ihs iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨ds, n₁⟩, hs, ⟨da, n₂⟩, ha, ⟨db, n₃⟩, hb, rfl, rfl⟩ := h
    have ms := ihs _ _ _ _ hs ρ
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨ms, ma, mb⟩
  | cons hd tl ihh iht =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dh, n₁⟩, hh, ⟨dt, n₂⟩, ht, rfl, rfl⟩ := h
    have mh := ihh _ _ _ _ hh ρ
    have mt := iht _ _ _ _ ht ρ
    read_back
    exact ⟨mh, mt⟩
  | matchList s nc cc ihs ihn ihc =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨ds, n₁⟩, hs, ⟨dn, n₂⟩, hn, ⟨dc, n₃⟩, hc, rfl, rfl⟩ := h
    have ms := ihs _ _ _ _ hs ρ
    have mn := ihn _ _ _ _ hn ρ
    have mc := ihc _ _ _ _ hc ρ
    read_back
    exact ⟨ms, mn, mc⟩
  | ite c a b ihc iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dc, n₁⟩, hc, ⟨da, n₂⟩, ha, ⟨db, n₃⟩, hb, rfl, rfl⟩ := h
    have mc := ihc _ _ _ _ hc ρ
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨mc, ma, mb⟩
  | letE v b ihv ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨dv, n₁⟩, hv, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    have mv := ihv _ _ _ _ hv ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨mv, mb⟩
  | neg b ih =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨db, n₁⟩, hb, rfl, rfl⟩ := h
    have mb := ih _ _ _ _ hb ρ
    read_back
    exact mb
  | add a b iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨ma, mb⟩
  | mul a b iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨ma, mb⟩
  | div a b iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨ma, mb⟩
  | lt a b iha ihb =>
    intro Γ n d n' h ρ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    have ma := iha _ _ _ _ ha ρ
    have mb := ihb _ _ _ _ hb ρ
    read_back
    exact ⟨ma, mb⟩
  | uniform r a b iha ihb =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      have ma := iha _ _ _ _ ha ρ
      have mb := ihb _ _ _ _ hb ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma, mb⟩
  | gaussian r a b iha ihb =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      have ma := iha _ _ _ _ ha ρ
      have mb := ihb _ _ _ _ hb ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma, mb⟩
  | beta r a b iha ihb =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      have ma := iha _ _ _ _ ha ρ
      have mb := ihb _ _ _ _ hb ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma, mb⟩
  | gamma r a b iha ihb =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      have ma := iha _ _ _ _ ha ρ
      have mb := ihb _ _ _ _ hb ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma, mb⟩
  | discrete r p ih =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨dp, n₁⟩, hp, rfl, rfl⟩ := h
      have mp := ih _ _ _ _ hp ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], mp⟩
  | poisson r a ih =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, rfl, rfl⟩ := h
      have ma := ih _ _ _ _ ha ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma⟩
  | bernoulli r a ih =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, rfl, rfl⟩ := h
      have ma := ih _ _ _ _ ha ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma⟩
  | exponential r a ih =>
    intro Γ n d n' h ρ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, rfl, rfl⟩ := h
      have ma := ih _ _ _ _ ha ρ
      read_back
      exact ⟨by simp [UType.affinity, AffinityTerm.eval, general], ma⟩

/-- A subtype of a float type is a float type. -/
theorem eq_float_of_sub_float {T : Ty} {m : Affinity} (h : Ty.Sub T (.float m)) :
    ∃ m', T = .float m' := by
  cases h <;> exact ⟨_, rfl⟩

/-- Lemma S. -/
theorem generate_sound (σ : Ground) : ∀ (e : Input) (Γ : List UType) (n : Nat) (d : Draft)
    (n' : Nat), (generate Γ e).run n = .ok (d, n') → σ.Solves d.relations →
      Typed (Γ.map σ.inst) (interpret (d.program σ.affinities)) (σ.inst d.ty) := by
  intro e
  induction e with
  | bvar i =>
    intro Γ n d n' h _
    rw [generate] at h
    cases hi : Γ[i]? with
    | none => simp [hi, throw, throwThe, MonadExceptOf.throw, StateT.run, StateT.lift, bind,
        Except.bind] at h
    | some t =>
      simp only [hi, StateT.run_pure, pure_eq_ok, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      read_back
      exact .bvar (hasVar_iff.2 (by simp [hi]))
  | reject =>
    intro Γ n d n' h _
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact .reject
  | unit =>
    intro Γ n d n' h _
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact .unit
  | bool b =>
    intro Γ n d n' h _
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact .bool
  | real q =>
    intro Γ n d n' h _
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact .real
  | nil =>
    intro Γ n d n' h _
    unfold_generate h
    obtain ⟨rfl, rfl⟩ := h
    read_back
    exact .nil
  | lam b ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨db, n₁⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    have tb := ih _ _ _ _ hb hσ
    read_back
    exact .lam tb
  | fix b ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨db, n₁⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨sb, hσb⟩ := hσ
    have tb := ih _ _ _ _ hb hσb
    read_back
    exact .fix (tb.sub sb)
  | app f x ihf ihx =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨df, n₁⟩, hf, ⟨dx, n₂⟩, hx, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sf, hσf⟩, sx, hσx⟩ := hσ
    have tf := ihf _ _ _ _ hf hσf
    have tx := ihx _ _ _ _ hx hσx
    read_back
    exact .app (tf.sub sf) (tx.sub sx)
  | pair a b iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨hσa, hσb⟩ := hσ
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .pair ta tb
  | fst p ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dp, n₁⟩, hp, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨sp, hσp⟩ := hσ
    have tp := ih _ _ _ _ hp hσp
    read_back
    exact .fst (tp.sub sp)
  | snd p ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dp, n₁⟩, hp, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨sp, hσp⟩ := hσ
    have tp := ih _ _ _ _ hp hσp
    read_back
    exact .snd (tp.sub sp)
  | inl v ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dv, n₁⟩, hv, rfl, rfl⟩ := h
    relations at hσ
    have tv := ih _ _ _ _ hv hσ
    read_back
    exact .inl tv
  | inr v ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dv, n₁⟩, hv, rfl, rfl⟩ := h
    relations at hσ
    have tv := ih _ _ _ _ hv hσ
    read_back
    exact .inr tv
  | matchSum s a b ihs iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨ds, n₁⟩, hs, ⟨da, n₂⟩, ha, ⟨db, n₃⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨ss, hσs⟩, ⟨sa, hσa⟩, sb, hσb⟩ := hσ
    have ts := ihs _ _ _ _ hs hσs
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .matchSum (ts.sub ss) (ta.sub sa) (tb.sub sb)
  | cons hd tl ihh iht =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dh, n₁⟩, hh, ⟨dt, n₂⟩, ht, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sh, hσh⟩, st, hσt⟩ := hσ
    have th := ihh _ _ _ _ hh hσh
    have tt := iht _ _ _ _ ht hσt
    read_back
    exact .cons (th.sub sh) (tt.sub st)
  | matchList s nc cc ihs ihn ihc =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨ds, n₁⟩, hs, ⟨dn, n₂⟩, hn, ⟨dc, n₃⟩, hc, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨ss, hσs⟩, ⟨sn, hσn⟩, sc, hσc⟩ := hσ
    have ts := ihs _ _ _ _ hs hσs
    have tn := ihn _ _ _ _ hn hσn
    have tc := ihc _ _ _ _ hc hσc
    read_back
    exact .matchList (ts.sub ss) (tn.sub sn) (tc.sub sc)
  | ite c a b ihc iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dc, n₁⟩, hc, ⟨da, n₂⟩, ha, ⟨db, n₃⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sc, hσc⟩, ⟨sa, hσa⟩, sb, hσb⟩ := hσ
    have tc := ihc _ _ _ _ hc hσc
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .ite (tc.sub sc) (ta.sub sa) (tb.sub sb)
  | letE v b ihv ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨dv, n₁⟩, hv, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨hσv, hσb⟩ := hσ
    have tv := ihv _ _ _ _ hv hσv
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .letE tv tb
  | neg b ih =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨db, n₁⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨sb, hσb⟩ := hσ
    have tb := ih _ _ _ _ hb hσb
    read_back
    exact .neg (tb.sub sb)
  | add a b iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .add (ta.sub sa) (tb.sub sb)
  | mul a b iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, one, hσb⟩ := hσ
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    obtain ⟨ma, ea⟩ := eq_float_of_sub_float sa
    obtain ⟨mb, eb⟩ := eq_float_of_sub_float sb
    rw [show σ.inst da.ty = .float ma from ea] at ta
    rw [show σ.inst db.ty = .float mb from eb] at tb
    rw [ea] at sa
    rw [eb] at sb
    cases ma with
    | G => exact .mul ta (tb.sub sb)
    | E =>
      cases mb with
      | G => exact .mulRight (ta.sub sa) tb
      | E => exact (one ⟨ea, eb⟩).elim
  | div a b iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .div (ta.sub sa) (tb.sub sb)
  | lt a b iha ihb =>
    intro Γ n d n' h hσ
    unfold_generate h
    obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
    relations at hσ
    obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
    have ta := iha _ _ _ _ ha hσa
    have tb := ihb _ _ _ _ hb hσb
    read_back
    exact .lt (ta.sub sa) (tb.sub sb)
  | uniform r a b iha ihb =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
      have ta := iha _ _ _ _ ha hσa
      have tb := ihb _ _ _ _ hb hσb
      read_back
      exact .uniform (ta.sub sa) (tb.sub sb)
  | gaussian r a b iha ihb =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
      have ta := iha _ _ _ _ ha hσa
      have tb := ihb _ _ _ _ hb hσb
      read_back
      exact .gaussian (ta.sub sa) (tb.sub sb)
  | beta r a b iha ihb =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
      have ta := iha _ _ _ _ ha hσa
      have tb := ihb _ _ _ _ hb hσb
      read_back
      exact .beta (ta.sub sa) (tb.sub sb)
  | gamma r a b iha ihb =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, ⟨db, n₂⟩, hb, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨⟨sa, hσa⟩, sb, hσb⟩ := hσ
      have ta := iha _ _ _ _ ha hσa
      have tb := ihb _ _ _ _ hb hσb
      read_back
      exact .gamma (ta.sub sa) (tb.sub sb)
  | discrete r p ih =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨dp, n₁⟩, hp, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨sp, hσp⟩ := hσ
      have tp := ih _ _ _ _ hp hσp
      read_back
      exact .discrete (tp.sub sp)
  | poisson r a ih =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨sa, hσa⟩ := hσ
      have ta := ih _ _ _ _ ha hσa
      read_back
      exact .poisson (ta.sub sa)
  | bernoulli r a ih =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨sa, hσa⟩ := hσ
      have ta := ih _ _ _ _ ha hσa
      read_back
      exact .bernoulli (ta.sub sa)
  | exponential r a ih =>
    intro Γ n d n' h hσ
    rcases r with _ | _ | _ <;>
    · unfold_generate h
      obtain ⟨⟨da, n₁⟩, ha, rfl, rfl⟩ := h
      relations at hσ
      obtain ⟨sa, hσa⟩ := hσ
      have ta := ih _ _ _ _ ha hσa
      read_back
      exact .exponential (ta.sub sa)

end Determinize.Proof.Frontend
