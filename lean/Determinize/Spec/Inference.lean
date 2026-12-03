import Determinize.Spec.Frontend
import Determinize.Spec.Rounds

/-!
# Affinity inference

`Frontend.infer` fills the omitted sample affinities of a resolved program `input : Input`.

A product needs one G factor, whichever, so that the annotations at which a program is typed
need not have a greatest one: in `uniform(0, 1) * uniform(1, 2)` either draw may be E, but not
both. Determinization can be repeated instead (`Spec/Rounds.lean`), and rounds reach the union
of typed annotations (`Theorems.rounds_of_annotations`). Inference is measured against that
union.

An *annotation* of `input` gives every site an affinity, G where `input` requests G; a site
that requests E may still be G in it. Annotations of the same input differ only in the
affinities of their sites and are compared site by site in the order `G ≤ E` of
`Ty.Sub.general`.

`Theorems.inference_correctness` states that `infer` returns a program that fills the omitted
affinities of `input`, is the union of typed annotations of `input`, and lies above every
typed annotation: its sites are E exactly where some typed annotation has an E. It fails only
if `input` has no typed annotation, or requests E at a site that is G in all of them.
`Theorems.inference_rounds` concludes that rounds of determinization lead from the returned
program to its determinization.

The statement does not depend on how `infer` works. It determines the output program uniquely,
but not the output type.
-/

namespace Determinize.Spec

open Paper

/-- `annotation` keeps every constructor, literal and variable index of `input`, and gives every
site an affinity: G where `input` requests G. -/
def Paper.Input.Admits (input : Input) (annotation : Annotated) : Prop :=
  input.Sitewise (fun requested affinity ↦ requested = some .G → affinity = .G) annotation

/-- A typed annotation of `input`: closed and well typed at some type. -/
def Annotation (input : Input) (annotation : Annotated) : Prop :=
  input.Admits annotation ∧ ∃ ty, Typed [] (interpret annotation) ty

/-- `program` is the union of typed annotations of `input`: a site of it is E exactly where it is
E in one of them. -/
def UnionOfAnnotations (input : Input) (program : Annotated) : Prop :=
  ∃ first rest, (∀ annotation ∈ first :: rest, Annotation input annotation) ∧
    interpret program =
      (rest.map fun annotation : Annotated ↦ interpret annotation).foldl Expr.join
        (interpret first)

/-- `lower` and `upper` are the same program, except that at every site the affinity of `lower`
is below that of `upper` in the order `G ≤ E`. -/
def AffinityLE : Annotated → Annotated → Prop :=
  Expr.Sitewise fun affinity affinity' ↦ Ty.Sub (.float affinity) (.float affinity')

end Determinize.Spec
