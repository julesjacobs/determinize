import Determinize.Frontend.Parser
import Determinize.Frontend.Elaborate
import Determinize.Theorems

namespace Determinize.Frontend
open Spec Spec.Paper

/-- A compiled program: the resolved input, the annotated program and type that `infer` returns,
and the guarantee of `Theorems.inference_correctness` for them. The program is a union of typed
annotations and need not be typed itself. -/
structure Program where
  input : Input
  annotated : Annotated
  ty : Ty
  aligned : input.Matches annotated
  union : UnionOfAnnotations input annotated

/-- The annotated program as a core program, which the runtime and the finite models run. -/
def Program.source (p : Program) : Core := p.annotated.toCore

def compile (text : String) : Except String Program := do
  let input ← elaborate (← parse text)
  match inferred : infer input with
  | .ok (annotated, ty) =>
    have correct := inferred ▸ Theorems.inference_correctness input
    return { input, annotated, ty, aligned := correct.1, union := correct.2.1 }
  | .error message => throw message

end Determinize.Frontend
