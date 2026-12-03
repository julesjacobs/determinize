// The corpus cases on which the simulator and Lean differ, each with the reason: the simulator
// types a product by the symmetric rule (src/core/compiler/infer.ts), and Lean's inference, which
// tests/cases.toml and the fixtures of test/fixtures record, still requires the left factor to be
// G. The simulator makes both factors E where Lean keeps the left one G, so its determinized
// programs and their statistics differ too. The comparisons with Lean skip exactly these cases:
// the manifest's modes (conformance.test.ts, which fails for a case listed here that conforms
// again), the CLI's output (lean-cli.test.ts) and its exact results (exact.test.ts,
// chain.test.ts). Once Lean has the rule and its fixtures are recorded again, this list is empty.
export const leanDiffers: Record<string, string> = {
  "tests/typing/accept/mult.det":
    "symmetric product rule: Lean's modes [G, E, E], the simulator's [E, E, E]",
  "examples/paper/nested-uniform-parameters.det":
    "symmetric product rule: Lean's modes [E, G, E, E, G, E, G, E], the simulator's [E, E, E, E, E, E, E, E]",
  "examples/paper/gamma-product-shape.det":
    "symmetric product rule: Lean's modes [E, G, E], the simulator's [E, E, E]",
};
