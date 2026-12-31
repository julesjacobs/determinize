// What the simulator says of a program's exact values: how far the exploration of its finite model
// is, and why it has none.
import type { ExactState, Range } from "./exact.ts";
import { thin } from "./format.ts";

/** Why a draw has no finite model: a continuous law, or Poisson's infinitely many outcomes. */
const draws: Record<string, string> = {
  uniform: "uniform draw{at} is continuous",
  gaussian: "Gaussian draw{at} is continuous",
  exponential: "exponential draw{at} is continuous",
  beta: "beta draw{at} is continuous",
  gamma: "gamma draw{at} is continuous",
  poisson: "Poisson draw{at} has infinitely many outcomes",
};

/** Lean's limits as the reasons name them. */
const limits = {
  states: "More than 10 000 states, Lean's limit.",
  edges: "More than 100 000 transitions, Lean's limit.",
  stateBytes: "A state larger than 1 000 000 bytes, Lean's limit.",
};

/** What the row "Model" says of a program. */
export function modelText(state: ExactState): string {
  switch (state.kind) {
    case "exploring":
      return state.discovered > 0 ? `${thin(state.discovered)} states…` : "computing…";
    case "solving":
      return "solving…";
    case "finite":
    case "too many":
      return `${thin(state.states)} states`;
    case "limit":
      return "too large";
    case "unsolved":
    case "error":
      return "–";
    default:
      return "none";
  }
}

/** The lines of `sites` in `source`, as a phrase: " on line 3", " on line 1 or 3". */
function onLines(sites: Range[], source: string) {
  const lines = [...new Set(sites.map(({ from }) => source.slice(0, from).split("\n").length))];
  lines.sort((a, b) => a - b);
  const last = lines.pop();
  if (last === undefined) return "";
  return ` on line ${lines.length > 0 ? `${lines.join(", ")} or ${last}` : last}`;
}

/** Why a program has no exact values, in `source`; null where it has them or may still. */
export function reasonText(state: ExactState, source: string): string | null {
  switch (state.kind) {
    case "exploring":
    case "solving":
    case "finite":
      return null;
    case "draw": {
      const why = draws[state.distribution] ?? `${state.distribution} draw{at} has no finite model`;
      const at = onLines(state.sites, source);
      return `${at ? "The" : "A"} ${why.replace("{at}", at)}.`;
    }
    case "fails":
      return `A run fails${onLines(state.sites, source)}: ${state.detail}.`;
    case "not a number":
      return "The output isn't a number.";
    case "limit":
      return limits[state.limit];
    case "too many":
      return `More states than the ${thin(state.maxStates)} that Lean solves exactly; Lean passes larger models to the Storm model checker.`;
    case "unsolved":
      return `The exact solver failed: ${state.message}.`;
    case "error":
      return `The simulator couldn't compute them: ${state.message}`;
  }
}

/** Whether a program has a chain: its model is complete. */
export function hasChain(state: ExactState) {
  return state.kind === "finite" || state.kind === "too many";
}
