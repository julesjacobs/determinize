// Exact values of both programs from their finite models: the exploration and statistics of the
// port of Lean's `Finite/*`, of the source and then of the determinized program, plain or in the
// additive mode, with each complete model's chain, its probability-1 steps contracted.
// Exploration and the solve run in slices of about 50 ms, between which the runner's thread
// handles messages and sends the progress.
import type { Mode } from "./compiler/ast.ts";
import type { Program } from "./compiler/core.ts";
import { contract } from "./finite/chain.ts";
import type { Exploration, Limit, Subject } from "./finite/explore.ts";
import { defaultLimits, explorationMessage, explorer } from "./finite/explore.ts";
import type { Draw, Failure } from "./finite/machine.ts";
import type { Rational } from "./finite/rational.ts";
import { fraction, toNumber } from "./finite/rational.ts";
import type { RewardExploration } from "./finite/reward.ts";
import { rewardExplorer, rewardStatisticsSteps } from "./finite/reward.ts";
import { defaultSolveStates } from "./finite/solve.ts";
import type { Solved } from "./finite/statistics.ts";
import { statisticsSteps } from "./finite/statistics.ts";
import { sliceMs } from "./sampler.ts";

/** An exact number: Lean's fraction, as `.result.json` writes it, and its nearest double. */
export interface Exact {
  fraction: string;
  value: number;
}

/** A range of the source. */
export interface Range {
  from: number;
  to: number;
}

/** A node of a program's contracted chain: a draw with its distribution, as the program names
 * it (`bernoulli`, `discrete`), its mode and the ranges of the sites it may stand for; a return
 * with its value, which in the additive mode is what the run adds last; a rejection; or a cycle
 * that never ends. */
export type ChainNode =
  | { kind: "branch"; distribution: string; mode: Mode; sites: Range[] }
  | { kind: "returned"; value: string }
  | { kind: "rejected" }
  | { kind: "diverges" };

/** An edge of a contracted chain, between nodes numbered from 0, with its probability and the
 * reward its path adds, as Lean's fractions. */
export interface ChainEdge {
  from: number;
  to: number;
  probability: string;
  reward: string;
}

/** A program's contracted chain, whose initial node is node 0, with the reward on the way to it;
 * or, for a chain larger than the page draws, its counts. */
export type ChainData =
  | { kind: "chain"; entry: string; nodes: ChainNode[]; edges: ChainEdge[] }
  | { kind: "too large"; nodes: number; edges: number };

/** The largest chain that the simulator draws. */
export const chainCap = { nodes: 30, edges: 60 };

/**
 * What exploration found for one program: its finite model's exact values; a model of more states
 * than the exact solver takes; or why it has none: a draw that only a sample can give (`draw`, the
 * site's distribution), a run that fails (`fails`), an output that isn't a number, or one of the
 * exploration's limits. `message` is what Lean's CLI prints. `sites` are the ranges of the sites
 * that the failing state may stand for (`Machine.sitesLike`). `error` is the simulator's own
 * failure, which Lean doesn't have. A complete model has its chain.
 */
export type ExactOutcome =
  | {
      kind: "finite";
      states: number;
      returnProbability: Exact;
      rejectionProbability: Exact;
      /** The mean and the variance given that the program returns; null if it never does. */
      mean: Exact | null;
      variance: Exact | null;
      chain: ChainData;
    }
  | { kind: "too many"; states: number; maxStates: number; message: string; chain: ChainData }
  | { kind: "draw"; distribution: string; sites: Range[]; state: number; message: string }
  | { kind: "fails"; detail: string; sites: Range[]; state: number; message: string }
  | { kind: "not a number"; state: number; message: string }
  | { kind: "limit"; limit: Limit; discovered: number; message: string }
  | { kind: "unsolved"; message: string }
  | { kind: "error"; message: string };

/** One program's exploration so far: running, with the states found; the solve of its complete
 * model; or its outcome. */
export type ExactState =
  | { kind: "exploring"; discovered: number }
  | { kind: "solving"; states: number }
  | ExactOutcome;

function exact(q: Rational): Exact {
  return { fraction: fraction(q), value: toNumber(q) };
}

function ranges(sites: Program[]): Range[] {
  return sites.map(({ from, to }) => ({ from, to }));
}

/** The chain of a complete model, with the draw of each branching state, up to the cap. */
export function chainData(
  exploration: Extract<Exploration | RewardExploration, { kind: "complete" }>,
): ChainData {
  const chain = contract(exploration.model);
  if (chain.nodes.length > chainCap.nodes || chain.edges.length > chainCap.edges) {
    return { kind: "too large", nodes: chain.nodes.length, edges: chain.edges.length };
  }
  const nodes = chain.nodes.map((node): ChainNode => {
    if (node.kind === "returned") return { kind: "returned", value: fraction(node.value) };
    if (node.kind !== "branch") return { kind: node.kind };
    const draw: Draw | null = exploration.draws[node.state];
    if (!draw) throw new Error(`state ${node.state} branches without a draw`);
    const { at, mode, sites } = draw;
    return { kind: "branch", distribution: at.kind, mode, sites: ranges(sites) };
  });
  const edges = chain.edges.map(({ from, to, probability, reward }) => ({
    from,
    to,
    probability: fraction(probability),
    reward: fraction(reward),
  }));
  return { kind: "chain", entry: fraction(chain.entry), nodes, edges };
}

function failed(failure: Failure, state: number, message: string): ExactOutcome {
  if (failure.kind === "nonnumericResult") return { kind: "not a number", state, message };
  const sites = ranges(failure.sites);
  if (failure.kind === "unsupported") {
    const distribution = failure.at?.kind ?? failure.detail.replace(/^.*\./, "");
    return { kind: "draw", distribution, sites, state, message };
  }
  return { kind: "fails", detail: failure.detail, sites, state, message };
}

/** The outcome of a finished exploration, with the statistics of a complete one; it yields during
 * the solve, as `eliminate` does. */
export function* outcomeSteps(
  exploration: Exploration | RewardExploration,
  maxStates = defaultSolveStates,
): Generator<void, ExactOutcome> {
  if (exploration.kind === "failed") {
    return failed(exploration.failure, exploration.state, explorationMessage(exploration));
  }
  if (exploration.kind === "incomplete") {
    const { limit, discovered } = exploration;
    return { kind: "limit", limit, discovered, message: explorationMessage(exploration) };
  }
  const { model } = exploration;
  const solved: Solved =
    "edges" in model
      ? yield* rewardStatisticsSteps(model, maxStates)
      : yield* statisticsSteps(model, maxStates);
  if (!solved.ok) {
    if (model.size <= maxStates) return { kind: "unsolved", message: solved.message };
    const chain = chainData(exploration);
    return { kind: "too many", states: model.size, maxStates, message: solved.message, chain };
  }
  const { result } = solved;
  return {
    kind: "finite",
    states: result.states,
    returnProbability: exact(result.returnMass),
    rejectionProbability: exact(result.rejectionProbability),
    mean: result.conditionalMean && exact(result.conditionalMean),
    variance: result.conditionalVariance && exact(result.conditionalVariance),
    chain: chainData(exploration),
  };
}

/** Both programs' explorations, in slices. */
export interface ProgramsExploration {
  /** Each program's exploration so far, or its outcome. */
  states: Record<Subject, ExactState>;
  readonly done: boolean;
  /** Goes on for about 50 ms. */
  slice(): void;
}

/** The exploration of `program` in Lean's additive mode or the plain one. */
function start(program: Program, source: Program, additive: boolean) {
  return additive
    ? rewardExplorer(program, source, defaultLimits)
    : explorer(program, source, defaultLimits);
}

/** The explorations of `programs`, the source first; `now` is the slices' clock. */
export function exploreBoth(
  programs: Record<Subject, Program>,
  additive = true,
  now = () => performance.now(),
): ProgramsExploration {
  const { source } = programs;
  const states: Record<Subject, ExactState> = {
    source: { kind: "exploring", discovered: 0 },
    determinized: { kind: "exploring", discovered: 0 },
  };
  const queue = (["source", "determinized"] as const).map((subject) => ({
    subject,
    /** The steps of its exploration, once that has begun. */
    exploration: null as ReturnType<typeof start> | null,
    /** The solve of its complete exploration, once that has ended. */
    solving: null as Generator<void, ExactOutcome> | null,
  }));
  return {
    states,
    get done() {
      return queue.length === 0;
    },
    slice() {
      const deadline = now() + sliceMs;
      const late = () => now() >= deadline;
      while (queue.length > 0) {
        const [next] = queue;
        const { subject } = next;
        try {
          next.exploration ??= start(programs[subject], source, additive);
          if (!next.solving) {
            const result = next.exploration.run(late);
            if (!result) {
              const { discovered } = next.exploration.progress();
              states[subject] = { kind: "exploring", discovered };
              return;
            }
            next.solving = outcomeSteps(result);
          }
          let step = next.solving.next();
          while (!step.done && !late()) step = next.solving.next();
          if (!step.done) {
            states[subject] = {
              kind: "solving",
              states: next.exploration.progress().discovered,
            };
            return;
          }
          states[subject] = step.value;
        } catch (error) {
          states[subject] = { kind: "error", message: String(error) };
        }
        queue.shift();
        if (late()) return;
      }
    },
  };
}
