// The runs of both programs with the port of Lean's evaluator: run i of a program and of its
// determinization at seed s + i, as Lean's CLI runs `--seed s --samples N`. They run in slices of
// about 50 ms, between which the runner's thread handles messages.
import type { Analysis } from "./compiler/analyze.ts";
import type { GDraw, Node, Outcome } from "./runtime/eval.ts";
import { display, prepare, run, siteNodes } from "./runtime/eval.ts";
import { discreteOps, uint64 } from "./runtime/sampling.ts";
import type { RunOutcome, Runs, SiteDraws, Summary } from "./statistics.ts";
import { addRuns, noRuns, runsOf } from "./statistics.ts";

/** How long a slice runs: about how often outcomes arrive, and how late a cancel takes effect. */
export const sliceMs = 50;

/** The programs that a run evaluates, prepared for the evaluator, and the indices of their
 * continuous G sites, which determinization keeps. */
export interface Runner {
  source: Node;
  determinized: Node;
  gSites: number[];
}

/** The programs of an analysis: the checked program and its determinization, or a program's
 * counterexample when Lean rejects it only for a mode conflict; none for other rejections. */
export function runnerOf(analysis: Analysis): Runner | null {
  const programs = analysis.ok ? analysis.program : analysis.counterexample?.program;
  if (!programs) return null;
  const source = prepare(programs.source);
  const gSites = siteNodes(source)
    .filter((site) => site.action === "G" && !discreteOps.has(site.op))
    .map((site) => site.index);
  return { source, determinized: prepare(programs.determinized), gSites };
}

/** The seed of run `index` from `seed`: their sum as a UInt64, as Lean's CLI seeds its runs. */
export function runSeed(seed: number, index: number): bigint {
  return uint64(BigInt(seed) + BigInt(index));
}

/** What the CLI takes from an outcome. */
function reported(outcome: Outcome): RunOutcome {
  if (outcome.kind !== "returned") return outcome;
  const { value } = outcome;
  return {
    kind: "returned",
    number: value.tag === "number" ? value.value : null,
    display: display(value),
  };
}

/** Run `index` from `seed` of both programs, with their G traces: the G draws in order. */
export function runIndex(runner: Runner, seed: number, index: number) {
  const at = runSeed(seed, index);
  const traces = { source: [] as GDraw[], determinized: [] as GDraw[] };
  return {
    source: reported(run(runner.source, at, { onGDraw: (draw) => traces.source.push(draw) })),
    determinized: reported(
      run(runner.determinized, at, { onGDraw: (draw) => traces.determinized.push(draw) }),
    ),
    traces,
  };
}

/** The draws of runs with G traces `traces` at each of `sites`. */
export function siteDraws(sites: number[], traces: GDraw[][]): SiteDraws[] {
  const draws = sites.map((site) => ({ site, values: new Float64Array(traces.length) }));
  const bySite = new Map(draws.map((entry) => [entry.site, entry]));
  for (const [run, trace] of traces.entries()) {
    const counts = new Map<number, number>();
    for (const { site, value } of trace) {
      const entry = bySite.get(site);
      if (!entry) continue;
      counts.set(site, (counts.get(site) ?? 0) + 1);
      entry.values[run] = value;
    }
    for (const entry of draws) if (counts.get(entry.site) !== 1) entry.values[run] = NaN;
  }
  return draws;
}

/**
 * The runs of one program: what Lean's CLI reports about them, the number each returned (NaN if
 * none), and the value each drew at each continuous G site (NaN unless it drew there exactly
 * once).
 */
export interface ProgramRuns {
  summary: Summary;
  values: number[];
  draws: Map<number, number[]>;
}

function addTo(runs: ProgramRuns, more: Runs) {
  runs.summary = addRuns(runs.summary, more);
  for (const value of more.values) runs.values.push(value);
  for (const { site, values } of more.draws) {
    const known = runs.draws.get(site);
    if (known) for (const value of values) known.push(value);
    else runs.draws.set(site, Array.from(values));
  }
}

/** The G sites that every run so far drew exactly once: those against whose draws its returned
 * numbers can be plotted. */
export function eligibleSites(runs: ProgramRuns): number[] {
  return [...runs.draws]
    .filter(([, values]) => values.every((value) => !Number.isNaN(value)))
    .map(([site]) => site);
}

/** The runs so far of a program and of its determinization, from run 0 at a seed. */
export interface Sampling {
  source: ProgramRuns;
  determinized: ProgramRuns;
  /** Goes on for about 50 ms, up to run `target`. */
  slice(target: number): void;
}

export function createSampling(runner: Runner, seed: number, now = () => performance.now()) {
  const none = (): ProgramRuns => ({ summary: noRuns, values: [], draws: new Map() });
  const sampling: Sampling = {
    source: none(),
    determinized: none(),
    slice(target) {
      const outcomes = { source: [] as RunOutcome[], determinized: [] as RunOutcome[] };
      const traces = { source: [] as GDraw[][], determinized: [] as GDraw[][] };
      const deadline = now() + sliceMs;
      const first = sampling.source.summary.runs;
      for (let index = first; index < target && (index === first || now() < deadline); index++) {
        const run = runIndex(runner, seed, index);
        for (const program of ["source", "determinized"] as const) {
          outcomes[program].push(run[program]);
          traces[program].push(run.traces[program]);
        }
      }
      for (const program of ["source", "determinized"] as const) {
        const draws = siteDraws(runner.gSites, traces[program]);
        addTo(sampling[program], runsOf(outcomes[program], draws));
      }
    },
  };
  return sampling;
}
