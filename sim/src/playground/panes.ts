// The data of the simulator's panes (core/panes.ts): what the outputs give a page that asks with
// `args.views`. The panes of the runs share one sampling job, and those of the finite models one
// exploration: whichever pane waits drives it, a slice at a time, and a page's next request goes on
// from where the last one stopped.
import type { Item } from "@paidia/protocol";
import type { ProduceContext, Produced } from "@paidia/worker";
import { chainDots, chainText, layoutOf, narrowest, sourceLines } from "../core/chain-layout.ts";
import type { Analysis } from "../core/compiler/analyze.ts";
import type { Expr } from "../core/compiler/ast.ts";
import type { Program } from "../core/compiler/core.ts";
import { sampleSites, sites } from "../core/compiler/core.ts";
import { sourcePrettyWithSpans } from "../core/compiler/print.ts";
import type { ChainData, ExactState, ProgramsExploration, Range } from "../core/exact.ts";
import { chainCap, exploreBoth } from "../core/exact.ts";
import { modelText, reasonText } from "../core/exact-text.ts";
import { add, fraction, rational } from "../core/finite/rational.ts";
import { minus, thin } from "../core/format.ts";
import type {
  ChainPane,
  CheckPane,
  Compared,
  Distributions,
  ExactPane,
  GSite,
  PaneArgs,
  Panes,
  PlotRuns,
  ProgramPane,
  Progress,
  RejectionPane,
  Steps,
} from "../core/panes.ts";
import { encodePane, paneKind, plottedRuns, samplingBudgetMs } from "../core/panes.ts";
import type { Runner, Sampling } from "../core/sampler.ts";
import { createSampling, eligibleSites, runIndex, runnerOf, sliceMs } from "../core/sampler.ts";
import { noRuns, statsOf } from "../core/statistics.ts";
import { couplingSteps } from "../core/trace.ts";
import type { PagedRun } from "../core/trace-pages.ts";
import { pagedRun } from "../core/trace-pages.ts";
import { premiseVerdict } from "../core/verdict.ts";
import { histogram as binned, outputAxis } from "../ui/charts.ts";
import { analysisOf } from "./language.ts";

type Subject = "source" | "determinized";

/** Lets the worker take messages, a cancel among them. */
export async function pause(signal: AbortSignal) {
  await new Promise((resolve) => setTimeout(resolve, 0));
  signal.throwIfAborted();
}

/** What the panes take of a run's context, or of an action's on what a run showed. */
export type PaneContext = Pick<ProduceContext, "document" | "emit" | "signal">;

/** The arguments of a run for the simulator's page; null for any other page's. */
export function paneArgs(args: unknown): PaneArgs | null {
  if (typeof args !== "object" || args === null || !("views" in args) || args.views !== true)
    return null;
  const given = args as Partial<Record<keyof PaneArgs, unknown>>;
  const count = (value: unknown, otherwise: number) =>
    typeof value === "number" && Number.isSafeInteger(value) && value >= 0 ? value : otherwise;
  return {
    views: true,
    seed: count(given.seed, 1),
    run: count(given.run, 0),
    page: count(given.page, 0),
    runs: count(given.runs, 10000),
    attempt: count(given.attempt, 0),
    halt: given.halt === true,
    against: given.against === true,
    site: typeof given.site === "number" ? given.site : null,
    first: given.first === true,
  };
}

/** A pane's item, which each later one replaces. */
function paneItem<K extends keyof Panes>(name: K, data: Panes[K]): Item {
  return { kind: paneKind(name), id: name, op: "replace", data: encodePane(data) };
}

/** Work that several runs wait for: each turn is one slice, whoever asks first. */
interface Shared {
  turn: Promise<void> | null;
}

/** One more slice of `job`, after a pause in which the worker takes messages. */
async function turn(job: Shared, slice: () => void, signal: AbortSignal) {
  job.turn ??= new Promise<void>((resolve) => setTimeout(resolve, 0)).then(() => {
    job.turn = null;
    slice();
  });
  await job.turn;
  signal.throwIfAborted();
}

/** The entry of `cache` at `key`, made if it isn't there; the cache keeps the last `kept`. */
function cached<T>(cache: Map<string, T>, key: string, kept: number, make: () => T): T {
  const known = cache.get(key);
  const value = known ?? make();
  cache.delete(key);
  cache.set(key, value);
  for (const old of [...cache.keys()].slice(0, -kept)) cache.delete(old);
  return value;
}

/** What a run sends before its last items, in characters: paidia fails a run that sends more than
 * 32 Mi, replaced items counted too. */
const sentLimit = 20 * 2 ** 20;

/** Sends what a job has so far, now and again while it runs: at once when `last`, else a tenth of a
 * second after the last time, or longer where preparing or sending it takes long. */
function reporter(emit: (items: Item[]) => boolean, items: () => Item[]) {
  let next = 0;
  let last = "";
  let sent = 0;
  return (final: boolean) => {
    const from = performance.now();
    if (!final && (from < next || sent > sentLimit)) return;
    const now = items();
    const text = JSON.stringify(now);
    if (text !== last) {
      emit(now);
      sent += text.length;
    }
    last = text;
    const took = performance.now() - from;
    next = performance.now() + Math.max(100, 5 * took, text.length / 1500);
  };
}

// ---- The runs of both programs ----

interface SamplingJob extends Shared {
  sampling: Sampling;
  /** The time that this attempt's slices took. */
  spent: number;
  attempt: number;
}

const jobs = new Map<string, SamplingJob>();

function newJob(runner: Runner, args: PaneArgs): SamplingJob {
  const { attempt, seed } = args;
  return { sampling: createSampling(runner, seed), spent: 0, attempt, turn: null };
}

/** Drives the runs of the document at `args.seed` towards `args.runs`, and sends `items` of them
 * from the second run on: a page keeps the last program's meanwhile, as one run shows little. */
async function sampled(
  context: PaneContext,
  args: PaneArgs,
  runner: Runner,
  items: (sampling: Sampling, progress: Progress) => Item[],
): Promise<Produced> {
  const key = `${args.seed}:${context.document.text}`;
  let job = cached(jobs, key, 2, () => newJob(runner, args));
  if (job.sampling.source.summary.runs > args.runs) {
    job = newJob(runner, args);
    jobs.set(key, job);
  }
  if (job.attempt !== args.attempt) {
    job.attempt = args.attempt;
    job.spent = 0;
  }
  const { sampling } = job;
  const progress = (): Progress => {
    const { runs } = sampling.source.summary;
    const state =
      runs >= args.runs
        ? "done"
        : args.halt
          ? "stopped"
          : job.spent > samplingBudgetMs
            ? "budget"
            : "sampling";
    return { runs, target: args.runs, state };
  };
  const report = reporter(context.emit, () => items(sampling, progress()));
  while (progress().state === "sampling") {
    if (sampling.source.summary.runs >= 2) report(false);
    await turn(
      job,
      () => {
        const from = performance.now();
        sampling.slice(args.runs);
        job.spent += performance.now() - from;
      },
      context.signal,
    );
  }
  report(true);
  return { status: "ok" };
}

/** The sample sites of a program as `--sample-sites` counts them, in words. */
function describeSites(program: Program) {
  const { discrete, continuous } = sampleSites(program);
  const parts = [
    ...(discrete > 0 ? [`${discrete} discrete`] : []),
    ...(continuous > 0 || discrete === 0 ? [`${continuous} continuous`] : []),
  ];
  return parts.join(", ");
}

const isFloat = (analysis: Analysis) => analysis.ok && analysis.type.startsWith("float");

/** What the panes say of the runs so far of a program that runs. */
function comparedOf(analysis: Analysis, sampling: Sampling, seed: number): Compared {
  const programs = analysis.ok ? analysis.program : analysis.counterexample?.program;
  if (!programs) throw new Error("the program doesn't run");
  const measured = (subject: Subject) => {
    const { summary } = sampling[subject];
    return { summary, stats: statsOf(summary) };
  };
  return {
    counterexample: !analysis.ok,
    failing: !analysis.ok || premiseVerdict(analysis, sampling.source.summary, seed).failing,
    float: isFloat(analysis),
    source: measured("source"),
    determinized: measured("determinized"),
    sites: {
      source: describeSites(programs.source),
      determinized: describeSites(programs.determinized),
    },
  };
}

/** The variable that a `let` binds to the expression with range `from`–`to`, if any. */
function boundName(expr: Expr, from: number, to: number): string | null {
  if (expr.kind === "Let" && expr.value.from === from && expr.value.to === to) return expr.name;
  for (const value of Object.values(expr)) {
    for (const child of Array.isArray(value) ? value : [value]) {
      if (child && typeof child === "object" && "kind" in child && "from" in child) {
        const found = boundName(child as Expr, from, to);
        if (found) return found;
      }
    }
  }
  return null;
}

/** A G site as the plot names it: its variable and its line. */
function siteOf(analysis: Analysis, site: number, source: string): GSite {
  const node = analysis.ok ? sites(analysis.program.source)[site] : undefined;
  if (!analysis.ok || !node) return { site, name: null, line: null };
  return {
    site,
    name: boundName(analysis.ast, node.from, node.to),
    line: source.slice(0, node.from).split("\n").length,
  };
}

/** The first runs that returned a number, with their draws at `site`. */
function plotOf({ source, determinized }: Sampling, site: number): PlotRuns {
  const draws = source.draws.get(site) ?? [];
  const runs: number[] = [];
  for (let run = 0; run < draws.length && runs.length < plottedRuns; run++) {
    if (Number.isNaN(source.values[run]) && Number.isNaN(determinized.values[run])) continue;
    runs.push(run);
  }
  return {
    run: Float64Array.from(runs),
    x: Float64Array.from(runs, (run) => draws[run]),
    source: Float64Array.from(runs, (run) => source.values[run]),
    determinized: Float64Array.from(runs, (run) => determinized.values[run]),
  };
}

function distributionItems(
  analysis: Analysis,
  source: string,
  args: PaneArgs,
  sampling: Sampling,
  progress: Progress,
): Item[] {
  const compared = comparedOf(analysis, sampling, args.seed);
  const values = { source: sampling.source.values, determinized: sampling.determinized.values };
  // A program of type float has a histogram, even where no run returned; a counterexample has no
  // checked type, so its runs decide.
  const any = (test: (value: number) => boolean) =>
    values.source.some(test) || values.determinized.some(test);
  const numeric = analysis.ok ? isFloat(analysis) : any((value) => !Number.isNaN(value));
  if (!numeric) {
    const type = analysis.ok ? analysis.type : null;
    return [
      paneItem("distributions", { kind: "values", type, compared, progress }),
      paneItem("bins", null),
    ];
  }
  const axis = outputAxis(values.source, values.determinized);
  const count = (of: number[]) => {
    if (!axis) throw new Error("no axis");
    const { counts, below, above } = binned(of, axis.lo, axis.hi, axis.bins);
    return { counts, below, above };
  };
  const counted = axis && {
    axis,
    source: count(values.source),
    determinized: count(values.determinized),
  };
  // A counterexample's runs don't lie on the source's conditional means, so it has no plot.
  const eligible = isFloat(analysis) && progress.runs > 1 ? eligibleSites(sampling.source) : [];
  const site =
    args.site !== null && eligible.includes(args.site) ? args.site : (eligible[0] ?? null);
  const distributions: Distributions = {
    kind: "numbers",
    compared,
    progress,
    outputs: counted ?? { axis: null, any: any(Number.isFinite) },
    sites: eligible.map((index) => siteOf(analysis, index, source)),
    site,
    plot: args.against && site !== null ? plotOf(sampling, site) : null,
  };
  return [
    paneItem("distributions", distributions),
    paneItem(
      "bins",
      counted && {
        counterexample: !analysis.ok,
        axis: counted.axis,
        source: counted.source.counts,
        determinized: counted.determinized.counts,
      },
    ),
  ];
}

export async function histogramPanes(context: PaneContext, args: PaneArgs): Promise<Produced> {
  const { text } = context.document;
  const analysis = analysisOf(text);
  const runner = runnerOf(analysis);
  if (!runner) {
    const why =
      text.trim() === ""
        ? "Write a program to compare its runs with the determinized program's."
        : !analysis.ok && analysis.stage === null
          ? "No distributions: the simulator failed on this program, so neither program runs."
          : "No distributions: Lean rejects the program, so neither program runs.";
    return {
      status: "ok",
      items: [paneItem("distributions", { kind: "none", why }), paneItem("bins", null)],
    };
  }
  return sampled(context, args, runner, (sampling, progress) =>
    distributionItems(analysis, text, args, sampling, progress),
  );
}

export async function statisticsPanes(context: PaneContext, args: PaneArgs): Promise<Produced> {
  const analysis = analysisOf(context.document.text);
  const runner = runnerOf(analysis);
  if (!runner)
    return { status: "ok", items: [paneItem("estimates", null), paneItem("reduction", null)] };
  return sampled(context, args, runner, (sampling) => {
    const compared = comparedOf(analysis, sampling, args.seed);
    return [paneItem("estimates", compared), paneItem("reduction", compared)];
  });
}

export async function checkPanes(context: PaneContext, args: PaneArgs): Promise<Produced> {
  const { text } = context.document;
  const analysis = analysisOf(text);
  const runner = runnerOf(analysis);
  const check = (summary: typeof noRuns): CheckPane =>
    text.trim() === ""
      ? null
      : { verdict: premiseVerdict(analysis, summary, args.seed), leanShown: !analysis.ok };
  if (!runner) return { status: "ok", items: [paneItem("check", check(noRuns))] };
  return sampled(context, args, runner, ({ source }) => [paneItem("check", check(source.summary))]);
}

// ---- The program ----

/** The determinized program with where each of its nodes is, outermost first, or why there is
 * none. */
function programOf(text: string, analysis: Analysis): ProgramPane {
  const programs = analysis.ok ? analysis.program : analysis.counterexample?.program;
  if (programs) {
    const printed = sourcePrettyWithSpans(programs.determinized);
    const nodes = printed.spans.map(({ start, end, expr: { from, to } }) => ({
      start,
      end,
      from,
      to,
    }));
    return { text: printed.text, counterexample: !analysis.ok, nodes };
  }
  const why =
    text.trim() === ""
      ? "The determinized program appears here once Lean's front end accepts the source."
      : !analysis.ok && analysis.stage === null
        ? "No determinized program: the simulator failed on the source."
        : "No determinized program: Lean rejects the source.";
  return { text: null, why };
}

/** Why Lean rejects the program, for the alert below the source. */
function rejectionOf(text: string, analysis: Analysis): RejectionPane {
  // An empty program waits to be written; it has nothing wrong to point at.
  if (analysis.ok || text.trim() === "") return null;
  const [diagnostic] = analysis.diagnostics;
  // A message at the end of the text belongs to its last character.
  const at = Math.min(diagnostic?.from ?? 0, text.length - 1);
  return {
    stage: analysis.stage,
    line: diagnostic ? text.slice(0, at).split("\n").length : null,
    message: diagnostic?.message ?? "no message",
    counterexample: !!analysis.counterexample,
  };
}

export function programPanes({ document }: PaneContext): Produced {
  const analysis = analysisOf(document.text);
  return {
    status: "ok",
    items: [
      paneItem("program", programOf(document.text, analysis)),
      paneItem("rejection", rejectionOf(document.text, analysis)),
    ],
  };
}

// ---- One run's steps ----

/** The run at `seed`, computed in slices. */
export async function coupled(text: string, seed: number, signal: AbortSignal) {
  const steps = couplingSteps(text, seed);
  let deadline = performance.now() + sliceMs;
  let step = steps.next();
  while (!step.done) {
    if (performance.now() >= deadline) {
      await pause(signal);
      deadline = performance.now() + sliceMs;
    }
    step = steps.next();
  }
  return step.value;
}

/** The last run that `steps` computed, which serves its pages. */
let traced: { key: string; run: PagedRun | string } | null = null;

/** The run at `seed` in pages, or why there is none. */
async function tracedRun(text: string, seed: number, signal: AbortSignal) {
  const key = `${seed}:${text}`;
  if (traced?.key === key) return traced.run;
  let run: PagedRun | string;
  try {
    run = pagedRun(await coupled(text, seed, signal));
  } catch (error) {
    signal.throwIfAborted();
    run = error instanceof Error ? error.message : String(error);
  }
  traced = { key, run };
  return run;
}

export async function stepsPanes(context: PaneContext, args: PaneArgs): Promise<Produced> {
  const { text } = context.document;
  const analysis = analysisOf(text);
  const runner = runnerOf(analysis);
  const programs = analysis.ok ? analysis.program : analysis.counterexample?.program;
  const answer = (state: Steps["state"]): Produced => ({
    status: "ok",
    items: [
      paneItem("steps", {
        run: args.run,
        sites: programs ? sites(programs.source).map(({ from, to }) => ({ from, to })) : [],
        traces: runner && runIndex(runner, args.seed, args.run).traces,
        state,
      }),
    ],
  });
  if (!runner) return answer({ kind: "not run" });
  const seed = args.seed + args.run;
  if (!Number.isSafeInteger(seed)) {
    return answer({
      kind: "unavailable",
      message: "this run's seed is too large for the step table",
    });
  }
  const run = await tracedRun(text, seed, context.signal);
  if (typeof run === "string") return answer({ kind: "unavailable", message: run });
  return answer({ kind: "run", overview: run.overview, page: run.page(args.page) });
}

// ---- The finite models ----

interface Exploration extends Shared {
  both: ProgramsExploration;
}

const explorations = new Map<string, Exploration>();

/** The exploration of the programs of `text`, driven until `enough`; `report` hears of each
 * slice. */
export async function explored(
  text: string,
  analysis: Analysis & { ok: true },
  signal: AbortSignal,
  enough: (both: ProgramsExploration) => boolean = ({ done }) => done,
  report: (both: ProgramsExploration) => void = () => {},
) {
  const job = cached(explorations, text, 4, () => ({
    both: exploreBoth(analysis.program),
    turn: null,
  }));
  while (!enough(job.both)) {
    report(job.both);
    await turn(job, () => job.both.slice(), signal);
  }
  return job.both.states;
}

export async function exactPanes(context: PaneContext, _args: PaneArgs): Promise<Produced> {
  const { text } = context.document;
  const analysis = analysisOf(text);
  // A program that Lean accepts, and whose output is a number, has exact values.
  if (!analysis.ok || !isFloat(analysis)) return { status: "ok", items: [paneItem("exact", null)] };
  const column = (state: ExactState) => ({
    kind: state.kind,
    model: modelText(state),
    reason: reasonText(state, text),
    values:
      state.kind === "finite"
        ? {
            mean: state.mean,
            variance: state.variance,
            returned: state.returnProbability,
            rejected: state.rejectionProbability,
          }
        : null,
  });
  const pane = ({ states, done }: Pick<ProgramsExploration, "states" | "done">): ExactPane => ({
    source: column(states.source),
    determinized: column(states.determinized),
    done,
  });
  let current: ExactPane = null;
  const report = reporter(context.emit, () => [paneItem("exact", current)]);
  const states = await explored(text, analysis, context.signal, undefined, (both) => {
    current = pane(both);
    report(false);
  });
  return { status: "ok", items: [paneItem("exact", pane({ states, done: true }))] };
}

function parse(text: string) {
  const [num, den = "1"] = text.split("/");
  return rational(BigInt(num), BigInt(den));
}

type Chain = Extract<ChainData, { kind: "chain" }>;

/** What a chain of a single node that doesn't branch says. */
function single(subject: Subject, chain: Chain) {
  const [node] = chain.nodes;
  const lead = subject === "source" ? "It makes no random choice" : "No random choice remains";
  if (node.kind === "returned") {
    const value = fraction(add(parse(chain.entry), parse(node.value)));
    return `${lead}: it returns ${minus(value)} with probability 1.`;
  }
  if (node.kind === "rejected") return `${lead}: it is rejected with probability 1.`;
  return `${lead}: it diverges with probability 1.`;
}

/** The lines of the determinized program where `ranges` of the source are printed, if it prints
 * every one of them: at the node that stands for the range, or else at the smallest around it. */
function printedLines(program: Program) {
  const printed = sourcePrettyWithSpans(program);
  // The spans come outermost first.
  const spanOf = ({ from, to }: Range) =>
    printed.spans.find(({ expr }) => expr.from === from && expr.to === to) ??
    printed.spans.findLast(({ expr }) => expr.from <= from && to <= expr.to);
  return (ranges: Range[]) => {
    const lines: number[] = [];
    for (const range of ranges) {
      const span = spanOf(range);
      if (!span) return null;
      lines.push(printed.text.slice(0, span.start).split("\n").length);
    }
    return lines;
  };
}

/** Graphviz's instance, from the package's `viz.js`, which the page downloads for the first chain.
 * A failed download is tried again with the next one. */
type Viz = Awaited<ReturnType<typeof import("@viz-js/viz").instance>>;
let graphviz: Promise<Viz> | null = null;

function loadGraphviz() {
  graphviz ??= (async () => {
    const response = await fetch("viz.js");
    if (!response.ok) throw new Error(`viz.js: ${response.status}`);
    const scope = globalThis as unknown as {
      importScripts(path: string): void;
      Graphviz: { instance(): Promise<Viz> };
    };
    scope.importScripts("viz.js");
    return scope.Graphviz.instance();
  })();
  graphviz.catch(() => {
    graphviz = null;
  });
  return graphviz;
}

/** A program's chain laid out, or the sentence in its place. The determinized program's lines are
 * those of its pane. */
async function chainPane(
  subject: Subject,
  state: ExactState,
  text: string,
  determinized: Program,
  waiting: (states: number) => void,
  layout: () => Promise<Viz>,
): Promise<ChainPane> {
  if (state.kind !== "finite" && state.kind !== "too many")
    return { kind: "sentence", states: null, sentence: reasonText(state, text) ?? "" };
  const { chain, states } = state;
  if (chain.kind === "too large") {
    return {
      kind: "sentence",
      states,
      sentence: `Its states contract to ${thin(chain.nodes)} nodes and ${thin(chain.edges)} transitions, more than this figure draws (${chainCap.nodes} nodes and ${chainCap.edges} transitions).`,
    };
  }
  // A single branch, which draws forever, is drawn with its loop.
  if (chain.nodes.length === 1 && chain.nodes[0].kind !== "branch")
    return { kind: "sentence", states, sentence: single(subject, chain) };
  const inPane = subject === "determinized" ? printedLines(determinized) : () => null;
  const drawn = chainText(
    chain,
    text,
    true,
    (ranges) => inPane(ranges) ?? sourceLines(ranges, text),
  );
  waiting(states);
  try {
    const viz = await layout();
    const layouts = chainDots(drawn, chain.edges).map((dot) =>
      layoutOf(viz.renderJSON(dot, { yInvert: true }), chain.nodes.length, chain.edges.length),
    );
    return { kind: "drawing", states, chain, text: drawn, layout: narrowest(layouts) };
  } catch (error) {
    return {
      kind: "sentence",
      states,
      sentence: "The layout of this chain failed.",
      detail: String(error),
    };
  }
}

export async function chainPanes(
  context: PaneContext,
  args: PaneArgs,
  subject: Subject,
  layout: () => Promise<Viz> = loadGraphviz,
): Promise<Produced> {
  const { document, signal, emit } = context;
  const analysis = analysisOf(document.text);
  const items = (pane: ChainPane) => [paneItem("chain", pane), paneItem("transitions", pane)];
  if (!analysis.ok || !isFloat(analysis))
    return { status: "ok", items: items({ kind: "sentence", states: null, sentence: "" }) };
  // A first opening says what is to come; later, the last drawing stays until the next is there.
  const say = (sentence: string, states: number | null) => {
    if (args.first) emit(items({ kind: "sentence", states, sentence }));
  };
  say("Exploring the model…", null);
  const over = ({ states }: ProgramsExploration) =>
    !["exploring", "solving"].includes(states[subject].kind);
  const states = await explored(document.text, analysis, signal, over);
  const pane = await chainPane(
    subject,
    states[subject],
    document.text,
    analysis.program.determinized,
    (count) => say("Laying out the chain…", count),
    layout,
  );
  signal.throwIfAborted();
  return { status: "ok", items: items(pane) };
}
