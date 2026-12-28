// The page's state: its inputs as signals, the panes' data as the outputs last gave it, what follows
// from them as computed signals, and the actions that change the inputs. ui/outputs.ts runs the
// outputs as the inputs say.
import type { ReadonlySignal, Signal } from "@preact/signals-core";
import { action, batch, computed, effect, signal } from "@preact/signals-core";
import type { Range } from "../core/exact.ts";
import type { ChainPane, ExactColumn, Panes, Progress } from "../core/panes.ts";
import type { TraceOverview, TracePage } from "../core/trace-pages.ts";
import type { Reduced } from "./steps.ts";

/** The page's colours: the system's scheme, or light or dark. */
export type Theme = "system" | "light" | "dark";

/** The distributions band's charts: the output distributions, or each run's output against a G
 * draw. */
export type ChartView = "outputs" | "against";

export type Subject = "source" | "determinized";

/** The outputs that the page shows. */
export const outputIds = [
  "determinized",
  "steps",
  "histogram",
  "statistics",
  "premises",
  "exact",
  "source-chain",
  "determinized-chain",
] as const;
export type OutputId = (typeof outputIds)[number];

/** Where an output's latest run is: before its first items, while the panes keep the last run's;
 * after them; or over. */
export type RunState = "waiting" | "running" | "idle";

/** The step table's run of the checked program. */
export type TraceState =
  | { kind: "not run" }
  | { kind: "computing" }
  | { kind: "run"; overview: TraceOverview; page: TracePage }
  | { kind: "unavailable"; message: string };

/** The panes whose data the page keeps under their own name; a chain's is its program's. */
type Named = Omit<Panes, "chain" | "transitions">;

export interface Store {
  /** The editor's text, at every change. */
  source: Signal<string>;
  /** The text that the panes show: the editor's text after a pause in typing. */
  checkedSource: ReadonlySignal<string>;
  /** Counts the times the editor's text was run, also when it hadn't changed. */
  commits: ReadonlySignal<number>;
  /** The seed of the step table's run, which is run 0 of the runs. */
  seed: ReadonlySignal<number>;
  /** The example chosen last. */
  exampleId: Signal<string>;
  /** The number of runs of each program that sampling goes on to. */
  sampleCount: Signal<number>;
  /** Counts the times that sampling started, each with a time budget of its own. */
  attempt: ReadonlySignal<number>;
  /** Whether the reader stopped sampling. */
  halted: ReadonlySignal<boolean>;
  /** The index of the run that the step table shows: run i is at the seed plus i. */
  shownRun: ReadonlySignal<number>;
  /** The page of the step table's run that its output gives. */
  stepPage: ReadonlySignal<number>;
  /** Which chart the distributions band shows. */
  view: Signal<ChartView>;
  /** The G site whose draws the conditional-mean plot puts on its x axis, by its index in Lean's
   * `Expr.sites`; null for the first eligible one. */
  plotSite: Signal<number | null>;
  /** The step of the step table's run that the table shows as current. */
  currentStep: Signal<number>;
  /** The row of the step table under the pointer or the focus. */
  hoveredStep: Signal<number | null>;
  /** The sample site under the pointer in either program pane, as a range of the checked source. */
  hoveredSite: ReadonlySignal<Range | null>;
  /** What the pointer is on in either program pane, as a range of the checked source: a position
   * in the source pane, the smallest printed node's source in the determinized one. */
  hoveredRange: Signal<Range | null>;
  /** The part of the checked source that both panes highlight: what the hovered or current step
   * reduces, or the hovered site. */
  linked: Signal<Reduced | null>;
  /** Counts the reader's moves of the current step and hovers, each a request to scroll the
   * program panes to the linked lines; a new run or an edit changes `linked` without one. */
  followLinked: Signal<number>;
  theme: Signal<Theme>;
  /** Whether the figure of both programs' chains is open. */
  chainsOpen: Signal<boolean>;
  /** Whether a program has a chain, or the figure keeps the last one's while the new program's model
   * is explored. */
  chainsAvailable: ReadonlySignal<boolean>;
  /** Whether the figure shows a chain or a sentence. */
  chainsShown: Signal<boolean>;
  /** Whether a click opened the figure, which then comes into view once it is drawn. */
  revealChains: Signal<boolean>;
  /** The sites of the chain's nodes under the pointer or the focus, as ranges of the checked
   * source; null where no node is. */
  chainSites: Signal<Range[] | null>;
  /** Each pane's data as its output last gave it; undefined before that. */
  panes: { [K in keyof Named]: Signal<Named[K] | undefined> };
  /** Each program's chain, once its drawing is on the page. */
  chains: Record<Subject, Signal<ChainPane | undefined>>;
  runs: Record<OutputId, Signal<RunState>>;
  /** Whether an output couldn't run; its pane then says why. */
  failed: Signal<boolean>;
  /** Whether both programs are being sampled. */
  sampling: ReadonlySignal<boolean>;
  /** How far the runs that the page shows are; null where no program runs. */
  progress: ReadonlySignal<Progress | null>;
  /** The run that the step table should show, and the one that its output gave last: they differ
   * while a run is computed, not while another page of the same run is fetched. */
  wantedRun: ReadonlySignal<string>;
  tracedRun: Signal<string>;
  /** The step table's run; computing until its first page is there. */
  trace: ReadonlySignal<TraceState>;
  /** Runs the editor's text now. */
  commitSource: () => void;
  /** Runs the editor's text now, at `seed`. */
  runAt: (seed: number) => void;
  /** Samples the runs of a new seed. */
  resample: () => void;
  /** Goes on sampling after a pause, with a new time budget. */
  resume: () => void;
  /** Stops sampling; the runs so far stay. */
  stop: () => void;
  /** Shows run `index` of the runs in the step table. */
  pickRun: (index: number) => void;
  /** Asks for page `index` of the step table's run. */
  showPage: (index: number) => void;
}

/** The pause in typing after which the editor's text is run. */
export const analysisDelayMs = 500;

/** Whether a program has a chain: its model is complete. */
export function hasChain({ kind }: Pick<ExactColumn, "kind">) {
  return kind === "finite" || kind === "too many";
}

/** A random seed for a run, from 1 to 2³² − 1. */
export function randomSeed() {
  return Math.floor(1 + Math.random() * 0xffffffff);
}

export function createStore(initial: {
  source: string;
  seed: number;
  exampleId: string;
  view?: ChartView;
  theme?: Theme;
  chainsOpen?: boolean;
}): Store {
  const source = signal(initial.source);
  const checkedSource = signal(initial.source);
  const commits = signal(0);
  const seed = signal(initial.seed);
  const sampleCount = signal(10000);
  const attempt = signal(0);
  const halted = signal(false);
  const shownRun = signal(0);
  const stepPage = signal(0);
  const currentStep = signal(0);
  const hoveredRange = signal<Range | null>(null);
  const chainSites = signal<Range[] | null>(null);
  const panes: Store["panes"] = {
    steps: signal(),
    distributions: signal(),
    bins: signal(),
    estimates: signal(),
    reduction: signal(),
    exact: signal(),
    check: signal(),
    program: signal(),
    rejection: signal(),
  };
  const runs = Object.fromEntries(
    // The page runs every output as it opens, but the chains'.
    outputIds.map((id) => [id, signal<RunState>(id.endsWith("-chain") ? "idle" : "waiting")]),
  ) as Store["runs"];
  const progress = computed(() => {
    const shown = panes.distributions.value;
    return shown && shown.kind !== "none" ? shown.progress : null;
  });
  const sampling = computed(() => {
    const states = [runs.histogram.value, runs.statistics.value, runs.premises.value];
    return states.some((state) => state !== "idle") && !halted.value;
  });

  const wantedRun = computed(() => `${seed.value}:${shownRun.value}:${checkedSource.value}`);
  const tracedRun = signal("");
  const trace = computed((): TraceState => {
    const steps = panes.steps.value;
    if (!steps || tracedRun.value !== wantedRun.value) return { kind: "computing" };
    return steps.state;
  });

  /** The smallest sample site around what the pointer is on. */
  const hoveredSite = computed(() => {
    const range = hoveredRange.value;
    if (!range) return null;
    let smallest: Range | null = null;
    for (const site of panes.steps.value?.sites ?? []) {
      if (site.from > range.from || range.to > site.to) continue;
      if (!smallest || site.to - site.from < smallest.to - smallest.from) smallest = site;
    }
    return smallest;
  });

  const chainsShown = signal(false);
  const chainsAvailable = computed(() => {
    const exact = panes.exact.value;
    if (!exact) return false;
    return (
      hasChain(exact.source) || hasChain(exact.determinized) || (chainsShown.value && !exact.done)
    );
  });

  /** Samples afresh, from the runs so far where the program and the seed are the same. */
  const sampleAgain = () => {
    attempt.value += 1;
    halted.value = false;
  };
  const showRun = (index: number) => {
    shownRun.value = index;
    stepPage.value = 0;
    currentStep.value = 0;
  };

  let pending: ReturnType<typeof setTimeout> | undefined;
  // Another program or seed shows its run 0 again.
  const commitSource = action(() => {
    clearTimeout(pending);
    if (checkedSource.value !== source.value) showRun(0);
    checkedSource.value = source.value;
    // What the pointer is on belongs to the text before.
    hoveredRange.value = null;
    chainSites.value = null;
    commits.value += 1;
    sampleAgain();
  });

  // Every change of the text is committed after a pause, also one back to the committed text.
  let opened = true;
  effect(() => {
    source.value;
    if (opened) {
      opened = false;
      return;
    }
    clearTimeout(pending);
    pending = setTimeout(commitSource, analysisDelayMs);
  });

  const runAt = action((next: number) => {
    commitSource();
    if (next !== seed.value || shownRun.value !== 0) showRun(0);
    seed.value = next;
  });

  // Another count of runs goes on from the runs so far.
  let count = sampleCount.peek();
  effect(() => {
    const next = sampleCount.value;
    if (next === count) return;
    count = next;
    batch(sampleAgain);
  });

  return {
    source,
    checkedSource,
    commits,
    seed,
    exampleId: signal(initial.exampleId),
    sampleCount,
    attempt,
    halted,
    shownRun,
    stepPage,
    view: signal(initial.view ?? "outputs"),
    plotSite: signal(null),
    currentStep,
    hoveredStep: signal(null),
    hoveredSite,
    hoveredRange,
    linked: signal(null),
    followLinked: signal(0),
    theme: signal(initial.theme ?? "system"),
    chainsOpen: signal(initial.chainsOpen ?? false),
    chainsAvailable,
    chainsShown,
    revealChains: signal(false),
    chainSites,
    panes,
    chains: { source: signal(), determinized: signal() },
    runs,
    failed: signal(false),
    sampling,
    progress,
    wantedRun,
    tracedRun,
    trace,
    commitSource,
    runAt,
    resample: () => runAt(randomSeed()),
    resume: action(sampleAgain),
    stop: action(() => {
      if (sampling.peek()) halted.value = true;
    }),
    pickRun: action(showRun),
    showPage: action((index: number) => {
      stepPage.value = index;
    }),
  };
}
