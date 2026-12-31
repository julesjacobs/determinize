// The simulator's panes as items of the playground's outputs: the page asks for them with
// `args.views`, the runner computes their data (src/playground/panes.ts), and the page's item views
// draw it (src/ui/panes.ts). Every other page gets the outputs' built-in kinds.
import type { ChainLayout, ChainText } from "./chain-layout.ts";
import type { ChainData, Exact, ExactState, Range } from "./exact.ts";
import type { GDraw } from "./runtime/eval.ts";
import type { Stats, Summary } from "./statistics.ts";
import type { TraceOverview, TracePage } from "./trace-pages.ts";
import type { Verdict } from "./verdict.ts";

/** What a run of an output for the simulator's page takes. */
export interface PaneArgs {
  views: true;
  /** The seed of run 0; run i is at the seed plus i. */
  seed: number;
  /** The run that `steps` shows, and the page of its steps. */
  run: number;
  page: number;
  /** The runs of each program that sampling goes on to. */
  runs: number;
  /** Counts the times that sampling started; each has a time budget of its own. */
  attempt: number;
  /** Shows the runs so far without going on. */
  halt: boolean;
  /** Whether `histogram` plots each run's output against a G draw, and at which site; null for
   * the first eligible one. */
  against: boolean;
  site: number | null;
  /** Whether a chain says that it is on its way, as nothing is drawn in its place yet. */
  first: boolean;
}

/** How long sampling runs before it stops and offers to go on. */
export const samplingBudgetMs = 5000;

/** The most runs that the conditional-mean plot draws. */
export const plottedRuns = 10000;

/** How far sampling is: going on, at its target, or stopped before it. */
export interface Progress {
  runs: number;
  target: number;
  state: "sampling" | "done" | "budget" | "stopped";
}

/** The runs of one program: what Lean's CLI reports about them, with its statistics. */
export interface Measured {
  summary: Summary;
  stats: Stats;
}

/** What the panes of the runs say of the program: the determinized one runs beside it, or the
 * counterexample of a program that Lean rejects only for its modes. */
export interface Compared {
  counterexample: boolean;
  /** Whether the check finds a premise failing. */
  failing: boolean;
  /** Whether Lean types the output as a number, so that the runs estimate `returnProbability`. */
  float: boolean;
  source: Measured;
  determinized: Measured;
  /** The sample sites of both programs in words. */
  sites: { source: string; determinized: string };
}

/** A histogram's counts in equal bins of the axis, and how many values lie outside. */
export interface Bins {
  counts: number[];
  below: number;
  above: number;
}

export interface Axis {
  lo: number;
  hi: number;
  bins: number;
  binWidth: number;
  ticks: number[];
}

/** A G site as the plot names it: its index in Lean's `Expr.sites`, its variable and its line. */
export interface GSite {
  site: number;
  name: string | null;
  line: number | null;
}

/** The runs that the plot draws: each run's index, its draw at the site, and both outputs. */
export interface PlotRuns {
  run: Float64Array;
  x: Float64Array;
  source: Float64Array;
  determinized: Float64Array;
}

export type Distributions =
  /** Why no program runs. */
  | { kind: "none"; why: string }
  /** The output isn't a number; `type` is Lean's, or null for a counterexample. */
  | { kind: "values"; type: string | null; compared: Compared; progress: Progress }
  | {
      kind: "numbers";
      compared: Compared;
      progress: Progress;
      /** Both programs' outputs on one axis; or whether they returned numbers that no axis holds. */
      outputs: { axis: Axis; source: Bins; determinized: Bins } | { axis: null; any: boolean };
      /** The G sites that every run drew at exactly once, and the one plotted. */
      sites: GSite[];
      site: number | null;
      plot: PlotRuns | null;
    };

/** The histograms' counts, for their table. */
export type BinsTable = {
  counterexample: boolean;
  axis: Axis;
  source: number[];
  determinized: number[];
} | null;

export interface Steps {
  /** The run of the runs that the table shows. */
  run: number;
  /** The source ranges of the program's sample sites. */
  sites: Range[];
  traces: { source: GDraw[]; determinized: GDraw[] } | null;
  state:
    | { kind: "not run" }
    | { kind: "unavailable"; message: string }
    | { kind: "run"; overview: TraceOverview; page: TracePage };
}

/** One program's exact values: what the row "Model" says, why it has none, or the values. */
export interface ExactColumn {
  kind: ExactState["kind"];
  model: string;
  reason: string | null;
  values: {
    mean: Exact | null;
    variance: Exact | null;
    returned: Exact;
    rejected: Exact;
  } | null;
}

/** Both programs' exact values so far; null for a program without a number to compute. */
export type ExactPane = { source: ExactColumn; determinized: ExactColumn; done: boolean } | null;

/** A program's contracted chain laid out, or a sentence in its place. */
export type ChainPane =
  | { kind: "sentence"; states: number | null; sentence: string; detail?: string }
  | {
      kind: "drawing";
      states: number;
      chain: Extract<ChainData, { kind: "chain" }>;
      text: ChainText;
      layout: ChainLayout;
    };

/** The check of the premises; null for an empty program. */
export type CheckPane = { verdict: Verdict; leanShown: boolean } | null;

/** A node of the printed program: its text's range, and the range of the source it stands for. */
export interface PrintedNode extends Range {
  start: number;
  end: number;
}

/** The determinized program, or the counterexample of a program that Lean rejects only for its
 * modes; or, with no text, why there is none. */
export type ProgramPane =
  | { text: string; counterexample: boolean; nodes: PrintedNode[] }
  | { text: null; why: string };

/** Why Lean rejects the program, or the simulator fails on it. */
export type RejectionPane = {
  stage: "parse" | "elaboration" | "inference" | null;
  line: number | null;
  message: string;
  /** Whether only the written modes are at fault, so that the counterexample runs. */
  counterexample: boolean;
} | null;

/** The data of each pane, by the name in its kind. */
export interface Panes {
  steps: Steps;
  distributions: Distributions;
  bins: BinsTable;
  estimates: Compared | null;
  reduction: Compared | null;
  exact: ExactPane;
  chain: ChainPane;
  transitions: ChainPane;
  check: CheckPane;
  program: ProgramPane;
  rejection: RejectionPane;
}

export const paneNames = [
  "steps",
  "distributions",
  "bins",
  "estimates",
  "reduction",
  "exact",
  "chain",
  "transitions",
  "check",
  "program",
  "rejection",
] as const satisfies readonly (keyof Panes)[];

export function paneKind(name: keyof Panes) {
  return `application/vnd.determinize.${name}+json`;
}

/** What JSON has no number for, as `{"n": …}`. */
const special: Record<string, number> = {
  NaN: Number.NaN,
  "∞": Number.POSITIVE_INFINITY,
  "-∞": Number.NEGATIVE_INFINITY,
  "-0": -0,
};

function specialName(value: number) {
  if (Object.is(value, -0)) return "-0";
  if (Number.isFinite(value)) return null;
  return Number.isNaN(value) ? "NaN" : value > 0 ? "∞" : "-∞";
}

type Cell = null | boolean | number | string | [number] | { n: string } | { f: string };

/**
 * `value` as JSON text that keeps what plain JSON loses: the numbers that a failed or overflowing
 * run gives, arrays of doubles, and the subexpressions that a run's states share. It is a table of
 * the value's objects, each written once, whose cells refer to one another by index.
 */
export function encodePane(value: unknown): string {
  const indices = new Map<object, number>();
  const rows: unknown[] = [];
  const cell = (item: unknown): Cell => {
    if (item === undefined || item === null) return null;
    if (typeof item === "number") {
      const name = specialName(item);
      return name === null ? item : { n: name };
    }
    if (item instanceof Float64Array) return { f: toBase64(item) };
    if (typeof item !== "object") return item as boolean | string;
    const known = indices.get(item);
    if (known !== undefined) return [known];
    const index = rows.length;
    indices.set(item, index);
    rows.push(null);
    rows[index] = Array.isArray(item)
      ? item.map(cell)
      : Object.fromEntries(
          Object.entries(item)
            .filter(([, part]) => part !== undefined)
            .map(([key, part]) => [key, cell(part)]),
        );
    return [index];
  };
  const root = cell(value);
  return JSON.stringify({ root, rows });
}

/** The value that `encodePane` wrote as `text`. */
export function decodePane<T>(text: string): T {
  const { root, rows } = JSON.parse(text) as {
    root: Cell;
    rows: (Cell[] | Record<string, Cell>)[];
  };
  const values = rows.map((row): unknown[] | Record<string, unknown> =>
    Array.isArray(row) ? [] : {},
  );
  const read = (cell: Cell): unknown => {
    if (cell === null || typeof cell !== "object") return cell;
    if (Array.isArray(cell)) return values[cell[0]];
    return "f" in cell ? fromBase64(cell.f) : special[cell.n];
  };
  for (const [i, row] of rows.entries()) {
    const value = values[i];
    if (Array.isArray(row)) for (const cell of row) (value as unknown[]).push(read(cell));
    else for (const [key, cell] of Object.entries(row)) Object.assign(value, { [key]: read(cell) });
  }
  return read(root) as T;
}

function toBase64(values: Float64Array) {
  const bytes = new Uint8Array(values.buffer, values.byteOffset, values.byteLength);
  let text = "";
  for (let i = 0; i < bytes.length; i += 0x2000) {
    text += String.fromCharCode(...bytes.subarray(i, i + 0x2000));
  }
  return btoa(text);
}

function fromBase64(text: string) {
  return new Float64Array(Uint8Array.from(atob(text), (char) => char.charCodeAt(0)).buffer);
}
