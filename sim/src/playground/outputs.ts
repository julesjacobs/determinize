// The playground's outputs, one concern each, from the simulator's core: the determinized program
// (`determinized`), the inferred modes (`modes`), the runs of both programs as distributions
// (`histogram`) and statistics (`statistics`) and the theorems' premises they check
// (`premises`), the steps of one run (`steps`), the finite models' exact values (`exact`) and each
// program's chain (`source-chain`, `determinized-chain`). Long work runs in slices with a pause
// between them, so that a cancel ends it.
import type { Item } from "@paidia/protocol";
import { MAX_STEP_TITLE_LENGTH, MAX_TRACE_STEPS } from "@paidia/protocol";
import type {
  ActionContext,
  ProduceContext,
  Produced,
  TextDocument,
  TraceStep,
} from "@paidia/worker";
import { traceItem } from "@paidia/worker";
import type { Analysis } from "../core/compiler/analyze.ts";
import type { Expr } from "../core/compiler/ast.ts";
import type { PrintedSpan } from "../core/compiler/pretty.ts";
import { prettyExpr, prettyWithSpans } from "../core/compiler/pretty.ts";
import { sourcePrettyWithSpans } from "../core/compiler/print.ts";
import type { ChainData, ExactState } from "../core/exact.ts";
import { modelText, reasonText } from "../core/exact-text.ts";
import { formatNumber, thin } from "../core/format.ts";
import type { PaneArgs } from "../core/panes.ts";
import { affineToNumber, isConcreteAffine } from "../core/runtime/affine.ts";
import type { Frame } from "../core/runtime/semantics.ts";
import { runIndex, runnerOf, sliceMs } from "../core/sampler.ts";
import type { RunOutcome, Summary } from "../core/statistics.ts";
import { addRuns, noRuns, runsOf, statsOf, varianceRatio } from "../core/statistics.ts";
import { outcomesOf } from "../core/trace.ts";
import { premiseVerdict } from "../core/verdict.ts";
import type { Draw } from "../ui/steps.ts";
import { stepFacts } from "../ui/steps.ts";
import { histogramSvg } from "./histogram.ts";
import { analysisOf, lines } from "./language.ts";
import type { PaneContext } from "./panes.ts";
import {
  chainPanes,
  checkPanes,
  coupled,
  exactPanes,
  explored,
  histogramPanes,
  paneArgs,
  pause,
  programPanes,
  statisticsPanes,
  stepsPanes,
} from "./panes.ts";

/** The parameters that playground/source.json declares, with their defaults there: the seed of run 0,
 * and the runs of each program. */
interface Params {
  seed: number;
  runs: number;
}
const params = ({ args }: Pick<ProduceContext, "args">): Params => ({
  seed: 1,
  runs: 10000,
  ...(args as Partial<Params> | undefined),
});
const kinds = {
  code: "application/vnd.playground.code+json",
  diagnostics: "application/vnd.playground.diagnostics+json",
  graph: "application/vnd.playground.graph+json",
  table: "application/vnd.playground.table+json",
  verdicts: "application/vnd.playground.verdicts+json",
};

const subjects = ["Source", "Determinized"] as const;

/** A line of text; as a line, it ends the block that the host and the conformance kit print. */
const text = (data: string, id?: string): Item => ({
  kind: "text/plain",
  data: `${data}\n`,
  ...(id ? { id } : {}),
});

/** Nodes whose own text is only keywords around their parts: a binder, a branch or a match. */
const containers = new Set(["Let", "Lam", "Rec", "If", "Case", "MatchList"]);

/**
 * A printed program as a code item whose mappings don't nest: the host marks every mapping that
 * holds the pointer, so each piece of the text maps to the source of the smallest node it belongs
 * to, as the simulator's determinized pane links them. The keywords of containers map to nothing,
 * so that they don't mark the whole of their bodies.
 */
function code(document: TextDocument, printed: { text: string; spans: PrintedSpan[] }) {
  const at = lines(document.text);
  const out = lines(printed.text);
  // The spans come outermost first, so an inner node takes its text over from the outer ones.
  const owner = new Array<PrintedSpan | null>(printed.text.length).fill(null);
  for (const span of printed.spans) owner.fill(span, span.start, span.end);
  const mappings = [];
  for (let start = 0; start < owner.length; ) {
    let end = start;
    while (end < owner.length && owner[end] === owner[start]) end++;
    const span = owner[start];
    const { expr } = span ?? {};
    if (
      expr &&
      !containers.has(expr.kind) &&
      expr.from < expr.to &&
      expr.to <= document.text.length
    ) {
      // The piece without the spaces and line breaks at its ends.
      const piece = printed.text.slice(start, end);
      const from = start + (piece.length - piece.trimStart().length);
      const to = end - (piece.length - piece.trimEnd().length);
      if (from < to) mappings.push({ from: out.range({ from, to }), to: at.range(expr) });
    }
    start = end;
  }
  return { kind: kinds.code, data: { language: "determinize", text: printed.text, mappings } };
}

/** Why there is nothing to show: Lean's diagnostics. */
function rejected(document: TextDocument, analysis: Analysis & { ok: false }): Produced {
  const at = lines(document.text);
  const diagnostics = analysis.diagnostics.map((d) => ({
    range: at.range({ from: d.from ?? 0, to: d.to ?? d.from ?? 0 }),
    severity: 1,
    message: d.message,
  }));
  return { status: "error", items: [{ kind: kinds.diagnostics, data: diagnostics }] };
}

/** What a program that Lean rejects only for its written modes shows instead. */
const counterexampleNote = "Counterexample: Lean rejects the modes; [E] draws replaced anyway.";

/** The source with the modes that inference assigns, and its type. */
export function modes({ document }: ProduceContext): Produced {
  const analysis = analysisOf(document.text);
  if (!analysis.ok) return rejected(document, analysis);
  return {
    status: "ok",
    items: [code(document, prettyWithSpans(analysis.annotated)), text(`Type ${analysis.type}`)],
  };
}

/** The determinized program: every E draw replaced by its mean. */
export function determinized({ document }: ProduceContext): Produced {
  const analysis = analysisOf(document.text);
  if (analysis.ok) {
    return {
      status: "ok",
      items: [code(document, sourcePrettyWithSpans(analysis.program.determinized))],
    };
  }
  if (analysis.counterexample) {
    return {
      status: "ok",
      items: [
        text(counterexampleNote),
        code(document, sourcePrettyWithSpans(analysis.counterexample.program.determinized)),
      ],
    };
  }
  return rejected(document, analysis);
}

/** A statistic as a table's cell: rounded as `formatNumber` rounds, empty where there is none, and
 * in words where it is infinite. */
function cell(value: number) {
  if (Number.isNaN(value)) return null;
  return Number.isFinite(value) ? Number(formatNumber(value)) : formatNumber(value);
}

/** The runs' statistics, a row for each program, so that the numbers of a column compare. */
function runsTable(summaries: [Summary, Summary]) {
  const rows = summaries.map((summary, i) => {
    const { mean, standardError, variance } = statsOf(summary);
    return [
      subjects[i],
      cell(mean),
      cell(1.96 * standardError),
      cell(variance),
      // Returned values that aren't numbers count too, as in `premises`.
      summary.runs - summary.rejected - summary.failed,
      summary.runs,
    ];
  });
  return {
    kind: kinds.table,
    data: { columns: ["", "Mean", "95 % ±", "Variance", "Returned", "Runs"], rows },
  };
}

/** The values that runs returned that aren't numbers, by how often. */
function valueCounts(outcomes: RunOutcome[]) {
  const counts = new Map<string, number>();
  for (const o of outcomes)
    if (o.kind === "returned" && o.number === null)
      counts.set(o.display, (counts.get(o.display) ?? 0) + 1);
  return counts;
}

/** The runs of both programs, for the last few texts and parameters: the outputs of the runs share
 * them. */
const runsCache = new Map<string, { outcomes: [RunOutcome[], RunOutcome[]] } | null>();

async function sampled(
  analysis: Analysis,
  text: string,
  { seed, runs }: Params,
  signal: AbortSignal,
) {
  const key = `${seed}:${runs}:${text}`;
  if (runsCache.has(key)) return runsCache.get(key) ?? null;
  const runner = runnerOf(analysis);
  let result: { outcomes: [RunOutcome[], RunOutcome[]] } | null = null;
  if (runner) {
    const outcomes: [RunOutcome[], RunOutcome[]] = [[], []];
    let deadline = Date.now() + sliceMs;
    for (let index = 0; index < runs; index++) {
      const run = runIndex(runner, seed, index);
      outcomes[0].push(run.source);
      outcomes[1].push(run.determinized);
      if (Date.now() >= deadline) {
        await pause(signal);
        deadline = Date.now() + sliceMs;
      }
    }
    result = { outcomes };
  }
  runsCache.set(key, result);
  if (runsCache.size > 2) runsCache.delete(runsCache.keys().next().value as string);
  return result;
}

/** The runs of both programs, run i of both at the seed plus i, so that they share their G
 * draws, with what `histogram`, `statistics` and `premises` show of them; or why there are none. */
async function measured(context: ProduceContext) {
  const { document, signal } = context;
  const analysis = analysisOf(document.text);
  const result = await sampled(analysis, document.text, params(context), signal);
  if (!result) {
    return {
      ran: false,
      rejected: rejected(document, analysis as Analysis & { ok: false }),
    } as const;
  }
  const { outcomes } = result;
  const all = outcomes.map((o) => runsOf(o));
  const summaries: [Summary, Summary] = [addRuns(noRuns, all[0]), addRuns(noRuns, all[1])];
  const stats = summaries.map(statsOf);
  // A counterexample runs: it says so first.
  const note = analysis.ok ? [] : [text(counterexampleNote)];
  return { ran: true, analysis, outcomes, all, summaries, stats, note } as const;
}

/** Both programs' output distributions on one axis, or the values that aren't numbers. */
export async function histogram(context: ProduceContext): Promise<Produced> {
  const m = await measured(context);
  if (!m.ran) return m.rejected;
  const items: Item[] = [...m.note];
  const drawn = histogramSvg(
    subjects.map((label, i) => ({
      label,
      values: m.all[i].values,
      mean: m.stats[i].mean,
      variance: m.stats[i].variance,
    })),
  );
  if (drawn) {
    const { svg, text: words, outside } = drawn;
    items.push({ kind: "image/svg+xml", data: svg, text: words });
    if (outside > 0)
      items.push(text(`${thin(outside)} run${outside === 1 ? "" : "s"} outside the axis`));
  }
  for (const [i, label] of subjects.entries()) {
    const counts = valueCounts(m.outcomes[i]);
    if (counts.size === 0) continue;
    const rows = [...counts].sort((a, b) => b[1] - a[1]).slice(0, 10);
    items.push({ kind: kinds.table, data: { columns: [`${label} returned`, "Runs"], rows } });
  }
  return { status: "ok", items };
}

/** Both programs' mean, its 95 % interval, variance and returned runs, and the
 * variance-reduction factor. */
export async function statistics(context: ProduceContext): Promise<Produced> {
  const m = await measured(context);
  if (!m.ran) return m.rejected;
  const ratio = varianceRatio(m.stats[0], m.stats[1]);
  return {
    status: "ok",
    items: [
      ...m.note,
      runsTable(m.summaries),
      text(
        // No factor at all (NaN) has a reason; an infinite one doesn't need it.
        !Number.isNaN(ratio.value)
          ? `Variance-reduction factor ${formatNumber(ratio.value)}`
          : ratio.explanation,
      ),
    ],
  };
}

/** The theorems' premises, as the simulator's check finds them in the runs. */
export async function premises(context: ProduceContext): Promise<Produced> {
  const m = await measured(context);
  if (!m.ran) return m.rejected;
  const verdict = premiseVerdict(m.analysis, m.summaries[0], params(context).seed);
  const checked = [
    ["Typed at float[E]", verdict.type],
    ["Domain-safe", verdict.safe],
    ["Returns with positive probability", verdict.returns],
  ] as const;
  const data = checked
    .filter(([, premise]) => premise.status !== "unchecked")
    .map(([name, premise]) => {
      const message = `${premise.status === "open" ? "open: " : ""}${premise.text}${premise.detail ? ` (${premise.detail})` : ""}`;
      // A bare "holds" repeats the check mark.
      return { name, ok: premise.status === "holds", ...(message === "holds" ? {} : { message }) };
    });
  return { status: "ok", items: [{ kind: kinds.verdicts, data }] };
}

/** How a run ended. */
function ended(outcome: RunOutcome) {
  if (outcome.kind === "returned") return `returns ${roundedText(outcome.display)}`;
  if (outcome.kind === "rejected") return "rejected by observe";
  return `fails: ${outcome.message}`;
}

/** `expr` with every number that a step computed rounded as the simulator shows it; the
 * literals of the source stay as they are. */
function rounded(expr: Expr): Expr {
  if (expr.kind === "SymFloat" && isConcreteAffine(expr.affine)) {
    return { kind: "Const", value: affineToNumber(expr.affine), from: expr.from, to: expr.to };
  }
  if (expr.kind === "Const")
    return expr.exact ? expr : { ...expr, value: Number(formatNumber(expr.value)) };
  const copy: Record<string, unknown> = { ...expr };
  for (const [key, value] of Object.entries(expr)) {
    if (Array.isArray(value)) {
      copy[key] = value.map((item) =>
        item && typeof item === "object" && "kind" in item
          ? rounded(item)
          : item && typeof item === "object" && "value" in item
            ? { ...item, value: rounded(item.value) }
            : item,
      );
    } else if (value && typeof value === "object" && "kind" in value) {
      copy[key] = rounded(value as Expr);
    }
  }
  return copy as Expr;
}

const printed = (expr: Expr) => prettyExpr(rounded(expr));

/** `text`, printed by the step table's helpers, with its long decimals rounded as `rounded`
 * rounds them. */
const roundedText = (text: string) =>
  text.replace(/\d+\.\d{5,}(?:e[+-]?\d+)?/g, (number) => formatNumber(Number(number)));

/** A draw of a step: what it bound, and the value. */
const bound = ({ name, value }: Draw) =>
  `${name && name !== "_" ? `${name} = ` : ""}${printed(value)}`;

/** A step's title, which the host takes up to a length. */
const titled = (title: string) =>
  title.length > MAX_STEP_TITLE_LENGTH ? `${title.slice(0, MAX_STEP_TITLE_LENGTH - 1)}…` : title;

/** A step of the run: its draw as the title, the part of the source that it reduces, both programs
 * after it, and what it drew from. The programs come first, so that they stand still from step to
 * step. */
function traceStep(previous: Frame | null, frame: Frame, at: ReturnType<typeof lines>): TraceStep {
  const { reduced, gDraw, eDraw, mean } = stepFacts(previous, frame);
  const title = gDraw
    ? `G draw ${bound(gDraw)}`
    : eDraw
      ? `E draw ${bound(eDraw)}, source only`
      : previous
        ? null
        : "Start";
  const notes = [
    ...(gDraw ? [`Both programs draw from ${roundedText(gDraw.distribution)}.`] : []),
    ...(eDraw ? [`The source draws from ${roundedText(eDraw.distribution)}.`] : []),
    ...(mean ? [`${roundedText(mean.call)} = ${printed(mean.value)}`] : []),
  ];
  const program = (label: string, expr: Expr) => ({
    kind: kinds.code,
    data: { language: "determinize", text: `(* ${label} *)\n${printed(expr)}` },
  });
  return {
    ...(title === null ? {} : { title: titled(title) }),
    ...(reduced ? { range: at.range({ from: reduced.from, to: reduced.headTo }) } : {}),
    items: [
      program("source", frame.original),
      program("determinized", frame.determinized),
      ...(notes.length > 0 ? [text(notes.join("\n"))] : []),
    ],
  };
}

/** The steps of the run at the seed, which the reader goes through, and how it ends. */
export async function steps(context: ProduceContext): Promise<Produced> {
  const { document, signal } = context;
  const analysis = analysisOf(document.text);
  if (!analysis.ok && !analysis.counterexample) return rejected(document, analysis);
  const { seed } = params(context);
  const trace = await coupled(document.text, seed, signal);
  const at = lines(document.text);
  const { frames } = trace;
  const shown: TraceStep[] = [];
  let deadline = Date.now() + sliceMs;
  for (const [k, frame] of frames.slice(0, MAX_TRACE_STEPS).entries()) {
    shown.push(traceStep(frames[k - 1] ?? null, frame, at));
    if (Date.now() >= deadline) {
      await pause(signal);
      deadline = Date.now() + sliceMs;
    }
  }
  const outcome = outcomesOf(trace);
  const end = trace.stopped
    ? `Stopped after ${thin(frames.length - 1)} steps, the simulator's limit`
    : `Source ${ended(outcome.source)}; determinized ${ended(outcome.determinized)}`;
  return {
    status: trace.ok ? "ok" : "error",
    items: [
      ...(trace.counterexample ? [text(counterexampleNote)] : []),
      traceItem(shown, trace.stopped !== null || shown.length < frames.length),
      text(`${end}; ${thin(frames.length - 1)} steps at seed ${seed}`),
    ],
  };
}

/** Both programs' finite models in Lean's additive mode, the CLI's default, and their exact
 * values. */
async function exactOf(analysis: Analysis & { ok: true }, key: string, signal: AbortSignal) {
  const { source, determinized } = await explored(key, analysis, signal);
  return [source, determinized] as const;
}

const exactNumber = (q: { fraction: string; value: number } | null) =>
  q ? (q.fraction.includes("/") ? `${q.fraction} ≈ ${formatNumber(q.value)}` : q.fraction) : null;

export async function exact({ document, signal }: ProduceContext): Promise<Produced> {
  const analysis = analysisOf(document.text);
  if (!analysis.ok) return rejected(document, analysis);
  const outcomes = await exactOf(analysis, document.text, signal);
  const items: Item[] = [];
  if (outcomes.some((o) => o.kind === "finite")) {
    const row = (label: string, f: (o: ExactState & { kind: "finite" }) => string | null) => [
      label,
      ...outcomes.map((o) => (o.kind === "finite" ? f(o) : modelText(o))),
    ];
    items.push({
      kind: kinds.table,
      data: {
        columns: ["", ...subjects],
        rows: [
          row("Model", (o) => modelText(o)),
          row("Return probability", (o) => exactNumber(o.returnProbability)),
          row("Mean", (o) => exactNumber(o.mean)),
          row("Variance", (o) => exactNumber(o.variance)),
        ],
      },
    });
  }
  const reasons = outcomes.map((o) => reasonText(o, document.text));
  if (reasons[0] !== null && reasons[0] === reasons[1]) items.push(text(reasons[0]));
  else {
    for (const [i, label] of subjects.entries()) {
      if (reasons[i] !== null) items.push(text(`${label}: ${reasons[i]}`));
    }
  }
  const [s, d] = outcomes;
  if (
    s.kind === "finite" &&
    d.kind === "finite" &&
    s.variance &&
    d.variance &&
    d.variance.value > 0
  ) {
    items.push(
      text(`Variance-reduction factor ${formatNumber(s.variance.value / d.variance.value)}`),
    );
  }
  return { status: "ok", items };
}

function graphOf(document: TextDocument, chain: ChainData & { kind: "chain" }) {
  const at = lines(document.text);
  const line = (from: number) => at.position(from).line + 1;
  const nodes = chain.nodes.map((node, i) => {
    const id = `n${i}`;
    if (node.kind === "branch") {
      const site = node.sites[0];
      const where = site ? `, line ${line(site.from)}` : "";
      return {
        id,
        label: `${node.distribution}[${node.mode}]${where}`,
        kind: `mode-${node.mode.toLowerCase()}`,
        ...(site ? { range: at.range(site) } : {}),
      };
    }
    if (node.kind === "returned") return { id, label: `returns ${node.value}`, kind: "returned" };
    return { id, label: node.kind, kind: node.kind };
  });
  const edgeLabel = (e: { probability: string; reward: string }) =>
    e.reward === "0" ? e.probability : `${e.probability}, +${e.reward}`;
  const edges = chain.edges.map((e) => ({
    from: `n${e.from}`,
    to: `n${e.to}`,
    label: edgeLabel(e),
  }));
  return { kind: kinds.graph, data: { nodes, edges, layout: "layered" } };
}

/** One program's finite model as its Markov chain, probability-1 steps contracted; or why it
 * has none. */
async function chain(context: ProduceContext, subject: 0 | 1): Promise<Produced> {
  const { document, signal } = context;
  const analysis = analysisOf(document.text);
  if (!analysis.ok) return rejected(document, analysis);
  const o = (await exactOf(analysis, document.text, signal))[subject];
  const data = o.kind === "finite" || o.kind === "too many" ? o.chain : null;
  if (data?.kind === "chain") {
    const entry = data.entry === "0" ? [] : [text(`+${data.entry} before the first node`)];
    return { status: "ok", items: [...entry, graphOf(document, data)] };
  }
  const why = data
    ? `${data.nodes} nodes, ${data.edges} edges, too many to draw`
    : (reasonText(o, document.text) ?? "");
  return { status: "ok", items: [text(why)] };
}

/** What the simulator's page asks of an item that a run of the same text gave: the panes of the
 * output `action` for other arguments, which take the place of the shown ones. */
export function act(context: ActionContext): Produced | Promise<Produced> {
  const { action, args } = context;
  const asked = paneArgs(args);
  if (!asked || !Object.hasOwn(panes, action)) throw new Error(`unknown action ${action}`);
  return panes[action](context, asked);
}

type Produce = (context: ProduceContext) => Produced | Promise<Produced>;

/** The panes that each output gives the simulator's page, by the output's id. */
const panes: Record<
  string,
  (context: PaneContext, args: PaneArgs) => Produced | Promise<Produced>
> = {
  determinized: programPanes,
  histogram: histogramPanes,
  statistics: statisticsPanes,
  premises: checkPanes,
  steps: stepsPanes,
  exact: exactPanes,
  "source-chain": (context, args) => chainPanes(context, args, "source"),
  "determinized-chain": (context, args) => chainPanes(context, args, "determinized"),
};

/** The output `id`: its panes where the simulator's page asks for them, and `produce` elsewhere. */
function withPanes(id: string, produce: Produce): Produce {
  return (context) => {
    const args = paneArgs(context.args);
    return args ? panes[id](context, args) : produce(context);
  };
}

/** Each output of playground/source.json, by id. */
export const outputs: Record<string, Produce> = {
  determinized: withPanes("determinized", determinized),
  modes,
  histogram: withPanes("histogram", histogram),
  statistics: withPanes("statistics", statistics),
  premises: withPanes("premises", premises),
  steps: withPanes("steps", steps),
  exact: withPanes("exact", exact),
  "source-chain": withPanes("source-chain", (context) => chain(context, 0)),
  "determinized-chain": withPanes("determinized-chain", (context) => chain(context, 1)),
};
