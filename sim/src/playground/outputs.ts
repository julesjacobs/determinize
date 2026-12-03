// The playground's outputs, one concern each, from the simulator's core: the runs of both programs
// (`run`) and the theorems' premises that they check (`premises`), the inferred modes (`modes`),
// the determinized program (`determinized`), the steps of one run (`steps`), the finite models'
// exact values (`exact`) and their chains (`chains`). Long work runs in slices with a pause
// between them, so that a cancel ends it.
import type { Analysis } from "../core/compiler/analyze.ts";
import type { Expr } from "../core/compiler/ast.ts";
import type { PrintedSpan } from "../core/compiler/pretty.ts";
import { prettyExpr, prettyWithSpans } from "../core/compiler/pretty.ts";
import { sourcePrettyWithSpans } from "../core/compiler/print.ts";
import type { ChainData, ExactOutcome } from "../core/exact.ts";
import { outcomeSteps } from "../core/exact.ts";
import { defaultLimits } from "../core/finite/explore.ts";
import { rewardExplorer } from "../core/finite/reward.ts";
import { formatNumber } from "../core/format.ts";
import { affineToNumber, isConcreteAffine } from "../core/runtime/affine.ts";
import { runIndex, runnerOf, sliceMs } from "../core/sampler.ts";
import type { RunOutcome, Summary } from "../core/statistics.ts";
import { addRuns, noRuns, runsOf, statsOf, varianceRatio } from "../core/statistics.ts";
import { outcomesOf, runCoupling } from "../core/trace.ts";
import { thin } from "../ui/charts.ts";
import { modelText, reasonText } from "../ui/exact-view.ts";
import type { Draw } from "../ui/steps.ts";
import { stepFacts } from "../ui/steps.ts";
import { premiseVerdict } from "../ui/verdict.ts";
import { histogramSvg } from "./histogram.ts";
import { analysisOf, lines } from "./language.ts";
import type { Document, Item, ProduceContext, Produced } from "./rpc.ts";

/** The runs of each program that `run` makes, at seed 1, as the simulator's first batches. */
export const runCount = 10000;
const seed = 1;
/** The steps of one run that `steps` shows. */
const shownSteps = 60;

const kinds = {
  code: "application/vnd.playground.code+json",
  diagnostics: "application/vnd.playground.diagnostics+json",
  graph: "application/vnd.playground.graph+json",
  table: "application/vnd.playground.table+json",
  verdicts: "application/vnd.playground.verdicts+json",
};

const subjects = ["Source", "Determinized"] as const;

/** Ends work that the host cancelled; the loop answers the request as cancelled. */
class Cancelled extends Error {}

/** Lets the worker take messages, a cancel among them. */
async function pause(signal: AbortSignal) {
  await new Promise((resolve) => setTimeout(resolve, 0));
  if (signal.aborted) throw new Cancelled();
}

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
function code(document: Document, printed: { text: string; spans: PrintedSpan[] }) {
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
function rejected(document: Document, analysis: Analysis & { ok: false }): Produced {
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

/** The table of the runs' statistics. */
function runsTable(summaries: [Summary, Summary]) {
  const stats = summaries.map(statsOf);
  const row = (label: string, f: (i: number) => string) => [label, f(0), f(1)];
  return {
    kind: kinds.table,
    data: {
      columns: ["", "Source", "Determinized"],
      rows: [
        row("Mean", (i) => formatNumber(stats[i].mean)),
        row("95 % ±", (i) => formatNumber(1.96 * stats[i].standardError)),
        row("Variance", (i) => formatNumber(stats[i].variance)),
        row("Returned", (i) => `${thin(summaries[i].count)} of ${thin(summaries[i].runs)}`),
      ],
    },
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

/** The runs of both programs, for the last few texts: `run` and `premises` share them. */
const runsCache = new Map<string, { outcomes: [RunOutcome[], RunOutcome[]] } | null>();

async function sampled(analysis: Analysis, key: string, signal: AbortSignal) {
  if (runsCache.has(key)) return runsCache.get(key) ?? null;
  const runner = runnerOf(analysis);
  let result: { outcomes: [RunOutcome[], RunOutcome[]] } | null = null;
  if (runner) {
    const outcomes: [RunOutcome[], RunOutcome[]] = [[], []];
    let deadline = Date.now() + sliceMs;
    for (let index = 0; index < runCount; index++) {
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

/** `runCount` runs of both programs, run i of both at seed 1 + i, so that they share their G
 * draws: the output distributions and their statistics. */
export async function runs({ document, signal }: ProduceContext): Promise<Produced> {
  const analysis = analysisOf(document.text);
  const result = await sampled(analysis, document.text, signal);
  if (!result) return rejected(document, analysis as Analysis & { ok: false });
  const { outcomes } = result;
  const all = outcomes.map((o) => runsOf(o));
  const summaries: [Summary, Summary] = [addRuns(noRuns, all[0]), addRuns(noRuns, all[1])];
  const stats = summaries.map(statsOf);
  const items: Item[] = [];
  if (!analysis.ok) items.push(text(counterexampleNote));
  const histogram = histogramSvg(
    subjects.map((label, i) => ({
      label,
      values: all[i].values,
      mean: stats[i].mean,
      variance: stats[i].variance,
    })),
  );
  if (histogram) {
    items.push({ kind: "image/svg+xml", data: histogram.svg });
    const { outside } = histogram;
    if (outside > 0)
      items.push(text(`${thin(outside)} run${outside === 1 ? "" : "s"} outside the axis`));
  }
  for (const [i, label] of subjects.entries()) {
    const counts = valueCounts(outcomes[i]);
    if (counts.size === 0) continue;
    const rows = [...counts].sort((a, b) => b[1] - a[1]).slice(0, 10);
    items.push({ kind: kinds.table, data: { columns: [`${label} returned`, "Runs"], rows } });
  }
  items.push(runsTable(summaries));
  const ratio = varianceRatio(stats[0], stats[1]);
  items.push(
    text(
      // No factor at all (NaN) has a reason; an infinite one doesn't need it.
      !Number.isNaN(ratio.value)
        ? `Variance-reduction factor ${formatNumber(ratio.value)}`
        : ratio.explanation,
    ),
  );
  return { status: "ok", items };
}

/** The theorems' premises, as the simulator's check finds them in the runs of `run`. */
export async function premises({ document, signal }: ProduceContext): Promise<Produced> {
  const analysis = analysisOf(document.text);
  const result = await sampled(analysis, document.text, signal);
  const summary = result ? addRuns(noRuns, runsOf(result.outcomes[0])) : noRuns;
  const verdict = premiseVerdict(analysis, summary, seed);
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
  // A program that Lean rejects does not run: only the type premise is checked, and it fails.
  return { status: result ? "ok" : "error", items: [{ kind: kinds.verdicts, data }] };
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

/** A draw of a step: what it bound, the value and the distribution. */
function drawn(draw: Draw) {
  const value = printed(draw.value);
  return `${draw.name && draw.name !== "_" ? `${draw.name} = ` : ""}${value} from ${roundedText(draw.distribution)}`;
}

/** The steps of one run at `at`. */
export function steps(document: Document, at = seed): Produced {
  const analysis = analysisOf(document.text);
  if (!analysis.ok && !analysis.counterexample) return rejected(document, analysis);
  const trace = runCoupling(document.text, at);
  const positions = lines(document.text);
  const items: Item[] = trace.counterexample ? [text(counterexampleNote)] : [];
  const frames = trace.frames.slice(0, shownSteps);
  frames.forEach((frame, k) => {
    const facts = stepFacts(k === 0 ? null : trace.frames[k - 1], frame);
    const notes = [`step ${frame.step}`];
    if (facts.gDraw) notes.push(`G draw ${drawn(facts.gDraw)}`);
    if (facts.eDraw) notes.push(`E draw ${drawn(facts.eDraw)}, source only`);
    if (facts.mean) notes.push(`${roundedText(facts.mean.call)} = ${printed(facts.mean.value)}`);
    const source = printed(frame.original);
    const det = printed(frame.determinized);
    const body = source === det ? source : `${source}\n(* determinized *)\n${det}`;
    items.push({
      kind: kinds.code,
      id: `step-${frame.step}`,
      data: { language: "determinize", text: `(* ${notes.join("; ")} *)\n${body}` },
      ...(facts.reduced
        ? { source: positions.range({ from: facts.reduced.from, to: facts.reduced.headTo }) }
        : {}),
    });
  });
  const more = trace.frames.length - frames.length;
  const outcome = outcomesOf(trace);
  const end = trace.stopped
    ? `Stopped after ${trace.frames.length - 1} steps, the step table's limit`
    : `Source ${ended(outcome.source)}; determinized ${ended(outcome.determinized)}`;
  items.push({
    ...text(`${more > 0 ? `${more} more steps. ` : ""}${end}; seed ${at}`, "end"),
    actions: [{ id: "seed", title: "Another run", args: { seed: at + 1 } }],
  });
  return { status: trace.ok ? "ok" : "error", items };
}

/** One program's finite model in Lean's additive mode, the CLI's default, and its exact values,
 * explored in slices. */
async function explored(
  program: Parameters<typeof rewardExplorer>[0],
  source: Parameters<typeof rewardExplorer>[1],
  signal: AbortSignal,
): Promise<ExactOutcome> {
  const exploration = rewardExplorer(program, source, defaultLimits);
  let deadline = 0;
  const late = () => Date.now() >= deadline;
  for (;;) {
    deadline = Date.now() + sliceMs;
    const result = exploration.run(late);
    if (result) {
      const solving = outcomeSteps(result);
      for (;;) {
        deadline = Date.now() + sliceMs;
        let step = solving.next();
        while (!step.done && !late()) step = solving.next();
        if (step.done) return step.value;
        await pause(signal);
      }
    }
    await pause(signal);
  }
}

/** Both programs' outcomes, for the last few texts: `exact` and `chains` share them. */
const exactCache = new Map<string, [ExactOutcome, ExactOutcome]>();

async function exactOf(analysis: Analysis & { ok: true }, key: string, signal: AbortSignal) {
  let outcomes = exactCache.get(key);
  if (!outcomes) {
    const { source, determinized } = analysis.program;
    outcomes = [
      await explored(source, source, signal),
      await explored(determinized, source, signal),
    ];
    exactCache.set(key, outcomes);
    if (exactCache.size > 4) exactCache.delete(exactCache.keys().next().value as string);
  }
  return outcomes;
}

const exactNumber = (q: { fraction: string; value: number } | null) =>
  q ? (q.fraction.includes("/") ? `${q.fraction} ≈ ${formatNumber(q.value)}` : q.fraction) : "–";

export async function exact({ document, signal }: ProduceContext): Promise<Produced> {
  const analysis = analysisOf(document.text);
  if (!analysis.ok) return rejected(document, analysis);
  const outcomes = await exactOf(analysis, document.text, signal);
  const items: Item[] = [];
  if (outcomes.some((o) => o.kind === "finite")) {
    const row = (label: string, f: (o: ExactOutcome & { kind: "finite" }) => string) => [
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

function graphOf(document: Document, chain: ChainData & { kind: "chain" }) {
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

export async function chains({ document, signal }: ProduceContext): Promise<Produced> {
  const analysis = analysisOf(document.text);
  if (!analysis.ok) return rejected(document, analysis);
  const outcomes = await exactOf(analysis, document.text, signal);
  const reasons = outcomes.map((o) => reasonText(o, document.text));
  if (reasons[0] !== null && reasons[0] === reasons[1]) {
    return { status: "ok", items: [text(reasons[0])] };
  }
  const items: Item[] = [];
  for (const [i, label] of subjects.entries()) {
    const o = outcomes[i];
    const chain = o.kind === "finite" || o.kind === "too many" ? o.chain : null;
    if (chain?.kind === "chain") {
      const entry = chain.entry === "0" ? "" : `, +${chain.entry} before the first node`;
      items.push(text(`${label}${entry}`), graphOf(document, chain));
    } else if (chain) {
      items.push(text(`${label}: ${chain.nodes} nodes, ${chain.edges} edges, too many to draw`));
    } else {
      items.push(text(`${label}: ${reasons[i]}`));
    }
  }
  return { status: "ok", items };
}

/** Each output of playground/source.json, by id. */
export const outputs: Record<string, (context: ProduceContext) => Produced | Promise<Produced>> = {
  run: runs,
  premises,
  modes,
  determinized,
  steps: ({ document }) => steps(document),
  exact,
  chains,
};
