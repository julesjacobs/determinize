// The data that the outputs give the simulator's page: the codec keeps what plain JSON loses, and
// every output answers its panes, for a program that runs, one that Lean rejects only for its
// modes, one that it rejects outright and an empty one.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import type { Item } from "@paidia/protocol";
import type { ActionContext, ProduceContext, Produced } from "@paidia/worker";
import { instance } from "@viz-js/viz";
import manifest from "../playground/source.json" with { type: "json" };
import type { PaneArgs, Panes } from "../src/core/panes.ts";
import { decodePane, encodePane, paneKind, paneNames } from "../src/core/panes.ts";
import { runCoupling } from "../src/core/trace.ts";
import { pagedRun } from "../src/core/trace-pages.ts";
import { act, outputs } from "../src/playground/outputs.ts";
import { chainPanes } from "../src/playground/panes.ts";

const read = (file: string) => readFileSync(new URL(`../../${file}`, import.meta.url), "utf8");
const product = "let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y";

const request: PaneArgs = {
  views: true,
  seed: 1,
  run: 0,
  page: 0,
  runs: 200,
  attempt: 0,
  halt: false,
  against: false,
  site: null,
  first: false,
};

/** A run's context, and the items that it sent before its answer. */
function context(text: string, args: Partial<PaneArgs>, signal = new AbortController().signal) {
  const sent: Item[][] = [];
  const run = {
    document: { uri: "playground:///1/main.det", version: 1, text },
    trigger: "run",
    args: { ...request, ...args },
    emit: (items: Item[]) => sent.push(items) > 0,
    signal,
  } as unknown as ProduceContext;
  return { run, sent };
}

/** The panes among `items`, the last of each. */
function panesOf(items: Item[]) {
  const panes: Partial<Panes> = {};
  for (const { kind, data } of items) {
    const name = paneNames.find((pane) => paneKind(pane) === kind);
    if (name) Object.assign(panes, { [name]: decodePane(data as string) });
  }
  return panes;
}

const itemsOf = (produced: Produced) =>
  typeof produced === "string" ? [] : (produced.items ?? []);

async function panes(output: string, text: string, args: Partial<PaneArgs> = {}) {
  const { run, sent } = context(text, args);
  const produced = await outputs[output](run);
  return panesOf([...sent.flat(), ...itemsOf(produced)]);
}

test("a pane's data keeps what plain JSON loses", () => {
  const shared = { a: 1 };
  const value = {
    numbers: [NaN, Infinity, -Infinity, -0, 0.1],
    doubles: Float64Array.from([NaN, -0, 1e300]),
    text: "∞",
    none: null,
    shared: [shared, shared],
  };
  const back = decodePane<typeof value>(encodePane(value));
  assert.deepStrictEqual(back, value);
  assert.ok(Object.is(back.numbers[3], -0));
  assert.equal(back.shared[0], back.shared[1]);
});

test("a run's page keeps the subexpressions that its states share", () => {
  const run = pagedRun(runCoupling("let x = uniform(0, 1) in let y = x + 1 in y * y", 5));
  const page = run.page(0);
  const back = decodePane<typeof page>(encodePane(page));
  const sharing = ({ frames }: typeof page) => {
    const states = frames.flatMap((frame) => [frame.original, frame.symbolic, frame.determinized]);
    return states.flatMap((a, i) => states.slice(i + 1).map((b) => a === b));
  };
  assert.ok(sharing(page).some(Boolean));
  assert.deepEqual(sharing(back), sharing(page));
});

for (const [name, text] of [
  ["a program that runs", product],
  ["a counterexample", "let x = uniform[E](0, 1) in x * x"],
  ["a program that Lean rejects", "let x = 1"],
  ["an empty program", ""],
]) {
  test(`every output answers the simulator's page with its panes: ${name}`, async () => {
    for (const { id, kinds } of manifest.outputs.filter(({ id }) => id !== "modes")) {
      const { run, sent } = context(text, {});
      const produced =
        id === "source-chain" || id === "determinized-chain"
          ? await chainPanes(run, request, id === "source-chain" ? "source" : "determinized", () =>
              instance(),
            )
          : await outputs[id](run);
      assert.equal(typeof produced === "string" ? produced : produced.status, "ok", id);
      const items = [...sent.flat(), ...itemsOf(produced)];
      const own = kinds.filter((kind) => kind.startsWith("application/vnd.determinize."));
      assert.deepEqual(new Set(items.map(({ kind }) => kind)), new Set(own), id);
      for (const { id: item, op } of items) assert.ok(item && op === "replace", id);
    }
  });
}

test("an action of the page answers with the output's panes, as a run would", async () => {
  for (const id of ["determinized", "steps", "histogram", "statistics", "premises", "exact"]) {
    const { run, sent } = context(product, {});
    const produced = await act({ ...run, item: "any", action: id } as unknown as ActionContext);
    const acted = panesOf([...sent.flat(), ...itemsOf(produced)]);
    assert.ok(Object.keys(acted).length > 0, id);
    assert.deepEqual(acted, await panes(id, product), id);
  }
});

test("the runs' panes agree on the runs, and go on where the last request stopped", async () => {
  const { distributions, bins } = await panes("histogram", product);
  assert.ok(distributions?.kind === "numbers");
  assert.deepEqual(distributions.progress, { runs: 200, target: 200, state: "done" });
  const { estimates, reduction } = await panes("statistics", product);
  assert.deepEqual(estimates, distributions.compared);
  assert.deepEqual(reduction, estimates);
  assert.ok(bins);
  assert.equal(
    bins.determinized.reduce((sum, count) => sum + count, 0),
    200,
  );
  const more = await panes("histogram", product, { runs: 300 });
  assert.equal(more.distributions?.kind === "numbers" && more.distributions.progress.runs, 300);
  // Fewer runs than it has start again.
  const fewer = await panes("statistics", product, { runs: 100 });
  assert.equal(fewer.estimates?.source.summary.runs, 100);
});

test("a halted request gives the runs so far", async () => {
  const text = `${product} + 1`;
  await panes("histogram", text);
  const { distributions } = await panes("histogram", text, { runs: 10000, halt: true });
  assert.ok(distributions?.kind === "numbers");
  assert.deepEqual(distributions.progress, { runs: 200, target: 10000, state: "stopped" });
});

test("a cancelled request ends, and the next one goes on", async () => {
  const text = `${product} + 2`;
  const stop = new AbortController();
  const { run, sent } = context(text, { runs: 1e6 }, stop.signal);
  const running = outputs.histogram(run);
  setTimeout(() => stop.abort(), 150);
  await assert.rejects(async () => running, { name: "AbortError" });
  assert.ok(sent.length > 0);
  const { distributions } = await panes("histogram", text, { runs: 1e6, halt: true });
  assert.ok(distributions?.kind === "numbers" && distributions.progress.runs > 0);
});

test("the plot has each run's draw and both outputs", async () => {
  const { distributions } = await panes("histogram", product, { against: true });
  assert.ok(distributions?.kind === "numbers" && distributions.plot);
  assert.deepEqual(distributions.sites, [{ site: 0, name: "x", line: 1 }]);
  const { x, determinized } = distributions.plot;
  // The determinized program returns x², as y's mean is x.
  for (const [i, draw] of x.entries()) assert.ok(Math.abs(determinized[i] - draw * draw) < 1e-12);
});

test("the steps are those of the run asked for", async () => {
  const { steps } = await panes("steps", product, { run: 4 });
  assert.ok(steps?.state.kind === "run");
  assert.deepEqual([steps.run, steps.state.overview.seed], [4, 5]);
  assert.equal(steps.state.page.frames.length, steps.state.overview.frameCount);
  assert.deepEqual(steps.traces?.source, steps.traces?.determinized);
  const far = await panes("steps", product, { seed: Number.MAX_SAFE_INTEGER, run: 1 });
  assert.equal(far.steps?.state.kind, "unavailable");
});

test("the determinized program's nodes map to the source", async () => {
  const { program, rejection } = await panes("determinized", product);
  assert.equal(rejection, null);
  assert.ok(program?.text);
  const { text, nodes } = program;
  const mean = nodes.find(({ start, end }) => text.slice(start, end) === "mean_gauss(x, 1)");
  assert.ok(mean);
  assert.equal(product.slice(mean.from, mean.to), "gaussian(x, 1)");
});

test("a program that Lean rejects says why, at its line", async () => {
  const { program, rejection } = await panes("determinized", "let x = 1 in\nx +");
  assert.equal(program?.text, null);
  assert.deepEqual(
    [rejection?.stage, rejection?.line, rejection?.counterexample],
    ["parse", 2, false],
  );
});

test("the exact values are Lean's fractions", async () => {
  const { exact } = await panes("exact", read("examples/paper/noisy-iteration.det"));
  assert.ok(exact?.done);
  assert.equal(exact.source.values, null);
  assert.equal(exact.determinized.values?.mean?.fraction, "1/3");
  assert.equal(exact.determinized.values?.variance?.fraction, "2/9");
});

test("a chain is laid out, and one of a single node is a sentence", async () => {
  const chain = async (text: string) => {
    const { run } = context(text, {});
    return panesOf(itemsOf(await chainPanes(run, request, "determinized", () => instance()))).chain;
  };
  const drawn = await chain(read("examples/paper/noisy-iteration.det"));
  assert.ok(drawn?.kind === "drawing");
  assert.equal(drawn.layout.nodes.length, drawn.chain.nodes.length);
  const sentence = await chain("gaussian(3, 1)");
  assert.deepEqual(sentence, {
    kind: "sentence",
    states: 6,
    sentence: "No random choice remains: it returns 3 with probability 1.",
  });
});
