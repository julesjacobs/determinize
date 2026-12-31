// The playground's language package: each example's Run, every output that runs on Run in order,
// prints its expected text (with UPDATE_PLAYGROUND=1, the test writes it), the examples come from
// the gallery, and the editor's requests are answered. The conformance kit of
// github.com/paidia-dev/paidia checks the built package and its workers' messages
// (checks.playground-conformance).
import assert from "node:assert/strict";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { test } from "node:test";
import type { Item } from "@paidia/protocol";
import { itemsToText, MAX_TRACE_STEPS } from "@paidia/protocol";
import type { ProduceContext, Produced } from "@paidia/worker";
import manifest from "../playground/source.json" with { type: "json" };
import { examples } from "../src/core/examples.ts";
import {
  bindingAt,
  completion,
  hover,
  inlayHints,
  signatureHelp,
} from "../src/playground/language.ts";
import { determinized, outputs } from "../src/playground/outputs.ts";

const playground = join(import.meta.dirname, "..", "playground");
const repository = join(import.meta.dirname, "..", "..");

/** The part of a run's context that the outputs read. */
function context(text: string, args?: Record<string, unknown>) {
  return {
    document: { uri: "playground:///1/main.det", version: 1, text },
    args,
    trigger: "run",
    emit: () => {},
    signal: new AbortController().signal,
  } as unknown as ProduceContext;
}

/** What a run answered, in the long form. */
const answered = (produced: Produced) =>
  typeof produced === "string" ? { status: produced, items: [] } : { items: [], ...produced };

const sourceOf = (path: string) => {
  const local = join(playground, path);
  return readFileSync(existsSync(local) ? local : join(repository, path), "utf8");
};

for (const example of manifest.examples) {
  test(`playground: ${example.name} prints its expected text`, async () => {
    const ctx = context(sourceOf(example.path));
    let text = "";
    for (const output of manifest.outputs.filter((o) => o.triggers.includes("run"))) {
      const result = answered(await outputs[output.id](ctx));
      assert.equal(result.status, "status" in example ? example.status : "ok", output.id);
      text += itemsToText(result.items);
    }
    const path = join(playground, example.expected);
    if (process.env.UPDATE_PLAYGROUND) {
      mkdirSync(dirname(path), { recursive: true });
      writeFileSync(path, text);
    }
    assert.equal(text, readFileSync(path, "utf8"));
  });
}

test("playground: the examples from examples/ are in the simulator's gallery", () => {
  const gallery = new Set(examples.map((e) => `examples/${e.id}.det`));
  for (const { path } of manifest.examples) {
    if (!existsSync(join(playground, path))) assert.ok(gallery.has(path), path);
  }
});

test("playground: the server produces exactly the manifest's outputs", () => {
  assert.deepEqual(Object.keys(outputs).sort(), manifest.outputs.map((o) => o.id).sort());
});

test("playground: every output answers on the gallery's first example with its own kinds", async () => {
  const ctx = context(examples[0].source);
  for (const output of manifest.outputs) {
    const result = answered(await outputs[output.id](ctx));
    assert.equal(result.status, "ok", output.id);
    for (const item of result.items)
      assert.ok(output.kinds.includes(item.kind), `${output.id}: ${item.kind}`);
  }
});

test("playground: the determinized program maps back to the source", () => {
  const result = answered(
    determinized(context("let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y")),
  );
  const codes = result.items.filter((i) => i.kind === "application/vnd.playground.code+json");
  type Position = { line: number; character: number };
  type Range = { start: Position; end: Position };
  const last = codes.at(-1)?.data as { text: string; mappings: { from: Range; to: Range }[] };
  assert.match(last.text, /mean_gauss\(x, 1\)/);
  // The pieces don't overlap: the host marks every mapping under the pointer.
  const key = (p: Position) => p.line * 1e6 + p.character;
  const pieces = last.mappings.map((m) => m.from).sort((a, b) => key(a.start) - key(b.start));
  for (let i = 1; i < pieces.length; i++) {
    assert.ok(key(pieces[i - 1].end) <= key(pieces[i].start), JSON.stringify(pieces[i]));
  }
  // The mean maps to the draw it replaces, and the let's keywords to nothing.
  const at = (line: number, character: number) =>
    last.mappings.filter(
      (m) =>
        key(m.from.start) <= key({ line, character }) && key({ line, character }) < key(m.from.end),
    );
  const column = last.text.split("\n")[1].indexOf("mean_gauss");
  assert.deepEqual(at(1, column)[0]?.to, {
    start: { line: 1, character: 8 },
    end: { line: 1, character: 22 },
  });
  assert.equal(at(1, 0).length, 0);
});

test("playground: inlay hints give the inferred modes the program doesn't write", () => {
  const labels = (text: string) =>
    inlayHints(text).map((h) => `${h.position.line}:${h.position.character} ${h.label}`);
  assert.deepEqual(labels("let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y"), [
    "0:15 [G]",
    "1:16 [E]",
  ]);
  assert.deepEqual(labels("let x = uniform[G](0, 1) in\n(gaussian (x, 1))"), ["1:9 [E]"]);
  assert.deepEqual(labels("let x = uniform(0, 1) in"), []);
});

test("playground: an inlay hint says what the draw's name says on hover", () => {
  const text = "let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y";
  const tooltips = inlayHints(text).map(({ tooltip }) => tooltip?.value);
  assert.deepEqual(tooltips, [
    hover(text, { line: 0, character: 8 }),
    hover(text, { line: 1, character: 8 }),
  ]);
  assert.match(tooltips[1] ?? "", /Mode E: /);
});

test("playground: the declared parameters change the runs, and are their defaults where none are given", async () => {
  const source = examples[0].source;
  for (const output of manifest.outputs) {
    if (!("params" in output)) continue;
    const run = async (args?: Record<string, unknown>) =>
      answered(await outputs[output.id](context(source, args))).items;
    const defaults = Object.fromEntries((output.params ?? []).map((p) => [p.id, p.default]));
    assert.deepEqual(await run(defaults), await run(), output.id);
    if (output.id === "premises") continue;
    assert.notDeepEqual(await run({ ...defaults, seed: 7 }), await run(), output.id);
  }
  const { items } = answered(await outputs.statistics(context(source, { seed: 1, runs: 1000 })));
  const { rows } = items[0].data as { rows: unknown[][] };
  assert.deepEqual(
    rows.map((row) => row.slice(-2)),
    [
      [1000, 1000],
      [1000, 1000],
    ],
  );
});

test("playground: the statistics are numbers, with an empty cell where there is none", async () => {
  const rows = async (source: string) => {
    const { items } = answered(await outputs.statistics(context(source, { seed: 1, runs: 100 })));
    return (items[0].data as { rows: unknown[][] }).rows.map((row) => row.slice(1));
  };
  for (const row of await rows(examples[0].source))
    for (const cell of row) assert.equal(typeof cell, "number");
  // No run of it returns a number.
  assert.deepEqual(await rows("true"), [
    [null, null, null, 100, 100],
    [null, null, null, 100, 100],
  ]);
});

test("playground: the histogram has a title, and says in text what it shows", async () => {
  const { items } = answered(await outputs.histogram(context(examples[0].source)));
  const [picture] = items;
  assert.match(picture.data as string, /^<svg [^>]*><title>[^<]+<\/title>/);
  assert.match(picture.text ?? "", /^Source: mean \S+, variance \S+\nDeterminized: mean /);
  // Every run is in a bin, or said to be outside the axis.
  const bins = [...(picture.text ?? "").matchAll(/: ([\d\s]+) and ([\d\s]+)$/gm)];
  const outside = Number(
    /^([\d\s]+) runs? outside/.exec(itemsToText(items.slice(1)))?.[1].replace(/\s/g, "") ?? 0,
  );
  const total = bins
    .flatMap(([, ...counts]) => counts)
    .reduce((sum, count) => sum + Number(count.replace(/\s/g, "")), 0);
  assert.equal(total + outside, 20000);
});

test("playground: the steps are a trace, which marks what each step reduces", async () => {
  const source = "let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y";
  const { items } = answered(await outputs.steps(context(source)));
  const { steps, more } = items[0].data as {
    steps: { title?: string; range?: { start: { line: number } }; items: Item[] }[];
    more?: boolean;
  };
  assert.equal(more, undefined);
  assert.match(steps[1].title ?? "", /^G draw x = /);
  assert.equal(steps[1].range?.start.line, 0);
  assert.match(itemsToText(steps[1].items), /^Both programs draw from uniform\(0, 1\)\.$/m);
  const drawn = steps.find(({ title }) => title?.startsWith("E draw y = "));
  assert.equal(drawn?.range?.start.line, 1);
  assert.match(itemsToText(drawn?.items ?? []), /mean_gauss\(/);
  assert.match(
    itemsToText(items.slice(1)),
    /^Source returns .*; determinized returns .* at seed 1/,
  );
});

test("playground: a run of more steps than a trace holds says so", async () => {
  const source = "let f = rec go n => if n < 1 then 0 else go (n - 1) in f 2000";
  const { items } = answered(await outputs.steps(context(source)));
  const { steps, more } = items[0].data as { steps: unknown[]; more?: boolean };
  assert.ok(steps.length > 100 && steps.length <= MAX_TRACE_STEPS, String(steps.length));
  assert.equal(more, true);
});

test("playground: a program that Lean rejects makes every change output answer an error", async () => {
  const ctx = context("let x = uniform(0, 1) in");
  for (const output of manifest.outputs.filter((o) => o.triggers.includes("change"))) {
    const result = answered(await outputs[output.id](ctx));
    assert.equal(result.status, "error", output.id);
    assert.ok(result.items.length > 0, output.id);
  }
});

test("playground: hover gives types and modes, with their reasons", () => {
  const text = "let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y";
  assert.match(hover(text, { line: 2, character: 0 }) ?? "", /x : float\[G\]/);
  assert.match(
    hover(text, { line: 1, character: 9 }) ?? "",
    /Mode E: .* The output depends on this draw affinely\./,
  );
  assert.match(hover(text, { line: 0, character: 9 }) ?? "", /on this draw non-affinely\./);
  assert.match(
    hover("flip(0.5)", { line: 0, character: 0 }) ?? "",
    /Mode G: .* a flip is always G\./s,
  );
  assert.match(
    hover("uniform[G](0, 1)", { line: 0, character: 0 }) ?? "",
    /Mode G, as written: the draw stays random, and both programs share it\.\n/,
  );
  assert.match(hover("let x =", { line: 0, character: 1 }) ?? "", /binds x/);
});

test("playground: completion offers the names bound before the cursor", () => {
  const labels = completion("let speed = 1 in\nlet t = 2 in\n", { line: 2, character: 0 }).map(
    (i) => i.label,
  );
  assert.ok(labels.includes("speed") && labels.includes("t") && labels.includes("gaussian"));
});

test("playground: signature help follows the argument", () => {
  const help = signatureHelp("let x = gamma[E](2, ", { line: 0, character: 20 });
  assert.equal(help?.signatures[0].label, "gamma(shape, rate)");
  assert.equal(help?.activeParameter, 1);
});

test("playground: a name's binding has its uses, and shadowing starts a new one", () => {
  const text = "let x = 1 in\nlet y = x + x in\nlet x = y in\nx";
  const first = bindingAt(text, { line: 1, character: 8 });
  assert.deepEqual(first?.binder, { from: 4, to: 5 });
  assert.equal(first?.uses.length, 2);
  const second = bindingAt(text, { line: 3, character: 0 });
  assert.equal(second?.binder.from, text.indexOf("let x = y") + 4);
  const rec = bindingAt("let f = rec go n => go n in f 1", { line: 0, character: 21 });
  assert.equal(rec?.name, "go");
});
