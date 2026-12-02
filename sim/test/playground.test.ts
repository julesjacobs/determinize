// The playground's language package: each example's run prints its expected text (with
// UPDATE_PLAYGROUND=1, the test writes it), the examples come from the gallery, and the worker
// answers the protocol and the editor's requests. The conformance kit of
// github.com/flgrubm/playgrounds checks the built package too (checks.playground-conformance).
import assert from "node:assert/strict";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { test } from "node:test";
import manifest from "../playground/source.json" with { type: "json" };
import { examples } from "../src/core/examples.ts";
import { bindingAt, completion, hover, signatureHelp } from "../src/playground/language.ts";
import { determinized, outputs, runs } from "../src/playground/outputs.ts";
import type { Item, ProduceContext } from "../src/playground/rpc.ts";
import { serve } from "../src/playground/rpc.ts";

const playground = join(import.meta.dirname, "..", "playground");
const repository = join(import.meta.dirname, "..", "..");

function context(text: string): ProduceContext {
  return {
    document: { uri: "playground:///1/main.det", version: 1, text },
    trigger: "run",
    emit: () => {},
    signal: new AbortController().signal,
  };
}

/** What the conformance kit compares with an example's expected text. */
function printed(items: Item[]) {
  return items
    .filter((i) => i.kind === "text/plain" || i.kind === "application/vnd.playground.code+json")
    .map((i) => {
      if (i.kind === "text/plain") return String(i.data);
      const { text } = i.data as { text: string };
      return text.endsWith("\n") ? text : `${text}\n`;
    })
    .join("");
}

const sourceOf = (path: string) => {
  const local = join(playground, path);
  return readFileSync(existsSync(local) ? local : join(repository, path), "utf8");
};

for (const example of manifest.examples) {
  test(`playground: ${example.name} prints its expected text`, async () => {
    const result = await runs(context(sourceOf(example.path)));
    assert.equal(result.status, "status" in example ? example.status : "ok");
    const path = join(playground, example.expected);
    if (process.env.UPDATE_PLAYGROUND) {
      mkdirSync(dirname(path), { recursive: true });
      writeFileSync(path, printed(result.items ?? []));
    }
    assert.equal(printed(result.items ?? []), readFileSync(path, "utf8"));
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
    const result = await outputs[output.id](ctx);
    assert.equal(result.status, "ok", output.id);
    for (const item of result.items ?? [])
      assert.ok(output.kinds.includes(item.kind), `${output.id}: ${item.kind}`);
  }
});

test("playground: the determinized program maps back to the source", () => {
  const result = determinized(
    context("let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y"),
  );
  const codes = (result.items ?? []).filter(
    (i) => i.kind === "application/vnd.playground.code+json",
  );
  const last = codes.at(-1)?.data as {
    text: string;
    mappings: { from: unknown; to: { start: { line: number } } }[];
  };
  assert.match(last.text, /mean_gauss\(x, 1\)/);
  assert.ok(last.mappings.some((m) => m.to.start.line === 1));
});

test("playground: hover gives types and modes", () => {
  const text = "let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y";
  assert.match(hover(text, { line: 2, character: 0 }) ?? "", /x : float\[G\]/);
  assert.match(hover(text, { line: 1, character: 9 }) ?? "", /Mode E/);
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

test("playground: the worker answers initialize, publishes diagnostics and cancels", async () => {
  const sent: Record<string, unknown>[] = [];
  const handle = serve(
    {
      capabilities: { experimental: { playground: { version: 1, outputs: manifest.outputs } } },
      serverInfo: { name: "test", version: "0" },
      diagnose: () => [{ message: "x" }],
      requests: {},
      produce: {
        run: async ({ signal }) => {
          await new Promise((resolve) => setTimeout(resolve, 20));
          if (signal.aborted) throw new Error("cancelled");
          return { status: "ok" };
        },
      },
      action: () => ({ status: "ok" }),
    },
    (message) => sent.push(JSON.parse(message)),
  );
  const request = (id: number, method: string, params: object = {}) =>
    handle(JSON.stringify({ jsonrpc: "2.0", id, method, params }));
  request(1, "initialize");
  handle(
    JSON.stringify({
      jsonrpc: "2.0",
      method: "textDocument/didOpen",
      params: { textDocument: { uri: "u", version: 1, text: "1" } },
    }),
  );
  request(2, "playground/produce", { output: "run", textDocument: { uri: "u" } });
  handle(JSON.stringify({ jsonrpc: "2.0", method: "$/cancelRequest", params: { id: 2 } }));
  await new Promise((resolve) => setTimeout(resolve, 50));
  const answer = (id: number) => sent.find((m) => m.id === id);
  const initialized = answer(1)?.result as { capabilities: unknown } | undefined;
  assert.deepEqual(initialized?.capabilities, {
    experimental: { playground: { version: 1, outputs: manifest.outputs } },
  });
  assert.ok(sent.some((m) => m.method === "textDocument/publishDiagnostics"));
  assert.equal((answer(2)?.error as { code: number } | undefined)?.code, -32800);
});
