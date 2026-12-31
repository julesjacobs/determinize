// The exploration behind the exact values: both programs in slices, with progress after each, and
// each complete model's contracted chain up to the cap.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import test from "node:test";
import { analyze } from "../src/core/compiler/analyze.ts";
import type { ChainNode, ExactState } from "../src/core/exact.ts";
import { chainCap, exploreBoth } from "../src/core/exact.ts";

const root = new URL("../../", import.meta.url);
const read = (file: string) => readFileSync(new URL(file, root), "utf8");

/** The states of both programs of `source` after each slice, up to the last. The clock advances
 * 1 ms at each reading, so that a slice takes 50 steps. */
function explore(source: string, additive: boolean) {
  const analysis = analyze(source);
  assert.ok(analysis.ok);
  let clock = 0;
  const both = exploreBoth(analysis.program, additive, () => clock++);
  const slices: (typeof both)["states"][] = [];
  while (!both.done) {
    both.slice();
    slices.push(structuredClone(both.states));
  }
  const last = slices.at(-1);
  assert.ok(last);
  return { slices, last };
}

test("both programs of the noisy iteration explore to Lean's outcomes", () => {
  const source = read("examples/paper/noisy-iteration.det");
  const { last } = explore(source, false);
  assert.equal(last.source.kind, "draw");
  if (last.source.kind !== "draw") return;
  assert.deepEqual([last.source.distribution, last.source.state], ["gaussian", 34]);
  const [flipAt] = [...source.matchAll(/flip\(0\.5\)/g)].map(({ index }) => index);
  const flip: ChainNode = {
    kind: "branch",
    distribution: "bernoulli",
    mode: "G",
    sites: [{ from: flipAt, to: flipAt + "flip(0.5)".length }],
  };
  assert.deepEqual(
    last.source.sites.map(({ from, to }) => source.slice(from, to)),
    ["gaussian(0, 1)"],
  );
  const determinized: ExactState = {
    kind: "finite",
    states: 68,
    returnProbability: { fraction: "1", value: 1 },
    rejectionProbability: { fraction: "0", value: 0 },
    mean: { fraction: "1/3", value: 1 / 3 },
    variance: { fraction: "2/9", value: 2 / 9 },
    chain: {
      kind: "chain",
      entry: "0",
      nodes: [flip, flip, { kind: "returned", value: "0" }, { kind: "returned", value: "1" }],
      edges: [
        { from: 0, to: 1, probability: "1/2", reward: "0" },
        { from: 0, to: 2, probability: "1/2", reward: "0" },
        { from: 1, to: 0, probability: "1/2", reward: "0" },
        { from: 1, to: 3, probability: "1/2", reward: "0" },
      ],
    },
  };
  assert.deepEqual(last.determinized, determinized);
});

test("a chain over the cap is given as its counts, also where the model is too large to solve", () => {
  // A sum of ten coin flips, carried as an argument: a node for each count of flips and sum.
  const flips =
    "(rec f n => fun acc => if n < 1 then acc else f (n - 1) (acc + bernoulli(0.5))) 10 0";
  const { last } = explore(flips, true);
  assert.ok(last.source.kind === "too many");
  assert.deepEqual(last.source.chain, { kind: "too large", nodes: 66, edges: 110 });
  assert.ok(chainCap.nodes < 66);
  const walk = explore(read("examples/simulator/gauss-random-walk.det"), true).last.determinized;
  assert.ok(walk.kind === "too many");
  assert.deepEqual(walk.chain, {
    kind: "chain",
    entry: "0",
    nodes: [{ kind: "returned", value: "0" }],
    edges: [],
  });
});

test("a long exploration reports its progress after each slice", () => {
  const { slices, last } = explore(read("examples/paper/dungeon.det"), false);
  assert.ok(slices.length > 10, `${slices.length} slices`);
  const found = slices
    .map(({ source }) => source)
    .filter((state) => state.kind === "exploring")
    .map((state) => (state.kind === "exploring" ? state.discovered : 0));
  assert.ok(found.length > 2);
  assert.deepEqual(
    found,
    [...found].sort((a, b) => a - b),
  );
  for (const state of [last.source, last.determinized]) {
    assert.equal(state.kind, "limit");
    assert.equal(state.kind === "limit" && state.limit, "states");
  }
});

test("a failure names every site that the failing state may stand for", () => {
  // The two uniform draws have one structure, so their frames are one, as in Lean; only the one on
  // line 3 runs.
  const twins =
    "let f = fun u => uniform[G](0, 1) in\nlet b = flip(0.5) in\nif b then 0 else uniform[G](0, 1)";
  const draw = explore(twins, false).last.source;
  assert.ok(draw.kind === "draw");
  const lines = (text: string, sites: { from: number }[]) =>
    sites.map(({ from }) => text.slice(0, from).split("\n").length);
  assert.deepEqual(lines(twins, draw.sites), [1, 3]);
  // A discrete draw's frame keeps only its mode, so it stands for every discrete site of that mode.
  const discrete = "let a = discrete[G](1/2, *) in\nlet b = discrete[G](1, 1/2, *) in\na + b";
  const fails = explore(discrete, false).last.source;
  assert.ok(fails.kind === "fails");
  assert.equal(fails.detail, "negative discrete weight");
  assert.deepEqual(lines(discrete, fails.sites), [1, 2]);
});

test("a program too deep for the call stack is explored, to Lean's limit on a state's size", () => {
  const deep = `let x = bernoulli[G](0.5) in ${"let y = x in ".repeat(2000)}x`;
  const { last } = explore(deep, false);
  for (const state of [last.source, last.determinized]) {
    assert.deepEqual(state.kind === "limit" && [state.limit, state.discovered], ["stateBytes", 0]);
  }
});
