// The product rule of src/core/compiler/infer.ts: a sample site is G if it reaches both factors
// of a product, and nothing else about a product forces a mode. Its cases, and a brute-force check
// on random finite programs: for every choice of a mode at each site, a choice that inference
// accepts keeps the program's exact mean; the accepted choices are closed under union; and
// inference on the program without modes returns their greatest one. The step table's checks pass
// on those programs too, where both factors of a product may be symbolic.
import assert from "node:assert/strict";
import test from "node:test";
import { analyze } from "../src/core/compiler/analyze.ts";
import type { Mode } from "../src/core/compiler/ast.ts";
import type { Annotated, Input, Program } from "../src/core/compiler/core.ts";
import { determinize, mapSites, sites } from "../src/core/compiler/core.ts";
import { elaborate } from "../src/core/compiler/elaborate.ts";
import { infer } from "../src/core/compiler/infer.ts";
import { parse } from "../src/core/compiler/parser.ts";
import { prettyExpr } from "../src/core/compiler/pretty.ts";
import { explore } from "../src/core/finite/explore.ts";
import { fraction } from "../src/core/finite/rational.ts";
import { solveStatistics } from "../src/core/finite/statistics.ts";
import { makeStreams } from "../src/core/runtime/rng.ts";
import { prepareRuntime, runSymbolic } from "../src/core/runtime/semantics.ts";
import { frameOk, runCoupling } from "../src/core/trace.ts";

/** The modes of a program's sites in syntax order, or null if inference rejects it. */
function modes(source: string): Mode[] | null {
  const result = analyze(source);
  return result.ok ? result.affinities : null;
}

test("a site that reaches both factors of a product is G, and every other site E", () => {
  const cases: [string, Mode[] | null][] = [
    ["let c = 3 in uniform(0,1) * c", ["E"]],
    ["uniform(0,1) * uniform(1,2)", ["E", "E"]],
    ["let x = uniform(0,1) in let y = gauss(x,1) in y * x", ["G", "E"]],
    ["let x = uniform(0,1) in let y = gauss(x,1) in x * y", ["G", "E"]],
    ["let x = uniform(0,1) in x * x", ["G"]],
    [
      "let u = uniform(0,1) in let v = uniform(0,1) in let w = uniform(0,1) in (u + v) * (u + w)",
      ["G", "E", "E"],
    ],
    // One site, whose draws reach both factors.
    ["let f = fun u => gauss(u, 1) in f 1 * f 2", ["G"]],
    ["let x = uniform[E](0,1) in let y = gauss[E](x,1) in x * y", null],
    ["let x = uniform[E](0,1) in let y = gauss[E](x,1) in y * x", null],
    ["let x = uniform[E](0,1) in let y = uniform[E](0,1) in x * y", ["E", "E"]],
    ["let x = uniform[E](0,1) in x * x", null],
    // A product may be a parameter, and a factor a function's result.
    ["gauss(uniform(0,1) * uniform(0,1), 1)", ["E", "E", "E"]],
    ["let f = fun u => u + uniform(0,1) in f (uniform(0,1)) * gauss(0,1)", ["E", "E", "E"]],
    ["let f = fun u => u * uniform(0,1) in f (uniform(0,1)) + f 2", ["E", "E"]],
    ["let f = fun u => u * u in f (uniform(0,1)) + f 2", ["G"]],
  ];
  for (const [source, expected] of cases) assert.deepEqual(modes(source), expected, source);
});

test("a product's failure names the product, and its counterexample replaces the [E] draws", () => {
  const source = "let x = uniform[E](0,1) in let y = gauss[E](x,1) in x * y";
  const result = analyze(source);
  assert.ok(!result.ok && result.stage === "inference" && result.counterexample);
  const [{ from, to, message }] = result.diagnostics;
  assert.equal(source.slice(from, to), "x * y");
  assert.equal(message, "mode mismatch: both factors of this product depend on the same [E] draw");
});

test("a product of two symbolic values is a form over products of their symbols", () => {
  const { expr } = prepareRuntime("(1 + uniform(0, 1)) * (2 + uniform(1, 2)) * uniform(0, 4)");
  const result = runSymbolic(expr, makeStreams(1));
  assert.equal(result.sigma.length, 3);
  assert.equal(prettyExpr(result.value), "2*v3 + v2*v3 + 2*v1*v3 + v1*v2*v3");
  for (const source of [
    "uniform(0, 1) * uniform(1, 2)",
    "let u = uniform(0, 1) in let v = gauss(u, 1) in let w = gauss(2, 1) in (u + v) * (1 + w)",
    "gauss(uniform(0, 1) * uniform(1, 2), 1) * uniform(0, 1) + 1",
    "let x = uniform(0, 1e10) in let y = uniform(0, 1) in ((x + 1e10) * (y + 1e10)) - 1e20",
  ]) {
    for (let seed = 1; seed <= 20; seed++) {
      const trace = runCoupling(source, seed);
      assert.equal(trace.ok, true, `${source}, seed ${seed}`);
      assert.equal(trace.frames.at(-1)?.symbolic.kind, "SymFloat", source);
    }
  }
});

test("the symbolic machine multiplies only forms that depend on different draws", () => {
  for (const [source, shared] of [
    ["let x = uniform[E](0, 1) in x * x", "v1"],
    ["let x = uniform[E](0, 1) in let y = gauss[E](x, 1) in x * y", "v1"],
    ["let x = uniform[E](0, 1) in gauss[E](x, 1) * gauss[E](x, 1)", "v1"],
  ]) {
    const trace = runCoupling(source, 1);
    assert.equal(trace.counterexample, true, source);
    assert.equal(
      trace.frames.at(-1)?.symbolicError,
      `symbolic multiplication needs factors that depend on different E draws, but both depend on ${shared}`,
      source,
    );
  }
});

// Random programs whose draws are Bernoulli and whose values under a `let` all lie in [0, 1], so
// that any of them can be a probability: products, averages, complements, branches, functions and
// draws whose parameter is a value.
function generator(seed: number) {
  let state = seed;
  const random = () => {
    state = (state * 1103515245 + 12345) & 0x7fffffff;
    return state / 0x7fffffff;
  };
  const pick = <T>(xs: T[]): T => xs[Math.floor(random() * xs.length)];
  let names = 0;
  let draws = 0;
  const leaf = (env: string[]): string => {
    const r = random();
    if (env.length > 0 && r < 0.6) return pick(env);
    if (draws > 0 && r < 0.9) {
      draws -= 1;
      return `bernoulli(${pick(["0.25", "0.5", "0.75"])})`;
    }
    return pick(["0.25", "0.5", "1"]);
  };
  const unit = (depth: number, env: string[]): string => {
    if (depth <= 0) return leaf(env);
    const r = random();
    const u = () => unit(depth - 1, env);
    if (r < 0.2) return leaf(env);
    if (r < 0.4 && draws > 0) {
      draws -= 1;
      return `bernoulli(${u()})`;
    }
    if (r < 0.62) return `(${u()} * ${u()})`;
    if (r < 0.74) return `(0.5 * ${u()} + 0.5 * ${u()})`;
    if (r < 0.8) return `(1 - ${u()})`;
    if (r < 0.88) return `(if ${u()} < 0.5 then ${u()} else ${u()})`;
    if (r < 0.94) {
      const x = `f${names++}`;
      const body = unit(depth - 1, [x]);
      return `((fun ${x} => ${body}) ${u()})`;
    }
    const x = `v${names++}`;
    const bound = u();
    return `(let ${x} = ${bound} in ${unit(depth - 1, [...env, x])})`;
  };
  return (): string => {
    names = 0;
    draws = 2 + Math.floor(random() * 4);
    const env: string[] = [];
    let lets = "";
    const count = 1 + Math.floor(random() * 4);
    for (let i = 0; i < count; i++) {
      lets += `let x${i} = ${unit(2, env)} in\n`;
      env.push(`x${i}`);
    }
    const final = (depth: number): string => {
      const r = random();
      if (depth <= 0 || r < 0.3) return unit(1, env);
      if (r < 0.55) return `(${final(depth - 1)} + ${final(depth - 1)})`;
      if (r < 0.9) return `(${final(depth - 1)} * ${final(depth - 1)})`;
      return `(${final(depth - 1)} - ${final(depth - 1)})`;
    };
    return lets + final(2);
  };
}

/** The exact mean of a program that returns with probability 1, as a fraction; its model may
 * have more states than the page solves. */
function exactMean(program: Program): string | null {
  const exploration = explore(program, program);
  if (exploration.kind !== "complete") return null;
  const solved = solveStatistics(exploration.model, 100000);
  if (!solved.ok || fraction(solved.result.returnMass) !== "1") return null;
  return fraction(solved.result.firstMoment);
}

test("on random programs, every accepted choice of modes keeps the exact mean, the accepted choices are closed under union, and inference returns the greatest", (t) => {
  const next = generator(1);
  const counts = { programs: 0, choices: 0, accepted: 0 };
  for (let i = 0; i < 300; i++) {
    const source = next();
    const input: Input = elaborate(parse(source));
    const all = sites(input);
    if (all.length === 0 || all.length > 6) continue;
    const index = new Map(all.map((site, k) => [site, k]));
    // The program with the mode of site k from bit k of `mask`: E if set.
    const withModes = (mask: number): Annotated =>
      mapSites(input, (_, site): Mode => ((mask >> (index.get(site) as number)) & 1 ? "E" : "G"));
    const mean = exactMean(withModes(0));
    if (mean === null) continue;
    counts.programs += 1;
    const accepted: number[] = [];
    for (let mask = 0; mask < 1 << all.length; mask++) {
      counts.choices += 1;
      if (!infer(withModes(mask)).ok) continue;
      accepted.push(mask);
      assert.equal(exactMean(determinize(withModes(mask))), mean, `choice ${mask} of\n${source}`);
    }
    counts.accepted += accepted.length;
    for (const a of accepted) {
      for (const b of accepted) assert.ok(accepted.includes(a | b), `${a} | ${b} of\n${source}`);
    }
    const inferred = infer(input);
    assert.equal(inferred.ok, accepted.length > 0, source);
    if (!inferred.ok) continue;
    const inferredE = all.map((site, k) => (inferred.modes.get(site) === "E" ? 1 << k : 0));
    const union = (a: number, b: number) => a | b;
    assert.equal(inferredE.reduce(union), accepted.reduce(union), source);
    // The step table's run of the inferred program: its symbolic state projects to both runs.
    for (const seed of [1, 2]) {
      const failed = runCoupling(source, seed).frames.find((frame) => !frameOk(frame));
      assert.equal(failed, undefined, `seed ${seed}, step ${failed?.step} of\n${source}`);
    }
  }
  t.diagnostic(JSON.stringify(counts));
  assert.ok(counts.programs >= 200 && counts.accepted > counts.programs);
});
