// The simulator's check of the theorems' premises for the source (Theorems.lean): the type, from
// the port of Lean's inference, exactly; domain safety and a positive return probability from the
// runs so far, as evidence and not proof; integrability not at all. A domain failure at an inexact
// parameter or divisor of exactly 0 refutes nothing: Lean's semantics is real-valued, and a
// floating-point underflow can reach a 0 that it doesn't.
import type { Analysis } from "./compiler/analyze.ts";
import { thin } from "./format.ts";
import type { DomainFailure, Summary } from "./statistics.ts";

/** What the check says of a premise: it finds nothing against it, it fails, the runs so far show
 * something that may or may not refute it, or it isn't checked. */
export type PremiseStatus = "holds" | "fails" | "open" | "unchecked";

export interface Premise {
  status: PremiseStatus;
  text: string;
  /** Lean's message, where Lean rejects the program. */
  detail?: string;
}

export interface Verdict {
  type: Premise;
  safe: Premise;
  returns: Premise;
  moments: Premise;
  /** Whether Lean rejects the program for its modes, so that a counterexample runs instead. */
  counterexample: boolean;
  /** Whether the check finds a premise failing. */
  failing: boolean;
}

/** `count` runs, in words. */
function runs(count: number) {
  return `${thin(count)} run${count === 1 ? "" : "s"}`;
}

const stageNames = { parse: "parsing", elaboration: "elaboration", inference: "inference" };

/** The safe premise's finding where `failure`, of the runs at `seed`, is the first that failed on
 * a domain error: the witness, with Lean's message and the seed for Lean's CLI. */
export function failingRun(failure: DomainFailure, seed: number) {
  return `run ${thin(failure.run)} failed: ${failure.message} (seed ${runSeed(seed, failure.run)})`;
}

/** The safe premise's finding where `failure` is the first that failed at an inexact parameter or
 * divisor of exactly 0 only. */
export function zeroFailure(failure: DomainFailure, seed: number) {
  return `run ${thin(failure.run)} failed at exactly 0, in floating point: ${failure.message} (seed ${runSeed(seed, failure.run)}), which may be an underflow the real-valued semantics doesn't reach`;
}

/** The safe premise's finding where no run failed on a domain error. */
export function noDomainFailure(count: number) {
  return `no domain failure in ${runs(count)}`;
}

/** Lean's seed of run `run` of the runs at `seed`: the seed plus the run, wrapping around as
 * Lean's UInt64 does. */
export function runSeed(seed: number, run: number) {
  return BigInt.asUintN(64, BigInt(seed) + BigInt(run));
}

/** Lean's message for a program that it rejects at `stage`, as the source's alert gives it. */
function leanMessage(analysis: Analysis & { ok: false }) {
  if (analysis.stage !== "inference") return analysis.diagnostics[0]?.message;
  return analysis.counterexample
    ? "inconsistent E/G constraints"
    : "incompatible or infinite type shapes";
}

/**
 * The verdict for the source of `analysis`, whose runs from `seed` are `summary`. A program that
 * Lean rejects for another reason than its modes fails the type premise and doesn't run; one that
 * the simulator fails on is left unchecked.
 */
export function premiseVerdict(analysis: Analysis, summary: Summary, seed: number): Verdict {
  const counterexample = !analysis.ok && !!analysis.counterexample;
  // float[G] is a subtype of float[E] (Ty.Sub.general), so a program of that type is typed at
  // float[E] too.
  const type: Premise = analysis.ok
    ? analysis.type === "float[E]"
      ? { status: "holds", text: "holds" }
      : analysis.type === "float[G]"
        ? { status: "holds", text: "holds, as float[G] is a subtype of float[E]" }
        : { status: "fails", text: `the output has type ${analysis.type}` }
    : counterexample
      ? { status: "fails", text: "Lean rejects the written modes", detail: leanMessage(analysis) }
      : analysis.stage
        ? {
            status: "fails",
            text: `Lean rejects the program at ${stageNames[analysis.stage]}`,
            detail: leanMessage(analysis),
          }
        : { status: "unchecked", text: "not checked, as the simulator fails on the program" };
  const moments: Premise = { status: "unchecked", text: "not checked" };
  if (!analysis.ok && !counterexample) {
    const notRun: Premise = { status: "unchecked", text: "not run" };
    const failing = type.status === "fails";
    return { type, safe: notRun, returns: notRun, moments, counterexample, failing };
  }
  const failure = summary.firstDomainFailure;
  const zero = summary.firstZeroFailure;
  const safe: Premise = failure
    ? { status: "fails", text: failingRun(failure, seed) }
    : zero
      ? { status: "open", text: zeroFailure(zero, seed) }
      : { status: "holds", text: noDomainFailure(summary.runs) };
  // A run that a limit of the runtime or floating point stopped might still have returned; one
  // that observe rejected or that failed on a domain error doesn't return.
  const returned = summary.runs - summary.rejected - summary.failed;
  const returns: Premise =
    returned > 0
      ? { status: "holds", text: `${thin(returned)} of ${runs(summary.runs)} returned` }
      : summary.stopped > 0
        ? {
            status: "open",
            text: `no run returned in ${runs(summary.runs)}; ${thin(summary.stopped)} stopped at the runtime's limits or in floating point, which says nothing either way`,
          }
        : { status: "fails", text: `no run returned in ${runs(summary.runs)}, so it likely fails` };
  const failing = [type, safe, returns].some((premise) => premise.status === "fails");
  return { type, safe, returns, moments, counterexample, failing };
}

/** The means of two programs, compared where the theorems don't cover them: they differ only
 * where their 95 % intervals are disjoint; nothing where a program has no returned number. */
export function compareMeans(
  a: { n: number; mean: number; standardError: number },
  b: { n: number; mean: number; standardError: number },
  format: (value: number) => string,
) {
  if (a.n === 0 || b.n === 0) return null;
  const apart = Math.abs(a.mean - b.mean) > 1.96 * (a.standardError + b.standardError);
  const means = `${format(a.mean)} and ${format(b.mean)}`;
  return apart ? `Means differ: ${means}.` : `Means: ${means}.`;
}
