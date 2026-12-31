import { analyze } from "../compiler/analyze.ts";
import type { Expr, ExprOf, MeanKind, ParamDistributionKind, Span } from "../compiler/ast.ts";
import { node } from "../compiler/ast.ts";
import { CompileError } from "../compiler/errors.ts";
import { prettyExpr } from "../compiler/pretty.ts";
import type { Affine } from "./affine.ts";
import {
  affineAdd,
  affineConst,
  affineDiv,
  affineMul,
  affineNeg,
  affineSub,
  affineSymbols,
  affineToNumber,
  affineVar,
  constantError,
  evalAffine,
  evalAffineWithError,
  isConcreteAffine,
  operationError,
  prettyAffine,
  symFloat,
  valueToAffine,
} from "./affine.ts";
import type { DistributionDomainError } from "./distributions.ts";
import {
  distributionName,
  drawError,
  floatDistributions,
  hasDrawError,
  isDistributionDomainError,
  meanDistribution,
  sampleDistribution,
} from "./distributions.ts";
import type { Rng, Streams } from "./rng.ts";
import { makeStreams } from "./rng.ts";

/** A symbolic E draw, name ~ kind(args). */
export interface Binding {
  name: string;
  kind: MeanKind;
  args: Affine[];
}

export interface OrdinaryState {
  expr: Expr;
  rngE: Rng;
  rngG: Rng;
}

export interface SymbolicState {
  expr: Expr;
  sigma: Binding[];
  rngG: Rng;
  nextSymbol: number;
}

/** The part of a machine's state that a step reads and may change. */
type Context =
  | { kind: "ordinary"; rngE: Rng; rngG: Rng }
  | { kind: "symbolic"; rngE?: undefined; sigma: Binding[]; rngG: Rng; nextSymbol: number };

interface ContextPatch {
  rngE?: Rng;
  rngG?: Rng;
  sigma?: Binding[];
  nextSymbol?: number;
}

interface StepResult extends ContextPatch {
  expr: Expr;
}

export interface Prepared {
  expr: Expr;
  determinized: Expr;
  /** Lean rejects the program for a mode conflict; this is the counterexample. */
  counterexample: boolean;
}

/** An ordinary run synchronized with a target expression. */
interface Advance {
  ok: boolean;
  state: OrdinaryState;
  steps: number;
  error: string | undefined;
}

/** One symbolic step, with the source and determinized runs synchronized to it. */
export interface Frame {
  step: number;
  original: Expr;
  symbolic: Expr;
  sigma: Binding[];
  sampleBySymbol: Record<string, number>;
  determinized: Expr;
  originalTarget: Expr | undefined;
  determinizedTarget: Expr | undefined;
  originalOk: boolean;
  determinizedOk: boolean;
  originalMicroSteps: number;
  determinizedMicroSteps: number;
  originalError: string | undefined;
  determinizedError: string | undefined;
  consistencyOk: boolean;
  consistencyError: string | undefined;
  /** The failures of runs that left an operation's domain, where not all three runs did. */
  domainFailure?: string;
  symbolicOk: boolean;
  symbolicError?: string;
}

export interface CoupledTrace {
  seed: number;
  frames: Frame[];
  counterexample: boolean;
  finalOriginal: Expr | undefined;
  finalDeterminized: Expr | undefined;
  ok: boolean;
  /** Why the frames end before the run: its symbolic steps reached their limit, or its states
   * their total size. Null when the run ended or a check failed. */
  stopped: "steps" | "size" | null;
}

type TerminalEffect = { kind: "Reject" } | { kind: "DomainError"; message: string };

interface LabelledEffect {
  label: string;
  effect: TerminalEffect;
}

type Safe<T> =
  | { ok: true; value: T; error?: undefined }
  | { ok: false; error: string; value?: undefined };

/**
 * The annotated and the determinized program that the front end produces. For a program that
 * Lean rejects only for a mode conflict, the counterexample: exactly the [E] draws replaced by
 * their means, every other draw random. Any other rejection throws.
 */
export function prepareRuntime(source: string): Prepared {
  const analysis = analyze(source);
  if (analysis.ok) {
    return {
      expr: runtimeFromAst(analysis.annotated),
      determinized: runtimeFromAst(analysis.determinized),
      counterexample: false,
    };
  }
  if (analysis.counterexample) {
    return {
      expr: runtimeFromAst(analysis.counterexample.annotated),
      determinized: runtimeFromAst(analysis.counterexample.determinized),
      counterexample: true,
    };
  }
  const [diagnostic] = analysis.diagnostics;
  throw new CompileError(diagnostic.message, diagnostic.from, diagnostic.to);
}

export function runtimeFromAst(expr: Expr): Expr {
  switch (expr.kind) {
    case "Const":
      return n("Const", { value: expr.value }, expr);
    case "Var":
    case "Bool":
    case "Unit":
    case "Nil":
    case "SymFloat":
    case "DomainError":
      return clone(expr);
    case "Mean":
      return n(
        "Mean",
        { distribution: expr.distribution, args: expr.args.map(runtimeFromAst) },
        expr,
      );
    case "Lam":
      return n("Lam", { param: expr.param, body: runtimeFromAst(expr.body) }, expr);
    case "Rec":
      return n(
        "Rec",
        { name: expr.name, param: expr.param, body: runtimeFromAst(expr.body) },
        expr,
      );
    case "App":
      return n("App", { fn: runtimeFromAst(expr.fn), arg: runtimeFromAst(expr.arg) }, expr);
    case "Mul": {
      // A literal factor goes to the left, as Lean's elaborator puts it, and runs first.
      const [left, right] =
        expr.right.kind === "Const" && expr.left.kind !== "Const"
          ? [expr.right, expr.left]
          : [expr.left, expr.right];
      return n("Mul", { left: runtimeFromAst(left), right: runtimeFromAst(right) }, expr);
    }
    case "Pair":
    case "Add":
    case "Sub":
    case "Div":
    case "Lt":
    case "Leq":
      return n(
        expr.kind,
        { left: runtimeFromAst(expr.left), right: runtimeFromAst(expr.right) },
        expr,
      );
    case "Fst":
    case "Snd":
    case "Inl":
    case "Inr":
    case "Neg":
      return n(expr.kind, { expr: runtimeFromAst(expr.expr) }, expr);
    case "Cons":
      return n("Cons", { head: runtimeFromAst(expr.head), tail: runtimeFromAst(expr.tail) }, expr);
    case "Case":
      return n(
        "Case",
        {
          scrutinee: runtimeFromAst(expr.scrutinee),
          leftName: expr.leftName,
          left: runtimeFromAst(expr.left),
          rightName: expr.rightName,
          right: runtimeFromAst(expr.right),
        },
        expr,
      );
    case "MatchList":
      return n(
        "MatchList",
        {
          scrutinee: runtimeFromAst(expr.scrutinee),
          nilBranch: runtimeFromAst(expr.nilBranch),
          headName: expr.headName,
          tailName: expr.tailName,
          consBranch: runtimeFromAst(expr.consBranch),
        },
        expr,
      );
    case "If":
      return n(
        "If",
        {
          cond: runtimeFromAst(expr.cond),
          thenBranch: runtimeFromAst(expr.thenBranch),
          elseBranch: runtimeFromAst(expr.elseBranch),
        },
        expr,
      );
    case "Let":
      return n(
        "Let",
        { name: expr.name, value: runtimeFromAst(expr.value), body: runtimeFromAst(expr.body) },
        expr,
      );
    case "Uniform":
    case "Gauss":
    case "Exponential":
    case "Gamma":
    case "Beta":
    case "Flip":
    case "Bernoulli":
    case "Poisson":
      return n(expr.kind, { mode: expr.mode ?? "G", args: expr.args.map(runtimeFromAst) }, expr);
    case "Discrete":
      return n(
        "Discrete",
        {
          mode: expr.mode ?? "G",
          choices: expr.choices.map((choice) => ({
            probability: choice.probability,
            value: runtimeFromAst(choice.value),
          })),
        },
        expr,
      );
    case "DiscreteWeights":
      return n(
        "Discrete",
        {
          mode: expr.mode ?? "G",
          choices: expr.weights.map((weight, index) => {
            if (weight.kind !== "Const") throw new Error("discrete expects literal weights");
            return { probability: weight.value, value: n("Const", { value: index }, expr) };
          }),
        },
        expr,
      );
    case "DiscreteList":
      return n(
        "DiscreteList",
        {
          mode: expr.mode ?? "G",
          probabilities: runtimeFromAst(expr.probabilities),
          form: expr.form,
        },
        expr,
      );
    case "Observe":
      return n("Observe", { cond: runtimeFromAst(expr.cond) }, expr);
    default:
      throw new Error(`unsupported expression ${expr.kind}`);
  }
}

export function runOrdinary(expr: Expr, streams: Streams, maxSteps = 1000) {
  let state = { expr: clone(expr), rngE: streams.rngE.clone(), rngG: streams.rngG.clone() };
  const trace = [prettyExpr(state.expr)];
  for (let steps = 0; steps < maxSteps && !isValue(state.expr); steps++) {
    state = stepOrdinary(state);
    trace.push(prettyExpr(state.expr));
  }
  if (!isValue(state.expr)) throw new Error("ordinary semantics did not terminate");
  return { ...state, trace, value: state.expr };
}

export function runSymbolic(expr: Expr, streams: Streams, maxSteps = 1000) {
  let state: SymbolicState = {
    expr: clone(expr),
    sigma: [],
    rngG: streams.rngG.clone(),
    nextSymbol: 1,
  };
  const trace = [prettySymbolicState(state)];
  for (let steps = 0; steps < maxSteps && !isValue(state.expr); steps++) {
    state = stepSymbolic(state);
    trace.push(prettySymbolicState(state));
  }
  if (!isValue(state.expr)) throw new Error("symbolic semantics did not terminate");
  return { ...state, trace, value: state.expr };
}

export function stepOrdinary(state: OrdinaryState): OrdinaryState {
  const result = step(state.expr, { kind: "ordinary", rngE: state.rngE, rngG: state.rngG });
  return {
    ...state,
    expr: result.expr,
    rngE: result.rngE ?? state.rngE,
    rngG: result.rngG ?? state.rngG,
  };
}

export function stepSymbolic(state: SymbolicState): SymbolicState {
  const result = step(state.expr, {
    kind: "symbolic",
    sigma: state.sigma,
    rngG: state.rngG,
    nextSymbol: state.nextSymbol,
  });
  return {
    ...state,
    expr: result.expr,
    sigma: result.sigma ?? state.sigma,
    rngG: result.rngG ?? state.rngG,
    nextSymbol: result.nextSymbol ?? state.nextSymbol,
  };
}

export function projectSample(symbolicState: SymbolicState, rngE: Rng): Expr {
  return projectSampleWithEnv(symbolicState, rngE).expr;
}

/**
 * The draws of σ's bindings from the E stream, in σ's order, with the bounds on their errors.
 * σ only grows during a run, so a replay extends the draws of its previous call;
 * `sampleBySymbol` is a new object only when a draw was added.
 */
interface Replay {
  count: number;
  env: Map<string, number>;
  errors: Map<string, number>;
  rng: Rng;
  sampleBySymbol: Record<string, number>;
  error: DistributionDomainError | null;
}

function newReplay(rngE: Rng): Replay {
  return {
    count: 0,
    env: new Map(),
    errors: new Map(),
    rng: rngE.clone(),
    sampleBySymbol: {},
    error: null,
  };
}

/** The parameters of a binding at the values in `env`, each with the bound on its error. */
function bindingArgs(binding: Binding, env: Map<string, number>, errors: Map<string, number>) {
  return binding.args.map((arg) => {
    const { value, error } = evalAffineWithError(arg, env, errors);
    return affineConst(value, error);
  });
}

function replay(state: Replay, sigma: Binding[]): Replay {
  if (state.error || state.count === sigma.length) return state;
  const sampleBySymbol = { ...state.sampleBySymbol };
  for (const binding of sigma.slice(state.count)) {
    state.count += 1;
    const args = bindingArgs(binding, state.env, state.errors);
    try {
      const before = hasDrawError(binding.kind, args) ? state.rng.clone() : null;
      const value = sampleDistribution(binding.kind, args, state.rng);
      state.env.set(binding.name, value);
      if (before) state.errors.set(binding.name, drawError(binding.kind, args, before, value));
      sampleBySymbol[binding.name] = value;
    } catch (error) {
      if (!isDistributionDomainError(error)) throw error;
      state.error = error;
      break;
    }
  }
  state.sampleBySymbol = sampleBySymbol;
  return state;
}

function projectSampleWithEnv(symbolicState: SymbolicState, rngE: Rng, cache = newReplay(rngE)) {
  const { env, sampleBySymbol, error } = replay(cache, symbolicState.sigma);
  const { errors } = cache;
  return {
    expr: error
      ? domainErrorExpr(error, symbolicState.expr)
      : concretize(symbolicState.expr, env, errors),
    sampleBySymbol,
  };
}

export function projectMean(symbolicState: SymbolicState): Expr {
  const env = new Map<string, number>();
  for (const binding of symbolicState.sigma) {
    const args = binding.args.map((arg) => affineConst(evalAffine(arg, env)));
    try {
      env.set(binding.name, affineToNumber(meanDistribution(binding.kind, args)));
    } catch (error) {
      if (!isDistributionDomainError(error)) throw error;
      return domainErrorExpr(error, symbolicState.expr);
    }
  }
  return concretize(symbolicState.expr, env, new Map());
}

export function projectMeanDeterminized(
  symbolicState: SymbolicState,
  means: Means = newMeans(),
): Expr {
  const { env, errors, error } = sequentialMeans(means, symbolicState.sigma);
  if (error) return domainErrorExpr(error, symbolicState.expr);
  return determinizeResidual(concretize(symbolicState.expr, env, errors));
}

export function checkEquivalences(source: string, seed = 1) {
  const prepared = prepareRuntime(source);
  const streams = makeStreams(seed);
  const ordinary = runOrdinary(prepared.expr, streams);
  const symbolic = runSymbolic(prepared.expr, streams);
  const sampledProjection = projectSample(symbolic, streams.rngE);
  const determinized = runOrdinary(prepared.determinized, streams);
  const meanProjection = projectMean(symbolic);
  return {
    ordinary,
    symbolic,
    sampledProjection,
    determinized,
    meanProjection,
    sampledEquivalent: valuesEqual(ordinary.value, sampledProjection),
    meanEquivalent: valuesEqual(determinized.value, meanProjection),
  };
}

/** The size of an expression: its nodes and the terms of its affine forms, which each step goes
 * through. */
export function stateSize(expr: Expr): number {
  let count = expr.kind === "SymFloat" ? 1 + Object.keys(expr.affine.terms).length : 1;
  for (const value of Object.values(expr)) {
    for (const child of Array.isArray(value) ? value : [value]) {
      if (child && typeof child === "object" && "kind" in child) count += stateSize(child as Expr);
    }
  }
  return count;
}

/**
 * The frames of a run of `source` at `seed`, at most `maxSymbolicSteps` steps of the symbolic
 * machine, each followed by at most `maxSyncSteps` steps of either program. Each frame recomputes
 * the whole state, so the frames also stop once the sizes of the symbolic states add up to more
 * than `maxShownSize`; the final values are then left out, as computing them costs as much. It
 * yields before each frame.
 */
export function* coupledTraceSteps(
  source: string,
  seed: number,
  maxSymbolicSteps: number,
  maxSyncSteps: number,
  maxShownSize: number,
): Generator<void, CoupledTrace> {
  const prepared = prepareRuntime(source);
  const streams = makeStreams(seed);
  // The machines' expressions are never changed in place, so frames share them.
  let symbolic: SymbolicState = {
    expr: prepared.expr,
    sigma: [],
    rngG: streams.rngG.clone(),
    nextSymbol: 1,
  };
  let original = {
    expr: prepared.expr,
    rngE: streams.rngE.clone(),
    rngG: streams.rngG.clone(),
  };
  let determinizedState = {
    expr: prepared.determinized,
    rngE: streams.rngE.clone(),
    rngG: streams.rngG.clone(),
  };
  const frames: Frame[] = [];
  const draws = newReplay(streams.rngE);
  const means = newMeans();
  let shownSize = 0;
  let stopped: CoupledTrace["stopped"] = null;

  for (let stepIndex = 0; ; stepIndex++) {
    yield;
    if (stepIndex > maxSymbolicSteps) {
      stopped = "steps";
      break;
    }
    shownSize += stateSize(symbolic.expr);
    if (shownSize > maxShownSize) {
      stopped = "size";
      break;
    }
    const originalProjection = safe(() => projectSampleWithEnv(symbolic, streams.rngE, draws));
    const determinizedProjection = safe(() => projectMeanDeterminized(symbolic, means));
    const originalTarget = originalProjection.value?.expr;
    const determinizedTarget = determinizedProjection.value;
    const originalSync = originalProjection.ok
      ? advanceToTarget(original, originalTarget as Expr, maxSyncSteps)
      : failedAdvance(original, originalProjection.error);
    const determinizedSync = determinizedProjection.ok
      ? advanceToTarget(determinizedState, determinizedTarget as Expr, maxSyncSteps)
      : failedAdvance(determinizedState, determinizedProjection.error);
    original = originalSync.state;
    determinizedState = determinizedSync.state;

    const frame = {
      step: stepIndex,
      original: original.expr,
      symbolic: symbolic.expr,
      sigma: symbolic.sigma,
      sampleBySymbol: originalProjection.value?.sampleBySymbol ?? {},
      determinized: determinizedState.expr,
      originalTarget,
      determinizedTarget,
      originalOk: originalSync.ok,
      determinizedOk: determinizedSync.ok,
      originalMicroSteps: originalSync.steps,
      determinizedMicroSteps: determinizedSync.steps,
      originalError: originalSync.error,
      determinizedError: determinizedSync.error,
    };
    const consistency = terminalEffectConsistency(frame);
    const checkedFrame = {
      ...frame,
      consistencyOk: consistency.ok,
      consistencyError: consistency.error,
      domainFailure: consistency.domainFailure,
    };

    if (!consistency.ok || consistency.domainFailure) {
      frames.push({ ...checkedFrame, symbolicOk: true });
      break;
    }

    if (originalSync.ok && determinizedSync.ok && !isValue(symbolic.expr)) {
      const nextSymbolic = safe(() => stepSymbolic(symbolic));
      if (nextSymbolic.ok) {
        frames.push({ ...checkedFrame, symbolicOk: true });
        symbolic = nextSymbolic.value;
        continue;
      }
      frames.push({ ...checkedFrame, symbolicOk: false, symbolicError: nextSymbolic.error });
      break;
    }

    frames.push({ ...checkedFrame, symbolicOk: true });
    if (!originalSync.ok || !determinizedSync.ok || isValue(symbolic.expr)) break;
  }

  // A failed check ends the frames before the end of the run; the run then goes on by itself.
  const last = frames.at(-1);
  const final = (state: Expr | undefined, program: Expr) =>
    state && isValue(state)
      ? state
      : stopped === "size"
        ? undefined
        : finalValue(program, streams, maxSymbolicSteps);
  const ok = frames.every(frameChecksOk);
  return {
    seed,
    frames,
    counterexample: prepared.counterexample,
    finalOriginal: final(last?.original, prepared.expr),
    finalDeterminized: final(last?.determinized, prepared.determinized),
    ok,
    stopped,
  };
}

/** `coupledTraceSteps`, run to its end. */
export function runCoupledTrace(
  source: string,
  seed = 1,
  maxSymbolicSteps = 1000,
  maxSyncSteps = 200,
  maxShownSize = Infinity,
): CoupledTrace {
  const steps = coupledTraceSteps(source, seed, maxSymbolicSteps, maxSyncSteps, maxShownSize);
  let step = steps.next();
  while (!step.done) step = steps.next();
  return step.value;
}

/** The value that an ordinary run of `expr` ends in within `maxSteps` steps, if any. */
function finalValue(expr: Expr, streams: Streams, maxSteps: number): Expr | undefined {
  let state: OrdinaryState = { expr, rngE: streams.rngE.clone(), rngG: streams.rngG.clone() };
  try {
    for (let steps = 0; steps < maxSteps && !isValue(state.expr); steps++) {
      state = stepOrdinary(state);
    }
  } catch {
    return undefined;
  }
  return isValue(state.expr) ? state.expr : undefined;
}

function frameChecksOk(frame: Frame) {
  return (
    frame.originalOk &&
    frame.determinizedOk &&
    frame.symbolicOk !== false &&
    frame.consistencyOk !== false
  );
}

/**
 * Whether the three runs reached the same terminal effect, if any did. Where one of them fails
 * outside an operation's domain and another doesn't, the program is not domain-safe at this seed
 * and no theorem relates the runs: that is a domain failure, not a failed check.
 */
function terminalEffectConsistency(frame: Pick<Frame, "original" | "symbolic" | "determinized">): {
  ok: boolean;
  error?: string;
  domainFailure?: string;
} {
  const effects = (
    [
      ["Source", frame.original],
      ["Symbolic state", frame.symbolic],
      ["Determinized", frame.determinized],
    ] as const
  ).map(([label, expr]) => ({ label, effect: terminalEffect(expr) }));
  const active = effects.filter((item) => item.effect) as LabelledEffect[];
  if (active.length === 0) return { ok: true };
  const failures = active.filter((item) => item.effect.kind === "DomainError");
  const agree = (item: LabelledEffect) => sameTerminalEffect(active[0].effect, item.effect);
  if (failures.length > 0 && !(active.length === effects.length && active.every(agree))) {
    const domainFailure = failures
      .map(({ label, effect }) => `${label} failed: ${prettyTerminalEffect(effect)}`)
      .join("; ");
    return { ok: true, domainFailure };
  }
  if (active.length !== effects.length) {
    const errored = active.map((item) => item.label).join(", ");
    const succeeded = effects
      .filter((item) => !item.effect)
      .map((item) => item.label)
      .join(", ");
    return {
      ok: false,
      error: `terminal effect mismatch: ${errored} errored, but ${succeeded} did not`,
    };
  }
  const [first] = active;
  const mismatch = active.find((item) => !sameTerminalEffect(first.effect, item.effect));
  if (!mismatch) return { ok: true };
  return {
    ok: false,
    error: `terminal effect mismatch: ${first.label} reached ${prettyTerminalEffect(first.effect)}, but ${mismatch.label} reached ${prettyTerminalEffect(mismatch.effect)}`,
  };
}

function terminalEffect(expr: Expr | undefined): TerminalEffect | null {
  if (expr?.kind === "Reject") return { kind: "Reject" };
  if (expr?.kind === "DomainError") return { kind: "DomainError", message: expr.message };
  return null;
}

function sameTerminalEffect(a: TerminalEffect, b: TerminalEffect) {
  return a.kind === b.kind && (a.kind !== "DomainError" || a.message === (b as typeof a).message);
}

function prettyTerminalEffect(effect: TerminalEffect) {
  return effect.kind === "DomainError" ? effect.message : effect.kind.toLowerCase();
}

function safe<T>(fn: () => T): Safe<T> {
  try {
    return { ok: true, value: fn() };
  } catch (error) {
    return { ok: false, error: error instanceof Error ? error.message : String(error) };
  }
}

function failedAdvance(state: OrdinaryState, error: string): Advance {
  return { ok: false, state, steps: 0, error };
}

function step(expr: Expr, ctx: Context): StepResult {
  switch (expr.kind) {
    case "Const":
      // Only a nonfinite literal is not a value; Lean's runtime fails when it evaluates one.
      return out(failure("nonfinite arithmetic result", expr), ctx);
    case "Let":
      if (!isValue(expr.value)) return stepChild(expr, "value", ctx);
      return out(subst(expr.body, expr.name, expr.value), ctx);
    case "App":
      if (!isValue(expr.fn)) return stepChild(expr, "fn", ctx);
      if (!isValue(expr.arg)) return stepChild(expr, "arg", ctx);
      if (expr.fn.kind === "Lam") return out(subst(expr.fn.body, expr.fn.param, expr.arg), ctx);
      if (expr.fn.kind === "Rec") {
        const body = subst(subst(expr.fn.body, expr.fn.param, expr.arg), expr.fn.name, expr.fn);
        return out(body, ctx);
      }
      throw new Error("application to non-function");
    case "Pair":
      if (!isValue(expr.left)) return stepChild(expr, "left", ctx);
      if (!isValue(expr.right)) return stepChild(expr, "right", ctx);
      break;
    case "Fst":
      if (!isValue(expr.expr)) return stepChild(expr, "expr", ctx);
      if (expr.expr.kind !== "Pair") throw new Error("fst on non-pair");
      return out(expr.expr.left, ctx);
    case "Snd":
      if (!isValue(expr.expr)) return stepChild(expr, "expr", ctx);
      if (expr.expr.kind !== "Pair") throw new Error("snd on non-pair");
      return out(expr.expr.right, ctx);
    case "Inl":
    case "Inr":
      if (!isValue(expr.expr)) return stepChild(expr, "expr", ctx);
      break;
    case "Case":
      if (!isValue(expr.scrutinee)) return stepChild(expr, "scrutinee", ctx);
      if (expr.scrutinee.kind === "Inl")
        return out(subst(expr.left, expr.leftName, expr.scrutinee.expr), ctx);
      if (expr.scrutinee.kind === "Inr")
        return out(subst(expr.right, expr.rightName, expr.scrutinee.expr), ctx);
      throw new Error("match on non-sum");
    case "Cons":
      if (!isValue(expr.head)) return stepChild(expr, "head", ctx);
      if (!isValue(expr.tail)) return stepChild(expr, "tail", ctx);
      break;
    case "MatchList":
      if (!isValue(expr.scrutinee)) return stepChild(expr, "scrutinee", ctx);
      if (expr.scrutinee.kind === "Nil") return out(expr.nilBranch, ctx);
      if (expr.scrutinee.kind === "Cons")
        return out(
          subst(
            subst(expr.consBranch, expr.headName, expr.scrutinee.head),
            expr.tailName,
            expr.scrutinee.tail,
          ),
          ctx,
        );
      throw new Error("match on non-list");
    case "If":
      if (!isValue(expr.cond)) return stepChild(expr, "cond", ctx);
      if (expr.cond.kind !== "Bool") throw new Error("if condition is not boolean");
      return out(expr.cond.value ? expr.thenBranch : expr.elseBranch, ctx);
    case "Neg":
      if (!isValue(expr.expr)) return stepChild(expr, "expr", ctx);
      return out(floatResult(affineNeg(valueToAffine(expr.expr)), expr), ctx);
    case "Add":
    case "Sub":
    case "Mul":
    case "Div": {
      if (!isValue(expr.left)) return stepChild(expr, "left", ctx);
      if (!isValue(expr.right)) return stepChild(expr, "right", ctx);
      const sigma = ctx.kind === "symbolic" ? ctx.sigma : [];
      return out(arithmetic(expr.kind, expr.left, expr.right, expr, sigma), ctx);
    }
    case "Lt":
    case "Leq":
      if (!isValue(expr.left)) return stepChild(expr, "left", ctx);
      if (!isValue(expr.right)) return stepChild(expr, "right", ctx);
      return out(
        n(
          "Bool",
          {
            value:
              expr.kind === "Lt"
                ? numberValue(expr.left) < numberValue(expr.right)
                : numberValue(expr.left) <= numberValue(expr.right),
          },
          expr,
        ),
        ctx,
      );
    case "Observe":
      if (!isValue(expr.cond)) return stepChild(expr, "cond", ctx);
      if (expr.cond.kind !== "Bool") throw new Error("observe: expected bool");
      if (!expr.cond.value) return out(n("Reject", {}, expr), ctx);
      return out(n("Unit", {}, expr), ctx);
    case "Mean":
      return stepMean(expr, ctx);
    case "Uniform":
    case "Gauss":
    case "Exponential":
    case "Gamma":
    case "Beta":
    case "Flip":
    case "Bernoulli":
    case "Poisson":
      return stepDistribution(expr, ctx);
    case "Discrete":
      return stepDiscrete(expr, ctx);
    case "DiscreteList":
      return stepDiscreteList(expr, ctx);
  }
  throw new Error(`stuck expression ${expr.kind}`);
}

function stepMean(expr: ExprOf<"Mean">, ctx: Context): StepResult {
  for (let i = 0; i < expr.args.length; i++) {
    if (!isValue(expr.args[i])) return stepIndexedChild(expr, "args", i, ctx);
  }
  try {
    const args =
      expr.distribution === "DiscreteList"
        ? listValues(expr.args[0]).map(valueToAffine)
        : expr.args.map(valueToAffine);
    const mean = meanDistribution(expr.distribution, args);
    return out(floatResult(mean, expr), ctx);
  } catch (error) {
    if (!isDistributionDomainError(error)) throw error;
    return out(domainErrorExpr(error, expr), ctx);
  }
}

function stepDistribution(expr: ExprOf<ParamDistributionKind>, ctx: Context): StepResult {
  for (let i = 0; i < expr.args.length; i++) {
    if (!isValue(expr.args[i])) return stepIndexedChild(expr, "args", i, ctx);
  }
  if (ctx.kind === "symbolic" && expr.mode === "E" && floatDistributions.has(expr.kind)) {
    try {
      meanDistribution(expr.kind as MeanKind, expr.args.map(valueToAffine));
    } catch (error) {
      if (!isDistributionDomainError(error)) throw error;
      return out(domainErrorExpr(error, expr), ctx);
    }
  }
  if (ctx.kind === "symbolic" && expr.mode === "E" && floatDistributions.has(expr.kind)) {
    const name = `v${ctx.nextSymbol}`;
    const binding = { name, kind: expr.kind as MeanKind, args: expr.args.map(valueToAffine) };
    return out(symFloat(affineVar(name), expr.from, expr.to), {
      ...ctx,
      sigma: [...ctx.sigma, binding],
      nextSymbol: ctx.nextSymbol + 1,
    });
  }
  const streamName = expr.mode === "E" ? "rngE" : "rngG";
  const rng = ctx[streamName];
  if (!rng) {
    throw new Error(
      `the symbolic semantics keeps E draws as symbols, but ${expr.kind.toLowerCase()}[E] has no mean`,
    );
  }
  try {
    const before = hasDrawError(expr.kind, expr.args) ? rng.clone() : null;
    const value = sampleDistribution(expr.kind, expr.args, rng);
    return out(
      typeof value === "boolean"
        ? n("Bool", { value }, expr)
        : number(value, before ? drawError(expr.kind, expr.args, before, value) : 0, expr),
      { ...ctx, [streamName]: rng },
    );
  } catch (error) {
    if (!isDistributionDomainError(error)) throw error;
    return out(domainErrorExpr(error, expr), { ...ctx, [streamName]: rng });
  }
}

function stepDiscrete(expr: ExprOf<"Discrete">, ctx: Context): StepResult {
  if (ctx.kind === "symbolic" && expr.mode === "E") {
    try {
      meanDistribution(
        "Discrete",
        expr.choices.map((choice) => affineConst(choice.probability)),
      );
    } catch (error) {
      if (!isDistributionDomainError(error)) throw error;
      return out(domainErrorExpr(error, expr), ctx);
    }
    const name = `v${ctx.nextSymbol}`;
    const binding: Binding = {
      name,
      kind: "Discrete",
      args: expr.choices.map((choice) => affineConst(choice.probability)),
    };
    return out(symFloat(affineVar(name), expr.from, expr.to), {
      ...ctx,
      sigma: [...ctx.sigma, binding],
      nextSymbol: ctx.nextSymbol + 1,
    });
  }
  const streamName = expr.mode === "E" ? "rngE" : "rngG";
  const rng = ctx[streamName] as Rng;
  try {
    const index = sampleDistribution(
      "Discrete",
      expr.choices.map((choice) => n("Const", { value: choice.probability }, expr)),
      rng,
    );
    return out(expr.choices[index].value, { ...ctx, [streamName]: rng });
  } catch (error) {
    if (!isDistributionDomainError(error)) throw error;
    return out(domainErrorExpr(error, expr), { ...ctx, [streamName]: rng });
  }
}

function stepDiscreteList(expr: ExprOf<"DiscreteList">, ctx: Context): StepResult {
  if (!isValue(expr.probabilities)) return stepChild(expr, "probabilities", ctx);
  const probabilities = listValues(expr.probabilities).map(valueToAffine);
  if (ctx.kind === "symbolic" && expr.mode === "E") {
    try {
      meanDistribution("DiscreteList", probabilities);
    } catch (error) {
      if (!isDistributionDomainError(error)) throw error;
      return out(domainErrorExpr(error, expr), ctx);
    }
    const name = `v${ctx.nextSymbol}`;
    const binding: Binding = { name, kind: "DiscreteList", args: probabilities };
    return out(symFloat(affineVar(name), expr.from, expr.to), {
      ...ctx,
      sigma: [...ctx.sigma, binding],
      nextSymbol: ctx.nextSymbol + 1,
    });
  }
  const streamName = expr.mode === "E" ? "rngE" : "rngG";
  const rng = ctx[streamName] as Rng;
  try {
    const index = sampleDistribution("DiscreteList", probabilities, rng);
    return out(n("Const", { value: index }, expr), { ...ctx, [streamName]: rng });
  } catch (error) {
    if (!isDistributionDomainError(error)) throw error;
    return out(domainErrorExpr(error, expr), { ...ctx, [streamName]: rng });
  }
}

/** The elements of a list value. */
function listValues(list: Expr): Expr[] {
  const elements: Expr[] = [];
  let rest = list;
  while (rest.kind === "Cons") {
    elements.push(rest.head);
    rest = rest.tail;
  }
  if (rest.kind !== "Nil") throw new Error("discrete probabilities are not a list");
  return elements;
}

function advanceToTarget(state: OrdinaryState, target: Expr, maxSteps: number): Advance {
  let current = state;
  let steps = 0;
  let reached = exprEqual(current.expr, target);
  try {
    while (!reached && steps < maxSteps && !isValue(current.expr)) {
      current = stepOrdinary(current);
      steps += 1;
      reached = exprEqual(current.expr, target);
    }
  } catch (error) {
    return {
      ok: false,
      state: current,
      steps,
      error: error instanceof Error ? error.message : String(error),
    };
  }
  return {
    ok: reached,
    state: current,
    steps,
    error: reached ? undefined : "ordinary trace did not reach the projected target",
  };
}

/** The means of σ's bindings in σ's order, each over the means before it, with the bounds on
 * their errors; like `Replay`, a call extends the means of the previous one. */
interface Means {
  count: number;
  env: Map<string, number>;
  errors: Map<string, number>;
  error: DistributionDomainError | null;
}

function newMeans(): Means {
  return { count: 0, env: new Map(), errors: new Map(), error: null };
}

function sequentialMeans(state: Means, sigma: Binding[]): Means {
  for (const binding of sigma.slice(state.count)) {
    if (state.error) break;
    state.count += 1;
    const args = bindingArgs(binding, state.env, state.errors);
    try {
      const mean = meanDistribution(binding.kind, args);
      state.env.set(binding.name, affineToNumber(mean));
      if (constantError(mean) > 0) state.errors.set(binding.name, constantError(mean));
    } catch (error) {
      if (!isDistributionDomainError(error)) throw error;
      state.error = error;
    }
  }
  return state;
}

function determinizeResidual(expr: Expr): Expr {
  switch (expr.kind) {
    case "Uniform":
    case "Gauss":
    case "Exponential":
    case "Gamma":
    case "Beta":
    case "Bernoulli":
    case "Poisson":
      if (expr.mode === "E") return meanNode(expr.kind, expr.args.map(determinizeResidual), expr);
      break;
    case "Discrete":
      if (expr.mode === "E") {
        const weights = expr.choices.map((choice) =>
          n("Const", { value: choice.probability }, expr),
        );
        return meanNode("Discrete", weights, expr);
      }
      break;
    case "DiscreteList":
      if (expr.mode === "E") {
        return meanNode("DiscreteList", [determinizeResidual(expr.probabilities)], expr);
      }
      break;
  }
  return mapShared(expr, determinizeResidual);
}

/** `expr` with `f` applied to its children, or `expr` itself if `f` changed none of them. */
function mapShared(expr: Expr, f: (child: Expr) => Expr): Expr {
  let changed = false;
  const mapped = mapChildren(expr, (child) => {
    const next = f(child);
    if (next !== child) changed = true;
    return next;
  });
  return changed ? mapped : expr;
}

function meanNode(distribution: MeanKind, args: Expr[], source: Span) {
  return n("Mean", { distribution, args }, source);
}

/** The symbols that a form depends on: its own, and those that the parameters of their draws
 * depend on. σ holds a draw after the draws that its parameters refer to. */
function dependencies(a: Affine, sigma: Binding[]): Set<string> {
  const symbols = affineSymbols(a);
  for (const binding of sigma.toReversed()) {
    if (!symbols.has(binding.name)) continue;
    for (const arg of binding.args) for (const symbol of affineSymbols(arg)) symbols.add(symbol);
  }
  return symbols;
}

/**
 * The result of an arithmetic operation, or the failure of Lean's runtime: division by zero and
 * a nonfinite result fail, as in `Runtime/Eval.lean`. The symbolic machine multiplies two forms
 * only if they depend on different draws of `sigma`, as the type system guarantees: then the mean
 * of the product is the product of the means.
 */
function arithmetic(
  kind: "Add" | "Sub" | "Mul" | "Div",
  left: Expr,
  right: Expr,
  source: Span,
  sigma: Binding[],
) {
  const a = valueToAffine(left);
  const b = valueToAffine(right);
  if (kind === "Div" && isConcreteAffine(b) && b.constant === 0) {
    return failure("division by zero", source);
  }
  if (isConcreteAffine(a) && isConcreteAffine(b)) {
    // Numbers combine with the operation Lean's runtime performs; a - b is its a + -b.
    const x = a.constant;
    const y = b.constant;
    const value = kind === "Add" ? x + y : kind === "Sub" ? x + -y : kind === "Mul" ? x * y : x / y;
    if (!Number.isFinite(value)) return failure("nonfinite arithmetic result", source);
    const error = operationError(kind, x, constantError(a), y, constantError(b), value);
    return number(value, error, source);
  }
  if (kind === "Mul" && !isConcreteAffine(a) && !isConcreteAffine(b)) {
    const others = dependencies(b, sigma);
    const shared = [...dependencies(a, sigma)].filter((symbol) => others.has(symbol));
    if (shared.length > 0) {
      throw new Error(
        `symbolic multiplication needs factors that depend on different E draws, but both depend on ${shared.join(", ")}`,
      );
    }
  }
  const result =
    kind === "Add"
      ? affineAdd(a, b)
      : kind === "Sub"
        ? affineSub(a, b)
        : kind === "Mul"
          ? affineMul(a, b)
          : affineDiv(a, b);
  if (!isFiniteAffine(result)) return failure("nonfinite arithmetic result", source);
  return floatResult(result, source);
}

function isFiniteAffine(affine: Affine) {
  return Number.isFinite(affine.constant) && Object.values(affine.terms).every(Number.isFinite);
}

/** A failure of an operation outside its domain, which ends the run as Lean's runtime does. */
function failure(message: string, source: Span): Expr {
  return n("DomainError", { message, distribution: null, reason: message }, source);
}

function floatResult(affine: Affine, source: Span): Expr {
  if (Object.keys(affine.terms).length === 0) {
    return number(affine.constant, constantError(affine), source);
  }
  return symFloat(affine, source.from, source.to);
}

/** A number the machines computed, with the bound on its error where that isn't 0. */
function number(value: number, error: number, source: Span): Expr {
  return n("Const", error > 0 ? { value, error } : { value }, source);
}

function stepChild<K extends string>(expr: Expr & Record<K, Expr>, key: K, ctx: Context) {
  const result = step(expr[key], ctx);
  if (isTerminalError(result.expr)) return out(result.expr, { ...ctx, ...contextPatch(result) });
  return rebuild(expr, { [key]: result.expr }, ctx, result);
}

function stepIndexedChild<K extends string>(
  expr: Expr & Record<K, Expr[]>,
  key: K,
  index: number,
  ctx: Context,
) {
  const result = step(expr[key][index], ctx);
  if (isTerminalError(result.expr)) return out(result.expr, { ...ctx, ...contextPatch(result) });
  const next = expr[key].slice();
  next[index] = result.expr;
  return rebuild(expr, { [key]: next }, ctx, result);
}

function isTerminalError(expr: Expr) {
  return expr.kind === "Reject" || expr.kind === "DomainError";
}

function rebuild(expr: Expr, patch: Record<string, unknown>, ctx: Context, result: StepResult) {
  return out(n(expr.kind, { ...copyProps(expr), ...patch }, expr), {
    ...ctx,
    ...contextPatch(result),
  });
}

function contextPatch(result: ContextPatch): ContextPatch {
  const patch: Record<string, unknown> = {};
  for (const key of ["rngE", "rngG", "sigma", "nextSymbol"] as const)
    if (key in result) patch[key] = result[key];
  return patch as ContextPatch;
}

function out(expr: Expr, ctx: ContextPatch): StepResult {
  return { expr, ...contextPatch(ctx) };
}

function copyProps(expr: Expr) {
  const props: Record<string, unknown> = { ...expr };
  delete props.kind;
  delete props.from;
  delete props.to;
  return props;
}

function subst(expr: Expr, name: string, replacement: Expr): Expr {
  switch (expr.kind) {
    case "Var":
      return expr.name === name ? clone(replacement) : clone(expr);
    case "Lam":
      return expr.param === name
        ? clone(expr)
        : n("Lam", { param: expr.param, body: subst(expr.body, name, replacement) }, expr);
    case "Rec":
      return expr.name === name || expr.param === name
        ? clone(expr)
        : n(
            "Rec",
            { name: expr.name, param: expr.param, body: subst(expr.body, name, replacement) },
            expr,
          );
    case "Let":
      return n(
        "Let",
        {
          name: expr.name,
          value: subst(expr.value, name, replacement),
          body: expr.name === name ? clone(expr.body) : subst(expr.body, name, replacement),
        },
        expr,
      );
    case "Case":
      return n(
        "Case",
        {
          scrutinee: subst(expr.scrutinee, name, replacement),
          leftName: expr.leftName,
          left: expr.leftName === name ? clone(expr.left) : subst(expr.left, name, replacement),
          rightName: expr.rightName,
          right: expr.rightName === name ? clone(expr.right) : subst(expr.right, name, replacement),
        },
        expr,
      );
    case "MatchList":
      return n(
        "MatchList",
        {
          scrutinee: subst(expr.scrutinee, name, replacement),
          nilBranch: subst(expr.nilBranch, name, replacement),
          headName: expr.headName,
          tailName: expr.tailName,
          consBranch:
            expr.headName === name || expr.tailName === name
              ? clone(expr.consBranch)
              : subst(expr.consBranch, name, replacement),
        },
        expr,
      );
    default:
      return mapChildren(expr, (child) => subst(child, name, replacement));
  }
}

function mapChildren(expr: Expr, f: (child: Expr) => Expr): Expr {
  switch (expr.kind) {
    case "Lam":
      return n("Lam", { param: expr.param, body: f(expr.body) }, expr);
    case "Rec":
      return n("Rec", { name: expr.name, param: expr.param, body: f(expr.body) }, expr);
    case "Let":
      return n("Let", { name: expr.name, value: f(expr.value), body: f(expr.body) }, expr);
    case "App":
      return n("App", { fn: f(expr.fn), arg: f(expr.arg) }, expr);
    case "Pair":
    case "Add":
    case "Sub":
    case "Mul":
    case "Div":
    case "Lt":
    case "Leq":
      return n(expr.kind, { left: f(expr.left), right: f(expr.right) }, expr);
    case "Fst":
    case "Snd":
    case "Inl":
    case "Inr":
    case "Neg":
      return n(expr.kind, { expr: f(expr.expr) }, expr);
    case "Cons":
      return n("Cons", { head: f(expr.head), tail: f(expr.tail) }, expr);
    case "If":
      return n(
        "If",
        { cond: f(expr.cond), thenBranch: f(expr.thenBranch), elseBranch: f(expr.elseBranch) },
        expr,
      );
    case "Case":
      return n(
        "Case",
        {
          scrutinee: f(expr.scrutinee),
          leftName: expr.leftName,
          left: f(expr.left),
          rightName: expr.rightName,
          right: f(expr.right),
        },
        expr,
      );
    case "MatchList":
      return n(
        "MatchList",
        {
          scrutinee: f(expr.scrutinee),
          nilBranch: f(expr.nilBranch),
          headName: expr.headName,
          tailName: expr.tailName,
          consBranch: f(expr.consBranch),
        },
        expr,
      );
    case "Observe":
      return n("Observe", { cond: f(expr.cond) }, expr);
    case "Mean":
      return n("Mean", { distribution: expr.distribution, args: expr.args.map(f) }, expr);
    case "Uniform":
    case "Gauss":
    case "Exponential":
    case "Gamma":
    case "Beta":
    case "Flip":
    case "Bernoulli":
    case "Poisson":
      return n(expr.kind, { mode: expr.mode, args: expr.args.map(f) }, expr);
    case "Discrete":
      return n(
        "Discrete",
        {
          mode: expr.mode,
          choices: expr.choices.map((choice) => ({
            probability: choice.probability,
            value: f(choice.value),
          })),
        },
        expr,
      );
    case "DiscreteList":
      return n(
        "DiscreteList",
        { mode: expr.mode, probabilities: f(expr.probabilities), form: expr.form },
        expr,
      );
    default:
      return clone(expr);
  }
}

/** `expr` with each symbolic number at the values of its symbols in `env`, whose errors `errors`
 * bounds, and with the bound on its own error. */
function concretize(expr: Expr, env: Map<string, number>, errors: Map<string, number>): Expr {
  if (expr.kind === "SymFloat") {
    const { value, error } = evalAffineWithError(expr.affine, env, errors);
    return number(value, error, expr);
  }
  return mapShared(expr, (child) => concretize(child, env, errors));
}

export function isValue(expr: Expr): boolean {
  return (
    expr.kind === "Reject" ||
    expr.kind === "DomainError" ||
    (expr.kind === "Const" && Number.isFinite(expr.value)) ||
    expr.kind === "SymFloat" ||
    expr.kind === "Bool" ||
    expr.kind === "Unit" ||
    expr.kind === "Lam" ||
    expr.kind === "Rec" ||
    expr.kind === "Nil" ||
    (expr.kind === "Pair" && isValue(expr.left) && isValue(expr.right)) ||
    (expr.kind === "Inl" && isValue(expr.expr)) ||
    (expr.kind === "Inr" && isValue(expr.expr)) ||
    (expr.kind === "Cons" && isValue(expr.head) && isValue(expr.tail))
  );
}

function numberValue(expr: Expr) {
  return affineToNumber(valueToAffine(expr));
}

/**
 * Whether two expressions are equal up to rounding in each number they compute. The symbolic
 * machine sums an affine form's constant first and divides through its coefficients, so a number
 * it projects may differ from the ordinary machine's wherever it occurs, also inside an
 * expression that is not yet a value. Two numbers are equal within `eps`, or within the sum of
 * the bounds on their errors (`error`), which grow with the sizes of the numbers they were
 * computed from. Everything else must be equal.
 */
export function exprEqual(a: Expr, b: Expr, eps = 1e-9): boolean {
  if (a === b) return true;
  if (a.kind !== b.kind) return false;
  switch (a.kind) {
    case "Const": {
      const other = b as typeof a;
      // Equal infinities, which nonfinite literals hold, are equal too.
      if (a.value === other.value) return true;
      const bound = Math.max(eps, (a.error ?? 0) + (other.error ?? 0));
      return Math.abs(a.value - other.value) <= bound;
    }
    case "SymFloat":
      return prettyAffine(a.affine) === prettyAffine((b as typeof a).affine);
    default:
      return fieldsEqual(a, b, eps);
  }
}

/** Whether the fields of two nodes of one kind, apart from their spans, are equal: expressions
 * by `exprEqual`, everything else exactly. */
function fieldsEqual(a: object, b: object, eps: number): boolean {
  const left = a as Record<string, unknown>;
  const right = b as Record<string, unknown>;
  for (const key of Object.keys(left)) {
    if (key === "from" || key === "to") continue;
    if (!valueEqual(left[key], right[key], eps)) return false;
  }
  return Object.keys(right).every((key) => key in left);
}

function valueEqual(a: unknown, b: unknown, eps: number): boolean {
  if (a === b) return true;
  if (Array.isArray(a)) {
    return (
      Array.isArray(b) &&
      a.length === b.length &&
      a.every((item, index) => valueEqual(item, b[index], eps))
    );
  }
  if (typeof a !== "object" || a === null || typeof b !== "object" || b === null) return false;
  if ("kind" in a && "kind" in b) return exprEqual(a as Expr, b as Expr, eps);
  return fieldsEqual(a, b, eps);
}

function valuesEqual(a: Expr, b: Expr, eps = 1e-9) {
  return exprEqual(a, b, eps);
}

function domainErrorExpr(error: DistributionDomainError, source: Span | undefined) {
  return n(
    "DomainError",
    {
      message: error.message,
      distribution: error.kind ?? null,
      reason: error.reason ?? error.message,
    },
    source ?? { from: 0, to: 0 },
  );
}

export function prettySymbolicState(state: { sigma: Binding[]; expr: Expr }) {
  const sigma =
    state.sigma.length === 0
      ? "empty"
      : state.sigma
          .map(
            (binding) =>
              `${binding.name} ~ ${distributionName(binding.kind)}(${binding.args.map(prettyAffine).join(", ")})`,
          )
          .join("; ");
  return `<${sigma} || ${prettyExpr(state.expr)}>`;
}

/** A deep copy of plain data, which keeps nonfinite numbers, -0 and BigInts. */
function deepCopy<T>(value: T): T {
  if (Array.isArray(value)) return value.map(deepCopy) as T;
  if (value === null || typeof value !== "object") return value;
  const copy: Record<string, unknown> = {};
  for (const [key, field] of Object.entries(value)) copy[key] = deepCopy(field);
  return copy as T;
}

function clone(expr: Expr): Expr {
  if (expr.kind === "SymFloat") return symFloat(expr.affine, expr.from, expr.to);
  return deepCopy(expr);
}

function n<K extends Expr["kind"]>(
  kind: K,
  props: Omit<ExprOf<K>, "kind" | "from" | "to">,
  source: Span,
): ExprOf<K> {
  return node(kind, props, source.from ?? 0, source.to ?? source.from ?? 0);
}
