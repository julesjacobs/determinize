// The editor's language features for a program, from the simulator's port of Lean's front end:
// diagnostics, hover (types and modes), completion, signature help for the primitives, and the
// binders of names (definition, references, highlights and rename). Offsets are UTF-16 code
// units, as LSP's positions count them.
import type { Diagnostic, Position, Range } from "@paidia/protocol";
import type { Analysis } from "../core/compiler/analyze.ts";
import { analyze } from "../core/compiler/analyze.ts";
import type { Expr, Span } from "../core/compiler/ast.ts";
import type { Token } from "../core/compiler/lexer.ts";
import { lex } from "../core/compiler/lexer.ts";

/** Offsets of a text as LSP positions, and back. */
export function lines(text: string) {
  const starts = [0];
  for (let i = 0; i < text.length; i++) if (text[i] === "\n") starts.push(i + 1);
  const position = (offset: number): Position => {
    let low = 0;
    let high = starts.length - 1;
    while (low < high) {
      const middle = (low + high + 1) >> 1;
      if (starts[middle] <= offset) low = middle;
      else high = middle - 1;
    }
    return { line: low, character: offset - starts[low] };
  };
  return {
    position,
    range: (span: Span): Range => ({ start: position(span.from), end: position(span.to) }),
    offset: ({ line, character }: Position) =>
      Math.min(text.length, (starts[line] ?? text.length) + character),
  };
}

/** The analyses of the last few texts: every feature of one version analyzes it once. */
const analyses = new Map<string, Analysis>();
export function analysisOf(text: string): Analysis {
  let analysis = analyses.get(text);
  if (!analysis) {
    analysis = analyze(text);
    analyses.set(text, analysis);
    if (analyses.size > 8) analyses.delete(analyses.keys().next().value as string);
  }
  return analysis;
}

/** The primitives: their parameters, what they draw, and the mean that determinization puts in
 * place of an E draw. */
export const primitives: Record<string, { params: string[]; draws: string; mean?: string }> = {
  uniform: {
    params: ["low", "high"],
    draws: "a float uniformly between low and high",
    mean: "(low + high) / 2",
  },
  gauss: { params: ["mean", "variance"], draws: "a Gaussian float", mean: "the parameter mean" },
  gaussian: { params: ["mean", "variance"], draws: "a Gaussian float", mean: "the parameter mean" },
  exponential: { params: ["rate"], draws: "an exponential float", mean: "1 / rate" },
  gamma: { params: ["shape", "rate"], draws: "a gamma-distributed float", mean: "shape / rate" },
  beta: {
    params: ["alpha", "beta"],
    draws: "a beta-distributed float in [0, 1]",
    mean: "alpha / (alpha + beta)",
  },
  bernoulli: { params: ["p"], draws: "1 with probability p, else 0", mean: "p" },
  poisson: { params: ["rate"], draws: "a Poisson count, as a float", mean: "rate" },
  flip: {
    params: ["p"],
    draws: "true with probability p, else false; a bool has no mean, so a flip is always G",
  },
  discrete: {
    params: ["p0", "…", "pn"],
    draws:
      "the index i with probability pi, as a float; the literal weights sum to 1, or a last `*` takes the remainder",
    mean: "Σ i · pi",
  },
  discrete_list: {
    params: ["probabilities"],
    draws: "an index of the list, as a float, with the remainder on the last",
    mean: "Σ i · pi",
  },
  observe: {
    params: ["condition"],
    draws: "nothing: it rejects the run unless the condition holds",
  },
};

export const keywords = new Map<string, string>([
  ["let", "`let x = e in body` binds x to the value of e in body."],
  ["in", "`let x = e in body` binds x to the value of e in body."],
  ["if", "`if c then a else b`"],
  ["then", "`if c then a else b`"],
  ["else", "`if c then a else b`"],
  ["match", "`match e with inl a => … | inr b => …`, or `match xs with [] => … | x :: rest => …`"],
  ["with", "`match e with inl a => … | inr b => …`, or `match xs with [] => … | x :: rest => …`"],
  ["fun", "`fun x => body`, a function of x"],
  ["lambda", "`lambda x => body`, a function of x"],
  ["rec", "`rec f x => body`, a recursive function f of x"],
  ["true", "the bool true"],
  ["false", "the bool false"],
  ["fst", "`fst p`, the first component of a pair"],
  ["snd", "`snd p`, the second component of a pair"],
  ["inl", "`inl e`, the left injection into a sum"],
  ["inr", "`inr e`, the right injection into a sum"],
]);

/** The tokens of `text`, or of as much of it as the lexer takes. */
function tolerantTokens(text: string, end = text.length): Token[] {
  for (const cut of [text.length, end]) {
    try {
      return lex(text.slice(0, cut));
    } catch {}
  }
  return [];
}

/** Lean's rejection of the program, on at least one character: one at the end of the text goes to
 * its last. An empty program waits to be written; it has nothing wrong to point at. */
export function diagnostics(text: string): Diagnostic[] {
  const analysis = analysisOf(text);
  if (analysis.ok || text.trim() === "") return [];
  const at = lines(text);
  const range = (from: number, to: number) => {
    const start = Math.min(from, text.length - 1);
    return at.range({ from: start, to: Math.max(start + 1, Math.min(to, text.length)) });
  };
  return analysis.diagnostics.map((diagnostic) => ({
    range: range(diagnostic.from ?? 0, diagnostic.to ?? 0),
    severity: 1,
    source: "determinize",
    ...(analysis.stage ? { code: analysis.stage } : {}),
    message: diagnostic.message,
  }));
}

/** `text` on one line, at most `max` characters. */
function excerpt(text: string, max = 60) {
  const flat = text.replace(/\s+/g, " ").trim();
  return flat.length > max ? `${flat.slice(0, max - 1)}…` : flat;
}

function signature(name: string) {
  const primitive = primitives[name];
  return primitive && `${name}(${primitive.params.join(", ")})`;
}

const fence = (code: string) => `\`\`\`determinize\n${code}\n\`\`\``;

function wordHover(token: Token) {
  const primitive = primitives[token.text];
  if (primitive) {
    const mean = primitive.mean ? `\n\nIts mean: ${primitive.mean}.` : "";
    return `${fence(signature(token.text) ?? token.text)}\n\nDraws ${primitive.draws}.${mean}`;
  }
  return keywords.get(token.text) ?? null;
}

export function hover(text: string, position: Position): string | null {
  const offset = lines(text).offset(position);
  const token = tolerantTokens(text).find((t) => t.from <= offset && offset < t.to);
  const analysis = analysisOf(text);
  if (analysis.ok && token?.kind !== "symbol") {
    const span = analysis.spans.find((s) => s.from <= offset && offset < s.to);
    if (span) {
      const source = text.slice(span.from, span.to);
      if (span.kind === "distribution") {
        const name = /^[a-z_]+/.exec(source)?.[0] ?? "";
        const primitive = primitives[name];
        const written = /^[a-z_]+\s*\[[EG]\]/.test(source);
        // The call that replaces the draw, as the determinized program prints it.
        const call = source
          .replace(/^gaussian\b/, "gauss")
          .replace(/^([a-z_]+)\s*(\[[EG]\])?/, "mean_$1");
        const mode =
          span.mode === "E"
            ? `Mode E${written ? ", as written" : ""}: determinization replaces this draw by its mean, \`${excerpt(call)}\`${primitive?.mean ? ` (${primitive.mean})` : ""}.${written ? "" : " The output depends on this draw affinely."}`
            : span.mode === "G" || name === "flip"
              ? `Mode G${written ? ", as written" : ""}: the draw stays random, and both programs share it.${written || name === "flip" ? "" : " The output depends on this draw non-affinely."}`
              : "";
        const draws = primitive ? `\n\nDraws ${primitive.draws}.` : "";
        return `${fence(`${excerpt(source)} : ${span.type}`)}\n\n${mode}${draws}`;
      }
      if (span.kind === "identifier") return fence(`${source} : ${span.type}`);
      if (token && keywords.has(token.text))
        return `${fence(`${excerpt(source)} : ${span.type}`)}\n\n${keywords.get(token.text)}`;
      return fence(`${excerpt(source)} : ${span.type}`);
    }
  }
  return token?.kind === "word" ? wordHover(token) : null;
}

const completionKind = { function: 3, variable: 6, keyword: 14 };

/** The names that binders before `offset` introduce: `let x`, `fun x`, `rec f x`, `inl x =>`,
 * `x :: rest =>`. */
function boundNames(tokens: Token[], offset: number) {
  const names = new Set<string>();
  const word = (k: number) => (tokens[k]?.kind === "word" ? tokens[k].text : null);
  for (let k = 0; k < tokens.length && tokens[k].from < offset; k++) {
    const t = tokens[k].text;
    const next = word(k + 1);
    if ((t === "let" || t === "fun" || t === "lambda" || t === "\\") && next) names.add(next);
    if (t === "rec" && next) {
      names.add(next);
      const param = word(k + 2);
      if (param) names.add(param);
    }
    if ((t === "inl" || t === "inr") && next && tokens[k + 2]?.text === "=>") names.add(next);
    if (t === "::" && tokens[k + 2]?.text === "=>") {
      const head = word(k - 1);
      if (head) names.add(head);
      if (next) names.add(next);
    }
  }
  for (const name of [...Object.keys(primitives), ...keywords.keys(), "_"]) names.delete(name);
  return names;
}

export function completion(text: string, position: Position) {
  const offset = lines(text).offset(position);
  const items = [
    ...[...keywords].map(([label, detail]) => ({ label, kind: completionKind.keyword, detail })),
    ...Object.keys(primitives).map((label) => ({
      label,
      kind: completionKind.function,
      detail: signature(label),
      documentation: `Draws ${primitives[label].draws}.`,
    })),
  ];
  const names = [...boundNames(tolerantTokens(text, offset), offset)];
  return [...names.map((label) => ({ label, kind: completionKind.variable })), ...items];
}

/** The primitive whose argument list holds `offset`, and which argument. */
export function signatureHelp(text: string, position: Position) {
  const offset = lines(text).offset(position);
  const tokens = tolerantTokens(text, offset).filter((t) => t.kind !== "end" && t.to <= offset);
  const open: { name: string | null; commas: number }[] = [];
  tokens.forEach((token, k) => {
    if (token.text === "(" && token.kind === "symbol") {
      // `name(` or `name[m](`.
      const before = tokens[k - 1]?.text === "]" ? tokens[k - 4] : tokens[k - 1];
      open.push({ name: before && primitives[before.text] ? before.text : null, commas: 0 });
    } else if (token.text === ")" && token.kind === "symbol") open.pop();
    else if (token.text === "," && open.length > 0) open[open.length - 1].commas += 1;
  });
  const call = open.at(-1);
  if (!call?.name) return null;
  const { params, draws } = primitives[call.name];
  const label = signature(call.name) as string;
  let start = call.name.length + 1;
  const parameters = params.map((param) => {
    const range: [number, number] = [start, start + param.length];
    start += param.length + 2;
    return { label: range };
  });
  return {
    signatures: [{ label, documentation: `Draws ${draws}.`, parameters }],
    activeSignature: 0,
    activeParameter: Math.min(call.commas, params.length - 1),
  };
}

/** A name's binder and the variables that refer to it. */
export interface Binding {
  name: string;
  binder: Span;
  uses: Span[];
}

/** The subexpressions of `expr`, in source order. */
function children(expr: Expr): Expr[] {
  const out: Expr[] = [];
  for (const [key, value] of Object.entries(expr)) {
    if (key === "from" || key === "to") continue;
    for (const item of Array.isArray(value) ? value : [value]) {
      if (item && typeof item === "object") {
        if ("kind" in item) out.push(item as Expr);
        else if ("value" in item && item.value && typeof item.value === "object")
          out.push(item.value as Expr);
      }
    }
  }
  return out.sort((a, b) => a.from - b.from);
}

/** The bindings of a program that Lean's front end accepts. */
export function bindings(text: string): Binding[] {
  const analysis = analysisOf(text);
  if (!analysis.ok) return [];
  const tokens = lex(text);
  const all: Binding[] = [];
  /** The first token at or after `from` with text `t`, and the token after it. */
  const after = (from: number, t: string, skip = 1) => {
    const k = tokens.findIndex((token) => token.from >= from && token.text === t);
    return k < 0 ? null : (tokens[k + skip] ?? null);
  };
  const bind = (name: string, token: Token | null) => {
    if (!token || token.text !== name) return null;
    const binding = { name, binder: { from: token.from, to: token.to }, uses: [] };
    all.push(binding);
    return binding;
  };
  type Scope = ReadonlyMap<string, Binding>;
  const extend = (scope: Scope, ...entries: (Binding | null)[]) => {
    const next = new Map(scope);
    for (const entry of entries) if (entry) next.set(entry.name, entry);
    return next;
  };
  const walk = (expr: Expr, scope: Scope): void => {
    switch (expr.kind) {
      case "Var":
        scope.get(expr.name)?.uses.push({ from: expr.from, to: expr.to });
        return;
      case "Let": {
        walk(expr.value, scope);
        walk(expr.body, extend(scope, bind(expr.name, after(expr.from, "let"))));
        return;
      }
      case "Lam": {
        const keyword = tokens.find(
          (t) => t.from >= expr.from && ["fun", "lambda", "\\"].includes(t.text),
        );
        const token = keyword ? tokens[tokens.indexOf(keyword) + 1] : null;
        walk(expr.body, extend(scope, bind(expr.param, token ?? null)));
        return;
      }
      case "Rec": {
        const name = bind(expr.name, after(expr.from, "rec"));
        const param = bind(expr.param, after(expr.from, "rec", 2));
        walk(expr.body, extend(scope, name, param));
        return;
      }
      case "Case":
        walk(expr.scrutinee, scope);
        walk(expr.left, extend(scope, bind(expr.leftName, after(expr.scrutinee.to, "inl"))));
        walk(expr.right, extend(scope, bind(expr.rightName, after(expr.left.to, "inr"))));
        return;
      case "MatchList": {
        walk(expr.scrutinee, scope);
        walk(expr.nilBranch, scope);
        const head = bind(expr.headName, after(expr.nilBranch.to, "::", -1));
        const tail = bind(expr.tailName, after(expr.nilBranch.to, "::"));
        walk(expr.consBranch, extend(scope, head, tail));
        return;
      }
      default:
        for (const child of children(expr)) walk(child, scope);
    }
  };
  walk(analysis.ast, new Map());
  return all.filter((binding) => binding.name !== "_");
}

/** The binding whose binder or one of whose uses holds `position`. */
export function bindingAt(text: string, position: Position) {
  const offset = lines(text).offset(position);
  const inside = (span: Span) => span.from <= offset && offset <= span.to;
  return bindings(text).find((b) => inside(b.binder) || b.uses.some(inside)) ?? null;
}

/** The kinds of sample sites: the draws that have a mode. */
const siteKinds = new Set([
  "Uniform",
  "Gauss",
  "Exponential",
  "Gamma",
  "Beta",
  "Flip",
  "Bernoulli",
  "Poisson",
  "Discrete",
  "DiscreteWeights",
  "DiscreteList",
]);

/** `expr` and its subexpressions, in source order. */
function* nodes(expr: Expr): Generator<Expr> {
  yield expr;
  for (const child of children(expr)) yield* nodes(child);
}

/**
 * The modes that inference gives the draws whose modes the program doesn't write: one hint,
 * `[E]` or `[G]`, right after each such draw's name, where the annotated program writes it. It
 * says on hover what the name does.
 * None for a program that Lean's front end rejects, whose diagnostics say why.
 */
export function inlayHints(text: string, range?: Range) {
  const analysis = analysisOf(text);
  if (!analysis.ok) return [];
  const at = lines(text);
  const span = (e: Span) => `${e.from}:${e.to}`;
  const inferred = new Map<string, string>();
  for (const node of nodes(analysis.annotated)) {
    if (siteKinds.has(node.kind) && "mode" in node && node.mode)
      inferred.set(span(node), node.mode);
  }
  const from = range ? at.offset(range.start) : 0;
  const to = range ? at.offset(range.end) : text.length;
  const hints = [];
  for (const node of nodes(analysis.ast)) {
    if (!siteKinds.has(node.kind) || !("mode" in node) || node.mode !== null) continue;
    const mode = inferred.get(span(node));
    // The name, past any parentheses that the node's span takes in.
    const name = /[a-z_]+/.exec(text.slice(node.from, node.to));
    if (!mode || !name) continue;
    const offset = node.from + name.index + name[0].length;
    if (offset < from || offset > to) continue;
    const value = hover(text, at.position(offset - 1));
    hints.push({
      position: at.position(offset),
      label: `[${mode}]`,
      ...(value ? { tooltip: { kind: "markdown", value } } : {}),
      paddingLeft: false,
      paddingRight: false,
    });
  }
  return hints;
}
