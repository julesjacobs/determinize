// The runs' outputs as an SVG image: one histogram per program on one axis and one scale, a dashed
// line at each mean, in the page's colours; and what it shows as text, for who doesn't see it.
import { formatNumber, thin } from "../core/format.ts";

export interface Series {
  label: string;
  values: Float64Array;
  mean: number;
  variance: number;
}

// Narrow, so that the text stays legible where a phone scales the image down.
const width = 480;
const left = 12;
const right = 12;
const label = 18;
const panel = 64;
const gap = 14;
const axis = 30;

/** 1, 2 or 5 times a power of ten, at least `x`. */
function nice(x: number) {
  const power = 10 ** Math.floor(Math.log10(x));
  return ([1, 2, 5, 10].find((m) => m * power >= x) ?? 10) * power;
}

function quantile(sorted: Float64Array, q: number) {
  return sorted[Math.min(sorted.length - 1, Math.floor(q * sorted.length))];
}

export interface Drawn {
  svg: string;
  /** What the drawing shows, in lines: each program's mean and variance, and the runs in each bin
   * that has any. */
  text: string;
  /** The runs that the axis leaves out. */
  outside: number;
}

/** The histograms of `series`, or null when no run returned a number. */
export function histogramSvg(series: Series[]): Drawn | null {
  const finite = (values: Float64Array) => values.filter(Number.isFinite);
  const all = Float64Array.from(series.flatMap((s) => [...finite(s.values)])).sort();
  if (all.length === 0) return null;
  // The axis leaves out at most the 0.1 % of runs at either end, and only where they lie far out.
  let low = quantile(all, 0.001);
  let high = quantile(all, 0.999);
  const spread = high - low;
  if (all[0] >= low - spread / 2) low = all[0];
  if (all[all.length - 1] <= high + spread / 2) high = all[all.length - 1];
  if (high - low < 1e-9) {
    low -= 0.5;
    high += 0.5;
  }
  const bin = nice((high - low) / 40);
  low = Math.floor(low / bin) * bin;
  high = Math.ceil(high / bin) * bin + (Number.isInteger(all[0]) ? bin : 0);
  const bins = Math.max(1, Math.round((high - low) / bin));
  let outside = 0;
  const counts = series.map((s) => {
    const count = new Array<number>(bins).fill(0);
    for (const x of finite(s.values)) {
      const k = Math.floor((x - low) / bin + 1e-9);
      if (k >= 0 && k < bins) count[k] += 1;
      else outside += 1;
    }
    return count;
  });
  const most = Math.max(1, ...counts.flat());
  const plot = width - left - right;
  const x = (value: number) => left + ((value - low) / (high - low)) * plot;
  const block = label + panel + gap;
  const height = series.length * block + axis;
  const parts: string[] = [];
  series.forEach((s, i) => {
    const top = i * block + label;
    const bottom = top + panel;
    parts.push(
      `<text x="${left}" y="${top - 5}"><tspan class="label">${s.label}</tspan><tspan class="muted" dx="10">mean ${formatNumber(s.mean)}, variance ${formatNumber(s.variance)}</tspan></text>`,
      `<line class="axis" x1="${left}" x2="${width - right}" y1="${bottom}" y2="${bottom}"/>`,
    );
    counts[i].forEach((count, k) => {
      if (count === 0) return;
      const h = (count / most) * (panel - 4);
      const x0 = x(low + k * bin);
      const w = Math.max(1, x(low + (k + 1) * bin) - x0 - 1);
      parts.push(
        `<rect class="bar bar-${i}" x="${x0.toFixed(1)}" y="${(bottom - h).toFixed(1)}" width="${w.toFixed(1)}" height="${h.toFixed(1)}"/>`,
      );
    });
    if (Number.isFinite(s.mean) && s.mean >= low && s.mean <= high) {
      const m = x(s.mean).toFixed(1);
      parts.push(`<line class="mean" x1="${m}" x2="${m}" y1="${top}" y2="${bottom}"/>`);
    }
  });
  const tick = nice((high - low) / 6);
  const baseline = series.length * block;
  for (let t = Math.ceil(low / tick) * tick; t <= high + 1e-9; t += tick) {
    const tx = x(t).toFixed(1);
    parts.push(
      `<line class="axis" x1="${tx}" x2="${tx}" y1="${baseline - gap / 2}" y2="${baseline - gap / 2 + 4}"/>`,
      `<text class="muted" text-anchor="middle" x="${tx}" y="${baseline + 12}">${formatNumber(Number(t.toPrecision(12)))}</text>`,
    );
  }
  // The page's colours, which the host puts in for each var(--pg-…); the fallbacks are its
  // default light theme's, for a viewer that has none.
  const style = [
    "text{font:12px var(--pg-font, system-ui, sans-serif)}",
    ".ground{fill:var(--pg-bg, #ffffff)}",
    ".label{fill:var(--pg-fg, #1f2328);font-weight:600}.muted{fill:var(--pg-muted, #59636e)}",
    ".axis{stroke:var(--pg-border, #d1d9e0)}",
    ".bar-0{fill:var(--pg-muted, #59636e);fill-opacity:0.7}.bar-1{fill:var(--pg-accent, #0969da)}",
    ".mean{stroke:var(--pg-fg, #1f2328);stroke-dasharray:4 3}",
  ].join("");
  const title = `Histograms of what the runs return: ${series.map((s) => s.label).join(" and ")}`;
  const svg = `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ${width} ${height}" width="${width}" height="${height}" role="img"><title>${title}</title><style>${style}</style><rect class="ground" width="100%" height="100%"/>${parts.join("")}</svg>`;
  const edge = (k: number) => formatNumber(Number((low + k * bin).toPrecision(12)));
  const text = [
    ...series.map(
      (s) => `${s.label}: mean ${formatNumber(s.mean)}, variance ${formatNumber(s.variance)}`,
    ),
    `Runs from each value up to the next, ${series.map((s) => s.label).join(" and ")}:`,
    ...Array.from({ length: bins }, (_, k) => counts.map((count) => count[k]))
      .map((runs, k) => ({
        runs,
        line: `${edge(k)} to ${edge(k + 1)}: ${runs.map(thin).join(" and ")}`,
      }))
      .filter(({ runs }) => runs.some((count) => count > 0))
      .map(({ line }) => line),
  ].join("\n");
  return { svg, text, outside };
}
