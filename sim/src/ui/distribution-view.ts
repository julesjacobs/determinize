// The distributions band: both programs run many times, from each edit and each seed on, and what
// they return is compared, the runs so far as they arrive. The output distributions come first, a
// histogram of each program under its column of the step table, on one axis and one scale, with
// their means and variances; where a G draw qualifies, a switch shows each run's output against that
// draw instead, where the determinized runs lie on the curve of the source's mean given the draw.
// Here are the band's controls, the pane of the charts and the histograms' table;
// ui/statistics-view.ts has the statistics beside them.
import type { ReadonlySignal } from "@preact/signals-core";
import { computed, effect } from "@preact/signals-core";
import { cliStat, formatStat, thin } from "../core/format.ts";
import type { Bins, BinsTable, Compared, Distributions, GSite } from "../core/panes.ts";
import { samplingBudgetMs } from "../core/panes.ts";
import type { Stats, Summary } from "../core/statistics.ts";
import type { PlotFrame, PlotPoint } from "./charts.ts";
import {
  cutHeight,
  drawCloud,
  histogramChart,
  niceAxis,
  outputAxis,
  plotAxes,
  plotX,
  plotY,
  widened,
} from "./charts.ts";
import { escapeHtml } from "./html.ts";
import type { Store } from "./store.ts";

type Numbers = Extract<Distributions, { kind: "numbers" }>;

/** What the second program is called: the determinized one, or a counterexample. */
export function rightName(compared: Pick<Compared, "counterexample">) {
  return compared.counterexample ? "Counterexample" : "Determinized";
}

/** The runs of a program that returned. */
export function returnedOf({ runs, rejected, failed }: Summary) {
  return runs - rejected - failed;
}

/** What a histogram leaves out: the runs that observe rejected and the runs that failed. */
function notShown(summary: Summary) {
  const left = [
    ...(summary.rejected > 0 ? [`${thin(summary.rejected)} were rejected by observe`] : []),
    ...(summary.failed > 0 ? [`${thin(summary.failed)} failed`] : []),
  ];
  if (left.length === 0) return "";
  return `<p class="hist-note">Shows the ${thin(returnedOf(summary))} of ${thin(summary.runs)} runs that returned; ${left.join(" and ")}.</p>`;
}

/** The band's controls: the number of runs, Resample, the progress of sampling with Stop, or where
 * it stopped with Continue, and the switch between the charts. */
export function mountDistributionControls(band: HTMLElement, store: Store) {
  const $ = <E extends Element>(id: string) => band.querySelector(`#${id}`) as E;
  const runs = $<HTMLSelectElement>("runs");
  const resample = $<HTMLButtonElement>("resample");
  const action = $<HTMLButtonElement>("sampling-action");
  const progress = $<HTMLElement>("progress");
  const viewSwitch = $<HTMLElement>("view-switch");
  const sitePicker = $<HTMLElement>("site-picker");
  const plotSite = $<HTMLSelectElement>("plot-site");
  const shown = store.panes.distributions;

  effect(() => {
    const count = store.sampleCount.value;
    if (![...runs.options].some((option) => option.value === String(count))) {
      runs.add(new Option(thin(count), String(count)));
    }
    runs.value = String(count);
  });
  runs.addEventListener("change", () => {
    store.sampleCount.value = Number(runs.value);
  });
  resample.addEventListener("click", () => store.resample());
  action.addEventListener("click", () => (store.sampling.peek() ? store.stop() : store.resume()));
  effect(() => {
    const now = store.progress.value;
    const sampling = store.sampling.value && shown.value?.kind !== "none";
    resample.disabled = now === null;
    if (sampling) band.setAttribute("aria-busy", "true");
    else band.removeAttribute("aria-busy");
    const paused = !sampling && (now?.state === "budget" || now?.state === "stopped");
    progress.classList.toggle("idle", !sampling && !paused);
    action.textContent = paused ? "Continue" : "Stop";
    const target = store.sampleCount.value;
    const done = now?.runs ?? 0;
    const text = `${thin(done)} of ${thin(target)} runs`;
    $<HTMLElement>("progress-text").textContent = sampling
      ? `Sampling: ${text}`
      : paused
        ? now.state === "budget"
          ? `Stopped after ${samplingBudgetMs / 1000} s at ${text}.`
          : `Stopped at ${text}.`
        : // Idle, the line says nothing that the run count doesn't, and keeps its height.
          "\u00a0";
    const bar = $<HTMLProgressElement>("progress-bar");
    bar.max = Math.max(target, 1);
    bar.value = Math.min(done, target);
  });

  // The switch between the charts, where a G draw qualifies.
  const radios = [...viewSwitch.querySelectorAll<HTMLInputElement>("input")];
  for (const radio of radios) {
    radio.addEventListener("change", () => {
      if (radio.checked) store.view.value = radio.value === "against" ? "against" : "outputs";
    });
  }
  plotSite.addEventListener("change", () => {
    store.plotSite.value = Number(plotSite.value);
  });
  /** The sites as last written, so that a new batch of runs rewrites nothing. */
  let written = "";
  effect(() => {
    const numbers = shown.value?.kind === "numbers" ? shown.value : null;
    const all = numbers?.sites ?? [];
    const site = numbers?.site ?? null;
    const against = site !== null && store.view.value === "against";
    viewSwitch.hidden = site === null;
    for (const radio of radios) radio.checked = (radio.value === "against") === against;
    const name = all.find((entry) => entry.site === site)?.name;
    $<HTMLElement>("against-label").textContent = name
      ? `Against ${name}, the G draw`
      : "Against a G draw";
    sitePicker.hidden = all.length < 2 || !against;
    const text = JSON.stringify([all, site]);
    if (text === written) return;
    written = text;
    plotSite.replaceChildren(
      ...all.map(({ site: index, name, line }) => {
        const label = `${name ?? "a draw"}${line ? ` on line ${line}` : ""}`;
        return new Option(label, String(index), false, index === site);
      }),
    );
  });
}

/** The pane of the charts, or of the first values of programs whose output isn't a number, or why
 * no program runs. */
export function distributionPane(
  host: HTMLElement,
  data: ReadonlySignal<Distributions>,
  store: Store,
) {
  const $ = <E extends Element>(id: string) => host.querySelector(`#${id}`) as E;
  const empty = $<HTMLElement>("dist-empty");
  const charts = $<HTMLElement>("charts");
  const histSource = $<HTMLElement>("hist-source");
  const histDet = $<HTMLElement>("hist-det");
  const chartBody = $<HTMLElement>("chart-body");
  const caption = $<HTMLElement>("chart-caption");
  const listOut = $<HTMLElement>("list-out");

  const against = computed(() => plotShown(data.value));

  // What the pane shows, redrawn at most once a frame while batches arrive.
  let frame = 0;
  const redraw = () => {
    cancelAnimationFrame(frame);
    frame = requestAnimationFrame(render);
  };
  effect(() => {
    data.value;
    redraw();
  });
  // A chart is redrawn when its width changes, not when the pane grows taller.
  const widths = new Map<Element, number>();
  const resized = new ResizeObserver((entries) => {
    let changed = false;
    for (const { target } of entries) {
      if (widths.get(target) === target.clientWidth) continue;
      widths.set(target, target.clientWidth);
      changed = true;
    }
    if (changed) redraw();
  });
  for (const slot of [histSource, chartBody]) resized.observe(slot);
  // The canvas takes the theme's colours when it is drawn.
  new MutationObserver(redraw).observe(document.documentElement, {
    attributes: true,
    attributeFilter: ["data-theme"],
  });
  window.matchMedia("(prefers-color-scheme: dark)").addEventListener("change", redraw);

  function render() {
    const shown = data.peek();
    empty.hidden = shown.kind !== "none";
    listOut.hidden = shown.kind !== "values";
    charts.hidden = shown.kind !== "numbers";
    if (shown.kind === "none") {
      empty.textContent = shown.why;
      return;
    }
    if (shown.kind === "values") {
      renderList(shown);
      return;
    }
    const plot = against.peek();
    histSource.hidden = histDet.hidden = plot;
    chartBody.hidden = !plot;
    if (plot) renderPlot(shown, Math.min(900, chartBody.clientWidth || 640));
    else renderOutputs(shown);
    // The widths drawn at, so that showing a chart doesn't draw it again.
    for (const slot of [histSource, chartBody]) widths.set(slot, slot.clientWidth);
  }

  function renderList({ type, compared }: Extract<Distributions, { kind: "values" }>) {
    $<HTMLElement>("list-right").textContent = rightName(compared);
    const output = type === null ? "no number" : `type <code>${escapeHtml(type)}</code>`;
    $<HTMLElement>("list-lead").innerHTML =
      `The output has ${output}, not a number, so there is no histogram. The first value that each program returned:`;
    for (const key of ["source", "determinized"] as const) {
      const { summary } = compared[key];
      const first = summary.firstValue
        ? `<code class="block">${escapeHtml(summary.firstValue)}</code>`
        : "No run returned a value.";
      $<HTMLElement>(key === "source" ? "list-source" : "list-det").innerHTML =
        `${first}<span class="sub">${thin(returnedOf(summary))} of ${thin(summary.runs)} runs returned.</span>`;
    }
  }

  function renderOutputs({ outputs, compared }: Numbers) {
    if (!outputs.axis) {
      const { any } = outputs as { any: boolean };
      histSource.innerHTML = any
        ? '<p class="band-empty">The returned numbers span more than a float can hold, so they have no histogram.</p>'
        : '<p class="band-empty">No run returned a number.</p>';
      histDet.innerHTML = "";
      caption.textContent = "";
      return;
    }
    const { axis, source, determinized } = outputs;
    const right = rightName(compared);
    const yMax = cutHeight(source.counts, determinized.counts);
    const variance = (stat: Stats) => `variance ${cliStat(stat.variance, stat.n)}`;
    const sideBySide = histSource.offsetTop === histDet.offsetTop;
    const programs = [
      [histSource, source, "source", "Source", compared.source],
      [histDet, determinized, "det", right, compared.determinized],
    ] as const;
    for (const [slot, bins, kind, label, { stats, summary }] of programs) {
      slot.innerHTML =
        histogramChart({
          hist: { ...axis, ...bins },
          kind,
          label,
          note: variance(stats),
          mean: stats.n > 0 ? stats.mean : null,
          meanLabel: formatStat(stats.mean),
          ticks: axis.ticks,
          yMax,
          width: Math.min(900, slot.clientWidth || 320),
          tall: sideBySide,
          id: `outputs-${kind}`,
          title: `Histogram of the values that the ${kind === "source" ? "source" : `${right.toLowerCase()} program`} returned, on the axis and scale of both programs' histograms.`,
        }) + notShown(summary);
    }
    const cut = [...source.counts, ...determinized.counts].some((count) => count > yMax);
    const outside = (bins: Bins, name: string) => {
      const count = bins.below + bins.above;
      if (count === 0) return "";
      return count === 1
        ? ` 1 run of the ${name} lies outside the axis.`
        : ` ${thin(count)} runs of the ${name} lie outside the axis.`;
    };
    caption.textContent =
      `Runs per bin of width ${formatStat(axis.binWidth).replace(/0+$/, "").replace(/\.$/, "")}, on one axis and one scale; the dashed lines mark the means.` +
      (cut ? " A cut bar is labelled with its count." : "") +
      outside(source, "source") +
      outside(determinized, compared.counterexample ? "counterexample" : "determinized program");
  }

  /** The plotted runs, for hovering and clicking. */
  let plotted: { frame: PlotFrame; points: PlotPoint[]; canvas: HTMLCanvasElement } | null = null;

  function renderPlot({ plot, site, sites, compared }: Numbers, width: number) {
    if (!plot) return;
    const points: PlotPoint[] = Array.from(plot.run, (run, i) => ({
      run,
      x: plot.x[i],
      source: plot.source[i],
      determinized: plot.determinized[i],
    }));
    const xs = points.map((point) => point.x);
    const outputs = points.flatMap((point) => [point.source, point.determinized]);
    const yAxis = outputAxis(outputs, []);
    if (!yAxis || xs.length === 0) return;
    const [lo, hi] = widened(Math.min(...xs), Math.max(...xs));
    const xAxis = niceAxis(lo, hi, 3);
    const xRange: [number, number] = [xAxis.lo, xAxis.hi];
    const height = Math.round(Math.min(380, Math.max(280, width * 0.5)));
    const plotFrame: PlotFrame = {
      width,
      height,
      padL: 34,
      padR: 12,
      padT: 24,
      padB: 40,
      xRange,
      yRange: [yAxis.lo, yAxis.hi],
    };
    const { name, line } = sites.find((entry) => entry.site === site) ?? ({} as Partial<GSite>);
    const xLabel = `${name ?? "the G draw"}${name ? ", the G draw" : ""}${line ? ` on line ${line}` : ""}`;
    const { mean, n } = compared.determinized.stats;
    chartBody.innerHTML = `<div class="plot">${plotAxes(plotFrame, {
      xTicks: xAxis.ticks,
      yTicks: yAxis.ticks,
      xLabel: escapeHtml(xLabel),
      yLabel: "output",
      mean:
        n > 0 && Number.isFinite(mean)
          ? {
              value: mean,
              label: `mean ${formatStat(mean)} (source ${formatStat(compared.source.stats.mean)})`,
            }
          : null,
      id: "against",
      title: `Each run's output against ${escapeHtml(name ?? "the G draw")}: open circles for the source, filled points for the determinized program.`,
    })}<canvas aria-hidden="true"></canvas></div><p class="plot-readout" id="plot-readout"></p>`;
    const canvas = chartBody.querySelector("canvas") as HTMLCanvasElement;
    canvas.style.width = `${width}px`;
    canvas.style.height = `${height}px`;
    drawCloud(canvas, plotFrame, points, null);
    plotted = { frame: plotFrame, points, canvas };
    const { runs } = compared.source.summary;
    const shown =
      points.length < runs ? `${thin(points.length)} of ${thin(runs)}` : thin(points.length);
    caption.innerHTML = `<span class="key key-source" aria-hidden="true"></span>Source runs <span class="key key-det" aria-hidden="true"></span>Determinized runs, ${shown} shown. For each value of ${escapeHtml(name ?? "the draw")}, the determinized program returns the source's average output at that value, so its runs lie on one curve; the spread of the source's runs around it is the variance that determinization removes. The dashed line marks the mean. Click a run to step through it.`;
  }

  function nearest(event: MouseEvent) {
    if (!plotted) return null;
    const box = plotted.canvas.getBoundingClientRect();
    const x = event.clientX - box.left;
    const y = event.clientY - box.top;
    let best: PlotPoint | null = null;
    let distance = 64;
    for (const point of plotted.points) {
      const px = plotX(plotted.frame, point.x);
      for (const value of [point.source, point.determinized]) {
        const d = (px - x) ** 2 + (plotY(plotted.frame, value) - y) ** 2;
        if (d < distance) {
          distance = d;
          best = point;
        }
      }
    }
    return best;
  }
  chartBody.addEventListener("pointermove", (event) => {
    if (!plotted || !(event.target instanceof HTMLCanvasElement)) return;
    const point = nearest(event);
    drawCloud(plotted.canvas, plotted.frame, plotted.points, point);
    plotted.canvas.style.cursor = point ? "pointer" : "";
    const readout = chartBody.querySelector("#plot-readout");
    if (readout) {
      readout.textContent = point
        ? `Run ${point.run}: draw ${formatStat(point.x)}; source ${formatStat(point.source)}, determinized ${formatStat(point.determinized)}.`
        : "";
    }
  });
  chartBody.addEventListener("pointerleave", () => {
    if (plotted) drawCloud(plotted.canvas, plotted.frame, plotted.points, null);
  });
  chartBody.addEventListener("click", (event) => {
    if (!(event.target instanceof HTMLCanvasElement)) return;
    const point = nearest(event);
    if (point) store.pickRun(point.run);
  });
}

/** Whether the charts' pane shows the plot of the runs against a G draw. */
export function plotShown(shown: Distributions | undefined) {
  return shown?.kind === "numbers" && shown.plot !== null;
}

/** The histograms' counts as a table, written while the disclosure around the pane is open. */
export function binsPane(host: HTMLElement, data: ReadonlySignal<BinsTable>, _store: Store) {
  const table = host.querySelector("#bins-table") as HTMLElement;
  const details = host.closest("details");
  const render = () => {
    const bins = data.peek();
    if (!bins || !details?.open) return;
    const { axis, source, determinized } = bins;
    const rows = source.map((count, i) => {
      const from = axis.lo + i * axis.binWidth;
      return `<tr><th scope="row">${formatStat(from)} to ${formatStat(from + axis.binWidth)}</th><td>${thin(count)}</td><td>${thin(determinized[i])}</td></tr>`;
    });
    table.innerHTML = `<table class="stats bins"><thead><tr><th scope="col">Returned value</th><th scope="col">Source</th><th scope="col">${rightName(bins)}</th></tr></thead><tbody>${rows.join("")}</tbody></table>`;
  };
  details?.addEventListener("toggle", render);
  effect(() => {
    data.value;
    render();
  });
}
