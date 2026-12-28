// Beside the charts: the statistics of the returned runs as Lean's CLI computes them, each linked to
// the Lean definition it estimates; and what determinization does to them: the variance-reduction
// factor, the first run that failed, and the sample sites that are left.
import type { ReadonlySignal } from "@preact/signals-core";
import { effect } from "@preact/signals-core";
import { cliStat, formatStat, thin } from "../core/format.ts";
import type { Compared } from "../core/panes.ts";
import type { Summary } from "../core/statistics.ts";
import { varianceRatio } from "../core/statistics.ts";
import { compareMeans } from "../core/verdict.ts";
import { returnedOf, rightName } from "./distribution-view.ts";
import { escapeHtml } from "./html.ts";
import type { Store } from "./store.ts";

function returnedText(summary: Summary) {
  const notes = [
    ...(summary.rejected > 0 ? [`${thin(summary.rejected)} rejected by observe`] : []),
    ...(summary.failed > 0 ? [`${thin(summary.failed)} failed`] : []),
  ];
  return `${thin(returnedOf(summary))} of ${thin(summary.runs)}${notes.map((note) => `<br><span class="sub">${note}</span>`).join("")}`;
}

export function estimatesPane(
  host: HTMLElement,
  data: ReadonlySignal<Compared | null>,
  _store: Store,
) {
  const $ = (id: string) => host.querySelector(`#${id}`) as HTMLElement;
  effect(() => {
    const compared = data.value;
    $("stats").hidden = compared === null;
    if (!compared) return;
    $("stats-right").textContent = rightName(compared);
    for (const [key, { stats, summary }] of [
      ["source", compared.source],
      ["det", compared.determinized],
    ] as const) {
      $(`mean-${key}`).textContent = cliStat(stats.mean, stats.n);
      $(`ci-${key}`).textContent =
        stats.n > 1 && Number.isFinite(stats.standardError)
          ? formatStat(1.96 * stats.standardError)
          : "–";
      $(`variance-${key}`).textContent = cliStat(stats.variance, stats.n);
      $(`returned-${key}`).innerHTML = returnedText(summary);
    }
    // The share of runs that return estimates returnProbability only for a float program.
    $("returned-link").hidden = !compared.float;
    $("returned-plain").hidden = compared.float;
  });
}

export function reductionPane(
  host: HTMLElement,
  data: ReadonlySignal<Compared | null>,
  _store: Store,
) {
  const $ = (id: string) => host.querySelector(`#${id}`) as HTMLElement;
  const failure = $("first-failure");
  const factor = $("factor");

  function renderFailure({ counterexample, failing, source, determinized }: Compared) {
    const failures = [
      ["the source", source.summary.firstFailure],
      [
        counterexample ? "the counterexample" : "the determinized program",
        determinized.summary.firstFailure,
      ],
    ].filter((entry): entry is [string, string] => entry[1] !== null);
    failure.hidden = failures.length === 0;
    // In the warning's crimson where a premise fails; else, as for a run that failed at an
    // inexact 0, in the muted rule of a note. The check's witness, with the run, Lean's message
    // and the seed, is in the verdict.
    failure.classList.toggle("alert", failing);
    failure.classList.toggle("note", !failing);
    const { firstDomainFailure, firstZeroFailure } = source.summary;
    const zeroFirst = (message: string) =>
      !firstDomainFailure && firstZeroFailure?.message === message;
    const first = failures.map(([where, message]) => {
      const lead =
        where === "the source" && zeroFirst(message)
          ? "First run to fail in floating point"
          : "First failure";
      return `<p><strong>${lead}</strong> in ${where}: ${escapeHtml(message)}</p>`;
    });
    failure.innerHTML = `${first.join("")}<p>The statistics are over the runs that returned.</p>`;
  }

  function renderFactor({ counterexample, failing, source, determinized }: Compared) {
    const { firstZeroFailure, zeroFailed } = source.summary;
    // Where the theorems don't cover the program, or may not cover its runs as a run failed at
    // exactly 0, the means are compared instead.
    if (failing || firstZeroFailure) {
      const means = compareMeans(source.stats, determinized.stats, formatStat);
      factor.hidden = means === null;
      const left = zeroFailed > 0 && !counterexample;
      factor.innerHTML =
        escapeHtml(means ?? "") +
        (left
          ? ` <span class="sub factor-note">${thin(zeroFailed)} of the source's runs failed in floating point and are left out, so its returned runs aren't comparable with the determinized program's.</span>`
          : "");
      return;
    }
    factor.hidden = false;
    const ratio = varianceRatio(source.stats, determinized.stats);
    factor.innerHTML = Number.isFinite(ratio.value)
      ? `Variance-reduction factor <strong>${escapeHtml(ratio.value.toFixed(2))}</strong>`
      : ratio.value === Number.POSITIVE_INFINITY
        ? `Variance-reduction factor <strong>∞</strong><span class="sub factor-note">${escapeHtml(ratio.explanation)}</span>`
        : `<span class="factor-note">${escapeHtml(ratio.explanation)}</span>`;
  }

  effect(() => {
    const compared = data.value;
    $("reduction").hidden = compared === null;
    if (!compared) return;
    renderFailure(compared);
    renderFactor(compared);
    const target = compared.counterexample ? "in the counterexample" : "determinized";
    $("sites-text").innerHTML =
      `${escapeHtml(compared.sites.source)}<span class="vh"> in the source,</span> <span aria-hidden="true">→</span> ${escapeHtml(compared.sites.determinized)}<span class="vh"> ${target}</span>`;
  });
}
