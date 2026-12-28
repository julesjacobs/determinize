// The exact values below the estimates: each program's finite model with its mean, variance and
// probability of returning as fractions over their decimals; or why the program has none, in the
// cells that its values would take. The models are those of Lean's additive mode, the CLI's
// default. The rows keep their heights whatever exploration finds, so that nothing moves when it
// ends.
import type { ReadonlySignal } from "@preact/signals-core";
import { effect } from "@preact/signals-core";
import type { Exact } from "../core/exact.ts";
import { formatStat, minus } from "../core/format.ts";
import type { ExactColumn, ExactPane } from "../core/panes.ts";
import { escapeHtml } from "./html.ts";
import type { Store } from "./store.ts";
import { hasChain } from "./store.ts";

/** The fraction longer than which a value is set smaller. */
const longFraction = 10;

/** A value's cell: its fraction over its decimal, or a probability of returning over its
 * percentage, or over the probability of rejection where there is one; an integer has no second
 * line. Empty while exploration runs, a dash where the program never returns. */
function valueCell(value: Exact | null | undefined, rejected?: Exact) {
  if (value === undefined) return '<td class="exact-cell"></td>';
  if (value === null) return '<td class="exact-cell"><span class="frac">–</span></td>';
  const { fraction, value: number } = value;
  // A long fraction is set smaller, and where even that is cut short, its title has it whole.
  const long = fraction.length > longFraction ? ` long" title="${escapeHtml(fraction)}` : "";
  const below =
    rejected && rejected.fraction !== "0"
      ? `${minus(rejected.fraction)} rejected`
      : !fraction.includes("/")
        ? "\u00a0"
        : rejected
          ? `${Number((100 * number).toFixed(2))} %`
          : formatStat(number);
  return `<td class="exact-cell"><span class="frac${long}">${escapeHtml(minus(fraction))}</span> <span class="dec sub">${escapeHtml(below)}</span></td>`;
}

/** Both programs' cells of the three value rows. */
function cellsOf(programs: ExactColumn[]) {
  const why = (text: string, span: number) =>
    `<td class="exact-why" rowspan="3"${span > 1 ? ` colspan="${span}"` : ""}><p class="sub">${escapeHtml(text)}</p></td>`;
  return programs.map(({ values, reason }, i) => {
    if (values) {
      return [
        valueCell(values.mean),
        valueCell(values.variance),
        valueCell(values.returned, values.rejected),
      ];
    }
    if (reason === null) return [undefined, undefined, undefined].map((value) => valueCell(value));
    // Both programs without a model for the same reason say it once.
    if (reason === programs[1 - i].reason) return i === 0 ? [why(reason, 2), "", ""] : ["", "", ""];
    return [why(reason, 1), "", ""];
  });
}

export function exactPane(host: HTMLElement, data: ReadonlySignal<ExactPane>, store: Store) {
  const $ = <E extends Element>(id: string) => host.querySelector(`#${id}`) as E;
  const table = $<HTMLElement>("exact");
  const rows = ["exact-mean", "exact-variance", "exact-returned"].map((id) => $<HTMLElement>(id));
  // The rows' headers link their Lean definitions; where neither program has values, they are
  // plain and muted, so that the rows read as the one statement beside them.
  const headers = rows.map((row) => row.querySelector("th") as HTMLElement);
  const linked = headers.map((header) => header.innerHTML);
  const models = [$<HTMLElement>("model-source"), $<HTMLElement>("model-det")];

  // The button that shows the chains, wherever a program has one.
  const toggle = $<HTMLButtonElement>("chains-toggle");
  effect(() => {
    const open = store.chainsOpen.value;
    const available = store.chainsAvailable.value;
    toggle.classList.toggle("absent", !available);
    toggle.setAttribute("aria-expanded", String(open && available));
    toggle.textContent = open ? "Hide the Markov chains" : "Show the Markov chains";
  });
  toggle.addEventListener("click", () => {
    store.revealChains.value = !store.chainsOpen.peek();
    store.chainsOpen.value = !store.chainsOpen.peek();
  });

  effect(() => {
    if (store.runs.exact.value === "idle") table.removeAttribute("aria-busy");
    else table.setAttribute("aria-busy", "true");
  });

  effect(() => {
    const exact = data.value;
    table.hidden = exact === null;
    if (!exact) return;
    const programs = [exact.source, exact.determinized];
    const cells = cellsOf(programs);
    const without = programs.every(({ reason }) => reason !== null);
    for (const [i, model] of models.entries()) {
      model.textContent = programs[i].model;
      model.classList.toggle("none", !hasChain(programs[i]));
    }
    for (const [i, row] of rows.entries()) {
      for (const cell of row.querySelectorAll("td")) cell.remove();
      row.insertAdjacentHTML("beforeend", cells[0][i] + cells[1][i]);
      if (without) headers[i].textContent = headers[i].textContent?.trim() ?? "";
      else headers[i].innerHTML = linked[i];
      headers[i].classList.toggle("none", without);
    }
  });
}
