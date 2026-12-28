// The simulator's check of the theorems' premises (core/verdict.ts), below the determinized program:
// a warning that lists the premises found failing, or a note on those it couldn't confirm.
import type { ReadonlySignal } from "@preact/signals-core";
import { effect } from "@preact/signals-core";
import type { CheckPane } from "../core/panes.ts";
import type { PremiseStatus, Verdict } from "../core/verdict.ts";
import type { Store } from "./store.ts";

const keys = ["type", "safe", "returns"] as const;
type Key = (typeof keys)[number];

const leads = {
  counterexample: "This is the counterexample",
  fails: "The simulator's check:",
  open: "The simulator's check couldn't confirm a premise:",
};

/** The premises of `verdict` with one of `wanted`. */
export function premisesWith(verdict: Verdict, ...wanted: PremiseStatus[]) {
  return keys.filter((key) => wanted.includes(verdict[key].status));
}

export function checkPane(host: HTMLElement, data: ReadonlySignal<CheckPane>, _store: Store) {
  const $ = (selector: string) => host.querySelector(selector) as HTMLElement;
  const box = $("#verdict");
  const lead = $("#verdict-lead");
  const items: Record<Key, HTMLElement> = {
    type: $("#premise-type"),
    safe: $("#premise-safe"),
    returns: $("#premise-returns"),
  };
  // The page's line breaks after each finding and between the premises would show as spaces.
  const blank = (node: Node | null) =>
    node?.nodeType === Node.TEXT_NODE && !node.textContent?.trim();
  for (const item of Object.values(items)) {
    while (blank(item.lastChild)) item.lastChild?.remove();
    while (blank(item.nextSibling)) item.nextSibling?.remove();
  }

  // A visually hidden status line says which premises the check finds failing or open whenever
  // that changes, and only then.
  let announced = "";
  function announce(found: Key[], kind: keyof typeof leads, verdict: Verdict) {
    const premises = found.map((key) => {
      const label = items[key].querySelector("a")?.textContent?.replace(/\s+/g, " ") ?? key;
      return `${label}: ${verdict[key].status}`;
    });
    const intro =
      kind === "counterexample" ? `${leads.counterexample}. ${leads.fails}` : leads[kind];
    const text = premises.length > 0 ? `${intro} ${premises.join("; ")}.` : "";
    if (text === announced) return;
    announced = text;
    $("#verdict-status").textContent = text;
  }

  let shownLead = "";
  effect(() => {
    const check = data.value;
    const found = check ? premisesWith(check.verdict, "fails", "open") : [];
    box.hidden = found.length === 0;
    if (!check) {
      if (announced) $("#verdict-status").textContent = announced = "";
      return;
    }
    const { verdict, leanShown } = check;
    const failing = premisesWith(verdict, "fails").length > 0;
    const kind = verdict.counterexample ? "counterexample" : failing ? "fails" : "open";
    announce(found, kind, verdict);
    if (found.length === 0) return;
    // A failing premise makes it a warning; open ones alone, a premise that the check couldn't
    // confirm.
    box.classList.toggle("alert", failing);
    box.classList.toggle("open", !failing);
    if (kind !== shownLead) {
      shownLead = kind;
      const strong = document.createElement("strong");
      strong.textContent = leads[kind];
      lead.replaceChildren(strong);
      if (kind === "counterexample") {
        const next = document.createElement("span");
        next.className = "verdict-check";
        next.textContent = leads.fails;
        lead.append(
          ": what replacing the [E] draws anyway does, which the theorems don't cover. ",
          next,
        );
      }
    }
    // Each finding says its premise's status, then what the check found, with Lean's message
    // unless the source pane shows it, as it does for every program that Lean rejects.
    for (const key of keys) {
      const item = items[key];
      const premise = verdict[key];
      item.hidden = !found.includes(key);
      item.dataset.status = premise.status;
      const finding = `${premise.text.charAt(0).toUpperCase()}${premise.text.slice(1)}`;
      const detail = premise.detail && !leanShown ? `: ${premise.detail}` : "";
      const text = `${premise.status}. ${finding}${detail}.`;
      const element = item.querySelector(".finding") as HTMLElement;
      if (element.textContent !== text) element.textContent = text;
    }
  });
}
