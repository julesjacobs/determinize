// Why Lean rejects the source, as the simulator's port of its front end finds it, in an alert
// under the source: the stage, and at inference Lean's class of error, whose exact message the port
// doesn't reproduce elsewhere; then the simulator's own message with its line.
import type { ReadonlySignal } from "@preact/signals-core";
import { effect } from "@preact/signals-core";
import type { RejectionPane } from "../core/panes.ts";
import type { Store } from "./store.ts";

const stageNames = {
  parse: "parsing",
  elaboration: "elaboration",
  inference: "inference",
};

function element(tag: string, ...children: (string | Node)[]) {
  const made = document.createElement(tag);
  made.append(...children);
  return made;
}

function alertOf({ stage, line, message, counterexample }: NonNullable<RejectionPane>) {
  const at = line === null ? "" : `Line ${line}: `;
  const detail = element("p", `${at}${message}.`.replace(/\.\.$/, "."));
  if (stage === null) {
    return [
      element(
        "p",
        element("strong", "The simulator failed on this program."),
        " ",
        element("code", "./run.sh --check program.det"),
        " shows whether Lean accepts it.",
      ),
      detail,
    ];
  }
  const kind = counterexample
    ? "inconsistent E/G constraints"
    : "incompatible or infinite type shapes";
  return [
    element(
      "p",
      element("strong", "Lean rejects this program"),
      ` at ${stageNames[stage]}`,
      ...(stage === "inference" ? [": ", element("code", kind)] : []),
      ".",
    ),
    detail,
  ];
}

/** Shows why Lean rejects the source, while it does. */
export function rejectionPane(
  host: HTMLElement,
  data: ReadonlySignal<RejectionPane>,
  _store: Store,
) {
  const alert = host.querySelector(".alert") as HTMLElement;
  effect(() => {
    const rejection = data.value;
    alert.hidden = rejection === null;
    alert.replaceChildren(...(rejection ? alertOf(rejection) : []));
  });
}
