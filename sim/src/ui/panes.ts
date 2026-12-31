// The page's views of the panes (core/panes.ts): each draws its item in a copy of the template of
// index.html that has its name, and keeps it current as the output runs again.
// paidia draws a run of a new text in new views, a moment after it has removed the last run's. A
// pane is drawn once, and moves from view to view: in between it stands beside its output, so that
// it never leaves the page.
import { defineItemView } from "@paidia/core/element";
import { schema } from "@paidia/core/items";
import type { Item } from "@paidia/protocol";
import type { ReadonlySignal, Signal } from "@preact/signals-core";
import { signal } from "@preact/signals-core";
import type { Panes } from "../core/panes.ts";
import { decodePane, paneKind } from "../core/panes.ts";
import { chainPane, transitionsPane } from "./chain-view.ts";
import { checkPane } from "./check-view.ts";
import { binsPane, distributionPane } from "./distribution-view.ts";
import { exactPane } from "./exact-view.ts";
import { rejectionPane } from "./lean-view.ts";
import { programPane } from "./program-view.ts";
import { estimatesPane, reductionPane } from "./statistics-view.ts";
import type { Store, Subject } from "./store.ts";
import { stepsPane } from "./trace-view.ts";

/** Draws `data` in `host`, now and as it changes. */
type Mount<K extends keyof Panes> = (
  host: HTMLElement,
  data: ReadonlySignal<Panes[K]>,
  store: Store,
  subject: Subject,
) => void;

const views: { [K in keyof Panes]: Mount<K> } = {
  steps: stepsPane,
  distributions: distributionPane,
  bins: binsPane,
  estimates: estimatesPane,
  reduction: reductionPane,
  exact: exactPane,
  chain: chainPane,
  transitions: transitionsPane,
  check: checkPane,
  program: programPane,
  rejection: rejectionPane,
};

/** The data that each output's pane of a kind shows. */
const shown = new Map<string, unknown>();
const key = (output: string | undefined, kind: string) => `${output?.split(".")[0]} ${kind}`;
/** What waits for panes to be drawn; each goes once it returns true. */
const waiting = new Set<() => boolean>();

function showing(output: string | undefined, { kind, data }: Item) {
  shown.set(key(output, kind), data);
  for (const drawn of waiting) if (drawn()) waiting.delete(drawn);
}

/** Resolves once the page shows `items` of `output`, or has something newer to `drop` them for. */
export function whenDrawn(output: string, items: readonly Item[], drop: () => boolean) {
  return new Promise<void>((resolve) => {
    const drawn = () => {
      if (!drop() && items.some(({ kind, data }) => shown.get(key(output, kind)) !== data)) {
        return false;
      }
      resolve();
      return true;
    };
    if (!drawn()) waiting.add(drawn);
  });
}

/** Where the page keeps a pane's data; a chain's view keeps its own until it is drawn. */
function dataOf<K extends keyof Panes>(name: K, store: Store): Signal<Panes[K] | undefined> {
  const kept = store.panes as Partial<Record<keyof Panes, unknown>>;
  return (kept[name] as Signal<Panes[K] | undefined> | undefined) ?? signal(undefined);
}

/** Moves `element` to the end of `parent`, with its focus and scroll positions where the browser
 * can. */
function move(element: HTMLElement, parent: HTMLElement) {
  if ("moveBefore" in Element.prototype && element.isConnected && parent.isConnected)
    parent.moveBefore(element, null);
  else parent.append(element);
}

function define<K extends keyof Panes>(name: K, mount: Mount<K>, store: Store) {
  const template = document.querySelector<HTMLTemplateElement>(`template[data-pane="${name}"]`);
  /** Each output's pane, once drawn, and where it stands while no view has it. */
  const drawn = new Map<
    string | undefined,
    { box: HTMLElement; data: Signal<Panes[K] | undefined>; between: HTMLElement }
  >();
  defineItemView({
    kind: paneKind(name),
    schema: schema.string(),
    view(host, item, ctx) {
      let pane = drawn.get(ctx.output);
      if (pane) {
        move(pane.box, host);
        pane.between.remove();
        pane.data.value = decodePane(item.data);
      } else {
        const box = document.createElement("div");
        const data = dataOf(name, store);
        pane = { box, data, between: document.createElement("div") };
        drawn.set(ctx.output, pane);
        data.value = decodePane(item.data);
        if (template) box.append(template.content.cloneNode(true));
        host.append(box);
        const subject = ctx.output?.startsWith("determinized") ? "determinized" : "source";
        mount(box, data as Signal<Panes[K]>, store, subject);
      }
      const { box, data, between } = pane;
      let last = item.data;
      showing(ctx.output, item);
      return {
        update(next) {
          if (next.data === last) return;
          last = next.data;
          data.value = decodePane(last);
          showing(ctx.output, next);
        },
        destroy() {
          const output = host.closest("paidia-output");
          if (!output || box.parentNode !== host) return;
          between.className = `${output.className} pane-between`;
          output.after(between);
          move(box, between);
        },
      };
    },
  });
}

export function definePanes(store: Store) {
  for (const name of Object.keys(views) as (keyof Panes)[]) {
    define(name, views[name] as Mount<typeof name>, store);
  }
}
