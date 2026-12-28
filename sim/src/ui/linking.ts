// Linked highlighting between the step table, the two program panes and the chains: the part of the
// source that the current or hovered step reduces, in the source and at its counterpart in the
// determinized program, and the rows that reduce a hovered sample site; and the sites of a chain's
// node under the pointer or the focus. A printed program's nodes keep the ranges of the source they
// stand for, so a source range is found there through them.
import type { PlaygroundModel } from "@paidia/core";
import { batch, computed, effect } from "@preact/signals-core";
import type { PrintedNode } from "../core/panes.ts";
import { revealInSource } from "./source-editor.ts";
import type { Reduced } from "./steps.ts";
import type { Store } from "./store.ts";

/** A range of a program's text. */
export interface TextRange {
  from: number;
  to: number;
}

/** Where the determinized pane shows the reduced part of the source: from the start of the node
 * that stands for it to the end of its head; or else the smallest node around it. The nodes come
 * outermost first. */
export function printedRange(nodes: PrintedNode[], reduced: Reduced): TextRange | null {
  const node = nodes.find(({ from, to }) => from === reduced.from && to === reduced.to);
  if (node) {
    if (reduced.headTo === reduced.to) return { from: node.start, to: node.end };
    const head = nodes.find(
      ({ start, end, from, to }) =>
        to === reduced.headTo && from > reduced.from && start >= node.start && end <= node.end,
    );
    return { from: node.start, to: head ? head.end : node.end };
  }
  const around = nodes.findLast(({ from, to }) => from <= reduced.from && reduced.to <= to);
  return around ? { from: around.start, to: around.end } : null;
}

/** The smallest node of the printed program at position `pos`. */
export function printedNodeAt(nodes: PrintedNode[], pos: number): PrintedNode | null {
  let found: PrintedNode | null = null;
  for (const node of nodes) {
    if (node.start > pos || pos > node.end) continue;
    if (!found || node.end - node.start <= found.end - found.start) found = node;
  }
  return found;
}

/** The parts of the checked source that both panes highlight. */
export function linkedParts(store: Pick<Store, "chainSites" | "linked">): Reduced[] {
  const sites = store.chainSites.value;
  if (sites) return sites.map(({ from, to }) => ({ from, to, headTo: to }));
  return store.linked.value ? [store.linked.value] : [];
}

/** Links the code to the other panes: the ranges they point at, and the pointer's position there,
 * both only while the code is the text that the panes show. */
export async function linkSource(pg: PlaygroundModel, element: HTMLElement, store: Store) {
  const marks = await pg.feature("marks");
  const checked = computed(() => store.source.value === store.checkedSource.value);
  const ranges = computed(() =>
    checked.value ? linkedParts(store).map(({ from, headTo }) => ({ from, to: headTo })) : [],
  );
  let followed = store.followLinked.peek();
  effect(() => {
    marks.link(ranges.value);
    const request = store.followLinked.value;
    // A request waits for the lines of a page still on its way, which a new run drops.
    if (store.trace.value.kind !== "run") followed = request;
    if (request === followed || ranges.value.length === 0) return;
    followed = request;
    // The text doesn't move away from the reader's caret or pointer.
    if (!element.matches(":hover, :focus-within")) revealInSource(ranges.value[0]);
  });

  let position: number | null = null;
  pg.subscribe(() => {
    const now = pg.snapshot.hovered?.from ?? null;
    if (now === position) return;
    position = now;
    batch(() => {
      const range = now !== null && checked.peek() ? { from: now, to: now } : null;
      store.hoveredRange.value = range;
      if (range) store.followLinked.value += 1;
    });
  });
}
