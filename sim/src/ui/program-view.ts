// The determinized pane: the determinized program as Lean prints it, with the source's names, or the
// counterexample of a program that Lean rejects only for a mode conflict, or why there is no
// program. Its code has the means that replaced E draws and the modes of the draws that stay marked,
// and wraps with a hanging indent.
import type { ReadonlySignal } from "@preact/signals-core";
import { batch, effect, signal } from "@preact/signals-core";
import type { ProgramPane } from "../core/panes.ts";
import { escapeHtml } from "./html.ts";
import { indentClass } from "./indents.ts";
import { linkedParts, printedNodeAt, printedRange } from "./linking.ts";
import { scrollTarget } from "./source-editor.ts";
import type { Store } from "./store.ts";

/** Classes for a range of the text. */
interface Styled {
  from: number;
  to: number;
  classes: string;
}

/** The grammar's colours of `text`, as the editor has them; none where they fail to load. */
async function coloursOf(text: string): Promise<Styled[]> {
  try {
    const { highlightRanges } = await import("@paidia/core/highlight");
    return await highlightRanges("determinize", text);
  } catch (error) {
    console.error("the determinized program has no colours:", error);
    return [];
  }
}

/** The means that replaced E draws, and the modes of the draws that stay. */
function marksOf(text: string): Styled[] {
  return [...text.matchAll(/\bmean_[a-z_]+|\[([EG])\]/g)].map((match) => ({
    from: match.index,
    to: match.index + match[0].length,
    classes: match[1] ? `mode-${match[1].toLowerCase()}` : "mean",
  }));
}

/** The program as a line per element, each with where it starts in the text. */
export function programMarkup(text: string, colours: Styled[]) {
  const classes = new Array<string>(text.length).fill("");
  // A later range's classes replace an earlier one's.
  for (const range of [...colours, ...marksOf(text)])
    classes.fill(range.classes, range.from, range.to);
  let start = 0;
  return text
    .split("\n")
    .map((line) => {
      let html = "";
      for (let from = 0; from < line.length; ) {
        let to = from + 1;
        while (to < line.length && classes[start + to] === classes[start + from]) to++;
        const part = escapeHtml(line.slice(from, to));
        const name = classes[start + from];
        html += name ? `<span class="${name}">${part}</span>` : part;
        from = to;
      }
      const indent = /^ */.exec(line)?.[0].length ?? 0;
      const markup = `<div class="code-line ${indentClass(indent)}" data-start="${start}">${html || "<br>"}</div>`;
      start += line.length + 1;
      return markup;
    })
    .join("");
}

/** The position in the text of `box`'s program at a point of the window. */
function positionAt(box: HTMLElement, x: number, y: number) {
  const caret = document.caretPositionFromPoint?.(x, y);
  const old = caret ? null : document.caretRangeFromPoint?.(x, y);
  const node = caret?.offsetNode ?? old?.startContainer;
  if (!node || !box.contains(node)) return null;
  const element = node instanceof Element ? node : node.parentElement;
  const line = element?.closest<HTMLElement>(".code-line");
  if (!line) return null;
  const before = document.createRange();
  before.setStart(line, 0);
  before.setEnd(node, caret?.offset ?? old?.startOffset ?? 0);
  return Number(line.dataset.start) + before.toString().length;
}

export function programPane(host: HTMLElement, data: ReadonlySignal<ProgramPane>, store: Store) {
  const box = host.querySelector(".program-code") as HTMLElement;
  // It scrolls, also by the keyboard.
  box.tabIndex = 0;
  const empty = host.querySelector(".pane-empty") as HTMLElement;
  /** The program whose lines the box has. */
  const drawn = signal<ProgramPane | null>(null);

  effect(() => {
    const shown = data.value;
    empty.hidden = shown.text !== null;
    box.hidden = shown.text === null;
    if (shown.text === null) {
      empty.textContent = shown.why;
      drawn.value = null;
      return;
    }
    const { text } = shown;
    void coloursOf(text).then((colours) => {
      if (data.peek() !== shown) return;
      const before = drawn.peek();
      if (before?.text !== text) box.innerHTML = programMarkup(text, colours);
      drawn.value = shown;
    });
  });

  // The lines of the linked parts; the box scrolls to them when the reader moves the step or hovers
  // elsewhere.
  let followed = store.followLinked.peek();
  effect(() => {
    const shown = drawn.value;
    const parts = linkedParts(store);
    const request = store.followLinked.value;
    if (store.trace.value.kind !== "run") followed = request;
    if (!shown || shown.text === null) return;
    const ranges = parts.flatMap((part) => printedRange(shown.nodes, part) ?? []);
    const linked: HTMLElement[] = [];
    for (const line of box.querySelectorAll<HTMLElement>(".code-line")) {
      const start = Number(line.dataset.start);
      const end = start + (line.textContent?.length ?? 0);
      const on = ranges.some(({ from, to }) => from <= end && Math.max(from, to - 1) >= start);
      line.classList.toggle("linked", on);
      if (on) linked.push(line);
    }
    if (request === followed || linked.length === 0) return;
    followed = request;
    if (box.matches(":hover, :focus-within")) return;
    const last = linked[linked.length - 1];
    const bottom = last.offsetTop + last.offsetHeight;
    const target = scrollTarget(box, linked[0].offsetTop, bottom, linked[0].offsetHeight);
    if (target !== null) box.scrollTop = target;
  });

  let hovered: number | null = null;
  const point = (position: number | null) => {
    if (position === hovered) return;
    hovered = position;
    const shown = drawn.peek();
    const node =
      position === null || !shown || shown.text === null
        ? null
        : printedNodeAt(shown.nodes, position);
    batch(() => {
      store.hoveredRange.value = node && { from: node.from, to: node.to };
      if (node) store.followLinked.value += 1;
    });
  };
  box.addEventListener("pointermove", ({ clientX, clientY }) => {
    point(positionAt(box, clientX, clientY));
  });
  box.addEventListener("pointerleave", () => point(null));
}
