// What the page adds to the playground's editor: the look of the written modes, a hanging indent
// for wrapped lines, an example in place of an empty program, and scrolling to linked lines. The
// editor's language features come from the playground's language server.
import { countColumn, RangeSetBuilder } from "@codemirror/state";
import type { DecorationSet, ViewUpdate } from "@codemirror/view";
import { Decoration, EditorView, placeholder, ViewPlugin } from "@codemirror/view";
import { addStyleSheet } from "@paidia/core/element";
import { indentClass, indentRules } from "./indents.ts";
import type { TextRange } from "./linking.ts";

/** The editor on the page. */
let editor: EditorView | null = null;

/** Each visible line's indent and written modes. */
function decorate(view: EditorView): DecorationSet {
  const builder = new RangeSetBuilder<Decoration>();
  for (const { from, to } of view.visibleRanges) {
    for (let pos = from; pos <= to; ) {
      const line = view.state.doc.lineAt(pos);
      const leading = /^[ \t]*/.exec(line.text)?.[0] ?? "";
      const columns = countColumn(leading, view.state.tabSize);
      if (columns > 0)
        builder.add(line.from, line.from, Decoration.line({ class: indentClass(columns) }));
      for (const match of line.text.matchAll(/\[([EG])\]/g)) {
        const start = line.from + match.index;
        builder.add(start, start + 3, Decoration.mark({ class: `mode-${match[1].toLowerCase()}` }));
      }
      pos = line.to + 1;
    }
  }
  return builder.finish();
}

/** Marks the hints of inferred modes, which the editor draws all alike, by their mode. */
const markHints = {
  key: "mode-hints",
  read: () => {},
  write(_: unknown, view: EditorView) {
    for (const hint of view.contentDOM.querySelectorAll(".pg-inlay-hint")) {
      hint.classList.toggle("mode-e", hint.textContent === "[E]");
      hint.classList.toggle("mode-g", hint.textContent === "[G]");
    }
  },
};

const lines = ViewPlugin.fromClass(
  class {
    decorations: DecorationSet;
    view: EditorView;
    constructor(view: EditorView) {
      this.view = view;
      editor = view;
      this.decorations = decorate(view);
      view.requestMeasure(markHints);
    }
    update(update: ViewUpdate) {
      if (update.docChanged || update.viewportChanged) this.decorations = decorate(update.view);
      update.view.requestMeasure(markHints);
    }
    destroy() {
      if (editor === this.view) editor = null;
    }
  },
  { decorations: (plugin) => plugin.decorations },
);

/** What an empty editor shows: a program with a G draw and an E draw, as an example of the
 * syntax. */
const template = "(* For example: *)\nlet x = uniform(0, 1) in\nlet y = gauss[E](x, 1) in\nx * y";

/** The code scrolls, so it is a tab stop by its own attribute, as checkers look for. */
const tabStop = EditorView.contentAttributes.of({ tabindex: "0" });

export const editorExtensions = [lines, placeholder(template), tabStop];

/** The look of the code inside the playground's shadow roots, from the site's tokens. */
const look = `
.mode-e, .mode-e *, .pg-inlay-hint.mode-e { color: var(--change); font-weight: 600; }
.mode-e { text-decoration: underline solid 1px; text-underline-offset: 0.2em; }
.mode-g, .mode-g *, .pg-inlay-hint.mode-g { color: var(--given); }
.mode-g { text-decoration: underline dotted 1.5px; text-underline-offset: 0.2em; }
.pg-t-keyword { font-weight: 600; }
.pg-inlay-hint { font-size: 0.86em; font-style: normal; }
.cm-editor .cm-line {
  padding-inline: calc(0.5em + var(--space-1) + (var(--indent, 0) + 2) * 1ch) var(--space-4);
  text-indent: calc((var(--indent, 0) + 2) * -1ch);
}
.cm-editor .cm-content { padding-block: var(--space-3); }
.cm-editor .cm-lineNumbers .cm-gutterElement { min-width: 2.4em; padding: 0 0.5em 0 0.6em; }
.cm-editor .cm-line { transition: background-color var(--step-fade); }
.cm-editor .cm-scroller .cm-content .cm-line:has(.pg-linked) { background: var(--pg-linked); }
.cm-editor .cm-line .pg-linked { background: none; border: 0; }
.cm-editor .cm-tooltip:not(.cm-tooltip-autocomplete) {
  max-width: min(28rem, 90vw);
  font-size: var(--size-small);
  line-height: var(--leading-ui);
}
.cm-editor .cm-tooltip-section { padding: var(--space-2) var(--space-3); }
.cm-editor .cm-tooltip-section > * { margin: 0; white-space: pre-wrap; }
.cm-editor .cm-tooltip-section > * + * { margin-top: var(--space-2); }
.cm-editor .cm-placeholder { text-indent: 0; white-space: pre-wrap; }
`;

export function styleEditor() {
  addStyleSheet(`${look}${indentRules}`);
}

/**
 * Scrolls the editor, and only it, so that the lines of `range` are fully visible, if they aren't
 * (`EditorView.scrollIntoView` would scroll the window too).
 */
export function revealInSource(range: TextRange) {
  editor?.requestMeasure({
    read(view) {
      const { doc } = view.state;
      if (range.to > doc.length) return null;
      const scroller = view.scrollDOM;
      // Where the first line starts in the scroller's content.
      const start = view.documentTop - scroller.getBoundingClientRect().top + scroller.scrollTop;
      const top = start + view.lineBlockAt(range.from).top;
      const bottom = start + view.lineBlockAt(Math.max(range.from, range.to - 1)).bottom;
      return scrollTarget(scroller, top, bottom, view.defaultLineHeight);
    },
    write(target, view) {
      if (target !== null) view.scrollDOM.scrollTop = target;
    },
  });
}

/** Where `scroller` scrolls to show its content from `top` to `bottom`; null where it does. */
export function scrollTarget(scroller: HTMLElement, top: number, bottom: number, margin: number) {
  const { scrollTop, clientHeight } = scroller;
  if (top >= scrollTop && bottom <= scrollTop + clientHeight) return null;
  const target =
    top < scrollTop || bottom - top > clientHeight ? top - margin : bottom - clientHeight + margin;
  return Math.max(0, target);
}
