// A code line's indent as a class, `indent-3`, that sets `--indent` for the hanging indent of its
// wrapped rows: the page's policy allows no inline styles.

const deepest = 80;

export function indentClass(columns: number) {
  return `indent-${Math.min(columns, deepest)}`;
}

/** The classes' rules, for the page and for the editor's shadow root. */
export const indentRules = Array.from(
  { length: deepest },
  (_, i) => `.indent-${i + 1} { --indent: ${i + 1}; }`,
).join("\n");

export function adoptIndents() {
  const sheet = new CSSStyleSheet();
  sheet.replaceSync(indentRules);
  document.adoptedStyleSheets.push(sheet);
}
