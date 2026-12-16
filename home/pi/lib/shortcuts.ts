// The shortcuts panel under the prompt, as Claude Code draws it when you press "?" in an empty
// prompt: columns of "key to do something" in the footer's place, which any other key (or ?, Esc,
// Enter) puts away, so the transcript isn't disturbed. Pure, so it's tested without pi;
// extensions/chrome.ts draws it.

export type Press = {
  /** The key is "?". */
  question: boolean;
  escape: boolean;
  /** The key submits the prompt. */
  enter: boolean;
  /** The prompt has no text, and no completion menu is open. */
  emptyPrompt: boolean;
};

/**
 * What a key does to the panel, as in Claude Code: "?" in an empty prompt opens it; "?" again, Esc, or
 * Enter closes it and goes no further; any other key closes it and is typed as usual. A "?" in
 * the middle of text is just a character.
 */
export function shortcutsKey(open: boolean, press: Press): { open: boolean; consumed: boolean } {
  if (open) return { open: false, consumed: press.question || press.escape || press.enter };
  if (press.question && press.emptyPrompt) return { open: true, consumed: true };
  return { open: false, consumed: false };
}

/**
 * Columns of text side by side, each as wide as its longest item, `indent` columns in from the
 * left and `gap` apart, as Claude Code lays its shortcuts out. A terminal too narrow for them gets
 * the one column, in order. The rows aren't cut to `width` beyond that; the caller does.
 */
export function shortcutRows(columns: readonly (readonly string[])[], width: number, indent = 2, gap = 2): string[] {
  const widths = columns.map((items) => Math.max(0, ...items.map((item) => item.length)));
  const pad = " ".repeat(indent);
  if (indent + widths.reduce((sum, w) => sum + w, 0) + gap * Math.max(0, columns.length - 1) > width) {
    return columns.flat().map((item) => pad + item);
  }
  const rows: string[] = [];
  for (let row = 0; row < Math.max(0, ...columns.map((items) => items.length)); row++) {
    const cells = columns.map((items, c) => (items[row] ?? "").padEnd(widths[c] + gap));
    rows.push((pad + cells.join("")).trimEnd());
  }
  return rows;
}
