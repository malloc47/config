import assert from "node:assert/strict";
import { test } from "node:test";

import { shortcutRows, shortcutsKey } from "./shortcuts.ts";

const none = { question: false, escape: false, enter: false, emptyPrompt: true };

test("? in an empty prompt opens the panel, and nothing else does", () => {
  assert.deepEqual(shortcutsKey(false, { ...none, question: true }), { open: true, consumed: true });
  assert.deepEqual(shortcutsKey(false, none), { open: false, consumed: false });
  assert.deepEqual(shortcutsKey(false, { ...none, escape: true }), { open: false, consumed: false });
  assert.deepEqual(shortcutsKey(false, { ...none, enter: true }), { open: false, consumed: false });
});

test("a ? in the middle of text, or while a completion menu is open, is typed", () => {
  assert.deepEqual(shortcutsKey(false, { ...none, question: true, emptyPrompt: false }), { open: false, consumed: false });
});

test("? again, Esc, and Enter close the panel and go no further", () => {
  for (const key of ["question", "escape", "enter"] as const) {
    assert.deepEqual(shortcutsKey(true, { ...none, [key]: true }), { open: false, consumed: true }, key);
  }
});

test("any other key closes the panel and is typed", () => {
  assert.deepEqual(shortcutsKey(true, none), { open: false, consumed: false });
});

test("columns sit side by side, each as wide as its longest item, under the indent", () => {
  const rows = shortcutRows([["! bash", "/ commands"], ["esc to stop", "ctrl+o to expand", "x"], ["alt+p model"]], 80);
  assert.deepEqual(rows, [
    "  ! bash      esc to stop       alt+p model",
    "  / commands  ctrl+o to expand",
    "              x",
  ]);
});

test("a row is as wide as its columns and no wider", () => {
  for (const row of shortcutRows([["aaaa"], ["bb", "cc"]], 80)) assert.equal(row, row.trimEnd());
});

test("a terminal too narrow for the columns gets one, in order", () => {
  const columns = [["! bash", "/ commands"], ["esc to stop"], ["alt+p model"]];
  assert.deepEqual(shortcutRows(columns, 20), ["  ! bash", "  / commands", "  esc to stop", "  alt+p model"]);
  assert.equal(shortcutRows(columns, 40).length, 2, "but they fit in 40");
});

test("no columns, no rows", () => {
  assert.deepEqual(shortcutRows([], 80), []);
  assert.deepEqual(shortcutRows([[], []], 80), []);
});
