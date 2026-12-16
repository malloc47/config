import assert from "node:assert/strict";
import { test } from "node:test";

import { MASCOT_WIDTH, mascot, modelDetail, welcomeHeader } from "./header.ts";

/** Text without its escape sequences. */
const plain = (text: string) => text.replace(/\x1b\[[0-9;]*m/g, "");
const same = (text: string) => text;
const tag = (name: string) => (text: string) => `<${name}>${text}</${name}>`;
const info = { name: "pi", version: "v1.10.0", detail: "Claude Opus 5.5 with high thinking", cwd: "~/src/app" };

test("the mascot is three rows of one width, drawn in the given color", () => {
  assert.deepEqual(mascot(same).map((row) => plain(row).length), [MASCOT_WIDTH, MASCOT_WIDTH, MASCOT_WIDTH]);
  assert.deepEqual(mascot(same).map(plain), [" ▐▛███▛█ ", "▝▜██████▀", " ▝▝   ▝▝ "]);
  const rows = mascot(tag("accent"));
  for (const row of rows) assert.match(row, /^<accent>.*<\/accent>$/);
  assert.ok(rows[0].includes("\x1b[48;5;16m"), "the face is on black, so its eyes show in either terminal theme");
});

test("the text sits beside the mascot, a blank line below, as in Claude Code", () => {
  const lines = welcomeHeader({ accent: same, bold: same, muted: same }, info, 100).map(plain);
  assert.deepEqual(lines, [
    " ▐▛███▛█   pi v1.10.0",
    "▝▜██████▀  Claude Opus 5.5 with high thinking",
    " ▝▝   ▝▝   ~/src/app",
    "",
  ]);
});

test("the product is bold and the rest muted", () => {
  const lines = welcomeHeader({ accent: same, bold: tag("b"), muted: tag("m") }, info, 100);
  assert.match(lines[0], /<b>pi<\/b> <m>v1.10.0<\/m>$/);
  assert.match(lines[1], /<m>Claude Opus 5.5 with high thinking<\/m>$/);
  assert.match(lines[2], /<m>~\/src\/app<\/m>$/);
});

test("a narrow terminal gets the text alone", () => {
  const lines = welcomeHeader({ accent: same, bold: same, muted: same }, info, 30).map(plain);
  assert.deepEqual(lines, ["pi v1.10.0", "Claude Opus 5.5 with high thinking", "~/src/app", ""]);
});

test("the model line says how hard it thinks, when it can", () => {
  assert.equal(modelDetail("Claude Opus 5.5", "high"), "Claude Opus 5.5 with high thinking");
  assert.equal(modelDetail("Claude Opus 5.5", "off"), "Claude Opus 5.5 with thinking off");
  assert.equal(modelDetail("Some Model", undefined), "Some Model");
});
