import assert from "node:assert/strict";
import { test } from "node:test";

import { pickVerb, SPINNER_VERBS } from "./verbs.ts";

test("every verb is one capitalized word, once", () => {
  for (const verb of SPINNER_VERBS) assert.match(verb, /^[A-Z][A-Za-zé'-]+$/, verb);
  assert.equal(new Set(SPINNER_VERBS).size, SPINNER_VERBS.length);
  assert.ok(SPINNER_VERBS.length > 100, "Claude Code's list is long; a short one would repeat a turn after turn");
});

test("a random number picks a verb, at either end of its range", () => {
  assert.equal(pickVerb(0), SPINNER_VERBS[0]);
  assert.equal(pickVerb(0.999999), SPINNER_VERBS[SPINNER_VERBS.length - 1]);
  assert.equal(pickVerb(1), SPINNER_VERBS[SPINNER_VERBS.length - 1], "a 1 from a rounding error stays in the list");
  assert.ok(SPINNER_VERBS.includes(pickVerb()));
});
