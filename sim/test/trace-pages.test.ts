// The step table's run arrives in pages that stay small.
import assert from "node:assert/strict";
import test from "node:test";
import { stateSize } from "../src/core/runtime/semantics.ts";
import { runCoupling } from "../src/core/trace.ts";
import {
  maxPageFrames,
  maxPageSize,
  pagedRun,
  pageIndexOf,
  pageStarts,
} from "../src/core/trace-pages.ts";

/** A recursion `n` calls deep, whose state grows with each call. */
const deep = (n: number) =>
  `let u = uniform(0, 1) in (rec f n => if n < 1 then u else 1 + f (n - 1)) ${n}`;

test("a page holds at most its number of frames and its size of states", () => {
  for (const source of [deep(2000), "(rec f x => f x) ()"]) {
    const { frames } = runCoupling(source, 1);
    const starts = pageStarts(frames);
    assert.equal(starts[0], 0);
    for (const [index, first] of starts.entries()) {
      const page = frames.slice(first, starts[index + 1] ?? frames.length);
      const size = page.reduce(
        (sum, frame) =>
          sum +
          stateSize(frame.original) +
          stateSize(frame.symbolic) +
          stateSize(frame.determinized),
        0,
      );
      assert.ok(page.length >= 1 && page.length <= maxPageFrames);
      assert.ok(page.length === 1 || size <= maxPageSize, `page ${index} holds ${size}`);
      assert.equal(pageIndexOf(starts, first + page.length - 1), index);
    }
  }
});

test("a run whose single frame exceeds a page's size ends with the size bound's status", () => {
  // Each let doubles the state, so the frames grow past a page's size within a few steps.
  const names = "abcdefghijklmnopqrst".split("");
  const lets = names.slice(1).map((name, i) => `let ${name} = (${names[i]}, ${names[i]}) in`);
  const source = `let a = uniform(0, 1) in ${lets.join(" ")} t`;
  const { overview, page } = pagedRun(runCoupling(source, 1));
  assert.equal(overview.stopped, "size");
  for (let index = 0; index < overview.pageStarts.length; index++) {
    const size = page(index).frames.reduce(
      (sum, frame) =>
        sum + stateSize(frame.original) + stateSize(frame.symbolic) + stateSize(frame.determinized),
      0,
    );
    assert.ok(size <= maxPageSize, `page ${index} holds ${size}`);
  }
  assert.equal(page(999).index, 0);
});
