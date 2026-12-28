// Runs the playground's outputs as the page's state asks: each again when one of its inputs changes,
// with the page's arguments (core/panes.ts), so that it answers with the data of the page's panes.
import type { PlaygroundModel } from "@paidia/core";
import { batch, effect, untracked } from "@preact/signals-core";
import type { PaneArgs } from "../core/panes.ts";
import { whenDrawn } from "./panes.ts";
import type { OutputId, RunState, Store } from "./store.ts";
import { outputIds } from "./store.ts";

export function runOutputs(pg: PlaygroundModel, store: Store) {
  /** Each output's latest run. */
  const latest = new Map<OutputId, object>();
  /** The outputs that have finished an answer. */
  const finished = new Set<OutputId>();

  function produce(output: OutputId, args: Omit<PaneArgs, "views">, again = true) {
    const token = {};
    latest.set(output, token);
    const state = store.runs[output];
    state.value = "waiting";
    const current = () => latest.get(output) === token;
    const wanted = store.wantedRun.peek();
    /** The output is at `now`, once the page shows what it has given. */
    const answered = async (now: RunState) => {
      await whenDrawn(output, pg.output(output).items, () => !current());
      if (!current() || state.peek() === "idle") return;
      state.value = now;
      if (now === "idle") finished.add(output);
      if (output === "steps") store.tracedRun.value = wanted;
    };
    const given = { views: true, ...args };
    const [before] = pg.output(output).items;
    const stop = pg.subscribe(() => {
      if (!current()) return stop();
      const [first] = pg.output(output).items;
      if (!first || first === before) return;
      stop();
      void answered("running");
    });
    const follow = async () => {
      // The panes of the same text are updated in place. A new run draws its panes anew.
      const { outputs } =
        before?.id && pg.isCurrent(output)
          ? await pg.act({ output, item: before.id, action: output, args: given })
          : await pg.run(output, { args: given });
      if (!current()) return;
      // The runner restarts where it doesn't answer a cancel in time, and takes the other outputs'
      // runs with it: those start once more.
      if (again && outputs[output]?.status === "failed") produce(output, args, false);
      else await answered("idle");
      if (!again && outputs[output]?.status === "failed") store.failed.value = true;
    };
    follow()
      .catch((error: unknown) => {
        if (!current()) return;
        state.value = "idle";
        store.failed.value = true;
        console.error(`the output ${output} didn't run:`, error);
      })
      .finally(stop);
  }

  /** The inputs of the panes that depend on the text alone; reading them makes an effect follow
   * them. */
  const args = (): Omit<PaneArgs, "views"> => {
    // A commit of the same text runs it again, as Run would.
    store.commits.value;
    store.checkedSource.value;
    return {
      seed: 1,
      run: 0,
      page: 0,
      runs: 0,
      attempt: 0,
      halt: false,
      against: false,
      site: null,
      first: false,
    };
  };
  const sampled = () => ({
    ...args(),
    seed: store.seed.value,
    runs: store.sampleCount.value,
    attempt: store.attempt.value,
    halt: store.halted.value,
  });

  /** Runs `output` with `inputs()`, now and whenever they change. */
  const follow = (output: OutputId, inputs: () => Omit<PaneArgs, "views"> | null) =>
    effect(() => {
      const given = inputs();
      if (given) untracked(() => produce(output, given));
    });

  follow("determinized", args);
  follow("steps", () => ({
    ...args(),
    seed: store.seed.value,
    run: store.shownRun.value,
    page: store.stepPage.value,
  }));
  follow("histogram", () => ({
    ...sampled(),
    against: store.view.value === "against",
    site: store.plotSite.value,
  }));
  follow("statistics", sampled);
  follow("premises", sampled);
  follow("exact", args);
  for (const output of ["source-chain", "determinized-chain"] as const) {
    follow(output, () => {
      if (!store.chainsOpen.value) {
        finished.delete(output);
        return null;
      }
      return { ...args(), first: !finished.has(output) };
    });
  }

  // Typing makes the runs of another text stale, before the new text is run.
  effect(() => {
    if (store.source.value === store.checkedSource.peek()) return;
    batch(() => {
      for (const output of outputIds) {
        if (store.runs[output].peek() === "idle") continue;
        latest.delete(output);
        store.runs[output].value = "idle";
        pg.stop(output);
      }
    });
  });
}
