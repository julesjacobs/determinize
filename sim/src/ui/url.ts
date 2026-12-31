// The page's link to its state: the fragment follows the program, the seed, the example, the
// chart and whether the chains are open, and a fragment that the page navigates to is restored.
import { effect } from "@preact/signals-core";
import { examples } from "../core/examples.ts";
import type { Decoded, SharedState } from "../core/share.ts";
import { decodeShare, encodeShare } from "../core/share.ts";
import type { Store } from "./store.ts";

/** How long the fragment waits for the state to settle. */
const writeDelayMs = 300;

/** The parts of the store that a link carries. */
export type SharedStore = Pick<Store, "source" | "seed" | "exampleId" | "view" | "chainsOpen">;

/** The state that a link to the page carries, as the fragment and Copy link give it. */
export function sharedStateOf(store: SharedStore): SharedState {
  return {
    source: store.source.value,
    seed: store.seed.value,
    example: store.exampleId.value,
    ...(store.view.value === "against" ? { view: "against" as const } : {}),
    ...(store.chainsOpen.value ? { chains: true as const } : {}),
  };
}

/** Binds the page's fragment to `store`, whose state came from the fragment `from`. */
export function bindUrl(store: SharedStore, from: string, restore: (decoded: Decoded) => void) {
  let written = from;
  let timer: ReturnType<typeof setTimeout> | undefined;
  let opened = true;
  effect(() => {
    const state = sharedStateOf(store);
    // The page opens in the state that its link names, or without a fragment.
    if (opened) {
      opened = false;
      return;
    }
    clearTimeout(timer);
    timer = setTimeout(async () => {
      const hash = await encodeShare(state);
      if (hash === written) return;
      written = hash;
      history.replaceState(history.state, "", hash);
    }, writeDelayMs);
  });
  // The fragment navigated to, which the page's own write may have replaced before the event.
  const follow = async (hash: string) => {
    if (hash === written) return;
    written = hash;
    restore(await decodeShare(hash));
  };
  window.addEventListener("hashchange", (event) => void follow(new URL(event.newURL).hash));
  // One navigated to while the page loaded, as by a click in the gallery.
  void follow(window.location.hash);
}

/** The state's program, or its example's text where they differ only in trailing whitespace, as
 * in links whose program has a final line break. */
export function sharedSource(state: Pick<SharedState, "source" | "example">) {
  const example = examples.find((entry) => entry.id === state.example);
  return example && example.source === state.source.trimEnd() ? example.source : state.source;
}
