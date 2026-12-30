// The simulator's page: a playground of the language package, whose editor holds the source and
// whose outputs are the other panes, opened in the state of the page's link or else at the first
// example. The page's state is ui/store.ts; ui/outputs.ts runs the outputs as it asks, and
// ui/panes.ts draws what they give. site.ts and disk.ts open it, each with its languages.
import type { PlaygroundModel } from "@paidia/core";
import type { ConfigureOptions, PaidiaPlaygroundElement } from "@paidia/core/element";
import { configure } from "@paidia/core/element";
import { batch, effect } from "@preact/signals-core";
import { examples } from "./core/examples.ts";
import type { Decoded } from "./core/share.ts";
import { decodeShare } from "./core/share.ts";
import { mountChains } from "./ui/chain-view.ts";
import { premisesWith } from "./ui/check-view.ts";
import { mountDistributionControls, plotShown } from "./ui/distribution-view.ts";
import { mountGallery } from "./ui/gallery.ts";
import { mountHeader } from "./ui/header.ts";
import { adoptIndents } from "./ui/indents.ts";
import { mountIntro } from "./ui/intro.ts";
import { linkSource } from "./ui/linking.ts";
import { runOutputs } from "./ui/outputs.ts";
import { definePanes } from "./ui/panes.ts";
import { editorExtensions, styleEditor } from "./ui/source-editor.ts";
import type { Store } from "./ui/store.ts";
import { createStore, randomSeed } from "./ui/store.ts";
import { mountTheme, storedTheme } from "./ui/theme.ts";
import { bindUrl, sharedSource } from "./ui/url.ts";

const $ = <E extends Element>(selector: string) => document.querySelector(selector) as E;

/** The page's link as it opened. */
const opened = window.location.hash;

/** Opens the page, whose playground finds its language where `languages` say. Browser tests reach
 * the page's store, once it has opened, as `DeterminizeSim.ready`. */
export function open(languages: ConfigureOptions) {
  configure({ ...languages, editorExtensions });
  const ready = decodeShare(opened).then(start);
  Object.assign(globalThis, { DeterminizeSim: { ready } });
}

/** The page, from the state in its link or else the first example. */
async function start(decoded: Decoded): Promise<Store> {
  const initial =
    decoded.kind === "state"
      ? { ...decoded.state, source: sharedSource(decoded.state) }
      : { source: examples[0].source, seed: 1, example: examples[0].id };
  const store = createStore({
    source: initial.source,
    seed: initial.seed,
    exampleId: initial.example,
    view: initial.view,
    chainsOpen: initial.chains,
    theme: storedTheme(),
  });
  mountControls(store);
  adoptIndents();
  definePanes(store);

  const element = $<PaidiaPlaygroundElement & HTMLElement>("#program");
  ($("#program code") as HTMLElement).textContent = initial.source;
  styleEditor();
  await import("@paidia/core/element/define");
  const pg = (await element.ready) as PlaygroundModel;
  element.addEventListener("playground-change", () => {
    batch(() => {
      store.source.value = pg.code;
      store.hoveredRange.value = null;
    });
  });
  // Ctrl+Enter runs the code as the page does, at once.
  element.addEventListener(
    "keydown",
    (event: KeyboardEvent) => {
      if (event.key !== "Enter" || !(event.ctrlKey || event.metaKey)) return;
      event.preventDefault();
      event.stopPropagation();
      // What was typed last has not reached the store yet.
      store.source.value = pg.code;
      store.commitSource();
    },
    { capture: true },
  );
  runOutputs(pg, store);
  void linkSource(pg, element, store);
  // The language server marks the inferred modes and Lean's errors before the reader edits.
  pg.activate().catch((error: unknown) => console.error("the language didn't start:", error));

  bindUrl(store, opened, (next) => restore(store, pg, next));
  if (decoded.kind === "error") {
    showNotice(store, `${decoded.message} The simulator opened its first example.`);
  }
  return store;
}

/** The page around the panes. */
function mountControls(store: Store) {
  mountDistributionControls($("#distributions"), store);
  mountChains(
    {
      figure: $("#chains"),
      info: $("#chains-info"),
      about: $("#chains-about"),
      key: $("#chain-key"),
      counts: { source: $("#chain-count-source"), determinized: $("#chain-count-det") },
    },
    store,
  );
  mountGallery(
    {
      button: $("#example-button"),
      title: $("#example-title"),
      dialog: $("#gallery"),
      list: $("#gallery-list"),
      close: $("#gallery-close"),
    },
    store,
  );
  mountHeader(
    {
      more: $("#more-button"),
      tools: $("#sim-tools"),
      copy: $("#copy-link"),
      copyStatus: $("#copy-status"),
      glossaryButton: $("#glossary-button"),
      glossary: $("#glossary"),
    },
    store,
  );
  mountIntro($("#intro"), $("#hide-intro"));
  mountTheme($("#theme"), store.theme);

  // Each pane's place says that the simulator loads until the pane is there, or its output says
  // why it couldn't run.
  for (const loading of document.querySelectorAll<HTMLElement>("[data-until]")) {
    const pane = store.panes[loading.dataset.until as keyof Store["panes"]];
    effect(() => {
      loading.hidden = pane.value !== undefined || store.failed.value;
    });
  }

  // The determinized pane's title and frame, which say when the theorems don't cover it.
  effect(() => {
    const program = store.panes.program.value;
    const counterexample = !!program && program.text !== null && program.counterexample;
    const verdict = store.panes.check.value?.verdict;
    const pane = $("#determinized-pane");
    pane.classList.toggle("counter", counterexample);
    pane.classList.toggle("uncovered", !!verdict && premisesWith(verdict, "fails").length > 0);
    $("#determinized-title").textContent = counterexample
      ? "Replacing the [E] draws anyway"
      : "Determinized";
  });

  // The statistics stand between the histograms, or beside the plot, of programs that return
  // numbers.
  effect(() => {
    const shown = store.panes.distributions.value;
    $("#dist-grid").classList.toggle("against", plotShown(shown));
    $<HTMLElement>("#dist-side").hidden = shown?.kind !== "numbers";
    $<HTMLElement>("#as-table").hidden = !store.panes.bins.value;
  });

  // An empty editor says what to write.
  effect(() => {
    $<HTMLElement>("#source-hint").hidden = store.source.value.trim() !== "";
  });

  const seedInput = $<HTMLInputElement>("#seed");
  effect(() => {
    seedInput.value = String(store.seed.value);
  });
  seedInput.addEventListener("change", () => {
    const seed = Number(seedInput.value.trim());
    if (Number.isSafeInteger(seed) && seed >= 0) store.runAt(seed);
    else seedInput.value = String(store.seed.peek());
  });
  $("#new-seed").addEventListener("click", () => store.runAt(randomSeed()));
}

/** Opens the state of a link that the page navigated to. */
function restore(store: Store, pg: PlaygroundModel, decoded: Decoded) {
  if (decoded.kind === "error") showNotice(store, decoded.message);
  if (decoded.kind !== "state") return;
  dismissNotice();
  const { source, seed, example, view, chains } = decoded.state;
  // The program runs by itself, like the one of the link that the page opened with: the simulator
  // interprets it, and the page's views escape what it shows of it.
  const text = sharedSource({ source, example });
  if (text !== pg.code) pg.loadText(text, { provenance: "site" });
  batch(() => {
    store.exampleId.value = example;
    store.view.value = view ?? "outputs";
    store.chainsOpen.value = chains ?? false;
    store.source.value = text;
    store.runAt(seed);
  });
}

/** Removes the notice that `showNotice` shows, if any. */
let dismissNotice = () => {};

/** Shows `message` under the source editor, in place of an earlier notice, until the program
 * changes. */
function showNotice(store: Store, message: string) {
  dismissNotice();
  const notice = document.createElement("p");
  notice.className = "alert";
  notice.setAttribute("role", "alert");
  notice.textContent = message;
  $("#notices").append(notice);
  const shown = store.source.peek();
  const stop = store.source.subscribe((text) => {
    if (text !== shown) dismissNotice();
  });
  dismissNotice = () => {
    notice.remove();
    stop();
    dismissNotice = () => {};
  };
}
