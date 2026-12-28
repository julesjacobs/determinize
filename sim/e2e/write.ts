// `window.write(store, text)` in the simulator's page: puts a program into the source's code block
// and the page's store at once, where the reader's typing reaches the store an event later.
import type { PlaygroundModel } from "@paidia/core";
import type { Page } from "@playwright/test";
import type { Store } from "../src/ui/store.ts";

declare global {
  interface Window {
    write: (store: Store, text: string) => void;
  }
}

export function installWrite(page: Page) {
  return page.addInitScript(() => {
    window.write = (store, text) => {
      const element = document.querySelector("#program") as Element & {
        playground: PlaygroundModel;
      };
      element.playground.code = text;
      store.source.value = text;
    };
  });
}
