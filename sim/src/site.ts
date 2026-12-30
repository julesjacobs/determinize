// The published simulator: its playground loads the language package from paidia/ beside the page.
import { open } from "./main.ts";

open({ base: new URL("./paidia/", document.baseURI).href });
