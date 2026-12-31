// The simulator as one script, which also runs on a page opened from disk: the language package is
// in the script. build.ts packs it as the module `determinize-languages`.
import languages from "determinize-languages";
import { open } from "./main.ts";

open(languages);
