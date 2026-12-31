// The playground's runner: the outputs of playground/source.json (outputs.ts) for the package's
// worker `runner`, on `serve()` of @paidia/worker. playground/build.ts bundles it into runner.js.
import { serve } from "@paidia/worker";
import manifest from "../../playground/source.json" with { type: "json" };
import { act, outputs } from "./outputs.ts";

serve({
  name: manifest.name,
  version: manifest.version,
  produce: outputs,
  // A run keeps its state to itself and pauses for the others.
  sideBySide: Object.keys(outputs),
  action: act,
});
