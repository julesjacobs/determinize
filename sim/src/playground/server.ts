// The playground's worker: one classic script (playground/build.ts bundles it) that serves the
// editor's language features and the outputs of playground/source.json.
import manifest from "../../playground/source.json" with { type: "json" };
import {
  bindingAt,
  completion,
  diagnostics,
  hover,
  inlayHints,
  lines,
  signatureHelp,
} from "./language.ts";
import { outputs, steps } from "./outputs.ts";
import type { Position, Range } from "./rpc.ts";
import { serve } from "./rpc.ts";

const position = (params: Record<string, unknown>) => params.position as Position;

const handle = serve(
  {
    capabilities: {
      textDocumentSync: 1,
      hoverProvider: true,
      completionProvider: {},
      signatureHelpProvider: { triggerCharacters: ["(", ","] },
      definitionProvider: true,
      referencesProvider: true,
      documentHighlightProvider: true,
      renameProvider: { prepareProvider: true },
      inlayHintProvider: true,
      experimental: { playground: { version: 1, outputs: manifest.outputs } },
    },
    serverInfo: { name: manifest.name, version: manifest.version },
    diagnose: (document) => diagnostics(document.text),
    requests: {
      "textDocument/hover": ({ text }, params) => {
        const value = hover(text, position(params));
        return value && { contents: { kind: "markdown", value } };
      },
      "textDocument/completion": ({ text }, params) => completion(text, position(params)),
      "textDocument/signatureHelp": ({ text }, params) => signatureHelp(text, position(params)),
      "textDocument/inlayHint": ({ text }, params) => inlayHints(text, params.range as Range),
      "textDocument/definition": ({ text, uri }, params) => {
        const binding = bindingAt(text, position(params));
        return binding && { uri, range: lines(text).range(binding.binder) };
      },
      "textDocument/references": ({ text, uri }, params) => {
        const binding = bindingAt(text, position(params));
        const at = lines(text);
        const declaration = (params.context as { includeDeclaration?: boolean } | undefined)
          ?.includeDeclaration;
        const spans = binding
          ? [...(declaration === false ? [] : [binding.binder]), ...binding.uses]
          : [];
        return spans.map((span) => ({ uri, range: at.range(span) }));
      },
      "textDocument/documentHighlight": ({ text }, params) => {
        const binding = bindingAt(text, position(params));
        const at = lines(text);
        if (!binding) return [];
        return [
          { range: at.range(binding.binder), kind: 3 },
          ...binding.uses.map((span) => ({ range: at.range(span), kind: 2 })),
        ];
      },
      "textDocument/prepareRename": ({ text }, params) => {
        const binding = bindingAt(text, position(params));
        return binding && { range: lines(text).range(binding.binder), placeholder: binding.name };
      },
      "textDocument/rename": ({ text, uri }, params) => {
        const binding = bindingAt(text, position(params));
        const name = String(params.newName);
        if (!binding) return null;
        if (!/^[A-Za-z_][A-Za-z0-9_']*$/.test(name)) throw new Error(`${name} is not a name`);
        const at = lines(text);
        const edits: { range: Range; newText: string }[] = [binding.binder, ...binding.uses].map(
          (span) => ({
            range: at.range(span),
            newText: name,
          }),
        );
        return { changes: { [uri]: edits } };
      },
    },
    produce: outputs,
    action: ({ document, action, args }) => {
      if (action !== "seed") throw new Error(`unknown action ${action}`);
      const seed = (args as { seed?: unknown } | undefined)?.seed;
      return steps(document, typeof seed === "number" && Number.isSafeInteger(seed) ? seed : 1);
    },
  },
  (message) => self.postMessage(message),
);

self.addEventListener("message", (event: MessageEvent) => {
  if (typeof event.data === "string") handle(event.data);
});
