// The playground's language server: the editor's language features (language.ts) for the package's
// worker `server`, on `serve()` of @paidia/worker. playground/build.ts bundles it into server.js.
import { serve } from "@paidia/worker";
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

serve({
  name: manifest.name,
  version: manifest.version,
  capabilities: { signatureHelpProvider: { triggerCharacters: ["(", ","] } },
  diagnose: ({ text }) => diagnostics(text),
  hover: ({ text }, position) => hover(text, position),
  completion: ({ text }, position) => completion(text, position),
  requests: {
    "textDocument/signatureHelp": ({ position }, _, { text }) => signatureHelp(text, position),
    "textDocument/inlayHint": ({ range }, _, { text }) => inlayHints(text, range),
    "textDocument/definition": ({ position }, _, { text, uri }) => {
      const binding = bindingAt(text, position);
      return binding && { uri, range: lines(text).range(binding.binder) };
    },
    "textDocument/references": ({ position, context }, _, { text, uri }) => {
      const binding = bindingAt(text, position);
      if (!binding) return [];
      const at = lines(text);
      const spans = [...(context.includeDeclaration ? [binding.binder] : []), ...binding.uses];
      return spans.map((span) => ({ uri, range: at.range(span) }));
    },
    "textDocument/documentHighlight": ({ position }, _, { text }) => {
      const binding = bindingAt(text, position);
      if (!binding) return [];
      const at = lines(text);
      return [
        { range: at.range(binding.binder), kind: 3 },
        ...binding.uses.map((span) => ({ range: at.range(span), kind: 2 })),
      ];
    },
    "textDocument/prepareRename": ({ position }, _, { text }) => {
      const binding = bindingAt(text, position);
      return binding && { range: lines(text).range(binding.binder), placeholder: binding.name };
    },
    "textDocument/rename": ({ position, newName }, _, { text, uri }) => {
      const binding = bindingAt(text, position);
      if (!binding) return null;
      if (!/^[A-Za-z_][A-Za-z0-9_']*$/.test(newName)) throw new Error(`${newName} is not a name`);
      const at = lines(text);
      const edits = [binding.binder, ...binding.uses].map((span) => ({
        range: at.range(span),
        newText: newName,
      }));
      return { changes: { [uri]: edits } };
    },
  },
});
