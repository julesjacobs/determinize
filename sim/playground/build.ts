// Builds the playground's language package into <out> (default playground/dist): the worker
// bundled into one classic script, server.js, as the playground's sandbox frame starts it; the
// grammar; source.json; and the examples that source.json names, each from playground/ or else
// from the repository, with its expected output from playground/. `lib.mkLanguage` of
// github.com/flgrubm/playgrounds adds the manifest's hashes and sizes (flake-modules/playground.nix).

import { existsSync } from "node:fs";
import { copyFile, mkdir, rm } from "node:fs/promises";
import { dirname, join } from "node:path";
import { build } from "esbuild";
import manifest from "./source.json" with { type: "json" };

const here = import.meta.dirname;
const repository = join(here, "..", "..");
const out = process.argv[2] ?? join(here, "dist");

await rm(out, { recursive: true, force: true });
await mkdir(out, { recursive: true });
await build({
  entryPoints: [join(here, "..", "src", "playground", "server.ts")],
  outfile: join(out, "server.js"),
  bundle: true,
  format: "iife",
  minify: true,
  target: "es2022",
  // node_modules holds links into the Nix store; see build.ts.
  preserveSymlinks: true,
  logLevel: "warning",
});

const copy = async (path: string, from: string) => {
  await mkdir(dirname(join(out, path)), { recursive: true });
  await copyFile(from, join(out, path));
};
await copy(manifest.grammar.path, join(here, manifest.grammar.path));
await copy("source.json", join(here, "source.json"));
for (const example of manifest.examples) {
  const local = join(here, example.path);
  await copy(example.path, existsSync(local) ? local : join(repository, example.path));
  if (example.expected) await copy(example.expected, join(here, example.expected));
}
