// Builds the simulator into dist/: app.js, with the parts that it loads later as chunks/*.js, and
// their source maps; styles.css with the site's tokens and the fonts they load (fonts/, with their
// licences); paidia/, the playgrounds directory with the simulator's language package, which the
// page's playground loads; and index.html. With --no-minify, the page's scripts are readable and
// have no source maps.
// With --disk, builds it into dist-disk/ for a page opened from disk, where browsers load neither
// modules nor the files of a package: app.js is one classic script that holds the package too, and
// paidia/ only the licences of what it holds.
// With --language DIR, the page gets the built language package DIR, as flake-modules/simulator.nix
// passes the flake's; without, one that this script builds from playground/.
// index.html refers to app.js and styles.css with ?v= and the first 10 hex digits of the file's
// SHA-256, so a browser never combines a cached copy with a newer one; every other name carries its
// file's hash. The page's policy gets the hash of its inline script, as GitHub Pages sends no
// headers.
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { copyFile, cp, mkdir, mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import {
  assembleSite,
  formatFindings,
  inlineScriptHashes,
  packageLanguage,
  verifySite,
} from "@paidia/core/build";
import type { BuildOptions } from "esbuild";
import { build } from "esbuild";

const { values: options } = parseArgs({
  options: {
    disk: { type: "boolean", default: false },
    language: { type: "string" },
    minify: { type: "boolean", default: true },
  },
  allowNegative: true,
});
const outdir = options.disk ? "dist-disk" : "dist";

await rm(outdir, { recursive: true, force: true });
await mkdir(outdir);

/** The npm package @paidia/core. */
const core = join(dirname(fileURLToPath(import.meta.resolve("@paidia/core/build"))), "../..");

const bundle: BuildOptions = {
  bundle: true,
  // The examples are the programs in ../examples/, imported as text.
  loader: { ".det": "text" },
  minify: options.minify,
  sourcemap: options.minify && !options.disk && "linked",
  // node_modules holds links into the Nix store. Resolving packages through the links keeps the
  // paths in the bundle's comments and source map independent of the store and the checkout.
  preserveSymlinks: true,
  logLevel: "warning",
};

async function stamp(file: string) {
  const hash = createHash("sha256")
    .update(await readFile(`${outdir}/${file}`))
    .digest("hex");
  return `./${file}?v=${hash.slice(0, 10)}`;
}

// styles.css imports the site's tokens, which load the fonts in ../site/fonts/.
await build({
  ...bundle,
  entryPoints: ["styles.css"],
  outfile: `${outdir}/styles.css`,
  loader: { ".woff2": "file" },
  assetNames: "fonts/[name]-[hash]",
});
const fonts = "../site/fonts";
for (const licence of (await readdir(fonts)).filter((file) => file.endsWith(".txt"))) {
  await copyFile(`${fonts}/${licence}`, `${outdir}/fonts/${licence}`);
}

const work = await mkdtemp(join(tmpdir(), "determinize-playground-"));
try {
  const language = options.language ?? (await buildLanguage());
  await (options.disk ? buildForDisk : buildForSite)(language);
} finally {
  await rm(work, { recursive: true, force: true });
}

/** Builds the language package of playground/ and returns its directory. */
async function buildLanguage() {
  const source = join(work, "source");
  execFileSync(process.execPath, ["playground/build.ts", source], { stdio: "inherit" });
  const language = join(work, "package");
  await packageLanguage(source, language);
  return language;
}

/** The page's scripts as modules, beside a playgrounds directory of the package `language`. */
async function buildForSite(language: string) {
  await build({
    ...bundle,
    entryPoints: { app: "src/site.ts" },
    outdir,
    format: "esm",
    splitting: true,
    target: "es2022",
    chunkNames: "chunks/[name]-[hash]",
  });
  // The framework's frames and elements, with their licences.
  const framework = join(core, "cdn");
  await assembleSite({
    out: `${outdir}/paidia`,
    frames: framework,
    element: framework,
    packages: [language],
  });
}

/** The page's scripts and the package `language` as one classic script. */
async function buildForDisk(language: string) {
  const pack = join(work, "pack");
  const paidia = join(core, "dist/build/cli.js");
  execFileSync(process.execPath, [paidia, "pack", "--module", pack, language]);
  await build({
    ...bundle,
    entryPoints: { app: "src/disk.ts" },
    outdir,
    format: "iife",
    target: "es2022",
    alias: { "determinize-languages": join(pack, "pack.js") },
  });
  // Beside the languages and what describes them, a pack holds their licences.
  const code = new Set(["pack.js", "pack.d.ts", "parts", "files.json"]);
  await cp(pack, `${outdir}/paidia`, {
    recursive: true,
    filter: (path) => !code.has(relative(pack, path)),
  });
}

let html = await readFile("index.html", "utf8");
/** Replaces `text` of index.html, which must stand there once. */
function replaceOnce(text: string, by: string) {
  if (html.split(text).length !== 2) throw new Error(`index.html must say ${text} once`);
  html = html.replace(text, () => by);
}
for (const file of ["app.js", "styles.css"]) replaceOnce(`"./${file}"`, `"${await stamp(file)}"`);
if (options.disk) {
  replaceOnce('<script type="module" src=', "<script src=");
  // The packed frames inherit the page's policy, so it can't limit scripts; it allows no request.
  const [policy] = /script-src 'self'[^"]*/.exec(html) ?? [""];
  replaceOnce(policy, "connect-src 'none'; object-src 'none'; base-uri 'none'; form-action 'none'");
} else {
  const inline = [...html.matchAll(/<script>(.*?)<\/script>/gs)].map(([, script]) => script);
  const hashes = inlineScriptHashes(inline).map((hash) => `'${hash}'`);
  replaceOnce("script-src 'self'", ["script-src 'self'", ...hashes].join(" "));
}
await writeFile(`${outdir}/index.html`, html);

if (!options.disk) {
  const findings = await verifySite(outdir, { base: "/paidia/", host: "none" });
  if (findings.some(({ ok }) => !ok)) throw new Error(formatFindings(findings));
}
