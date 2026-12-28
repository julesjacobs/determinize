// Builds the simulator into dist/: app.js, with the parts that it loads later as chunks/*.js, and
// their source maps; styles.css with the site's tokens and the fonts they load (fonts/, with their
// licences); paidia/, the playgrounds directory with the simulator's language package, which the
// page's playground loads; and index.html. With --no-minify, the page's scripts are readable and
// have no source maps.
// dist/index.html refers to app.js and styles.css with ?v= and the first 10 hex digits of the file's
// SHA-256, so a browser never combines a cached copy with a newer one; every other name carries its
// file's hash. The page's policy gets the hash of its inline script, as GitHub Pages sends no
// headers.
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { copyFile, mkdir, mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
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
  options: { minify: { type: "boolean", default: true } },
  allowNegative: true,
});
const outdir = "dist";

await rm(outdir, { recursive: true, force: true });
await mkdir(outdir);

const bundle: BuildOptions = {
  bundle: true,
  // The examples are the programs in ../examples/, imported as text.
  loader: { ".det": "text" },
  minify: options.minify,
  sourcemap: options.minify && "linked",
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

await build({
  ...bundle,
  entryPoints: { app: "src/main.ts" },
  outdir,
  format: "esm",
  splitting: true,
  target: "es2022",
  chunkNames: "chunks/[name]-[hash]",
});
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
  execFileSync(process.execPath, ["playground/build.ts", join(work, "source")], {
    stdio: "inherit",
  });
  // The page runs the outputs itself, with its own arguments (src/ui/outputs.ts). One that follows
  // the code would also run after an edit without them.
  const declared = join(work, "source", "source.json");
  const manifest = JSON.parse(await readFile(declared, "utf8"));
  for (const output of manifest.outputs) output.triggers = ["run"];
  await writeFile(declared, JSON.stringify(manifest));
  await packageLanguage(join(work, "source"), join(work, "package"));
  // The framework's frames and elements, with their licences.
  const framework = join(
    dirname(fileURLToPath(import.meta.resolve("@paidia/core/build"))),
    "../../cdn",
  );
  await assembleSite({
    out: `${outdir}/paidia`,
    frames: framework,
    element: framework,
    packages: [join(work, "package")],
  });
} finally {
  await rm(work, { recursive: true, force: true });
}

let html = await readFile("index.html", "utf8");
for (const file of ["app.js", "styles.css"]) {
  const reference = new RegExp(`"\\./${file.replace(".", "\\.")}(\\?v=[^"]*)?"`, "g");
  if (html.match(reference)?.length !== 1) {
    throw new Error(`index.html must refer to ./${file} exactly once`);
  }
  html = html.replace(reference, `"${await stamp(file)}"`);
}
const inline = [...html.matchAll(/<script>(.*?)<\/script>/gs)].map(([, script]) => script);
const scripts = "script-src 'self'";
if (html.split(scripts).length !== 2) throw new Error(`index.html must say ${scripts} once`);
const hashes = inlineScriptHashes(inline).map((hash) => `'${hash}'`);
html = html.replace(scripts, [scripts, ...hashes].join(" "));
await writeFile(`${outdir}/index.html`, html);

const findings = await verifySite(outdir, { base: "/paidia/", host: "none" });
if (findings.some(({ ok }) => !ok)) throw new Error(formatFindings(findings));
