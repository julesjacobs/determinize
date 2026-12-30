#!/usr/bin/env bash
# Repository build, test, and theorem-axiom checks.
#
#   check.sh [--quiet] AREA...      AREA in: sim bundle playground site tex lean det artifact
#   check.sh --changed              pick areas from `git status` (what the Stop hook does)
#   check.sh --all                  builds, full corpus/certificates, simulator, bundle, the
#                                   playground package, site, paper and the anonymized archive
#
# Exit 0 = all selected checks passed, 1 = at least one failed. A human-readable
# summary goes to stdout; the last ~40 lines of any failing tool go there too, after the
# details of each failed browser test.
set -uo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=tools/dev-shell.sh
source "$ROOT/tools/dev-shell.sh"
cd "$ROOT"
# A Nix dev shell exports $out. Here it holds the output of a tool, which must not reach the
# environment of the tools started after it: one longer than 128 KiB makes every exec fail.
export -n out

areas=()
quiet=0
while [[ $# -gt 0 ]]; do
  case "$1" in
    --quiet) quiet=1 ;;
    --all) areas+=(lean det sim bundle playground site tex artifact) ;;
    --changed)
      changed="$(git status --porcelain --untracked-files=all | cut -c4-)"
      grep -qE '^(check\.sh|tools/dev-shell\.sh)$' <<<"$changed" && areas+=(lean det sim bundle playground site tex artifact)
      # The simulator's toolchain: the flake, which pins Node.js, and the sim shell.
      toolchain='^flake\.(nix|lock)$|^flake-modules/(systems|devshells/sim)\.nix$'
      # Any file under sim/; its build and test outputs are ignored, so git status lists none of them.
      grep -qE "^sim/|^(tests|examples)/|$toolchain" <<<"$changed" && areas+=(sim)
      grep -qE "^sim/(src|test)/|^sim/build\.|^sim/(package(-lock)?|tsconfig)\.json|^sim/index\.html|^examples/|$toolchain" <<<"$changed" && areas+=(bundle)
      # The playground package: the simulator's sources, its own files and its flake module.
      grep -qE "^sim/(src|playground)/|^sim/(package(-lock)?|tsconfig)\.json|^examples/|^flake-modules/playground\.nix$|$toolchain" <<<"$changed" && areas+=(playground)
      # site/status.py writes the README's status chips in pages.yml, and the tests of det test it.
      grep -qE "^site/|^sim/|^examples/|^flake-modules/(devshells/site|playground|simulator)\.nix$|$toolchain" <(grep -vxF site/status.py <<<"$changed") && areas+=(site)
      # The landing page's quotes link names declared in the Lean modules outside Proof.
      grep -E '^lean/Determinize(\.lean|/.*\.lean)$' <<<"$changed" | grep -qvE '^lean/Determinize/Proof/' && areas+=(site)
      grep -qE '^tex/.*\.(tex|bib|cls|bst|sty|py)$' <<<"$changed" && areas+=(tex)
      # The paper's Lean links name lines of these Lean files.
      grep -qxFf <(grep -oE 'lean/[^{}]+\.lean' tex/lean-links.tex) <<<"$changed" && areas+=(tex)
      grep -qE '^lean/.*\.lean$|^lean/(lakefile\.toml|lean-toolchain|lake-manifest\.json)$' <<<"$changed" && areas+=(lean)
      grep -qE '^tests/|^examples/|^tools/|^(test|run)\.sh$|^lean/test\.sh$|^site/status\.py$' <<<"$changed" && areas+=(det)
      grep -qE '^artifact/|^sim/e2e/artifact\.spec\.ts$|^flake-modules/(artifact|playground|simulator)\.nix$' <<<"$changed" && areas+=(artifact)
      ;;
    sim|bundle|playground|site|tex|lean|det|artifact) areas+=("$1") ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
  shift
done
[[ ${#areas[@]} -eq 0 ]] && exit 0
# de-duplicate, keep order
unique_areas=()
while IFS= read -r area; do unique_areas+=("$area"); done < <(printf '%s\n' "${areas[@]}" | awk '!seen[$0]++')
areas=("${unique_areas[@]}")

fail=0
report() { # name status detail
  printf '%s: %s\n' "$1" "$2"
  [[ -n "${3:-}" ]] && printf '%s\n' "$3"
}
tail_of() { tail -n 40; }
# Playwright's line reporter prints a failed test's details as it fails, before the tests that
# follow it: from "  N) title" to the next progress line "[n/N]".
playwright_failures() { awk '/^\[[0-9]+\/[0-9]+\] /{show=0} /^  [0-9]+\) /{show=1} show'; }

for area in "${areas[@]}"; do
  case "$area" in
    sim)
      out="$(cd sim && in_shell sim biome ci --colors=off . 2>&1)"
      if [[ $? -eq 0 ]]; then report sim "biome ci OK"
      else fail=1; report sim "biome ci FAILED (cd sim && biome check --write . applies the safe fixes)" "$(tail_of <<<"$out")"; fi
      out="$(cd sim && in_shell sim npm run typecheck 2>&1)"
      if [[ $? -eq 0 ]]; then report sim "npm run typecheck OK"
      else fail=1; report sim "npm run typecheck FAILED" "$(tail_of <<<"$out")"; fi
      out="$(cd sim && in_shell sim npm test 2>&1)"
      if [[ $? -eq 0 ]]; then report sim "npm test OK ($(grep -oE 'pass [0-9]+' <<<"$out" | head -1))"
      else fail=1; report sim "npm test FAILED" "$(grep -vE '^\s*(at |\||ℹ (start|duration|suites|cancelled|skipped|todo))' <<<"$out" | tail_of)"; fi
      ;;
    bundle)
      out="$(cd sim && in_shell sim npm run build 2>&1)"
      if [[ $? -eq 0 ]]; then report bundle "npm run build OK"
      else fail=1; report bundle "npm run build FAILED" "$(tail_of <<<"$out")"; fi
      ;;
    playground)
      # The language package for github.com/paidia-dev/paidia, built and checked by its
      # conformance kit, and the flake module that adds it to a site (flake-modules/playground.nix);
      # this area needs Nix.
      if ! command -v nix >/dev/null; then fail=1; report playground "FAILED: needs Nix"; continue; fi
      system="$(nix eval --raw --impure --expr builtins.currentSystem)"
      out="$(nix build --no-link -L ".#checks.$system.playground-conformance" \
        ".#checks.$system.playground-flake-module" 2>&1)"
      if [[ $? -eq 0 ]]; then report playground "conformance kit and flake module OK"
      else fail=1; report playground "conformance kit or flake module FAILED" "$(grep -E '^(FAIL|error)' <<<"$out" | tail_of)"; fi
      ;;
    site)
      # The site's scripts and CSS, its quotes of the theorems, then the site as pages.yml
      # assembles it with the simulator that the flake builds, without the documentation and the
      # paper, in a browser and for its links; this area needs Nix.
      if ! command -v nix >/dev/null; then fail=1; report site "FAILED: needs Nix"; continue; fi
      out="$(cd site && in_shell site biome ci --colors=off . 2>&1 && in_shell site tsc -p tsconfig.json 2>&1 \
        && in_shell site node theorems.mts --check 2>&1)"
      if [[ $? -eq 0 ]]; then report site "biome ci, tsc and the theorem quotes OK"
      else fail=1; report site "biome ci, tsc or the theorem quotes FAILED" "$(tail_of <<<"$out")"; fi
      out="$({ sim="$(nix build -L --no-link --print-out-paths .#simulator)" && rm -rf _preview \
        && site/assemble.sh --out _preview/determinize --sim "$sim"; } 2>&1)"
      if [[ $? -ne 0 ]]; then fail=1; report site "assembling _preview FAILED" "$(tail_of <<<"$out")"
      else
        out="$(cd sim && in_shell site playwright test --reporter=line 2>&1)"
        if [[ $? -eq 0 ]]; then report site "playwright test OK ($(grep -oE '[0-9]+ passed' <<<"$out" | tail -1))"
        else
          fail=1
          out="$(grep -v '^\[WebServer\]' <<<"$out")"
          report site "playwright test FAILED" "$(playwright_failures <<<"$out"; tail_of <<<"$out")"
        fi
        out="$(in_shell site html-validate site 2>&1)"
        if [[ $? -eq 0 ]]; then report site "html-validate OK"
        else fail=1; report site "html-validate FAILED" "$(tail_of <<<"$out")"; fi
        out="$(in_shell site lychee --offline --no-progress --include-verbatim --include-fragments \
          --root-dir "$ROOT/_preview" \
          --exclude '^file://.*/_preview/determinize/docs(/|$)' _preview 2>&1)"
        if [[ $? -eq 0 ]]; then report site "lychee --offline OK (docs/ excluded: the preview has none)"
        else fail=1; report site "lychee --offline FAILED" "$(tail_of <<<"$out")"; fi
      fi
      ;;
    tex)
      out="$(python3 tex/check-lean-links.py 2>&1)"
      if [[ $? -eq 0 ]]; then report tex "check-lean-links.py OK" "$(sed 1d <<<"$out")"
      else fail=1; report tex "check-lean-links.py FAILED" "$(tail_of <<<"$out")"; fi
      out="$(cd tex && in_shell tex latexmk -pdf -interaction=nonstopmode -file-line-error -silent main.tex 2>&1)"
      rc=$?
      log="tex/main.log"
      errors="$(grep -E '^(! |\./.*\.tex:[0-9]+: )' "$log" 2>/dev/null | head -20)"
      undefined="$(grep -E "LaTeX Warning: (Reference|Citation) .* undefined" "$log" 2>/dev/null | sort -u | head -20)"
      multiply="$(grep -E "multiply[- ]defined" "$log" 2>/dev/null | sort -u | head -10)"
      overfull="$(grep -c '^Overfull' "$log" 2>/dev/null || true)"
      if [[ $rc -ne 0 || -n "$errors" || -n "$undefined" ]]; then
        fail=1
        report tex "latexmk FAILED (exit $rc)" "${errors}${errors:+$'\n'}${undefined}"
        [[ -n "$out" ]] && printf '%s\n' "$(tail -n 15 <<<"$out")"
      else
        report tex "latexmk OK (overfull boxes: $overfull)"
      fi
      [[ -n "$multiply" ]] && report tex "warning: multiply-defined labels" "$multiply"
      ;;
    lean)
      # Never let lake compile Mathlib from source (hours): require the downloaded cache first.
      if [[ ! -d lean/.lake/packages/mathlib/.lake/build ]]; then
        fail=1; report lean "Mathlib cache not fetched: run 'cd lean && lake exe cache get' (downloads prebuilt .olean files, once), then 'lake build'"
      else
        # The formalization is complete: any warning (a `sorry` included) fails the build, and
        # Theorems.lean fails it unless every theorem is proved using the standard axioms only and
        # its statement relies on Proof only for proofs.
        out="$(cd lean && in_shell lean lake build --wfail 2>&1)"
        if [[ $? -eq 0 ]]; then
          report lean "lake build --wfail OK ($(grep -oE '[0-9]+ theorems proved' <<<"$out"); $(grep -oE 'statements rely on [0-9]+ declarations other than proofs, none from Proof' <<<"$out"))"
        else fail=1; report lean "lake build --wfail FAILED" "$(grep -vE '^(✔|⚠) \[' <<<"$out" | tail_of)"; fi
      fi
      ;;
    det)
      # test.sh starts with `lake build`, which must not compile Mathlib either (see lean).
      if [[ ! -d lean/.lake/packages/mathlib/.lake/build ]]; then
        fail=1; report det "Mathlib cache not fetched: run 'cd lean && lake exe cache get' (downloads prebuilt .olean files, once), then './test.sh --all'"
      else
        out="$(in_shell lean ./test.sh --all 2>&1)"
        if [[ $? -ne 0 ]]; then fail=1; report det "test.sh FAILED" "$(tail_of <<<"$out")"
        # Whether test.sh had STORM_PYTHON, which the lean shell sets on Linux.
        elif [[ -n "$(in_shell lean printenv STORM_PYTHON)" ]]; then
          report det "Lean corpus and certificate tests passed, including real Storm comparisons"
        else
          report det "Lean corpus and certificate tests passed; real Storm skipped (STORM_PYTHON is not set)"
        fi
      fi
      ;;
    artifact)
      # The anonymized archive, as artifact.yml builds and checks it, from the simulator that the
      # flake builds and the documentation that `lake build Determinize:docs` in lean/docbuild
      # renders, which may be of other Lean sources; this area needs Nix.
      if ! command -v nix >/dev/null; then fail=1; report artifact "FAILED: needs Nix"; continue; fi
      docs=lean/docbuild/.lake/build/doc
      if [[ ! -f "$docs/Determinize.html" ]]; then
        report artifact "skipped: no documentation in $docs ('cd lean/docbuild && lake build Determinize:docs' renders it)"
      else
        out="$(rm -rf _artifact \
          && nix run -L .#artifact -- --out _artifact/determinize-artifact.zip --docs "$docs" --allow-stale-docs 2>&1 \
          && python3 -m zipfile -e _artifact/determinize-artifact.zip _artifact/unpacked 2>&1)"
        if [[ $? -ne 0 ]]; then fail=1; report artifact "artifact/build.py FAILED" "$(tail_of <<<"$out")"
        else
          out="$(cd sim && ARTIFACT_DIR="$ROOT/_artifact/unpacked/determinize-artifact" \
            in_shell site playwright test e2e/artifact.spec.ts --reporter=line 2>&1)"
          if [[ $? -eq 0 ]]; then report artifact "artifact/build.py and the browser tests from disk OK (_artifact/determinize-artifact.zip)"
          else fail=1; report artifact "playwright test e2e/artifact.spec.ts FAILED" "$(playwright_failures <<<"$out"; tail_of <<<"$out")"; fi
        fi
      fi
      ;;
  esac
done
exit $fail
