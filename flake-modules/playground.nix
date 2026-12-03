# The simulator as a language package of github.com/flgrubm/playgrounds (sim/playground/): an
# editor with Lean's front end behind it (diagnostics, types and modes on hover, completion,
# signature help, definitions, references, rename and the inferred modes as inlay hints) and one
# output per concern, for any page.
#
#   packages.playground              the package, built by the playgrounds' lib.mkLanguage
#   packages.playgrounds             a directory to serve at /playgrounds/ with only this package
#   flakeModules.playgrounds         for a flake that imports playgrounds' flakeModules.default:
#                                    adds the package as `playgrounds.custom.determinize`, as
#                                    the playgrounds' guide (§6) has a project export its language
#   checks.playground-conformance    the playgrounds' conformance kit on the package
#   checks.playground-flake-module   a site that imports both modules serves the package
#
# A site that builds its playgrounds with flake-parts:
#
#   imports = [
#     inputs.playgrounds.flakeModules.default
#     inputs.determinize.flakeModules.playgrounds
#   ];
#
# and without: inputs.playgrounds.lib.mkPlaygrounds { pkgs; packages = [
# inputs.determinize.packages.${system}.playground ]; }. On a page:
#
#   <code-playground language="determinize">let x = uniform(0, 1) in x * x</code-playground>
{
  inputs,
  lib,
  withSystem,
  ...
}:
let
  inherit (inputs.playgrounds.lib) mkLanguage checkLanguage mkPlaygrounds;
  dir = ../sim/playground;
in
{
  # `withSystem` is this flake's, so the module reaches this flake's package from the site's.
  flake.flakeModules.playgrounds = {
    perSystem =
      { system, ... }:
      {
        playgrounds.custom.determinize = withSystem system ({ config, ... }: config.packages.playground);
      };
  };

  perSystem =
    {
      config,
      pkgs,
      system,
      ...
    }:
    let
      # The worker, the grammar and the examples, built as `npm run build:playground` builds them.
      workers = pkgs.stdenvNoCC.mkDerivation {
        name = "determinize-playground-workers";
        src = lib.fileset.toSource {
          root = ../.;
          fileset = lib.fileset.unions [
            ../sim/src
            ../sim/playground
            ../sim/package.json
            ../examples
          ];
        };
        nativeBuildInputs = [ pkgs.nodejs_latest ];
        buildPhase = ''
          runHook preBuild
          ln -s ${config.devShells.sim.npmDeps}/node_modules sim/node_modules
          node sim/playground/build.ts $out
          runHook postBuild
        '';
        dontInstall = true;
      };
    in
    {
      packages.playground = mkLanguage pkgs {
        id = "determinize";
        src = workers;
        source = lib.importJSON (dir + "/source.json");
      };

      packages.playgrounds = mkPlaygrounds {
        inherit pkgs;
        packages = [ config.packages.playground ];
      };

      checks.playground-flake-module =
        let
          site =
            inputs.flake-parts.lib.mkFlake
              {
                inputs = {
                  inherit (inputs) nixpkgs flake-parts;
                  self = {
                    outPath = ./.;
                    inputs = { };
                  };
                };
              }
              {
                systems = [ system ];
                imports = [
                  inputs.playgrounds.flakeModules.default
                  inputs.self.flakeModules.playgrounds
                ];
                perSystem._module.args.pkgs = pkgs;
              };
        in
        pkgs.runCommand "check-playground-flake-module" { nativeBuildInputs = [ pkgs.jq ]; } ''
          sorted() { jq -S '.packages | sort_by(.id)' "$1/index.json"; }
          diff <(sorted ${site.packages.${system}.playgrounds}) <(sorted ${config.packages.playgrounds})
          touch $out
        '';

      checks.playground-conformance = checkLanguage pkgs config.packages.playground {
        diagnostic.text = "let x = uniform(0, 1) in";
        # A program that Lean's parser rejects: every `change` output answers it with an error.
        invalid.text = "let x = uniform(0, 1) in";
        hover = {
          text = "let x = uniform(0, 1) in\nlet y = gaussian(x, 1) in\nx * y";
          line = 1;
          character = 9;
          contains = "Mode E";
        };
        completion = {
          text = "let speed = 1 in\nsp";
          line = 1;
          character = 2;
          label = "speed";
        };
      };
    };
}
