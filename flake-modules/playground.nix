# The simulator as a language package of github.com/flgrubm/playgrounds (sim/playground/): an
# editor with Lean's front end behind it (diagnostics, types and modes on hover, completion,
# signature help, definitions, references and rename) and the outputs `run`, `determinized`,
# `steps`, `exact` and `chains`, for any page.
#
#   packages.playground              the package, built by the playgrounds' lib.mkLanguage
#   packages.playgrounds             a directory to serve at /playgrounds/ with only this package
#   checks.playground-conformance    the playgrounds' conformance kit on the package
#   flakeModules.playground          for a flake that imports playgrounds' flakeModules.default:
#                                    adds the package, as its `languages.<id>.enable` adds a
#                                    built-in language
#
# A site that builds its playgrounds with flake-parts:
#
#   imports = [
#     inputs.playgrounds.flakeModules.default
#     inputs.determinize.flakeModules.playground
#   ];
#
# and without: inputs.playgrounds.lib.mkPlaygrounds { pkgs; packages = [
# inputs.determinize.packages.${system}.playground ]; }. On a page:
#
#   <code-playground language="determinize">let x = uniform(0, 1) in x * x</code-playground>
{ inputs, lib, ... }:
let
  inherit (inputs.playgrounds.lib) mkLanguage checkLanguage mkPlaygrounds;
  dir = ../sim/playground;
in
{
  flake.flakeModules.playground =
    { flake-parts-lib, ... }:
    {
      options.perSystem = flake-parts-lib.mkPerSystemOption (
        { system, ... }:
        {
          config.playgrounds.custom.determinize = inputs.self.packages.${system}.playground;
        }
      );
    };

  perSystem =
    { config, pkgs, ... }:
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

      checks.playground-conformance = checkLanguage pkgs config.packages.playground {
        diagnostic.text = "let x = uniform(0, 1) in";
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
