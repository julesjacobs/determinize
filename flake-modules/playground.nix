# The simulator as a language package of github.com/paidia-dev/paidia (sim/playground/): an editor
# with Lean's front end behind it (diagnostics, types and modes on hover, completion, signature
# help, definitions, references, rename and the inferred modes as inlay hints) and one output per
# concern, for any page. The simulator's own page shows this package too (simulator.nix).
#
#   packages.playground              the package, built by paidia's lib.mkLanguage
#   packages.playgrounds             a directory to serve at /paidia/ with only this package
#   flakeModules.paidia              for a flake that imports paidia's flakeModules.default: adds
#                                    the package as `paidia.languages.determinize`
#   checks.playground-conformance    paidia's conformance kit on the package, with the options of
#                                    sim/playground/kit.json
#   checks.playground-flake-module   a site that imports both modules serves the package
#
# A site that builds its playgrounds with flake-parts:
#
#   imports = [
#     inputs.paidia.flakeModules.default
#     inputs.determinize.flakeModules.paidia
#   ];
#
# and without: inputs.paidia.lib.mkPlaygrounds pkgs { packages = [
# inputs.determinize.packages.${system}.playground ]; }. On a page:
#
#   <paidia-playground language="determinize">let x = uniform(0, 1) in x * x</paidia-playground>
{ inputs, lib, ... }:
let
  inherit (inputs.paidia.lib)
    mkLanguage
    mkLanguageModule
    mkPlaygrounds
    checkFlakeModule
    checkLanguage
    ;
  dir = ../sim/playground;
in
{
  flake.flakeModules.paidia = mkLanguageModule {
    id = "determinize";
    package = pkgs: inputs.self.packages.${pkgs.stdenv.hostPlatform.system}.playground;
  };

  perSystem =
    { config, pkgs, ... }:
    let
      # The workers, the grammar and the examples, built as `npm run build:playground` builds them.
      workers = pkgs.stdenvNoCC.mkDerivation {
        name = "determinize-playground-workers";
        src = lib.fileset.toSource {
          root = ../.;
          fileset = lib.fileset.unions [
            ../sim/src
            ../sim/playground
            ../sim/package.json
            ../sim/tsconfig.json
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
        src = workers;
        # Shiki, which compiles the grammar, from the simulator's packages instead of paidia's own.
        nodeModules = config.devShells.sim.npmDeps;
        source = lib.importJSON (dir + "/source.json");
      };

      packages.playgrounds = mkPlaygrounds pkgs { packages = [ config.packages.playground ]; };

      checks.playground-conformance = checkLanguage pkgs config.packages.playground (
        lib.importJSON (dir + "/kit.json")
      );

      checks.playground-flake-module = checkFlakeModule pkgs {
        module = inputs.self.flakeModules.paidia;
        id = "determinize";
      };
    };
}
