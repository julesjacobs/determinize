# The simulator's page (sim/) with the language package of playground.nix, as it is published:
#
#   packages.simulator        for a server: the page of the project site, under sim/
#   packages.simulator-disk   for a page opened from disk: the one that the anonymized archive ships
#
# Both have the same features; sim/build.ts says how their files differ. `npm run build` and
# `npm run build:disk` in sim/ write the same files.
{ inputs, lib, ... }:
{
  perSystem =
    { config, pkgs, ... }:
    let
      npm = (lib.importJSON ../sim/package-lock.json).packages."node_modules/@paidia/core".version;
      flake = (lib.importJSON "${inputs.paidia}/package.json").paidia.version;

      # npm's paidia shows the page's language package, which the flake's paidia builds: both have to
      # be of one release.
      page =
        {
          name,
          flags ? [ ],
          dist,
        }:
        assert lib.assertMsg (npm == flake) ''
          sim/package-lock.json has paidia ${npm}, but flake.lock has ${flake}. Run
          nix flake update paidia, and in sim/
          npm install @paidia/core@latest @paidia/protocol@latest @paidia/worker@latest'';
        pkgs.stdenvNoCC.mkDerivation {
          inherit name;
          src = lib.fileset.toSource {
            root = ../.;
            fileset = lib.fileset.unions [
              ../sim/src
              ../sim/build.ts
              ../sim/index.html
              ../sim/styles.css
              ../sim/package.json
              ../sim/tsconfig.json
              ../examples
              ../site/tokens.css
              ../site/fonts
            ];
          };
          nativeBuildInputs = [ pkgs.nodejs_latest ];
          buildPhase = ''
            runHook preBuild
            cd sim
            ln -s ${config.devShells.sim.npmDeps}/node_modules node_modules
            node build.ts --language ${config.packages.playground} ${lib.escapeShellArgs flags}
            runHook postBuild
          '';
          installPhase = ''
            runHook preInstall
            cp -R ${dist} $out
            runHook postInstall
          '';
          dontFixup = true;
        };
    in
    {
      packages.simulator = page {
        name = "determinize-simulator";
        dist = "dist";
      };

      packages.simulator-disk = page {
        name = "determinize-simulator-disk";
        flags = [ "--disk" ];
        dist = "dist-disk";
      };
    };
}
