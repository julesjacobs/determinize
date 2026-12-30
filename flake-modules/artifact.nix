# The command that builds the anonymized archive of the checkout it runs in, with the simulator of
# simulator.nix:
#
#   nix run .#artifact -- --out ZIP --docs DIR
#
# It passes its arguments on to artifact/build.py. An app and not a package, as the archive takes
# what a Nix build doesn't see: the repository's commits, for which the script searches the archive,
# and the API documentation, which Lake renders from an earlier rendering's files.
{
  perSystem =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      apps.artifact = {
        type = "app";
        program = lib.getExe (
          pkgs.writeShellApplication {
            name = "determinize-artifact";
            runtimeInputs = [
              pkgs.git
              pkgs.python3
            ];
            text = ''
              root="$(git rev-parse --show-toplevel)"
              exec python3 "$root/artifact/build.py" --sim ${config.packages.simulator-disk} "$@"
            '';
          }
        );
        meta.description = "Builds the anonymized archive for the paper's review";
      };
    };
}
