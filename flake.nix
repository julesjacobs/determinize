{
  description = "Determinize: Lean implementation and checked certificates, paper (LaTeX) and browser simulator";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    import-tree.url = "github:denful/import-tree";
    # The in-browser playground framework that flake-modules/playground.nix builds the
    # simulator's language package with (lib.mkLanguage, lib.checkLanguage, lib.mkPlaygrounds).
    playgrounds = {
      url = "github:flgrubm/playgrounds";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-parts.follows = "flake-parts";
        import-tree.follows = "import-tree";
      };
    };
  };

  # Dendritic pattern: every .nix file under ./flake-modules is a flake-parts module
  # and is imported automatically. See https://github.com/mightyiam/dendritic
  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./flake-modules);
}
