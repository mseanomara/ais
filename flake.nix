{
  description = "AIS decoder";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      packageNames = [
        "braille-canvas"
        "geo"
        "ais"
        "ais-tui"
        "ais-cli"
      ];

      hsPkgs =
        pkgs:
        pkgs.haskell.packages.ghc912.extend (
          _: super: nixpkgs.lib.genAttrs packageNames (name: super.callCabal2nix name (./. + "/${name}") { })
        );
    in
    {
      formatter = forAllSystems (pkgs: pkgs.nixfmt);

      packages = forAllSystems (pkgs: rec {
        ais = pkgs.haskell.lib.generateOptparseApplicativeCompletions [ "ais" ] (
          (hsPkgs pkgs).ais-cli
        );
        default = ais;
      });

      devShells = forAllSystems (pkgs: {
        default = (hsPkgs pkgs).shellFor {
          packages = p: map (name: p.${name}) packageNames;
          nativeBuildInputs = [
            (hsPkgs pkgs).cabal-install
            pkgs.haskellPackages.cabal-fmt
            pkgs.rtl-ais
          ];
        };
      });
    };
}
