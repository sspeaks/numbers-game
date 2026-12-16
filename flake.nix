{
  description = "Numbers game arithmetic solver";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      packages = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          hlib = pkgs.haskell.lib.compose;
          # gamma depends on continued-fractions, which nixpkgs marks broken.
          # Both compile; only their floating-point property tests fail.
          haskellPackages = pkgs.haskellPackages.override {
            overrides = self: super: {
              continued-fractions = hlib.dontCheck
                (hlib.doJailbreak (hlib.markUnbroken super.continued-fractions));
              gamma = hlib.dontCheck super.gamma;
            };
          };
          number-game = haskellPackages.callCabal2nix "number-game" ./. { };
        in
        {
          default = number-game;
          inherit number-game;
        });

      apps = forAllSystems (system:
        let
          package = self.packages.${system}.default;
        in
        {
          default = {
            type = "app";
            program = "${package}/bin/number-game";
          };
        });
    };
}
