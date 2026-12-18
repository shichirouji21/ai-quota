{
  description = "Nokori Meter: remaining AI quota and personal spend for Codex, GitHub Copilot and Claude";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    # The pinned nixpkgs no longer supports x86_64-darwin.
    flake-utils.lib.eachSystem [ "aarch64-darwin" "x86_64-linux" "aarch64-linux" ] (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        nokori = import ./nix/package.nix { inherit pkgs; };
      in
      {
        packages.default = nokori.package;

        apps.default = {
          type = "app";
          program = "${nokori.package}/bin/nokori";
          meta.description = "Show remaining AI quota and personal spend";
        };

        devShells.default = pkgs.mkShell {
          packages = [ nokori.developmentGhc pkgs.cabal-install ];
        };

        # The package build runs the test suite.
        checks.default = nokori.package;
      });
}
