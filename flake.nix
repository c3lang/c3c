{
  description = "C3 compiler flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, ... }@inputs:
    {
      overlays = {
        default = inputs.nixpkgs.lib.composeExtensions
          (import ./nix/overlay)
          (_: prev: {
            # rev from Git is a flake-only feature
            c3c = prev.c3c.override { rev = self.rev or "unknown"; };
          });
        development = import ./nix/overlay/development.nix;
      };
    }
    // inputs.flake-utils.lib.eachDefaultSystem
      (system:
        let
          pkgs = import inputs.nixpkgs {
            inherit system;
            overlays = [
              self.overlays.default
              self.overlays.development
            ];
          };
        in {
          packages = {
            inherit (pkgs) c3c;

            default = self.packages.${system}.c3c;

            c3c-checks = self.packages.${system}.c3c.override {
              checks = true;
            };

            c3c-debug =  self.packages.${system}.c3c.override {
              debug = true;
            };

            c3c-debug-checks = self.packages.${system}.c3c.override {
              debug = true;
              checks = true;
            };
          };

          devShells = {
            default = pkgs.c3c-dev-shell;
          };
        }
      );
}
