{
  description = "Development shell";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfree = true;
          };
        in
        {
          default = pkgs.mkShell {
            name = "frama-c";

            hardeningDisable = [ "fortify" ];

            packages = [
              pkgs.cmake
              pkgs.frama-c
              pkgs.frama-c-gui
              pkgs.z3
              pkgs.alt-ergo
              pkgs.gcc
              pkgs.gnumake
              pkgs.gmp
              pkgs.pkg-config
              pkgs.python314
              pkgs.python314Packages.pytest
              pkgs.python314Packages.hypothesis
              pkgs.cbmc
              pkgs.graphviz
            ];
          };
        });
    };
}
