{
  description = "My personal blog";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    gitignore.url = "github:hercules-ci/gitignore.nix";
  };

  outputs = inputs @ {
    nixpkgs,
    flake-parts,
    gitignore,
    ...
  }:
    flake-parts.lib.mkFlake {inherit inputs;} {
      imports =
        map
        (fn: ./nix/modules/${fn})
        (builtins.attrNames (builtins.readDir ./nix/modules));

      systems = nixpkgs.lib.systems.flakeExposed;
    };
}
