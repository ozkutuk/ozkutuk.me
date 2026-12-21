{
  perSystem = {
    self',
    pkgs,
    ...
  }: {
    devShells.default = pkgs.mkShellNoCC {
      inputsFrom = [self'.devShells.haskell];
      buildInputs = [
        pkgs.alejandra
        pkgs.nil
        pkgs.just
      ];
    };
  };
}
