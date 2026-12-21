{inputs, ...}: {
  perSystem = {
    config,
    self',
    inputs',
    pkgs,
    system,
    ...
  }: let
    inherit (inputs.gitignore.lib) gitignoreSource;
    overlay = self: super: {
      ozkutuk-blog = self.callCabal2nix "ozkutuk-blog" (gitignoreSource ../../.) {};
    };
    haskellPackages' = pkgs.haskellPackages.extend overlay;
  in {
    packages.ozkutuk-blog = pkgs.haskell.lib.justStaticExecutables (haskellPackages'.ozkutuk-blog);
    packages.default = self'.packages.ozkutuk-blog;

    devShells.haskell = haskellPackages'.shellFor {
      packages = p: [p.ozkutuk-blog];
      buildInputs = with haskellPackages'; [
        cabal-install
        haskell-language-server
        fourmolu

        (pkgs.python3.withPackages (p: [
          # Compressing fonts.
          p.brotli
          p.fonttools
          p.beautifulsoup4
        ]))

        pkgs.deno
      ];
      withHoogle = true;
    };
  };
}
