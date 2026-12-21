{inputs, ...}: {
  perSystem = {
    self',
    pkgs,
    ...
  }: {
    packages.website = pkgs.stdenvNoCC.mkDerivation {
      name = "website";
      src = inputs.gitignore.lib.gitignoreSource ../../.;

      # Following attributes are adapted from github:rpearce/hakyll-nix-template,
      # which in turn mentions:
      #
      # LANG and LOCALE_ARCHIVE are fixes pulled from the community:
      #   https://github.com/jaspervdj/hakyll/issues/614#issuecomment-411520691
      #   https://github.com/NixOS/nix/issues/318#issuecomment-52986702
      #   https://github.com/MaxDaten/brutal-recipes/blob/source/default.nix#L24
      LANG = "en_US.UTF-8";
      LOCALE_ARCHIVE =
        pkgs.lib.optionalString
        (pkgs.stdenvNoCC.buildPlatform.libc == "glibc")
        "${pkgs.glibcLocales}/lib/locale/locale-archive";

      nativeBuildInputs = [pkgs.deno];

      buildPhase = ''
        ${self'.packages.ozkutuk-blog}/bin/ozkutuk-blog build --verbose
      '';

      installPhase = ''
        mkdir -p "$out/dist"
        cp -r _site/. "$out/dist"
      '';
    };
  };
}
