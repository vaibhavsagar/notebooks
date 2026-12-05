{ system ? builtins.currentSystem }:
let
  pkgs = import ../pkgs.nix;
  overlay = sel: sup: {
    nix-filter = import pkgs.nix-filter;
    haskell = sup.haskell // {
      packages = sup.haskell.packages // {
        ghc912 = sup.haskell.packages.ghc912.override (old: {
          overrides = sel.lib.composeExtensions (old.overrides or (_: _: {})) (self: super: {
            # overly restrictive upper bound on `containers`
            mono-traversable-keys = sup.haskell.lib.doJailbreak super.mono-traversable-keys;
          });
        });
      };
    };
  };
  nixpkgs = (import pkgs.nixpkgs { inherit system; overlays = [ overlay ]; config.allowBroken = true; });
  jupyterlab = nixpkgs.python3.withPackages (ps: [ ps.jupyterlab ps.notebook ]);
in nixpkgs.callPackage "${pkgs.ihaskell}/nix/release.nix" { compiler = "ghc912"; }{
  extraEnvironmentBinaries = [ jupyterlab ];
  packages = self: with self; [ bv-little unordered-containers ];
}
