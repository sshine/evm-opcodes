# A single dev shell. Built on `shellFor` so that `cabal build`/`cabal test`
# see the Haskell dependency set from Nix; the shared tooling (treefmt, hk,
# just) is added on top.
{ ... }:
{
  perSystem =
    { config, pkgs, ... }:
    let
      package = import ../default.nix { inherit pkgs; };
    in
    {
      devShells.default = pkgs.haskellPackages.shellFor {
        packages = _: [ (pkgs.haskell.lib.doBenchmark package) ];
        doBenchmark = true;

        nativeBuildInputs =
          (with pkgs.haskellPackages; [
            cabal-install
            haskell-language-server
            hlint
            ghcid
            hpack
            tasty-discover
            stack
          ])
          ++ [
            config.treefmt.build.wrapper
            config.hk-nix.hk
            pkgs.just
            pkgs.deadnix
          ];

        shellHook = config.hk-nix.shellHook;
      };
    };
}
