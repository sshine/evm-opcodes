# Git hooks via hk-nix. The devshell puts `config.hk-nix.hk` on PATH — hk with
# the generated config baked in as HK_FILE — and the devshell startup hook
# installs the git hooks from it (see devshell.nix). Nothing is written into
# the working tree.
{ inputs, ... }:
{
  imports = [ inputs.hk-nix.flakeModules.default ];

  perSystem =
    {
      config,
      pkgs,
      lib,
      ...
    }:
    let
      treefmt = lib.getExe config.treefmt.build.wrapper;
    in
    {
      hk-nix.settings.hooks = {
        "pre-commit" = {
          fix = true;
          stash = "git";
          steps.treefmt = {
            check = "${treefmt} --fail-on-change --no-cache {{files}}";
            fix = "${treefmt} {{files}}";
          };
        };

        "pre-push".steps = {
          deadnix = {
            glob = "*.nix";
            check = "${lib.getExe pkgs.deadnix} --fail {{files}}";
          };
          hlint = {
            glob = "*.hs";
            check = "${lib.getExe pkgs.hlint} {{files}}";
          };
          clippy = {
            check = "cargo clippy --all-targets --all-features -- -D warnings";
          };
          # hpack regeneration + Haskell/Rust version equality (see scripts/).
          version-sync = {
            check = "bash scripts/check-sync.sh";
          };
        };
      };
    };
}
