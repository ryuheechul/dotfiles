# shared between nixos and nix-darwin; lives inside the darwin flake tree
# because a flake can only import files within its own source root (same
# reason as ../pkgs/custom/README.md); nix/nixos/modules/binary-caches.nix
# symlinks here for the nixos side
{ ... }:
{
  nix.settings = {
    # extra binary caches beyond the default cache.nixos.org; each
    # substituter needs its matching public key below, otherwise the daemon
    # rejects downloaded paths
    extra-substituters = [
      # numtide's cache (niks3): hosts numtide flake outputs like
      # llm-agents.nix that cache.nixos.org does not build
      "https://cache.numtide.com"
      # devenv's default pull cache: covers devenv-nixpkgs/rolling used by
      # `devenv shell` workspaces
      "https://devenv.cachix.org"
      # nix-community's cache: community flake outputs not built by
      # cache.nixos.org; like any substituter, only queried on local misses
      "https://nix-community.cachix.org"
    ];
    extra-trusted-public-keys = [
      # signs https://cache.numtide.com (cache is served by niks3)
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
      # signs https://devenv.cachix.org
      "devenv.cachix.org-1:w1cLUi8dv3hnoSPGAuibQv+f9TZLr6cv/Hm9XgU50cw="
      # signs https://nix-community.cachix.org
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
  };
}
