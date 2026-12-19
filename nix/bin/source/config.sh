# This file is expected to be sourced not executed

# see reference at https://nixos.org/manual/nix/stable/command-ref/conf-file.html

# making sure NIX_CONFIG exist especially `nix eval requires nix-command feature`
printenv NIX_CONFIG | grep nix-command >/dev/null ||
  export NIX_CONFIG='extra-experimental-features = nix-command flakes'

# avoid flake nixConfig prompts (e.g. llm-agents.nix repeats numtide cache
# settings already in binary-caches.nix)
#
# RISK: accept-flake-config lets any flake evaluated in this shell supply its
# own nixConfig such as extra-substituters and extra-trusted-public-keys;
# if the user is in trusted-users, the daemon will accept and fetch
# binaries from those. kept shell-scoped via NIX_CONFIG instead of system-wide
# nix.settings.accept-flake-config, but it still applies to all zsh and
# scripts sourcing this file; remove this block if that tradeoff is unwanted
printenv NIX_CONFIG | grep accept-flake-config >/dev/null ||
  export NIX_CONFIG="${NIX_CONFIG}
accept-flake-config = true"

# also run `nix config show` to see interpreted values

# if test "$(uname -s)" = "Darwin"; then
#   test "$(arch)" = "arm64" \
#     && export NIX_CONFIG="${NIX_CONFIG}
# extra-platforms = x86_64-darwin aarch64-darwin"
# fi
# turn off above as `nix show-config | grep platform` already shows the value below
# extra-platforms = x86_64-darwin
