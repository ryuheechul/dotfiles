#!/usr/bin/env bash

## set path for nix otherwise tmux server can't access some binaries like `fpp`

if ! command -v nix >/dev/null 2>&1; then
  test -f ~/.nix-profile/etc/profile.d/nix.sh &&
    . ~/.nix-profile/etc/profile.d/nix.sh
fi

# try another way next
if ! command -v nix >/dev/null 2>&1; then
  test -f /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh &&
    . /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh
fi

# let brew (binaries) takes more priority then nix in case of apple silicon
if uname | xargs test "Darwin" = && uname -m | xargs test "arm64" =; then
  test -x /opt/homebrew/bin/brew && eval $(/opt/homebrew/bin/brew shellenv)
fi

SHELL=$(which zsh)
# set it `default` as default sessions name when no name is given
session_name="${1:-default}"

# warn before tmux prints an opaque failure and the session closes
if command -v infocmp >/dev/null 2>&1 && ! infocmp "${TERM}" >/dev/null 2>&1; then
  printf >&2 '\ntmux-attach-or-new: no terminfo entry found for TERM=%s\n' "${TERM:-unset}"
  printf >&2 '  TERMINFO=%s\n' "${TERMINFO:-unset}"
  printf >&2 '  TERMINFO_DIRS=%s\n' "${TERMINFO_DIRS:-unset}"
  printf >&2 '  sleeping 5s so the error stays visible...\n'
  sleep 5
  exit 1
fi

# recommended via https://stackoverflow.com/a/49134974/1570165
exec tmux -u new-session -A -s "${session_name}"
# adding `-u` for:
# - Write UTF-8 output to the terminal even if the first environment variable of LC_ALL, LC_CTYPE, or LANG that is set does not contain "UTF-8" or "UTF8".
#   - useful when something like Nerd Fonts are not rendering properly over SSH + (remote)TMUX
# - in case the mismatch between the client and server
