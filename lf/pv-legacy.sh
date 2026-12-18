#!/usr/bin/env bash

# https://github.com/gokcehan/lf/wiki/Previews

filename="$(basename "$1")"

EXT="${filename##*.}"
# lowercasing
# if this doesn't work check if you bash is old like 3.x on like on macOS
# then `$ brew install bash`
ext="${EXT,,}"

title() {
  echo '_'"${1}"'_ via **'"${2}"'**: `'"${3}"'`

---' | mdcat --ansi --columns "${4:-${COLUMNS:-80}}"
}

markdown-via-mdcat() {
  local columns="${2:-${COLUMNS:-80}}"
  title Markdown mdcat "${1}" "${columns}"
  mdcat --ansi --columns "${columns}" "$1"
}

org-via-gloworg() {
  function with-gloworg() {
    title Org gloworg "${1}"
    # ../bin/path/default/gloworg - pandoc org->gfm piped into glow
    gloworg "${1}"
  }

  with-gloworg "${1}"
}

zip-via-unzip() {
  function with-unzip() {
    title Zip unzip "${1}"
    unzip -l "${1}"
  }

  with-unzip "${1}"
}

image-via-viu() {
  with-viu() {
    title Image viu "${1}"
    viu -b "${1}"
  }

  with-viu "${1}"
}

image-via-libsixel() {
  with-libsixel() {
    title Image img2sixel "${1}"
    img2sixel "${1}"
  }

  with-libsixel "${1}"
}

# Function to check for Sixel support
has_sixel() {
  # rely on TERMINAL_SUPPORTS_SIXEL env var from ../zsh/my_addons/shell_ext
  test "${TERMINAL_SUPPORTS_SIXEL}" == "1" && command -v img2sixel >/dev/null && return 0
  return 1
}

show-image() {
  if has_sixel; then
    image-via-libsixel "${1}"
  else
    image-via-viu "${1}"
  fi
}

# via tree alias from my zsh
directory-via-tree() {
  echo "@ $(realpath "${1}")"
  title Directory "tree" "${1}"
  zsh -c "tree '${1}'"
}

file-via-bat() {
  paging_flag=''
  # if test -n "${LF_PV_WITH_PAGER}"; then
  #   # use bat-riffle if exist
  #   if test -n "$(command -v bat-riffle)"; then
  #     bat-riffle "${@}"; exit 0
  #   fi
  #
  #   # basically get rid of `--quit-if-one-screen` option
  #   BAT_PAGER="less --mouse"
  #
  #   # this might not be necessary as `auto` might still pick up paging
  #   # but nothing wrong to set it explicitly
  #   paging_flag='--paging=always'
  # fi

  bat ${paging_flag} --force-colorization "$@"
}

case "${ext}" in
md)
  markdown-via-mdcat "$@"
  ;;
org)
  org-via-gloworg "${1}"
  ;;
jpg | jpeg | png | gif | bmp)
  show-image "${1}"
  ;;
zip)
  zip-via-unzip "${1}"
  ;;
*)
  if test -d "${1}"; then
    directory-via-tree "${1}"
  else
    file-via-bat "${@}"
  fi
  ;;
esac
