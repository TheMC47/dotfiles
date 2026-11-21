#!/usr/bin/env bash
# Install the XMonad session entry so the display manager offers it.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)

sudo install -Dm644 "$here/usr/local/share/xsessions/xmonad.desktop" \
    /usr/local/share/xsessions/xmonad.desktop
