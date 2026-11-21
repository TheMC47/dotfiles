#!/usr/bin/env bash
# First build of the config on a new machine. It produces
# ~/.xmonad/xmonad-x86_64-linux, which ~/.local/bin/xmonad points to; after
# that, `xmonad --recompile` (or M-C-q) takes over.
set -euo pipefail

for dir in ~/projects/xmonad ~/projects/xmonad-contrib; do
    [ -d "$dir" ] || { echo "missing $dir: clone it first (see README)" >&2; exit 1; }
done
command -v cabal >/dev/null ||
    { echo "cabal not on PATH: install ghcup, then log in again" >&2; exit 1; }

cd ~/.xmonad
[ -e "${CABAL_DIR:-$HOME/.cabal}/packages/hackage.haskell.org/01-index.tar" ] || cabal update
cabal build
install -m755 "$(cabal -v0 list-bin .)" xmonad-x86_64-linux
echo "built ~/.xmonad/xmonad-x86_64-linux"
