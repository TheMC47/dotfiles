#!/usr/bin/env sh

export PATH=/home/yecinem/.local/bin:$PATH

# ghcup (ghc, cabal, hls) for the whole session, not just interactive shells:
# xmonad recompiles through cabal when it restarts.
[ -f "$HOME/.ghcup/env" ] && . "$HOME/.ghcup/env"

if [ -z "$DISPLAY" ] && [ "$XDG_VTNR" = 1 ]; then
  exec startx
fi
