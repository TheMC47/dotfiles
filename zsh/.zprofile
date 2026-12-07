#!/usr/bin/env sh

export PATH="$HOME/.local/bin:$PATH"

# ghcup (ghc, cabal, hls) for the whole session, not just interactive shells:
# xmonad recompiles through cabal when it restarts.
[ -f "$HOME/.ghcup/env" ] && . "$HOME/.ghcup/env"
