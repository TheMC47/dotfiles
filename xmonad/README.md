# xmonad

- `.xmonad/`: the config, built with cabal against the local checkouts in
  `~/projects` (see `cabal.project`; comment a path out to use Hackage).
- `.local/bin/xmonad`: symlink to the compiled config
  (`~/.xmonad/xmonad-x86_64-linux`). The compiled config is a complete xmonad,
  so this is the only `xmonad` on PATH: login, `--recompile`, `--restart` and
  M-C-q all go through it. No distro xmonad package needed.
- `system/`: the display-manager session entry (`Exec=xmonad`), installed into
  `/usr/local` with `system/install.sh` (stow ignores this directory).
- `bootstrap.sh`: first build on a new machine, before the symlink has a target.

## How it starts

The display manager runs `xmonad` through a login shell, so `~/.zprofile` has
put ghcup (`ghc`, `cabal`) and `~/.local/bin` on PATH. xmonad runs `cabal build`
(a no-op when nothing changed) and execs `~/.xmonad/xmonad-x86_64-linux`. A
restart re-execs `xmonad` from PATH, which is the same path again.

The GHC is whatever ghcup has set, never pinned in `cabal.project`, so HLS
(which needs a binary for the exact GHC version) keeps working after
`ghcup install ghc/hls recommended --set`.

## Setting up a new machine

```sh
# toolchain (then log out and in, so .zprofile puts it on PATH)
ghcup install ghc recommended --set
ghcup install hls recommended --set

# sources the config builds against
git clone -b dotfiles git@github.com:TheMC47/xmonad.git ~/projects/xmonad
git clone -b dynamic-geometry git@github.com:TheMC47/xmonad-contrib.git ~/projects/xmonad-contrib

cd ~/dotfiles
stow zsh X xmonad lock
lock/install-i3lock-color.sh  # sudo; the screen locker (see lock/README.md)
xmonad/bootstrap.sh        # builds all of xmonad-contrib: a few minutes
xmonad/system/install.sh   # sudo; then pick "XMonad" at the login screen
```
