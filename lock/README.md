# lock

Screen locking for the xmonad session.

- `.local/bin/lockscreen`: i3lock-color over a blurred copy of the
  wallpaper (cached in `~/.cache/lockscreen`), with the Catppuccin Frappé
  colors.
- `~/.xprofile` (in `X/`) starts `xss-lock`, which runs `lockscreen` when X
  reports the session idle (the server's screensaver timer, `xset s`) and
  before suspend or lid close.
- xmonad's `M-S-s` and Lock in the rofi power menu run `loginctl
  lock-session`; logind asks xss-lock to lock.

Plasma sessions skip all of this and use Plasma's own locker.

## Setting up

```sh
lock/install-i3lock-color.sh   # sudo; builds i3lock-color on Debian
stow lock
```
