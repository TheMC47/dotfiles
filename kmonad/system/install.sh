#!/usr/bin/env bash
# Install the kmonad udev rule and systemd template unit into /etc, then
# re-trigger udev so a kmonad instance starts for each matching keyboard.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)

sudo install -Dm644 "$here/etc/udev/rules.d/70-kmonad.rules" /etc/udev/rules.d/70-kmonad.rules
# The unit runs as root, so it can't use $HOME: fill in the installing user's.
# kmonad may live in /usr/bin (distro package) or /usr/local/bin (upstream
# release), so fill in wherever it is on PATH.
kmonad=$(command -v kmonad) || { echo "kmonad not found on PATH" >&2; exit 1; }
[ -f "$HOME/.config/kmonad/config.kbd" ] ||
    echo "warning: $HOME/.config/kmonad/config.kbd missing; run 'stow kmonad' first" >&2
sed -e "s|@HOME@|$HOME|g" -e "s|@KMONAD@|$kmonad|g" "$here/etc/systemd/system/global-kmonad@.service" |
    sudo install -Dm644 /dev/stdin /etc/systemd/system/global-kmonad@.service

sudo systemctl daemon-reload
sudo udevadm control --reload

# Stop running instances so devices that no longer match don't keep one.
sudo systemctl stop 'global-kmonad@*.service' || true
sudo udevadm trigger --action=add --subsystem-match=input

sleep 1
systemctl list-units --no-legend 'global-kmonad@*'
