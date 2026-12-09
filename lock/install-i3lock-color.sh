#!/usr/bin/env bash
# Install i3lock-color (the locker behind ~/.local/bin/lockscreen) and xss-lock
# (which runs it on idle and before suspend; started from ~/.xprofile), and
# ImageMagick, which lockscreen uses to blur the wallpaper.
# Arch packages all three. Debian has no i3lock-color, only plain i3lock, so
# i3lock-color is built from a release tag into /usr/local; its PAM file goes
# to /etc/pam.d/i3lock, where PAM looks for it.
set -euo pipefail

tag=2.13.c.5

if command -v pacman >/dev/null; then
    sudo pacman -S --needed i3lock-color xss-lock imagemagick
    exit
fi

sudo apt install --no-install-recommends xss-lock imagemagick git autoconf automake gcc make \
    pkg-config libpam0g-dev libcairo2-dev libfontconfig1-dev \
    libxcb-composite0-dev libev-dev libx11-xcb-dev libxcb-xkb-dev \
    libxcb-xinerama0-dev libxcb-randr0-dev libxcb-image0-dev libxcb-util0-dev \
    libxcb-xrm-dev libxkbcommon-dev libxkbcommon-x11-dev libjpeg-dev libgif-dev

src=$(mktemp -d)
trap 'rm -rf "$src"' EXIT
git clone -q --depth 1 -b "$tag" https://github.com/Raymo111/i3lock-color.git "$src"
cd "$src"
autoreconf -fi
mkdir build && cd build
../configure --prefix=/usr/local --sysconfdir=/etc
make -j"$(nproc)"
sudo make install
echo "installed $(/usr/local/bin/i3lock --version 2>&1 | head -1)"
