#!/bin/sh
# sh install.sh [PREFIX]
# Installs fortterm under PREFIX (~/.local), its desktop entry, and the helper
# through which XFCE can choose it as the terminal emulator.
set -eu
cd "$(dirname "$0")"
prefix=${1:-$HOME/.local}
FPM_FFLAGS="${FPM_FFLAGS:-} -O2" fpm install --prefix "$PWD/build/stage"
entries=$prefix/share/applications
helpers=$prefix/share/xfce4/helpers
mkdir -p "$prefix/bin" "$entries" "$helpers"
# A new file, not an overwrite: running windows keep their program.
cp build/stage/bin/fortterm "$prefix/bin/fortterm.new"
mv -f "$prefix/bin/fortterm.new" "$prefix/bin/fortterm"
sed "s|^Exec=.*|Exec=$prefix/bin/fortterm|" data/fortterm.desktop > "$entries/fortterm.desktop"
sed "s|^X-XFCE-Binaries=.*|X-XFCE-Binaries=$prefix/bin/fortterm;fortterm;|" \
    data/fortterm-helper.desktop > "$helpers/fortterm.desktop"
update-desktop-database "$entries" || :
