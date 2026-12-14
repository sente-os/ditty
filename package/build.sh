#!/bin/bash
NAME=ditty VERSION=0.1.0 REVISION=1
SUMMARY="Ditty, a player that wears Winamp 2's skins"
DESCRIPTION="Plays the songs the system can read, MP3, AAC, FLAC, Ogg and \
WAV among them, in a skin of its own or any made for Winamp 2."
CATEGORIES="audio"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run on Haiku from sente-os/packages, which has lib.sh: this folder is its
# packages/ditty, and this repository its src/ditty.
ocaml_libraries
opam exec -- dune build --profile release bin/ditty.exe > "$WORK/build.log" 2>&1
APP=$STAGE$PREFIX/apps/Ditty
mkdir -p "$(dirname "$APP")"
cp _build/default/bin/ditty.exe "$APP"
chmod 755 "$APP"
rc -o "$WORK/Ditty.rsrc" "$REPO/packages/ditty/Ditty.rdef" \
	"$REPO/packages/ditty/Icon.rdef"
xres -o "$APP" "$WORK/Ditty.rsrc"
mimeset -f "$APP"

# Its item in Deskbar's tray, an add-on Deskbar loads, which Ditty adds as it
# starts and removes as it quits.
mkdir -p "$STAGE$PREFIX/data/Ditty"
g++ -O2 -shared -fPIC -Wall -Werror "-DITEM_CLASS=DittyItem${VERSION//./_}_$REVISION" \
	-o "$STAGE$PREFIX/data/Ditty/Deskbar item" \
	"$REPO/packages/ditty/DittyDeskbar.cpp" -lbe > "$WORK/deskbar.log" 2>&1

# The visualiser's styles.
cp visuals.zip "$STAGE$PREFIX/data/Ditty/Visuals.zip"
mkdir -p "$STAGE$PREFIX/data/Ditty/Visuals"
unzip -q visuals_pictures.zip -d "$STAGE$PREFIX/data/Ditty/Visuals"

MENU=$STAGE$PREFIX/data/deskbar/menu/Applications
mkdir -p "$MENU"
ln -s ../../../../apps/Ditty "$MENU/Ditty"
create_package lib:libcurl
