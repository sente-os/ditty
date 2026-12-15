#!/bin/bash
NAME=ditty VERSION=0.1.0 REVISION=1
SUMMARY="Ditty, a player that wears Winamp 2's skins"
DESCRIPTION="Plays the songs the system can read, MP3, AAC, FLAC, Ogg and \
WAV among them, in a skin of its own or any made for Winamp 2."
CATEGORIES="audio"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/ditty, and this repository its src/ditty.
ocaml_program bin/ditty.exe apps/Ditty Ditty.rdef Icon.rdef

# Its item in Deskbar's tray, an add-on Deskbar loads, which Ditty adds as it
# starts and removes as it quits.
cxx_addon "data/Ditty/Deskbar item" \
	"-DITEM_CLASS=DittyItem${VERSION//./_}_$REVISION" DittyDeskbar.cpp -lbe

# The visualiser's styles.
cp visuals.zip "$STAGE$PREFIX/data/Ditty/Visuals.zip"
mkdir -p "$STAGE$PREFIX/data/Ditty/Visuals"
unzip -q visuals_pictures.zip -d "$STAGE$PREFIX/data/Ditty/Visuals"

deskbar_menu Ditty
create_package lib:libgmp
