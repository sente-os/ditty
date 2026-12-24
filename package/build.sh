#!/bin/bash
NAME=ditty VERSION=0.2.5 REVISION=1
SUMMARY="A music player"
DESCRIPTION="Ditty plays your music and internet radio in the spirit of \
Winamp 2. The skins and visualisations you remember are here, and the \
mini-player is always at hand in Deskbar."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://github.com/sente-os/ditty https://getsente.io"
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
create_package
