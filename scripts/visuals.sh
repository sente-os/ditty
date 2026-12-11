#!/bin/bash
# visuals_pictures.zip, the pictures Ditty's visuals are chosen by, drawn
# from visuals.zip by bin/stills.ml: run on the Mac, from the
# repository's root, when visuals.zip or what draws it changes. It takes some
# minutes of every core.
set -euo pipefail
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/bmp" "$work/jpg"
opam exec --switch=ditty -- dune build --profile release bin/stills.exe
_build/default/bin/stills.exe visuals.zip "$work/bmp"
find "$work/bmp" -name '*.bmp' -print0 | xargs -0 -P "$(sysctl -n hw.ncpu)" -I{} bash -c \
	'cjpeg -quality 60 -optimize -outfile "$2/$(basename "$1" .bmp).jpg" "$1"' _ {} "$work/jpg"
# At one time, so the same pictures make the same file.
find "$work/jpg" -name '*.jpg' -exec touch -t 202601010000 {} +
rm -f visuals_pictures.zip
(cd "$work/jpg" && find . -name '*.jpg' | LC_ALL=C sort | zip -q -0 -X -@ "$work/pictures.zip")
mv "$work/pictures.zip" visuals_pictures.zip
