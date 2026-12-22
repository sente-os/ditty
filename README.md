# Ditty

**A music player for [Haiku](https://www.haiku-os.org).**

Ditty plays MP3, AAC, FLAC, Ogg and WAV files, and internet radio. It wears
Winamp 2 skins, shows MilkDrop visualisations that move with the music, and has
playlists, a ten-band equaliser and a tag editor for MP3 and FLAC files. A
mini-player opens from Deskbar.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/ditty/ci.yml?branch=main&label=ci)](https://github.com/sente-os/ditty/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/ditty?label=release)](https://github.com/sente-os/ditty/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-1.png" width="820" alt="Ditty in its own skin, with its equaliser, playlist and a visualisation"></p>

## Features

- **Formats**: MP3, AAC, FLAC, Ogg and WAV.
- **Skins**: any made for Winamp 2, or Ditty's own.
- **Visualisations**: 1,420 of MilkDrop's, moving with the music.
- **Equaliser**: ten bands, beside the playlist.
- **Internet radio**: stations by genre and by country, or any address you paste.
- **Tags**: a song's, read and changed in MP3 and FLAC files.
- **In Deskbar**: a mini-player under its icon in the tray.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-2.png" width="820" alt="Skins to choose from, the Winamp Skin Museum's among them"></p>

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-3.png" width="820" alt="Ditty's visualisations, to choose from"></p>

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-5.png" width="820" alt="Internet radio: the stations found for London, beside Ditty in a Winamp skin"></p>

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install ditty
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install ditty
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
