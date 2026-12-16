# Ditty

A music player for [Haiku](https://www.haiku-os.org) and [air/OS](https://airos.works), in the spirit of Winamp 2.
It wears Winamp 2's skins, and has 1,420 visuals to get lost in.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/ditty/ci.yml?branch=main&label=ci)](https://github.com/sente-os/ditty/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/ditty?label=release)](https://github.com/sente-os/ditty/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![Haiku and air/OS](https://img.shields.io/badge/for-Haiku%20%C2%B7%20air%2FOS-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-1.png" width="820" alt="Ditty playing a song, with its equalizer, playlist and visuals"></p>

## Features

- **Formats**: MP3, AAC, FLAC, Ogg and WAV.
- **Skins**: any made for Winamp 2, or Ditty's own.
- **Visuals**: MilkDrop's, moving with the music.
- **Equalizer**: ten bands, beside the playlist.
- **Internet radio**: stations by genre and by country, or any address you paste.
- **Tags**: a song's, read and changed in MP3 and FLAC files.
- **In Deskbar**: a small player under its icon in the tray.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-2.png" width="820" alt="The skins Ditty has, to choose from"></p>

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-3.png" width="820" alt="Ditty's visuals, to choose from"></p>

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/ditty/screenshot-5.png" width="820" alt="Internet radio, its stations by genre"></p>

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install ditty
```

On air/OS, 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install ditty
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
