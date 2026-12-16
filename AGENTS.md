# AGENTS.md

Ditty is in OCaml: a program for Haiku and air/OS on guitype.

## Commands

```sh
make setup    # once
make test
make lint
scripts/visuals.sh   # the visuals' pictures, when visuals.zip or what draws it changes
```

They run on any system: what only Haiku has is stubs elsewhere
(`media_kit/elsewhere_stubs.c`).

## Layout

```
media_kit/   the Media Kit for OCaml: songs opened, played, sought
radio/       a station reached over HTTP, and what it says plays
player/      skins, its windows' faces, playlists, stations, covers
visualiser/  MilkDrop's presets: their language and what it draws
views/       the shelf of covers skins and visuals are on
results/     what a search found, under its words
looks/       the window skins and visuals are chosen in
stations/    the window radio stations are found in
bin/         the program; stills.ml draws the visuals' pictures
test/        tests
package/     its package's build, icons and Deskbar item, in C++;
             sente-os/packages builds it, on Linux
visuals.zip  the visuals; visuals_pictures.zip, their pictures
```

## Rules

- Sound waits for neither OCaml nor a window: a thread decodes into a second's
  buffer, which `BSoundPlayer`'s callback empties.
- FLAC is decoded by `media_kit/dr_flac.h`, as the Media Kit's decoder loses
  the last half second, and Ogg's tags are read here, as it reads none.
- The media keys are answered as any program may, not as a player of air/OS's
  media controls, which would put an icon of its own in Deskbar's tray.
- A skin is untrusted: one that is corrupt or huge is refused, and the one worn
  kept.
- Visuals are drawn by the processor, so a preset that needs shaders is left
  out.
- It was AirAMP, and Music before: `player/former_name.ml` takes over what
  those kept, and a song's levels stay in its attribute `Music:Equalizer`.
- The small player and the windows skins and stations are chosen in follow
  Haiku's Human Interface Guidelines, through guitype's components.

## Releasing

A release is made by hand, *Release Ditty* in its Actions, at the version
`package/build.sh` names: semantic, `0.2.0`, and new, the About's too.
`CHANGES.md` has an entry for it, which is its notes: a sentence saying what
the release is, then `### New`, `### Fixed` or `### Upgrading`. A change a
user meets adds its line there in the same commit, under `## Unreleased`
until the version is set.
