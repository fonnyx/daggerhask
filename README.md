# Daggerhask

The beginnings of a Daggerfall-like first-person RPG in Haskell. A software
renderer draws textured, fogged polygons and billboard sprites into a 320x200,
256-colour framebuffer, shown at 4:3. SDL2 only opens the window, reads input
and plays the mixed audio. All textures, sprites, sounds and maps are generated in code; no Daggerfall
assets are used.

## Run

```bash
nix run
```

Options go after `--`: `--seed N` picks a different crypt, `--screenshots DIR
[SCENE...]` renders test scenes to BMP without a window, `--bench` times them, and `--sounds DIR` writes every sound
as a WAV file.

## Develop

```bash
nix develop
```

This provides GHC, cabal, HLS and ghcid. Then use `cabal run daggerhask` and
`cabal test`. `nix build` also runs the tests. In a git repository, Nix only
sees files that have been `git add`ed.

## Controls

| Key | Action |
| --- | --- |
| W A S D, mouse or arrows | Move, look |
| Shift, Space | Run, jump |
| Left click | Swing |
| Hold right button and drag | Swing in that direction: down hits hardest, up is most accurate |
| E | Talk, open, enter |
| 1 to 9 | Ready a weapon, or choose from a shop or tavern menu |
| Q, H | Firebolt, healing potion (magicka refills quickly when nothing is hunting you) |
| Tab, I, M | Character sheet, inventory, map |
| F5, F9 | Quicksave, quickload |
| -, = | Volume down, up |
| Esc | Close menu, or quit |

## Jobs

Once the elder's quest is done, the Drowned Lantern has endless work: hunt a
named monster, recover an heirloom, or find someone who went missing. Every job
has a newly generated crypt at one of three sites in the hills. They grow more
dangerous, and pay better, as you level and finish more of them. The flame
mark on the compass and map shows where to go.

## Weapons

You keep every weapon you buy. The inventory numbers them, and the same number
readies one there or in the middle of a fight, though not in mid-swing. All
come in iron, steel and silver, and share one skill.

| Weapon | Damage | Handling | Good against | Poor against |
| --- | --- | --- | --- | --- |
| Longsword | Slashing | Balanced | Ghouls | Skeletons, mimics |
| Mace | Bludgeoning | Slow, heavy | Skeletons, gravecallers, dead sorcerers | Ghouls |
| Dagger | Piercing | Quick, light | Wolves, mimics | Skeletons, gravecallers, dead sorcerers |

## Monsters

| Monster | Where | Beware |
| --- | --- | --- |
| Giant rat, skeleton, ghoul | Crypts, and the road north | |
| Wolf pack | The hills at night, away from the village | Listen for the howl. They circle and lunge in turn |
| Mimic | Any crypt | Looks like gold, but blinks |
| Wraith | Jobs of danger 2 and up | Drains magicka. Only silver and fire hurt it much |
| Gravecaller | Jobs of danger 4 and up | Raises fallen skeletons and ghouls until it dies |
| Dead sorcerer | The story's crypt, and dangerous jobs | Throws fire |

## Layout

| Module | Role |
| --- | --- |
| `Palette` | Colour ramps, light and fog lookup tables |
| `Raster` | Triangle rasteriser, depth buffer, 2D drawing |
| `Texture`, `Sprites`, `Font` | Procedural art |
| `World` | Level types and geometry chunks |
| `Overworld`, `Dungeon` | The village and hills; the crypt generator |
| `Game` | All rules, as a pure `step` function |
| `Sound`, `Cues` | Synthesiser and mixer; which game events make which sounds |
| `Render`, `Hud` | 3D view; overlays and menus |
| `app/Main.hs` | Window, input, saves |
