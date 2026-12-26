# Daggerhask

The beginnings of a Daggerfall-like first-person RPG in Haskell. A software
renderer draws textured, fogged polygons and billboard sprites into a 320x200,
256-colour framebuffer, shown at 4:3. SDL2 only opens the window, reads input
and plays the mixed audio. Textures, sprites, sounds, music and maps are generated in code, all but the
skeleton warrior, the giant rat, the ghoul, the dead sorcerer, the wolf, the wraith, the gravecaller and the ironbound, which are [rendered in Blender](#creatures-from-blender); no Daggerfall assets are used.

## Run

```bash
nix run
```

Options go after `--`: `--seed N` picks different crypts and jobs, `--screenshots DIR
[SCENE...]` renders test scenes to BMP without a window, `--bench` times them, `--sounds DIR` writes every sound
as a WAV file, and `--music DIR [PIECE...]` does the same for the [music](#music).

### With a friend

Two can play over the network, with no server in between. Over the internet, one of them hosts and the other joins:

```bash
nix run . -- --online host
```

```bash
nix run . -- --online join
```

Each gets a code, in the terminal or by pressing C in the game, and sends it to the other by chat or however they like. Each then pastes
the other's into the terminal, or copies it and presses V in the game. Within a few seconds of both having done so, they are connected.

To try the connection first, add `--headless` on a machine that has no screen, such as a rented server, or in a second terminal:

```bash
nix run . -- --online host --headless
```

It needs no window, sound or keys, and is the real thing apart from that. Swap codes with it in its terminal, and join it with the game as usual.
You should see a friend walking round in a small square, and it tells every five seconds how many packets have arrived, how long they take there and back, and
whether the two games are still the same. Once it says "The connection works", they have been for five seconds or more. Ctrl-C stops it.
`--headless` also goes with `--host`, `--join` and `--online join`. A server usually has no router in front of it, so this tests your router, but not your friend's.

In the same house, or wherever the host can be reached directly, the host's address is enough:

```bash
nix run . -- --host
```

```bash
nix run . -- --join ADDRESS
```

It makes no difference who starts first. Whoever hosts can play on alone meanwhile, and the friend can join at any time: they
turn up beside the host, as able as the host is by then. `--host PORT` and `--join ADDRESS:PORT` use another port than 27272, and
`--seed N` goes with whoever hosts.

- Codes work through most home routers. They fail if one router gives every address another port (a "symmetric NAT", as in some mobile
  and office networks) and the other is strict, or if a firewall blocks UDP. The game says so if it can tell, and keeps trying. What still helps then is
  another network, `--host` with UDP port 27272 forwarded in the host's router, or a private network such as Tailscale or WireGuard.
- A code holds your public and local IP addresses, so only give it to friends. It is a new one each time you start.
- To find out your address, `--online` asks two public STUN servers, by Google and Cloudflare. They learn your address, but nothing of the
  game. `--stun HOST:PORT`, given once or more, asks others instead.
- All of this is IPv4 only.
- Both need the same version of the game, built from the same source. If not, whoever joins is told.
- F5 saves the game with both of you in it, on your own machine only. It is kept apart from games that you play alone, as `together`
  beside `quicksave`. F9 loads it for both. To go on another day, whoever has it hosts, presses F9, and the other joins.
- When both have been slain, either can press Enter to start over, or F9.
- If the line breaks, both games stop, and go on by themselves when it is back. After five seconds you can also go on alone.
- If either program ends or crashes, start it again in the same way as before. As long as the other is still running, the game goes on
  from there. Whoever was away is as they were when they left, and turns up beside the other.
- After `--online`, whoever started again sends their new code, and pastes the other's, which is still the same. If the line stays cut
  because somebody's network has changed, send each other the codes that the game shows by then.
- If whoever joined goes on alone, they hang up, and have to start again to come back. They then play the host's game, not their own.
- What is sent is not encrypted. It is what the two of you press, and now and then the whole game. After `--host`, while nobody has joined, anyone who can reach the port
  with the same version of the game can. After `--online`, only those with the code can.

## Build on Windows

Nix does not run on Windows, so build with [GHCup](https://www.haskell.org/ghcup/) there, and say yes to its MSYS2 option. Then open the
MSYS2 UCRT64 shell (`C:\ghcup\msys64\ucrt64.exe`), and run everything below in it. The package list that comes with it is
out of date, which makes downloads fail with 404 errors, so update it first:

```bash
pacman -Syu
```

If that updates MSYS2's core packages, it asks you to close the shell. Do so, open it again and run `pacman -Syu` once more. Then
install SDL2, `pkg-config` and Git:

```bash
pacman -S --needed git mingw-w64-ucrt-x86_64-pkgconf mingw-w64-ucrt-x86_64-sdl2-compat
```

Since December 2026, MSYS2's SDL2 is a layer on top of SDL3, which `pkg-config` lists as `sdl2-compat`. Cabal looks for `sdl2`, and otherwise says that
`sdl2` was "not found in the pkg-config database". So give it that name as well:

```bash
cp /ucrt64/lib/pkgconfig/sdl2-compat.pc /ucrt64/lib/pkgconfig/sdl2.pc
```

If a later `pacman` complains that `sdl2.pc` exists already, delete that copy, as it is no longer needed.

The game needs GHC 9.10 or later, and GHCup may have installed an older one. This gets the series that the Nix build uses. The
first line is needed again whenever you open the shell anew:

```bash
export PATH="/c/ghcup/bin:$PATH"
ghcup install ghc --set 9.12
cabal update
```

Get the source and build the game into `dist/`:

```bash
git clone https://github.com/fonnyx/daggerhask.git
cd daggerhask
cabal install exe:daggerhask --installdir=dist --install-method=copy
```

To play with a friend, both need the same version, so check out the same commit as they have. After fetching a newer one, build again with
`--overwrite-policy=always` added to the last command.

Wherever this file says `nix run . --`, use `dist/daggerhask.exe` instead:

```bash
dist/daggerhask.exe --online join
```

If Windows Firewall asks about it, allow it for the kind of network that you are on. In this shell, Shift+Insert pastes a friend's code, not Ctrl+V. To run
the game outside this shell, or on another PC, copy the DLLs that it needs into `dist/` as well. SDL3 comes first, as it is only
loaded once the game runs, and `ldd` does not list it:

```bash
cp /ucrt64/bin/SDL3.dll dist/
ldd dist/daggerhask.exe dist/SDL3.dll | grep -i ucrt64 | awk '{print $3}' | sort -u | xargs -I{} cp {} dist/
```

## Develop

```bash
nix develop
```

This provides GHC, cabal, HLS and ghcid. Then use `cabal run daggerhask` and
`cabal test`. The test program can also run every Nth test (`spec PART N`), to
spread the suite over several processes. `nix build` also runs the tests. In a git repository, Nix only
sees files that have been `git add`ed.

### Several players

The rules allow for a party of players in one game, and [two can play](#with-a-friend). A `Game` is the
game as one player sees it. `seenBy` turns to another's view, `join` adds someone, and
`stepAll` takes what each of them does. The party shares its quest, job, crypt and clock:

- Menus stop time only when everyone has one open.
- Sleeping and setting out wait until everyone still standing has asked for the same. Journeys
  start with the party together.
- Nobody can take a new job while someone else is in the last crypt.
- Whoever falls can be helped up. Press E beside them and hold still for three seconds; moving,
  fighting or being hit breaks it off. They get up with a third of their health. Anyone still
  down when the others sleep at a tavern is found and brought there. The game is only lost when
  everyone is down.
- Gold and potions that anyone finds, pay and rewards go to each player in full, near or far, so everyone gets
  on as fast as they would alone.
- Everyone has a purse, weapons, enchantments and rings of their own. A block that you time well lets only you riposte, and Feather and
  Last Breath do nothing for a friend. Time goes on for the others while you are at the enchanter's or changing rings.
- For each player beyond the first who is in the same place and on their feet, monsters take twice
  the killing and hit half as hard again. Bots in pairs then lose as much health each as bots alone.

`cabal test` checks all this in `test/Party.hs`.

Two linked copies of a game keep in step by rollback, in `Daggerhask.Rollback`. There is no server, and
neither copy is in charge. Each sends the other only what its player does, guesses what the friend is doing
until it hears, and goes back to play again from the first wrong guess. What you do
yourself never waits. If nothing has been heard for half a second, both stop until the line is back. Once a second the two compare
checksums. If they have come apart the host gives its game to the other, at most once in five seconds. That should never happen, and is always a fault to look into.

This only works if both copies work out exactly the same, so:

- The rules move in steps of a sixtieth of a second, whatever the screen does. `Daggerhask.Pace`
  shares input out among the steps, and blends between them for drawing.
- Rules, and whatever builds the world, take `sin`, `cos` and `atan2` from `Daggerhask.Trig`, not from the
  Prelude, whose answers differ from one system to another. `exp`, `log` and `**` have no such
  replacement, so keep them out of the rules.
- Both need the same version of the game.

`test/Wire.hs` is a pretend line with lag, uneven delays, loss and cuts, and `test/Linked.hs` checks two
copies over it.

Around that core:

- `Daggerhask.Message` packs what is sent, about 200 bytes 60 times a second. It throws away anything that is not exactly right, and
  holds a fingerprint of all of `src`, by which two games tell whether their rules are the same.
- `Daggerhask.Bond` is how the two find each other, hang up and meet again. Whenever they need to start from the same game, one gives it
  to the other whole, as it would be saved, in about a dozen parts. That begins a new round, and packets of any other round are dropped. It serves for joining, loading, starting over,
  coming back and mending alike. If both give a game at once, the host's counts.
  Over the internet, the host also knocks at every address in the friend's code while the friend calls every one in the host's. Most routers only let
  in what comes from where something was sent to, so this opens both.
- `Daggerhask.Stun` finds out how this machine is seen from outside, and `Daggerhask.Code` writes and reads the codes.
- `Daggerhask.Line` carries all that over UDP, from a single socket, since a router gives each its own port.
- `Daggerhask.Linked` ties it to a frame of the game. A friend who has to be put right glides to where they really are, and
  what they did a moment ago is heard once it is known. Nothing but input may change a linked game, so
  `app/Main.hs` keeps messages of its own, such as the volume, outside it.
- Friends are painted in `Daggerhask.Sprites`, with their armour, weapon and what they are doing, seen from four sides.

`test/Meeting.hs` checks these, partly with real sockets on this machine, `test/Reunion.hs` lets the two lose, leave and find each
other again over a pretend network, and `test/Router.hs` puts pretend routers of all kinds between them.

## Balance

`sim/` holds bots that can die. They see only what is in sight, explore crypts room by
room, react about as slowly as people do, and buy, rest and travel between jobs. Nobody
plays quite like them, so trust comparisons more than the figures themselves. Run them
after changing any numbers, with `careers SEEDS JOBS FILE` or `duels N`. `thrifty` is the same as
`careers`, but for bots that never go to an enchanter:

```bash
cabal run balance -- careers 3 7 careers.txt
```

That is 45 careers of seven jobs, one for each seed, build and talent, and takes about
half a minute on twelve cores. `report JOBS FILE` shows the tables again. `teams SEEDS JOBS FILE`
plays crypts alone and in pairs, to compare them, and `compare FILE` shows its table again. `lag SEEDS`
plays pairs over pretend lines, and tells how wrong each player's picture gets and what a step costs. Swords, Maces, Daggers, Mage and
AllRound are builds. Among the talents, the steady and the expert time their blocks, and a
dodger steps back from blows instead, unless something lunges. All of them get out of a crowd if they can.

## Controls

| Key | Action |
| --- | --- |
| W A S D, mouse or arrows | Move, look |
| Shift, F | Run, jump |
| Space | Blink the way you are moving, or forwards. Hold it to keep blinking |
| Left click | Swing, when you let go |
| Hold left button and drag | Swing in that direction; see [Swinging](#swinging) |
| Hold right button | Block with your weapon |
| E | Talk, open, enter, pull a lever |
| 1 to 9 | Ready a weapon, or choose from a shop or tavern menu |
| Q, R | Cast the readied spell, change to the next one |
| H | Drink a healing potion |
| Tab, I, M | Character sheet, inventory, local map |
| R | In the inventory: your rings, and back to your weapons |
| W, S | On a crypt's map: look at the level above or below |
| T | Travel map: W A S D or arrows to choose, E to set out |
| F5, F9 | Quicksave, quickload |
| -, = | Volume down, up |
| Esc | Close menu, or ask whether to quit |

A healing potion gives 30 health over ten seconds, so drink before you are in trouble.
The dark part above the red in the health gauge is what is still to come. Another potion drunk
meanwhile works after the first, not faster. Nothing else heals you in a
crypt but gaining a level.

## The province

Harrowmere is in the middle of a province 8 km across, with 36 other hamlets,
villages, market towns and a city. The country between them is farmland, forest,
heath, fen or snow-capped highland, and every settlement has crypts nearby. The
province is the same in every game.

You can walk anywhere that is not deep water, and signposts say where each road
goes. The travel map is quicker for you but not for your character: journeys
take as long on the clock as walking would. Try to arrive before dark, as wolves
waylay some of those who travel by night.

By day there are birds overhead: rooks about the settlements, fields and woods, gulls over
the fens, and buzzards circling high above the heaths and highlands. They go to roost at dusk.

Now and then the sky clouds over and it rains, for a few minutes of play, all over the province.
Where snow lies, high in the hills, it snows instead, with sleet just below. Weather is only to
be seen and heard: it makes no difference to fights or journeys.

## Indoors

Every tavern, shop, chapel and enchanter's can be entered; other houses are locked. Go up to
the innkeeper, shopkeeper, acolyte or enchanter and press E for a bed, work, gear,
healing or magic. The rack on the shop's wall goes straight to the weapons. Taverns are
quiet by day and crowded in the evening, and the drinkers have rumours of their
own. Leave by the door you came in. No monster follows you inside.

## Music

Each land has a theme, with its own arrangement for dawn, day, dusk and night: the tune stays the
same, but the instruments change, and in all but the fens the scale darkens towards night. Each of
the six kinds of crypt has a theme too. Taverns know one of four dances, which somebody picks out slowly by
day and a band plays from five until the small hours. Other buildings let in a little of what is played outside.

In a fight, drums, low strings and horns come in over whatever is playing, in the same key and in
step with it, and die away a few seconds after the last enemy is dealt with. A wraith that is still stealing up on you
does not set them off. After each performance the music rests, for a minute or two
everywhere but in taverns, so that you can hear the land itself.

Tunes are written out as text in `src/Daggerhask/Music.hs`, along with who plays what. They are performed
in the background when first needed, which takes a few seconds.

## Jobs

Once the elder's quest is done, every tavern has endless work: hunt a named
monster, recover an heirloom, find someone who went missing, or carry something
to another settlement. Every job but a delivery has a newly generated crypt,
usually close by but sometimes near a neighbouring settlement. They grow more
dangerous, and pay better, as you level and finish more of them. Deliveries are
paid by the innkeeper on arrival; for anything else, go back to the tavern that gave you the job.
The flame mark on the compass and maps shows where to go.

## Crypts

The way in is on the top level, and what you came for is on the bottom one. The
story's crypt has two levels, as have jobs up to danger 3; jobs of danger 4 and up
have three, and from danger 8 there are four. One or two stairs join each level to
the next. Passages cross over and under each other, and some halls reach up
through the level above, which looks down on them from bridges and ledges. You can
jump down from those, but monsters will not. A fall of more than about 3 m hurts,
whatever you are wearing, though less so the better your athletics. A blink on the
way down breaks it.

The map shows one level at a time. Stairs on it are paler the higher they climb,
and dark squares are a drop into a hall below. Once you have what you came for,
the compass leads you to the stairs and then to the way out. Loading a game saved
by an earlier version lays its crypt out afresh, but keeps your progress.

No two lands bury their dead alike. The story's crypt is like no other, and the rest
follow the land they are dug into:

| Land | Crypts there | More of |
| --- | --- | --- |
| Vale | Ossuaries, with walls of skulls | Skeletons |
| Woods | Roots break in, and the floor is earth | Rats, in nests |
| Heath | Dry barrows of carved stone and sand | Skeletons, ironbound |
| Fen | Slimy and half drowned, with pools full of reeds | Ghouls, wraiths, water |
| Highland | Mines in bare rock, veined with crystal | Mimics, ironbound |

Most crypts have a portcullis or deep water across the way, and those of three or four
levels often have two such barriers. Nobody can lift a portcullis or blink past it, but
you can see, shoot and be shot at through the bars. Somewhere on your side of it is a lever that
raises it for good, and tells you which way it lies. On the map shut bars are blue,
and a lever is pale blue until it is pulled.

Some passages dip under water that is too deep to cross or blink over, though you can
see and shoot across it. It drains away for a lever, just as bars go up for theirs.
Until then the map marks it in dark blue. Some rooms have shallow pools, blue on
the map, that anyone can wade through at about half speed; wraiths drift over them. Gold
and bodies float.

Some corridors have a plate in the floor that sets off a trap: spikes, if it is full of
holes, or fire from a stone face on the wall at the end of the corridor. You cannot
walk round a plate, but you can jump or blink over it. If you hear a click, run off the
plate before the spikes come up, or step out of the way of the fire or block it. A trap
is ready again after four seconds. Tougher crypts have more of them. Traps that you have
set off are orange on the map, and so are all the others while True Sight is on.
Monsters never set them off, but spikes hurt any that are over them, and the fire burns
the first one in its way instead of you.

Many crypts also hide small vaults with gold and a potion, behind doors that look just
like the wall. You never need to find one to finish a job. You feel a draught as you
come near, and True Sight shows the door itself. Face the wall and press E to open it;
from then on the vault is on your map.

## Weapons

You keep every weapon you buy. The inventory numbers them, and the same number
readies one there or in the middle of a fight, though not in mid-swing. All
come in iron, steel and silver. Each kind has its own skill, which only improves by
using it, and more slowly the better you are.

| Weapon | Skill | Damage | Handling | Good against | Poor against |
| --- | --- | --- | --- | --- | --- |
| Longsword | Slashing | Slashing | Balanced | Ghouls | Skeletons, mimics, ironbound |
| Mace | Bludgeoning | Bludgeoning | Slow, heavy | Skeletons, gravecallers, dead sorcerers, ironbound | Ghouls |
| Dagger | Stabbing | Piercing | Quick, light | Wolves, mimics | Skeletons, gravecallers, dead sorcerers, ironbound |

## Enchantments and rings

The six market towns and the city each have an enchanter; the travel map says so, and
people in taverns know what the nearest ones sell. The city's knows every enchantment and the
others two, and each sells two of the four rings.

An enchanter works on the weapon in your hand, which holds one enchantment at a time. Each is
spent only when it does something. Recharging costs half the price of the enchantment,
or less if there is some left. The third mark beside the gauges shows the enchantment and how much is left.

| Enchantment | Gold | Lasts | Effect |
| --- | --- | --- | --- |
| Flame | 1200 | 100 hits | Burns whatever you hit, wraiths too, whatever the weapon is made of. An ironbound with its visor shut drinks the fire, and puts it into its next blow |
| Reaping | 1100 | 25 sweeps | Swings to the left or right hit everyone in reach in full, not just the nearest |
| Riposte | 900 | 20 blows | Your next blow within three seconds of a perfectly timed block does twice the harm. The mark has a bright rim meanwhile |

You can wear two rings, and change them when no enemies are about.

| Ring | Gold | Effect |
| --- | --- | --- |
| Long Step | 900 | You blink 3 m further |
| Feather | 700 | Falls do not hurt, and plates in the floor do not notice you |
| Bulwark | 800 | Blows that you block tire you half as much |
| Last Breath | 1500 | A blow that would kill you leaves you with half your health instead, and throws everyone near you back for two seconds. Then the ring goes dark. Any chapel will relight it for 250 gold |

## Swinging

A plain click swings in a random direction. Hold the button and drag to choose:

| Drag | Good for |
| --- | --- |
| Down | Hits hardest, but misses more |
| Left or right | Sweeps through everything in reach. All but the nearest take 0.6 of the damage |
| Up | A thrust, which reaches 3.2 m instead of 2.7 m and misses less, but does less harm |

A drag in a different direction from the last, within half a second of that swing
ending, follows on and takes a fifth less time. You can make it as soon as the first swing has
landed, and it starts when that one ends. Clicks never follow on, nor does
repeating a direction. Raising your guard calls off a swing you have lined up.

## Spells

You know every spell from the start. Bolts use the Destruction skill, and improve
it only by hitting an enemy. The rest improve Mysticism. The first mark beside the gauges shows which
is readied, and dims when you lack the magicka for it. The second is for Blink,
which has a key of its own, and also dims until you can blink again. You can cast
once a second at most, and blink once a second besides. Magicka refills quickly
when nothing is hunting you, and barely at all when something is.

| Spell | Skill | Magicka | Effect |
| --- | --- | --- | --- |
| Firebolt | Destruction | 8 | Burns whatever it hits, harder with skill |
| Frostbind | Destruction | 12 | Does no harm, but freezes a creature for 3 to 5 seconds, longer with skill. It stops a blow or a gravecaller's rite. Maces do half as much again to anything frozen |
| Blink | Mysticism | 8 | Jumps you up to 6 m, or 9 m with full skill, the way you are moving, or forwards if you are standing still. It passes creatures and goes round trees, but not through walls, closed doors, bars or deep water. It improves your skill only while something is hunting you |
| True Sight | Mysticism | 15 | Marks every living creature within 30 m, or 60 m with full skill, on the local map, through walls: foes in violet, others in teal. Gives mimics away with a teal glow, and shows secret doors and traps. It lasts until you cast it again, and keeps hold of its magicka until then |
| Recall | Mysticism | 20, falling to 10 with full skill | Sets a mark where you stand. Cast it again to go back there from anywhere, at once, or to move the mark. You cannot go back with enemies about, and a mark in a crypt fades when you take another job |

## Blocking

Every monster draws back before it strikes. Raise your weapon in time and it
takes about half of the blow, at the cost of fatigue; when you are exhausted,
your guard gives way. Raise it at the last moment, within 0.15 seconds of the
blow, and you turn it aside: no harm, no fatigue, and the attacker reels for a
second. An ironbound's visor hangs open while it reels, and spells work on it until
it recovers; Frostbind cast then keeps the visor open until it thaws. A firebolt met that way flies back at whoever threw it, though a guard
merely held does little against fire.

You can only block what is in front of you, and not while swinging. A lowered
guard needs 0.4 seconds of rest before it can be perfectly timed again, so
tapping the button quickly does not help. Maces stop more of a blow than swords.
Daggers stop less, but give you 0.2 seconds to time it. Rats are quick to strike
and ghouls slow.

You can also step back out of reach while most monsters draw back. Skeletons and
ironbound lunge after you as they strike, faster than you can walk: block those, blink away,
or run from an ironbound, which is slower to strike.

## Monsters

| Monster | Where | Beware |
| --- | --- | --- |
| Giant rat, ghoul | Crypts, and the road north | |
| Skeleton | Crypts, and the road north | Lunges as it strikes |
| Wolf pack | The hills at night, away from the village | Listen for the howl. They circle and lunge in turn |
| Mimic | Any crypt | Looks like gold, but blinks |
| Wraith | Jobs of danger 2 and up | Drains magicka. Only silver and fire hurt it much |
| Ironbound | Jobs of danger 3 and up | Empty armour that drinks spells, and puts them into its next blow. Lunges as it strikes. Turn a blow aside to open its visor, or bring a mace |
| Gravecaller | Jobs of danger 4 and up | Raises fallen skeletons and ghouls until it dies |
| Dead sorcerer | The story's crypt, and dangerous jobs | Throws fire. Its staff goes up half a second before |

Whatever hunts you finds its way round corners, trees and other creatures, frozen
ones included, so a single one in ice will not hold up the rest. It will follow you up and down
stairs, too, until you are 26 m away. Two abreast fill a corridor, and no monster
opens doors or pulls levers, though it will go round by another way if there is one.

## Creatures from Blender

`art/skeleton.py`, `art/rat.py`, `art/ghoul.py`, `art/lich.py`, `art/wolf.py`, `art/wraith.py`, `art/gravecaller.py` and `art/ironbound.py` each model, rig and animate a creature in Blender, with
the tools they share in `art/studio.py` and `art/robes.py`. `art/sheet.py` renders it to a `.tga` beside the
script in the game's palette, with a row for each motion. To change one, edit its script
and run this, with `blender` as the path to Blender 5:

```bash
blender --background --python-exit-code 1 --python art/rat.py -- --sheet art/rat.tga
```

That takes a few minutes at most. Add `--blend FILE` to save the scene as well, to look round it in Blender:
each frame of the timeline is one sprite, and markers show where the motions start. If
you change how many frames a motion has, in `art/studio.py`, change `motionFrames` in
`Sheet` to match, and render every creature again.

## Layout

| Module | Role |
| --- | --- |
| `Palette` | Colour ramps, light and fog lookup tables |
| `Raster` | Triangle rasteriser, depth buffer, 2D drawing |
| `Texture`, `Sprites`, `Font` | Procedural art |
| `Sheet`, `Embed` | Sprites rendered beforehand, built into the program |
| `World` | Level types and geometry chunks |
| `Province` | Where settlements, roads and crypts are, and the shape of the ground |
| `Overworld`, `Dungeon` | Buildings, plants and terrain, made in tiles as needed; the crypt generator |
| `Birds` | Where every bird is at any time of day |
| `Weather` | When it clouds over, and where it rains or snows |
| `Interior` | Rooms and their furniture, each at the same coordinates as its building outside |
| `Atlas` | The painted travel map |
| `Route` | How monsters find a way round things |
| `Game` | All rules, as a pure `step` function |
| `Game.State`, `Game.Setting` | What a game consists of; its levels, places and who is there to begin with |
| `Game.Creatures` | A record of each creature's strength, speed, weaknesses and so on |
| `Game.Gear` | What weapons and armour are like |
| `Game.Space` | What is in the way: walls, doors, water and lines of sight |
| `Game.Combat`, `Game.Magic` | Swinging and blocking; spells and bolts |
| `Game.Turn`, `Game.Monsters` | How a creature sees and moves; what they all do, and the habits of each |
| `Game.Travel`, `Game.Jobs` | Journeys by the map; the story and tavern work |
| `Game.Use`, `Game.Explore` | Doors, levers, people and menus; walking, traps and loot |
| `Save` | Writes a game to a file, and reads it back, even from older versions |
| `Synth`, `Sound` | Synthesiser; sound effects, ambience and the mixer |
| `Instruments`, `Music` | The band and the hall it plays in; tunes, arrangements and when to change them |
| `Cues` | Which game events make which sounds, and which music goes with a place |
| `Render`, `Hud` | 3D view; overlays and menus |
| `app/Main.hs` | Window, input, saves |
| `sim/` | Bots that play whole careers, and reports on how they fare |
