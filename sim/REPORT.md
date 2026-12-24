# Balance report, 24 December 2026

From 120 careers of the story and twelve jobs: eight seeds, five builds and three talents.
"Before" is the same careers with potions that healed at once, whose tables are in this file's history.

## What changed

1. **Skills grow slowly.** A hit with a weapon teaches a fifth of what it first did, a bolt about a third, and skills slow down more
   as they rise. Swords reach 40 in the story and 78 after twelve jobs. They used to be at 100 by the third.
2. **Potions heal over time.** One gives 30 health over ten seconds, not at once, and another drunk meanwhile waits its turn.
   The bots now drink earlier, at 60% of their health in a fight, and rest while a potion works.

|  | Before | Now |
| --- | ---: | ---: |
| Deaths in the story | 7 of 127 | 11 of 131 |
| Deaths at first tries, danger 1 to 3 | 0 of 354 | 1 of 353 |
| Deaths at first tries, danger 4 to 7 | 1 of 475 | 37 of 477 |
| Deaths at first tries, danger 8 to 10 | 1 of 251 | 22 of 250 |
| Potions drunk in a job, danger 4 to 7 | 2.04 | 1.75 |
| Potions drunk in a job, danger 8 to 10 | 3.73 | 3.25 |

First tries are the fairer count, as a bot that dies tries the same job again, up to five times. Twelve
jobs killed one five times.

How fast potions work was chosen from these, over 3 seeds for jobs and 16 for the story. All of them had the
same bots, so the first row shows what drinking earlier does by itself.

| 30 health in | Story, all tries | Danger 1 to 3 | Danger 4 to 7 | Danger 8 to 10 |
| --- | ---: | ---: | ---: | ---: |
| an instant | 46 of 286 | 0 of 134 | 0 of 174 | 4 of 102 |
| 5 seconds | 26 of 266 | 0 of 134 | 7 of 180 | 20 of 116 |
| **10 seconds** | 43 of 282 | 0 of 134 | 13 of 187 | 34 of 126 |
| 20 seconds | 69 of 306 | 1 of 134 | 15 of 190 | 35 of 130 |

## What it shows

1. **Jobs can kill now.** From danger 4 up, a first try kills about one bot in twelve, where it was one in 360. Danger 1 to 3 is still
   safe, to learn in.
2. **The risk climbs with danger, up to 9.** Counting every try, 3% end in death at danger 4, 15% at 5, 21% at 7 and 26% at 9. It drops
   to 5% at 10, which only mages and all-rounders reached.
3. **Stepping back is by far the safest way to fight.** Dodgers died in 2 of 360 first tries, the steady in 30 and
   the expert in 28. Timing blocks better hardly helps to stay alive.
4. **Magic is safer than steel.** From danger 4 up, first tries killed 6 of 153 mages and 5 of 144 all-rounders, but 48 of 430 of the rest.
5. **Gear still runs out early.** Everyone has silver and plate by the fourth job, and gold piles up after that, to
   about 8,100 after twelve.
6. **Ghouls, skeletons and ironbound do nearly all of the killing.**

## Bugs that the bots found

Both are fixed, and have tests. The fixes alone changed neither the health lost in each job nor the time taken.

- **Doors did not open for anyone right up against them.** Walking into a door and pressing E failed on all 720 sides of
  hinged doors in 20 crypts.
- **Some stairs trapped the player for good.** Beside a passage with a lower ceiling, walking up while hugging the
  side wedged the player in 53 of 180 crypts. It now happens in none of 360.

## What to bear in mind

- Bots face their foes perfectly and never panic, so people will die more often than this.
- All bots of a seed share a story crypt, and often the same jobs, so eight seeds are fewer than they look.
- They hardly ever run, so athletics is not tested. They never look for vaults, use Recall or turn on True Sight.
- No career led to a fen crypt.
- Maces cost too much for a new player's purse, so those bots play the story with a sword.
- They stand and fight while a potion works. People can back off and let it, and so may die less.

## Careers

120 careers, 1691 attempts, 1200 of them at jobs with crypts and 131 at the story. 0 got lost, and 0 gave up. Bots had to be freed from walls 0 times.

#### Deaths at jobs, by bot

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 23.1% of 91 | 25.5% of 94 | 16.5% of 85 | 10.1% of 79 | 5.3% of 76 |
| Expert | 13.4% of 82 | 19.3% of 88 | 25.0% of 92 | 7.8% of 77 | 2.7% of 74 |
| Dodger | 0.0% of 72 | 1.4% of 73 | 0.0% of 72 | 1.4% of 73 | 0.0% of 72 |

#### Deaths in the story

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 20.0% of 10 | 27.3% of 11 | 20.0% of 10 | 0.0% of 8 | 11.1% of 9 |
| Expert | 20.0% of 10 | 11.1% of 9 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |
| Dodger | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |

#### Health lost in each job, in full bars

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 1.59 | 1.73 | 1.48 | 0.79 | 0.90 |
| Expert | 0.92 | 1.14 | 1.05 | 0.44 | 0.47 |
| Dodger | 0.53 | 0.60 | 0.50 | 0.50 | 0.44 |

#### Deaths by danger

| Danger | Steady | Expert | Dodger | Bars lost | Minutes | Kills | Potions drunk |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 16.7% of 48 | 7.0% of 43 | 0.0% of 40 | 1.24 | 7.2 | 31 | 1.86 |
| 1 | 0.0% of 37 | 0.0% of 38 | 0.0% of 37 | 0.56 | 5.8 | 31 | 0.93 |
| 2 | 0.0% of 43 | 0.0% of 42 | 0.0% of 42 | 0.48 | 6.0 | 32 | 0.73 |
| 3 | 2.6% of 39 | 0.0% of 38 | 0.0% of 38 | 0.46 | 6.0 | 32 | 0.67 |
| 4 | 4.4% of 45 | 4.7% of 43 | 0.0% of 42 | 0.95 | 7.9 | 46 | 1.82 |
| 5 | 20.9% of 43 | 18.2% of 44 | 2.8% of 36 | 0.90 | 6.7 | 39 | 1.62 |
| 6 | 28.6% of 56 | 16.7% of 48 | 0.0% of 42 | 0.90 | 6.8 | 40 | 1.58 |
| 7 | 30.4% of 56 | 27.3% of 55 | 0.0% of 39 | 1.02 | 6.4 | 39 | 1.95 |
| 8 | 26.4% of 53 | 30.4% of 56 | 2.4% of 42 | 1.53 | 9.5 | 59 | 3.52 |
| 9 | 36.0% of 25 | 34.8% of 23 | 0.0% of 18 | 1.38 | 9.8 | 55 | 3.32 |
| 10 | 10.7% of 28 | 3.8% of 26 | 0.0% of 26 | 0.90 | 12.1 | 61 | 2.69 |

#### Careers, job by job (medians)

| After job | Level | Danger | Gold | Best gear owned | Slashing (Swords) | Bludgeoning (Maces) | Stabbing (Daggers) | Athletics | Mysticism (Mage) | Destruction (Mage) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 1 | 0 | 490 | 0.0% | 40 | 32 | 44 | 25 | 31 | 35 |
| 1 | 2 | 1 | 416 | 0.0% | 44 | 37 | 50 | 25 | 32 | 42 |
| 2 | 2 | 2 | 632 | 51.7% | 48 | 41 | 55 | 25 | 33 | 45 |
| 3 | 3 | 2 | 836 | 87.5% | 50 | 44 | 59 | 25 | 36 | 49 |
| 4 | 3 | 3 | 1405 | 100.0% | 53 | 48 | 62 | 25 | 38 | 52 |
| 5 | 4 | 4 | 1908 | 100.0% | 60 | 54 | 68 | 25 | 43 | 58 |
| 6 | 4 | 5 | 2530 | 100.0% | 62 | 57 | 71 | 25 | 44 | 61 |
| 7 | 5 | 5 | 3387 | 100.0% | 65 | 59 | 74 | 25 | 49 | 65 |
| 8 | 5 | 6 | 4065 | 100.0% | 68 | 63 | 77 | 25 | 52 | 68 |
| 9 | 5 | 7 | 5096 | 100.0% | 71 | 67 | 80 | 25 | 57 | 73 |
| 10 | 6 | 7 | 6221 | 100.0% | 73 | 68 | 82 | 26 | 60 | 77 |
| 11 | 6 | 8 | 7142 | 100.0% | 76 | 71 | 85 | 26 | 64 | 80 |
| 12 | 6 | 9 | 8116 | 100.0% | 78 | 74 | 87 | 26 | 67 | 81 |

#### What hurts, at jobs

|  | Share of harm | Killing blows |
| --- | ---: | ---: |
| skeletal warrior | 31.5% | 37 |
| ghoul | 24.8% | 57 |
| ironbound | 24.5% | 28 |
| wraith | 4.5% | 7 |
| spikes | 3.7% | 0 |
| mimic | 3.0% | 0 |
| giant rat | 2.3% | 0 |
| a sorcerer's fire | 1.8% | 0 |
| Veldrane the Unburied | 1.8% | 3 |
| a fire trap | 1.5% | 0 |
| a fall | 0.4% | 0 |
| something else | 0.1% | 0 |
| wolf | 0.0% | 0 |

#### Jobs by land

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| Barrow | 13.2% of 189 | 1.17 | 8.9 |
| Mine | 15.9% of 402 | 0.96 | 7.2 |
| Ossuary | 8.1% of 518 | 0.84 | 7.2 |
| Rootbound | 1.1% of 91 | 0.53 | 6.7 |

#### Jobs by goal

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| fetch | 10.3% of 397 | 0.84 | 6.7 |
| rescue | 12.1% of 404 | 0.96 | 8.8 |
| slay dead sorcerer | 10.8% of 37 | 0.91 | 6.1 |
| slay ghoul | 10.4% of 67 | 0.75 | 6.4 |
| slay gravecaller | 0.0% of 30 | 0.78 | 6.5 |
| slay ironbound | 6.2% of 16 | 1.10 | 8.2 |
| slay skeletal warrior | 14.8% of 155 | 1.09 | 7.7 |
| slay wraith | 7.4% of 94 | 0.79 | 5.8 |

## Duels

Forty of each, one against one, with no potions. Each cell has fights won, health lost and time taken.

#### A new player, danger 1: won, health lost, time

|  | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Expert | Maces, Expert | Daggers, Expert | Mage, Expert | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 1%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 6%, 1 s | 100.0%, 5%, 1 s | 100.0%, 3%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 15%, 4 s | 100.0%, 5%, 3 s | 100.0%, 8%, 5 s | 100.0%, 0%, 1 s | 100.0%, 9%, 4 s | 100.0%, 3%, 3 s | 100.0%, 2%, 5 s | 100.0%, 0%, 1 s | 100.0%, 4%, 3 s | 100.0%, 2%, 2 s | 100.0%, 6%, 4 s | 100.0%, 0%, 1 s |
| ghoul | 100.0%, 7%, 3 s | 100.0%, 13%, 5 s | 100.0%, 10%, 3 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 8%, 5 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 6%, 5 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s |
| wraith | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s |
| mimic | 100.0%, 18%, 4 s | 100.0%, 9%, 3 s | 100.0%, 9%, 2 s | 100.0%, 0%, 1 s | 100.0%, 13%, 4 s | 100.0%, 7%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 8%, 3 s | 100.0%, 7%, 3 s | 100.0%, 5%, 2 s | 100.0%, 0%, 1 s |
| ironbound | 97.5%, 24%, 6 s | 100.0%, 13%, 5 s | 100.0%, 26%, 9 s | 97.5%, 25%, 6 s | 100.0%, 9%, 6 s | 100.0%, 3%, 5 s | 100.0%, 12%, 9 s | 97.5%, 9%, 6 s | 100.0%, 8%, 6 s | 100.0%, 4%, 5 s | 100.0%, 13%, 9 s | 100.0%, 8%, 6 s |
| gravecaller | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s |
| sorcerer | 97.5%, 32%, 9 s | 97.5%, 31%, 7 s | 97.5%, 39%, 11 s | 100.0%, 10%, 5 s | 100.0%, 8%, 9 s | 97.5%, 16%, 7 s | 100.0%, 6%, 12 s | 100.0%, 4%, 5 s | 100.0%, 13%, 9 s | 100.0%, 14%, 7 s | 100.0%, 11%, 11 s | 97.5%, 42%, 5 s |

#### A seasoned one, danger 5: won, health lost, time

|  | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Expert | Maces, Expert | Daggers, Expert | Mage, Expert | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 1%, 1 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 3%, 1 s | 100.0%, 2%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 6%, 3 s | 100.0%, 1%, 2 s | 100.0%, 4%, 4 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 1%, 2 s | 100.0%, 1%, 4 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s | 100.0%, 3%, 4 s | 100.0%, 0%, 2 s |
| ghoul | 100.0%, 3%, 2 s | 100.0%, 6%, 4 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 3%, 4 s | 100.0%, 1%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 3%, 4 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s |
| wraith | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s |
| mimic | 100.0%, 7%, 3 s | 100.0%, 4%, 2 s | 100.0%, 3%, 2 s | 100.0%, 0%, 2 s | 100.0%, 4%, 3 s | 100.0%, 2%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 3%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s |
| ironbound | 100.0%, 10%, 5 s | 100.0%, 6%, 4 s | 100.0%, 8%, 7 s | 100.0%, 11%, 5 s | 100.0%, 5%, 5 s | 100.0%, 2%, 4 s | 100.0%, 4%, 7 s | 100.0%, 2%, 6 s | 100.0%, 5%, 5 s | 100.0%, 3%, 4 s | 100.0%, 5%, 7 s | 100.0%, 5%, 5 s |
| gravecaller | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s |
| sorcerer | 100.0%, 18%, 7 s | 100.0%, 24%, 6 s | 100.0%, 13%, 9 s | 100.0%, 10%, 6 s | 100.0%, 3%, 7 s | 100.0%, 19%, 6 s | 100.0%, 2%, 9 s | 100.0%, 3%, 6 s | 100.0%, 5%, 7 s | 100.0%, 6%, 6 s | 100.0%, 6%, 9 s | 100.0%, 41%, 7 s |

#### A veteran, danger 10: won, health lost, time

|  | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Expert | Maces, Expert | Daggers, Expert | Mage, Expert | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 2%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 2%, 2 s | 100.0%, 0%, 2 s | 100.0%, 2%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s |
| ghoul | 100.0%, 2%, 2 s | 100.0%, 2%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s | 100.0%, 5%, 3 s |
| wraith | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s |
| mimic | 100.0%, 2%, 2 s | 100.0%, 2%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s |
| ironbound | 100.0%, 3%, 3 s | 100.0%, 2%, 3 s | 100.0%, 5%, 5 s | 100.0%, 3%, 4 s | 100.0%, 1%, 4 s | 100.0%, 0%, 3 s | 100.0%, 1%, 5 s | 100.0%, 1%, 5 s | 100.0%, 2%, 4 s | 100.0%, 2%, 3 s | 100.0%, 3%, 5 s | 100.0%, 2%, 4 s |
| gravecaller | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s |
| sorcerer | 100.0%, 7%, 5 s | 100.0%, 5%, 4 s | 100.0%, 8%, 6 s | 100.0%, 12%, 8 s | 100.0%, 3%, 5 s | 100.0%, 1%, 4 s | 100.0%, 1%, 6 s | 100.0%, 4%, 8 s | 100.0%, 2%, 5 s | 100.0%, 2%, 4 s | 100.0%, 1%, 6 s | 100.0%, 33%, 8 s |
