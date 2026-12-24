# Balance report, 24 December 2026

From 160 careers of the story and twelve jobs: eight seeds, five builds and four talents.
No numbers in the game have been changed since. Compare later runs with this one.

## What it shows

1. **Danger 2 to 7 is safe for anyone.** Bots died in 16 of 176 tries at the story, in 0 of 643 at jobs up to
   danger 7, and in 15 of 814 from danger 8 up. The hardest part of the game comes first.
2. **Growth is over by the fourth job.** The skill of whichever weapon is used is near 100 by the third,
   and everyone has silver and plate by the fourth. Swords go from 32 to 72 in the story alone.
3. **Gold is soon worthless.** The median career ends with 10,650 that it had no use for. What
   it does buy is potions, which cost 15, work at once and can be drunk one after another. Bots
   drink five or six in each job of danger 8 and 9.
4. **Stepping back beats blocking.** Creatures stand still while they draw back, and their blows reach
   2.4 m. A dodger loses about a third as much health as a steady blocker, and never died in
   360 jobs, though it takes about 0.23 s to react and misses one blow in ten.
5. **Levels reward spreading out.** They count points in all skills, so whoever keeps to swords or daggers stops at
   about level 7, and an all-rounder reaches 28, with far more health.
6. **Ironbound, ghouls and skeletons do three quarters of the harm.** Rats, gravecallers and traps hardly matter.

## Bugs that it found

Both have been fixed since, and have tests. In 60 of the careers played again, the health lost in each
job and the time taken came out the same as before, so the figures here still hold.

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

## Careers

160 careers, 2113 attempts, 1457 of them at jobs with crypts and 176 at the story. 2 got lost, and 0 gave up. Bots had to be freed from walls 8 times.

#### Deaths at jobs, by bot

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Novice | 2.7% of 74 | 7.7% of 78 | 4.0% of 75 | 0.0% of 72 | 0.0% of 72 |
| Steady | 0.0% of 72 | 1.4% of 73 | 0.0% of 72 | 1.3% of 75 | 0.0% of 72 |
| Expert | 0.0% of 72 | 2.7% of 74 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 |
| Dodger | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 |

#### Deaths in the story

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Novice | 20.0% of 10 | 33.3% of 12 | 20.0% of 10 | 0.0% of 8 | 38.5% of 13 |
| Steady | 0.0% of 8 | 0.0% of 8 | 27.3% of 11 | 0.0% of 8 | 0.0% of 8 |
| Expert | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |
| Dodger | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |

#### Health lost in each job, in full bars

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Novice | 2.19 | 2.76 | 2.67 | 0.96 | 1.42 |
| Steady | 1.29 | 1.66 | 1.24 | 0.47 | 0.34 |
| Expert | 0.84 | 1.17 | 0.92 | 0.28 | 0.19 |
| Dodger | 0.28 | 0.43 | 0.39 | 0.39 | 0.16 |

#### Deaths by danger

| Danger | Novice | Steady | Expert | Dodger | Bars lost | Minutes | Kills | Potions drunk |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 24.5% of 53 | 7.0% of 43 | 0.0% of 40 | 0.0% of 40 | 0.87 | 6.6 | 30 | 1.30 |
| 2 | 0.0% of 14 | 0.0% of 10 | 0.0% of 11 | 0.0% of 13 | 0.28 | 5.7 | 30 | 0.46 |
| 3 | 0.0% of 26 | 0.0% of 29 | 0.0% of 28 | 0.0% of 27 | 0.51 | 5.6 | 31 | 1.04 |
| 4 | 0.0% of 20 | 0.0% of 18 | 0.0% of 17 | 0.0% of 16 | 0.46 | 6.9 | 44 | 0.77 |
| 5 | 0.0% of 31 | 0.0% of 32 | 0.0% of 32 | 0.0% of 32 | 0.52 | 6.5 | 45 | 0.94 |
| 6 | 0.0% of 38 | 0.0% of 32 | 0.0% of 33 | 0.0% of 32 | 0.72 | 6.8 | 44 | 1.66 |
| 7 | 0.0% of 39 | 0.0% of 39 | 0.0% of 37 | 0.0% of 37 | 0.87 | 7.1 | 45 | 2.05 |
| 8 | 4.5% of 44 | 0.0% of 36 | 0.0% of 38 | 0.0% of 39 | 1.65 | 9.1 | 63 | 4.80 |
| 9 | 6.4% of 47 | 0.0% of 44 | 0.0% of 43 | 0.0% of 44 | 2.04 | 10.0 | 65 | 6.02 |
| 10 | 5.4% of 112 | 1.6% of 124 | 1.6% of 123 | 0.0% of 120 | 0.96 | 10.3 | 63 | 3.43 |

#### Careers, job by job (medians)

| After job | Level | Danger | Gold | Best gear owned | Slashing (Swords) | Bludgeoning (Maces) | Stabbing (Daggers) | Athletics | Mysticism (Mage) | Destruction (Mage) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 5 | 0 | 495 | 0.0% | 72 | 32 | 84 | 25 | 31 | 54 |
| 1 | 7 | 3 | 543 | 0.0% | 89 | 62 | 99 | 25 | 34 | 72 |
| 2 | 8 | 4 | 893 | 59.4% | 98 | 86 | 100 | 25 | 37 | 82 |
| 3 | 10 | 5 | 1297 | 97.5% | 100 | 96 | 100 | 25 | 43 | 92 |
| 4 | 11 | 7 | 2180 | 100.0% | 100 | 100 | 100 | 25 | 50 | 99 |
| 5 | 11 | 8 | 2922 | 100.0% | 100 | 100 | 100 | 25 | 57 | 100 |
| 6 | 11 | 8 | 3731 | 100.0% | 100 | 100 | 100 | 25 | 64 | 100 |
| 7 | 11 | 9 | 4972 | 100.0% | 100 | 100 | 100 | 26 | 74 | 100 |
| 8 | 11 | 9 | 6253 | 100.0% | 100 | 100 | 100 | 26 | 78 | 100 |
| 9 | 11 | 10 | 7072 | 100.0% | 100 | 100 | 100 | 26 | 82 | 100 |
| 10 | 11 | 10 | 8128 | 100.0% | 100 | 100 | 100 | 26 | 86 | 100 |
| 11 | 11 | 10 | 9440 | 100.0% | 100 | 100 | 100 | 26 | 93 | 100 |
| 12 | 11 | 10 | 10650 | 100.0% | 100 | 100 | 100 | 26 | 96 | 100 |

#### What hurts, at jobs

|  | Share of harm | Killing blows |
| --- | ---: | ---: |
| ironbound | 26.3% | 3 |
| ghoul | 24.1% | 1 |
| skeletal warrior | 24.0% | 4 |
| Veldrane the Unburied | 6.5% | 3 |
| wraith | 5.7% | 2 |
| a sorcerer's fire | 4.1% | 0 |
| spikes | 3.6% | 1 |
| mimic | 2.4% | 1 |
| a fire trap | 1.7% | 0 |
| giant rat | 1.1% | 0 |
| a fall | 0.4% | 0 |
| something else | 0.1% | 0 |
| gravecaller | 0.0% | 0 |

#### Jobs by land

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| Barrow | 2.2% of 225 | 1.31 | 9.5 |
| Mine | 2.1% of 472 | 1.19 | 8.5 |
| Ossuary | 0.0% of 640 | 0.86 | 8.2 |
| Rootbound | 0.0% of 120 | 0.61 | 7.7 |

#### Jobs by goal

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| fetch | 1.4% of 487 | 0.94 | 7.4 |
| rescue | 0.8% of 486 | 1.09 | 10.2 |
| slay dead sorcerer | 1.2% of 81 | 1.01 | 6.4 |
| slay ghoul | 0.0% of 40 | 0.88 | 8.5 |
| slay gravecaller | 0.0% of 59 | 0.85 | 8.7 |
| slay ironbound | 0.0% of 35 | 1.33 | 8.7 |
| slay skeletal warrior | 1.8% of 164 | 1.20 | 8.5 |
| slay wraith | 0.0% of 105 | 0.77 | 6.9 |

## Duels

Forty of each, one against one, with no potions. Each cell has fights won, health lost and time taken.

#### A new player, danger 1: won, health lost, time

|  | Swords, Novice | Maces, Novice | Daggers, Novice | Mage, Novice | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 4%, 1 s | 100.0%, 3%, 1 s | 100.0%, 3%, 1 s | 100.0%, 0%, 0 s | 100.0%, 1%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 6%, 1 s | 100.0%, 5%, 1 s | 100.0%, 3%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 26%, 4 s | 100.0%, 17%, 3 s | 100.0%, 29%, 5 s | 100.0%, 0%, 1 s | 100.0%, 14%, 4 s | 100.0%, 4%, 3 s | 100.0%, 8%, 4 s | 100.0%, 0%, 1 s | 100.0%, 4%, 3 s | 100.0%, 2%, 2 s | 100.0%, 5%, 4 s | 100.0%, 0%, 1 s |
| ghoul | 100.0%, 18%, 3 s | 100.0%, 36%, 5 s | 100.0%, 16%, 4 s | 100.0%, 0%, 2 s | 100.0%, 7%, 3 s | 100.0%, 13%, 5 s | 100.0%, 8%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 6%, 5 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s |
| wraith | 100.0%, 28%, 8 s | 100.0%, 43%, 9 s | 100.0%, 31%, 8 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s |
| mimic | 100.0%, 28%, 4 s | 100.0%, 30%, 3 s | 100.0%, 13%, 2 s | 100.0%, 0%, 1 s | 100.0%, 18%, 3 s | 100.0%, 9%, 3 s | 100.0%, 9%, 2 s | 100.0%, 0%, 1 s | 100.0%, 7%, 3 s | 100.0%, 7%, 3 s | 100.0%, 5%, 2 s | 100.0%, 0%, 1 s |
| ironbound | 97.5%, 53%, 7 s | 95.0%, 44%, 5 s | 90.0%, 67%, 10 s | 100.0%, 50%, 7 s | 100.0%, 22%, 6 s | 100.0%, 13%, 5 s | 100.0%, 20%, 8 s | 100.0%, 25%, 6 s | 100.0%, 8%, 6 s | 100.0%, 4%, 5 s | 100.0%, 14%, 9 s | 100.0%, 8%, 6 s |
| gravecaller | 100.0%, 0%, 4 s | 100.0%, 0%, 4 s | 100.0%, 0%, 5 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s |
| sorcerer | 72.5%, 86%, 9 s | 50.0%, 97%, 8 s | 55.0%, 94%, 11 s | 100.0%, 24%, 5 s | 97.5%, 30%, 8 s | 100.0%, 31%, 7 s | 100.0%, 36%, 10 s | 100.0%, 9%, 5 s | 100.0%, 12%, 8 s | 100.0%, 14%, 7 s | 100.0%, 9%, 10 s | 100.0%, 43%, 5 s |

#### A seasoned one, danger 5: won, health lost, time

|  | Swords, Novice | Maces, Novice | Daggers, Novice | Mage, Novice | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 1%, 1 s | 100.0%, 1%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 0 s | 100.0%, 1%, 1 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 3%, 1 s | 100.0%, 2%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 11%, 3 s | 100.0%, 6%, 2 s | 100.0%, 14%, 4 s | 100.0%, 0%, 2 s | 100.0%, 6%, 3 s | 100.0%, 1%, 2 s | 100.0%, 4%, 4 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s | 100.0%, 2%, 4 s | 100.0%, 0%, 2 s |
| ghoul | 100.0%, 7%, 3 s | 100.0%, 17%, 4 s | 100.0%, 7%, 3 s | 100.0%, 0%, 2 s | 100.0%, 3%, 2 s | 100.0%, 5%, 4 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 2%, 4 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s |
| wraith | 100.0%, 12%, 7 s | 100.0%, 23%, 8 s | 100.0%, 14%, 7 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s |
| mimic | 100.0%, 13%, 3 s | 100.0%, 15%, 3 s | 100.0%, 5%, 2 s | 100.0%, 0%, 2 s | 100.0%, 7%, 3 s | 100.0%, 3%, 2 s | 100.0%, 3%, 2 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 3%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s |
| ironbound | 100.0%, 27%, 6 s | 100.0%, 20%, 4 s | 100.0%, 26%, 8 s | 100.0%, 28%, 6 s | 100.0%, 9%, 5 s | 100.0%, 6%, 4 s | 100.0%, 8%, 7 s | 100.0%, 9%, 5 s | 100.0%, 5%, 5 s | 100.0%, 3%, 4 s | 100.0%, 6%, 7 s | 100.0%, 5%, 5 s |
| gravecaller | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s |
| sorcerer | 100.0%, 43%, 8 s | 100.0%, 58%, 8 s | 97.5%, 53%, 10 s | 100.0%, 27%, 6 s | 100.0%, 16%, 7 s | 100.0%, 23%, 6 s | 100.0%, 12%, 9 s | 100.0%, 10%, 6 s | 100.0%, 5%, 7 s | 100.0%, 7%, 6 s | 100.0%, 6%, 8 s | 100.0%, 41%, 7 s |

#### A veteran, danger 10: won, health lost, time

|  | Swords, Novice | Maces, Novice | Daggers, Novice | Mage, Novice | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 2%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 4%, 2 s | 100.0%, 3%, 2 s | 100.0%, 6%, 3 s | 100.0%, 0%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 2 s | 100.0%, 2%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s |
| ghoul | 100.0%, 3%, 2 s | 100.0%, 7%, 4 s | 100.0%, 3%, 3 s | 100.0%, 0%, 3 s | 100.0%, 2%, 2 s | 100.0%, 2%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s | 100.0%, 5%, 3 s |
| wraith | 100.0%, 2%, 2 s | 100.0%, 3%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s |
| mimic | 100.0%, 8%, 3 s | 100.0%, 6%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 2 s | 100.0%, 2%, 2 s | 100.0%, 2%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s |
| ironbound | 100.0%, 11%, 4 s | 100.0%, 6%, 3 s | 100.0%, 12%, 6 s | 100.0%, 11%, 4 s | 100.0%, 3%, 3 s | 100.0%, 2%, 3 s | 100.0%, 4%, 5 s | 100.0%, 3%, 4 s | 100.0%, 2%, 4 s | 100.0%, 2%, 3 s | 100.0%, 2%, 5 s | 100.0%, 2%, 4 s |
| gravecaller | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s |
| sorcerer | 100.0%, 16%, 6 s | 100.0%, 22%, 5 s | 100.0%, 20%, 7 s | 100.0%, 21%, 8 s | 100.0%, 7%, 5 s | 100.0%, 5%, 4 s | 100.0%, 8%, 6 s | 100.0%, 12%, 8 s | 100.0%, 2%, 5 s | 100.0%, 2%, 4 s | 100.0%, 1%, 6 s | 100.0%, 32%, 8 s |
