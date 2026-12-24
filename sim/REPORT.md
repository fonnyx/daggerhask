# Balance report, 24 December 2026

From 120 careers of the story and twelve jobs: eight seeds, five builds and three talents.
The game has had one change of balance, slower growth of skills. "Before" is the same
careers without it, whose tables are in this file's history. Those also have a fourth talent, the novice,
who seldom blocked. It has been retired for playing worse than people do, and is left out of every figure here.

## What changed

- A hit with a weapon teaches a fifth of what it did, a miss likewise, and a bolt about a third.
- Skills slow down more as they rise: a lesson is worth half as much at 32 as at nothing, and a tenth at 75.

|  | Before | Now |
| --- | ---: | ---: |
| Swords' skill after the story, 4 jobs and 12 jobs | 72, 100, 100 | 40, 53, 78 |
| Level after 12 jobs, median | 11 | 6 |
| Deaths in the story | 3 of 123 | 7 of 127 |
| Deaths at jobs | 4 of 1,086 | 2 of 1,082 |
| Bars of health lost in the story | 0.53 | 1.21 |
| Bars of health lost in a job of danger 5 | 0.30 | 0.98 |
| Potions drunk in a job of danger 5 | 0.29 | 1.88 |
| Gold after 12 jobs, median | 10,939 | 8,091 |

## What it shows

1. **Growth lasts.** Skills still rise at the twelfth job, and danger rises with them: the median career
   reaches danger 9 there, not danger 10 at the ninth.
2. **The story is hard for anyone who blocks with a sword or mace.** Over 16 seeds, the steady died in 8 of 23 tries at
   it with swords and 10 of 26 in the mace build, which plays it with a sword too. All other bots together died in 4 of
   212. This is on purpose.
3. **After the story, hardly anything kills.** Jobs cost two to four times the health that they did at danger 4 to 7, but
   bots drink more potions and live: 2 deaths in 1,082 tries, one at danger 6 and one at danger 8.
4. **Potions are the likely reason**, though no run has gone without them. They cost 15, work at once and can be drunk one after another. Bots drink about
   two in each job of danger 4 to 7, and four at danger 8 and 9.
5. **Stepping back still beats blocking.** A dodger loses 0.50 bars in a job and a steady blocker 1.33.
   No dodger has died in 360 jobs.
6. **Danger outruns whoever learns everything.** It follows level, and level counts every skill. It has killed no
   all-rounder at a job so far, but they face the highest danger with the lowest skills.
7. **Gear still runs out early.** Everyone has silver and plate by the fourth job, and gold piles up after that.
8. **Skeletons, ghouls and ironbound do four fifths of the harm.** Rats and gravecallers hardly matter.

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

## Careers

120 careers, 1569 attempts, 1082 of them at jobs with crypts and 127 at the story. 0 got lost, and 0 gave up. Bots had to be freed from walls 0 times.

#### Deaths at jobs, by bot

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 0.0% of 72 | 1.4% of 73 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 |
| Expert | 0.0% of 72 | 1.4% of 73 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 |
| Dodger | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 |

#### Deaths in the story

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 20.0% of 10 | 27.3% of 11 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |
| Expert | 11.1% of 9 | 0.0% of 8 | 11.1% of 9 | 0.0% of 8 | 0.0% of 8 |
| Dodger | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |

#### Health lost in each job, in full bars

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 1.68 | 1.86 | 1.46 | 0.74 | 0.89 |
| Expert | 1.28 | 1.52 | 1.25 | 0.48 | 0.49 |
| Dodger | 0.49 | 0.58 | 0.53 | 0.48 | 0.41 |

#### Deaths by danger

| Danger | Steady | Expert | Dodger | Bars lost | Minutes | Kills | Potions drunk |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 11.1% of 45 | 4.8% of 42 | 0.0% of 40 | 1.21 | 7.1 | 31 | 1.69 |
| 1 | 0.0% of 37 | 0.0% of 38 | 0.0% of 37 | 0.55 | 5.7 | 31 | 0.75 |
| 2 | 0.0% of 42 | 0.0% of 42 | 0.0% of 43 | 0.46 | 5.9 | 32 | 0.61 |
| 3 | 0.0% of 39 | 0.0% of 38 | 0.0% of 38 | 0.45 | 5.9 | 32 | 0.57 |
| 4 | 0.0% of 42 | 0.0% of 41 | 0.0% of 42 | 0.95 | 7.9 | 47 | 1.78 |
| 5 | 0.0% of 33 | 0.0% of 36 | 0.0% of 35 | 0.98 | 7.2 | 43 | 1.88 |
| 6 | 0.0% of 41 | 2.4% of 41 | 0.0% of 41 | 1.06 | 7.6 | 45 | 2.17 |
| 7 | 0.0% of 42 | 0.0% of 42 | 0.0% of 40 | 1.08 | 7.5 | 45 | 2.28 |
| 8 | 2.4% of 42 | 0.0% of 39 | 0.0% of 41 | 1.71 | 10.2 | 64 | 4.19 |
| 9 | 0.0% of 17 | 0.0% of 18 | 0.0% of 19 | 1.51 | 11.5 | 64 | 3.98 |
| 10 | 0.0% of 26 | 0.0% of 26 | 0.0% of 24 | 0.97 | 12.8 | 63 | 2.80 |

#### Careers, job by job (medians)

| After job | Level | Danger | Gold | Best gear owned | Slashing (Swords) | Bludgeoning (Maces) | Stabbing (Daggers) | Athletics | Mysticism (Mage) | Destruction (Mage) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 1 | 0 | 507 | 0.0% | 40 | 32 | 44 | 25 | 31 | 35 |
| 1 | 2 | 1 | 413 | 0.0% | 44 | 38 | 50 | 25 | 32 | 42 |
| 2 | 2 | 2 | 632 | 51.7% | 48 | 41 | 55 | 25 | 33 | 45 |
| 3 | 3 | 2 | 836 | 87.5% | 50 | 44 | 57 | 25 | 36 | 49 |
| 4 | 3 | 3 | 1424 | 100.0% | 53 | 48 | 62 | 25 | 38 | 52 |
| 5 | 4 | 4 | 1886 | 100.0% | 60 | 54 | 69 | 25 | 43 | 58 |
| 6 | 4 | 5 | 2552 | 100.0% | 62 | 57 | 71 | 25 | 45 | 61 |
| 7 | 5 | 5 | 3395 | 100.0% | 64 | 59 | 74 | 25 | 49 | 65 |
| 8 | 5 | 6 | 4065 | 100.0% | 68 | 63 | 77 | 25 | 52 | 68 |
| 9 | 5 | 7 | 5105 | 100.0% | 71 | 67 | 80 | 25 | 57 | 73 |
| 10 | 6 | 7 | 6217 | 100.0% | 73 | 69 | 82 | 26 | 60 | 77 |
| 11 | 6 | 8 | 7148 | 100.0% | 76 | 71 | 84 | 26 | 65 | 80 |
| 12 | 6 | 9 | 8091 | 100.0% | 78 | 74 | 87 | 26 | 68 | 81 |

#### What hurts, at jobs

|  | Share of harm | Killing blows |
| --- | ---: | ---: |
| skeletal warrior | 31.0% | 0 |
| ghoul | 25.3% | 1 |
| ironbound | 24.1% | 0 |
| wraith | 4.3% | 0 |
| spikes | 3.9% | 1 |
| mimic | 2.9% | 0 |
| giant rat | 2.4% | 0 |
| Veldrane the Unburied | 2.1% | 0 |
| a sorcerer's fire | 2.1% | 0 |
| a fire trap | 1.6% | 0 |
| a fall | 0.4% | 0 |
| something else | 0.1% | 0 |
| gravecaller | 0.0% | 0 |

#### Jobs by land

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| Barrow | 0.0% of 165 | 1.19 | 9.6 |
| Mine | 0.6% of 347 | 1.11 | 7.8 |
| Ossuary | 0.0% of 480 | 0.82 | 7.5 |
| Rootbound | 0.0% of 90 | 0.57 | 6.7 |

#### Jobs by goal

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| fetch | 0.0% of 360 | 0.91 | 7.1 |
| rescue | 0.6% of 362 | 1.02 | 9.5 |
| slay dead sorcerer | 0.0% of 33 | 0.85 | 6.5 |
| slay ghoul | 0.0% of 60 | 0.61 | 6.8 |
| slay gravecaller | 0.0% of 30 | 0.91 | 6.4 |
| slay ironbound | 0.0% of 15 | 1.15 | 8.5 |
| slay skeletal warrior | 0.0% of 135 | 1.02 | 7.8 |
| slay wraith | 0.0% of 87 | 0.87 | 5.9 |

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
