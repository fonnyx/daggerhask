# Balance report, 25 December 2026

From 120 careers of the story and twelve jobs: eight seeds, five builds and three talents. Another 120 of the
same bots never went to an enchanter, for comparison.

## What changed

1. **Enchanters.** Six market towns and the city sell enchantments for weapons, which wear out and can be recharged, and rings.
2. **The bots go there.** Once they have silver and plate they buy one enchantment and two rings, and recharge the weapon when it
   is more than three fifths spent. They travel by the map, wolves and all.

|  | Without magic | With magic |
| --- | ---: | ---: |
| Gold in hand after twelve jobs, median | 8084 | 3181 |
| Deaths at first tries, danger 1 to 3 | 1 of 354 | 1 of 354 |
| Deaths at first tries, danger 4 to 7 | 8 of 471 | 6 of 477 |
| Deaths at first tries, danger 8 to 10 | 11 of 255 | 2 of 249 |
| Bars of health a job costs, danger 4 to 7 | 0.91 | 0.84 |
| Bars of health a job costs, danger 8 to 10 | 1.26 | 1.14 |

## What it shows

1. **Gold has a use for longer.** One-off purchases take most of it from the fourth job to the tenth.
2. **Upkeep is a third of late income, not half.** Over jobs 10 to 12, recharging and relighting took about 300 of the 1,020 gold
   gained at each: 400 for Flame, and 250 for Reaping or Riposte. So gold still piles up from the eleventh job, though at a slower rate.
3. **Magic makes jobs about a tenth cheaper in health.** It does not make fights trivial.
4. **Last Breath makes the hardest jobs much safer.** It saved its wearer 9 times of 11, and accounts for most of the difference in deaths from danger 8 up.
   At first it only left them a quarter of their health, and 13 of 14 died all the same. Now it leaves half, and throws back whoever is near.
5. **No enchantment stands out.** Deaths are too few to rank them by. Those with Riposte died most, 3.4% against 0.5%, but every build and
   talent was given each in turn, whether or not it suited them.

## Two players

Added on 25 December 2026, from `teams`: the story's crypt and ten jobs, alone and in pairs of the same talent. These are four
seeds that were not used to choose the numbers. In pairs, one bot leads and the other follows, both fight, and they help each other up.
Health and potions are for each player, and a try is lost when nobody is left standing. None of them go to enchanters.

| Danger | Players | First tries lost | Falls a try | Bars lost each | Potions each | Minutes |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Story | 1 | 1 of 60 | 0.03 | 1.18 | 1.76 | 6.5 |
| Story | 2 | 1 of 60 | 0.20 | 1.05 | 1.41 | 7.3 |
| 1 to 3 | 1 | 0 of 216 | 0.00 | 0.60 | 0.98 | 6.0 |
| 1 to 3 | 2 | 0 of 247 | 0.01 | 0.59 | 1.01 | 6.4 |
| 4 to 7 | 1 | 5 of 304 | 0.03 | 0.79 | 1.57 | 7.6 |
| 4 to 7 | 2 | 0 of 303 | 0.04 | 0.76 | 1.58 | 7.9 |
| 8 to 10 | 1 | 4 of 80 | 0.12 | 0.93 | 2.27 | 10.6 |
| 8 to 10 | 2 | 1 of 50 | 0.12 | 1.00 | 2.59 | 10.8 |

1. **Pairs are hurt as much as one alone.** That takes monsters with twice the health whose blows are half as strong again. With twice the
   health alone, pairs lost only about two thirds as much each.
2. **Pairs lose fewer jobs.** They fall about as often at jobs, but are nearly always helped up: 1 of 600 first tries was lost, against 9 of 600 alone.
3. **Falls are commoner in the story**, about one in five tries, when nobody has much health yet.

Bots never shout, split up or get in each other's way on purpose, and journeys and wolves played no part.

### Over a line

Added with rollback, from `lag 3`: 18 outings of up to two minutes into the story's crypt for each line, 108 in all. The two copies
never differed. Lag is for both ways together.

| Lag | Steps replayed for each played | Friend out of place, 1 time in 100 | Monsters out of place, 1 time in 1,000 | Bars lost each |
| --- | ---: | ---: | ---: | ---: |
| none | 0.33 | 0.00 m | 0.00 m | 0.33 |
| 50 ms | 0.66 | 0.05 m | 0.00 m | 0.34 |
| 100 ms | 1.32 | 0.21 m | 0.01 m | 0.37 |
| 200 ms | 2.38 | 0.41 m | 0.06 m | 0.37 |
| 300 ms | 3.32 | 0.55 m | 0.10 m | 0.47 |
| 100 ms, uneven, 15% lost | 1.30 | 0.21 m | 0.04 m | 0.41 |

Players always saw their own place and health as they really were, as near as was measured. A friend jumps further now and then, when they blink or
leave the crypt. The bars are of few outings, so only the trend counts. A step takes at most
2.1 of the 16.7 ms there are, going back included. The exception is one of 8.3 ms in the first run, probably while the crypt was still being worked out.

Two real copies of the program, with made-up input and a relay in between, were also run at 100 ms with 3% lost and the line cut for three
seconds. Both stopped at the same step, went on by themselves, and every checksum that could be compared was the same.

So were joining midway, saving, loading, starting over, going on alone during a cut, killing either program and starting it again, and
making one of the two work something out wrong on purpose, which was mended within two seconds.

## Bugs that the bots found

All are fixed, and have tests. The first two fixes alone changed neither the health lost in each job nor the time taken.

- **Doors did not open for anyone right up against them.** Walking into a door and pressing E failed on all 720 sides of
  hinged doors in 20 crypts.
- **Some stairs trapped the player for good.** Beside a passage with a lower ceiling, walking up while hugging the
  side wedged the player in 53 of 180 crypts. It now happens in none of 360.
- **Nobody could help up a friend who fell in a doorway.** E went to the door, which was nearer, and which the body kept from shutting.

One more turned up on the way, with no bots: **a spell went on sounding for as long as a menu stood open** that was opened
straight after casting it. The sound now plays once.

## What to bear in mind

- Bots face their foes perfectly and never panic, so people will die more often than this.
- All bots of a seed share a story crypt, and often the same jobs, so eight seeds are fewer than they look.
- They run only to get out of a crowd, so athletics is hardly tested. They never look for vaults, use Recall or turn on True Sight.
- No career led to a fen crypt.
- Maces cost too much for a new player's purse, so those bots play the story with a sword.
- How bots handle crowds decides much of how often they die; see above. Changes to the bots move these figures as much
  as changes to the game, so only compare runs of the same bots.
- They never buy Long Step unless they are mages, or Feather unless they are dodgers, and never enchant a second weapon. A player who does will spend more.

## Careers

120 careers, 1585 attempts, 1094 of them at jobs with crypts and 131 at the story. 1 got lost, and 0 gave up. Bots had to be freed from walls 0 times. Last Breath went dark in 11 of 312 attempts by its wearers, who died all the same in 2.

#### Deaths at jobs, by bot

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 1.4% of 73 | 0.0% of 72 | 5.3% of 76 | 0.0% of 73 | 2.7% of 74 |
| Expert | 0.0% of 72 | 4.0% of 75 | 0.0% of 72 | 0.0% of 72 | 4.0% of 75 |
| Dodger | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 | 0.0% of 72 |

#### Deaths in the story

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 38.5% of 13 | 0.0% of 8 | 11.1% of 9 | 0.0% of 8 | 20.0% of 10 |
| Expert | 0.0% of 8 | 11.1% of 9 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |
| Dodger | 20.0% of 10 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |

#### Health lost in each job, in full bars

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 1.13 | 1.58 | 1.08 | 0.73 | 0.91 |
| Expert | 0.70 | 0.85 | 0.67 | 0.36 | 0.43 |
| Dodger | 0.88 | 0.83 | 0.81 | 0.61 | 0.60 |

#### Deaths by danger

| Danger | Steady | Expert | Dodger | Bars lost | Minutes | Kills | Potions drunk |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 16.7% of 48 | 2.4% of 41 | 4.8% of 42 | 1.30 | 7.3 | 32 | 1.95 |
| 1 | 0.0% of 37 | 0.0% of 38 | 0.0% of 37 | 0.58 | 5.8 | 31 | 0.98 |
| 2 | 0.0% of 42 | 0.0% of 42 | 0.0% of 45 | 0.56 | 6.0 | 32 | 0.89 |
| 3 | 0.0% of 39 | 2.6% of 39 | 0.0% of 36 | 0.51 | 5.9 | 31 | 0.76 |
| 4 | 2.4% of 42 | 2.4% of 42 | 0.0% of 41 | 0.93 | 8.0 | 47 | 1.79 |
| 5 | 2.8% of 36 | 0.0% of 37 | 0.0% of 36 | 0.80 | 7.3 | 43 | 1.57 |
| 6 | 10.6% of 47 | 4.7% of 43 | 0.0% of 43 | 0.80 | 7.4 | 45 | 1.56 |
| 7 | 0.0% of 41 | 0.0% of 41 | 0.0% of 39 | 0.82 | 7.6 | 47 | 1.71 |
| 8 | 0.0% of 40 | 0.0% of 38 | 0.0% of 41 | 1.23 | 10.4 | 67 | 2.97 |
| 9 | 0.0% of 19 | 9.5% of 21 | 0.0% of 17 | 1.14 | 11.0 | 65 | 2.93 |
| 10 | 0.0% of 25 | 0.0% of 25 | 0.0% of 25 | 0.99 | 13.2 | 68 | 3.15 |

#### Careers, job by job (medians)

| After job | Level | Danger | Gold | Best gear owned | Slashing (Swords) | Bludgeoning (Maces) | Stabbing (Daggers) | Athletics | Mysticism (Mage) | Destruction (Mage) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 1 | 0 | 490 | 0.0% | 40 | 32 | 44 | 25 | 31 | 35 |
| 1 | 2 | 1 | 416 | 0.0% | 44 | 37 | 50 | 25 | 32 | 42 |
| 2 | 2 | 2 | 625 | 51.7% | 48 | 41 | 55 | 25 | 33 | 45 |
| 3 | 3 | 2 | 807 | 87.5% | 50 | 44 | 57 | 25 | 36 | 49 |
| 4 | 3 | 3 | 935 | 100.0% | 53 | 48 | 62 | 25 | 38 | 52 |
| 5 | 4 | 4 | 1112 | 100.0% | 59 | 53 | 68 | 25 | 42 | 58 |
| 6 | 4 | 5 | 1128 | 100.0% | 62 | 56 | 71 | 25 | 45 | 61 |
| 7 | 5 | 5 | 1464 | 100.0% | 64 | 59 | 73 | 25 | 48 | 66 |
| 8 | 5 | 6 | 1593 | 100.0% | 67 | 63 | 77 | 25 | 52 | 69 |
| 9 | 5 | 7 | 1757 | 99.2% | 70 | 66 | 80 | 26 | 57 | 73 |
| 10 | 5 | 7 | 1978 | 100.0% | 72 | 68 | 81 | 26 | 62 | 77 |
| 11 | 6 | 8 | 2783 | 100.0% | 75 | 71 | 84 | 26 | 66 | 81 |
| 12 | 6 | 9 | 3181 | 100.0% | 77 | 74 | 86 | 26 | 68 | 82 |

#### Gold spent on magic before each job (means)

| Job | Enchanting | Rings | Recharging | Relighting | Gained at the job |
| --- | ---: | ---: | ---: | ---: | ---: |
| 1 | 0 | 0 | 0 | 0 | 306 |
| 2 | 0 | 0 | 0 | 0 | 416 |
| 3 | 0 | 12 | 0 | 0 | 411 |
| 4 | 110 | 147 | 0 | 0 | 483 |
| 5 | 353 | 88 | 5 | 0 | 555 |
| 6 | 265 | 229 | 70 | 0 | 630 |
| 7 | 281 | 218 | 105 | 0 | 885 |
| 8 | 48 | 502 | 224 | 0 | 871 |
| 9 | 10 | 396 | 239 | 2 | 860 |
| 10 | 0 | 382 | 296 | 2 | 992 |
| 11 | 0 | 119 | 272 | 0 | 1118 |
| 12 | 0 | 138 | 330 | 10 | 959 |

#### By enchantment, danger 4 and up

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| None | 2.2% of 92 | 0.93 | 8.5 |
| Flame | 0.5% of 202 | 0.90 | 9.0 |
| Reaping | 0.5% of 213 | 1.01 | 9.0 |
| Riposte | 3.4% of 232 | 0.90 | 8.7 |

#### What hurts, at jobs

|  | Share of harm | Killing blows |
| --- | ---: | ---: |
| ironbound | 28.1% | 1 |
| skeletal warrior | 26.9% | 3 |
| ghoul | 23.8% | 8 |
| giant rat | 4.4% | 0 |
| spikes | 3.9% | 0 |
| wraith | 3.8% | 0 |
| mimic | 3.0% | 1 |
| Veldrane the Unburied | 2.2% | 0 |
| a sorcerer's fire | 2.1% | 0 |
| a fire trap | 1.1% | 0 |
| a fall | 0.6% | 0 |
| something else | 0.1% | 0 |

#### Jobs by land

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| Barrow | 0.5% of 194 | 0.93 | 8.2 |
| Drowned | 0.0% of 21 | 0.82 | 7.8 |
| Mine | 1.7% of 288 | 0.80 | 8.0 |
| Ossuary | 1.5% of 328 | 0.74 | 7.1 |
| Rootbound | 0.8% of 263 | 0.82 | 8.6 |

#### Jobs by goal

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| fetch | 0.3% of 362 | 0.77 | 7.2 |
| rescue | 2.7% of 370 | 0.90 | 9.5 |
| slay dead sorcerer | 0.0% of 33 | 0.87 | 6.6 |
| slay ghoul | 0.0% of 60 | 0.65 | 6.9 |
| slay gravecaller | 0.0% of 30 | 0.75 | 6.3 |
| slay ironbound | 0.0% of 15 | 1.10 | 7.9 |
| slay skeletal warrior | 0.0% of 135 | 0.84 | 8.0 |
| slay wraith | 2.2% of 89 | 0.64 | 5.8 |

## Duels

Forty of each, one against one, with no potions. Each cell has fights won, health lost and time taken.

#### A new player, danger 1: won, health lost, time

|  | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Expert | Maces, Expert | Daggers, Expert | Mage, Expert | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 1%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 6%, 1 s | 100.0%, 5%, 1 s | 100.0%, 3%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 14%, 4 s | 100.0%, 6%, 3 s | 100.0%, 8%, 5 s | 100.0%, 0%, 1 s | 100.0%, 9%, 4 s | 100.0%, 3%, 3 s | 100.0%, 2%, 5 s | 100.0%, 0%, 1 s | 100.0%, 14%, 4 s | 100.0%, 6%, 3 s | 100.0%, 8%, 5 s | 100.0%, 0%, 1 s |
| ghoul | 100.0%, 7%, 3 s | 100.0%, 13%, 5 s | 100.0%, 10%, 3 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 8%, 5 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 6%, 5 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s |
| wraith | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s |
| mimic | 100.0%, 18%, 4 s | 100.0%, 9%, 3 s | 100.0%, 9%, 2 s | 100.0%, 0%, 1 s | 100.0%, 13%, 4 s | 100.0%, 7%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 8%, 3 s | 100.0%, 7%, 3 s | 100.0%, 5%, 2 s | 100.0%, 0%, 1 s |
| ironbound | 97.5%, 28%, 7 s | 100.0%, 13%, 5 s | 100.0%, 22%, 9 s | 95.0%, 31%, 6 s | 100.0%, 14%, 6 s | 100.0%, 4%, 5 s | 100.0%, 12%, 9 s | 100.0%, 6%, 5 s | 97.5%, 28%, 7 s | 100.0%, 13%, 5 s | 100.0%, 22%, 9 s | 95.0%, 31%, 6 s |
| gravecaller | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 4 s | 100.0%, 0%, 2 s |
| sorcerer | 97.5%, 32%, 9 s | 97.5%, 31%, 7 s | 97.5%, 39%, 11 s | 100.0%, 10%, 5 s | 100.0%, 8%, 9 s | 97.5%, 16%, 7 s | 100.0%, 6%, 12 s | 100.0%, 4%, 5 s | 100.0%, 13%, 9 s | 100.0%, 14%, 7 s | 100.0%, 11%, 11 s | 97.5%, 42%, 5 s |

#### A seasoned one, danger 5: won, health lost, time

|  | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Expert | Maces, Expert | Daggers, Expert | Mage, Expert | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 1%, 1 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 3%, 1 s | 100.0%, 2%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 6%, 3 s | 100.0%, 1%, 2 s | 100.0%, 5%, 4 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 4 s | 100.0%, 0%, 2 s | 100.0%, 6%, 3 s | 100.0%, 1%, 2 s | 100.0%, 5%, 4 s | 100.0%, 0%, 2 s |
| ghoul | 100.0%, 3%, 2 s | 100.0%, 6%, 4 s | 100.0%, 3%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 3%, 4 s | 100.0%, 1%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 3%, 4 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s |
| wraith | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s |
| mimic | 100.0%, 7%, 3 s | 100.0%, 4%, 2 s | 100.0%, 3%, 2 s | 100.0%, 0%, 2 s | 100.0%, 4%, 3 s | 100.0%, 2%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 3%, 3 s | 100.0%, 3%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s |
| ironbound | 100.0%, 13%, 5 s | 100.0%, 5%, 4 s | 100.0%, 12%, 7 s | 100.0%, 13%, 5 s | 100.0%, 5%, 5 s | 100.0%, 1%, 4 s | 100.0%, 5%, 7 s | 100.0%, 3%, 6 s | 100.0%, 13%, 5 s | 100.0%, 5%, 4 s | 100.0%, 12%, 7 s | 100.0%, 13%, 5 s |
| gravecaller | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s |
| sorcerer | 100.0%, 18%, 7 s | 100.0%, 24%, 6 s | 100.0%, 13%, 9 s | 100.0%, 10%, 6 s | 100.0%, 3%, 7 s | 100.0%, 19%, 6 s | 100.0%, 2%, 9 s | 100.0%, 3%, 6 s | 100.0%, 5%, 7 s | 100.0%, 6%, 6 s | 100.0%, 6%, 9 s | 100.0%, 41%, 7 s |

#### A veteran, danger 10: won, health lost, time

|  | Swords, Steady | Maces, Steady | Daggers, Steady | Mage, Steady | Swords, Expert | Maces, Expert | Daggers, Expert | Mage, Expert | Swords, Dodger | Maces, Dodger | Daggers, Dodger | Mage, Dodger |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| giant rat | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s | 100.0%, 2%, 1 s | 100.0%, 1%, 1 s | 100.0%, 0%, 1 s | 100.0%, 0%, 0 s |
| skeletal warrior | 100.0%, 2%, 2 s | 100.0%, 0%, 2 s | 100.0%, 2%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 2%, 2 s | 100.0%, 0%, 2 s | 100.0%, 2%, 3 s | 100.0%, 0%, 2 s |
| ghoul | 100.0%, 2%, 2 s | 100.0%, 2%, 3 s | 100.0%, 1%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 1%, 3 s | 100.0%, 1%, 2 s | 100.0%, 5%, 3 s |
| wraith | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s |
| mimic | 100.0%, 2%, 2 s | 100.0%, 2%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 1%, 2 s | 100.0%, 1%, 2 s | 100.0%, 0%, 1 s | 100.0%, 0%, 2 s |
| ironbound | 100.0%, 4%, 3 s | 100.0%, 2%, 3 s | 100.0%, 4%, 5 s | 100.0%, 4%, 4 s | 100.0%, 1%, 4 s | 100.0%, 0%, 3 s | 100.0%, 1%, 5 s | 100.0%, 2%, 5 s | 100.0%, 4%, 3 s | 100.0%, 2%, 3 s | 100.0%, 4%, 5 s | 100.0%, 4%, 4 s |
| gravecaller | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s | 100.0%, 0%, 2 s | 100.0%, 0%, 2 s | 100.0%, 0%, 3 s | 100.0%, 0%, 3 s |
| sorcerer | 100.0%, 7%, 5 s | 100.0%, 5%, 4 s | 100.0%, 8%, 6 s | 100.0%, 12%, 8 s | 100.0%, 3%, 5 s | 100.0%, 1%, 4 s | 100.0%, 1%, 6 s | 100.0%, 4%, 8 s | 100.0%, 2%, 5 s | 100.0%, 2%, 4 s | 100.0%, 1%, 6 s | 100.0%, 33%, 8 s |
