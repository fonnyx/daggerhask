# Balance report, 24 December 2026

From 120 careers of the story and twelve jobs: eight seeds, five builds and three talents.

## What changed

1. **Skills grow slowly.** Swords reach 40 in the story and 78 after twelve jobs. They used to be at 100 by the third.
2. **Potions heal over time.** One gives 30 health over ten seconds, and another drunk meanwhile waits its turn.
3. **Skeletons and ironbound lunge.** They rush up to 1.2 m forward in the last quarter of a second before a blow lands.
   A step back no longer gets anyone clear. Dodgers now block those two, and step back from the rest.
4. **The bots get out of crowds.** They used to stand among three or four foes, blocking until they
   were too tired to, and died with a dozen potions left. Now they break out if there is a way, and while badly hurt with a potion at work.

An earlier version of this report said that slow potions made one first try in twelve deadly from danger 4 up. Much of that was
the bots standing still. The same game kills better bots about half as often.

All of these are the present bots:

|  | Potions at once, no lunges | Slow potions, no lunges | Slow potions and lunges |
| --- | ---: | ---: | ---: |
| Careers | 45 | 120 | 120 |
| Deaths in the story, all tries | 5 of 50 | 13 of 133 | 13 of 133 |
| Deaths at first tries, danger 1 to 3 | 0 of 134 | 1 of 353 | 1 of 354 |
| Deaths at first tries, danger 4 to 7 | 0 of 171 | 16 of 471 | 9 of 470 |
| Deaths at first tries, danger 8 to 10 | 0 of 100 | 18 of 256 | 12 of 256 |
| Bars of health a job costs the steady | 1.13 | 1.14 | 1.13 |
| Bars of health a job costs the expert | 0.63 | 0.71 | 0.69 |
| Bars of health a job costs dodgers | 0.47 | 0.50 | 0.85 |

## What it shows

1. **Stepping back is no longer the cheapest way to fight.** It used to cost less health than even expert blocking. Now it
   costs more than that, and less than steady blocking. Dodgers still die least at jobs: 2 of 360 first tries, against 7 for the steady and 13
   for the expert.
2. **Never blocking is costly.** New players who step back from lunges too lose about six to nine times the health to skeletons and
   ironbound in duels. With the older bots, dodgers like that died in 11 of 25 tries at the story, over 3 seeds.
3. **Jobs kill now and then.** From danger 4 up, about one first try in 35 does. With potions that healed at once, none of 271 did.
4. **Crowds are what kills.** In nearly all of the deaths looked at closely, two to six foes were within 3 m, and there
   were potions left. Those were of the older bots.
5. **Lunges make jobs no deadlier.** There were fewer deaths with them than without, 22 against 35 of 1,080, which may be chance.
6. **Gear still runs out early.** Everyone has silver and plate by the fourth job, and gold piles up after that.

## Two players

Added on 25 December 2026, from `teams`: the story's crypt and ten jobs, alone and in pairs of the same talent. These are four
seeds that were not used to choose the numbers. In pairs, one bot leads and the other follows, both fight, and they help each other up.
Health and potions are for each player, and a try is lost when nobody is left standing.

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

## Careers

120 careers, 1611 attempts, 1118 of them at jobs with crypts and 133 at the story. 1 got lost, and 0 gave up. Bots had to be freed from walls 0 times.

#### Deaths at jobs, by bot

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 0.0% of 72 | 8.9% of 79 | 5.3% of 76 | 0.0% of 72 | 2.7% of 74 |
| Expert | 4.0% of 75 | 7.7% of 78 | 11.1% of 81 | 2.7% of 74 | 0.0% of 72 |
| Dodger | 0.0% of 72 | 1.4% of 73 | 0.0% of 72 | 3.9% of 76 | 0.0% of 72 |

#### Deaths in the story

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 42.9% of 14 | 0.0% of 8 | 11.1% of 9 | 0.0% of 8 | 20.0% of 10 |
| Expert | 0.0% of 8 | 11.1% of 9 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |
| Dodger | 27.3% of 11 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 | 0.0% of 8 |

#### Health lost in each job, in full bars

|  | Swords | Maces | Daggers | Mage | AllRound |
| --- | ---: | ---: | ---: | ---: | ---: |
| Steady | 1.32 | 1.54 | 1.20 | 0.68 | 0.86 |
| Expert | 0.71 | 1.05 | 0.89 | 0.41 | 0.38 |
| Dodger | 1.03 | 0.87 | 0.96 | 0.74 | 0.65 |

#### Deaths by danger

| Danger | Steady | Expert | Dodger | Bars lost | Minutes | Kills | Potions drunk |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 18.4% of 49 | 2.4% of 41 | 7.0% of 43 | 1.31 | 7.2 | 31 | 1.94 |
| 1 | 0.0% of 37 | 0.0% of 38 | 0.0% of 37 | 0.58 | 5.8 | 31 | 0.99 |
| 2 | 0.0% of 43 | 0.0% of 42 | 0.0% of 44 | 0.57 | 6.0 | 32 | 0.89 |
| 3 | 0.0% of 38 | 2.6% of 39 | 0.0% of 37 | 0.51 | 5.9 | 32 | 0.79 |
| 4 | 2.4% of 42 | 0.0% of 42 | 0.0% of 41 | 0.99 | 8.1 | 47 | 1.94 |
| 5 | 0.0% of 35 | 5.3% of 38 | 0.0% of 36 | 0.85 | 7.4 | 43 | 1.69 |
| 6 | 6.8% of 44 | 2.4% of 41 | 0.0% of 43 | 0.89 | 7.6 | 45 | 1.80 |
| 7 | 7.1% of 42 | 7.1% of 42 | 0.0% of 38 | 0.89 | 7.4 | 44 | 1.83 |
| 8 | 2.3% of 44 | 14.6% of 48 | 2.3% of 44 | 1.49 | 10.2 | 63 | 3.65 |
| 9 | 22.7% of 22 | 21.7% of 23 | 0.0% of 16 | 1.26 | 10.1 | 56 | 3.08 |
| 10 | 0.0% of 26 | 3.7% of 27 | 10.3% of 29 | 0.97 | 12.3 | 61 | 2.98 |

#### Careers, job by job (medians)

| After job | Level | Danger | Gold | Best gear owned | Slashing (Swords) | Bludgeoning (Maces) | Stabbing (Daggers) | Athletics | Mysticism (Mage) | Destruction (Mage) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 1 | 0 | 490 | 0.0% | 40 | 32 | 44 | 25 | 31 | 35 |
| 1 | 2 | 1 | 416 | 0.0% | 44 | 37 | 50 | 25 | 32 | 42 |
| 2 | 2 | 2 | 625 | 51.7% | 48 | 41 | 55 | 25 | 33 | 45 |
| 3 | 3 | 2 | 818 | 87.5% | 50 | 44 | 57 | 25 | 36 | 49 |
| 4 | 3 | 3 | 1415 | 100.0% | 53 | 48 | 62 | 25 | 38 | 52 |
| 5 | 4 | 4 | 1896 | 100.0% | 60 | 53 | 68 | 25 | 43 | 58 |
| 6 | 4 | 5 | 2533 | 100.0% | 62 | 57 | 71 | 25 | 44 | 61 |
| 7 | 5 | 5 | 3437 | 100.0% | 65 | 59 | 73 | 25 | 48 | 65 |
| 8 | 5 | 6 | 4030 | 100.0% | 68 | 63 | 77 | 25 | 52 | 69 |
| 9 | 5 | 7 | 5069 | 100.0% | 71 | 67 | 80 | 26 | 57 | 73 |
| 10 | 6 | 7 | 6242 | 100.0% | 73 | 69 | 82 | 26 | 60 | 77 |
| 11 | 6 | 8 | 7179 | 100.0% | 76 | 71 | 84 | 26 | 66 | 80 |
| 12 | 6 | 9 | 8110 | 100.0% | 78 | 74 | 87 | 26 | 69 | 83 |

#### What hurts, at jobs

|  | Share of harm | Killing blows |
| --- | ---: | ---: |
| skeletal warrior | 31.6% | 15 |
| ironbound | 25.6% | 4 |
| ghoul | 22.1% | 14 |
| spikes | 3.9% | 0 |
| wraith | 3.8% | 1 |
| mimic | 3.0% | 1 |
| giant rat | 3.0% | 0 |
| Veldrane the Unburied | 2.6% | 2 |
| a sorcerer's fire | 2.3% | 0 |
| a fire trap | 1.5% | 0 |
| a fall | 0.5% | 0 |
| something else | 0.1% | 0 |

#### Jobs by land

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| Barrow | 2.9% of 170 | 1.12 | 9.7 |
| Mine | 3.6% of 359 | 0.90 | 7.9 |
| Ossuary | 3.6% of 498 | 0.86 | 7.5 |
| Rootbound | 1.1% of 91 | 0.58 | 6.6 |

#### Jobs by goal

|  | Deaths | Bars lost | Minutes |
| --- | ---: | ---: | ---: |
| fetch | 3.5% of 374 | 0.82 | 7.1 |
| rescue | 3.7% of 374 | 0.94 | 9.4 |
| slay dead sorcerer | 8.3% of 36 | 1.16 | 6.9 |
| slay ghoul | 0.0% of 60 | 0.72 | 7.4 |
| slay gravecaller | 0.0% of 30 | 0.97 | 6.5 |
| slay ironbound | 0.0% of 15 | 1.20 | 8.7 |
| slay skeletal warrior | 3.6% of 140 | 0.97 | 7.8 |
| slay wraith | 2.2% of 89 | 0.76 | 6.0 |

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
