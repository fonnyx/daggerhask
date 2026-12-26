-- | Checks on generation and rules, plus a bot that plays the whole quest
-- through the same 'step' function the game uses.
module Main (main) where

import Control.Exception (throw)
import Control.Monad (unless)
import Data.List (isInfixOf, minimumBy, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hClose, hSetBuffering, openTempFile, stdout)
import Text.Read (readMaybe)

import Daggerhask.Birds
import Daggerhask.Cues
import Daggerhask.Dungeon
import Daggerhask.Font (textWidth, wrapText)
import Daggerhask.Game
import Daggerhask.Interior (Room (..), roomAt, roomBehind)
import Daggerhask.Instruments
import Daggerhask.Music
import Daggerhask.Noise (hash)
import Daggerhask.Overworld (arrival, folkOf)
import Daggerhask.Province hiding (centre)
import Daggerhask.Render (gait)
import Daggerhask.Save
import Daggerhask.Sound
import Daggerhask.Sprites (Look (..), Material (..), Sprite (..), SwingDir (..), Weapon (..), WeaponKind (..), monsters, motionFrames, actorMotions, sprite, Actor (..), actorSizes, weaponMake)
import qualified Daggerhask.Sprites as Motion (Motion (..))
import Daggerhask.Palette (Ramp (Fire, Violet), paletteRGB)
import Daggerhask.Texture (Texture (..), Theme (..), Dressing (..), dressing, gloomOf, halved, mkTexture, ripAt, textures)
import Daggerhask.Weather
import Daggerhask.World
import Linked (linkedTests)
import Meeting (meetingChecks, meetingTests)
import Party (partyTests)
import Reunion (reunionTests)
import Router (routerTests)
import Trial (trial)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let part = case map readMaybe args of
        [] -> every
        [Just k, Just n] | n > 0 -> [ t | (i, t) <- zip [0 ..] every, i `mod` n == (k :: Int) ]
        _ -> error "usage: spec [PART OF], to run every OFth test starting from PART"
  results <- mapM run part
  unless (and results) exitFailure
  where
    every = map (fmap pure) (tests ++ partyTests world ++ linkedTests world ++ meetingTests world ++ reunionTests world ++ routerTests) ++ meetingChecks world ++ [("saves: one that fails leaves the last one whole, and a damaged one is told from none", savesKept)]
    run (name, check) = check >>= \ok -> putStrLn ((if ok then "ok    " else "FAIL  ") ++ name) >> pure ok

tests :: [(String, Bool)]
tests =
    [ ("crypts: every cell can be walked to (60 seeds)", null [ (s, n) | s <- [1 .. 60], n <- [2 .. 4], not (connected (plan s n)) ])
    , ("crypts: the lich is far from the entrance, on the lowest storey", null [ s | s <- [1 .. 60], n <- [2 .. 4], let p = plan s n, let (_, _, k) = plBoss p, bossDistance p < 20 || k /= 0 ])
    , ("crypts: storeys lie one over another without touching", cryptsStack)
    , ("crypts: there are halls, bridges over them and passages that cross", cryptsVary)
    , ("crypts: no door opens onto a drop or a wall", null [ (s, t) | s <- [1 .. 40], t <- [0, 5, 9], let c = CryptSpec s t Fetch (toEnum (s `mod` 6)), let cs = plCells (cryptPlan c)
                                                                   , d <- foldr (:) [] (lvDoors (buildCrypt c)), let (x, z, k) = nodeAt cs (dX d, dY d, dZ d), let (i, j) = if dSpansX d then (0, 1) else (1, 0)
                                                                   , or [ null [ () | q <- nextTo cs (x, z, k), let (x', z', _) = q, (x', z') == (x + e * i, z + e * j) ] | e <- [-1, 1] ] ])
    , ("crypts: every portcullis is on the near side of a way, with its lever before it", gatesOpenInOrder)
    , ("crypts: vaults are behind secret doors only, and hold something", vaultsHidden)
    , ("portcullis: stops walkers and blinks, not sight or bolts, and opens only to its lever", barsHold)
    , ("portcullis: a mark set beside one does not open it", barsStayShut)
    , ("secret doors: look like wall, on the map too, until found by their draught", secretsKept)
    , ("water: is held in on every side, and leaves every way walkable", waterHeld)
    , ("water: slows whoever wades, but not wraiths, nor anyone above it", waterSlows)
    , ("water: stops walkers, jumpers and blinks where it is deep, not sight or bolts", deepStops)
    , ("water: a lever drains the deep for good, and it can be walked through", deepDrains)
    , ("traps: lie in plain corridors with a way over them, more in tougher crypts", trapsPlaced)
    , ("traps: spikes catch who walks on, not who runs or jumps, and get ready again", spikesWork)
    , ("traps: a face spits fire that can be dodged or blocked", facesWork)
    , ("traps: monsters set none off, but are hurt by spikes", trapsAndMonsters)
    , ("traps: fire burns the first monster in its way, and not whoever is behind", fireAndMonsters)
    , ("traps: are on the map once set off, or with True Sight", trapsMapped)
    , ("falls: hurt from a storey up, less the better the athlete, whatever is worn", fallsHurt)
    , ("falls: a blink breaks one", blinkCatches)
    , ("themes: follow the land, except for Veldrane's crypt, and greet whoever comes in", themesByLand)
    , ("themes: each has its own walls and floor, and nothing of another's", themesDressed)
    , ("themes: what lies about is by the walls, in the open and out of the way", themesLittered)
    , ("themes: each suits some monsters, and none is much more dangerous", themesPeopled)
    , ("crypts: more dangerous ones have more storeys", map (lvStoreys . buildCrypt . (\t -> CryptSpec 5 t Fetch Barrow)) [0, 3, 4, 7, 8, 10] == [2, 2, 3, 3, 4, 4])
    , ("crypts: the deepest can be cleared and left again", deepestCleared)
    , ("crypts: the compass leads out from anywhere", compassLeadsOut)
    , ("maps: every storey has its own, and shows only what was seen of it", mapsByStorey)
    , ("levels: starts, spawns and loot are in the open", null (concatMap (misplaced . buildWorld) [seed, 1, 2, 3] ++ concatMap (\c -> misplaced world { wCrypt = buildCrypt c, wSpec = c }) (themed 3 [2, 9])))
    , ("fuzz: random play never enters a wall or falls through", all fuzz [1 .. 8])
    , ("obstacles: trees, rocks, barrels and torches stop walkers from every side", obstaclesBlock)
    , ("obstacles: walkers slide around instead of sticking", obstaclesSlide)
    , ("obstacles: someone inside one can walk out", obstaclesFree)
    , ("obstacles: none crowds a doorway, spawn or loot", doorsClear)
    , ("obstacles: bolts hit rocks but pass above them", obstaclesStopBolts)
    , ("combat: a swung sword kills a rat", swordKills)
    , ("combat: monsters can kill the player", monstersKill)
    , ("combat: skeletons and ironbound lunge after anyone who steps back", lungesReach)
    , ("combat: a firebolt hurts what it hits", boltHurts)
    , ("combat: firebolts need a moment between casts", castsWait)
    , ("frostbind: holds a creature still and harmless, then lets it go", frostHolds)
    , ("frostbind: stops a blow, a wolf's flight and a gravecaller's rite", frostInterrupts)
    , ("frostbind: maces crack the ice, other weapons do not", frostBrittle)
    , ("blink: goes the way the player is moving, or forwards", blinkAims)
    , ("blink: gets clear of a blow and past monsters", blinkDodges)
    , ("blink: stops at walls and closed doors, and costs nothing without room", blinkStops)
    , ("blink: has its own cooldown, and leaves the readied spell alone", blinkApart)
    , ("blink: holding the key repeats it, and waits quietly when it cannot", blinkRepeats)
    , ("blink: teaches only while something is hunting the player", blinkTeaches)
    , ("casting: bolts teach only by hitting a living enemy", boltsTeach)
    , ("skills: bolts teach destruction, and every other spell mysticism", spellsTeach)
    , ("skills: mysticism sends blinks and sight further, and makes recall cheaper", mysticismHelps)
    , ("skills: each kind of weapon teaches and uses its own", weaponsTeach)
    , ("skills: a fight teaches a little, and much less to a master", growthSlows)
    , ("true sight: shows nearby living creatures, while it lasts", sightShows)
    , ("true sight: holds back magicka until cast again", sightHolds)
    , ("recall: goes back to a mark, whatever kind of place it is in", recallReturns)
    , ("recall: not with enemies about, nor to a crypt that is gone, nor into a door", recallLimits)
    , ("casting: spells take turns in the hand, each at its own cost", spellsSwitch)
    , ("blocking: a timed block costs nothing and staggers the attacker", timedBlockWorks)
    , ("blocking: a held block softens blows but tires, until it gives way", heldBlockWorks)
    , ("blocking: only from the front, and not in mid-swing", blockLimits)
    , ("blocking: tapping quickly never times a block", tappingFails)
    , ("blocking: a timed block sends fire back, a held one barely helps", fireBlocked)
    , ("swinging: clicks and drags make the right strokes", strokesWork)
    , ("swinging: a drag soon after another, in a new direction, is quicker", followsQuicken)
    , ("swinging: the next drag can be lined up once a swing has landed", followsQueue)
    , ("swinging: sideways hits everything in reach, other ways only the nearest", sweepsWork)
    , ("swinging: a thrust reaches further", thrustReaches)
    , ("wolves: a pack comes at night, away from the village", wolvesCome)
    , ("wolves: they lunge one at a time, and do bite", wolvesTakeTurns)
    , ("wolves: they leave at dawn and near the village", wolvesLeave)
    , ("routes: monsters pass a frozen one in any corridor, and round it in the open", routesPass)
    , ("routes: monsters come round corners and out of dead ends", routesTurn)
    , ("routes: a queue spreads out around the player", routesSpread)
    , ("routes: a circling wolf gets round a frozen one", routesCircle)
    , ("routes: a closed door or a full corridor still holds monsters", routesStop)
    , ("wraith: only silver and fire hurt it properly, and it drains magicka", wraithWorks)
    , ("mimic: waits as gold, springs when approached, and drops real gold", mimicWorks)
    , ("gravecaller: raises the dead while it lives, but never a job's quarry", callerWorks)
    , ("ironbound: drinks every spell, and hits harder for it, once", ironDrinks)
    , ("ironbound: a timed block opens its visor to spells, and ice holds it open", ironOpens)
    , ("ironbound: its runes light up when charged, and its fire shows when it reels", ironShown)
    , ("ironbound: maces dent it, and daggers barely scratch it", ironDents)
    , ("monsters: tougher crypts hold wraiths, ironbound and gravecallers, on free ground", monstersPlaced)
    , ("jobs: a bot can hunt down every kind of quarry", quarriesFall)
    , ("casting: bolts land under the crosshair at any range", boltAims)
    , ("casting: a bolt cannot pass a closed door", doorStopsBolt)
    , ("magicka: refills quickly in safety, slowly when hunted", magickaWorks)
    , ("casting: the hand appears, then goes away", castShows)
    , ("textures: shrunken copies match the original, keep its brightness and have no holes", copiesMatch)
    , ("potions: heal over time, and no faster for drinking more", potionsHeal)
    , ("saves: games saved by older versions still load", oldSaveLoads)
    , ("saves: a single weapon skill goes to the weapon in hand, and the level stays the same", splitSavesLoad)
    , ("saves: creatures and loot saved without heights are put on the ground", flatSavesLoad)
    , ("saves: crypts laid out by older versions are begun again", cryptsBegunAgain)
    , ("heights: nothing is picked up, hit, met or used from another storey", storeysKeepApart)
    , ("storeys: a walker can get from anywhere to anywhere, by the stairs", storeysWalked)
    , ("storeys: random play never enters rock or falls through a floor", and [ fuzzFrom upstairs n (standAt q start) | (n, q) <- zip [1 ..] (storeyPlaces ++ storeyPlaces) ])
    , ("storeys: monsters come from the storey above or below, however far the stairs are", storeysCrossed)
    , ("monsters: go round by another way when a door is shut", detoursTaken)
    , ("storeys: whoever walks off a gallery lands below, and walks on", ledgesDrop)
    , ("storeys: nobody gets wedged beside stairs, whichever side they keep to", stairsFree)
    , ("storeys: monsters take the stairs up and down, and never jump", storeysHunted)
    , ("storeys: nobody notices or harms those above or below them", storeysHide)
    , ("storeys: a gallery and the hall below it are in sight and range of each other", galleriesSee)
    , ("storeys: bolts stop at floors and doors, however long a frame lasts", floorsStopBolts)
    , ("storeys: torchlight does not come through floors", floorsStopLight)
    , ("saves: reading a shown game gives it back", all (\g -> readSave (show g) == Just g) (start : iced : questDone : map snd (take 2 jobRun)))
    , ("clock: keeps time at any frame rate, however long the game has lasted", clockKeepsTime)
    , ("leaving: is asked about first, and going back is as easy", leavingAsks)
    , ("charms: flame burns what steel cannot, but an ironbound drinks it", flameBurns)
    , ("charms: reaping gives a sweep its full force on everyone", reapingSweeps)
    , ("charms: a riposte doubles one blow after a timed block", riposteDoubles)
    , ("charms: each is spent only by what it does, and can be recharged by how much is gone", charmsSpend)
    , ("enchanters: only in towns and the city, and between them they sell everything", enchantersStock)
    , ("enchanters: enchant the weapon in hand, and sell each ring once", enchantersSell)
    , ("enchanters: walls and furniture hold walkers, who never get stuck", and [ blunders 3 d | (Enchanter, _, d) <- serviceDoors ])
    , ("rings: two at a time, and not changed with enemies about", ringsWorn)
    , ("rings: feather spares falls and plates, long step and bulwark do their work", ringsWork)
    , ("rings: last breath saves its wearer once, until a chapel relights it", lastBreathSaves)
    , ("saves: games from before enchantments still load, and charms are kept", charmsSaved)
    , ("services: resting takes gold, heals and advances to morning", restWorks)
    , ("services: resting until night wakes you at the next nightfall", nightRestWorks)
    , ("shop: gear can be bought once, and only with enough gold", shopWorks)
    , ("shop: every option fits its panel and has a number key", optionsFit)
    , ("gear: better weapons hit harder and better armour blocks more", gearHelps)
    , ("rendered creatures: every frame is there, whole and on the ground, at every size", framesWhole)
    , ("rendered creatures: fall when slain, and then lie still", slainFall)
    , ("lich: raises its staff before it throws fire", castingShown)
    , ("gravecaller: chants where it stands, and backs away from anyone close", callerShown)
    , ("wolves: are seen from the side they show, going the way they go", gaitShown)
    , ("weapons: skeletons fear maces, ghouls swords and wolves daggers", damageTypesMatter)
    , ("inventory: number keys switch weapons, in the menu and in play", weaponsSwitch)
    , ("inventory: bought weapons are kept, in order, and none is offered twice", packGrows)
    , ("inventory: a weapon cannot be swapped mid-swing", swingsCommit)
    , ("sound: every effect is audible, unclipped and free of clicks", null badWaves)
    , ("sound: game events make the right noises", null missingCues)
    , ("sound: sources pan, fade with distance and stay finite", placement)
    , ("sound: the mixer fades beds in and drops finished voices", mixerWorks)
    , ("music: every bar of every tune is full, and has a chord", null badScores)
    , ("music: pieces of a kin have the same bars and chords, and can change places", kinAgree)
    , ("music: nobody plays out of the key, in a fight or out of one", keyKept)
    , ("music: crypts are in tune with their hum", and [ s `elem` scaleOf (airFor (Below t)) | t <- [minBound .. maxBound], s <- [9, 4] ])
    , ("music: every instrument is in tune", null sour)
    , ("music: pieces are audible, unclipped and join up, and fights fit them", null badReels)
    , ("music: goes with the land, the hour, the crypt and the tavern", musicFits)
    , ("music: takes up a fight, but gives no wraith away", fightsHeard)
    , ("music: changes land only once well over the border, and lets a fight die down", conductorWorks)
    , ("music: kin change places in mid-bar, and others wait their turn", decksTurn)
    , ("quest: a bot can finish it (crypt seeds " ++ show questSeeds ++ ")", all (\s -> gQuest (playQuest s) == Rewarded) questSeeds)
    , ("doors: one can be opened from the doorway of another", doorsInARow)
    , ("doors: a shut one opens for someone right up against it", doorsAtNose)
    , ("jobs: a bot can take, finish and be paid for seven in a row", jobsPlay)
    , ("jobs: each offer has its own valid crypt, and sites and goals vary", jobsVary)
    , ("jobs: crypts get harder and richer with progress", jobsScale)
    , ("jobs: tavern menus offer, refuse, skip and abandon", jobMenus)
    , ("jobs: a relic is worth nothing once its job is given up", relicForsaken)
    , ("jobs: descriptions fit their panels", jobTextFits)
    , ("jobs: only the right gate opens", jobSites)
    , ("birds: are over every settlement by day, and gone by night", birdsByDay)
    , ("birds: fly clear of hills and roofs", birdsClear)
    , ("birds: never jump, even at dawn and dusk or after years", birdsGlide)
    , ("weather: it rains now and then, for a while, and never before the clouds are in", rainsSometimes)
    , ("weather: never changes all at once, even after years", weatherEases)
    , ("weather: a new game starts dry", null [ m | m <- [540 .. 720], weatherAt m /= Weather 0 0 ])
    , ("weather: rain is loud outdoors, faint indoors and never heard in crypts", rainHeard)
    , ("weather: showers fall as snow where it lies, without a sound, and as sleet just below", snowsUpHigh)
    , ("province: roads join every settlement, and names are not reused", provinceJoined)
    , ("province: roads are dry and clear of buildings", null badRoads)
    , ("province: every settlement has its crypts, on dry ground with clear gates", null badSites)
    , ("province: every crypt can be walked to from its settlement", null (concatMap cutOff towns))
    , ("province: doors, people and arrivals are in the open everywhere", null badTowns)
    , ("province: a walker can follow every road out of Harrowmere", all walksRoad [ r | r <- roads, rdFrom r == 0 ])
    , ("province: each settlement has its own people, and Harrowmere's come back", folkGather)
    , ("province: deep water stops walkers but not bolts or sight", waterStops)
    , ("jobs: every settlement offers work, at real crypts and in other places", jobsEverywhere)
    , ("jobs: pay is collected where the job was given, and nowhere else", payAtHome)
    , ("jobs: a delivery is paid on arrival, and opens no crypt", deliveriesPay)
    , ("jobs: one saved before the province still loads and pays", oldJobLoads)
    , ("interiors: every tavern, shop, chapel and enchanter can be entered, crossed to its keeper, and left", null badRooms)
    , ("interiors: nobody and nothing stands in a wall or furniture", null misplacedIndoors)
    , ("interiors: walls and furniture hold walkers, who never get stuck", all roomFuzz [1 .. 8])
    , ("interiors: taverns fill in the evening, and after resting until night", tavernsFill)
    , ("interiors: the weapon rack sells weapons", rackSells)
    , ("interiors: a game saved indoors loads", savedIndoors)
    , ("interiors: the compass leads to the innkeeper, and out again to other places", compassIndoors)
    , ("interiors: no setting out, wolves or wandering indoors", quietIndoors)
    , ("travel: every settlement and crypt errand can be reached by day", travelReaches)
    , ("travel: the direction keys can pick out every settlement", travelPicks)
    , ("travel: wolves waylay some travellers after dark, on open road", travelAmbush)
    , ("travel: not while hunted, nor from inside a crypt", travelRefuses)
    , ("travel: signposts name every road out, and text fits", signsRead && travelFits)
    , ("province: beasts keep away from every settlement", all townSafe towns)
    ]

seed :: Int
seed = 11

questSeeds :: [Int]
questSeeds = [11, 1, 2]

world :: World
world = buildWorld seed

-- | With a spell in the air and a monster in ice.
iced :: Game
iced = (facing LGhoul 3) { gShots = [Shot 1 2 3 4 5 6 shotLife False Frostbind 0 Crypt True], gMobs = M.map (map (\m -> m { mbState = Frozen 2.5 })) (gMobs (facing LGhoul 3)) }

start :: Game
start = (newGame world seed) { gScreen = Playing }

connected :: Plan -> Bool
connected p = M.size (reachable (plCells p) (plStart p)) == M.size (plCells p)

cryptsStack, cryptsVary, deepestCleared, compassLeadsOut, mapsByStorey :: Bool
cryptsStack = and
  [ S.fromList [ k | (_, _, k) <- M.keys cells ] == S.fromList [0 .. n - 1]
    && and [ cCeil c - cFloor c >= 2.4 | c <- M.elems cells ]
    && and [ cCeil c <= cFloor c' - 0.3 | ((x, z, k), c) <- M.toList cells, k' <- [k + 1 .. n - 1], Just c' <- [M.lookup (x, z, k') cells] ]
    -- Stairs meet the floor at both ends.
    && and [ cFloor lo == cFloor c && fmap cFloor (M.lookup (x + 3 * dx, z + 3 * dz, k + 1) cells) == Just (cFloor c + 3 * flightRise)
           | ((x, z, k), c) <- M.toList cells, Just (dx, dz) <- [cStairs c], Just lo <- [M.lookup (x - dx, z - dz, k) cells], cStairs lo == Nothing ]
    -- Stairs have the space over them to themselves.
    && and [ M.notMember (x, z, k + 1) cells | ((x, z, k), c) <- M.toList cells, cStairs c /= Nothing ]
  | s <- [1 .. 40], n <- [2 .. 4], let cells = plCells (plan s n) ]
cryptsVary = all (any (not . null)) [ map halls plans, map bridges plans ] && length (filter (not . null . crossings) plans) > 30
  where
    plans = [ plCells (plan s 2) | s <- [1 .. 40] ]
    tall c = cRoom c >= 0 && cCeil c - cFloor c > 5.5
    halls cells = [ n | (n, c) <- M.toList cells, tall c ]
    bridges cells = [ n | (n@(x, z, k), c) <- M.toList cells, cRoom c < 0, cStairs c == Nothing, let open q = maybe False tall (M.lookup q cells)
                        , (dx, dz) <- [(1, 0), (0, 1)], and [ open (x + i * dx, z + i * dz, k - 1) && M.notMember (x + i * dx, z + i * dz, k) cells | i <- [-1, 1] ] ]
    crossings cells = [ n | (n@(x, z, k), c) <- M.toList cells, k > 0, cRoom c < 0, Just c' <- [M.lookup (x, z, k - 1) cells], cRoom c' < 0 ]
deepestCleared = and [ fmap jbState (gJob g) == Just Fulfilled && gArea g == Wilds
                     | s <- [11, 12, 13], let j = (jobOnOffer afterStory) { jbSeed = s, jbTier = 9, jbGoal = Fetch }, let g0 = afterStory { gJob = Just j }, let w = worldFor world g0
                     , let g = delve w (inCrypt w g0 { gMobs = M.insert Crypt [] (gMobs g0), gItems = M.insert Crypt [ Item l x y z | (l, (x, y, z)) <- lvLoot (wCrypt w) ] (gItems g0) }) ]
compassLeadsOut = and
  [ out (20 :: Int) (a, cFloor c + (if cStairs c == Nothing then 0 else 0.6 * flightRise), b) | s <- [1 .. 10], tier <- [0, 5, 9], let spec = CryptSpec s tier Fetch (toEnum (s `mod` 6)), let lv = buildCrypt spec
  , let (gx, gz) = portalAt LeaveCrypt lv, let gate = (gx, lvFloor lv gx 1000 gz, gz), ((x, z, _), c) <- M.toList (plCells (cryptPlan spec)), let (a, b) = middle (x, z)
  -- Whoever follows it comes to stand where it pointed.
  , let out n q | lvLead lv q == gate = lvStorey lv q == lvStoreys lv - 1
                | otherwise = n > 0 && lvLead lv q /= q && out (n - 1) (lvLead lv q) ]
mapsByStorey = shown 0 == Automap 0 && shown 1 == Automap 0 && shown (-1) == Automap (-1) && press (-1) (press (-1) (press (-1) (open g))) == Automap (-1)
    && S.map (\(_, _, k) -> k) (gSeen g) == S.singleton 1 && S.map (\(_, _, k) -> k) (gSeen (step world 0.01 noInput below)) == S.fromList [0, 1]
  where
    g = step world 0.01 noInput (inCrypt world start { gMobs = M.empty })
    below = let (x, y, z) = nodePlace (plBoss (cryptPlan (wSpec world))) in g { gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z } }
    nodePlace n@(x, z, _) = let (a, b) = middle (x, z) in (a, maybe 0 cFloor (M.lookup n (plCells (cryptPlan (wSpec world)))), b)
    open h = gScreen (step world 0.01 noInput { inMap = True } h)
    press d scr = gScreen (step world 0.01 noInput { inPick = Just (0, d) } g { gScreen = scr })
    shown d = if d == 0 then open g else press d (open g)

bossDistance :: Plan -> Int
bossDistance p = M.findWithDefault 0 (plBoss p) (reachable (plCells p) (plStart p))

misplaced :: World -> [String]
misplaced w = concat
  [ [ show (lvArea lv) ++ " " ++ what | (what, (x, y, z)) <- points, lvSolid lv x y z || y /= lvFloor lv x y z ]
  | a <- [Wilds, Crypt, Indoors], let lv = level w a, let (origin, _) = lvStart lv
  , let points = ("start", origin) : [ (show l, q) | (l, q) <- lvSpawns lv ] ++ [ (show l, q) | (l, q) <- lvLoot lv ] ]

fuzz :: Int -> Bool
fuzz n = fuzzFrom world n (if even n then start else inCrypt world start)

fuzzFrom :: World -> Int -> Game -> Bool
fuzzFrom w n = go (1500 :: Int)
  where
    go 0 _ = True
    go k g = fine g && go (k - 1) (immortal (step w 0.04 (inputs k) g))
    fine g = let p = gPlayer g; lv = level w (gArea g)
             in not (lvSolid lv (plX p) (plY p + 1) (plZ p)) && plY p >= lvFloor lv (plX p) (plY p) (plZ p) - 0.7
    inputs k = let r i = hash n (k `div` 12) i in noInput
      { inForward = if r 1 < 0.8 then 1 else -1, inStrafe = r 2 * 2 - 1, inTurn = (r 3 - 0.5) * 0.2, inRun = r 4 < 0.5
      , inJump = r 5 < 0.2, inUse = hash n k 6 < 0.1, inCast = hash n k 7 < 0.05, inSpell = hash n k 9 < 0.02, inBlink = hash n k 10 < 0.05, inSwing = if r 8 < 0.3 then Just SwingLeft else Nothing, inGuard = r 9 < 0.3 }

-- | Every obstacle on the surface with its prop, found through the level.
obstacles :: [(Prop, Obstacle)]
obstacles = [ (p, o) | p <- lvPropsNear lv 256 256 250, o <- lvObstacles lv (pX p) (pZ p), obX o == pX p, obZ o == pZ p ]
  where lv = wWilds world

-- | The first few of each kind, among those on open and fairly level ground.
samples :: [(Prop, Obstacle)]
samples = concat [ take 5 [ q | q@(p, o) <- obstacles, pSprite p == s, open o ] | s <- [SOak, SPine, SBirch, SBoulder] ]
  where
    lv = wWilds world
    open o = and [ not (lvSolid lv x 0 z) && abs (groundOf lv x z - groundOf lv (obX o) (obZ o)) < 0.8 && length (lvObstacles lv x z) <= 1
                 | i <- [-3 .. 3], j <- [-3 .. 3], let x = obX o + i, let z = obZ o + j ]

-- | Stand at an offset from an obstacle, with nobody else about.
beside :: Obstacle -> Float -> Float -> Float -> Game
beside o dx dz yaw = start { gMobs = M.empty, gPlayer = (gPlayer start) { plX = x, plZ = z, plY = groundOf (wWilds world) x z, plYaw = yaw } }
  where x = obX o + dx; z = obZ o + dz

obstaclesBlock, obstaclesSlide, obstaclesFree, doorsClear, obstaclesStopBolts :: Bool
obstaclesBlock = and [ any ((== s) . pSprite . fst) obstacles | s <- [SOak, SPine, SBirch, SBoulder, SBarrel, STorch 0] ]
    && length samples == 20
    && null [ () | (p, _) <- obstacles, pSprite p == SBush ]
    && and [ all (outside o) (walk 60 (beside o (-2.5 * sin a) (-2.5 * cos a) a)) | (_, o) <- samples, a <- map (* 0.7) [0 .. 8] ]
    && and [ all (outside o) (walk 60 (beside o dx 0 (-pi / 2 * signum dx))) | (p, o) <- obstacles, pSprite p `elem` [SBarrel, STorch 0]
           , dx <- [-1.5, 1.5], not (lvSolid (wWilds world) (obX o + dx) 0 (obZ o)) ]
  where outside o g = near (obX o, obZ o) g >= obRadius o + 0.34
walk :: Int -> Game -> [Game]
walk n = take n . iterate (act world noInput { inForward = 1 })
-- Slightly off centre, a steady walk ends up on the far side.
obstaclesSlide = and [ plZ (gPlayer (last (walk 120 (beside o 0.1 (-2) 0)))) > obZ o + obRadius o | (_, o) <- samples ]
obstaclesFree = and [ near (obX o, obZ o) (last (walk 40 (beside o 0 0 a))) > obRadius o + 0.3 | (_, o) <- samples, a <- [0, 2, 4] ]
doorsClear = null [ () | (x, z, r) <- [ (ptX q, ptZ q, 1.5) | q <- lvPortals lv ] ++ [ (x, z, 0.35) | (_, (x, _, z)) <- lvSpawns lv ] ++ [ (x, z, 0.35) | (_, (x, _, z)) <- lvLoot lv ]
                       , (_, o) <- obstacles, (x - obX o) ^ (2 :: Int) + (z - obZ o) ^ (2 :: Int) < (r + obRadius o) ^ (2 :: Int) ]
  where lv = wWilds world
obstaclesStopBolts = and [ stopped o (atHeight (-0.4)) && not (stopped o (atHeight 0.4)) | (p, o) <- samples, pSprite p == SBoulder, let atHeight = (obTop o +) ]
  where
    -- Does a level bolt from three metres south vanish before it gets past?
    stopped o y = null [ () | g <- take 12 (iterate (step world 0.04 noInput) (beside o 0 (-5) pi) { gShots = [Shot (obX o) y (obZ o - 3) 0 0 13 shotLife False Firebolt 0 Wilds True] })
                       , s <- gShots g, shZ s > obZ o + 1.5 ]

-- | A creature standing somewhere with only one storey, given its health and
-- its clock, or on the highest one.
mobOn :: Level -> Look -> Float -> Float -> Float -> Float -> MobState -> Mob
mobOn lv l x z health anim = Mob l x (lvFloor lv x 1000 z) z health anim 0 False [] 0 nobody

immortal :: Game -> Game
immortal g = g { gPlayer = (gPlayer g) { plHealth = plMaxHealth (gPlayer g) } }

inCrypt :: World -> Game -> Game
inCrypt w g = g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plZ = z, plY = y, plYaw = yaw } }
  where ((x, y, z), yaw) = lvStart (wCrypt w)

-- | The first crypt room with a single monster in front of the player.
facing :: Look -> Float -> Game
facing l d = g { gMobs = M.insert Crypt [mobOn (wCrypt world) l (plX p) (plZ p + d) 9 0 Calm] (gMobs g) }
  where g = inCrypt world start; p = gPlayer g

swordKills, monstersKill, boltHurts, castsWait, boltAims, doorStopsBolt, magickaWorks, castShows, oldSaveLoads, flatSavesLoad, cryptsBegunAgain, storeysKeepApart, shopWorks, optionsFit, gearHelps, damageTypesMatter, weaponsSwitch, packGrows, swingsCommit, restWorks, nightRestWorks :: Bool
swordKills = any ((== [Dead]) . map mbState . cryptMobs) (take 600 (iterate (immortal . step world 0.05 noInput { inSwing = Just SwingDown }) (facing LRat 1.5)))
monstersKill = any ((== Slain) . gScreen) (take 2000 (iterate (step world 0.05 noInput) (facing LGhoul 2)))
boltHurts = any (any ((< 9) . mbHealth) . cryptMobs) (take 40 (iterate (step world 0.05 noInput) (step world 0.05 noInput { inCast = True } (facing LSkeleton 3))))
-- | How far off a monster is as its blow lands, if the player does something
-- a fifth of a second after it begins to draw back.
lungesReach :: Bool
lungesReach = and [ away l stay < 1.9 && away l stay > 0.9 | l <- foes ]
    -- A step back is enough for a ghoul, but not for those that lunge.
    && away LGhoul back > 2.4 && away LSkeleton back < 2.4 && away LIronbound back < 2.4
    -- There is time to run from an ironbound.
    && away LIronbound back { inRun = True } > 2.4
    -- It comes to the same at any frame rate.
    && and [ abs (awayAt 0.01 l back - awayAt 0.04 l back) < 0.35 | l <- foes ]
  where
    foes = [LSkeleton, LGhoul, LIronbound]
    stay = noInput; back = noInput { inForward = -1 }
    away = awayAt 0.02
    awayAt dt l inp = far (until landed (act' dt inp) (iterate (act' dt noInput) (begun l) !! round (0.2 / dt)))
    act' dt = step world dt
    landed g = or [ True | m <- cryptMobs g, Striking _ <- [mbState m] ]
    far g = minimum (100 : [ distance (mobAt m) g | m <- cryptMobs g ])
    -- With its back to the way in, so that there is room behind the player.
    begun l = let g = facing l 0; p = gPlayer g in g { gPlayer = p { plZ = plZ p + 1.6, plYaw = pi, plHealth = 900, plMaxHealth = 900 }, gMobs = M.map (map (\m -> m { mbState = Winding (crWindUp (creature l)) })) (gMobs g) }

-- Asking for a spell at every step casts one, then nothing until the cooldown ends.
castsWait = map spent [1, early, late] == [1, 1, 2]
  where
    spent n = length [ () | g <- take n (drop 1 (iterate (step world 0.05 noInput { inCast = True }) start)), gCast g == Just 0 ]
    early = floor (castCooldown / 0.05) - 1
    late = ceiling (castCooldown / 0.05) + 3

-- | With Frostbind in hand.
frosty :: Game -> Game
frosty g = g { gPlayer = (gPlayer g) { plSpell = Frostbind } }

frozen :: Mob -> Bool
frozen m = case mbState m of Frozen _ -> True; _ -> False

-- | Blink while pressing towards some direction.
blink :: Float -> Float -> Game -> Game
blink f s = step world 0.01 noInput { inBlink = True, inForward = f, inStrafe = s }

blinkAims, blinkDodges, blinkStops, blinkApart, blinkRepeats, blinkTeaches, boltsTeach :: Bool
blinkAims = and
  [ abs (plX p - plX p0 - 6 * sin a) < 0.15 && abs (plZ p - plZ p0 - 6 * cos a) < 0.15 && plYaw p == plYaw p0 && abs (plY p - groundOf (wWilds world) (plX p) (plZ p)) < 0.1
  | yaw <- [0, 1.2, -2.5], (f, s, turn) <- [(0, 0, 0), (1, 0, 0), (-1, 0, pi), (0, 1, pi / 2), (0, -1, -(pi / 2)), (1, 1, pi / 4), (-1, -1, -(3 * pi / 4))]
  , let g = (onRoad 9 []) { gPlayer = (gPlayer (onRoad 9 [])) { plYaw = yaw } }, let p0 = gPlayer g, let p = gPlayer (blink f s g), let a = yaw + turn ]
-- Backwards out of reach, or straight past the attacker.
blinkDodges = any harmed [ struck k | k <- rolls ] && not (any harmed [ blink (-1) 0 (struck k) | k <- rolls ]) && all past [ blink 1 0 (struck k) | k <- rolls ]
  where
    rolls = [0 .. 9]
    struck k = let g = struckIn 0.1 False start { gRolls = k } in g { gPlayer = (gPlayer g) { plZ = plZ (gPlayer g) + 1.5 }, gMobs = M.map (map (\m -> m { mbZ = mbZ m + 1.5 })) (gMobs g) }
    harmed g = any ((> 0) . gHurt) (waiting 6 g)
    past g = and [ plZ (gPlayer g) > mbZ m + 1 | m <- cryptMobs g ]
blinkStops = through 1 && not (through 0)
    && gBlink stuck == 0 && plMagicka (gPlayer stuck) == plMagicka (gPlayer start)
  where
    (atDoor, across) = case foldr (:) [] (lvDoors (wCrypt world)) of
      (d : _) -> let (ox, oz) = if dSpansX d then (0, 1) else (1, 0)
                 in ( \open gap -> start { gArea = Crypt, gMobs = M.empty, gDoors = M.fromList [(0, DoorState open (open > 0.5))]
                                       , gPlayer = (gPlayer start) { plX = dX d - ox * gap, plZ = dZ d - oz * gap, plY = dY d, plYaw = atan2 ox oz } }
                    , \g -> (plX (gPlayer g) - dX d) * ox + (plZ (gPlayer g) - dZ d) * oz )
      [] -> (\_ _ -> start, const 0)
    through open = across (blink 1 0 (atDoor open 2)) > 0.5
    stuck = blink 1 0 (atDoor 0 0.7)
-- Right after a spell and the other way about, but not twice in a second.
blinkApart = moved (cast road) && length (gShots (cast (blink 1 0 road))) == 1 && plSpell (gPlayer (blink 1 0 road)) == Firebolt
    && not (moved (rest 10 (blink 1 0 road))) && moved (rest 21 (blink 1 0 road))
    && not (moved road { gPlayer = (gPlayer road) { plMagicka = 7 } })
  where
    road = onRoad 9 []
    cast = step world 0.01 noInput { inCast = True }
    rest n g = iterate (step world 0.05 noInput) g !! n
    moved g = near (plX (gPlayer g), plZ (gPlayer g)) (blink 1 0 g) > 5

blinkRepeats = blinks road == 4 && far (last road) > 24
    -- Nothing in reserve: silent while held, but a press is answered.
    && blinks dry == 0 && all (null . gLog) dry && length (gLog (step world 0.01 pressing (poor calm))) == 1
    -- It starts again by itself once there is enough.
    && blinks (hold 40 (calm { gPlayer = (gPlayer calm) { plMagicka = 6 } })) >= 1
  where
    calm = (onRoad 9 []) { gLog = [] }
    down = noInput { inBlinkHeld = True, inForward = 1 }
    pressing = down { inBlink = True }
    hold n = take (n + 1) . iterate (step world 0.05 down)
    -- Just over three seconds, from the first blink to the fourth.
    road = hold 64 calm
    dry = hold 40 (poor calm)
    poor g = g { gPlayer = (gPlayer g) { plMagicka = 0 }, gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LGhoul (plX (gPlayer g)) (plZ (gPlayer g) - 9) 20 0 (Frozen 99)])] }
    blinks gs = length [ () | (a, b) <- zip gs (drop 1 gs), gBlink b > gBlink a ]
    far = near (plX (gPlayer calm), plZ (gPlayer calm))

blinkTeaches = learnt [] == 0 && learnt [(LGhoul, 0, -9, Dead)] == 0 && learnt [(LGhoul, 0, -9, Hunting)] > 0
  where learnt ms = let g = onRoad 9 ms; g' = blink 1 0 g in if gBlink g' > 0 then plMysticism (gPlayer g') - plMysticism (gPlayer g) else -1

spellsTeach, mysticismHelps, weaponsTeach, splitSavesLoad :: Bool
mysticismHelps = and
  [ abs (near (256, 345) (blink 1 0 (skilled (onRoad 9 []))) - far) < 0.15
    && [ d | d <- [29, 31, 44, 46, 59, 61], let h = seeing d, any (revealed h) (cryptMobs h) ] == [ d | d <- [29, 31, 44, 46, 59, 61], d < sight' ]
    && abs (40 - plMagicka (gPlayer (marking calm)) - cost) < 0.01
    -- Just enough magicka will do, and any less will not.
    && [ gMark (step world 0.01 noInput { inCast = True } (holding (cost + e))) /= Nothing | e <- [-0.5, 0.5] ] == [False, True]
    -- However far a blink goes, a shut door still stops it.
    && plMagicka (gPlayer (blink 1 0 shut)) == plMagicka (gPlayer shut)
  | (skill, far, sight', cost) <- [(28, 6, 30, 20), (64, 7.5, 45, 15), (100, 9, 60, 10)]
  , let skilled g = g { gPlayer = (gPlayer g) { plMysticism = skill } }, let calm = skilled start { gMobs = M.empty }
  , let holding m = calm { gMobs = hunter, gPlayer = (gPlayer calm) { plSpell = Recall, plMagicka = m } }
  , let seeing d = let g = facing LGhoul d in skilled g { gPlayer = (gPlayer g) { plSight = True } }
  , let shut = skilled (shutIn 0.7) ]
  where
    -- Keeps the magicka from trickling back quickly.
    hunter = let p = gPlayer start in M.fromList [(Wilds, [mobOn (wWilds world) LGhoul (plX p) (plZ p + 9) 20 0 (Frozen 99)])]
    -- In the crypt, facing its first door from so far away.
    shutIn gap = case foldr (:) [] (lvDoors (wCrypt world)) of
      d : _ -> let (ox, oz) = if dSpansX d then (0, 1) else (1, 0)
               in start { gArea = Crypt, gMobs = M.empty, gDoors = M.fromList [(0, DoorState 0 False)], gPlayer = (gPlayer start) { plX = dX d - ox * gap, plZ = dZ d - oz * gap, plY = dY d, plYaw = atan2 ox oz } }
      [] -> start
spellsTeach = [ improved (cast s) | s <- [Firebolt, Frostbind, TrueSight, Recall] ] == [["Destruction"], ["Destruction"], ["Mysticism"], ["Mysticism"]]
    && improved (blink 1 0 (onRoad 9 [(LGhoul, 0, -9, Hunting)])) == ["Mysticism"]
  where cast s = let g = facing LGhoul 3 in iterate (step world 0.05 noInput) (step world 0.01 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = s } }) !! 10

weaponsTeach = and
  [ improved (swung w id) == [fst (skills !! k)]
    -- Mastery of it makes every blow harder, and mastery of the others does nothing.
    && harm (swung w (master k)) > harm (swung w id)
    && and [ harm (swung w (master j)) == harm (swung w id) | j <- [0 .. 2], j /= k ]
  | (k, w) <- [(0, SteelSword), (1, IronMace), (2, SilverDagger)] ]
  where
    master k p = case k :: Int of 0 -> p { plSlashing = 100 }; 1 -> p { plBludgeoning = 100 }; _ -> p { plStabbing = 100 }
    swung w f = let g = facing LGhoul 1.5 in last (swinging 200 g { gPlayer = f (gPlayer g) { plWeapon = w }, gMobs = M.map (map (\m -> m { mbHealth = 500, mbState = Striking 999 })) (gMobs g) })
    harm g = sum [ 500 - mbHealth m | m <- cryptMobs g ]

-- | Ten seconds of swinging at something, for a beginner and for others.
growthSlows :: Bool
growthSlows = gain 32 > 0.2 && gain 32 < 2 && gain 32 > 2.5 * gain 75 && gain 75 > 0 && gain 100 == 0
  where
    gain s = plSlashing (gPlayer (last (swinging 200 (target s)))) - s
    target s = let g = facing LGhoul 1.5 in g { gPlayer = (gPlayer g) { plSlashing = s }, gMobs = M.map (map (\m -> m { mbHealth = 5000, mbState = Striking 999 })) (gMobs g) }

-- | Which skills are higher than everyone starts with.
improved :: Game -> [String]
improved g = [ name | (name, skill) <- skills, skill (gPlayer g) > skill (gPlayer start) ]

skills :: [(String, Player -> Float)]
skills = [("Slashing", plSlashing), ("Bludgeoning", plBludgeoning), ("Stabbing", plStabbing), ("Athletics", plAthletics), ("Destruction", plDestruction), ("Mysticism", plMysticism)]

splitSavesLoad = and
  [ fmap (\g -> (map (($ gPlayer g) . snd) skills, charLevel (gPlayer g))) (readSave old) == Just (now, 6)
  | (w, now) <- [(SteelSword, [65.5, 32, 32, 31, 47.5, 28]), (SilverMace, [32, 65.5, 32, 31, 47.5, 28]), (IronDagger, [32, 32, 65.5, 31, 47.5, 28])]
  , let old = oneSkill (show start { gPlayer = (gPlayer start) { plWeapon = w, plSlashing = 65.5, plAthletics = 31, plDestruction = 47.5 } }) ]

-- | As a game was saved when one skill served for every weapon, and another
-- for every spell.
oneSkill :: String -> String
oneSkill t | Just r <- after "plSlashing = " = "plBlade = " ++ oneSkill r
           | or [ take (length f) t == f | f <- ["plBludgeoning = ", "plStabbing = ", "plMysticism = "] ] = oneSkill (drop 2 (dropWhile (/= ',') t))
           | c : r <- t = c : oneSkill r
           | otherwise = []
  where after f = if take (length f) t == f then Just (drop (length f) t) else Nothing

boltsTeach = and
  [ taught s [] == [0] && taught s [(LGhoul, 0, 5, Dead)] == [0] && taught s [(LGhoul, 6, 5, Striking 99)] == [0]
    -- Nothing at the moment of casting, and then all at once.
    && (case taught s [(l, 0, 5, Striking 99)] of [a, b] -> a == 0 && b > 0; _ -> False)
  | s <- [Firebolt, Frostbind], l <- [LGhoul, LIronbound] ]
  where
    -- Every amount learnt by some moment of a bolt's flight.
    taught s ms = let g = onRoad 9 ms; g0 = g { gPlayer = (gPlayer g) { plSpell = s } }
                      flight = take 90 (iterate (step world 0.05 noInput) (step world 0.01 noInput { inCast = True } g0))
                  in if gCast (head' flight) == Just 0 then S.toList (S.fromList [ plDestruction (gPlayer h) - plDestruction (gPlayer g) | h <- flight ]) else []
    head' xs = case xs of (h : _) -> h; [] -> start

-- | Cast Recall with plenty of magicka, which sets a mark or opens its menu.
marking :: Game -> Game
marking g = step world 0.01 noInput { inCast = True } g { gCast = Nothing, gPlayer = (gPlayer g) { plSpell = Recall, plMagicka = 40 } }

recallReturns, recallLimits :: Bool
recallReturns = and
  [ gArea back == gArea g && near (plX p, plZ p) back < 0.01 && abs (plY (gPlayer back) - plY p) < 0.01 && plYaw (gPlayer back) == plYaw p
    && plMagicka (gPlayer back) < 21 && gScreen back == Playing && gMark back == gMark marked && readSave (show back) == Just back
    -- A tavern's people are there to meet, and the game goes on.
    && (gArea g /= Indoors || length (mobsOf LInnkeeper back) == 1)
    && near (plX p, plZ p) (iterate (step world 0.05 noInput) back !! 20) < 0.1
  | g <- places, let p = gPlayer g, let marked = marking g
  , from <- places, let back = choose "Return to" (marking (from { gMark = gMark marked })) ]
    && length [ () | g <- places, Just _ <- [gMark (marking g)] ] == length places
    -- The first cast only marks; the menu can move it.
    && gScreen (marking (places !! 0)) == Playing && fmap mkArea (gMark moved) == Just Crypt && plMagicka (gPlayer moved) < 21
    && and [ textWidth ("1. " ++ fst opt) <= 232 | n <- names, opt <- choices MarkMenu start { gMark = Just (Mark Wilds 0 0 0 0 n) } ]
  where
    places = [ start { gMobs = M.empty }, enterRoom (tavernIn (townAt 3)) start { gMobs = M.empty }, (inCrypt world start) { gMobs = M.empty } ]
    moved = choose "Move your mark" (marking (places !! 2) { gMark = gMark (marking (places !! 0)), gScreen = Playing })
    names = concat [ [tnName t, "The wilds near " ++ tnName t, tnTavern t, tnStore t, tnTemple t] | t <- towns ] ++ map stName sites
recallLimits = stays hunted && plMagicka (gPlayer (tried hunted)) == 40 && plMagicka (gPlayer (step world 0.01 noInput { inCast = True } poor)) < 20 && gMark poor == Nothing
    && gMark (step world 0.01 noInput { inCast = True } poor) == Nothing
    -- Taking a job closes the old crypt, but no other mark is lost.
    && gMark (takeWork (marking crypt)) == Nothing && gMark (takeWork (marking calm)) == gMark (marking calm)
    && doorway
  where
    calm = start { gMobs = M.empty }
    crypt = (inCrypt world start) { gMobs = M.empty }
    hunted = let g = facing LGhoul 5 in g { gMark = gMark (marking calm), gMobs = M.map (map (\m -> m { mbState = Hunting })) (gMobs g) }
    tried g = choose "Return to" (marking g)
    stays g = gArea (tried g) == gArea g
    poor = hunted { gMark = Nothing, gPlayer = (gPlayer hunted) { plSpell = Recall, plMagicka = 19 } }
    takeWork g = choose "Take the job" (choose "Ask about work" (enterRoom (tavernIn home) g { gQuest = Rewarded }) { gScreen = Talk "" "" (Just Tavern) })
    -- Marked in an open doorway, which is shut by the time of the recall.
    doorway = case foldr (:) [] (lvDoors (wCrypt world)) of
      (d : _) -> let at = crypt { gDoors = M.fromList [(0, DoorState 1 True)], gPlayer = (gPlayer crypt) { plX = dX d, plZ = dZ d, plY = dY d } }
                     back = tried crypt { gMark = gMark (marking at), gDoors = M.fromList [(0, DoorState 0 False)] }
                 in near (dX d, dZ d) back < 0.01 && not (blockedAt world back (dX d) (dY d) (dZ d)) && near (dX d, dZ d) (last (walk 20 back)) > 1
      [] -> False

-- | Cast True Sight, or end it, and wait out the cooldown.
sight :: Game -> Game
sight g = iterate (step world 0.05 noInput) (step world 0.01 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = TrueSight } }) !! 30

sightShows, sightHolds :: Bool
sightShows = seen g == [] && seen (sight g) == [LMimic, LGhoul] && seen (sight (sight g)) == []
    -- Looking does not wake a mimic.
    && map mbState (mobsOf LMimic (sight g)) == [Calm]
  where
    seen h = [ mbLook m | m <- cryptMobs h, revealed h m ]
    g = let g0 = inCrypt world start; p = gPlayer g0
            mob l d st = mobOn (wCrypt world) l (plX p) (plZ p + d) 20 0 st
        in g0 { gMobs = M.insert Crypt [mob LMimic 5 Calm, mob LGhoul 29 (Frozen 99), mob LRat 31 Calm, mob LSkeleton 3 Dead] (gMobs g0) }
sightHolds = near' 25 (magicka on) && near' 25 (magicka (rested on)) && near' 40 (magicka (rested off)) && not (plSight (gPlayer off))
    && not (plSight (gPlayer (sight (drained 5 start)))) && not (plSight (gPlayer (sight (drained 0 on))))
    && fmap (plSight . gPlayer) (readSave (show on)) == Just True
  where
    near' a b = abs (a - b) < (0.01 :: Float)
    calm = start { gMobs = M.empty }
    on = sight calm
    off = sight on
    magicka = plMagicka . gPlayer
    rested g = iterate (step world 0.05 noInput) g !! 300
    -- Something hunting the player keeps the magicka from coming straight back.
    drained x g = g { gPlayer = (gPlayer g) { plMagicka = x }, gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LGhoul (plX (gPlayer g)) (plZ (gPlayer g) + 9) 20 0 (Frozen 99)])] }

frostHolds, frostInterrupts, frostBrittle, spellsSwitch :: Bool
-- A ghoul walks up, is caught, stands still unhurt, and then comes on.
frostHolds = length held > 50 && length held < 90 && same (map (\m -> (mbX m, mbZ m, mbAnim m, mbHealth m)) held)
    && any ((== Hunting) . mbState) thawed && any ((> 0) . gHurt) after'
    && all ((== 0) . gHurt) (takeWhile (any frozen . cryptMobs) (dropWhile (not . any frozen . cryptMobs) gs))
  where
    gs = waiting 400 (step world 0.05 noInput { inCast = True } (frosty (facing LGhoul 3)))
    held = filter frozen (concatMap cryptMobs gs)
    after' = dropWhile (any frozen . cryptMobs) (dropWhile (not . any frozen . cryptMobs) gs)
    thawed = concatMap cryptMobs (take 2 after')
    same xs = and (zipWith (==) xs (drop 1 xs))
frostInterrupts = harmless (struckIn 0.3 False start) && not (harmed (chilled (struckIn 0.1 False start)))
    && still (chilled (onRoad 9 [(LWolf, 0, 4, Hunting)]))
    && raises rite && not (raises (chilled rite))
  where
    -- Cast in time at a ghoul drawing back.
    harmless g = not (harmed (step world 0.05 noInput { inCast = True } (frosty g))) && harmed g
    harmed g = any ((> 0) . gHurt) (waiting 30 g)
    chilled g = g { gMobs = M.map (map (\m -> if mbState m == Dead then m else m { mbState = Frozen 3 })) (gMobs g) }
    raises g = any ((> 1) . length . filter ((/= Dead) . mbState) . cryptMobs) (take 60 (iterate (step world 0.05 noInput) g))
    still g = let at h = [ (mbX m, mbZ m) | m <- mobsOf LWolf h ] in at (waiting 40 g !! 39) == at g
    rite = let g = facing LCaller 3; p = gPlayer g
           in g { gMobs = M.insert Crypt [mobOn (wCrypt world) LCaller (plX p) (plZ p + 2.5) 30 5.9 Hunting, mobOn (wCrypt world) LSkeleton (plX p + 0.8) (plZ p + 1.2) 0 0 Dead] (gMobs g) }
frostBrittle = and [ near' 1.5 (dealt w True / dealt w False) | w <- [IronMace, SteelMace, SilverMace] ]
    && and [ near' 1 (dealt w True / dealt w False) | w <- [IronSword, SilverDagger] ]
  where
    near' a b = abs (a - b) < 0.01
    dealt :: Weapon -> Bool -> Float
    dealt w cold = let g = armed w (facing LSkeleton 1.5)
                       g' = g { gMobs = M.map (map (\m -> m { mbHealth = 5000, mbState = if cold then Frozen 999 else Striking 999 })) (gMobs g) }
                   in sum [ 5000 - mbHealth m | m <- cryptMobs (last (swinging 200 g')) ]
spellsSwitch = map (plSpell . gPlayer) (take 5 (iterate turn start)) == [Firebolt, Frostbind, TrueSight, Recall, Firebolt]
    && spent start == 8 && spent once == 12 && map shSpell (gShots (cast once)) == [Frostbind]
    && null (gShots (cast (poor once))) && length (gShots (cast (poor start))) == 1
  where
    turn = step world 0.01 noInput { inSpell = True }
    once = turn start
    cast = step world 0.01 noInput { inCast = True }
    spent g = round (plMagicka (gPlayer g) - plMagicka (gPlayer (cast g))) :: Int
    poor g = g { gPlayer = (gPlayer g) { plMagicka = 10 }, gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LGhoul 256 262 9 0 Hunting])] }

-- | A ghoul about to land a blow, with the player's back to it or not.
struckIn :: Float -> Bool -> Game -> Game
struckIn t behind g0 = g { gMobs = M.insert Crypt [ m { mbHealth = 500, mbState = Winding t } | m <- cryptMobs g ] (gMobs g), gPlayer = (gPlayer g) { plYaw = if behind then pi else 0 } }
  where g = (facing LGhoul 1.5) { gRolls = gRolls g0 }

-- | What happens when a blow lands some time after the guard goes up, for
-- several rolls of the dice: health lost, fatigue lost, and the attacker.
blows :: Weapon -> Float -> Bool -> [(Float, Float, MobState)]
blows w t behind =
  [ (plHealth p0 - plHealth p, plFatigue p0 - plFatigue p, mbState m)
  | k <- [0 .. 39]
  , let g = armed w (struckIn t behind start { gRolls = k }); p0 = (gPlayer g) { plFatigue = 50 }
  , let end = iterate (step world 0.01 noInput { inGuard = True }) g { gPlayer = p0 } !! (round (t * 100) + 3), let p = gPlayer end
  , m <- cryptMobs end ]

timedBlockWorks, heldBlockWorks, blockLimits, tappingFails, fireBlocked, strokesWork :: Bool
timedBlockWorks = and [ all perfect (blows w t False) | (w, t) <- [(IronSword, 0.1), (IronMace, 0.1), (IronDagger, 0.1), (IronDagger, 0.18)] ]
    && not (any perfect (blows IronSword 0.18 False)) && not (any perfect (blows IronDagger 0.25 False))
  where perfect (hurt, tired, st) = hurt == 0 && tired <= 0 && (case st of Reeling _ -> True; _ -> False)

heldBlockWorks = total IronMace < total IronSword && total IronSword < total IronDagger && total IronDagger < unblocked
    && total IronSword > 0.4 * unblocked && total IronSword < 0.6 * unblocked
    && all (\(hurt, tired, _) -> (hurt > 0) == (tired > 0)) (blows IronSword 0.4 False)
    -- With no fatigue left the whole blow lands.
    && exhausted == unguarded && unguarded > 0
  where
    total w = sum [ h | (h, _, _) <- blows w 0.4 False ]
    unblocked = sum [ h | (h, _, _) <- blows IronSword 0.4 True ]
    lost guard fatigue = sum [ 50 - plHealth (gPlayer (iterate (step world 0.01 noInput { inGuard = guard }) g !! 43))
                             | k <- [0 .. 39], let g0 = struckIn 0.4 False start { gRolls = k }, let g = g0 { gPlayer = (gPlayer g0) { plFatigue = fatigue } } ]
    exhausted = lost True 0
    unguarded = lost False 0

blockLimits = all (\(_, _, st) -> case st of Reeling _ -> False; _ -> True) (blows IronSword 0.1 True) && any (\(h, _, _) -> h > 0) (blows IronSword 0.1 True)
    && gdUp (gGuard swung) == Nothing && gdUp (gGuard after') /= Nothing && gdRest (gGuard after') > 0
  where
    up = step world 0.01 noInput { inGuard = True } start
    swung = step world 0.01 noInput { inGuard = True, inSwing = Just SwingUp } up
    after' = iterate (step world 0.01 noInput { inGuard = True }) swung !! 60

-- After the first tap, which is as good as any other, whatever the rhythm.
tappingFails = and [ null [ () | g <- drop 60 (tapping n), Reeling _ <- map mbState (cryptMobs g) ] | n <- [2 .. 8 :: Int] ]
  where
    tapping n = scanl (\g k -> immortal (step world 0.02 noInput { inGuard = k `div` n `mod` 2 == 0 } g)) calm [0 .. 1500 :: Int]
    calm = let g = facing LGhoul 7 in g { gMobs = M.map (map (\m -> m { mbHealth = 500 })) (gMobs g) }

fireBlocked = hurtBy 0.1 == 0 && hurtBy 0.4 > 0.7 * hurtBy 0 && hurtBy 0.4 < hurtBy 0
    && any (any shMine . gShots) (burnt 0.1) && any (any ((< 500) . mbHealth) . cryptMobs) (burnt 0.1)
  where
    hurtBy :: Float -> Float
    hurtBy t = 50 - minimum (map (plHealth . gPlayer) (burnt t))
    burnt :: Float -> [Game]
    -- A bolt that arrives some time after the guard goes up; 0 for no guard.
    burnt t = drop 1 (scanl (\g k -> step world 0.01 noInput { inGuard = t > 0 && fromIntegral k * 0.01 >= 0.5 - t } g) fired [0 .. 160 :: Int])
    fired = let g = facing LLich 6; p = gPlayer g
            in g { gMobs = M.map (map (\m -> m { mbHealth = 500, mbState = Striking 99 })) (gMobs g)
                 , gShots = [Shot (plX p) (plY p + 1.3) (plZ p + 0.6 + 8 * 0.505) 0 0 (-8) shotLife False Firebolt 0 Crypt False] }

strokesWork = run False [(True, False, True, 0, 0), (False, False, True, 5, 0), (False, True, False, 0, 0)] == [(SwingUp, False)]
    && run False [(True, True, False, 0, 0)] == [(SwingUp, False)]
    && [ run False [(True, False, True, 0, 0), (False, False, True, x / 2, y / 2), (False, False, True, x / 2, y / 2), (False, True, False, 0, 0)] | (x, y) <- [(60, 9), (-60, 9), (9, 60), (9, -60)] ]
       == [ [(d, True)] | d <- [SwingRight, SwingLeft, SwingDown, SwingUp] ]
    -- Moving the mouse with the button up, or early in a swing, does nothing.
    && run False [(False, False, False, 90, 0)] == [] && run True [(True, False, True, 0, 0), (False, False, True, 90, 0)] == []
    && steering noDrag && not (steering (fst (strokes 0.2 SwingUp False (False, False, True) (0, 0) (fst (strokes 0.2 SwingUp False (True, False, True) (0, 0) noDrag)))))
  where
    run mid evs = go noDrag evs
      where
        go _ [] = []
        go d ((p, r, h, x, y) : es) = let (d', s) = strokes 0.02 SwingUp mid (p, r, h) (x, y) d in maybe id (:) s (go d' es)

-- | A step in which the player drags in some direction, or clicks and happens
-- to swing that way.
dragging, clicking :: SwingDir -> Input
dragging d = noInput { inSwing = Just d, inAimed = True }
clicking d = noInput { inSwing = Just d }

followsQuicken, followsQueue, sweepsWork, thrustReaches :: Bool
followsQuicken = and [ near' (followPace * swingTime w) (second w 0.1 (dragging SwingDown) (dragging d)) | w <- [IronSword, IronMace, IronDagger], d <- [SwingUp, SwingLeft, SwingRight] ]
    && and [ near' (swingTime IronSword) (second IronSword pause a b)
           | (pause, a, b) <- [ (0.1, dragging SwingDown, dragging SwingDown), (0.1, dragging SwingDown, clicking SwingUp), (0.1, clicking SwingDown, dragging SwingUp)
                              , (followWindow + 0.05, dragging SwingDown, dragging SwingUp) ] ]
  where
    near' a b = abs (a - b) < 0.025
    -- Seconds the second of two swings takes, after a pause between them.
    second :: Weapon -> Float -> Input -> Input -> Float
    second w pause a b = lasting (step world 0.01 b (iterate still (ended (step world 0.01 a (armed w start))) !! round (pause / 0.01)))
    lasting g = 0.01 * fromIntegral (length (takeWhile ((/= Nothing) . gSwing) (iterate still g)))
    ended = until ((== Nothing) . gSwing) still
    still = step world 0.01 noInput

followsQueue = directions (dragging SwingLeft) 30 == [SwingDown, SwingLeft]
    -- Not before it lands, nor the same way again, nor by a click.
    && directions (dragging SwingLeft) 10 == [SwingDown] && directions (dragging SwingDown) 30 == [SwingDown] && directions (clicking SwingLeft) 30 == [SwingDown]
    -- Blocking calls it off.
    && take 1 (dirs (states (dragging SwingLeft) 30 noInput { inGuard = True })) == [SwingDown] && length (dirs (states (dragging SwingLeft) 30 noInput { inGuard = True })) == 1
    -- Each is heard, though there is no gap between them.
    && length [ () | gs <- [states (dragging SwingLeft) 30 noInput], (a, b) <- zip gs (drop 1 gs), c <- cuesBetween world a b, cuSound c == Swing ] == 2
  where
    directions i n = dirs (states i n noInput)
    -- Some input a number of steps into a swing down, and another ever after.
    states i n rest = scanl (flip (step world 0.01)) start (dragging SwingDown : replicate n noInput ++ [i] ++ replicate 100 rest)
    dirs gs = [ d | (d, _) : _ <- runs [ sw | Just sw <- map gSwing gs ] ]
    runs [] = []
    runs (x : xs) = let (a, b) = span ((== fst x) . fst) xs in (x : a) : runs b

-- | How much one swing costs each of some creatures at offsets from the
-- player, on average over many rolls of the dice.
swingCosts :: SwingDir -> [(Float, Float)] -> [Float]
swingCosts d spots = swingCostsAt 0 d spots

-- | The same for creatures some way above or below the player.
swingCostsAt :: Float -> SwingDir -> [(Float, Float)] -> [Float]
swingCostsAt up d spots = [ sum xs / 100 | i <- [0 .. length spots - 1], let xs = map (!! i) results ]
  where
    results = [ map ((500 -) . mbHealth) (cryptMobs (iterate (step world 0.05 noInput) (step world 0.05 (dragging d) g { gRolls = k }) !! 12)) | k <- [0 .. 99] ]
    g = let h = facing LRat 1; p = gPlayer h
        in h { gMobs = M.insert Crypt [ Mob LRat (plX p + x) (plY p + up) (plZ p + z) 500 0 0 False [] i nobody (Striking 999) | (i, (x, z)) <- zip [0 ..] spots ] (gMobs h) }

sweepsWork = and [ one > two && two > 0.4 * one && two < 0.8 * one && three > 0 && behind == 0 | d <- [SwingLeft, SwingRight], [two, one, three, behind] <- [swingCosts d spots] ]
    && and [ one > 0 && all (== 0) [two, three, behind] | d <- [SwingUp, SwingDown], [two, one, three, behind] <- [swingCosts d spots] ]
    -- Not even a sweep reaches another storey.
    && and [ all (== 0) (swingCostsAt up d (take 3 spots)) | d <- [minBound .. maxBound], up <- [-4.5, 4.5] ]
  where spots = [(-0.7, 1.5), (0, 1.2), (0.7, 1.5), (0, -1)]

thrustReaches = [ d | d <- [minBound .. maxBound], swingCosts d [(0, 3)] > [0] ] == [SwingUp] && swingCosts SwingUp [(0, 3.4)] == [0]

-- | A stretch of road north of the village, at some hour, with some creatures
-- at offsets from the player.
onRoad :: Double -> [(Look, Float, Float, MobState)] -> Game
onRoad hour ms = start { gClock = hour * 60, gMobs = M.fromList [(Wilds, [ mobOn (wWilds world) l (256 + x) (345 + z) 30 0 st | (l, x, z, st) <- ms ])]
                       , gPlayer = (gPlayer start) { plX = 256, plZ = 345, plY = groundOf (wWilds world) 256 345, plYaw = 0 } }

-- | Successive states with the player standing still, or swinging, unharmed.
waiting, swinging :: Int -> Game -> [Game]
waiting n = take n . iterate (immortal . step world 0.05 noInput)
swinging n = take n . iterate (immortal . step world 0.05 noInput { inSwing = Just SwingUp })

mobsOf :: Look -> Game -> [Mob]
mobsOf l g = [ m | m <- M.findWithDefault [] (gArea g) (gMobs g), mbLook m == l ]

wolvesCome, wolvesTakeTurns, wolvesLeave, wraithWorks, mimicWorks, callerWorks, monstersPlaced, quarriesFall :: Bool
wolvesCome = any came (waiting 12000 (onRoad 21 [])) && not (any came (waiting 12000 (onRoad 9 []))) && not (any came (waiting 12000 village))
  where
    came g = length (mobsOf LWolf g) `elem` [2, 3]
    village = let g = onRoad 21 [] in g { gPlayer = (gPlayer start) { plX = 256, plZ = 256, plY = groundOf (wWilds world) 256 256 } }
wolvesTakeTurns = all ((<= 1) . length . filter winding . mobsOf LWolf) night && any ((> 0) . gHurt) night
    -- Each gets its turn, and still does when a year has gone by.
    && and [ any (winding . (!! i) . mobsOf LWolf) (nightOf day) | day <- [0, 400], i <- [0 .. 2] ]
  where
    night = nightOf 0
    nightOf day = waiting 1200 (onRoad (24 * day + 22) [(LWolf, -6, 3, Hunting), (LWolf, 6, 3, Hunting), (LWolf, 0, -7, Hunting)])
    winding m = case mbState m of Winding _ -> True; _ -> False
wolvesLeave = gone (onRoad 9 pack) && gone (at (onRoad 22 []) { gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LWolf 262 300 16 0 Hunting])] })
  where
    pack = [(LWolf, 3, 3, Hunting), (LWolf, -3, 3, Hunting)]
    gone g = let gs = waiting 600 g in null (mobsOf LWolf (last gs)) && all ((== 0) . gHurt) gs
    at g = g { gPlayer = (gPlayer g) { plZ = 300, plY = groundOf (wWilds world) 256 300 } }
-- | Creatures in the crypt at places of their own, with the player at another,
-- all on the storey around some height.
inPlaces :: Float -> (Float, Float) -> [(Look, (Float, Float), MobState)] -> Game
inPlaces = inPlacesOf world

inPlacesOf :: World -> Float -> (Float, Float) -> [(Look, (Float, Float), MobState)] -> Game
inPlacesOf w y (px, pz) ms = start { gArea = Crypt, gMobs = M.fromList [(Crypt, [ Mob l x (floorAt x z) z 30 0 0 False [] i nobody st | (i, (l, (x, z), st)) <- zip [0 ..] ms ])]
                               , gPlayer = (gPlayer start) { plX = px, plZ = pz, plY = floorAt px pz } }
  where floorAt x z = lvFloor (wCrypt w) x (y + 0.5) z

-- | Straight stretches of corridor in a few crypts, five cells long and without
-- doors: the middle, its height, and the directions along and across.
corridors :: [(World, (Float, Float), Float, (Float, Float), (Float, Float))]
corridors = take 8
  [ (w, middle (x, z), cFloor c, (fromIntegral dx, fromIntegral dz), (fromIntegral dz, fromIntegral dx))
  | w <- world : [ world { wCrypt = buildCrypt spec, wSpec = spec } | s <- [1 .. 8], let spec = (wSpec world) { csSeed = s } ]
  , let cells = plCells (cryptPlan (wSpec w)), ((x, z, j), c) <- M.toList cells, (dx, dz) <- [(1, 0), (0, 1)]
  , and [ flatIn cells (x + k * dx, z + k * dz, j) && null [ () | d <- foldr (:) [] (lvDoors (wCrypt w)), near2 (dX d, dZ d) (middle (x + k * dx, z + k * dz)) < 1 ] | k <- [-2 .. 2] ]
  , and [ rockAt w (x + k * dx + s * dz, z + k * dz + s * dx, j) c | k <- [-1 .. 1], s <- [-1, 1] ] ]

-- | A cell with no stairs in it.
flatIn :: M.Map Node Cell -> Node -> Bool
flatIn cells n = fmap cStairs (M.lookup n cells) == Just Nothing

-- | Is there rock beside a cell, in this column, and not a hall or a drop?
rockAt :: World -> Node -> Cell -> Bool
rockAt w (x, z, _) c = let (a, b) = middle (x, z) in lvSolid (wCrypt w) a (cFloor c + 0.7) b

middle :: (Int, Int) -> (Float, Float)
middle (x, z) = ((fromIntegral x + 0.5) * cellSize, (fromIntegral z + 0.5) * cellSize)

near2 :: (Float, Float) -> (Float, Float) -> Float
near2 (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

-- | How near each creature of a kind comes to the player, given some seconds.
nearest :: Float -> Look -> Game -> [Float]
nearest = nearestIn world

nearestIn :: World -> Float -> Look -> Game -> [Float]
nearestIn w secs l g = foldr1 (zipWith min) [ [ near (mbX m, mbZ m) h | m <- mobsOf l h ] | h <- take (round (secs / 0.05)) (iterate (immortal . step w 0.05 noInput) g) ]

routesPass, routesTurn, routesSpread, routesCircle, routesStop :: Bool
routesPass = length corridors >= 3
    && and [ all (< 1.9) (nearestIn w 9 l (inPlacesOf w y (go c along 4.5) [(l, go c along (-4.5), Hunting), (LSkeleton, go c across off, Frozen 999)]))
           | (w, c, y, along, across) <- corridors, off <- [-0.6, -0.3, -0.04, 0, 0.04, 0.3, 0.6], l <- [LGhoul, LRat] ]
    && and [ all (< 1.9) (nearest 9 LGhoul (onRoad 12 ((LGhoul, 0, 8, Hunting) : [ (LSkeleton, x, 4, Frozen 999) | x <- xs ]))) | xs <- [[0], [0.2], [-0.5, 0.5], [-1.2, 0, 1.2]] ]
  where go (x, z) (dx, dz) k = (x + dx * k, z + dz * k)
routesTurn = length bends >= 3 && and [ all (< 1.9) (nearest 12 LGhoul (inPlaces y a [(LGhoul, b, Hunting)])) | (y, a, b) <- take 12 bends ]
    -- Three sides of a square, open away from the player.
    && all (< 1.9) (nearest 14 LGhoul (onRoad 12 ((LGhoul, 0, 7, Hunting) : [ (LSkeleton, x, z, Frozen 999) | (x, z) <- [(-1.2, 6), (0, 6), (1.2, 6), (-1.4, 7.2), (1.4, 7.2), (-1.4, 8.4), (1.4, 8.4)] ])))
  where
    cells = plCells (cryptPlan (wSpec world))
    -- Pairs of places two cells away from an inside corner of rock.
    bends = [ (cFloor c, middle (x + 2 * sx, z), middle (x, z + 2 * sz)) | ((x, z, k), c) <- M.toList cells, sx <- [-1, 1], sz <- [-1, 1]
            , and [ flatIn cells (fst q, snd q, k) && null [ () | d <- foldr (:) [] (lvDoors (wCrypt world)), near2 (dX d, dZ d) (middle q) < 1 ] | q <- [(x + sx, z), (x + 2 * sx, z), (x, z + sz), (x, z + 2 * sz)] ]
            , and [ rockAt world (x + i * sx, z + j * sz, k) c | i <- [1, 2], j <- [1, 2] ] ]
routesSpread = all (< 2.4) (map (\m -> near (mbX m, mbZ m) end) (mobsOf LGhoul end)) && length (mobsOf LGhoul end) == 5
  where end = last (waiting 300 (onRoad 12 [ (LGhoul, 0, 3 + 1.2 * k, Hunting) | k <- [0 .. 4] ]))
-- A wolf waiting its turn goes on circling, and does not stop behind the ice.
routesCircle = and [ longest (zipWith (\a b -> near2 (at a) (at b) < 0.05) run (drop 1 run)) < 20 | x <- [-0.3, 0, 0.3] , let run = states x ]
  where
    states x = [ m | g <- waiting 400 (onRoad 22 [(LWolf, 0, 5, Hunting), (LWolf, 5 + x, 0, Frozen 999), (LWolf, -5 + x, 0, Frozen 999)]), m : _ <- [mobsOf LWolf g], mbState m == Hunting ]
    at m = (mbX m, mbZ m)
    longest = maximum . scanl (\n still -> if still then n + 1 else 0 :: Int) 0
routesStop = all (> 1.9) (concat [ nearestIn w 9 LGhoul (inPlacesOf w y (go c along 4) [(LGhoul, go c along (-4), Hunting), (LSkeleton, go c across 0.6, Frozen 999), (LSkeleton, go c across (-0.6), Frozen 999)]) | (w, c, y, along, across) <- corridors ])
    && and [ all (> 1.2) (nearest 6 LGhoul (inPlaces (dY d) (dX d + ox, dZ d + oz) [(LGhoul, (dX d - ox, dZ d - oz), Hunting)])) | d <- foldr (:) [] (lvDoors (wCrypt world)), let (ox, oz) = if dSpansX d then (0, 2) else (2, 0) ]
  where go (x, z) (dx, dz) k = (x + dx * k, z + dz * k)
wraithWorks = and [ dealt iron * 3 < dealt silver && dealt iron > 0 | (iron, silver) <- [(IronSword, SilverSword), (IronMace, SilverMace), (IronDagger, SilverDagger)] ] && any ((< 9) . mbHealth) (concatMap cryptMobs burnt)
    && minimum (map (plMagicka . gPlayer) (waiting 400 (facing LWraith 1.5))) < 30
  where
    dealt w = let g = facing LWraith 1.5
                  g' = g { gPlayer = (gPlayer g) { plWeapon = w }, gMobs = M.map (map (\m -> m { mbHealth = 500, mbState = Striking 999 })) (gMobs g) }
              in sum [ 500 - mbHealth m | m <- cryptMobs (last (swinging 200 g')) ]
    burnt = waiting 40 (step world 0.05 noInput { inCast = True } (facing LWraith 3))
mimicWorks = all ((== [Calm]) . map mbState . cryptMobs) (waiting 100 (facing LMimic 2.4)) && not (inDanger world (facing LMimic 2.4))
    && any ((> 0) . gHurt) (waiting 200 (facing LMimic 1.4))
    && plGold (gPlayer slain) == plGold (gPlayer start) + 20
  where
    dead = last (swinging 800 (facing LMimic 1.4))
    slain = case cryptMobs dead of
      (m : _) | mbState m == Dead -> step world 0.05 noInput dead { gPlayer = (gPlayer dead) { plX = mbX m, plZ = mbZ m } }
      _ -> dead
callerWorks = raised [spare, caller Hunting, fallen] && raised [spare, fallen, caller Hunting]
    && not (raised [spare, caller Dead, fallen]) && not (raised [fallen, caller Hunting])
  where
    g0 = facing LCaller 3
    p = gPlayer g0
    mob l x z st = mobOn (wCrypt world) l (plX p + x) (plZ p + z) 30 0 st
    caller = mob LCaller 0 2.5
    fallen = mob LSkeleton 0.8 1.2 Dead
    spare = mob LRat 0 0.5 Dead
    raised ms = any (any (\m -> mbLook m == LSkeleton && mbState m /= Dead) . cryptMobs) (waiting 300 g0 { gMobs = M.insert Crypt ms (gMobs g0) })

-- With nobody to raise, its chanting is all that keeps it where it is.
callerShown :: Bool
callerShown = length still > 20 && and [ chanting (off a) a && mbX a == mbX b && mbZ a == mbZ b | (a, b) <- still ]
    && length back > 10 && and [ not (chanting (off a) a) && gait (256, 345) b == Motion.Flee && off b > off a | (a, b) <- back ]
  where
    still = moves 7
    back = takeWhile ((< 4.9) . off . fst) (moves 3)
    moves d = zip (from d) (drop 1 (from d))
    from d = [ m | g <- waiting 60 (onRoad 12 [(LCaller, 0, d, Hunting)]), m <- mobsOf LCaller g ]
    off m = between (mobAt m) (256, mbY m, 345)

framesWhole, slainFall :: Bool
framesWhole = and [ tW t == (if a == Rat then 128 else 256) `div` 2 ^ k && tH t == tW t && whole (a `elem` [Rat, Wolf] && m == Motion.Swing) t && solid t > 1000 `div` 4 ^ k
                  | (a, m, i) <- frames, k <- [0 .. actorSizes - 1], let t = sprite (SActor a m i k) ]
    -- No two are the same picture.
    && S.size (S.fromList [ U.toList (tPix (sprite (SActor a m i 0))) | (a, m, i) <- frames ]) == length frames
    -- A line one texel wide lasts, but a lone texel does not.
    && all (/= 0) (U.toList (tPix (halved (mkTexture 8 8 (\x _ -> if even x then 40 else 0))))) && U.all (== 0) (tPix (halved (mkTexture 8 8 (\x y -> if even x && even y then 40 else 0))))
  where
    frames = [ (a, m, i) | a <- [minBound .. maxBound], m <- actorMotions a, i <- [0 .. motionFrames m - 1] ]
    solid t = U.length (U.filter (/= 0) (tPix t))
    -- Cut off at no side but the ground, which it reaches or nearly, unless it is leaping.
    whole leaps t = let w = tW t; at x y = tPix t U.! (y * w + x)
              in and [ at 0 a == 0 && at (w - 1) a == 0 && at a 0 == 0 | a <- [0 .. w - 1] ] && (leaps || or [ at x y /= 0 | x <- [0 .. w - 1], y <- [w - w `div` 7 .. w - 1] ])
slainFall = and [ falls (facing l 1.5) | l <- [LSkeleton, LRat, LGhoul, LLich, LWolf, LWraith, LCaller, LIronbound] ]

-- The player stands still and looks north, so east is on the right.
gaitShown :: Bool
gaitShown = and [ fits (gait eye b) (mbX b - mbX a, mbZ b - mbZ a) b | (a, b) <- moves ]
    && all (`elem` map (gait eye . snd) moves) [Motion.Walk, Motion.Pass, Motion.Flee]
    && [ gait (0, 0) m { mbX = 0, mbZ = 5, mbYaw = yaw } | (_, m) <- take 1 moves, yaw <- [pi, -pi / 2, 0, pi / 2, 5 * pi / 2] ]
       == [Motion.Walk, Motion.Pass, Motion.Flee, Motion.PassRight, Motion.PassRight]
  where
    eye = (256, 345)
    night = waiting 600 (onRoad 22 [(LWolf, -6, 3, Hunting), (LWolf, 6, 3, Hunting), (LWolf, 0, -7, Hunting)])
    moves = [ (a, b) | (g, h) <- zip night (drop 1 night), (a, b) <- zip (mobsOf LWolf g) (mobsOf LWolf h), abs (mbX b - mbX a) + abs (mbZ b - mbZ a) > 0.1, case mbState b of Hunting -> True; Striking t -> t < wolfRetreat; _ -> False ]
    -- How much of the way it went is towards the player, and how much to their left.
    fits way (dx, dz) m =
      let (tx, tz) = (fst eye - mbX m, snd eye - mbZ m); s = sqrt ((tx * tx + tz * tz) * (dx * dx + dz * dz)); closer = (dx * tx + dz * tz) / s; left = (dx * tz - dz * tx) / s
      in case way of Motion.Walk -> closer > 0.3; Motion.Flee -> closer < -0.3; Motion.Pass -> left > 0.3; _ -> left < -0.3

-- Walking up, it is about to throw just before each fire and has thrown just after.
castingShown :: Bool
castingShown = length throws >= 1 && and [ maybe False (< 0) (cast a) && maybe False (\t -> t >= 0 && t <= 0.05) (cast b) | (a, b) <- throws ]
    && any (== Nothing) (map cast gs) && all (> 0.4) [ negate t | (a, b) <- zip gs (drop 1 gs), cast a == Nothing, Just t <- [cast b], t < 0 ]
    && and [ casting d m == Nothing | (_, b) <- take 1 throws, m <- mobsOf LLich b, d <- [3, 15] ]
  where
    gs = take 80 (iterate (immortal . step world 0.05 noInput) g0 { gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LLich 256 267 80 0 Hunting])] })
    g0 = let g = (newGame world 3) { gScreen = Playing } in g { gArea = Wilds, gPlayer = (gPlayer g) { plX = 256, plZ = 256, plY = groundOf (wWilds world) 256 256, plYaw = 0 } }
    throws = [ (a, b) | (a, b) <- zip gs (drop 1 gs), length (gShots b) > length (gShots a) ]
    cast g = foldr const Nothing [ casting (between (mobAt m) (playerAt (gPlayer g))) m | m <- mobsOf LLich g ]

falls :: Game -> Bool
falls g0 = mbState (first slain) == Dead && ages == sort ages && last ages > 0.8 && last ages < 1.2 && length (filter (== last ages) ages) > 10
  where
    slain = foldr const g0 [ h | h <- waiting' g0 { gMobs = M.map (map (\m -> m { mbHealth = 0.1, mbAnim = 50 })) (gMobs g0) }, mbState (first h) == Dead ]
    waiting' = take 600 . iterate (step world 0.05 noInput { inSwing = Just SwingDown })
    first h = case cryptMobs h of (m : _) -> m; [] -> error "falls: nobody there"
    ages = map (mbAnim . first) (take 60 (iterate (step world 0.05 noInput) slain))

-- | An ironbound in some state in front of the player, too tough to die.
ironAt :: Float -> MobState -> Game
ironAt d st = g { gMobs = M.map (map (\m -> m { mbHealth = 500, mbState = st })) (gMobs g) }
  where g = facing LIronbound d

ironDrinks, ironOpens, ironDents :: Bool
ironDrinks = and [ unhurt end && charged end && not (any frozen (concatMap cryptMobs run))
                 | spell <- [Firebolt, Frostbind], st <- [Calm, Hunting, Winding 9, Striking 9], let run = thrown spell (ironAt 3 st), let end = last run ]
    -- Being shot at wakes it.
    && all ((/= Calm) . mbState) (cryptMobs (last (thrown Frostbind (ironAt 3 Calm))))
    -- The same dice, with a spell in it and without; the blow after is plain.
    && and [ near' (hurt True k) (1.5 * hurt False k) | k <- rolls ] && any ((> 0) . hurt False) rolls
    && not (any (any charged . drop 10 . struck True) rolls)
  where
    rolls = [0 .. 9]
    near' a b = abs (a - b) < 0.01
    unhurt g = map mbHealth (cryptMobs g) == [500]
    charged g = map mbCharged (cryptMobs g) == [True]
    struck fed k = let g = (ironAt 1.5 (Winding 0.1)) { gRolls = k }
                   in take 14 (iterate (step world 0.05 noInput) g { gMobs = M.map (map (\m -> m { mbCharged = fed })) (gMobs g) })
    hurt fed k = plHealth (gPlayer start) - plHealth (gPlayer (last (struck fed k)))
ironOpens = any reeling (cryptMobs parried) && hurtBy (thrown Firebolt parried)
    && any (any frozen . cryptMobs) chilled && hurtBy (thrown Firebolt (rested chilled))
    -- It shuts again afterwards.
    && not (hurtBy (thrown Firebolt (last (waiting 200 parried))))
  where
    parried = iterate (step world 0.01 noInput { inGuard = True }) (ironAt 1.5 (Winding 0.1)) !! 14
    chilled = thrown Frostbind parried
    -- Once the hand is ready for another spell, with the ice still holding.
    rested gs = let g = last (waiting 25 (last gs)) in g { gPlayer = (gPlayer g) { plMagicka = 40 } }
    reeling m = case mbState m of Reeling _ -> True; _ -> False
    hurtBy gs = map mbHealth (cryptMobs (last gs)) < [500]
ironDents = blow IronMace LIronbound > 1.5 * blow IronSword LIronbound && blow IronSword LIronbound > 1.5 * blow IronDagger LIronbound

-- The fire says that spells will work, so it must not show at other times.
ironShown :: Bool
ironShown = and [ ramp Fire (look m i) > 40 | i <- [1 .. 4], m <- [Motion.Stagger] ] && and [ ramp Fire (look m i) == 0 | (m, i) <- shut ]
    && and [ map (== 0) (px plain) == map (== 0) (px lit) && ramp Violet lit > 2 * ramp Violet plain && glare lit > 3 * glare plain
           | (m, i) <- (Motion.Stand, 0) : shut, ramp Violet (look m i) > 0, k <- [0 .. actorSizes - 1], let plain = SActor Ironbound m i k; lit = SCharged plain ]
    && length [ () | (m, i) <- shut, ramp Violet (look m i) > 60 ] > 15
  where
    shut = [ (m, i) | m <- [Motion.Stand, Motion.Walk, Motion.Raise, Motion.Swing], i <- [0 .. motionFrames m - 1] ]
    look m i = SActor Ironbound m i 0
    px = U.toList . tPix . sprite
    ramp r s = length (filter ((== fromEnum r) . (`div` 16) . fromIntegral) (px s))
    glare s = length [ () | c <- px s, fromIntegral c `div` 16 == fromEnum Violet, c `mod` 16 > 13 ]

-- | Cast a spell straight ahead and wait for it to land.
thrown :: Spell -> Game -> [Game]
thrown spell g = waiting 12 (step world 0.05 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = spell } })

monstersPlaced = all (\n -> none LWraith n && none LCaller n) [0, 1] && any (not . none LWraith) [2 .. 10]
    && all (none LIronbound) [0 .. 2] && not (any (none LIronbound) [3 .. 10])
    && and [ count LCaller s n == (if n >= 8 then 2 else 1) | n <- [4 .. 10], s <- seeds ]
    && any (\n -> not (none LMimic n)) [0 .. 3] && and [ null (misplaced (at s n)) | n <- [2, 5, 9], s <- seeds ]
    && and [ q0 `notElem` rest | n <- [2, 9], s <- seeds, let ps = lvSpawns (wCrypt (at s n))
           , (i, (l, q0)) <- zip [0 :: Int ..] ps, l `elem` [LMimic, LCaller], let rest = [ q | (j, (_, q)) <- zip [0 ..] ps, j /= i ] ]
  where
    seeds = [1 .. 12]
    at s n = let j = (jobOnOffer afterStory) { jbSeed = s, jbTier = n, jbGoal = Fetch } in worldFor world afterStory { gJob = Just j }
    count l s n = length [ () | (l', _) <- lvSpawns (wCrypt (at s n)), l' == l ]
    none l n = all (\s -> count l s n == 0) seeds
quarriesFall = and [ fmap jbState (gJob (delve w (inCrypt w g))) == Just Fulfilled
                   | l <- [LSkeleton, LGhoul, LWraith, LLich, LCaller, LIronbound], s <- [5, 6]
                   , let j = (jobOnOffer afterStory) { jbSeed = s, jbTier = 4, jbGoal = Slay l }, let w = worldFor world afterStory { gJob = Just j }
                   , let g = newGame w seed `withJob` j ]
  where withJob g j = g { gJob = Just j, gScreen = Playing, gQuest = Rewarded }

-- | On open ground: casting at a still ghoul hits, looking just wide misses.
-- (Up close, a ghoul left of the crosshair is in the way of the left hand.)
boltAims = null aimErrors

aimErrors :: [(Float, Float, Float)]
aimErrors = [ (d, yaw, w) | (d, yaws) <- [(1.3, around), (2, around), (4, around), (8, [0, pi]), (11.5, [0, pi])], yaw <- yaws, w <- [0, -0.9] ++ [ 0.9 | d >= 4 ], hits d yaw w /= (w == 0) ]
  where
    around = [0, 1.1, 2.6, -2]
    hits :: Float -> Float -> Float -> Bool
    hits d yaw wide =
      let p = (gPlayer start) { plX = 256, plZ = 256, plY = groundOf (wWilds world) 256 256, plYaw = yaw + atan2 wide d }
          mob = mobOn (wWilds world) LGhoul (256 + sin yaw * d) (256 + cos yaw * d) 9 0 (Striking 9)
          cast = step world 0.02 noInput { inCast = True } start { gPlayer = p, gMobs = M.insert Wilds [mob] (gMobs start) }
      in any ((< 9) . mbHealth) (concatMap (M.findWithDefault [] Wilds . gMobs) (take 80 (iterate (step world 0.02 noInput) cast)))
doorStopsBolt = and [ hurtWith 1 gap && not (hurtWith 0 gap) | gap <- [0.6, 0.8, 1.1] ]
  where
    hurtWith open gap = case foldr (:) [] (lvDoors (wCrypt world)) of
      [] -> False
      (d : _) ->
        let (ox, oz) = if dSpansX d then (0, 1) else (1, 0)
            (px, pz) = (dX d - ox * gap, dZ d - oz * gap)
            p = (gPlayer start) { plX = px, plZ = pz, plY = dY d, plYaw = atan2 ox oz }
            mob = Mob LGhoul (dX d + ox) (dY d) (dZ d + oz) 9 0 0 False [] 0 nobody (Striking 9)
            g = start { gArea = Crypt, gPlayer = p, gMobs = M.insert Crypt [mob] (gMobs start), gDoors = M.fromList [(0, DoorState open (open > 0.5))] }
        in any ((< 9) . mbHealth) (concatMap cryptMobs (take 60 (iterate (step world 0.02 noInput) (step world 0.02 noInput { inCast = True } g))))
magickaWorks = refill [] > 38 && refill [Dead] > 38 && refill [Hunting] < 6
  where
    -- Magicka regained from empty in ten seconds beside a ghoul in some state.
    refill states =
      let g = facing LGhoul 4
          mobs = [ m { mbState = st } | st <- states, m <- cryptMobs g ]
          drained = g { gMobs = M.insert Crypt mobs (gMobs g), gPlayer = (gPlayer g) { plMagicka = 0 } }
      in plMagicka (gPlayer (iterate (immortal . step world 0.05 noInput) drained !! 200))
castShows = map (maybe False (< castTime) . gCast) [start, cast, iterate (step world 0.05 noInput) cast !! 5, iterate (step world 0.05 noInput) cast !! 11] == [False, True, True, False]
  where cast = step world 0.05 noInput { inCast = True } start
oldSaveLoads = all (\s -> readSave s == Just start && s /= show start) (concatMap (\s -> [s, oneSkill s]) [strip mark before, strip healing before, strip healing noCast, strip eyes before, strip eyes (strip flash (strip mark before)), noSpell, noTown, noPack, noJobs, noGear, noCast, strip guard noCast, strip guard noSpell, strip flow before, strip flow (strip guard noCast)])
    -- Saved with creatures about, before any could be charged,
    -- and before they looked for ways round things.
    && and [ old /= show g && older /= old && readSave old == Just g && readSave older == Just g
           | g <- [start, iced], let old = stripAll "mbPath = [], " (solo g), let older = stripAll "mbCharged = False, " old ]
    && readSave (strip shot (strip shot (strip spell (strip eyes (solo flying))))) == Just flying
    -- Saved before anyone noted which came from traps.
    && readSave (stripAll "shWild = False, " (solo flying)) == Just flying
    -- Saved with Blink readied, when it could be.
    && readSave (let (a, b) = breakOn spell before in a ++ "plSpell = Blink, " ++ drop (length spell) b) == Just start
    -- Whatever was in hand is kept, beside the sword everyone began with.
    && fmap (carried . gPlayer) (readSave (strip "plPack = [IronSword], " (strip charms (solo start { gPlayer = (gPlayer start) { plWeapon = SilverSword } })))) == Just [IronSword, SilverSword]
    && readSave (solo start) == Just start && readSave (solo flying) == Just flying && readSave (solo iced) == Just iced
  where
    -- All of these are from before there were enchantments.
    before = strip "gPoise = 0.0, " (strip charms (solo start))
    charms = "plCharms = fromList [], plRings = [], plWorn = [], plDim = False, "
    guard = "gGuard = Guard {gdUp = Nothing, gdRest = 0.0, gdJolt = 0.0}, "
    flow = "gFlow = Flow {flDir = Nothing, flLeft = 0.0, flQuick = False, flNext = Nothing}, "
    noCast = strip "gCast = Nothing, " noGear
    flash = "gBlink = 0.0, "
    spell = "plSpell = Firebolt, "
    shot = "shSpell = Firebolt, "
    -- Saved with several bolts in the air.
    flying = start { gShots = [ Shot 1 2 3 4 5 6 shotLife False Firebolt (if mine then 0 else nobody) Wilds mine | mine <- [True, False] ] }
    healing = "plHealing = 0.0, "
    eyes = "plSight = False, "
    mark = "gMark = Nothing, "
    noSpell = strip spell (strip eyes (strip flash (strip mark before)))
    noTown = strip "gTraps = fromList [], " (strip "gTown = 0, " (strip ("gLayout = " ++ show cryptLayout ++ ", ") noSpell))
    noPack = strip "plPack = [IronSword], " noTown
    noJobs = strip "gJob = Nothing, gJobsDone = 0, gJobsOffered = 0, " noPack
    noGear = strip "plWeapon = IronSword, plArmour = Clothes, " noJobs
    breakOn field t | take (length field) t == field || null t = ([], t)
    breakOn field t = let (a, b) = breakOn field (drop 1 t) in (take 1 t ++ a, b)
    strip field t | take (length field) t == field = drop (length field) t
    strip field (c : t) = c : strip field t
    strip _ [] = []
    stripAll field t | take (length field) t == field = stripAll field (drop (length field) t)
    stripAll field (c : t) = c : stripAll field t
    stripAll _ [] = []

-- | A save that breaks off part of the way through must not harm the last one.
savesKept :: IO Bool
savesKept = do
  dir <- getTemporaryDirectory
  (path, h) <- openTempFile dir "quicksave"
  hClose h
  empty <- loadFrom path
  removeFile path
  none <- loadFrom path
  saved <- saveTo path iced
  broken <- saveTo path start { gLog = throw (userError "disk full") }
  kept <- loadFrom path
  again <- saveTo path start
  latest <- loadFrom path
  writeFile path (take 5000 (show start))
  cut <- loadFrom path
  nowhere <- saveTo (path ++ "/quicksave") start
  removeFile path
  pure ([empty, none, kept, latest, cut] == [Damaged, Missing, Loaded iced, Loaded start, Damaged] && [saved, broken, again, nowhere] == [True, False, True, False])

clockKeepsTime, leavingAsks :: Bool
clockKeepsTime = and [ abs (gClock (played (60 * rate) (1 / fromIntegral rate) g) - gClock g - 12) < 0.01 | day <- [0, 50, 1000], rate <- [60, 120, 240], let g = start { gClock = 1440 * day + 540, gMobs = M.empty } ]
    && timeOfDay (1440 * 1000 + 61.5) == (1000, 61.5) && map (\hour -> isNight start { gClock = 1440 * 1000 + 60 * hour }) [5, 6, 20, 21] == [True, False, False, True]
  where
    played :: Int -> Float -> Game -> Game
    played n dt g = if n == 0 then g else let g' = step world dt noInput g in gClock g' `seq` played (n - 1) dt g'
leavingAsks = gScreen asked == Leaving && step world 0.05 noInput asked == asked && back asked == start && all (\s -> gScreen (back start { gScreen = s }) == Playing) [Sheet, Inventory, Automap 0, Travel 0, Talk "" "" Nothing]
  where
    asked = back start
    back = step world 0.05 noInput { inBack = True }

-- | As a game was saved when there could only be one player.
solo :: Game -> String
solo = go . show
  where
    go t | Just n <- lookup True [ (take (length f) t == f, n) | (f, n) <- [("mbId = ", 2), ("shFrom = ", 2), ("gHelping = Nothing", 3)] ] = go (iterate past t !! n)
         | take 11 t == "gFellows = " = go (past t)
    go (c : t) = c : go t
    go [] = []
    past = drop 2 . dropWhile (/= ',')

-- | As a game was saved when crypts had a single storey: without a layout, or
-- heights for creatures and loot, and with seen cells as pairs.
savedFlat :: Game -> String
savedFlat = go . solo
  where
    go t | take 6 t `elem` ["mbY = ", "itY = "] = go (drop 2 (dropWhile (/= ',') t))
         | take 10 t == "gLayout = " = go (drop 2 (dropWhile (/= ',') t))
         | take 8 t == "gSeen = " = "gSeen = fromList [(3,4),(3,5)]" ++ go (drop 1 (dropWhile (/= ']') t))
    go (c : t) = c : go t
    go [] = []

flatSavesLoad = and [ savedFlat g /= show g && fmap (outside gMobs) (readSave (savedFlat g)) == Just (outside gMobs g) && fmap (outside gItems) (readSave (savedFlat g)) == Just (outside gItems g)
                    | g <- [start, questDone] ++ map snd (take 3 jobRun) ]
  where
    outside :: (Game -> M.Map Area a) -> Game -> M.Map Area a
    outside f = M.delete Crypt . f . (\g -> g { gMobs = M.mapWithKey (\a -> map (\m -> m { mbPrey = nobody, mbId = if a == Wilds then mbId m else 0 })) (gMobs g) })

cryptsBegunAgain = and
  [ gLayout h == cryptLayout && gSeen h == S.empty && gDoors h == M.empty && readSave (show h) == Just h
    && [ (mbLook m, mobAt m) | m <- cryptMobs h ] == lvSpawns crypt
    -- What was done stays done, and only that.
    && map mbState (take 1 (cryptMobs h)) == [ if met && hostile (mbLook m) then Dead else Calm | m <- take 1 (cryptMobs h) ] && all ((== Calm) . mbState) (drop 1 (cryptMobs h))
    && length [ () | i <- M.findWithDefault [] Crypt (gItems h), itLoot i == LootRelic ] == (if met then 0 else length [ () | (LootRelic, _) <- lvLoot crypt ])
    && gQuest h == gQuest g && gJob h == gJob g && gold h == gold g
    && (if gArea g == Crypt then (playerAt (gPlayer h), plYaw (gPlayer h)) == lvStart crypt else playerAt (gPlayer h) == playerAt (gPlayer g))
    && fmap mkArea (gMark h) == (if a == Crypt then Nothing else Just a)
  | g0 <- [start, start { gQuest = Seeking }, start { gQuest = Recovered }, questDone] ++ map snd jobRun ++ [ g { gJob = fmap (\j -> j { jbState = st }) (gJob g) } | g <- map snd (take 4 jobRun), st <- [Underway, Fulfilled] ]
  , inside <- [False, True], a <- [Crypt, Wilds]
  , let g = (if inside then g0 { gArea = Crypt, gPlayer = (gPlayer g0) { plX = 7, plY = 1, plZ = 9 } } else g0) { gMark = Just (Mark a 5 0 5 0 "there"), gDoors = M.fromList [(3, DoorState 1 True)] }
  , let crypt = wCrypt (worldFor world g)
  , let met = maybe (gQuest g `elem` [Recovered, Rewarded]) ((/= Underway) . jbState) (gJob g)
  , h <- maybe [start] pure (readSave (savedFlat g)) ]
  where gold = plGold . gPlayer

gatesOpenInOrder, vaultsHidden, barsHold, barsStayShut, secretsKept :: Bool
gatesOpenInOrder = all sound plans && length (filter (null . plBarriers) plans) * 8 < length plans && any ((== 2) . length . plBarriers) plans
  where
    plans = [ plan s n | s <- [1 .. 40], n <- [2 .. 4] ]
    sound p = and [ k /= k' || abs (x - x') + abs (z - z') > 5 | [a, b] <- [plBarriers p], let ((x, z, k), (x', z', k')) = (baNode a, baNode b) ] && and [ S.member (baLever b) open && S.notMember (baNode b) open && S.size open < M.size (plCells p) - 1
                  | (i, b) <- zip [0 ..] (plBarriers p), let open = reachedWithout p (map baNode (drop i (plBarriers p)) ++ map vaDoor (plVaults p)) ]

-- | Cells of a crypt that can be walked to from its start with some shut.
reachedWithout :: Plan -> [Node] -> S.Set Node
reachedWithout p shut = M.keysSet (reachable (foldr M.delete (plCells p) shut) (plStart p))

vaultsHidden = length [ () | (p, _) <- crypts, not (null (plVaults p)) ] * 2 > length crypts && and
  [ S.fromList (vaCells v) == S.difference (M.keysSet (plCells p)) open && S.member (plBoss p) open
    && and [ (lvHidden lv n >>= (lvDoors lv V.!?) >>= secretOf) /= Nothing | n <- vaCells v ]
    && length [ () | (l, (x, y, z)) <- lvLoot lv, l /= LootRelic, nodeAt (plCells p) (x, y, z) `elem` vaCells v ] >= 3
  | (p, lv) <- crypts, v <- plVaults p, let open = reachedWithout p [vaDoor v] ]
  where
    crypts = [ (cryptPlan c, buildCrypt c) | s <- [1 .. 12], t <- [0, 5, 9], let c = CryptSpec s t Fetch (toEnum (s `mod` 6)) ]
    secretOf d = case dMake d of Secret into _ -> Just into; _ -> Nothing

-- | Crypts with nobody in them, with each door of some kind in them, its number
-- and the way through it.
doorsLike :: (DoorMake -> Maybe Int) -> [(World, Game, Int, Door, (Float, Float))]
doorsLike wanted =
  [ (w, (inCrypt w g0) { gMobs = M.empty, gItems = M.empty, gDoors = M.empty }, i, d, if dSpansX d then (0, fromIntegral into) else (fromIntegral into, 0))
  | n <- [0 .. 24], let g0 = afterStory { gJobsOffered = n, gJob = Just (jobOnOffer afterStory { gJobsOffered = n }) { jbTier = n `mod` 10 } }, let w = worldFor world g0
  , (i, d) <- zip [0 ..] (V.toList (lvDoors (wCrypt w))), Just into <- [wanted (dMake d)] ]

hinged :: Door -> Bool
hinged d = case dMake d of Hinged -> True; _ -> False

-- | The player some way in front of a door, looking at it.
facingDoor :: Float -> Door -> (Float, Float) -> Game -> Game
facingDoor far d (ox, oz) g = g { gPlayer = (gPlayer g) { plX = dX d - far * ox, plY = dY d, plZ = dZ d - far * oz, plYaw = atan2 ox oz, plPitch = 0 } }

portcullises, secretDoors :: [(World, Game, Int, Door, (Float, Float))]
portcullises = doorsLike (\m -> case m of Portcullis -> Just 1; _ -> Nothing)
secretDoors = doorsLike (\m -> case m of Secret into _ -> Just into; _ -> Nothing)

barsHold = length portcullises > 5 && and
  [ -- Neither walking at it, nor using it, nor blinking gets anyone through.
    side (walks w 40 noInput { inForward = 1 } g) < 0 && side (walks w 20 noInput { inForward = 1, inBlink = True } g) < 0
    && focusName w g == Just "Portcullis" && M.null (gDoors (step w 0.05 noInput { inUse = True } g))
    && sightline w g (headAt here) (headAt there) && not (null (gShots shot)) && any beyond (take 30 (iterate (step w 0.05 noInput) shot))
    -- The lever opens it, and it stays open, in a saved game as well.
    && focusName w atLever == Just "Lever" && side (walks w 40 noInput { inForward = 1 } (opened { gPlayer = gPlayer g })) > 0
    && M.lookup i (gDoors (walks w 20 noInput { inUse = True } (opened { gPlayer = gPlayer g }))) == Just (DoorState 1 True)
    && readSave (show opened) == Just opened
  | (w, g0, i, d, o@(ox, oz)) <- portcullises, let g = facingDoor 1.4 d o g0
  , let side h = (plX (gPlayer h) - dX d) * ox + (plZ (gPlayer h) - dZ d) * oz
  , let here = playerAt (gPlayer g), let there = (dX d + 1.2 * ox, dY d, dZ d + 1.2 * oz)
  , let shot = step w 0.01 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = Firebolt, plMagicka = 100 } }
  , let beyond h = or [ (shX s - dX d) * ox + (shZ s - dZ d) * oz > 0.5 | s <- gShots h ]
  , l <- [ l | l <- lvLevers (wCrypt w), leDoor l == i ]
  , let (lx, lz) = (dX' l, dZ' l), let atLever = g { gPlayer = (gPlayer g) { plX = lx, plY = leY l, plZ = lz, plYaw = atan2 (leX l - lx) (leZ l - lz) } }
  , let opened = walks w 40 noInput (step w 0.05 noInput { inUse = True } atLever) ]
  where
    dX' l = (fromIntegral (floor (leX l / cellSize) :: Int) + 0.5) * cellSize
    dZ' l = (fromIntegral (floor (leZ l / cellSize) :: Int) + 0.5) * cellSize

walks :: World -> Int -> Input -> Game -> Game
walks w n i g = iterate (step w 0.05 i) g !! n

barsStayShut = and [ M.lookup i (gDoors back) == Nothing && near (dX d - 0.7 * ox, dZ d - 0.7 * oz) back < 0.1
  | (w, g0, i, d, o@(ox, oz)) <- take 5 portcullises, let g = facingDoor 0.7 d o g0, let p = gPlayer g
  , let back = recall' w (facingDoor 1.4 d o g0) { gMark = Just (Mark Crypt (plX p) (plY p) (plZ p) 0 "here") } ]
  where recall' w g = step w 0.01 noInput { inChoice = Just 1 } (step w 0.01 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = Recall, plMagicka = 100 } })

secretsKept = length secretDoors > 5 && and
  [ focusName w g == Nothing && focusName w (seeing g) == Just "Secret door" && not (sightline w g (headAt (playerAt (gPlayer g))) (headAt within))
    && not (mapped g) && mapped (seeing g) && mapped found && mapped found { gDoors = M.map (const (DoorState 0 False)) (gDoors found) }
    -- One hint on coming near, unless a pillar is in the way, and none when it has been found.
    && (hints (step w 0.05 noInput { inForward = 1 } far') == 1 || lvSolid (wCrypt w) (dX d - 4.2 * ox) (dY d + 1) (dZ d - 4.2 * oz)) && hints (step w 0.05 noInput { inForward = 1 } g) == 0
    && hints (step w 0.05 noInput { inForward = 1 } far' { gDoors = gDoors found }) == 0
    && focusName w found == Just "Secret door" && sightline w found (headAt (playerAt (gPlayer g))) (headAt within)
    && M.lookup i (gDoors found) == Just (DoorState 1 True)
  | (w, g0, i, d, o@(ox, oz)) <- secretDoors, let g = facingDoor 1.3 d o g0
  , let far' = edge w d o g0, let mapped h = or [ charted (wCrypt w) h { gSeen = S.singleton n } n | n <- M.keys (plCells (cryptPlan (wSpec w))), lvHidden (wCrypt w) n == Just i ]
  , let within = (dX d + 1.5 * ox, dY d, dZ d + 1.5 * oz), let found = walks w 20 noInput (step w 0.05 noInput { inUse = True } g) ]
  where
    hints g = length (filter (isInfixOf "draught" . snd) (gLog g))
    seeing g = g { gPlayer = (gPlayer g) { plSight = True } }
    -- Just too far off to feel it, walking on.
    edge w d o g0 = case [ g | k <- [0 .. 40], let g = facingDoor (4.2 - 0.005 * fromIntegral (k :: Int)) d o g0, hints (step w 0.05 noInput { inForward = 1 } g) == 1 ] of
      g : _ -> g
      [] -> facingDoor 4.2 d o g0

-- | Some crypts of every theme.
themed :: Int -> [Int] -> [CryptSpec]
themed n tiers = [ CryptSpec s t Fetch th | th <- [minBound .. maxBound], s <- [1 .. n], t <- tiers ]

themesByLand, themesDressed, themesLittered, themesPeopled :: Bool
themesByLand = themeAt 0 == Veldrane && csTheme (wSpec world) == Veldrane
    && and [ (themeAt i == themeAt j) == (land i == land j) | i <- [1 .. n], j <- [1 .. n] ] && all (/= Veldrane) (map themeAt [1 .. n])
    && S.size (S.fromList (map themeAt [0 .. n])) == 6
    -- One of each, gone into by its door, and as it was after saving.
    && and [ any ((== airOf t) . snd) (gLog h) && gArea h == Crypt && csTheme (wSpec w) == t && fmap (csTheme . wSpec . worldFor world) (readSave (show h)) == Just t
           | t <- [Ossuary ..], i <- take 1 [ i | i <- [1 .. n], themeAt i == t ]
           , let g = afterStory { gJob = Just (jobOnOffer afterStory) { jbSite = i, jbGoal = Fetch } }, let w = worldFor world g
           , let h = useAt w (portalAt (EnterCrypt i) (wWilds w)) (0, -1.5) g ]
  where
    n = length sites - 1
    land i = let s = siteAt i in landAt (stX s) (stZ s)

themesDressed = and [ S.isSubsetOf (S.fromList [floorOf d, drWall d, drCeiling d]) used && S.null (S.intersection used (others d)) | c <- themed 3 [5], let d = dressing (csTheme c), let used = texturesOf (buildCrypt c) ]
    && S.size (S.fromList (map gloomOf [minBound .. maxBound])) == 6
  where
    floorOf = drFloor
    texturesOf lv = S.fromList [ toEnum i | c <- lvChunksNear lv 0 0 99, i <- U.toList (chTex c) ]
    parts d = S.fromList [drWall d, drOther d, drFloor d, drCeiling d]
    others d = S.difference (S.unions (map (parts . dressing) [minBound .. maxBound])) (parts d)

themesLittered = and
  [ (null litter == (csTheme c == Veldrane)) && and
      [ not (lvSolid lv x (y + 0.01) z) && not (lvSolid lv x (y + h - 0.01) z)
        && (if s == SRoots then abs (y + h - lvCeil lv x (y + 0.01) z) < 0.01 else y == lvFloor lv x y z)
        && (s == SRoots || isJust' (lvWater lv (x, y, z)) == (s == SReeds))
        && and [ abs (x - leX l) + abs (z - leZ l) > 0.8 || abs (y - leY l) > 2 | l <- lvLevers lv ]
      | Prop s x y z _ h <- litter ]
  | c <- themed 5 [2, 9], let lv = buildCrypt c, let litter = [ p | p <- lvPropsNear lv 0 0 99, not (torch (pSprite p)) ] ]
  where
    torch s = case s of STorch _ -> True; _ -> False
    isJust' = maybe False (const True)

themesPeopled = and
  [ more LSkeleton Ossuary && more LRat Rootbound && more LIronbound Barrow && more LWraith Drowned && more LGhoul Drowned && more LMimic Mine && more LIronbound Mine
    && and [ abs (health th / health Veldrane - 1) < 0.25 | th <- [minBound .. maxBound] ]
  | t <- [5, 9], let count = M.fromListWith (+) [ ((th, mbLook m), 1 :: Int) | (th, _, ms) <- crowds t, m <- ms ]
  , let of' th l = M.findWithDefault 0 (th, l) count, let more l th = fromIntegral (of' th l) > (1.2 :: Float) * fromIntegral (of' Veldrane l)
  , let health th = sum [ mbHealth m | (th', _, ms) <- crowds t, th' == th, m <- ms ] ]
  where crowds t = [ (csTheme c, csSeed c, mobsIn c (buildCrypt c)) | c <- themed 12 [t] ]

waterHeld, waterSlows, deepStops, deepDrains :: Bool
waterHeld = and
  [ and [ q `elem` ns || cFloor c >= top - 0.001 || cCeil c <= cFloor (cs M.! n) | (top, ns) <- wet, n@(x, z, _) <- ns, (i, j) <- [(1, 0), (-1, 0), (0, 1), (0, -1)], k <- [0 .. 3], let q = (x + i, z + j, k), Just c <- [M.lookup q cs] ]
    && M.size (reachable cs (plStart p)) == M.size cs && all (notElem (plBoss p) . snd) wet
    -- Only the dips are too deep to stand in.
    && and [ top - cFloor (cs M.! n) < 0.5 | (top, ns) <- plPools p, n <- ns ]
  | (p, _) <- waters, let cs = plCells p, let wet = plPools p ++ [ (cFloor (cs M.! baNode b) + 0.92, baNode b : nextTo cs (baNode b)) | b <- plBarriers p, baFlooded b ] ]
    && length [ () | (p, _) <- waters, not (null (plPools p)) ] * 2 > length waters && length [ () | (p, _) <- waters, any baFlooded (plBarriers p) ] * 6 > length waters
  where waters = [ (plan s n, n) | s <- [1 .. 30], n <- [2 .. 4] ] ++ [ (cryptPlan (CryptSpec s t Fetch Drowned), storeysFor t) | s <- [31 .. 45], t <- [0, 5, 9] ]

waterSlows = length pools > 3 && and
  [ waterOver w g at' > 0.3 && gone (walks w 10 ahead (stand at')) < 0.65 * gone (walks w 10 ahead (stand dryPlace)) && gone (walks w 10 ahead (stand dryPlace)) > 1.4
    && moved LGhoul at' < 0.7 * moved LGhoul dryPlace && abs (moved LWraith at' - moved LWraith dryPlace) < 0.2
    && waterOver w g dryPlace == 0
  | (w, g, at') <- pools, let dryPlace = let ((x, y, z), _) = lvStart (wCrypt w) in (x, y, z)
  , let stand (x, y, z) = g { gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z, plYaw = 0 } }
  , let gone h = plZ (gPlayer h) - plZ (gPlayer (stand (if waterOver w h (playerAt (gPlayer h)) > 0 then at' else dryPlace)))
  , let moved l (x, y, z) = let h = (stand (x, y, z + 6)) { gMobs = M.fromList [(Crypt, [(mobOn (wCrypt w) l x z 50 0 Hunting) { mbY = y }])] } in sum [ mbZ m - z | m <- cryptMobs (walks w 10 noInput h) ] ]
  where
    ahead = noInput { inForward = 1 }
    -- Pools with some way to go northwards in them.
    pools = take 6 [ (w, (inCrypt w g0) { gMobs = M.empty, gItems = M.empty, gDoors = M.empty }, (a, cFloor (plCells p M.! n), b))
                   | i <- [0 .. 19], let g0 = afterStory { gJobsOffered = i, gJob = Just (jobOnOffer afterStory { gJobsOffered = i }) }, let w = worldFor world g0, let p = cryptPlan (wSpec w)
                   , (_, ns) <- plPools p, n@(x, z, k) <- take 1 [ q | q@(x, z, k) <- ns, and [ (x + dx, z + j, k) `elem` ns | j <- [0 .. 2], dx <- [-1 .. 1] ] ], let (a, b) = middle (x, z), k >= 0 ]

floods :: [(World, Game, Int, Door, (Float, Float))]
floods = doorsLike (\m -> case m of Flood _ -> Just 1; _ -> Nothing)

-- | On the bank of some deep water, looking over it.
onBank :: Door -> (Float, Float) -> Game -> Game
onBank d o g = let h = facingDoor 3 d o g in h { gPlayer = (gPlayer h) { plY = dY d + floodDepth / 2 } }

deepStops = length floods > 3 && and
  [ side (walks w 60 noInput { inForward = 1 } g) < -1 && side (walks w 60 noInput { inForward = 1, inRun = True, inJump = True } g) < -1 && side (walks w 30 noInput { inForward = 1, inBlink = True } g) < -1
    && sightline w g (headAt (playerAt (gPlayer g))) (headAt (dX d + 2.5 * ox, dY d + 0.5, dZ d + 2.5 * oz))
    && any beyond (take 40 (iterate (step w 0.05 noInput) (step w 0.01 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = Firebolt, plMagicka = 100 } })))
    && focusName w (walks w 30 noInput { inForward = 1 } g) == Just "Deep water" && M.null (gDoors (step w 0.05 noInput { inUse = True } (walks w 30 noInput { inForward = 1 } g)))
  | (w, g0, _, d, o@(ox, oz)) <- floods, let g = onBank d o g0
  , let side h = (plX (gPlayer h) - dX d) * ox + (plZ (gPlayer h) - dZ d) * oz
  , let beyond h = or [ (shX s - dX d) * ox + (shZ s - dZ d) * oz > 1 | s <- gShots h ] ]

deepDrains = and
  [ waterOver w g deep > 0.8 && waterOver w half deep < 0.7 && waterOver w half deep > 0.2 && waterOver w done deep == 0 && M.lookup i (gDoors done) == Just (DoorState 1 True)
    && side (walks w 60 noInput { inForward = 1 } done { gPlayer = gPlayer g }) > 1 && readSave (show done) == Just done
  | (w, g0, i, d, o@(ox, oz)) <- floods, let g = onBank d o g0, let deep = (dX d, dY d, dZ d)
  , let side h = (plX (gPlayer h) - dX d) * ox + (plZ (gPlayer h) - dZ d) * oz
  , l <- [ l | l <- lvLevers (wCrypt w), leDoor l == i ]
  , let mid v = (fromIntegral (floor (v / cellSize) :: Int) + 0.5) * cellSize, let (lx, lz) = (mid (leX l), mid (leZ l))
  , let pulled = step w 0.05 noInput { inUse = True } g { gPlayer = (gPlayer g) { plX = lx, plY = leY l, plZ = lz, plYaw = atan2 (leX l - lx) (leZ l - lz) } }
  , let half = walks w 40 noInput pulled, let done = walks w 60 noInput half ]

trapsPlaced, spikesWork, facesWork, trapsAndMonsters, fireAndMonsters, trapsMapped, fallsHurt, blinkCatches :: Bool
trapsPlaced = and
  [ and [ maybe False (\c -> cRoom c < 0 && cStairs c == Nothing && cFloor c == tpY t) (M.lookup n cs) && M.findWithDefault 0 n dist >= 6 && length (nextTo cs n) == 2
          && M.findWithDefault 1 (nodeAt cs (tpX t, tpY t, tpZ t)) (M.fromListWith (+) [ (nodeAt cs (tpX u, tpY u, tpZ u), 1 :: Int) | u <- ts ]) == 1
          && and [ abs (dX d - tpX t) + abs (dZ d - tpZ t) > 2.6 || abs (dY d - tpY t) > 2 | d <- V.toList (lvDoors lv) ]
          -- The fire has a clear way, all the way from the wall.
          && case tpMake t of
               Spikes -> True
               Spitter x y z _ -> and [ not (lvSolid lv (x + (tpX t - x) * k) (y + (tpY t + 1.2 - y) * k) (z + (tpZ t - z) * k)) | i <- [0 .. 40 :: Int], let k = fromIntegral i / 40 ]
                                    && lvSolid lv (x + 0.06 * (x - tpX t)) y (z + 0.06 * (z - tpZ t))
        | t <- ts, let n = nodeAt cs (tpX t, tpY t, tpZ t) ]
    && length ts <= 2 + tier `div` 2
  | (tier, cs, dist, lv, ts) <- crypts ]
    && length [ () | (tier, _, _, _, ts) <- crypts, length ts == 2 + tier `div` 2 ] * 10 > 7 * length crypts
  where
    crypts = [ (tier, cs, reachable cs (plStart p), lv, V.toList (lvTraps lv)) | s <- [1 .. 15], tier <- [0, 5, 9], let c = CryptSpec s tier Fetch (toEnum (s `mod` 6)), let p = cryptPlan c, let cs = plCells p, let lv = buildCrypt c ]

-- | Crypts with nobody in them, and the traps in them with the way through.
traps :: [(World, Game, Int, Trap, (Float, Float))]
traps =
  [ (w, (inCrypt w g0) { gMobs = M.empty, gItems = M.empty, gDoors = M.empty }, i, t, if lvSolid (wCrypt w) (tpX t + cellSize) (tpY t + 1) (tpZ t) then (0, 1) else (1, 0))
  | n <- [0 .. 19], let g0 = afterStory { gJobsOffered = n, gJob = Just (jobOnOffer afterStory { gJobsOffered = n }) }, let w = worldFor world g0
  , (i, t) <- zip [0 ..] (V.toList (lvTraps (wCrypt w))) ]

-- | The player some way before a trap, facing over it.
beforeTrap :: Float -> Trap -> (Float, Float) -> Game -> Game
beforeTrap far t (ox, oz) g = g { gPlayer = (gPlayer g) { plX = tpX t - far * ox, plY = tpY t, plZ = tpZ t - far * oz, plYaw = atan2 ox oz, plPitch = 0 } }

vigour :: Game -> Float
vigour = plHealth . gPlayer

spikesWork = length cases > 4 && and
  [ vigour (walks w 30 ahead near') < vigour g && set (walks w 30 ahead near')
    && vigour (walks w 14 ahead { inRun = True } near') == vigour g && set (walks w 14 ahead { inRun = True } near')
    && not (set (walks w 14 ahead { inRun = True } (step w 0.05 ahead { inRun = True, inJump = True } near'))) && vigour still < vigour g
    -- Whoever stays there is not caught again until they have been off it.
    && vigour (walks w 200 noInput still) == vigour still && M.lookup i (gTraps (walks w 90 noInput still { gPlayer = gPlayer near' })) == Just rearm
    && readSave (show still) == Just still
  | (w, g, i, t, o) <- cases, let near' = beforeTrap 1.2 t o g, let set h = M.member i (gTraps h), let still = walks w 14 noInput (beforeTrap 0 t o g) ]
  where
    cases = [ c | c@(_, _, _, t, _) <- traps, tpMake t == Spikes ]
    ahead = noInput { inForward = 1 }

facesWork = length cases > 4 && and
  [ vigour (walks w 60 noInput on) < vigour g && vigour (walks w 60 noInput { inForward = 0, inGuard = True } guarded) > vigour (walks w 60 noInput on)
    && vigour (walks w 12 noInput { inForward = -1, inRun = True } on) == vigour g && not (null (gShots (walks w 8 noInput on)))
  | (w, g, _, t, (fx, fz)) <- [ (w, g, i, t, (fx, fz)) | (w, g, i, t, _) <- cases, Spitter fx _ fz _ <- [tpMake t] ]
  , let on = (beforeTrap 0 t (0, 1) g) { gGuard = gGuard g }
  , let guarded = on { gPlayer = (gPlayer on) { plYaw = atan2 (fx - tpX t) (fz - tpZ t) } } ]
  where cases = [ c | c@(_, _, _, t, _) <- traps, tpMake t /= Spikes ]

trapsAndMonsters = and
  [ M.null (gTraps (walks w 60 noInput g')) && (tpMake t /= Spikes || any ((< 500) . mbHealth) (cryptMobs (walks w 12 noInput g' { gTraps = M.fromList [(i, 0)] })))
  | (w, g, i, t, o) <- traps, let far = beforeTrap 2.4 t o g
  , let g' = far { gMobs = M.fromList [(Crypt, [(mobOn (wCrypt w) LGhoul (tpX t) (tpZ t) 500 0 (Striking 999)) { mbY = tpY t }])] } ]

-- | Somebody stands on a plate, with a monster halfway to the face.
fireAndMonsters = length cases > 4 && and
  [ and [ health (end l) < 500 && vigour (end l) == vigour g && null (gShots (end l)) && skill (end l) == skill g | l <- [LSkeleton, LGhoul, LWraith] ++ [ LRat | ground == tpY t ] ]
    -- It goes on over the dead.
    && vigour (after LGhoul Dead) < vigour g
    && health (end LIronbound) == 500 && any mbCharged (cryptMobs (end LIronbound)) && vigour (end LIronbound) == vigour g
    -- What a sorcerer throws still passes its own side.
    && health tame == 500 && vigour tame < vigour g
  | (w, g, _, t, _) <- traps, Spitter fx _ fz _ <- [tpMake t]
  , let on = beforeTrap 0 t (0, 1) g
  , let mx = (tpX t + fx) / 2, let mz = (tpZ t + fz) / 2, let ground = lvFloor (wCrypt w) mx (tpY t + 1) mz
  , let among l st = on { gMobs = M.fromList [(Crypt, [(mobOn (wCrypt w) l mx mz 500 0 st) { mbY = ground }])] }
  , let after l st = walks w 60 noInput (among l st), let end l = after l (Striking 999)
  , let tame = walks w 52 noInput (noTrapFire (walks w 8 noInput (among LGhoul (Striking 999)))) ]
  where
    cases = [ () | (_, _, _, t, _) <- traps, tpMake t /= Spikes ]
    health = sum . map mbHealth . cryptMobs
    skill = plDestruction . gPlayer
    noTrapFire g = g { gShots = [ s { shWild = False } | s <- gShots g ] }

trapsMapped = and [ not (trapKnown g i) && trapKnown (walks w 5 noInput (beforeTrap 0 t o g)) i && trapKnown (walks w 200 noInput (walks w 5 noInput (beforeTrap 0 t o g)) { gPlayer = gPlayer g }) i
                    && trapKnown g { gPlayer = (gPlayer g) { plSight = True } } i | (w, g, i, t, o) <- take 6 traps ]

-- | Health lost by dropping from some height in a hall, in steps of some length.
dropped :: Float -> (Player -> Player) -> Float -> Float
dropped dt f h = plHealth (gPlayer g) - vigour (iterate (step upstairs dt noInput) g !! ceiling (2 / dt))
  where g0 = standAt (10, 2, 0) start
        g = g0 { gPlayer = f ((gPlayer g0) { plY = plY (gPlayer g0) + h }) }

fallsHurt = dropped 0.02 id 1 == 0 && dropped 0.02 id 2.5 == 0 && dropped 0.02 id 4.5 > 4 && dropped 0.02 id 4.5 < 15 && dropped 0.02 id 6 > dropped 0.02 id 4.5 + 5
  && abs (dropped 0.01 id 5 - dropped 0.05 id 5) < 1.5
  && dropped 0.02 (\p -> p { plAthletics = 90 }) 4.5 < dropped 0.02 id 4.5 - 4
  && dropped 0.02 (\p -> p { plArmour = Plate }) 4.5 == dropped 0.02 id 4.5

blinkCatches = gBlink caught > 0 && vigour (walks upstairs 30 noInput caught) == vigour falling
  where
    g0 = standAt (10, 2, 0) start
    falling = iterate (step upstairs 0.02 noInput) g0 { gPlayer = (gPlayer g0) { plY = plY (gPlayer g0) + 6 } } !! 48
    caught = step upstairs 0.02 noInput { inBlink = True } falling

storeysKeepApart = and [ found 0 && not (found h) && hit 0 && not (hit h) && burnt 0 && not (burnt h) && met 0 && not (met h) | h <- [-4.5, 4.5] ]
    && and [ shut 0 && shut 2 && shut (-0.5) | d <- take 3 (foldr (:) [] (lvDoors (wCrypt world))), let shut h = blockedAt world (inCrypt world start) (dX d) (dY d + h) (dZ d) ]
    && usable 0 && not (usable 4.5)
    && between (0, 0, 0) (3, 2, 4) == 5 && between (0, 0, 0) (0, 4.5, 0) == 4.5
  where
    g0 = inCrypt world start
    p = gPlayer g0
    found h = plGold (gPlayer (step world 0.05 noInput g0 { gItems = M.fromList [(Crypt, [Item (LootGold 7) (plX p) (plY p + h) (plZ p)])] })) == plGold p + 7
    -- Something that keeps still, so that it stays where it is put.
    raisedBy h l d = let g = facing l d in g { gMobs = M.map (map (\m -> m { mbY = mbY m + h, mbHealth = 500, mbState = Striking 999 })) (gMobs g) }
    hurt = any ((< 500) . mbHealth) . concatMap cryptMobs
    hit h = hurt (swinging 100 (raisedBy h LGhoul 1.5))
    burnt h = hurt (thrown Firebolt (raisedBy h LGhoul 3))
    met h = focusName world g0 { gMobs = M.fromList [(Crypt, [(mobOn (wCrypt world) LElder (plX p) (plZ p + 1) 9 0 Calm) { mbY = plY p + h }])] } == Just "Elder Maerwyn"
    usable h = case foldr (:) [] (lvDoors (wCrypt world)) of
      d : _ -> let (ox, oz) = if dSpansX d then (0, 1.2) else (1.2, 0)
               in focusName world g0 { gMobs = M.empty, gPlayer = p { plX = dX d - ox, plY = dY d + h, plZ = dZ d - oz, plYaw = atan2 ox oz } } == Just "Door"
      [] -> False

-- | The world with the crypt from "Trial" in it.
upstairs :: World
upstairs = world { wCrypt = buildPlan (wSpec world) trial }

-- | A cell of each part of that crypt.
storeyPlaces :: [Node]
storeyPlaces = [(3, 3, 0), (10, 2, 0), (7, 8, 0), (7, 11, 0), (12, 2, 1), (7, 8, 1), (7, 11, 1)]

placeIn :: Node -> Place
placeIn n@(x, z, _) = let (a, b) = middle (x, z) in (a, maybe 0 cFloor (M.lookup n (plCells trial)), b)

-- | The player in that crypt, alone and with every door open.
standAt :: Node -> Game -> Game
standAt n g = g { gArea = Crypt, gMobs = M.empty, gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z }, gDoors = M.fromList [ (i, DoorState 1 True) | (i, _) <- zip [0 ..] (foldr (:) [] (lvDoors (wCrypt upstairs))) ] }
  where (x, y, z) = placeIn n

-- | The same, with a creature somewhere.
withOne :: Node -> Look -> Node -> MobState -> Game
withOne q l n st = (standAt q start) { gMobs = M.fromList [(Crypt, [Mob l x y z 500 0 0 False [] 0 nobody st])] } where (x, y, z) = placeIn n

afterwards :: Int -> Game -> [Game]
afterwards n = take n . iterate (immortal . step upstairs 0.05 noInput)

storeysCrossed, detoursTaken, storeysWalked, ledgesDrop, storeysHunted, storeysHide, galleriesSee, floorsStopBolts, floorsStopLight :: Bool
-- With one door on the shortest way shut, the way found is through others if
-- there are any, and leads up to the shut one if not.
detoursTaken = length results > 30 && and results && or [ True | (_, True) <- cases ]
  where
    results = map fst cases
    cases = [ (if else' then through (follows shutOne) && i `notElem` follows' shutOne else near2' (last' (follows shutOne)) d < 8, else')
            | s <- [1 .. 12], let c = CryptSpec s 5 Fetch (toEnum (s `mod` 6)), let lv = buildCrypt c, let cs = plCells (cryptPlan c), (i, d) <- take 4 (zip [0 ..] (foldr (:) [] (lvDoors lv)))
            , let n = nodeAt cs (dX d, dY d, dZ d), [a, b] <- [nextTo cs n], let shutOne = (== i)
            , let else' = M.member b (reachable (M.delete n cs) a)
            , let at q@(x, z, _) = let (u, v) = middle (x, z) in (u, maybe 0 cFloor (M.lookup q cs), v)
            , let follows f = take 60 (iterate (\q -> lvWay lv f q (at b)) (at a)), let follows' f = [ j | q <- follows f, (j, e) <- zip [0 ..] (foldr (:) [] (lvDoors lv)), nodeAt cs q == nodeAt cs (dX e, dY e, dZ e) ]
            , let through = elem (at b) ]
    near2' (x, _, z) d = near2 (x, z) (dX d, dZ d)
    last' = foldr1 (\_ q -> q)

-- In generated crypts, between rooms that lie one over the other. A few give up,
-- as they do when the way round takes them 26 metres off.
storeysCrossed = length arrived > 20 && and [ came || wentOff | (came, wentOff) <- arrived ] && length (filter (not . fst) arrived) < 6
  where
    arrived = [ (or [ distance (mobAt m) g < 2 | g <- run, m <- cryptMobs g ], or [ distance (mobAt m) g > 25.9 | g <- run, m <- cryptMobs g ])
              | (w, g0) <- cases, let run = take 1200 (iterate (immortal . step w 0.05 noInput) g0) ]
    cases = [ (w, g) | s <- [21 .. 28], t <- [1, 5, 9], let c = CryptSpec s t Fetch (toEnum (s `mod` 6)), let w = world { wCrypt = buildCrypt c, wSpec = c }, let pl = cryptPlan c, let cs = plCells pl
            , (a, b) <- take 2 [ (p, q) | (_, Chamber x z k _ _) <- plRooms pl, (_, Chamber x' z' j _ _) <- plRooms pl, abs (k - j) == 1, abs (x - x') + abs (z - z') < 9
                                        , let p = (x, z, k), let q = (x', z', j), M.member p cs, M.member q cs, M.findWithDefault 999 q (reachable cs p) < 22 ]
            , let at n@(x, z, _) = let (i, l) = middle (x, z) in (i, maybe 0 cFloor (M.lookup n cs), l), let (x, y, z) = at a, let (x', y', z') = at b
            , let g = start { gArea = Crypt, gPlayer = (gPlayer start) { plX = x, plY = y, plZ = z }, gDoors = M.fromList [ (i, DoorState 1 True) | (i, _) <- zip [0 ..] (foldr (:) [] (lvDoors (wCrypt w))) ]
                            , gMobs = M.fromList [(Crypt, [Mob LGhoul x' y' z' 500 0 0 False [] 0 nobody Hunting])] } ]
storeysWalked = connected trial && null [ () | q <- [(8, 4, 0), (9, 4, 0), (10, 4, 0)], (_, 5, _) <- nextTo (plCells trial) q ]
    && and [ distance (placeIn b) (follow upstairs trial b ((< 0.4) . distance (placeIn b)) shut) < 0.4
           | a <- storeyPlaces, b <- storeyPlaces, a /= b, let shut = (standAt a start) { gDoors = M.empty } ]
ledgesDrop = and [ plY (landed z) < 0.01 && plX (landed z) < 11 * cellSize - 2 | z <- [1, 2, 3] ]
  where landed z = gPlayer (iterate (act upstairs noInput { inForward = 1 }) (let g = standAt (12, z, 1) start in g { gPlayer = (gPlayer g) { plYaw = -pi / 2 } }) !! 50)
storeysHunted = and [ minimum [ distance (mobAt m) g | g <- run, m <- cryptMobs g ] < 1.9 && and (zipWith gently run (drop 1 run))
                    | (q, n) <- [((10, 2, 0), (12, 2, 1)), ((12, 2, 1), (10, 2, 0)), ((3, 3, 0), (4, 8, 1)), ((4, 8, 1), (3, 3, 0)), ((7, 8, 0), (7, 8, 1)), ((7, 8, 1), (7, 8, 0))]
                    , l <- [LGhoul, LRat], let run = afterwards 700 (withOne q l n Hunting) ]
  where gently a b = and [ abs (mbY m - mbY m') <= climb | (m, m') <- zip (cryptMobs a) (cryptMobs b) ]
storeysHide = and
  [ all ((== [Calm]) . map mbState . cryptMobs) run && not (any (inDanger upstairs) run) && all ((== 0) . gHurt) (run ++ afterwards 30 (withOne q l n Hunting))
  | (q, n) <- [((7, 8, 0), (7, 8, 1)), ((7, 8, 1), (7, 8, 0)), ((7, 11, 0), (7, 11, 1)), ((7, 11, 1), (7, 11, 0))], l <- [LGhoul, LWraith, LMimic], let run = afterwards 200 (withOne q l n Calm) ]
galleriesSee = and [ seen q n && any ((/= [Calm]) . map mbState . cryptMobs) (afterwards 10 (withOne q LGhoul n Calm)) && wounded (aimed 0.05 q n) | (q, n) <- [((8, 2, 0), (12, 2, 1)), ((12, 2, 1), (8, 2, 0))] ]
    && not (seen (7, 8, 0) (7, 8, 1)) && not (seen (7, 11, 1) (7, 11, 0)) && not (seen (10, 2, 0) (7, 8, 1))
  where seen q n = sightline upstairs (standAt q start) (headAt (placeIn q)) (headAt (placeIn n))
floorsStopBolts = and [ not (wounded (aimed dt q n)) | dt <- [0.016, 0.05], (q, n) <- [((7, 8, 0), (7, 8, 1)), ((7, 8, 1), (7, 8, 0)), ((7, 11, 1), (7, 11, 0)), ((6, 8, 1), (7, 8, 0))] ]
    && and [ not (wounded [ g | g <- take 40 (iterate (step world 0.05 noInput) (inPlaces (dY d) (dX d - 2 * ox, dZ d - 2 * oz) [(LGhoul, (dX d + ox, dZ d + oz), Frozen 99)])
                                                                   { gShots = [Shot (dX d - s * ox) (dY d + 1.2) (dZ d - s * oz) (13 * ox) 0 (13 * oz) shotLife False Firebolt 0 Crypt True] }) ])
           | d <- V.toList (lvDoors (wCrypt world)), hinged d, let (ox, oz) = if dSpansX d then (0, 1) else (1, 0), s <- [0.5, 0.6 .. 1.1] ]

-- The room at the north end of the upper storey is lit the same with or without
-- the lower one, although some torches burn right below it.
floorsStopLight = not (null lit) && and [ not (null (glow s trial)) && glow s trial == glow s upper | s <- lit ]
  where
    lit = [ s | s <- [1 .. 20], or [ True | Prop (STorch _) _ y z _ _ <- lvPropsNear (built s trial) 0 0 99, y < 3, z > 10 * cellSize ] ]
    upper = trial { plCells = M.filterWithKey (\(_, _, k) _ -> k == 1) (plCells trial) }
    built s = buildPlan (wSpec world) { csSeed = s }
    glow s pl = S.fromList [ (x, y, z, l) | c <- lvChunksNear (built s pl) 0 0 99, let d = chData c, i <- [0, 6 .. U.length d - 6]
                           , let x = d U.! i; y = d U.! (i + 1); z = d U.! (i + 2); l = d U.! (i + 5), y == 3 * flightRise, z > 10.5 * cellSize ]

-- | A bolt on its way from someone's head in the trial crypt to a creature.
aimed :: Float -> Node -> Node -> [Game]
aimed dt q n = take (ceiling (2 / dt)) (iterate (step upstairs dt noInput) (withOne q LGhoul n (Frozen 99)) { gShots = [Shot x y z (13 * dx / d) (13 * dy / d) (13 * dz / d) shotLife False Firebolt 0 Crypt True] })
  where (x, y, z) = headAt (placeIn q); (x', y', z') = placeIn n
        (dx, dy, dz) = (x' - x, y' + 1 - y, z' - z); d = sqrt (dx * dx + dy * dy + dz * dz)

wounded :: [Game] -> Bool
wounded gs = case gs of g : _ -> any (/= healths g) (map healths gs); [] -> False
  where healths = map mbHealth . cryptMobs

shopWorks = owned (buy SteelSword 70) == (SteelSword, 0) && owned (buy SteelSword 69) == (IronSword, 69)
    && length (choices WeaponRack (buy SilverSword 500)) == length (choices WeaponRack start) - 2
    && plArmour (gPlayer (pick "Plate" 300)) == Plate && plGold (gPlayer (pick "Plate" 300)) == 40
  where
    owned g = (plWeapon (gPlayer g), plGold (gPlayer g))
    buy w gold = buyWeapon w (rich gold)
    pick name gold = choose name (rich gold) { gScreen = Talk "" "" (Just Store) }
    rich gold = start { gPlayer = (gPlayer start) { plGold = gold } }
-- | A longsword or other weapon with some enchantment, freshly made.
charmed :: Weapon -> Maybe Enchantment -> Game -> Game
charmed w e g = let g' = armed w g in g' { gPlayer = (gPlayer g') { plCharms = M.fromList [ (w, Charm k (enchantCharge k)) | Just k <- [e] ] } }

ringedWith :: [Ring] -> Game -> Game
ringedWith rs g = g { gPlayer = (gPlayer g) { plRings = rs, plWorn = rs } }

chargesOf :: Weapon -> Game -> Int
chargesOf w g = maybe (-1) chLeft (charmOn (gPlayer g) w)

-- | Two that cannot die or strike, one behind the other, swung at one way for
-- some seconds: the harm to each, and the game afterwards. The dice are the
-- same whatever the weapon holds.
sweeping :: SwingDir -> Float -> Look -> Weapon -> Maybe Enchantment -> ([Float], Game)
sweeping dir secs l w e = ([ 50000 - mbHealth m | m <- cryptMobs end ], end)
  where
    g = facing l 1.4
    two = g { gMobs = M.map (concatMap (\m -> [ m { mbHealth = 50000, mbState = Striking 9999, mbZ = mbZ m + d } | d <- [0, 0.8] ])) (gMobs g) }
    end = iterate (rested . immortal . step world 0.05 noInput { inSwing = Just dir }) (charmed w e two) !! round (secs / 0.05)
    rested h = h { gPlayer = (gPlayer h) { plFatigue = plMaxFatigue (gPlayer h) } }

flameBurns, reapingSweeps, riposteDoubles, charmsSpend, enchantersStock, enchantersSell, ringsWorn, ringsWork, lastBreathSaves, charmsSaved :: Bool
flameBurns = sum (harm LGhoul (Just Flame)) > 1.3 * sum (harm LGhoul Nothing) && sum (harm LWraith (Just Flame)) > 2 * sum (harm LWraith Nothing)
    -- Drunk through a shut visor, but not through an open one.
    && struck (Striking 9) == (True, 0) && fst (struck (Reeling 9)) == False && snd (struck (Reeling 9)) > 3
  where
    harm l e = fst (sweeping SwingDown 12 l SteelSword e)
    struck st = let run e = until (any ((< 500) . mbHealth) . cryptMobs) (step world 0.02 noInput { inSwing = Just SwingDown }) (charmed SteelSword e (ironAt 1.5 st)); hurt = sum . map mbHealth . cryptMobs
                in (any mbCharged (cryptMobs (run (Just Flame))), hurt (run Nothing) - hurt (run (Just Flame)))
reapingSweeps = near' (others Nothing / others (Just Reaping)) 0.6 && first (Just Reaping) == first Nothing
    -- It adds nothing to any other blow.
    && fst (sweeping SwingDown 10 LGhoul SteelSword (Just Reaping)) == fst (sweeping SwingDown 10 LGhoul SteelSword Nothing)
  where
    others = last . harm; first = take 1 . harm
    harm e = fst (sweeping SwingLeft 8 LGhoul SteelSword e)
    near' a b = abs (a - b) < 0.02 :: Bool
riposteDoubles = near' (blow' 3 (Just Riposte) / blow' 3 Nothing) 2 && blow' 0 (Just Riposte) == blow' 0 Nothing
    && gPoise timed > 2.5 && gPoise held == 0 && gPoise (once 3 (Just Riposte)) == 0 && gPoise (iterate (step world 0.05 noInput) start { gPoise = 3 } !! 61) == 0
  where
    -- One blow, struck with so many seconds chargesOf to follow a block.
    once poise e = until (any ((< 500) . mbHealth) . cryptMobs) (\g -> step world 0.02 noInput { inSwing = Just SwingDown } g { gPoise = poise }) (charmed SteelSword e (struckIn 999 False start))
    blow' poise e = 500 - sum (map mbHealth (cryptMobs (once poise e)))
    near' a b = abs (a - b) < 0.02 :: Bool
    timed = iterate (step world 0.05 noInput { inGuard = True }) (struckIn 0.1 False start) !! 4
    held = iterate (step world 0.05 noInput { inGuard = True }) (struckIn 0.6 False start) !! 14
charmsSpend = spentBy SwingDown Reaping == 0 && spentBy SwingLeft Reaping > 5 && spentBy SwingDown Flame > 5 && spentBy SwingDown Riposte == 0
    -- Once spent it only says so, and does nothing.
    && chargesOf SteelSword worn == 0
    && atWork (gPlayer worn) == Nothing
    && rechargePrice (Charm Flame (enchantCharge Flame)) == 0 && rechargePrice (Charm Flame 0) > rechargePrice (Charm Flame 60) && rechargePrice (Charm Flame 0) < enchantPrice Flame
  where
    spentBy dir e = enchantCharge e - chargesOf SteelSword (snd (sweeping dir 12 LGhoul SteelSword (Just e)))
    worn = snd (sweeping SwingLeft 60 LGhoul SteelSword (Just Reaping))
enchantersStock = length [ () | (Enchanter, _, _) <- serviceDoors ] == length places && length places == 7
    && and [ null (enchantsSold t) && null (ringsSold t) | t <- towns, not (hasEnchanter t) ]
    && and [ length (ringsSold t) == 2 && length (enchantsSold t) >= 2 | t <- places ]
    && and [ any ((r `elem`) . ringsSold) places | r <- [minBound .. maxBound] ] && and [ any ((e `elem`) . enchantsSold) places | e <- [minBound .. maxBound] ]
    && and [ length opts <= 9 && all ((<= 232) . textWidth . ("9. " ++) . fst) opts | t <- places, s <- [Enchanter, EnchantMenu, RingCase], w <- [minBound .. maxBound], opts <- [choices s (shabby w (enterRoom (doorIn Enchanter t) start))] ]
    && all ((<= 150) . textWidth . pair) [ (a, b) | a <- [minBound .. maxBound], b <- [minBound .. maxBound], a /= b ]
  where
    places = filter hasEnchanter towns
    pair (a, b) = ringName a ++ ", " ++ ringName b
    -- Everything it could be asked to recharge.
    shabby w g = g { gPlayer = (gPlayer g) { plWeapon = w, plPack = [minBound .. maxBound], plCharms = M.fromList [ (v, Charm Flame 0) | v <- [minBound .. maxBound] ] } }
enchantersSell = fmap chKind (charmOn (gPlayer enchanted) SilverSword) == Just Riposte && gold enchanted == 5000 - enchantPrice Riposte && chargesOf SilverSword enchanted == enchantCharge Riposte
    && fmap chKind (charmOn (gPlayer again) SilverSword) == Just Flame && M.size (plCharms (gPlayer again)) == 1
    && chargesOf SilverSword (choose "Recharge your" (at' tired)) == enchantCharge Riposte && gold (choose "Recharge your" (at' tired)) == gold tired - rechargePrice (Charm Riposte 10)
    && [ chargesOf w both | w <- [SilverSword, IronMace] ] == [enchantCharge Riposte, enchantCharge Flame]
    && plRings (gPlayer ringed) == [ring] && plWorn (gPlayer ringed) == [ring] && gold ringed == 5000 - ringPrice ring && ringName ring `notElem` map (take (length (ringName ring)) . fst) (choices RingCase ringed)
    && plRings (gPlayer (buyRing (rich 10))) == []
  where
    city = case [ t | t <- towns, tnKind t == City ] of t : _ -> t; [] -> home
    ring = case ringsSold city of r : _ -> r; [] -> Feather
    rich n = armed SilverSword (enterRoom (doorIn Enchanter city) start { gPlayer = (gPlayer start) { plGold = n } })
    at' g = g { gScreen = Talk "" "" (Just Enchanter) }
    gold = plGold . gPlayer
    enchanted = choose "Riposte" (choose "Enchant your" (at' (rich 5000)))
    again = choose "Flame" (choose "Enchant your" (at' enchanted))
    tired = enchanted { gPlayer = (gPlayer enchanted) { plCharms = M.fromList [(SilverSword, Charm Riposte 10)] } }
    both = choose "Recharge all" (at' tired { gPlayer = (gPlayer tired) { plPack = [SilverSword, IronMace], plCharms = M.fromList [(SilverSword, Charm Riposte 10), (IronMace, Charm Flame 0)] } })
    buyRing g = choose (ringName ring) (choose "Look at the rings" (at' g))
    ringed = buyRing (rich 5000)
ringsWorn = map (plWorn . gPlayer) [press 1 owner, press 2 (press 1 owner), full, press 1 full, press 4 (press 1 full), press 9 full] == [[LongStep], [LongStep, Feather], [LongStep, Feather], [Feather], [Feather, LastBreath], [LongStep, Feather]]
    && gScreen owner == Rings && gScreen (key noInput { inSpell = True } owner) == Inventory && gScreen (key noInput { inBack = True } owner) == Playing
    -- Not in a fight, even with the clock stopped.
    && plWorn (gPlayer (press 1 hunted)) == []
  where
    key = step world 0.01
    press n = key noInput { inChoice = Just n }
    owner = key noInput { inSpell = True } (key noInput { inInventory = True } start { gMobs = M.empty, gPlayer = (gPlayer start) { plRings = [minBound .. maxBound] } })
    full = press 3 (press 2 (press 1 owner))
    hunted = let g = struckIn 9 False start in g { gScreen = Rings, gPlayer = (gPlayer g) { plRings = [LongStep] } }
ringsWork = fell [Feather] == 0 && fell [] > 4
    && and [ not (M.member i (gTraps (light [Feather]))) && M.member i (gTraps (light [])) | (w, g, i, t, o) <- take 6 traps, let light rs = iterate (step w 0.05 noInput { inForward = 1 }) (beforeTrap 1.2 t o (ringedWith rs g)) !! 14 ]
    && abs (blinked [LongStep] - blinked [] - 3) < 0.15
    && abs (tired [Bulwark] / tired [] - 0.5) < 0.02
  where
    fell rs = let g = ringedWith rs (standAt (10, 2, 0) start); high = g { gPlayer = (gPlayer g) { plY = plY (gPlayer g) + 6 } } in vigour high - vigour (walks upstairs 60 noInput high)
    blinked rs = let g = ringedWith rs (onRoad 9 []) in near (plX (gPlayer g), plZ (gPlayer g)) (blink 1 0 g)
    -- Just the step in which the blow lands, on the same dice.
    tired rs = maximum (0 : [ plFatigue (gPlayer a) - plFatigue (gPlayer b) | k <- [0 .. 5], let gs = take 20 (iterate (step world 0.05 noInput { inGuard = True }) (ringedWith rs (struckIn 0.6 False start { gRolls = k }))), (a, b) <- zip gs (drop 1 gs) ])
lastBreathSaves = gScreen saved == Playing && plDim (gPlayer saved) && plHealth (gPlayer saved) == 0.5 * plMaxHealth (gPlayer saved)
    -- Whoever was about to strike is thrown back, but not those further off, or the dead.
    && map reeling (cryptMobs crowd) == [True, True, False, False]
    && gScreen (dying saved) == Slain && gScreen (dying (ringedWith [Bulwark] start)) == Slain && gScreen (dying pocketed) == Slain
    && plDim (gPlayer relit) == False && plGold (gPlayer relit) == 50 && gScreen (dying relit) == Playing
    && "Relight Last Breath" `notElem` map (take 19 . fst) (choices Temple start)
  where
    dying g = step world 0.01 noInput (g { gMobs = M.empty, gPlayer = (gPlayer g) { plHealth = 0 } })
    saved = dying (ringedWith [LastBreath] start)
    reeling m = case mbState m of Reeling _ -> True; _ -> False
    crowd = let g = ringedWith [LastBreath] (facing LGhoul 1.5); p = gPlayer g
            in step world 0.01 noInput g { gPlayer = p { plHealth = 0 }, gMobs = M.fromList [(Crypt, [ mobOn (wCrypt world) LGhoul (plX p + x) (plZ p + z) 30 0 st | (x, z, st) <- [(0, 1.5, Winding 0.3), (0.9, 1.5, Hunting), (0, 7, Hunting), (-0.9, 1.5, Dead)] ])] }
    pocketed = let g = ringedWith [LastBreath] start in g { gPlayer = (gPlayer g) { plWorn = [] } }
    relit = choose "Relight Last Breath" saved { gScreen = Talk "" "" (Just Temple), gPlayer = (gPlayer saved) { plGold = 300 } }
charmsSaved = readSave (show rich) == Just rich && fmap (\g -> g { gPoise = 0 }) (readSave before) == Just start && before /= show start
  where
    rich = ringedWith [Feather, LastBreath] (charmed SilverMace (Just Reaping) start) { gPoise = 1.5 }
    before = cut "gPoise = 0.0, " (cut "plCharms = fromList [], plRings = [], plWorn = [], plDim = False, " (show start))
    cut field t | take (length field) t == field = drop (length field) t
    cut field (c : t) = c : cut field t
    cut _ [] = []

optionsFit = and [ length opts <= 9 && all ((<= 232) . textWidth . ("9. " ++) . fst) opts | s <- [Tavern, Store, WeaponRack, Temple], w <- [minBound .. maxBound], let opts = choices s (armed w start) ]

-- | Go through the store's menus for a weapon.
buyWeapon :: Weapon -> Game -> Game
buyWeapon w g = choose (weaponName w) (choose "Look at the weapons" g { gScreen = Talk "" "" (Just Store) })

-- | Holding a weapon, with nothing else in the pack.
armed :: Weapon -> Game -> Game
armed w g = g { gPlayer = (gPlayer g) { plWeapon = w, plPack = [w] } }

-- | Average damage of landed blows on a monster that never dies or fights back.
blow :: Weapon -> Look -> Float
blow w l = sum hits / max 1 (fromIntegral (length hits))
  where
    g = facing l 1.5
    tough = armed w g { gMobs = M.map (map (\m -> m { mbHealth = 5000, mbState = Striking 9999 })) (gMobs g) }
    healths = map (sum . map mbHealth . cryptMobs) (swinging 4000 tough)
    hits = [ a - b | (a, b) <- zip healths (drop 1 healths), a > b ]

damageTypesMatter = blow IronMace LSkeleton > 1.5 * blow IronSword LSkeleton && blow IronSword LSkeleton > blow IronDagger LSkeleton
    && blow IronSword LGhoul > blow IronMace LGhoul
    && perSecond IronDagger LWolf > perSecond IronSword LWolf && perSecond IronMace LSkeleton > perSecond IronSword LSkeleton
    && [ damageType w | w <- [IronSword, IronMace, IronDagger] ] == [Slashing, Bludgeoning, Piercing]
  where perSecond w l = blow w l / swingTime w

weaponsSwitch = all works [Playing, Inventory] && gScreen opened == Inventory && gScreen (key noInput { inInventory = True } opened) == Playing
    && map cuSound (cuesBetween world owner (press 2 owner)) == [Equip]
  where
    key i = step world 0.01 i
    opened = key noInput { inInventory = True } owner
    owner = start { gPlayer = (gPlayer start) { plPack = [IronSword, SteelMace] } }
    press n = key noInput { inChoice = Just n }
    works s = map (plWeapon . gPlayer) [mace, press 1 mace, press 3 mace] == [SteelMace, IronSword, SteelMace]
        && gScreen mace == s && carried (gPlayer mace) == [IronSword, SteelMace]
      where mace = press 2 owner { gScreen = s }
packGrows = carried (gPlayer both) == [IronSword, SteelMace, SilverDagger] && plWeapon (gPlayer both) == SilverDagger
    && null [ () | (t, _) <- choices WeaponRack both, w <- [IronSword, IronMace, SteelMace, IronDagger, SteelDagger, SilverDagger], take (length (weaponName w)) t == weaponName w ]
    && "Look at the weapons" `notElem` map fst (choices Store start { gPlayer = (gPlayer start) { plPack = [SilverSword, SilverMace, SilverDagger] } })
    && readSave (show both) == Just both
  where both = buyWeapon SilverDagger (buyWeapon SteelMace start { gPlayer = (gPlayer start) { plGold = 500 } })
swingsCommit = plWeapon (gPlayer (step world 0.01 noInput { inChoice = Just 2 } mid)) == IronSword && gSwing mid /= Nothing
  where mid = step world 0.01 noInput { inSwing = Just SwingUp } start { gPlayer = (gPlayer start) { plPack = [IronSword, IronMace] } }

-- The same dice are rolled each time, so only the gear differs.
gearHelps = and [ increasing [ dealt w | m <- [Iron, Steel, Silver], w <- [minBound .. maxBound], weaponMake w == (k, m) ] | k <- [Sword, Mace, Dagger] ]
    && increasing (reverse [ taken a | a <- [minBound .. maxBound] ])
  where
    increasing xs = and (zipWith (<) xs (drop 1 xs)) && take 1 xs > [0]
    wearing w a g = g { gPlayer = (gPlayer g) { plWeapon = w, plArmour = a } }
    run inp n g = iterate (step world 0.05 inp) g !! n
    tough g = g { gMobs = M.map (map (\m -> m { mbHealth = 500, mbState = Striking 999 })) (gMobs g) }
    dealt w = sum [ 500 - mbHealth m | m <- cryptMobs (run noInput { inSwing = Just SwingUp } 200 (tough (wearing w Clothes (facing LGhoul 1.5)))) ]
    taken a = let g = wearing IronSword a (facing LRat 1.5); sturdy = g { gPlayer = (gPlayer g) { plHealth = 900, plMaxHealth = 900 } }
              in 900 - plHealth (gPlayer (run noInput 200 sturdy))
-- | Drink some potions at once, and wait.
potionsHeal :: Bool
potionsHeal = gained 1 0.1 < 2 && about (potionStrength / 2) (gained 1 (whole / 2)) && about potionStrength (gained 1 (whole + 1)) && about potionStrength (gained 1 (3 * whole))
    && about (gained 1 (whole / 2)) (gained 3 (whole / 2)) && about (3 * potionStrength) (gained 3 (3 * whole + 1))
    -- Never past the brim, and nothing is left over after a night's sleep.
    && plHealth (gPlayer (after 3 (3 * whole) 180)) == 200 && plHealing (gPlayer slept) == 0 && plHealing (gPlayer (after 1 0.1 20)) > 0
  where
    whole = potionStrength / healingPace
    about a b = abs (a - b) < 1
    gained n t = plHealth (gPlayer (after n t 20)) - 20
    after :: Int -> Float -> Float -> Game
    after n t h = iterate (step world 0.05 noInput) (iterate (step world 0.001 noInput { inDrink = True }) (hurt h) !! n) !! round (t / 0.05)
    hurt h = start { gMobs = M.empty, gPlayer = (gPlayer start) { plHealth = h, plMaxHealth = 200, plPotions = 3 } }
    slept = step world 0.01 noInput { inChoice = Just 1 } (after 3 0.1 20) { gScreen = Talk "" "" (Just Tavern) }

restWorks = plGold p == 12 && plHealth p == plMaxHealth p && gClock g == 1440 + 420
  where
    g = step world 0.01 noInput { inChoice = Just 1 } hurt { gScreen = Talk "" "" (Just Tavern) }
    hurt = start { gPlayer = (gPlayer start) { plHealth = 5 } }
    p = gPlayer g
nightRestWorks = and [ gClock g == wake && isNight g && plGold p == 12 && plHealth p == plMaxHealth p
                     | (now, wake) <- [(9, 21 * 60), (23, 1440 + 21 * 60), (26, 1440 + 21 * 60)], let g = restAt now, let p = gPlayer g ]
  where restAt hour = step world 0.01 noInput { inChoice = Just 2 } start { gClock = hour * 60, gPlayer = (gPlayer start) { plHealth = 5 }, gScreen = Talk "" "" (Just Tavern) }

cryptMobs :: Game -> [Mob]
cryptMobs = M.findWithDefault [] Crypt . gMobs

badWaves :: [(Sound, Float, Float, Float)]
badWaves = [ (s, peak, rms, edge) | s <- [minBound .. maxBound], let w = wave s
           , let peak = U.maximum (U.map abs w), let rms = sqrt (U.sum (U.map (^ (2 :: Int)) w) / fromIntegral (U.length w))
           , let edge = if isBed s then abs (U.last w - U.head w) else max (abs (U.head w)) (abs (U.last w))
           , not (peak > 0.3 && peak <= 1 && rms > 0.02 && edge < (if isBed s then 0.1 else 0.01)) ]

-- | Everything heard while playing out some steps.
heard :: Input -> Int -> Game -> [Cue]
heard inp n g = concat [ cuesBetween world a (step world 0.05 inp a) | a <- take n (iterate (immortal . step world 0.05 inp) g) ]

missingCues :: [(String, Sound)]
missingCues =
  [ (name, s) | (name, cues, expected) <- cases, s <- expected, s `notElem` map cuSound cues ]
  ++ [ ("a waiting mimic", s) | s <- map cuSound (heard noInput 200 (facing LMimic 2.4)), s == MimicSnarl ]
  ++ [ ("a spell drunk", s) | s <- map cuSound (heard noInput 30 (step world 0.05 noInput { inCast = True } (ironAt 3 Hunting))), s == FireBurst ]
  ++ [ (name, s) | (name, cues, s) <- works, s `notElem` map cuSound cues ]
  ++ [ ("standing still", s) | s <- map cuSound (heard noInput 40 start) ]
  where
    -- What a crypt's machinery sounds like, close by.
    works =
      [ ("opening", opened c, s) | (cs, s) <- [(portcullises, BarsRise), (secretDoors, StoneGrind), (floods, WaterDrains)], c <- take 2 cs ]
      ++ [ ("pulling a lever", cuesBetween w g (step w 0.05 noInput { inUse = True } g), LeverClunk)
         | (w, g0, _, _, _) <- take 2 portcullises, l <- take 1 (lvLevers (wCrypt w)), let mid v = (fromIntegral (floor (v / cellSize) :: Int) + 0.5) * cellSize
         , let g = g0 { gPlayer = (gPlayer g0) { plX = mid (leX l), plY = leY l, plZ = mid (leZ l), plYaw = atan2 (leX l - mid (leX l)) (leZ l - mid (leZ l)) } } ]
      ++ concat [ [("a trap", heard' w 20 g, TrapClick)] ++ [ ("spikes", heard' w 20 g, SpikesRise) | tpMake t == Spikes ] ++ [ ("a face", heard' w 20 g, CastFire) | tpMake t /= Spikes ]
                | (w, g0, _, t, o) <- take 6 traps, let g = beforeTrap 0 t o g0 ]
      ++ [ ("wading", concat [ cuesBetween w a (step w 0.05 noInput { inForward = 1 } a) | a <- take 20 (iterate (step w 0.05 noInput { inForward = 1 }) (onBank d o g)) ], StepWater) | (w, g, _, d, o) <- take 2 floods ]
      ++ [ ("a hard landing", concat [ cuesBetween upstairs a (step upstairs 0.05 noInput a) | a <- take 30 (iterate (step upstairs 0.05 noInput) g { gPlayer = (gPlayer g) { plY = plY (gPlayer g) + 6 } }) ], Landing) | g <- [standAt (10, 2, 0) start] ]
    opened (w, g, i, d, o) = let h = facingDoor 2.5 d o g in cuesBetween w h h { gDoors = M.fromList [(i, DoorState 0.01 True)] }
    heard' w n g = concat [ cuesBetween w a (step w 0.05 noInput a) | a <- take n (iterate (step w 0.05 noInput) g) ]
    cases =
      [ ("walking outside", heard noInput { inForward = 1 } 40 start, [StepDirt])
      , ("walking inside", heard noInput { inForward = 1 } 20 empty, [StepStone])
      , ("killing a rat", heard noInput { inSwing = Just SwingDown } 600 (facing LRat 1.5), [Swing, HitFlesh, RatSqueak, Grunt])
      , ("fighting bones", heard noInput { inSwing = Just SwingUp } 600 (facing LSkeleton 1.5), [HitBone, BoneRattle])
      , ("a ghoul", heard noInput 200 (facing LGhoul 3), [GhoulMoan])
      , ("the lich", heard noInput 200 (place 256 256 0) { gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LLich 256 267 80 0 Hunting])] }, [LichWhisper, CastFire, FireBurst])
      , ("a wolf pack", heard noInput 12000 (onRoad 21 []), [WolfHowl, WolfGrowl])
      , ("a wraith", heard noInput 200 (facing LWraith 2), [WraithSigh])
      , ("a mimic", heard noInput 60 (facing LMimic 1.4), [MimicSnarl])
      , ("a gravecaller", heard noInput 200 (facing LCaller 3), [CallerChant])
      , ("an ironbound", heard noInput 200 (facing LIronbound 3), [IronGroan])
      , ("striking an ironbound", heard noInput { inSwing = Just SwingUp } 200 (ironAt 1.5 Hunting), [HitIron])
      , ("a spell drunk", heard noInput 30 (step world 0.05 noInput { inCast = True } (ironAt 3 Hunting)), [SpellDrunk])
      , ("a firebolt", heard noInput { inCast = True } 1 empty ++ heard noInput 40 (step world 0.05 noInput { inCast = True } empty), [CastFire, FireBurst])
      , ("frostbind", heard noInput { inCast = True } 1 (frosty empty) ++ heard noInput 40 (step world 0.05 noInput { inCast = True } (frosty empty)), [CastFrost, FrostBurst])
      , ("blinking", heard noInput { inBlink = True } 1 (onRoad 9 []), [CastBlink])
      , ("true sight", heard noInput { inCast = True } 1 start { gPlayer = (gPlayer start) { plSpell = TrueSight } }, [CastSight])
      , ("recalling", let g = marking start { gMobs = M.empty } in heard noInput { inChoice = Just 1 } 1 (marking (inCrypt world start) { gMobs = M.empty, gMark = gMark g }), [CastRecall])
      , ("a creature breaking free", heard noInput 2 (facing LRat 5) { gMobs = M.map (map (\m -> m { mbState = Frozen 0.05 })) (gMobs (facing LRat 5)) }, [FrostBurst])
      , ("a held block", heard noInput { inGuard = True } 60 (facing LRat 1.5), [Clang])
      , ("a timed block", heard noInput { inGuard = True } 4 (struckIn 0.1 False start), [Parry])
      , ("drinking", heard noInput { inDrink = True } 1 start, [Drink])
      , ("talking", heard noInput { inUse = True } 1 (place 259 250.4 0), [Page])
      , ("shopping", heard noInput { inChoice = Just 1 } 1 start { gScreen = Talk "" "" (Just Store) }, [Coins, Glass])
      , ("walking on boards", heard noInput { inForward = 1 } 20 (enterRoom (tavernIn home) start), [StepWood])
      , ("walking in a chapel", heard noInput { inForward = 1 } 20 (enterRoom (doorIn Temple home) start), [StepStone])
      , ("entering a tavern", let (x, z, yaw) = outsideOf (tavernIn home) in heard noInput { inUse = True } 1 (place x z (yaw + pi)), [DoorCreak])
      , ("entering the crypt", heard noInput { inUse = True } 1 (place 256 375 0), [Gate])
      , ("a door", heard noInput 60 empty { gDoors = M.fromList [ (i, DoorState 1 False) | i <- [0 .. 20] ] }, [DoorThud])
      , ("dying", cuesBetween world start start { gScreen = Slain }, [Groan])
      , ("victory", cuesBetween world start start { gScreen = Victory }, [Fanfare]) ]
    empty = (facing LRat 0) { gMobs = M.empty }
    place x z yaw = start { gPlayer = (gPlayer start) { plX = x, plZ = z, plY = groundOf (wWilds world) x z, plYaw = yaw } }

placement :: Bool
placement = pan 1 > 0.3 && pan (-1) < -0.3 && loud 1 > loud 4 && loud 4 > loud 9
  where
    -- A rat noticing the player from some offset.
    cue dx dz = let g = start { gMobs = M.insert Wilds [mobOn (wWilds world) LRat (plX (gPlayer start) + dx) (plZ (gPlayer start) + dz) 9 0 Calm] (gMobs start) }
                    g' = g { gMobs = M.map (map (\m -> m { mbState = Hunting })) (gMobs g) }
                in case [ c | c <- cuesBetween world g g', cuSound c == RatSqueak ] of (c : _) -> c; [] -> Cue RatSqueak 0 0 1
    pan dx = cuPan (cue (dx * 3) 1)
    loud d = cuGain (cue 0 d)

mixerWorks :: Bool
mixerWorks = U.all (== 0) silent && power late > power early * 2 && voicesPlaying playing == 24 && voicesPlaying ended == 0
  where
    day s = if s == BedDay then 0.6 else 0
    (silent, _) = mixBlock 1 (const 0) 1000 newMixer
    blocks = take 60 (iterate (mixBlock 1 day 1000 . snd) (mixBlock 1 day 1000 newMixer))
    early = fst (head' blocks); late = fst (last blocks)
    head' xs = case xs of (x : _) -> x; [] -> (U.empty, newMixer)
    power v = sum [ abs (fromIntegral x) | x <- U.toList v ] :: Float
    playing = addCues (replicate 40 (Cue Coins 1 0 1)) newMixer
    ended = snd (mixBlock 1 (const 0) 40000 playing)

-- The soundtrack ------------------------------------------------------------

badScores :: [(String, Int)]
badScores = [ (pieceName p, i) | p <- pieces, let air = airFor p, let bs = barsOf air
            , (i, True) <- (-1, length bs /= length (aiChords air)) : zip [0 ..] [ abs (sum (map fst b) - fromIntegral (aiMetre air)) > 0.001 || any ((<= 0) . fst) b | b <- bs ] ]
  ++ [ (pieceName p, -2) | p <- pieces, any (`notElem` "1234567',-:.|0 ") (aiTune (airFor p)) ]

kinAgree :: Bool
kinAgree = and [ aiChords a == aiChords b && aiMetre a == aiMetre b && aiPace a == aiPace b && aiTonic a == aiTonic b && aiTune a == aiTune b && (aiScale a /= aiScale b) == (l /= Fen)  -- which is as dark as can be already
               | l <- [minBound .. maxBound], let a = airFor (Abroad l Day), let b = airFor (Abroad l Night) ]
  && S.size (S.fromList (map pieceName pieces)) == length pieces
  && S.size (S.fromList [ aiTune (airFor p) | p <- pieces ]) == 5 + 6 + 4

keyKept :: Bool
keyKept = and [ ntPitch n `mod` 12 `elem` scaleOf (airFor p) && ntPitch n >= 24 && ntPitch n <= 100 && ntAt n >= 0 && ntFor n > 0
              | p <- pieces, n <- notesOf p ++ battleOf p, ntWho n < DeepDrum ]
  && and [ null (battleOf p) == inn p && not (null (notesOf p)) | p <- pieces ]
  where inn p = case p of AtInn _ _ -> True; _ -> False

-- | Instruments that sound stronger a quarter of a semitone off than on the note.
sour :: [(Instrument, Int)]
sour = [ (who, p) | who <- [minBound .. Bones], p <- [57, 69, 76], let w = perform (Hall 0 0) 60 44100 0.1 [Note who 0 1.5 p 1]
       , let f = pitchHz p, any (\c -> strength w (f * 2 ** (c / 1200)) >= strength w f) [-25, 25] ]
  where
    strength w f = part cos ^ (2 :: Int) + part sin ^ (2 :: Int)
      where part wave' = sum [ (0.5 - 0.5 * cos (2 * pi * t / 1.5)) * fromIntegral (w U.! (2 * i)) * wave' (2 * pi * f * t) | i <- [0 .. 33074], let t = fromIntegral i / 22050 ] :: Float

-- | A few pieces that have all the instruments between them.
badReels :: [(String, Float, Float, Float)]
badReels = [ (pieceName p, peak, rms, seam) | p <- [Abroad Vale Day, Below Ossuary, Below Mine, AtInn 0 True], let r = reel p, (t, isFight) <- [(rlTune r, False), (rlFight r, True)], not (isFight && null (battleOf p))
           , let v = U.map ((/ 32768) . fromIntegral) t :: U.Vector Float, let peak = U.maximum (U.map abs v)
           , let rms = sqrt (U.sum (U.map (^ (2 :: Int)) v) / fromIntegral (U.length v))
           -- Across the join it moves no faster than it does elsewhere.
           , let seam = maximum [ abs (v U.! k - v U.! (U.length v - 2 + k)) | k <- [0, 1] ]
           , let steepest = U.maximum (U.zipWith (\a b -> abs (a - b)) v (U.drop 2 v))
           , not (peak < 0.9 && rms > 0.05 && rms < 0.15 && seam <= steepest && U.length (rlTune r) `mod` max 1 (U.length (rlFight r)) == 0 && even (U.length t) && rlRest r > 0) ]

musicFits :: Bool
musicFits = musicFor world start == Just (Abroad Vale Day)
  && [ musicFor world start { gClock = 60 * h } | h <- [6, 12, 19, 23, 3] ] == map (Just . Abroad Vale) [Dawn, Day, Dusk, Night, Night]
  && and [ (hourAt t == Night) == isNight start { gClock = t } | t <- [0, 7 .. 2880] ]
  && musicFor world (inCrypt world start) == Just (Below Veldrane)
  && musicFor world inTavern { gClock = 720 } == Just (AtInn 0 False) && musicFor world inTavern { gClock = 1260 } == Just (AtInn 0 True)
  && musicFor world (enterRoom (doorIn Temple home) start) == Just (Abroad Vale Day)
  && fst (musicLevel (enterRoom (doorIn Temple home) start)) < fst (musicLevel start) / 2
  && musicFor world start { gScreen = Slain } == Nothing
  && and [ musicFor world start { gPlayer = (gPlayer start) { plX = tnX t, plZ = tnZ t } } == Just (Abroad (landAt (tnX t) (tnZ t)) Day) | t <- towns ]
  where inTavern = enterRoom (tavernIn home) start

fightsHeard :: Bool
fightsHeard = not (embattled world start) && not (embattled world (inState Calm LRat)) && embattled world (inState Hunting LRat) && not (embattled world (inState Dead LRat))
  && not (embattled world (inState Hunting LWraith)) && embattled world (inState (Winding 0.3) LWraith) && not (embattled world (inState Hunting LRat) { gScreen = Slain })
  where inState s l = let g = facing l 3 in g { gMobs = M.map (map (\m -> m { mbState = s })) (gMobs g) }

conductorWorks :: Bool
conductorWorks = cnPiece vale == Just (Abroad Vale Day)
  && cnPiece (go 3 woods False vale) == cnPiece vale && cnPiece (go 8 woods False vale) == woods
  -- Dithering on a border never adds up to crossing it.
  && cnPiece (iterate (go 3 (Just (Abroad Vale Day)) False . go 4 woods False) vale !! 5) == cnPiece vale
  && cnPiece (go 0.1 (Just (Below Mine)) False vale) == Just (Below Mine) && cnPiece (go 0.1 (Just (Abroad Vale Dusk)) False vale) == Just (Abroad Vale Dusk)
  && cnPiece (go 0.1 Nothing False vale) == Nothing
  && cnHeat vale == 0 && cnHeat (go 0.1 woods True vale) > 0 && cnHeat (go 2 woods False (go 0.1 woods True vale)) > 0 && cnHeat (go 6 woods False (go 0.1 woods True vale)) == 0
  where
    woods = Just (Abroad Woods Day)
    vale = go 0.1 (Just (Abroad Vale Day)) False newConductor
    go secs wanted fight = (!! round (secs * 20 :: Float)) . iterate (conduct 0.05 wanted fight)

decksTurn :: Bool
decksTurn = musicPlaying first == ["a"] && near' 0.5 (heardIn first) && fightIn first < 0.05
  && fightIn (run 0.7 (playMusic (Just a) 0.5 1 first)) > 0.2  -- quick to come in
  -- A kin starts where the other is, and takes over smoothly.
  && musicPlaying crossing == ["b", "a"] && all (near' 0.5 . heardIn) [ run t (playMusic (Just b) 0.5 0 first) | t <- [0.5, 1, 1.5] ] && musicPlaying (run 2.5 crossing) == ["b"]
  -- A stranger is not heard until the last piece has gone.
  && musicPlaying (run 0.5 strange) == ["c", "a"] && musicPlaying (run 2.1 strange) == ["c"] && near' 0.25 (heardIn (run 0.2 (playMusic (Just c) 0.5 0 (run 2.1 strange))))
  && musicPlaying (run 2.5 (playMusic Nothing 0 0 first)) == []
  -- Then the piece has a rest, and starts again.
  && heardIn (run 9 first) == 0 && near' 0.5 (heardIn (run 14 first))
  where
    secs = 22050 :: Int
    loud k n = U.replicate (2 * n * secs) (round (k * 32000 :: Float))
    a = Reel "a" "k" (loud 1 10) (loud 1 5) (5 * secs)
    b = a { rlName = "b" }
    c = a { rlName = "c", rlKin = "other", rlTune = loud 0.5 10 }
    first = run 3 (playMusic (Just a) 0.5 0 newMixer)
    crossing = run 0.5 (playMusic (Just b) 0.5 0 first)
    strange = playMusic (Just c) 0.5 0 first
    run :: Float -> Mixer -> Mixer
    run t m = iterate (snd . mixBlock 1 (const 0) 2205) m !! round (t * 10)
    -- Undo the squeeze that the mixer ends with.
    heardIn m = let v = U.map ((/ 32000) . fromIntegral) (fst (mixBlock 1 (const 0) 100 m)) in atanh (min 0.99 (U.maximum v)) :: Float
    near' x y = abs (x - y) < 0.05
    fightIn m = let r = heardIn m in max 0 (r - 0.5)

-- The bot -------------------------------------------------------------------

questDone :: Game
questDone = playQuest seed

playQuest :: Int -> Game
playQuest s = walkTo elder (delve w (walkTo gate (walkTo elder begin)))
  where
    w = buildWorld s
    begin = (newGame w s) { gScreen = Playing }
    elder = (259, 252)
    gate = portalAt (EnterCrypt 0) (wWilds w)

    -- Walk straight at a point on the surface, then press use until it reacts.
    walkTo target g0 = go (4000 :: Int) g0
      where
        done g = gArea g /= gArea g0 || gScreen g /= Playing
        go n g | done g = g { gScreen = if gScreen g == Slain then Slain else Playing }
               | n == 0 = g
               | near target g < 1.8 = go (n - 1) (act w noInput { inUse = True, inTurn = bearing target g } g)
               | otherwise = go (n - 1) (act w (toward (lane g) g) g)
        -- Keep to the middle of the main road until level with the target.
        lane g = let (tx, tz) = target; p = gPlayer g in if abs (plZ p - tz) > 4 then (256, plZ p + signum (tz - plZ p) * 3) else (tx, tz)

-- | Take, finish and get paid for jobs one after another, starting from a
-- state where the story is over. Returns each job with the game afterwards.
playJobs :: Int -> Game -> [(Job, Game)]
playJobs 0 _ = []
playJobs n g0 = case gJob taken of
  Nothing -> []
  Just j -> (j, paid) : playJobs (n - 1) paid
  where
    taken = tavern (choose "Take the job" . choose "Ask about work") g0
    w = worldFor world taken
    paid = case maybe Fetch jbGoal (gJob taken) of
      Deliver i -> visiting (townAt i) (choose "Hand over") taken
      _ -> tavern (choose "Collect your pay") (delve w (enter taken))
    enter g = useAt w (portalAt (EnterCrypt (maybe 0 jbSite (gJob g))) (wWilds w)) (0, -1.5) g
    tavern = visiting (townAt (maybe 0 jbHome (gJob g0)))

-- | The tavern door in a settlement.
tavernIn :: Town -> (Float, Float)
tavernIn = doorIn Tavern

doorIn :: Service -> Town -> (Float, Float)
doorIn s t = case [ d | (s', i, d) <- serviceDoors, s' == s, i == tnId t ] of (q : _) -> q; [] -> (0, 0)

-- | The door of every tavern, shop, chapel and enchanter, with its settlement.
serviceDoors :: [(Service, Int, (Float, Float))]
serviceDoors = [ (ptService q, tnId (fst (townNear (ptX q) (ptZ q))), (ptX q, ptZ q)) | q <- lvPortals (wWilds world), ptService q `elem` [Tavern, Store, Temple, Enchanter] ]

-- | Where someone stands to knock, facing away.
outsideOf :: (Float, Float) -> (Float, Float, Float)
outsideOf (x, z) = maybe (x, z, 0) rmOutside (roomBehind x z)

-- | Go up to a door on the surface and in.
enterRoom :: (Float, Float) -> Game -> Game
enterRoom d@(x, z) = useAt world d (ox - x, oz - z) where (ox, oz, _) = outsideOf d

-- | Walk to a place in the same room, or for as long as that should take.
crossTo :: Float -> (Float, Float) -> Game -> Game
crossTo reach t g0 = go (200 :: Int) g0
  where go n g | n == 0 || near t g < reach = g
               | otherwise = go (n - 1) (act world (toward t g) g)

-- | Walk from the door to whoever keeps a place, and talk to them.
meetKeeper :: Game -> Game
meetKeeper g = case roomMobs g of
  m : _ -> let t = (mbX m, mbZ m); g' = crossTo 2.6 t g in act world noInput { inUse = True, inTurn = bearing t g' } g'
  [] -> g

-- | Walk back to the door of a room and leave.
leaveRoom :: Game -> Game
leaveRoom g0 = act world noInput { inUse = True, inTurn = bearing door g } g
  where
    door = case roomAt (plX (gPlayer g0)) (plZ (gPlayer g0)) of Just r | q : _ <- rmPortals r -> (ptX q, ptZ q); _ -> (0, 0)
    g = crossTo 1.2 door g0 { gScreen = Playing }

-- | Do something with the innkeeper's menu, there and back.
visiting :: Town -> (Game -> Game) -> Game -> Game
visiting t f = leaveRoom . f . meetKeeper . enterRoom (tavernIn t)

roomMobs :: Game -> [Mob]
roomMobs = M.findWithDefault [] Indoors . gMobs

-- | Stand somewhere near a point on the surface, facing it, and press use.
useAt :: World -> (Float, Float) -> (Float, Float) -> Game -> Game
useAt w (x, z) (dx, dz) g = act w noInput { inUse = True } g
  { gScreen = Playing, gPlayer = (gPlayer g) { plX = x + dx, plZ = z + dz, plY = groundOf (wWilds w) (x + dx) (z + dz), plYaw = atan2 (-dx) (-dz) } }

-- | Pick the menu option that starts with some words.
choose :: String -> Game -> Game
choose label g = case gScreen g of
  Talk _ _ (Just s) | (n : _) <- [ i | (i, (t, _)) <- zip [1 ..] (choices s g), take (length label) t == label ] -> step world 0.01 noInput { inChoice = Just n } g
  _ -> g

act :: World -> Input -> Game -> Game
act w i = immortal . step w 0.04 i

-- | As 'near', but counting other storeys as further off.
distance :: Place -> Game -> Float
distance q g = between q (playerAt (gPlayer g))

near :: (Float, Float) -> Game -> Float
near (x, z) g = let p = gPlayer g in sqrt ((plX p - x) ^ (2 :: Int) + (plZ p - z) ^ (2 :: Int))

bearing :: (Float, Float) -> Game -> Float
bearing (x, z) g = let p = gPlayer g in atan2 (x - plX p) (z - plZ p) - plYaw p

toward :: (Float, Float) -> Game -> Input
toward t g = noInput { inTurn = bearing t g, inForward = 1 }

portalAt :: Service -> Level -> (Float, Float)
portalAt s lv = case [ (ptX q, ptZ q) | q <- lvPortals lv, ptService q == s ] of (q : _) -> q; [] -> (0, 0)

-- | From just inside a crypt: reach the deepest room, do what is needed
-- there, walk back and leave.
delve :: World -> Game -> Game
delve w g0 = leave (follow w pl (nodeOf (inCrypt w g0)) ((< 2) . near exitGate) (follow w pl (plBoss pl) finished g0))
  where
    pl = cryptPlan (wSpec w)
    exitGate = portalAt LeaveCrypt (wCrypt w)
    leave g = act w noInput { inUse = True, inTurn = bearing exitGate g } g
    nodeOf g = nodeAt (plCells pl) (playerAt (gPlayer g))

-- | Has the player done what the crypt was entered for?
finished :: Game -> Bool
finished g = maybe (gQuest g == Recovered) ((== Fulfilled) . jbState) (gJob g)

-- | Descend the walking-distance field to a cell of a crypt, opening doors on
-- the way and cutting down anything that gets close and jumping over traps. Any
-- levers come first.
follow :: World -> Plan -> Node -> (Game -> Bool) -> Game -> Game
follow w pl goal done = go (12000 :: Int)
  where
    cells = plCells pl
    fields = M.fromList [ (n, reachable cells n) | n <- goal : map baLever (plBarriers pl) ]
    centre (x, z, _) = middle (x, z)
    go n g | n == 0 || done g = g { gScreen = Playing }
           | otherwise = go (n - 1) (act w (decide g) g)
    decide g
      | (m : _) <- foes g = noInput { inTurn = bearing (mbX m, mbZ m) g, inSwing = Just SwingUp }
      -- A quarry may keep its distance, so go after it.
      | Just (Slay _) <- fmap jbGoal (gJob g), not (finished g), m : _ <- cryptMobs g, near (mbX m, mbZ m) g < 9
      , sightline w g (headAt (playerAt (gPlayer g))) (headAt (mobAt m)) = toward (mbX m, mbZ m) g
      | c == goal, null levers, Just (Rescue _) <- fmap jbGoal (gJob g), near (centre goal) g < 1 = noInput { inTurn = bearing (centre goal) g, inUse = True }
      | c == goal, null levers = let (x, z) = centre goal in toward (if goal == plBoss pl && (near (x, z) g < 0.3 || finished g) then (x + 0.9, z + 0.9) else (x, z)) g
      | shut = noInput { inTurn = bearing (centre next) g, inUse = not opening }
      | c == target, (l, _) : _ <- levers = noInput { inTurn = bearing (leX l, leZ l) g, inUse = True }
      | plate : _ <- [ t | t <- V.toList (lvTraps (wCrypt w)), distance (tpX t, tpY t, tpZ t) g < 1.5, cos (bearing (tpX t, tpZ t) g) > 0.5 ] = (toward (tpX plate, tpZ plate) g) { inRun = True, inJump = True }
      | otherwise = toward (centre next) g
      where
        c = nodeAt cells (playerAt (gPlayer g))
        levers = [ (l, baLever b) | (l, b) <- zip (lvLevers (wCrypt w)) (plBarriers pl), M.notMember (leDoor l) (gDoors g) ]
        target = case levers of (_, n) : _ -> n; [] -> goal
        field = fields M.! target
        next = case nextTo cells c of [] -> goal; ns -> minimumBy (comparing (\q -> M.findWithDefault maxBound q field)) ns
        doorsNear = [ i | (i, d) <- zip [0 ..] (foldr (:) [] (lvDoors (wCrypt w))), nodeAt cells (dX d, dY d, dZ d) `elem` [c, next], near (dX d, dZ d) g < 2.2, doorOpenness g i < 0.7 ]
        shut = not (null doorsNear)
        opening = or [ True | i <- doorsNear, Just (DoorState _ True) <- [M.lookup i (gDoors g)] ]
    foes g = [ m | m <- cryptMobs g, mbState m `notElem` [Dead, Calm], hunted (mbLook m), distance (mobAt m) g < 2.3 ]
    hunted l = l `elem` monsters

-- | Walk into each side of some doors, and open them without stepping back.
doorsAtNose :: Bool
doorsAtNose = length cases > 100 && and [ near (dX d, dZ d) g < 0.9 && M.member i (gDoors (act w noInput { inUse = True } g)) | (w, i, d, g) <- cases ]
  where
    cases = [ (w, i, d, iterate (act w noInput { inForward = 1 }) from !! 30)
            | s <- [1 .. 6], let w = world { wCrypt = buildCrypt (CryptSpec s 3 Fetch (toEnum (s `mod` 6))) }
            , (i, d) <- zip [0 ..] (foldr (:) [] (lvDoors (wCrypt w))), hinged d, side <- [-1, 1], let (ox, oz) = if dSpansX d then (0, side) else (side, 0)
            , let from = start { gArea = Crypt, gMobs = M.empty, gPlayer = (gPlayer start) { plX = dX d + 1.6 * ox, plZ = dZ d + 1.6 * oz, plY = dY d, plYaw = atan2 (-ox) (-oz) } } ]

-- | Go up every flight of stairs in some crypts, keeping to either side, on foot
-- and by blinking. There is always a way to walk on.
stairsFree :: Bool
stairsFree = length runs > 200 && null [ () | (w, run) <- runs, g <- run, all (stopped w g) [0, pi / 4 .. 6] ]
  where
    runs = [ (w, [ g | (i, g) <- zip [0 :: Int ..] (take 60 (iterate (act w how) from)), i `mod` 6 == 0 ])
           | s <- [1, 2, 7], t <- [1, 5, 9], let c = CryptSpec s t Fetch (toEnum (s `mod` 6)), let w = world { wCrypt = buildCrypt c }
           , ((x, z, _), cell) <- M.toList (plCells (cryptPlan c)), Just (dx, dz) <- [cStairs cell]
           , side <- [-1, 1], how <- [noInput { inForward = 1, inStrafe = side }, noInput { inForward = 1, inStrafe = side / 4, inBlinkHeld = True }]
           , let foot a d = (fromIntegral a + 0.5 - 0.5 * fromIntegral d) * cellSize
           , let from = start { gArea = Crypt, gMobs = M.empty, gPlayer = (gPlayer start) { plX = foot x dx, plZ = foot z dz, plY = cFloor cell, plYaw = atan2 (fromIntegral dx) (fromIntegral dz) } } ]
    stopped w g a = near (plX (gPlayer g), plZ (gPlayer g)) (iterate (act w noInput { inForward = 1 }) g { gPlayer = (gPlayer g) { plYaw = a } } !! 5) < 0.01

-- | Stand in each open doorway that adjoins another door, and open that one.
doorsInARow :: Bool
doorsInARow = length cases > 2 && and [ opened (act w noInput { inUse = True } g) k | (w, g, k) <- cases ]
  where
    opened g k = case M.lookup k (gDoors g) of Just (DoorState _ o) -> o; Nothing -> False
    cases = [ (w, g, k) | n <- [0 .. 29], let j = jobOnOffer afterStory { gJobsOffered = n }, let g0 = afterStory { gJob = Just j }, let w = worldFor world g0
            , let doors = zip [0 ..] (foldr (:) [] (lvDoors (wCrypt w))), (i, a) <- doors, (k, b) <- doors, i /= k
            , abs (dX a - dX b) + abs (dZ a - dZ b) < cellSize + 0.1, abs (dY a - dY b) < 1, hinged b
            , let g = g0 { gArea = Crypt, gMobs = M.empty, gDoors = M.fromList [(i, DoorState 1 True)]
                         , gPlayer = (gPlayer g0) { plX = dX a, plZ = dZ a, plY = dY a, plYaw = atan2 (dX b - dX a) (dZ b - dZ a) } } ]

-- Jobs ----------------------------------------------------------------------

afterStory :: Game
afterStory = start { gQuest = Rewarded }

jobRun :: [(Job, Game)]
jobRun = playJobs 7 afterStory

jobsPlay, jobsVary, jobsScale, jobMenus, relicForsaken, jobTextFits, jobSites :: Bool
relicForsaken = and [ fmap jbState (gJob (found st)) == Just st' && null (M.findWithDefault [] Crypt (gItems (found st))) | (st, st') <- [(Underway, Fulfilled), (Closed, Closed)] ]
  where
    found st = let g0 = afterStory { gJob = Just (jobOnOffer afterStory) { jbGoal = Fetch, jbSite = 1, jbState = st }, gMobs = M.empty }; w = worldFor world g0; g = inCrypt w g0; (x, y, z) = playerAt (gPlayer g)
               in step w 0.01 noInput g { gItems = M.fromList [(Crypt, [Item LootRelic x y z])] }
jobsPlay = length jobRun == 7 && and
  [ gJobsDone g == n && fmap jbState (gJob g) == Just Closed && gArea g == Wilds && gold g >= gold before + jbPay j
  | (n, before, (j, g)) <- zip3 [1 ..] (afterStory : map snd jobRun) jobRun ]
  where gold = plGold . gPlayer
jobsVary = distinct (map jbSeed offers) && and (zipWith (\a b -> jbSite a /= jbSite b || jbSite a < 0) offers (drop 1 offers))
    && and [ any (same k) offers | k <- [Slay LRat, Fetch, Rescue LRat, Deliver 0] ]
    && and [ connected (cryptPlan (wSpec (worldFor world afterStory { gJob = Just j }))) && null (misplaced (worldFor world afterStory { gJob = Just j })) | j <- offers ]
  where
    offers = [ jobOnOffer afterStory { gJobsOffered = n } | n <- [0 .. 29] ]
    distinct xs = and [ a /= b | (i, a) <- zip [0 :: Int ..] xs, (k, b) <- zip [0 ..] xs, i < k ]
    same a b = case (a, jbGoal b) of (Slay _, Slay _) -> True; (Fetch, Fetch) -> True; (Rescue _, Rescue _) -> True; (Deliver _, Deliver _) -> True; _ -> False
jobsScale = tier 0 == 1 && tier 6 > tier 0 && tier 100 == 10 && toughness 10 > toughness 1 && purse 10 > purse 1
  where
    tier n = jbTier (jobOnOffer afterStory { gJobsDone = n })
    at n = let j = (jobOnOffer afterStory) { jbTier = n } in worldFor world afterStory { gJob = Just j }
    -- What a new game in that world would be populated with.
    toughness n = sum (map mbHealth (cryptMobs (newGame (at n) seed)))
    purse n = sum [ k | (LootGold k, _) <- lvLoot (wCrypt (at n)) ]

-- | No work before the story ends; offers can be passed over; jobs given up.
jobMenus = gJob (choose "Ask about work" (visit start)) == Nothing && not (canTake (choose "Ask about work" (visit start)))
    && canTake offer && gJobsOffered (choose "Hear about another" offer) == 1 && canTake (choose "Hear about another" offer)
    && fmap jbState (gJob givenUp) == Just Closed && canTake (choose "Ask about work" (visit givenUp))
  where
    visit g = g { gScreen = Talk "" "" (Just Tavern) }
    offer = choose "Ask about work" (visit afterStory)
    canTake g = gJob (choose "Take the job" g) /= Nothing
    givenUp = choose "Give up the job" (choose "Talk about the job" (visit (choose "Take the job" offer)))
jobTextFits = and
  [ length (wrapText 190 (questLine g)) <= 2 && all ((<= 236) . textWidth) (wrapText 236 pitch) && 30 + 10 * (length (wrapText 236 pitch) + 3) <= 190
  | n <- [0 .. 59], t <- towns, let g0 = standing (tavernIn t) afterStory { gJobsOffered = n, gJobsDone = 20 }, let offer = choose "Ask about work" g0 { gScreen = Talk "" "" (Just Tavern) }
  , let pitch = case gScreen offer of Talk _ said _ -> said; _ -> "", not (null pitch), let g = choose "Take the job" offer ]

-- | Only the job's own gate opens, and it leads back out to the same place.
jobSites = and [ gArea (useAt w (gateOf k) (0, -1.5) g) == (if k == jbSite j then Crypt else Wilds) | k <- [0 .. 3] ]
    && near (gateOf (jbSite j)) (useAt' (useAt w (gateOf (jbSite j)) (0, -1.5) g)) < 2
  where
    j = (jobOnOffer afterStory) { jbSite = 2 }
    g = afterStory { gJob = Just j }
    w = worldFor world g
    gateOf k = portalAt (EnterCrypt k) (wWilds w)
    useAt' h = act w noInput { inUse = True, inTurn = pi } h

-- The province --------------------------------------------------------------

provinceJoined, folkGather, waterStops :: Bool
provinceJoined = length towns > 25 && spread [0] == [0 .. length towns - 1] && unique (map tnName towns) && unique (map tnTavern towns) && unique (map stName sites)
    && [ k | k <- [minBound .. maxBound], k `notElem` map tnKind towns ] == []
  where
    spread seen = let next = S.toList (S.fromList (seen ++ concat [ [rdFrom r, rdTo r] | r <- roads, rdFrom r `elem` seen || rdTo r `elem` seen ])) in if next == seen then seen else spread next
    unique xs = S.size (S.fromList xs) == length xs

wilds :: Level
wilds = wWilds world

badRoads :: [(Int, Int, Float, Float)]
badRoads = [ (rdFrom r, rdTo r, x, z) | r <- roads, ((a, b), (c, d)) <- zip (rdPath r) (drop 1 (rdPath r)), t <- [0, 0.2 .. 0.8 :: Float]
           , let x = a + (c - a) * t, let z = b + (d - b) * t
           , groundAt x z < waterLevel + 0.3 || or [ lvSolid wilds (x + i) 0 (z + j) | i <- [-2, 2], j <- [-2, 2] ] ]

badSites :: [String]
badSites = [ tnName t ++ " has too few" | t <- towns, length [ () | s <- sites, stTown s == tnId t ] < 2 ]
    ++ [ stName s | s <- sites, let x = stX s, let z = stZ s
       , or [ groundAt (x + i) (z - j) < waterLevel || lvSolid wilds (x + i) 0 (z - j) || abs (groundAt (x + i) (z - j) - groundAt x (z - 1)) > 1.5 | i <- [-2, 0, 2], j <- [1, 4, 8] ]
         || roadDist x z < 12 && stName s /= stName (siteAt 0) ]

-- | Crypts that cannot be walked to from their settlement, or its edge from
-- the middle, judged on an 8 m grid.
cutOff :: Town -> [String]
cutOff t = [ stName s | s <- sites, stTown s == tnId t, S.notMember (cell (stX s) (stZ s - 4)) dry ]
  where
    cell x z = (round (x / 8), round (z / 8)) :: (Int, Int)
    begin = cell (tnX t) (tnZ t)
    dry = flood (S.singleton begin) [begin]
    flood seen [] = seen
    flood seen (c : cs) = let new = [ n | n <- beside' c, S.notMember n seen, open n ] in flood (foldr S.insert seen new) (new ++ cs)
    beside' (i, j) = [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
    open (i, j) = let x = 8 * fromIntegral i; z = 8 * fromIntegral j
                  in abs (x - tnX t) < 800 && abs (z - tnZ t) < 800 && not (lvDeep wilds x z) && not (lvSolid wilds x 0 z)

badTowns :: [String]
badTowns = [ tnName t ++ ": " ++ what | t <- towns, (what, x, z, r) <- points t, lvSolid wilds x 0 z || groundAt x z < waterLevel || any (crowds x z r) (lvObstacles wilds x z) ]
  where
    points t = [ (ptName q, ptX q + i, ptZ q + j, 0.35) | q <- doors t, (i, j) <- take 1 [ (i, j) | (i, j) <- [(1, 0), (-1, 0), (0, 1), (0, -1)], not (lvSolid wilds (ptX q + i) 0 (ptZ q + j)) ] ]
      ++ [ (ptName q ++ " has no way in", ptX q, ptZ q, 99) | q <- doors t, and [ lvSolid wilds (ptX q + i) 0 (ptZ q + j) | (i, j) <- [(1, 0), (-1, 0), (0, 1), (0, -1)] ] ]
      ++ [ (show l, x, z, 0.35) | (l, x, z) <- folkOf t ] ++ [ ("arrival", x, z, 0.35) | let (x, z, _) = arrival t ]
    doors t = [ q | q <- lvPortals wilds, abs (ptX q - tnX t) < 130, abs (ptZ q - tnZ t) < 130 ]
    crowds x z r o = (x - obX o) ^ (2 :: Int) + (z - obZ o) ^ (2 :: Int) < (r + obRadius o) ^ (2 :: Int)

-- | Hold forward and steer from point to point along a road.
walksRoad :: Road -> Bool
walksRoad r = go (30000 :: Int) (drop 1 (rdPath r)) (standing (tnX home, tnZ home) start { gMobs = M.empty })
  where
    go _ [] _ = True
    go 0 _ _ = False
    go n (q : qs) g | near q g < 3 = go n qs g
                    | otherwise = go (n - 1) (q : qs) (act world (toward q g) g { gMobs = M.empty, gClock = 720 })

standing :: (Float, Float) -> Game -> Game
standing (x, z) g = g { gArea = Wilds, gPlayer = (gPlayer g) { plX = x, plZ = z, plY = groundAt x z } }

folkGather = and [ length (people (visit t start)) == length (folkOf t) && gTown (visit t start) == tnId t | t <- drop 1 towns ]
    && null (mobsOf LElder away) && length (mobsOf LElder (visit home away)) == 1
    && length (mobsOf LWolf (visit far start { gMobs = M.fromList [(Wilds, [mobOn (wWilds world) LWolf 0 0 9 0 Hunting])], gClock = 1380 })) <= 1
  where
    far = townAt 1
    away = visit far start
    visit t g = let (x, z, _) = arrival t in act world noInput (standing (x, z) g)
    people g = [ () | m <- M.findWithDefault [] Wilds (gMobs g), not (hostile (mbLook m)) ]

waterStops = not (null shores) && and
  [ not (lvDeep wilds (plX p) (plZ p)) && sightline world g (over x z) (over (x + 30 * sin a) (z + 30 * cos a)) && not (blockedAt world g (x + 30 * sin a) 0 (z + 30 * cos a))
  | (x, z, a) <- shores, let g0 = standing (x, z) start { gMobs = M.empty, gPlayer = (gPlayer start) { plYaw = a } }
  , g <- [last (walk 250 g0), iterate (step world 0.05 noInput { inBlink = True }) g0 !! 250], let p = gPlayer g ]
  where
    over x z = headAt (x, groundOf wilds x z, z)
    -- Dry places looking straight at a wide stretch of deep water.
    shores = take 6 [ (x, z, a) | j <- [-60 .. 60], i <- [-60 .. 60 :: Int], let x = 256 + 64 * fromIntegral i, let z = 256 + 64 * fromIntegral (j :: Int), a <- [0, 1.57]
                    , groundAt x z > waterLevel, all (\d -> lvDeep wilds (x + d * sin a) (z + d * cos a)) [14, 16 .. 30] ]

townSafe :: Town -> Bool
townSafe t = null (mobsOf LWolf (last (waiting 1200 (standing (tnX t, tnZ t) start { gClock = 21 * 60, gMobs = M.empty }))))

-- Travel --------------------------------------------------------------------

travelReaches, travelPicks, travelAmbush, travelRefuses, signsRead, travelFits :: Bool
-- By day every journey ends where it should, in the open, and takes its time.
travelReaches = and
  [ gScreen g == Playing && near (dsX q, dsZ q) g < 160 && not (lvSolid wilds (plX p) 0 (plZ p)) && not (lvDeep wilds (plX p) (plZ p))
    && abs (gClock g - gClock begin - realToFrac (snd (journey begin q))) < 1 && null (mobsOf LWolf g) && null (lvObstacles wilds (plX p) (plZ p))
  | (i, q) <- drop 1 (zip [0 ..] (destinations begin)), dsName q `notElem` map stName (take 1 sites), let g = go i begin, let p = gPlayer g ]
  && near (256, 369) (go (length towns) begin) < 1
  where
    begin = start { gClock = 6 * 60, gQuest = Seeking }
    go i g = step world 0.01 noInput { inUse = True } g { gScreen = Travel i }
-- Every place can be picked out with the direction keys.
travelPicks = spread [0] == [0 .. length towns - 1]
  where
    spread seen = let next = S.toList (S.fromList (seen ++ [ j | i <- seen, d <- [(0, 1), (0, -1), (1, 0), (-1, 0)], Travel j <- [gScreen (step world 0.01 noInput { inPick = Just d } start { gScreen = Travel i })] ])) in if next == seen then seen else spread next
-- By night some journeys are broken by a pack, on open road with time left.
travelAmbush = not (null caught) && length caught < length trips && and
  [ length (mobsOf LWolf g) >= 1 && isNight g && inDanger world g && not (lvSolid wilds (plX p) 0 (plZ p)) && not (lvDeep wilds (plX p) (plZ p)) && gClock g < gClock (night 0) + 2000 | g <- caught, let p = gPlayer g ]
  where
    night k = start { gClock = 21 * 60, gRolls = k }
    trips = [ step world 0.01 noInput { inUse = True } (night k) { gScreen = Travel i } | k <- [1 .. 5], i <- [1, 7 .. length towns - 1] ]
    caught = [ g | g <- trips, not (null (mobsOf LWolf g)) ]
travelRefuses = stays (onRoad 9 [(LSkeleton, 1, 4, Hunting)]) && gScreen (step world 0.01 noInput { inTravel = True } (inCrypt world start)) == Playing
    && gScreen (step world 0.01 noInput { inTravel = True } start) == Travel 0
  where stays g = let g' = step world 0.01 noInput { inUse = True } g { gScreen = Travel 5 } in near (plX (gPlayer g), plZ (gPlayer g)) g' < 1 && gClock g' == gClock g
signsRead = length signs >= length towns && and
  [ case gScreen g of Talk "Signpost" said Nothing -> length (lines said) == length (sgLeads s) && all ((<= 236) . textWidth) (lines said); _ -> False
  | s <- signs, let t = townAt (sgTown s), let (dx, dz) = (tnX t - sgX s, tnZ t - sgZ s), let r = sqrt (dx * dx + dz * dz)
  , let g = act world noInput { inUse = True } (standing (sgX s + 1.2 * dx / r, sgZ s + 1.2 * dz / r) start { gPlayer = (gPlayer start) { plYaw = atan2 (-dx) (-dz) } }) ]
travelFits = all ((<= 100) . textWidth) (concat [ wrapText 96 (dsName q) ++ [dsKind q] | q <- destinations start { gQuest = Seeking } ])

-- Interiors -----------------------------------------------------------------

-- | What goes wrong on a visit to each place, at noon and by night.
badRooms :: [String]
badRooms = [ show s ++ " in " ++ tnName (townAt i) ++ ": " ++ what | (s, i, d) <- serviceDoors, hour <- [12, 21]
           , let inside = enterRoom d start { gClock = hour * 60 }; met = meetKeeper inside; out = leaveRoom met
           , (what, ok) <- [ ("no way in", gArea inside == Indoors), ("the keeper cannot be reached", talking s (gScreen met))
                           , ("no way out", gArea out == Wilds && near d out < 2 && not (lvSolid wilds (plX (gPlayer out)) 0 (plZ (gPlayer out)))) ], not ok ]
  where talking s scr = case scr of Talk _ said (Just s') -> s' == s && not (null said); _ -> False

misplacedIndoors :: [String]
misplacedIndoors = [ show s ++ " in " ++ tnName (townAt i) ++ ": " ++ what | (s, i, (dx, dz)) <- serviceDoors, Just r <- [roomBehind dx dz], let (ex, ez, _) = rmInside r
                   , (what, x, z) <- ("entry", ex, ez) : [ (show l, x, z) | hour <- [3, 12, 21, 36, 45, 60, 69], (l, x, z) <- rmFolk r (hour * 60) ]
                   , lvSolid indoors x 0 z || groundOf indoors x z > groundOf indoors ex ez + 0.25 || or [ (x - obX o) ^ (2 :: Int) + (z - obZ o) ^ (2 :: Int) < obRadius o ^ (2 :: Int) | o <- lvObstacles indoors x z ] ]

indoors :: Level
indoors = wIndoors world

-- | Blunder about, jumping on the furniture, and then find the door again.
roomFuzz :: Int -> Bool
roomFuzz n = and [ blunders n d | (_, _, d) <- take 6 (drop (6 * n) serviceDoors) ]

blunders :: Int -> (Float, Float) -> Bool
blunders n d = all fine run && moved run
  where
    run = take 900 (iterate' (enterRoom d start))
    iterate' g = map snd (iterate (\(k, h) -> (k + 1, immortal (step world 0.04 (inputs k) h { gScreen = Playing }))) (0 :: Int, g))
    inputs k = let r i = hash (900 + n) (k `div` 14) i in noInput
      { inForward = if r 1 < 0.8 then 1 else -1, inStrafe = r 2 * 2 - 1, inTurn = (r 3 - 0.5) * 0.25, inRun = r 4 < 0.5, inJump = r 5 < 0.4, inCast = r 6 < 0.1 }
    fine g = let p = gPlayer g in gArea g == Indoors && not (lvSolid indoors (plX p) 0 (plZ p)) && plY p >= groundOf indoors (plX p) (plZ p) - 0.7
    -- However it ended up, it was still getting about at the end.
    moved gs = let late = [ (plX p, plZ p) | g <- drop 600 gs, let p = gPlayer g ] in maximum (map fst late) - minimum (map fst late) + maximum (map snd late) - minimum (map snd late) > 1

tavernsFill, rackSells, savedIndoors, compassIndoors, quietIndoors :: Bool
tavernsFill = total 21 > 2 * total 10 && total 10 > 0 && total 21 > 3 * length towns
    && and [ map mbLook (take 1 (roomMobs (at 21 t))) == [LInnkeeper] | t <- towns ]
    && length (roomMobs rested) > length (roomMobs (at 10 crowded)) && isNight rested && gArea rested == Indoors
  where
    at hour t = enterRoom (tavernIn t) start { gClock = hour * 60 }
    total hour = sum [ length (roomMobs (at hour t)) - 1 | t <- towns ]
    crowded = townAt (snd (maximum [ (length (roomMobs (at 21 t)) - length (roomMobs (at 10 t)), tnId t) | t <- towns ]))
    rested = choose "Rest until night" (meetKeeper (at 10 crowded))
rackSells = and [ plWeapon (gPlayer (bought i)) == SteelMace && plGold (gPlayer (bought i)) == 20 | (Store, i, _) <- take 40 serviceDoors ]
  where
    bought i = let g = enterRoom (doorIn Store (townAt i)) start { gPlayer = (gPlayer start) { plGold = 100 } }
                   rack = case [ (ptX q, ptZ q) | q <- lvPortalsNear indoors (plX (gPlayer g)) (plZ (gPlayer g)), ptService q == WeaponRack ] of q : _ -> q; [] -> (0, 0)
                   g' = crossTo 1.4 rack g
               in choose (weaponName SteelMace) (act world noInput { inUse = True, inTurn = bearing rack g' } g')
savedIndoors = readSave (show g) == Just g && fmap (gArea . leaveRoom) (readSave (show g)) == Just Wilds
  where g = enterRoom (doorIn Temple (townAt 3)) start
compassIndoors = and [ near' (objective world g) (fmap (\m -> (mbX m, mbZ m)) (first (roomMobs g))) | t <- take 6 towns, let g = enterRoom (tavernIn t) afterStory { gJob = Just (owed t) } ]
    && near' (objective world (enterRoom (doorIn Store home) afterStory { gJob = Just (owed (townAt 4)) })) (Just (tavernIn (townAt 4)))
    && near' (objective world (enterRoom (tavernIn home) start)) (Just (259, 252))
  where
    owed t = (jobOnOffer afterStory) { jbHome = tnId t, jbState = Fulfilled }
    first xs = case xs of x : _ -> Just x; [] -> Nothing
    near' a b = case (a, b) of (Just (x, z), Just (x', z')) -> abs (x - x') + abs (z - z') < 1.5; _ -> False
quietIndoors = gScreen (step world 0.01 noInput { inTravel = True } night) == Playing
    && all (\g -> gArea g == Indoors && null [ () | ms <- M.elems (gMobs g), m <- ms, mbLook m == LWolf ]) (waiting 3000 night)
    && [ (mbX m, mbZ m) | m <- roomMobs (last (waiting 200 night)) ] == [ (mbX m, mbZ m) | m <- roomMobs night ]
  where night = enterRoom (tavernIn home) start { gClock = 21 * 60 }

-- Jobs across the province ----------------------------------------------------

jobsEverywhere, payAtHome, deliveriesPay, oldJobLoads, copiesMatch :: Bool
jobsEverywhere = and
  [ length offers == 24 && any (elsewhere t) offers && all (\j -> jbHome j == tnId t && valid t j) offers && and (zipWith (\a b -> jbSite a /= jbSite b || jbSite a < 0) offers (drop 1 offers))
  | t <- towns, let offers = [ jobOnOffer (standing (tavernIn t) afterStory { gJobsOffered = n }) | n <- [0 .. 23] ] ]
  where
    elsewhere t j = jbSite j >= 0 && stTown (siteAt (jbSite j)) /= tnId t
    valid t j = case jbGoal j of
      Deliver i -> i /= tnId t && jbSite j == -1 && jbPay j >= 35
      _ -> jbSite j > 0 && jbSite j < length sites && jbPay j >= 90
payAtHome = and [ paidAt giver == plGold (gPlayer done) + jbPay job && paidAt other == plGold (gPlayer done) | (giver, other) <- [(townAt 5, home), (home, townAt 9)]
                , let job = (jobOnOffer (standing (tavernIn giver) afterStory)) { jbState = Fulfilled }, let done = afterStory { gJob = Just job }
                , let paidAt t = plGold (gPlayer (visiting t (choose "Collect your pay") done)) ]
deliveriesPay = not (null carrying') && and
  [ plGold (gPlayer paid) == plGold (gPlayer g) + jbPay j && gJobsDone paid == 1 && fmap jbState (gJob paid) == Just Closed
    && plGold (gPlayer (visiting home (choose "Hand over") g)) == plGold (gPlayer g)
    && and [ gArea (useAt (worldFor world g) (portalAt (EnterCrypt k) wilds) (0, -1.5) g) == Wilds | k <- [0 .. 3] ]
    && gScreen (step world 0.01 noInput { inTravel = True } g { gScreen = Playing }) == Travel dest && maybe False ((< 1) . dist (tavernIn (townAt dest))) (objective world g)
  | (dest, j, g) <- carrying', let paid = visiting (townAt dest) (choose "Hand over") g ]
  where
    dist (a, b) (c, d) = abs (a - c) + abs (b - d)
    carrying' = [ (i, j, g) | n <- [0 .. 7], let offer = afterStory { gJobsOffered = n }, Deliver i <- [jbGoal (jobOnOffer offer)], let g = visiting home (choose "Take the job" . choose "Ask about work") offer, Just j <- [gJob g] ]
-- All but the two with holes in them, which have none.
copiesMatch = all ok solidOnes && length solidOnes == length textures - 2
  where
    solidOnes = filter (U.notElem 0 . tPix) (V.toList textures)
    ok t = and [ copy t 0 0 x y == tPix t U.! (y * 64 + x) | y <- [0 .. 63], x <- [0 .. 63] ]
        && U.notElem 0 (tRip t)
        && and [ abs (bright [ copy t i j x y | y <- [0, 2 ^ j .. 63], x <- [0, 2 ^ i .. 63] ] - bright (U.toList (tPix t))) < 0.03 | i <- [0 .. 6], j <- [0 .. 6] ]
    copy t i j x y = tRip t U.! (ripAt j y * 128 + ripAt i x)
    -- Mean brightness, in linear light.
    bright ps = sum [ lum (paletteRGB U.! fromIntegral p) | p <- ps ] / fromIntegral (length ps) :: Float
    lum (r, g, b) = 0.21 * lin r + 0.72 * lin g + 0.07 * lin b
    lin c = (fromIntegral c / 255) ** 2.2
oldJobLoads = fmap gJob (readSave (strip' (solo g))) == Just (gJob g)
  where
    g = afterStory { gJob = Just ((jobOnOffer afterStory) { jbSite = 2, jbHome = 0 }) }
    strip' t = foldr drop' t ["jbHome = 0, ", "gTown = 0, ", "gLayout = " ++ show cryptLayout ++ ", "]
    drop' f t | take (length f) t == f = drop (length f) t
    drop' f (c : t) = c : drop' f t
    drop' _ [] = []

-- Weather -------------------------------------------------------------------

-- Over a year.
rainsSometimes :: Bool
rainsSometimes = share > 0.08 && share < 0.2 && minimum spells >= 40 && maximum spells <= 100 && and [ wtCloud w == 1 | w <- year, wtFall w > 0 ]
  where
    year = [ weatherAt m | m <- [0 .. 1440 * 365] ]
    share = fromIntegral (sum spells) / (1440 * 365) :: Double
    spells = lengths (map ((> 0) . wtFall) year)
    lengths ws = case break not (dropWhile not ws) of
      ([], _) -> []
      (wet, rest) -> length wet : lengths rest

weatherEases :: Bool
weatherEases = and [ close wtCloud && close wtFall | day <- [0, 3000], m <- [0, 0.1 .. 14400], let a = weatherAt (1440 * day + m); b = weatherAt (1440 * day + m + 0.1); close f = abs (f a - f b) < 0.03 ]

rainHeard :: Bool
rainHeard = loud Wilds wet > 0.4 && loud Indoors wet > 0 && loud Indoors wet < 0.3 && loud Crypt wet == 0 && loud Wilds 720 == 0
    && bedLevel start { gClock = wet } BedDay < bedLevel start { gClock = 720 } BedDay
  where
    loud a t = bedLevel start { gArea = a, gClock = t } BedRain
    wet = sum (take 1 [ m | m <- [0 .. 14400], wtFall (weatherAt m) > 0.8, not (isNight start { gClock = m }) ])

-- It must change bit by bit, so that nobody walks out of rain straight into snow.
snowsUpHigh :: Bool
snowsUpHigh = snowAt (tnX home) (tnZ home) == 0 && bedLevel (wetIn home) BedRain > 0.4 && not (null high)
    && and [ snowAt (tnX t) (tnZ t) == 1 && bedLevel (wetIn t) BedRain == 0 | t <- high ]
    && and [ if y >= snowLine then s == 1 else s < 1 && (s == 0) == (y <= snowLine - 12) | (x, z) <- spots, let y = groundAt x z; s = snowAt x z ]
    && and [ abs (snowAt x z - snowAt (x + 0.5) z) < 0.15 | (x, z) <- spots ]
  where
    high = [ t | t <- towns, groundAt (tnX t) (tnZ t) > snowLine ]
    spots = [ (x, z) | x <- [-3600, -3550 .. 4000], z <- [-3600, -3550 .. 4000] ]
    wetIn t = start { gClock = wet, gPlayer = (gPlayer start) { plX = tnX t, plZ = tnZ t } }
    wet = sum (take 1 [ m | m <- [0 .. 14400], wtFall (weatherAt m) > 0.8 ])

-- Birds ---------------------------------------------------------------------

birdsByDay :: Bool
birdsByDay = and [ not (null (over 8 t)) && not (null (over 18 t)) && null (over 4 t) && null (over 21 t) | t <- towns ]
  where over hour t = birdsNear (hour * 60) (tnX t) (tnZ t)

birdsClear :: Bool
birdsClear = and [ bdY b > groundAt (bdX b) (bdZ b) + 18 | x <- [-3600, -3000 .. 4000], z <- [-3600, -3000 .. 4000], minute <- [600, 607 .. 660], b <- birdsNear minute x z ]

-- From one frame to the next, as seen from Harrowmere. Those just coming into
-- sight or leaving it are not compared.
birdsGlide :: Bool
birdsGlide = and [ length bs /= length cs || and (zipWith follows bs cs) | (bs, cs) <- pairs ] && length (filter (\(bs, cs) -> not (null bs) && length bs == length cs) pairs) > 500
  where
    pairs = [ (birdsNear t 256 256, birdsNear (t + 0.2 / 60) 256 256) | day <- [0, 3000], minute <- [330, 330.7 .. 380] ++ [600, 603.1 .. 1100] ++ [1140, 1140.7 .. 1200], let t = 1440 * day + minute ]
    follows b c = abs (bdX b - bdX c) < 0.4 && abs (bdY b - bdY c) < 0.4 && abs (bdZ b - bdZ c) < 0.4
      && cos (bdYaw b - bdYaw c) > 0.99 && abs (bdBank b - bdBank c) < 0.1 && abs (bdInner b - bdInner c) < 0.3 && abs (bdOuter b - bdOuter c) < 0.4
