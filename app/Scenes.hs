-- | Fixed situations for headless screenshots.
module Scenes (scenes) where

import Data.Char (toLower)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Birds (Bird (..), Fowl (..), birdsNear)
import Daggerhask.Dungeon (Cell (..), Chamber (..), Goal (..), Plan (..), cellSize, cryptPlan)
import Daggerhask.Game
import Daggerhask.Interior (Room (..), roomAt, roomBehind)
import Daggerhask.Overworld (arrival)
import Daggerhask.Province hiding (centre)
import Daggerhask.Noise (hash)
import Daggerhask.Sprites (Look (..), SwingDir (..), Weapon (..))
import Daggerhask.Texture (Theme (..))
import Daggerhask.Weather (Weather (..), weatherAt)
import Daggerhask.World

scenes :: World -> Int -> [(String, Game)]
scenes world seed =
  [ ("title", start)
  , ("village", settled (at Wilds 256 212 0 playing))
  , ("crossroads", settled (at Wilds 251 247 0.75 playing))
  , ("dusk", (at Wilds 256 236 (-1.57) playing) { gClock = 19 * 60 })
  , ("night", (at Wilds 262 330 0 playing) { gClock = 23 * 60 })
  , ("rain", rained 10 (settled (at Wilds 256 212 0 playing))), ("rain-dusk", rained 19 (at Wilds 256 236 (-1.57) playing)), ("rain-night", rained 23 (at Wilds 262 330 0 playing))
  , ("rain-up", lookUp 1.2 (rained 10 playing)), ("rain-down", lookUp (-0.7) (rained 10 (settled (at Wilds 256 212 0 playing)))), ("rain-heath", rained 13 (country Heath (const True)))
  , ("snow", rained 10 (visit snowy)), ("snow-dusk", rained 19 (visit snowy)), ("snow-night", rained 23 (visit snowy))
  , ("snow-peaks", rained 13 (country Highland (> 70))), ("sleet", rained 13 (country Highland (\y -> y > 55 && y < 57)))
  ] ++ [ ("rain-gathers" ++ show i, (settled (at Wilds 256 212 0 playing)) { gClock = clouding 10 (fromIntegral i / 4) }) | i <- [1 .. 3 :: Int] ] ++
  [ ("zenith", lookUp 1.2 playing)
  , ("zenith-dusk", lookUp 1.2 playing { gClock = 19 * 60 })
  , ("zenith-night", lookUp 1.2 playing { gClock = 23 * 60 })
  , ("city", visit [ t | t <- towns, tnKind t == City ])
  , ("market", visit [ t | t <- towns, tnKind t == Market ])
  , ("hamlet", visit [ t | t <- towns, tnKind t == Hamlet, landAt (tnX t) (tnZ t) == Highland ])
  , ("fen-road", along Fen), ("heath-road", along Heath), ("highland-road", along Highland), ("woods-road", along Woods)
  , ("lake", country Fen (\y -> y > waterLevel && y < waterLevel + 0.6)), ("heath", country Heath (const True)), ("woods", country Woods (const True)), ("peaks", country Highland (> 58))
  , ("town-map", (visit [ t | t <- towns, tnKind t == City ]) { gScreen = Automap 0 })
  , ("travel", step world 0.01 noInput { inPick = Just (1, 1) } (step world 0.01 noInput { inTravel = True } (at Wilds 256 250 0.4 playing)))
  , ("travel-job", step world 0.01 noInput { inTravel = True } (at Wilds 256 250 0.4 working))
  , ("signpost", settled (at Wilds 252 192.5 (-0.35) playing)), ("sign-text", step world 0.01 noInput { inUse = True } (at Wilds 250.5 198 pi playing))
  , ("delivery-offer", delivery), ("delivery-map", step world 0.01 noInput { inTravel = True } (choose 1 delivery) { gScreen = Playing }), ("delivery-sheet", (choose 1 delivery) { gScreen = Sheet })
  , ("fen-crypt", let q = head' (siteAt 0) [ c | c <- sites, landAt (stX c) (stZ c) == Fen, tnName (townAt (stTown c)) == "Understead" ] in settled (at Wilds (stX q + 3) (stZ q - 12) (-0.2) playing))
  , ("city-night", (visit [ t | t <- towns, tnKind t == City ]) { gClock = 22 * 60 })
  , ("ambush", ambushed)
  , ("sky", lookUp 0.55 playing)
  , ("rooks", watching Rook 45), ("rooks-overhead", watching Rook 6), ("rooks-far", watching Rook 150), ("gulls", watching Gull 45), ("buzzard", watching Buzzard 30)
  , ("crypt-gate", at Wilds 257 366 0 playing)
  , ("hills", at Wilds 180 330 2.4 playing)
  , ("talk", settled (step world 0.01 noInput { inUse = True } (at Wilds 259 250.4 0 playing)))
  , ("tavern", tavernDay), ("tavern-evening", evening tavernDay), ("tavern-menu", served tavernDay), ("tavern-map", tavernDay { gScreen = Automap 0 })
  , ("tavern-hearth", turned 0.9 (evening tavernDay)), ("tavern-tables", turned (-0.9) (evening tavernDay)), ("tavern-back", turned pi (advanced 3.4 tavernDay))
  , ("shop", shopDay), ("shop-menu", served shopDay), ("shop-left", turned (-1.1) (advanced 1 shopDay)), ("shop-right", turned 1.1 (advanced 0.6 shopDay))
  , ("chapel", chapelDay), ("chapel-altar", advanced 3 chapelDay), ("chapel-menu", served chapelDay), ("chapel-roof", lookUp 0.8 chapelDay)
  , ("city-tavern", evening (within Tavern city)), ("city-shop", within Store city), ("city-chapel", within Temple city)
  , ("study", studyDay), ("study-menu", served (rich studyDay)), ("study-enchant", choose 1 (served (rich studyDay))), ("study-rings", choose 2 (served (rich studyDay)))
  , ("study-left", turned (-1.1) (advanced 1 studyDay)), ("study-right", turned 1.1 (advanced 0.6 studyDay))
  , ("rings", charming playing { gScreen = Rings }), ("inventory-charms", charming (carrying [minBound .. maxBound] playing) { gScreen = Inventory })
  , ("charmed", charming (equip SilverSword Plate crypt)), ("riposte", (let g = guarded SilverSword 0.1 1.7 in charming g) { gPoise = 2 })
  , ("sheet", (equip SilverSword Plate playing) { gScreen = Sheet })
  , ("inventory", carrying [IronSword, IronMace, SteelMace, SilverDagger] playing { gScreen = Inventory })
  , ("inventory-full", carrying [minBound .. maxBound] playing { gScreen = Inventory })
  , ("weapon-rack", step world 0.01 noInput { inChoice = Just 2 } (served shopDay))
  , ("healing", step world 0.01 noInput { inDrink = True } crypt { gPlayer = (gPlayer crypt) { plHealth = 15 } })
  , ("iron-mace", equip IronMace Clothes crypt)
  , ("steel-mace", equip SteelMace Leather crypt)
  , ("silver-mace", equip SilverMace Plate crypt)
  , ("mace-swing", (equip SteelMace Leather crypt) { gSwing = Just (SwingDown, 0.27) })
  , ("dagger", equip SteelDagger Leather crypt)
  , ("dagger-swing", (equip SilverDagger Leather crypt) { gSwing = Just (SwingRight, 0.15) })
  , ("guard", guarded IronSword 0.4 0), ("guard-mace", guarded SteelMace 0.4 0), ("guard-dagger", guarded SilverDagger 0.4 0)
  , ("guard-start", guarded IronSword 0.02 0), ("guard-rising", guarded IronSword 0.05 0), ("guard-hit", guarded IronSword 0.4 0.9), ("guard-timed", guarded IronSword 0.1 1.7)
  , ("steel", equip SteelSword Leather crypt)
  , ("silver", equip SilverSword Plate crypt)
  , ("map", (at Wilds 256 250 0.4 playing) { gScreen = Automap 0 })
  , ("crypt", crypt)
  , ("fight", withMobs [(LSkeleton, 0, 2.4, Winding 0.3), (LGhoul, 1.4, 3.6, Hunting), (LRat, -1.3, 2.8, Hunting)] crypt { gSwing = Just (SwingRight, 0.12) })
  ] ++ [ ("cast" ++ show i, iterate (step world 0.05 noInput) (step world 0.01 noInput { inCast = True } crypt) !! i) | i <- [0 .. 4 :: Int] ] ++
  [ ("lich", withMobs [(LLich, 0.4, 3.2, Hunting), (LSkeleton, -1.2, 3, Dead)] crypt { gHurt = 0.3 })
  , ("wolves", lookUp (-0.35) $ facingBy [-pi / 2, -pi / 2, pi] $ pack [(-1.6, 4.4, Hunting, 0.2), (1.8, 5.5, Hunting, 0.6), (0.2, 2.6, Winding 0.3, 0)])
  , ("wolf-near", lookUp (-0.35) $ pack [(0, 2, Winding 0.1, 0)]), ("wolf-spring", lookUp (-0.2) $ pack [(0, 2, Striking 1.39, 0)]), ("wolf-reeling", lookUp (-0.35) $ pack [(0, 2, Reeling 0.9, 0)])
  , ("wolves-running", lookUp (-0.25) $ facingBy [pi, -pi / 2, 0, pi / 2] $ pack [ (x, 4.5, Hunting, 0.3) | x <- [-2.4, -0.7, 0.7, 2.4] ])
  , ("wolves-dying", lookUp (-0.35) $ pack [(-1.2, 3, Dead, 0.15), (0.1, 3.4, Dead, 0.45), (1.3, 3, Dead, 9)])
  , ("wolf-bite", lookUp (-0.35) $ pack [(-0.4, 2.2, Striking 1.3, 0), (0.9, 3.4, Dead, 0)])
  , ("wraith-near", withMobs [(LWraith, 0, 2, Hunting)] crypt), ("wraith-rearing", withMobs [(LWraith, 0, 2, Winding 0.05)] crypt), ("wraith-raking", withMobs [(LWraith, 0, 2, Striking 0.4)] crypt), ("wraith-reeling", withMobs [(LWraith, 0, 2, Reeling 0.9)] crypt)
  , ("wraith-dying", lookUp (-0.2) (aged [0.25, 0.45, 9] (withMobs [ (LWraith, s, 3.4, Dead) | s <- [-1.7, -0.1, 1.4] ] crypt)))
  , ("wraith", withMobs [(LWraith, 0.3, 2.4, Hunting), (LWraith, -1.2, 3.4, Winding 0.2), (LWraith, 1.4, 2.8, Dead)] crypt)
  , ("mimic", lookUp (-0.35) $ withMobs [(LMimic, 0.9, 2.4, Winding 0.2), (LMimic, -0.2, 2.6, Hunting), (LMimic, -1.2, 2.8, Dead)] crypt)
  , ("mimic-hidden", lookUp (-0.35) $ withMobs [(LMimic, -0.7, 2.4, Calm)] crypt { gItems = M.insert Crypt [itemAt (plX (gPlayer crypt) + 0.7) (plZ (gPlayer crypt) + 2.4)] (gItems crypt) })
  , ("gravecaller-near", withMobs [(LCaller, 0, 2, Hunting)] crypt), ("gravecaller-calling", withMobs [(LCaller, 0, 2.4, Winding 0.05)] crypt), ("gravecaller-striking", withMobs [(LCaller, 0, 2, Striking 0.4)] crypt), ("gravecaller-reeling", withMobs [(LCaller, 0, 2, Reeling 0.9)] crypt)
  , ("gravecaller-dying", lookUp (-0.2) (aged [0.25, 0.45, 9] (withMobs [ (LCaller, s, 3.4, Dead) | s <- [-1.7, -0.1, 1.4] ] crypt)))
  , ("gravecaller", withMobs [(LCaller, 0.3, 3, Winding 0.5), (LCaller, -1.1, 3.2, Hunting), (LSkeleton, 1.3, 2.6, Dead)] crypt)
  , ("ironbound-near", withMobs [(LIronbound, 0, 2, Hunting)] crypt), ("ironbound-lifting", withMobs [(LIronbound, 0, 2.4, Winding 0.05)] crypt), ("ironbound-striking", withMobs [(LIronbound, 0, 2, Striking 0.4)] crypt), ("ironbound-reeling", withMobs [(LIronbound, 0, 2, Reeling 0.4)] crypt)
  , ("ironbound-dying", lookUp (-0.2) (aged [0.25, 0.45, 9] (withMobs [ (LIronbound, s, 3.4, Dead) | s <- [-1.7, -0.1, 1.4] ] crypt)))
  , ("ironbound", withMobs [(LIronbound, 0.3, 2.6, Hunting), (LIronbound, -1.3, 3, Winding 0.3), (LIronbound, 1.5, 3, Dead)] crypt)
  , ("ironbound-charged", charged (withMobs [(LIronbound, -0.7, 2.4, Hunting), (LIronbound, 0.8, 2.4, Striking 0.4)] crypt))
  , ("ironbound-open", withMobs [(LIronbound, -0.7, 2.4, Reeling 1), (LIronbound, 0.7, 2.4, Frozen 2)] crypt)
  , ("frostbolt", iterate (step world 0.05 noInput) (step world 0.01 noInput { inSpell = True, inCast = True } crypt) !! 3)
  , ("blink", let g = withMobs [(LGhoul, 0, 1.6, Winding 0.2)] crypt in step world 0.03 noInput { inBlink = True, inForward = -1 } g)
  , ("recall", let g = step world 0.01 noInput { inCast = True } crypt { gPlayer = (gPlayer crypt) { plSpell = Recall } } in step world 0.01 noInput { inCast = True } g { gCast = Nothing })
  , ("bones-near", withMobs [(LSkeleton, 0, 1.7, Hunting)] crypt), ("bones-walking", aged [0, 0.2, 0.4, 0.6] (withMobs [(LSkeleton, -1.2, 2.4, Hunting), (LSkeleton, -0.6, 4, Hunting), (LSkeleton, 0.8, 5.6, Hunting), (LSkeleton, 1.1, 3, Hunting)] crypt)), ("bones-struck", withMobs [(LSkeleton, 0, 1.8, Striking 0.4)] crypt), ("bones-reeling", withMobs [(LSkeleton, 0, 2, Reeling 0.9)] crypt)
  , ("bones-falling", aged [0.15, 0.45, 9] (withMobs [ (LSkeleton, s, 3, Dead) | s <- [-1.5, 0, 1.5] ] crypt))
  , ("rats", aged [0, 0.13, 0.25, 0.4] (withMobs [(LRat, -0.9, 2.2, Hunting), (LRat, 0.7, 2.6, Hunting), (LRat, -0.4, 4, Hunting), (LRat, 1.2, 5.5, Hunting)] crypt))
  , ("ghoul-near", withMobs [(LGhoul, 0, 1.7, Hunting)] crypt), ("ghouls", aged [0, 0.25, 0.5, 0.75] (withMobs [(LGhoul, -1.1, 2.4, Hunting), (LGhoul, -0.4, 4, Hunting), (LGhoul, 0.9, 5.6, Hunting), (LGhoul, 1, 3, Hunting)] crypt))
  , ("ghoul-rearing", withMobs [(LGhoul, 0, 1.8, Winding 0.05)] crypt), ("ghoul-raking", withMobs [(LGhoul, 0, 1.8, Striking 0.48)] crypt), ("ghoul-reeling", withMobs [(LGhoul, 0, 1.8, Reeling 0.9)] crypt)
  , ("ghouls-dying", lookUp (-0.2) (aged [0.25, 0.45, 9] (withMobs [ (LGhoul, s, 3.4, Dead) | s <- [-1.8, -0.1, 1.4] ] crypt)))
  , ("lich-near", withMobs [(LLich, 0, 2, Hunting)] crypt), ("lich-calling", withMobs [(LLich, 0, 2, Winding 0.1)] crypt), ("lich-striking", withMobs [(LLich, 0, 2, Striking 0.48)] crypt), ("lich-reeling", withMobs [(LLich, 0, 2, Reeling 0.9)] crypt)
  , ("lich-casting", aged [2.45, 0.05] (withMobs [(LLich, -0.8, 5, Hunting), (LLich, 0.8, 5, Hunting)] crypt)), ("lich-dying", lookUp (-0.2) (aged [0.25, 0.45, 9] (withMobs [ (LLich, s, 3.4, Dead) | s <- [-1.7, -0.1, 1.4] ] crypt)))
  , ("rat-coiled", lookUp (-0.35) (withMobs [(LRat, 0, 1.8, Winding 0.12)] crypt)), ("rat-springing", lookUp (-0.35) (withMobs [(LRat, 0, 1.8, Striking 0.48)] crypt)), ("rat-reeling", lookUp (-0.35) (withMobs [(LRat, 0, 1.8, Reeling 0.9)] crypt))
  , ("rats-dying", lookUp (-0.35) (aged [0.15, 0.35, 9] (withMobs [ (LRat, s, 2.4, Dead) | s <- [-1.1, 0, 1.1] ] crypt)))
  , ("frozen", withMobs [(LSkeleton, -0.9, 2.6, Frozen 2), (LGhoul, 0.2, 2.9, Frozen 2), (LWraith, 1.3, 2.8, Frozen 2)] crypt)
  , ("frozen-more", withMobs [(LCaller, -1.1, 2.8, Frozen 2), (LLich, 1.2, 2.8, Frozen 2), (LMimic, 0.4, 2.2, Frozen 2), (LRat, -0.4, 2.2, Frozen 2)] crypt)
  , ("frozen-wolf", lookUp (-0.35) $ facingBy [-pi / 2, pi] $ pack [(-0.5, 2.8, Frozen 2, 0.2), (1.2, 3.6, Hunting, 0.6)])
  , ("door", door)
  , ("job-offer", offered)
  , ("job-map", (at Wilds 256 250 0.4 working) { gScreen = Automap 0 })
  , ("barrow", at Wilds 400 276 0.15 working)
  , ("hollow", at Wilds 110 205 0 working)
  , ("tomb", at Wilds 330 86 0.2 working)
  , ("job-crypt", jobCrypt)
  , ("job-sheet", working { gScreen = Sheet })
  , ("stairs-down", stairsDown), ("stairs-up", stairsUp), ("gallery", gallery), ("bridge", bridge)
  , ("portcullis", barred 0), ("portcullis-rising", barred 0.5), ("lever", levered M.empty), ("lever-down", levered (M.fromList [ (leDoor l, DoorState 1 True) | l <- lvLevers (wCrypt world) ]))
  , ("secret-shut", walled (const M.empty)), ("secret-sight", (walled (const M.empty)) { gPlayer = (gPlayer (walled (const M.empty))) { plSight = True } }), ("secret-opening", walled ($ 0.4)), ("secret-open", walled ($ 1))
  , ("spike-plate", trapped' Spikes M.empty), ("spikes", trapped' Spikes (M.fromList (zip [0 .. 9] (repeat 0.4)))), ("spikes-sight", let g = trapped' Spikes M.empty in g { gPlayer = (gPlayer g) { plSight = True } })
  , ("face", trapped' (Spitter 0 0 0 True) M.empty), ("face-lit", trapped' (Spitter 0 0 0 True) (M.fromList (zip [0 .. 9] (repeat 0.15))))
  , ("crypt-map-traps", let g = trapped' Spikes M.empty in g { gScreen = Automap 0, gSeen = S.fromList [ (x, z, k) | x <- [0 .. 40], z <- [0 .. 40], k <- [0 .. 3] ], gTraps = M.fromList (zip [0 .. 9] (repeat rearm)) })
  , ("pool", pooled), ("flood", flooded 0), ("flood-draining", flooded 0.5), ("flood-drained", flooded 1)
  , ("crypt-map-water", (flooded 0) { gScreen = Automap 0, gSeen = S.fromList [ (x, z, k) | x <- [0 .. 40], z <- [0 .. 40], k <- [0 .. 3] ], gDoors = M.empty })
  ] ++ [ ("crypt-" ++ map toLower (show t) ++ (if i == 0 then "" else "-other"), themed t i) | t <- [Ossuary ..], i <- [0, 1 :: Int] ] ++
  [ ("crypt-map-found", crypt { gScreen = Automap 0, gSeen = gSeen explored, gDoors = allAt 1 })
  , ("crypt-map-below", crypt { gScreen = Automap (-1), gSeen = gSeen explored })
  , ("crypt-map", crypt { gScreen = Automap 0, gSeen = gSeen explored })
  , ("sight-map", (sighted crypt) { gScreen = Automap 0, gSeen = gSeen explored })
  , ("sight-village", (sighted (settled (at Wilds 256 250 0.4 playing))) { gScreen = Automap 0 })
  , ("sight-mimic", sighted (lookUp (-0.35) $ withMobs [(LMimic, -0.7, 2.4, Calm)] crypt { gItems = M.insert Crypt [itemAt (plX (gPlayer crypt) + 0.7) (plZ (gPlayer crypt) + 2.4)] (gItems crypt) }))
  , ("friend-front", posed 0 (map (\a -> (a, id)) garbs)), ("friend-back", posed pi (map (\a -> (a, id)) garbs)), ("friend-side", posed (pi / 2) (map (\a -> (a, id)) garbs))
  ] ++ [ ("friend-poses-" ++ name, posed yaw [(Leather, \m -> m { meSwing = Just (SwingDown, 0.05) }), (Chain, \m -> m { meSwing = Just (SwingDown, 0.25) }), (Clothes, \m -> m { meGuard = Guard (Just 0.5) 0 0 }), (Plate, \m -> m { meCast = Just 0.1 }), (Leather, \m -> m { meHelping = Just (0, 1) }), (Chain, \m -> m { mePlayer = (mePlayer m) { plBob = pi / 2 } })])
       | (name, yaw) <- [("front", 0), ("back", pi), ("left", pi / 2), ("right", -pi / 2)] ] ++
  [ ("slain", crypt { gScreen = Slain }), ("fallen", seenBy 1 helping), ("all-slain", friend { gScreen = Slain }), ("helping", helping), ("leaving", crypt { gScreen = Leaving, gLog = [(3, "Game saved.")] })
  ]
  where
    start = newGame world seed
    playing = start { gScreen = Playing }
    -- Other players in a row, all turned by so much from looking back.
    garbs = [Clothes, Leather, Chain, Plate]
    posed turn how = row { gFellows = M.fromList [ (i, f ((gFellows (join i (gPlayer row) row) M.! i) { mePlayer = (gPlayer row) { plX = plX (gPlayer row) + across * cos yaw + 4 * sin yaw, plZ = plZ (gPlayer row) - across * sin yaw + 4 * cos yaw, plYaw = yaw + pi + turn, plArmour = a, plWeapon = w, plBob = 0 } }))
                                                 | (i, (a, f), w) <- zip3 [1 ..] how [IronSword, SteelMace, SilverSword, SteelDagger, IronMace, SteelSword], let across = 5.2 / fromIntegral (length how) * (fromIntegral i - fromIntegral (length how + 1) / 2) ] }
      where row = settled (at Wilds 256 212 0 playing) { gMobs = M.empty }
            yaw = plYaw (gPlayer row)
    tavern = served (entered Tavern home playing { gQuest = Rewarded })
    tavernDay = within Tavern home; shopDay = within Store home; chapelDay = within Temple home
    studyDay = within Enchanter city
    rich g = g { gPlayer = (gPlayer g) { plGold = 5000 } }
    charming g = g { gPlayer = (gPlayer g) { plRings = [minBound .. maxBound], plWorn = [LongStep, LastBreath], plDim = True, plCharms = M.fromList [(SilverSword, Charm Riposte 11), (SteelMace, Charm Reaping 25), (IronMace, Charm Flame 0)] } }
    city = head' home [ t | t <- towns, tnKind t == City ]
    within s t = settled (entered s t playing)
    -- Through a settlement's door, and then up to whoever keeps the place.
    entered s t g = case [ q | q <- lvPortals (wWilds world), ptService q == s, tnId (fst (townNear (ptX q) (ptZ q))) == tnId t ] of
      q : _ | Just r <- roomBehind (ptX q) (ptZ q), (x, z, yaw) <- rmOutside r -> step world 0.01 noInput { inUse = True } (at Wilds x z (yaw + pi) g)
      _ -> g
    served g = step world 0.01 noInput { inUse = True } (until (\h -> any (close h) (M.findWithDefault [] Indoors (gMobs h))) (step world 0.05 noInput { inForward = 1 }) g { gLog = [] })
    close h m = mbLook m `elem` [LInnkeeper, LMerchant, LAcolyte, LEnchanter] && sqrt ((mbX m - plX (gPlayer h)) ^ (2 :: Int) + (mbZ m - plZ (gPlayer h)) ^ (2 :: Int)) < 2.6
    evening g = let (x, z, yaw) = maybe (0, 0, 0) rmOutside (roomAt (plX (gPlayer g)) (plZ (gPlayer g))) in settled (step world 0.01 noInput { inUse = True } (at Wilds x z (yaw + pi) g { gClock = 20 * 60 }))
    turned a g = g { gPlayer = (gPlayer g) { plYaw = plYaw (gPlayer g) + a } }
    advanced d g = iterate (step world 0.05 noInput { inForward = 1 }) g !! round (d / 0.16 :: Float)
    choose n = step world 0.01 noInput { inChoice = Just n }
    offered = choose 3 tavern
    delivery = head' offered [ g | n <- [0 .. 7], let g = choose 3 tavern { gJobsOffered = n }, Deliver _ <- [jbGoal (jobOnOffer g)] ]
    working = choose 1 offered
    jobCrypt = let w = worldFor world working; ((x, y, z), yaw) = lvStart (wCrypt w)
               in working { gArea = Crypt, gLog = [], gPlayer = (gPlayer working) { plX = x, plZ = z + 0.6, plY = y, plYaw = yaw } }
    -- Coming into the first of some towns, or standing somewhere typical.
    visit ts = let (x, z, yaw) = arrival (head' home ts) in settled (at Wilds x z yaw playing)
    along l = let (x, z, yaw) = head' (256, 256, 0) [ (a, b, atan2 (c - a) (d - b)) | r <- roads, let p = rdPath r, ((a, b), (c, d)) <- drop 9 (zip p (drop 1 p)), landAt a b == l, landAt c d == l, snd (townNear a b) > 280 ] in settled (at Wilds x z yaw playing)
    country l ok = let (x, z) = head' (256, 256) [ (a, b) | i <- [0 .. 9999 :: Int], let a = 256 + 3400 * (2 * hash 1 i 0 - 1), let b = 256 + 3400 * (2 * hash 2 i 0 - 1), landAt a b == l, ok (groundAt a b), snd (townNear a b) > 300, roadDist a b > 30 ] in settled (at Wilds x z 0.6 playing)
    head' d xs = case xs of (y : _) -> y; [] -> d
    ambushed = let g = head' playing [ h | k <- [0 .. 40], let h = step world 0.01 noInput { inUse = True } playing { gScreen = Travel 5, gClock = 21 * 60, gRolls = k }, "Wolves have your scent!" `elem` map snd (gLog h) ]
               in iterate (step world 0.05 noInput { inTurn = 0.11 }) g !! 29
    -- Looking up at one of some birds, from in the open and so far to the south.
    watching f d = head' playing [ lookUp (atan2 (bdY b - plY (gPlayer g) - eyeHeight) d - 0.1) g { gClock = noon }
                                 | t <- towns, i <- [-3 .. 3 :: Int], j <- [-3 .. 3 :: Int], b <- birdsNear noon (tnX t + 400 * fromIntegral i) (tnZ t + 400 * fromIntegral j), bdFowl b == f
                                 , let x = bdX b, let z = bdZ b - d, groundAt x z > waterLevel + 1, and [ (a - x) ^ (2 :: Int) + (c - z) ^ (2 :: Int) > 90 | Prop _ a _ c _ _ <- lvPropsNear (wWilds world) x z 10 ], let g = at Wilds x z 0.12 playing ]
      where noon = 12 * 60
    snowy = [ t | t <- towns, groundAt (tnX t) (tnZ t) > snowLine ]
    -- In heavy rain on the first day that has it at such an hour, or when so
    -- much of the sky has clouded over before some rain.
    rained hour g = g { gClock = head' 0 [ t | day <- [0 .. 999], let t = 1440 * day + 60 * hour, wtFall (weatherAt t) > 0.85 ] }
    clouding hour k = head' 0 [ t | day <- [0 .. 999], minute <- [0, 0.25 .. 60], let t = 1440 * day + 60 * hour + minute, abs (wtCloud (weatherAt t) - k) < 0.03, wtCloud (weatherAt (t + 0.25)) > wtCloud (weatherAt t) ]
    settled g = iterate (step world 0.05 noInput) g !! 4
    sighted g = step world 0.01 noInput { inCast = True } g { gPlayer = (gPlayer g) { plSpell = TrueSight } }
    lookUp a g = g { gPlayer = (gPlayer g) { plPitch = a } }
    equip w a g = g { gPlayer = (gPlayer g) { plWeapon = w, plArmour = a } }
    guarded w t k = (equip w Leather (withMobs [(LSkeleton, 0, 2, if k > 1 then Reeling 1 else Winding 0.3)] crypt)) { gGuard = Guard (Just t) 0 k }
    carrying ws g = g { gPlayer = (gPlayer g) { plWeapon = ws !! (length ws `div` 2), plPack = ws } }
    at a x z yaw g = g { gArea = a, gPlayer = (gPlayer g) { plX = x, plZ = z, plY = lvFloor (level world a) x 1000 z, plYaw = yaw } }
    itemAt x z = Item (LootGold 9) x (lvFloor (wCrypt world) x 1000 z) z
    ((cx, _, cz), cyaw) = lvStart (wCrypt world)
    crypt = settled (at Crypt cx (cz + 0.6) cyaw playing)
    explored = foldl (\g q -> step world 0.01 noInput (standing q 0 g) { gScreen = Playing }) crypt (concat [ [a, b] | (a, b, _) <- runs ] ++ map snd (take 14 (lvSpawns (wCrypt world))))
    friend = lookUp (-0.55) (seenBy 0 (onward (seenBy 1 (join 1 (gPlayer crypt) crypt)) { gScreen = Slain }))
    onward g = let q = gPlayer g in g { gPlayer = q { plX = plX q + 1.7 * sin (plYaw q), plZ = plZ q + 1.7 * cos (plYaw q) } }
    helping = foldl (\g _ -> step world 0.05 noInput { inUse = True } g) friend [1 .. 10 :: Int]
    withMobs ms g =
      let p = gPlayer g
      in g { gMobs = M.insert Crypt [ Mob l x (lvFloor (wCrypt world) x 1000 z) z 20 (if st == Dead then 9 else 0.1) 0 False [] i nobody st | (i, (l, s, f, st)) <- zip [0 ..] ms, let x = plX p + s, let z = plZ p + f ] (gMobs g) }
    aged as g = g { gMobs = M.adjust (zipWith (\a m -> m { mbAnim = a }) as) Crypt (gMobs g) }
    charged g = g { gMobs = M.map (map (\m -> m { mbCharged = True })) (gMobs g) }
    facingBy yaws g = g { gMobs = M.adjust (zipWith (\y m -> m { mbYaw = y }) yaws) Wilds (gMobs g) }
    pack ms = let g = (at Wilds 256 345 0 playing) { gClock = 22 * 60 }
              in g { gMobs = M.insert Wilds [ Mob LWolf (256 + x) (groundOf (wWilds world) (256 + x) (345 + z)) (345 + z) 16 a 0 False [] i nobody st | (i, (x, z, st, a)) <- zip [0 ..] ms ] (gMobs g) }
    door = case V.toList (lvDoors (wCrypt world)) of
      (d : _) | dSpansX d -> facing (dX d, dY d, dZ d - 3) 0
              | otherwise -> facing (dX d - 3, dY d, dZ d) 1.57
      [] -> crypt
    -- Standing somewhere in the crypt, on the storey around some height.
    standing (x, y, z) yaw g = g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plY = lvFloor (wCrypt world) x (y + 0.3) z, plZ = z, plYaw = yaw } }
    cells = plCells (cryptPlan (wSpec world))
    cellAt (x, z, _) c = ((fromIntegral x + 0.5) * cellSize, cFloor c, (fromIntegral z + 0.5) * cellSize)
    way (dx, dz) = atan2 (fromIntegral dx) (fromIntegral dz) :: Float
    -- Where each run of stairs starts and ends, and the way it climbs.
    runs = [ (cellAt a p, cellAt b q, d) | ((x, z, k), c) <- M.toList cells, Just d@(dx, dz) <- [cStairs c], let a = (x - dx, z - dz, k), let b = (x + 3 * dx, z + 3 * dz, k + 1)
           , Just p <- [M.lookup a cells], cStairs p == Nothing, Just q <- [M.lookup b cells] ]
    stairsUp = head' crypt [ settled (standing a (way d) playing) | (a, _, d) <- runs ]
    stairsDown = lookUp (-0.45) (head' crypt [ settled (standing b (way d + pi) playing) | (_, b, d) <- runs ])
    -- Two cells back from a portcullis, before a lever, and before a secret door.
    allAt o = M.fromList [ (i, DoorState o True) | i <- [0 .. V.length (lvDoors (wCrypt world)) - 1] ]
    barred o = head' crypt [ settled (standing (dX d - 4 * ox, dY d, dZ d - 4 * oz) (atan2 ox oz) playing { gDoors = if o > 0 then allAt o else M.empty })
                           | d <- V.toList (lvDoors (wCrypt world)), Portcullis <- [dMake d], let (ox, oz) = if dSpansX d then (0, 1) else (1, 0) ]
    levered ds = head' crypt [ settled (standing (x, leY l, z) (atan2 (leX l - x) (leZ l - z) + 0.2) playing { gDoors = ds })
                             | l <- lvLevers (wCrypt world), let mid v = (fromIntegral (floor (v / cellSize) :: Int) + 0.5) * cellSize, let (x, z) = (2 * mid (leX l) - leX l, 2 * mid (leZ l) - leZ l) ]
    -- In the first job's crypt that has a secret door.
    walled f = head' crypt [ iterate (step w 0.05 noInput) h { gDoors = f (allAt' w) } !! 4
                            | n <- [0 .. 30], let job = playing { gQuest = Rewarded, gJobsOffered = n, gJob = Just (jobOnOffer playing { gQuest = Rewarded, gJobsOffered = n }) }, let w = worldFor world job
                            , d <- V.toList (lvDoors (wCrypt w)), Secret into _ <- [dMake d], let i = fromIntegral into, let (ox, oz) = if dSpansX d then (0, i) else (i, 0)
                            , let h = job { gArea = Crypt, gPlayer = (gPlayer job) { plX = dX d - 3 * ox + 0.5 * oz, plY = dY d, plZ = dZ d - 3 * oz + 0.5 * ox, plYaw = atan2 ox oz } } ]
    -- Before the plate of some trap, looking down at it, or up along to its face.
    trapped' make ts = head' crypt
      [ iterate (step w 0.05 noInput) h !! 4
      | n <- [0 .. 30], let job = playing { gQuest = Rewarded, gJobsOffered = n, gJob = Just (jobOnOffer playing { gQuest = Rewarded, gJobsOffered = n }) }, let w = worldFor world job
      , t <- V.toList (lvTraps (wCrypt w))
      , (ox, oz, tilt) <- case (make, tpMake t) of
          (Spikes, Spikes) -> [ (a, b, -0.35) | (a, b) <- take 1 [ d | d@(i, j) <- [(0, 1), (1, 0)], not (lvSolid (wCrypt w) (tpX t - 2.5 * i) (tpY t + 1) (tpZ t - 2.5 * j)) ] ]
          (Spitter {}, Spitter x _ z _) -> let d = sqrt ((x - tpX t) ^ (2 :: Int) + (z - tpZ t) ^ (2 :: Int)) in [ ((x - tpX t) / d, (z - tpZ t) / d, -0.12) | d < 9 ]
          _ -> []
      , let h = job { gArea = Crypt, gTraps = ts, gPlayer = (gPlayer job) { plX = tpX t - 2.2 * ox, plY = tpY t, plZ = tpZ t - 2.2 * oz, plYaw = atan2 ox oz, plPitch = tilt } } ]
    jobCrypts = [ (w, job { gArea = Crypt }) | n <- [0 .. 30], let job = playing { gQuest = Rewarded, gJobsOffered = n, gJob = Just (jobOnOffer playing { gQuest = Rewarded, gJobsOffered = n }) }, let w = worldFor world job ]
    -- Before a dip full of water, and at the edge of a pool.
    flooded o = head' crypt
      [ iterate (step w 0.01 noInput) g { gDoors = if o > 0 then allAt' w o else M.empty, gPlayer = (gPlayer g) { plX = dX d - 4.6 * ox, plY = dY d + floodDepth, plZ = dZ d - 4.6 * oz, plYaw = atan2 ox oz, plPitch = -0.25 } } !! 2
      | (w, g) <- jobCrypts, d <- V.toList (lvDoors (wCrypt w)), Flood _ <- [dMake d], let (ox, oz) = if dSpansX d then (0, 1) else (1, 0) , not (lvSolid (wCrypt w) (dX d - 4.6 * ox) (dY d + 2) (dZ d - 4.6 * oz)) ]
    pooled = head' crypt
      [ iterate (step w 0.01 noInput) g { gItems = M.insert Crypt [Item (LootGold 5) (px + 3) (py - 0.42) pz] (gItems g), gPlayer = (gPlayer g) { plX = px - 3.5, plY = py + 0.2, plZ = pz, plYaw = pi / 2, plPitch = -0.2 } } !! 20
      | (w, g) <- jobCrypts, (py, ns) <- plPools (cryptPlan (wSpec w)), length ns > 20, (x, z, _) <- ns
      , let (px, pz) = ((fromIntegral x + 0.5) * cellSize, (fromIntegral z + 0.5) * cellSize)
      , and [ not (lvSolid (wCrypt w) (px + i) (py + 0.5) pz) | i <- [-4.5, -3 .. 6] ] ]
    -- Across a room from one of its corners, where the most is lying about.
    themed t i = head' crypt (drop i (map snd (sortOn (negate . fst)
      [ (length near', job { gArea = Crypt, gMobs = M.empty, gPlayer = (gPlayer job) { plX = px, plY = cFloor c, plZ = pz, plYaw = atan2 (qx - px) (qz - pz), plPitch = -0.08 } })
      | n <- take 1 [ k | (k, _) <- zip [0 ..] sites, themeAt k == t ]
      , let job = playing { gQuest = Rewarded, gJob = Just (jobOnOffer playing { gQuest = Rewarded }) { jbSite = n, jbTier = 5, jbGoal = Fetch } }, let w = worldFor world job
      , let cs = plCells (cryptPlan (wSpec w)), (_, Chamber x z k wide deep) <- drop 1 (plRooms (cryptPlan (wSpec w)))
      , Just c <- [M.lookup (x, z, k) cs], and [ M.member (x + a, z + b, k) cs | (a, b) <- [(1, 0), (0, 1), (1, 1), (2, 2), (1, 2), (2, 1)] ]
      , let (px, pz) = ((fromIntegral x + 0.5) * cellSize, (fromIntegral z + 0.5) * cellSize); (qx, qz) = (px + fromIntegral (wide - 1) * cellSize, pz + fromIntegral (deep - 1) * cellSize)
      , let near' = [ () | Prop _ a b d _ _ <- lvPropsNear (wCrypt w) 0 0 99, a > px, a < qx + 1.2, d > pz, d < qz + 1.2, abs (b - cFloor c) < 3 ] ])))
    allAt' w o = M.fromList [ (i, DoorState o True) | i <- [0 .. V.length (lvDoors (wCrypt w)) - 1] ]
    -- Places above a hall with a drop into it.
    tall c = cRoom c >= 0 && cCeil c - cFloor c > 5.5
    over (x, z, k) = maybe False tall (M.lookup (x, z, k - 1) cells) && M.notMember (x, z, k) cells
    edges = [ (n, c, d) | (n@(x, z, k), c) <- M.toList cells, d@(dx, dz) <- [(1, 0), (-1, 0), (0, 1), (0, -1)], and [ over (x + i * dx, z + i * dz, k) | i <- [1 .. 3] ] ]
    gallery = lookUp (-0.45) (head' crypt [ settled (standing (cellAt n c) (way d + 0.3) playing) | (n, c, d) <- edges ])
    bridge = lookUp 0.2 (head' crypt [ settled (standing (cellAt q c) (way (-dx, -dz) + 0.35) playing) | ((x, z, k), _, (dx, dz)) <- edges, i <- [4, 3, 2], let q = (x + i * dx, z + i * dz, k - 1), Just c <- [M.lookup q cells], tall c ])
    facing q yaw = standing q yaw playing { gDoors = M.fromList [(0, DoorState 0.35 True)] }
