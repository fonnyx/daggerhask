-- | The story, and the endless work to be had in taverns.
module Daggerhask.Game.Jobs
  ( jobOnOffer, innkeeper, showOffer, jobPitch, passOver, takeJob, closeJob, getPaid, fulfil, meetCaptive
  , checkQuarry, objective, questLine
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

import Daggerhask.Dungeon (Goal (..), buildCrypt)
import Daggerhask.Game.Creatures
import Daggerhask.Game.Setting
import Daggerhask.Game.State
import Daggerhask.Noise (hashI)
import Daggerhask.Province
import Daggerhask.Sprites (Look (..))
import Daggerhask.World

-- | The job the innkeeper here would describe now. Every offer has its own
-- crypt, and consecutive offers are never at the same site.
jobOnOffer :: Game -> Job
jobOnOffer g = Job
  { jbSeed = 1000 + pick 900000 1, jbSite = site, jbTier = tier
  , jbPay = (case goal of Deliver _ -> 30 + 5 * tier; _ -> 60 + 30 * tier) + 5 * pick 8 2 + 10 * round (away / 400)
  , jbHome = tnId t, jbGoal = goal, jbTarget = target, jbState = Underway }
  where
    n = gJobsOffered g
    t = here g
    pick k salt = hashI k (gSeed g + 7000 + salt) n 3
    choose xs salt = xs !! pick (length xs) salt
    tier = min 10 (1 + (level' - 1 + gJobsDone g) `div` 2)
    -- Of the party on average, whoever asks.
    level' = sum [ charLevel (playerOf k g) | k <- party g ] `div` length (party g)
    -- Mostly the settlement's own crypts, and now and then a neighbour's.
    (nearby, further) = ([ i | (i, s) <- crypts, stTown s == tnId t ], [ i | (i, s) <- crypts, stTown s `elem` map tnId (neighbours t) ])
    crypts = drop 1 (zip [0 ..] sites)
    site = case goal of
      Deliver _ -> -1
      _ | pick 3 9 == 0 -> further !! (n `mod` length further)
        | otherwise -> nearby !! (n `mod` length nearby)
    distance x z = sqrt ((x - tnX t) ^ (2 :: Int) + (z - tnZ t) ^ (2 :: Int))
    away = case goal of Deliver i -> distance (tnX (townAt i)) (tnZ (townAt i)); _ -> distance (stX (siteAt site)) (stZ (siteAt site))
    (goal, target) = case (n + gSeed g) `mod` 4 of
      0 -> (Slay (choose ([LSkeleton, LGhoul] ++ [ LWraith | tier >= 2 ] ++ [ l | tier >= 3, l <- [LLich, LIronbound] ] ++ [ LCaller | tier >= 4 ]) 4), choose ["Old Marrow", "the Pale Warden", "Hollow Bess", "Sir Aldous the Unquiet", "the Gravewright", "Mother Tallow", "the Lame Reeve"] 5)
      1 -> (Fetch, choose ["the Widow's Cup", "the Saltmarsh Chalice", "the Bellfounder's Goblet", "the Bishop's Cup", "the Wedding Cup of Harrow"] 6)
      2 -> (Deliver (tnId (choose (take 8 (drop 1 (sortOn (\o -> distance (tnX o) (tnZ o)) towns))) 10)), choose ["a sealed letter", "a locked casket", "a crate of medicines", "a bundle of deeds", "a wrapped blade", "a purse of rents"] 11)
      _ -> let who = pick 6 7 in (Rescue (LVillager who), choose (if odd who then ["Maud", "Elsbeth", "Rowena"] else ["Osric", "Wat", "Piers"]) 8)

innkeeper :: String -> Maybe Service -> Game -> Game
innkeeper s svc g = g { gScreen = Talk (tnTavern (here g)) s svc }

showOffer :: Game -> Game
showOffer g = innkeeper (jobPitch (jobOnOffer g)) (Just JobOffer) g

jobPitch :: Job -> String
jobPitch j = case jbGoal j of
  Deliver i -> let o = townAt i in "\"I've " ++ jbTarget j ++ " that has to get to " ++ lowerThe (tnTavern o) ++ " in " ++ tnName o ++ ", " ++ bearingName (tnX o - tnX t) (tnZ o - tnZ t) ++ ". They'll pay you " ++ show (jbPay j) ++ " gold when they have it. Don't open it.\""
  _ -> "\"" ++ story ++ " It's " ++ lies ++ ". Pays " ++ show (jbPay j) ++ " gold.\" (Danger " ++ show (jbTier j) ++ " of 10)"
  where
    t = townAt (jbHome j)
    site = siteAt (jbSite j)
    lies | stTown site == jbHome j = stWhere site
         | otherwise = "near " ++ tnName (townAt (stTown site)) ++ ", " ++ bearingName (stX site - tnX t) (stZ site - tnZ t)
    place = lowerThe (stName site)
    story = case jbGoal j of
      Slay l -> "Something has moved into " ++ place ++ ". They call it " ++ jbTarget j ++ ", " ++ withArticle (kindOf l) ++ " and stronger than most. " ++ (case l of LWraith -> "Bring silver or fire."; LIronbound -> "Bring a mace, and don't count on spells."; _ -> "Put it down.")
      Rescue _ -> jbTarget j ++ " went into " ++ place ++ " on a dare and hasn't come out. Find them, and clear the way home."
      _ -> capital (jbTarget j) ++ " lies in the deepest room of " ++ place ++ ", and the family wants it back."
    kindOf l = if l == LLich then "dead sorcerer" else nameOf l

passOver :: Game -> Game
passOver g = g { gJobsOffered = gJobsOffered g + 1 }

-- | Accept the job on offer: its crypt replaces the last one, along with any
-- marks set in there. That has to wait until everyone is out of it.
takeJob :: Game -> Game
takeJob g
  | not (null (fellowsIn Crypt g)) = innkeeper "\"You've left somebody down that last crypt. See to them first.\"" Nothing g
  | otherwise = asEach (party g) fade $ sayAll ("Your compass points to " ++ target ++ ".") g'
    { gMobs = M.insert Crypt (mobsIn spec crypt) (gMobs g), gItems = M.insert Crypt (itemsIn crypt) (gItems g) }
  where
    fade h | fmap mkArea (gMark h) == Just Crypt = say "You feel your mark fade away." h { gMark = Nothing }
           | otherwise = h
    g' = passOver g { gJob = Just (jobOnOffer g), gDoors = M.empty, gTraps = M.empty, gSeen = S.empty }
    target = case jbGoal (jobOnOffer g) of Deliver i -> tnName (townAt i); _ -> lowerThe (cryptName g')
    spec = cryptSpec g'
    crypt = buildCrypt spec

closeJob :: Game -> Game
closeJob g = g { gJob = fmap (\j -> j { jbState = Closed }) (gJob g) }

getPaid :: Job -> Game -> Game
getPaid j g = asEach (party g) (say ("You are paid " ++ show (jbPay j) ++ " gold.") . onPlayer (\p -> p { plGold = plGold p + jbPay j })) (closeJob g) { gJobsDone = gJobsDone g + 1 }

fulfil :: String -> Game -> Game
fulfil s g = sayAll (s ++ " Return to " ++ lowerThe (tnTavern (townAt (maybe 0 jbHome (gJob g)))) ++ ".") g { gJob = fmap (\j -> j { jbState = Fulfilled }) (gJob g) }

meetCaptive :: Job -> Game -> Game
meetCaptive j g
  | jbState j == Underway = speak "\"You came! I thought I'd die down here. Go on ahead, and I'll follow the way you cleared.\"" (fulfil (jbTarget j ++ " is safe.") g)
  | otherwise = speak "\"Go on, I'm right behind you.\"" g
  where speak s h = h { gScreen = Talk (jbTarget j) s Nothing }

-- | Notice when a hunted monster has been killed.
checkQuarry :: Game -> Game
checkQuarry g = case (gJob g, M.lookup Crypt (gMobs g)) of
  (Just j, Just (m : _)) | Slay _ <- jbGoal j, jbState j == Underway, mbState m == Dead -> fulfil "It is done." g
  _ -> g

-- | Where the current quest leads, for the compass and map.
objective :: World -> Game -> Maybe (Float, Float)
objective world g
  | gArea g == Crypt = if done then let (x, _, z) = lvLead (wCrypt world) (playerAt (gPlayer g)) in Just (x, z) else Nothing
  | otherwise = case gJob g of
      Just j | jbState j == Underway, Deliver i <- jbGoal j -> tavern (townAt i)
             | jbState j == Underway -> gate
             | jbState j == Fulfilled -> tavern (townAt (jbHome j))
             | otherwise -> tavern (here g)
      Nothing -> case gQuest g of
        Seeking -> gate
        Rewarded -> tavern home
        _ -> case [ (mbX m, mbZ m) | m <- M.findWithDefault [] Wilds (gMobs g), mbLook m == LElder ] of (p : _) -> Just p; [] -> Nothing
  where
    done = maybe (gQuest g == Recovered) ((== Fulfilled) . jbState) (gJob g)
    gate = portal (EnterCrypt (openSite g)) (wWilds world)
    -- Once inside, to whoever keeps the bar.
    tavern t | gArea g == Indoors, here g `is` t, p : _ <- [ (mbX m, mbZ m) | m <- mobsHere g, mbLook m == LInnkeeper ] = Just p
             | otherwise = case [ (ptX q, ptZ q) | q <- lvPortals (wWilds world), ptService q == Tavern, fst (townNear (ptX q) (ptZ q)) `is` t ] of (p : _) -> Just p; [] -> Nothing
    is a b = tnId a == tnId b
    portal s lv = case [ (ptX q, ptZ q) | q <- lvPortals lv, ptService q == s ] of (p : _) -> Just p; [] -> Nothing

questLine :: Game -> String
questLine g = case gJob g of
  Just j | jbState j == Fulfilled -> let t = townAt (jbHome j) in "Collect your pay at " ++ lowerThe (tnTavern t) ++ " in " ++ tnName t ++ "."
         | jbState j == Underway -> case jbGoal j of
             Slay _ -> "Slay " ++ jbTarget j ++ inside j
             Rescue _ -> "Find " ++ jbTarget j ++ inside j
             Deliver i -> "Take " ++ jbTarget j ++ " to " ++ lowerThe (tnTavern (townAt i)) ++ " in " ++ tnName (townAt i) ++ "."
             _ -> "Recover " ++ jbTarget j ++ inside j
         | otherwise -> "Jobs done: " ++ show (gJobsDone g) ++ ". Any tavern may have more work."
  Nothing -> storyLine g
  where inside j = let s = siteAt (jbSite j) in " in " ++ lowerThe (stName s) ++ ", near " ++ tnName (townAt (stTown s)) ++ "."

storyLine :: Game -> String
storyLine g = case gQuest g of
  Unasked -> "Speak with Elder Maerwyn at the crossroads."
  Seeking -> "Recover the Ashen Chalice from the crypt to the north."
  Recovered -> "Return the Ashen Chalice to Elder Maerwyn."
  Rewarded -> "The Ashen Chalice is home. Ask at the Drowned Lantern for work."
