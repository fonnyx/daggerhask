{-# LANGUAGE OverloadedStrings #-}
-- | Checks on how two games find each other again after either was cut off,
-- crashed or left, over a pretend network that loses much, and on what becomes of
-- a player who is away.
module Reunion (reunionTests) where

import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64)

import Daggerhask.Bond
import Daggerhask.Game
import Daggerhask.Linked (alone, frame, linkUp, now, peer, setOut)
import qualified Daggerhask.Linked as Linked
import Daggerhask.Message
import Daggerhask.Noise (hash)
import Daggerhask.Rollback (Packet (..), checksum, partedAt, settled)
import Daggerhask.Save
import Daggerhask.World

-- | A program at some address: the game it has, if any, and all that it was told.
data End = End { enAt :: Int, enBond :: Bond Int, enGame :: Maybe BC.ByteString, enTold :: [Report] }

-- | What happens at some time, in sixtieths of a second.
type Event = Net -> Net

data Net = Net { neTime :: Int, neEnds :: [End], neMail :: [(Int, Int, Int, Message)], neSent :: Int, neOpen :: Int -> Int -> Bool }

reunionTests :: World -> [(String, Bool)]
reunionTests world =
  [ ("meeting: both play the host's game, unless only the friend has one", and
      [ map enGame (neEnds n) == [Just want, Just want]
      | (a, b, want) <- [(Nothing, Nothing, "new"), (Just "host's", Nothing, "host's"), (Nothing, Just "friend's", "friend's"), (Just "host's", Just "friend's", "host's")], seed <- [1 .. 8]
      , let n = run seed 0.3 (net [host a, caller 1 7 b]) 300 [] ])
  , ("meeting: a game of any size arrives whole, however much is lost", and
      [ map enGame (neEnds n) == [Just large, Just large] | size <- [1, partSize, partSize + 1, 300000], let large = BC.pack (take size (cycle ['a' .. 'z'])), loss <- [0, 0.4], let n = run 3 loss (net [host (Just large), caller 1 7 Nothing]) 2400 [] ])
  , ("meeting: if both give a game at once, both play the host's", and
      [ map enGame (neEnds n) == [Just "A", Just "B"] || map enGame (neEnds n) == [Just "A", Just "A"] && not (any (giving . enBond) (neEnds n))
      | seed <- [1 .. 20], let n = run seed 0.3 (net [host Nothing, caller 1 7 Nothing]) 500 [(200, gives 0 "A" . gives 1 "B")] ]
      && and [ map enGame (neEnds n) == [Just "A", Just "A"] | seed <- [1 .. 20], let n = run seed 0.3 (net [host Nothing, caller 1 7 Nothing]) 500 [(200, gives 1 "B"), (200, gives 0 "A")] ])
  , ("meeting: after a cut the two go on as before", let n = run 1 0.1 pair 1500 [(300, cut), (900, mended)]; m = run 1 0.1 pair 890 [(300, cut)] in and [ length [ () | Met _ <- enTold e ] == 1 && heards e > 700 | e <- neEnds n ] && all ((< 330) . heards) (neEnds m))
  , ("meeting: whoever starts their program again gets the game back", let n = run 2 0.2 pair 1200 [(400, again (caller 5 8 Nothing))] in map enGame (neEnds n) == [Just "host's", Just "host's"] && all ((> 300) . heards) (neEnds n))
  , ("meeting: if that is the host, the friend gives it back", let n = run 2 0.2 pair 1200 [(400, again (host Nothing))] in map enGame (neEnds n) == [Just "host's", Just "host's"] && all ((> 300) . heards) (neEnds n))
  , ("meeting: a host who went on alone during a cut is found again", let n = run 2 0.1 pair 1500 [(300, cut), (700, went 0 "later"), (900, mended)] in map enGame (neEnds n) == [Just "later", Just "later"])
  , ("meeting: a friend who leaves is told of, and may come back", let n = run 2 0 pair 900 [(300, leaves), (500, again (caller 6 9 Nothing))] in length [ () | e : _ <- [neEnds n], HungUp <- enTold e ] == 1 && map enGame (neEnds n) == [Just "host's", Just "host's"] && all ((> 300) . heards) (neEnds n))
  , ("meeting: nobody else gets in between the two", let n = run 4 0.1 (net [host (Just "host's"), caller 1 7 Nothing]) 900 [(200, comes (caller 2 9 (Just "stranger's")))] in map enGame (neEnds n) == [Just "host's", Just "host's", Just "stranger's"] && null [ () | [_, _, c] <- [neEnds n], Met _ <- enTold c ])
  , ("meeting: a friend whose address changes is still the friend", let n = run 4 0.1 pair 900 [(400, moved)] in and [ length [ () | Met _ <- enTold e ] == 1 && heards e > 700 | e <- neEnds n ])

  , ("away: whoever comes back is as they were, and beside the other", and
      [ let (away, g1) = setAside (seenBy k g); g2 = bringBack away (moved' g1); p = playerOf' (1 - k) g; q = playerOf' (1 - k) g2
        in party g1 == [k] && party g2 == [0, 1] && checksum g2 == checksum (seenBy (1 - k) g2)
           && (plGold q, plHealth q, plSlashing q, plWeapon q) == (plGold p, plHealth p, plSlashing p, plWeapon p) && playerAt q == playerAt (gPlayer (moved' g1))
      | (_, g) <- games, k <- [0, 1] ])
  , ("away: whoever had fallen has still fallen, and can be helped up", let g = seenBy 0 (seenBy 1 (snd deep)) { gScreen = Slain }; (away, g1) = setAside g; g2 = bringBack away g1 in downed g2 == [1] && focusName (fst deep) (snd deep) /= Just "Help them up" && focusName (fst deep) g2 == Just "Help them up")
  , ("away: a mark in a crypt is lost, and any other is kept", [ fmap mkArea (gMark (seenBy 1 (bringBack away g))) | a <- [Crypt, Wilds, Indoors], let (away, g) = setAside (seenBy 0 (seenBy 1 (snd deep)) { gMark = Just (Mark a 1 2 3 0 "there") }) ] == [Nothing, Just Wilds, Just Indoors])
  , ("away: somebody new is as able as the player, and unhurt", let g = (snd (setAside (snd deep))) { gPlayer = (gPlayer (snd deep)) { plSlashing = 70, plHealth = 3 } }; q = playerOf' 1 (bringBack Nothing g) in plSlashing q == 70 && plHealth q == plMaxHealth q && plHealth (gPlayer (bringBack Nothing g)) == 3)
  , ("away: whoever is there already is left alone", bringBack Nothing (snd deep) == snd deep)

  , ("handing over: a game is the same on the other side", and [ fmap checksum (readSave (show g')) == Just (checksum g) | (_, g) <- games, g' <- [g, seenBy 1 g] ])
  , ("handing over: and small enough", and [ length (show g) < partSize * 100 | (_, g) <- games ])
  , ("handing over: both play on alike from the middle of anything", and [ alike w g | (w, g) <- games ])
  , ("saving: with a friend, both are kept, in no menu, but the fallen stay down", let g = keepable (seenBy 0 ((seenBy 1 (snd deep)) { gScreen = Inventory, gWish = Just (RestUntil 60) })) { gScreen = Leaving }; h = keepable (seenBy 0 ((seenBy 1 (snd deep)) { gScreen = Slain })) in map (gScreen . flip seenBy g) [0, 1] == [Playing, Playing] && isNothing (gWish (seenBy 1 g)) && gScreen (seenBy 1 h) == Slain && readSave (show g) == Just g)
  , ("saving: alone, it is as it always was", let g = snd (setAside (snd deep)) in keepable g { gScreen = Leaving } == g { gScreen = Playing })
  , ("leaving: the one who stays keeps the other's character", let (_, g, away) = alone (linkUp 0 (fst deep) (snd deep)) in party g == [0] && isJust away && checksum (bringBack away g) /= checksum g)
  ]
  where
    host g = End 0 (begun (isJust g) hosting) g []
    caller at nonce g = End at (begun (isJust g) (joining nonce 0)) g []
    net es = Net 0 es [] 0 (\_ _ -> True)
    pair = net [host (Just "host's"), caller 1 7 Nothing]
    heards e = length [ () | Heard _ <- enTold e ]

    cut n = n { neOpen = \_ _ -> False }
    mended n = n { neOpen = \_ _ -> True }
    comes e n = n { neEnds = neEnds n ++ [e] }
    -- One of two starts anew, without a word.
    again e n = n { neEnds = if enAt e == 0 then e : drop 1 (neEnds n) else take 1 (neEnds n) ++ [e] }
    only i f n = n { neEnds = [ if j == i then f e else e | (j, e) <- zip [0 :: Int ..] (neEnds n) ] }
    gives i s = only i (\e -> e { enBond = give Reloading s (enBond e), enGame = Just s })
    went i s = only i (\e -> e { enBond = forget (enBond e), enGame = Just s })
    moved = only 1 (\e -> e { enAt = 44 })
    leaves n = n { neMail = [ (neTime n + 1, 1, to, m) | e : _ <- [drop 1 (neEnds n)], (to, m) <- farewell (enBond e) ] ++ neMail n, neEnds = take 1 (neEnds n) }

    run :: Int -> Float -> Net -> Int -> [(Int, Event)] -> Net
    run seed loss n0 steps events = foldl' (\n t -> turn seed loss (foldl' (flip ($)) n [ f | (at, f) <- events, at == t ])) n0 [0 .. steps]

    turn seed loss n = n { neTime = t + 1, neEnds = map fst done, neMail = [ m | m@(at, _, _, _) <- neMail n, at > t ] ++ concat [ [ (t + 2 + floor (hash (seed + 1) i 0 * 6), from, to, m) | hash seed i 0 >= loss, neOpen n from to ] | (i, (from, to, m)) <- zip [neSent n ..] out ]
                       , neSent = neSent n + length out }
      where
        t = neTime n
        clock = fromIntegral t / 60 :: Double
        out = concat [ [ (enAt e, to, m) | (to, m) <- ms ] | (e, ms) <- done ]
        done = map living' (neEnds n)
        living' e0 = (e2, out1 ++ out2 ++ out3)
          where
            (e1, out1) = foldl' (\(e, o) (i, from, m) -> let (rs, ms, b) = hear (key i) clock from m (enBond e) in (foldl' report e { enBond = b } rs, o ++ ms)) (e0, []) [ (i, from, m) | (i, (at, from, to, m)) <- zip [0 ..] (neMail n), at <= t, to == enAt e0 ]
            (out2, b2) = tick clock (enBond e1)
            e2 = e1 { enBond = begun (isJust (enGame e1)) b2 }
            out3 = if isJust (enGame e2) && not (giving b2) then news (Packet 0 [] 0 0 0 []) b2 else []
            key i = fromIntegral (t * 1000 + i * 10 + enAt e0 + 100000) :: Word64
    report e r = let e' = e { enTold = r : enTold e } in case r of
      Met True -> let g = maybe "new" id (enGame e) in e' { enGame = Just g, enBond = give Joining g (enBond e) }
      Given _ g -> e' { enGame = Just g }
      _ -> e'

    start = setOut world 11
    playerOf' k g = gPlayer (seenBy k g)
    moved' g = g { gPlayer = (gPlayer g) { plX = plX (gPlayer g) + 3, plHealth = 9 } }
    job = start { gQuest = Rewarded, gJob = Just (jobOnOffer start { gQuest = Rewarded }) { jbSeed = 107, jbSite = 1, jbTier = 3, jbState = Underway } }
    deep = let w = worldFor world job; ((x, y, z), yaw) = lvStart (wCrypt w); inside g = g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z, plYaw = yaw, plGold = 100 + gSelf g, plHealth = 30 + fromIntegral (gSelf g) } }
           in (w, seenBy 0 (inside (seenBy 1 (inside job))) { gMobs = M.insert Crypt (mobsIn (wSpec w) (wCrypt w)) (gMobs job) })
    -- As it was at the start, and after a while of doing all sorts of things.
    games = [ iterate played (w, g) !! n | (w, g) <- [(world, start), deep], n <- [0, 90, 400] ]
    played (w, g) = let g' = stepAll w (1 / 60) (M.fromList [ (k, antics k (gRolls g + floor (gClock g * 300))) | k <- [0, 1] ]) g in (worldFor w g', g')
    antics k n = noInput { inForward = if hash (k + 5) (n `div` 30) 0 < 0.7 then 1 else -1, inTurn = (hash (k + 7) (n `div` 30) 1 - 0.5) * 0.1, inCast = hash (k + 9) n 2 < 0.05, inSwing = Nothing, inUse = hash (k + 11) n 3 < 0.04, inJump = hash (k + 13) n 4 < 0.03 }
    alike w g = case readSave (show g) of
      Nothing -> False
      Just h -> go (200 :: Int) (linkUp 0 w (seenBy 0 g)) (linkUp 1 (worldFor world h) (seenBy 1 h))
      where go 0 a b = let ((n, x), (m, y)) = (settled (peer a), settled (peer b)) in n > 150 && isNothing (partedAt (peer a)) && isNothing (partedAt (peer b)) && (n /= m || checksum x == checksum y) && party (snd (now a)) == [0, 1]
            go k a b = let { (_, _, a') = frame (1 / 60) [Linked.news b] [antics 0 k] a; (_, _, b') = frame (1 / 60) [Linked.news a] [antics 1 k] b } in go (k - 1) a' b'
