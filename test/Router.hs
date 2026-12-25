{-# LANGUAGE OverloadedStrings #-}
-- | Checks on finding a friend over the internet: what is asked of STUN servers,
-- the codes that friends swap, and meeting through pretend routers of all kinds.
module Router (routerTests) where

import qualified Data.ByteString as B
import Data.List (nub)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64)
import Network.Socket (HostAddress, PortNumber, SockAddr (..), tupleToHostAddress)

import Daggerhask.Bond
import Daggerhask.Code
import Daggerhask.Message (Reason (..), pack, unpack)
import Daggerhask.Noise (hash)
import Daggerhask.Rollback (Packet (..))
import Daggerhask.Stun (Outside (..), Seek)
import qualified Daggerhask.Stun as Stun

-- | Who may send to a port that is in use: anyone, any port of an address that
-- was sent to from there, or only what was sent to exactly.
data Lets = Anyone | SameHost | Exactly deriving Eq

data Router = Router
  { roHost :: HostAddress, roVaries :: Bool, roLets :: Lets
  , roPorts :: [(Maybe SockAddr, PortNumber, Int)]  -- ^ for whom, and when last used
  , roSent :: [(PortNumber, SockAddr)], roNext :: PortNumber }

data Player = Player
  { plBond :: Bond SockAddr, plSeek :: Seek, plPass :: Word64, plRouter :: Router, plInside :: SockAddr
  , plGame :: Maybe B.ByteString, plTold :: [Report], plAsks :: Bool }

data Net = Net { neTime :: Int, neSent, neAsked :: Int, neMail :: [(Int, SockAddr, SockAddr, B.ByteString)], nePlayers :: [Player] }

routerTests :: [(String, Bool)]
routerTests =
  [ ("stun: understands the example in RFC 5769", Stun.decode example == Just (Stun.Answer (B.take 12 (B.drop 8 example)) (at (192, 0, 2, 1) 32853)))
  , ("stun: arrives as it was sent", and [ Stun.decode (Stun.encode m) == Just m | m <- [Stun.Ask "abcdefghijkl", Stun.Answer "abcdefghijkl" (at (203, 0, 113, 200) 65535)] ])
  , ("stun: with anything missing is thrown away", and [ isNothing (Stun.decode (B.take n example)) | n <- [0 .. B.length example - 1] ])
  , ("stun: is never mistaken for a message of the game, nor the other way round", isNothing (unpack example) && and [ isNothing (Stun.decode (pack m)) | (_, m) <- fst (tick 9 (seeking 9 3 [one] (waiting 1))) ])
  , ("stun: only answers from whoever was asked are believed", let (qs, s) = Stun.ask False 1 (Stun.server one (Stun.seeking 5)); answer = [ Stun.Answer i two | (_, q) <- qs, Just (Stun.Ask i) <- [Stun.decode q] ] in
      Stun.seen (foldr (Stun.answered one) s answer) == [two] && null (Stun.seen (foldr (Stun.answered two) s answer)) && null (Stun.seen (Stun.answered one (Stun.Answer "abcdefghijkl" two) s)) && null (Stun.seen (foldr (Stun.answered one) (snd (Stun.ask False 1 (Stun.server one (Stun.seeking 6)))) answer)))

  , ("codes: arrive as they were sent, even in several lines", and [ readCode (f (written c)) == Just c | c <- [Code 1 [one], Code maxBound (replicate mostPlaces two)], f <- [id, \t -> "  " ++ take 20 t ++ "\r\n" ++ drop 20 t ++ " \n"] ] && written (Code 0x0123456789abcdef [at (203, 0, 113, 7) 40000]) == "0123456789abcdef@203.0.113.7:40000")
  , ("codes: anything else is refused", all (isNothing . readCode) ["", "hello", "0123456789abcdef", "0123456789abcdef@", "0123@1.2.3.4:5", p ++ "1.2.3.4", p ++ "1.2.3.256:5", p ++ "1.2.3.4:65536", p ++ "1.2.3.4:0", p ++ "255.255.255.255:5", p ++ "0.0.0.0:5", p ++ "1.2.3:5", p ++ "1.2.3.4:5,", p ++ concat (replicate 8 "1.2.3.4:5,") ++ "1.2.3.4:5"])

  , ("routers: what the servers see tells them apart", [ Stun.outside (plSeek x) | x <- nePlayers (run 1 0 (pair (steady Exactly) (varying Exactly)) 200 []) ] == [Steady, Varying])
  , ("routers: two of the usual kind let the friends meet, whoever is first and however late", and
      [ met n | (a, b) <- [(300, 300), (300, 1500), (1500, 300), (300, 18000), (18000, 300)], seed <- [1 .. 3], let n = run seed 0.1 (pair (steady Exactly) (steady Exactly)) (max a b + 900) [(a, swap 0), (b, swap 1)] ])
  , ("routers: one that varies its ports works with one that is not too strict", and [ met n | (a, b) <- [(varying Exactly, steady SameHost), (steady SameHost, varying Exactly), (varying Exactly, steady Anyone), (steady Anyone, varying Exactly)], seed <- [1 .. 3], let n = run seed 0.1 (pair a b) 1200 [(300, swap 0), (320, swap 1)] ])
  , ("routers: but not with a strict one, and then the players are told", and [ not (met n) && map trouble' (nePlayers n) == [Just Unanswered, Just Unanswered] | (a, b) <- [(varying Exactly, steady Exactly), (steady Exactly, varying Exactly), (varying Exactly, varying Exactly)], let n = run 1 0 (pair a b) 1500 [(300, swap 0), (300, swap 1)] ])
  , ("routers: in the same house, the friends meet within it", let n = run 1 0.1 (pair (steady Exactly) (steady Exactly)) { nePlayers = [ p' { plRouter = steady Exactly (198, 51, 100, 1) } | p' <- nePlayers (pair (steady Exactly) (steady Exactly)) ] } 900 [(300, swap 0), (300, swap 1)] in met n)
  , ("routers: if only one has the other's code, they do not meet, and are told", let n = run 1 0 (pair (steady Exactly) (steady Exactly)) 1500 [(300, swap 0)] in not (met n) && map trouble' (nePlayers n) == [Just Unanswered, Nothing])
  , ("routers: whoever is heard but does not hear is told so", let n = run 1 0 (pair (steady Anyone) (steady Exactly)) 1500 [(300, swap 1), (300, swap 0), (301, deaf 1)] in not (met n) && map trouble' (nePlayers n) == [Just OneWay, Just Unanswered])
  , ("routers: an old code is told of, and does not let anyone in", let n = run 1 0 (pair (steady Anyone) (steady Anyone)) 900 [(300, swap 0), (300, swap 1), (301, renewed 0)] in not (met n) && Wrong OldPass `elem` plTold (nePlayers n !! 0))
  , ("routers: two who both host or both join are told", and [ and [ Wrong w `elem` plTold x | x <- nePlayers n ] | (hosts, w) <- [(True, BothHost), (False, BothJoin)], let n = run 1 0 (alike hosts) 900 [(300, swap 0), (300, swap 1)] ])
  , ("routers: nobody gets in without the code", let n = run 1 0 (pair (steady Anyone) (steady Anyone)) 900 [(300, stranger)] in null [ () | Met _ <- plTold (nePlayers n !! 0) ])
  , ("routers: a friend who gets another address goes on, once they have swapped codes again", let n = run 1 0.1 (pair (steady Exactly) (steady Exactly)) 3000 (begin' ++ [(1200, movedHouse 1 77), (1800, swap 0), (1800, swap 1)]); m = run 1 0.1 (pair (steady Exactly) (steady Exactly)) 1750 (begin' ++ [(1200, movedHouse 1 77)])
      in met n && and [ length [ () | Met _ <- plTold x ] == 1 && silentFor (seconds n) (plBond x) < 1 | x <- nePlayers n ] && and [ silentFor (seconds m) (plBond x) > 5 | x <- nePlayers m ])
  , ("routers: and so do both, if both get another", let n = run 1 0.1 (pair (steady Exactly) (steady Exactly)) 3000 (begin' ++ [(1200, movedHouse 1 77), (1200, movedHouse 0 78), (1800, swap 0), (1800, swap 1)]) in met n && and [ length [ () | Met _ <- plTold x ] == 1 | x <- nePlayers n ])
  , ("routers: a friend whose program starts again gets the game back, with new codes", let n = run 1 0.1 (pair (steady Exactly) (steady Exactly)) 2400 (begin' ++ [(1000, startedAgain 1), (1500, swap 0), (1500, swap 1)]) in met n)
  , ("routers: so does a host", let n = run 1 0.1 (pair (steady Exactly) (steady Exactly)) 2400 (begin' ++ [(1000, startedAgain 0), (1500, swap 0), (1500, swap 1)]) in met n)
  , ("routers: once the two play, no server is asked any more", let n = run 1 0 (pair (steady Exactly) (steady Exactly)) 2400 begin'; m = run 1 0 (pair (steady Exactly) (steady Exactly)) 700 begin' in met n && neAsked m >= 4 && neAsked n == neAsked m)
  ]
  where
    p = "0123456789abcdef@"
    begin' = [(300, swap 0), (300, swap 1)]
    trouble' x = amiss 25 (plBond x)
    example = B.pack
      [ 0x01, 0x01, 0x00, 0x3c, 0x21, 0x12, 0xa4, 0x42, 0xb7, 0xe7, 0xa7, 0x01, 0xbc, 0x34, 0xd6, 0x86, 0xfa, 0x87, 0xdf, 0xae
      , 0x80, 0x22, 0x00, 0x0b, 0x74, 0x65, 0x73, 0x74, 0x20, 0x76, 0x65, 0x63, 0x74, 0x6f, 0x72, 0x20, 0x00, 0x20, 0x00, 0x08, 0x00, 0x01, 0xa1, 0x47, 0xe1, 0x12, 0xa6, 0x43
      , 0x00, 0x08, 0x00, 0x14, 0x2b, 0x91, 0xf5, 0x99, 0xfd, 0x9e, 0x90, 0xc3, 0x8c, 0x74, 0x89, 0xf9, 0x2a, 0xf9, 0xba, 0x53, 0xf0, 0x6b, 0xe7, 0xd7, 0x80, 0x28, 0x00, 0x04, 0xc0, 0x7d, 0x4c, 0x96 ]
    one = at (192, 0, 2, 1) 3478
    two = at (192, 0, 2, 2) 3478
    servers = [one, two]

    at (a, b, c, d) port = SockAddrInet port (tupleToHostAddress (a, b, c, d))
    router varies lets (a, b, c, d) = Router (tupleToHostAddress (a, b, c, d)) varies lets [] [] 40000
    steady = router False
    varying = router True

    player :: Bool -> Int -> Router -> Player
    player hosts i r = Player (guarded pass (if hosts then hosting else waiting (70 + n))) (foldr Stun.server (Stun.seeking (900 + n)) servers) pass r (at (10, 0, 0, fromIntegral i + 5) 27272) Nothing [] True
      where pass = 5000 + n; n = fromIntegral i
    pair a b = Net 0 0 0 [] [player True 0 (a (198, 51, 100, 1)), player False 1 (b (203, 0, 113, 1))]
    alike hosts = Net 0 0 0 [] [player hosts 0 (steady Exactly (198, 51, 100, 1)), player hosts 1 (steady Exactly (203, 0, 113, 1))]

    -- Both have the host's game, and have heard each other in it lately.
    met n = [ plGame x | x <- nePlayers n ] == [Just "game", Just "game"] && and [ bonded (plBond x) && silentFor (seconds n) (plBond x) < 1 | x <- nePlayers n ]
    seconds n = fromIntegral (neTime n) / 60 :: Double

    only i f n = n { nePlayers = [ if j == i then f x else x | (j, x) <- zip [0 :: Int ..] (nePlayers n) ] }
    code x = Code (plPass x) (nub (Stun.seen (plSeek x) ++ [plInside x]))
    -- One gets the other's code.
    swap i n = only i (\x -> maybe x (\c -> x { plBond = seeking (seconds n) (cdPass c) (cdPlaces c) (plBond x) }) (readCode (written (code (nePlayers n !! (1 - i)))))) n
    renewed i = only i (\x -> x { plPass = 1234, plBond = guarded 1234 (plBond x) })
    startedAgain i n = only i (\x -> let y = player (i == 0) (i + 10) (plRouter x) in y { plInside = SockAddrInet 27999 (hostOf (plInside x)), plRouter = (plRouter x) { roPorts = [], roSent = [] } }) n
    movedHouse i h = only i (\x -> x { plRouter = steady Exactly (203, 0, 113, h) })
    -- What a firewall does that lets everything out and nothing in.
    deaf i = only i (\x -> x { plRouter = (plRouter x) { roLets = Exactly, roNext = 0 } })
    -- Someone who knows where the host is, but has no code.
    stranger n = n { nePlayers = take 1 (nePlayers n) ++ [ (nePlayers n !! 1) { plBond = joining 77 (outer (nePlayers n !! 0)) } ] }
    outer x = case Stun.seen (plSeek x) of { a : _ -> a; [] -> one }

    run :: Int -> Float -> Net -> Int -> [(Int, Net -> Net)] -> Net
    run seed loss n0 steps events = foldl' (\n t -> turn seed loss (foldl' (flip ($)) n [ f | (t', f) <- events, t' == t ])) n0 [0 .. steps]

    turn seed loss n = foldl' (sending seed loss) n { neTime = t + 1, neMail = [ m | m@(due, _, _, _) <- neMail n, due > t ], nePlayers = [ x | (x, _) <- done ] }
        ([ (Left i, to, bytes) | (i, (_, out)) <- zip [0 ..] done, (to, bytes) <- out ] ++ [ (Right to, from, Stun.encode (Stun.Answer i from)) | (due, from, to, bytes) <- neMail n, due <= t, to `elem` servers, Just (Stun.Ask i) <- [Stun.decode bytes] ])
      where
        t = neTime n
        done = [ living t x [ (from, bytes) | (due, from, to, bytes) <- neMail n, due <= t, reaches t x from to ] | x <- nePlayers n ]

    -- Out through the router, unless it stays within the house.
    sending seed loss n (who, to, bytes) = case who of
      Right from -> posted n from
      Left i | inHouse to -> if to `elem` [ plInside x | x <- nePlayers n, roHost (plRouter x) == roHost (plRouter (nePlayers n !! i)) ] then posted n (plInside (nePlayers n !! i)) else n
             | otherwise -> let (r, port) = through (neTime n) to (plRouter (nePlayers n !! i)) in posted (only i (\x -> x { plRouter = r }) n) (SockAddrInet port (roHost r))
      where posted m from = m { neSent = neSent m + 1, neAsked = neAsked m + length [ () | to `elem` servers ], neMail = neMail m ++ [ (neTime m + 1 + floor (hash (seed + 1) (neSent m) 0 * 5), from, to, bytes) | hash seed (neSent m) 0 >= loss ] }

    inHouse a = hostOf a `elem` [ hostOf (at (10, 0, 0, k) 1) | k <- [5 .. 20] ]
    hostOf a = case a of { SockAddrInet _ h -> h; _ -> 0 }

    -- Ports that were not used for half a minute are given up.
    through t to r = case [ port | (k, port, _) <- fresh, k == key ] of
      port : _ -> (r { roPorts = (key, port, t) : [ e | e@(k, _, _) <- fresh, k /= key ], roSent = nub ((port, to) : roSent r) }, port)
      [] -> (r { roPorts = (key, roNext r, t) : fresh, roNext = roNext r + 1, roSent = (roNext r, to) : roSent r }, roNext r)
      where key = if roVaries r then Just to else Nothing
            fresh = [ e | e@(_, _, used) <- roPorts r, t - used < 1800 ]

    reaches t x from to
      | inHouse to = to == plInside x
      | SockAddrInet port host <- to, host == roHost r, roNext r > 100 = or [ allowed port | (_, p', used) <- roPorts r, p' == port, t - used < 1800 ]
      | otherwise = False
      where r = plRouter x
            allowed port = case roLets r of
              Anyone -> True
              SameHost -> or [ hostOf a == hostOf from | (q, a) <- roSent r, q == port ]
              Exactly -> (port, from) `elem` roSent r

    living t x mail = (x2 { plBond = b2, plSeek = seek }, [ (to, pack m) | (to, m) <- out1 ++ out2 ++ out3 ] ++ if plAsks x then questions else [])
      where
        clock = fromIntegral t / 60 :: Double
        (x1, out1) = foldl' taken (x, []) (zip [0 ..] mail)
        taken (y, out) (i, (from, bytes)) = case (unpack bytes, Stun.decode bytes) of
          (Just m, _) -> let (rs, ms, b) = hear (fromIntegral (t * 1000 + i + 1) + plPass x * 1000003) clock from m (plBond y) in (foldl' report y { plBond = b } rs, out ++ ms)
          (_, Just m) -> (y { plSeek = Stun.answered from m (plSeek y) }, out)
          _ -> (y, out)
        x2 = x1 { plBond = begun (isJust (plGame x1)) (plBond x1) }
        (out2, b2) = tick clock (plBond x2)
        out3 = if isJust (plGame x2) && not (giving b2) then news (Packet 0 [] 0 0 0 []) b2 else []
        (questions, seek) = Stun.ask (bonded b2 && silentFor clock b2 <= patience) clock (plSeek x2)
    report y r = let y' = y { plTold = r : plTold y } in case r of
      Met True -> let g = maybe "game" id (plGame y) in y' { plGame = Just g, plBond = give Joining g (plBond y) }
      Given _ g -> y' { plGame = Just g }
      _ -> y'
