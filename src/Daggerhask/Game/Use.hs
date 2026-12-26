-- | Using what is in front of the player: doors, levers, ways in and out, and
-- people with their menus.
module Daggerhask.Game.Use
  ( focusName, useThing, choices
  ) where

import Data.Char (toLower)
import Data.List (intercalate, minimumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Vector as V

import Daggerhask.Dungeon (CryptSpec (..), Goal (..))
import Daggerhask.Game.Charms
import Daggerhask.Game.Creatures
import Daggerhask.Game.Gear
import Daggerhask.Game.Jobs
import Daggerhask.Game.Magic
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Game.Together
import Daggerhask.Interior (Room (..), roomAt, roomBehind)
import Daggerhask.Province
import Daggerhask.Sprites (Look (..), weaponMake)
import Daggerhask.World

data Target = AtDoor Int | AtLever Lever | AtPortal Portal | AtMob Mob | AtFallen Int

-- | The nearest usable thing in front of the player. Someone who has fallen comes
-- before all else, or nobody could help them up from a doorway.
focus :: World -> Game -> Maybe Target
focus world g
  | null near = Nothing
  | otherwise = Just (snd (minimumBy (comparing (\(d, t) -> (not (lies t), d))) near))
  where
    p = gPlayer g
    lv = level world (gArea g)
    near = [ (d, t) | (at@(x, _, z), reach, t) <- things, let d = distTo p at, d < reach, angleOff p x z < 0.7 || d < 0.6 ]
    -- A door cannot shut on the player, so standing in an open one must not hide
    -- the next. A shut one can be opened from right up against it.
    things = [ ((dX d, dY d, dZ d), 2.8, AtDoor i) | gArea g == Crypt, (i, d) <- zip [0 ..] (V.toList (lvDoors lv)), if barred d then M.notMember i (gDoors g) else not (ajar i && inDoorway d (playerAt p)) ]
          -- Levers stay down.
          ++ [ ((leX l, leY l, leZ l), 2.6, AtLever l) | l <- lvLevers lv, M.notMember (leDoor l) (gDoors g) ]
          ++ [ ((ptX q, ptY q, ptZ q), 3, AtPortal q) | q <- lvPortalsNear lv (plX p) (plZ p) ]
          ++ [ (mobAt m, 3, AtMob m) | m <- mobsHere g, not (hostile (mbLook m)) ]
          ++ [ (playerAt (playerOf k g), helpReach, AtFallen k) | k <- fallenHere g ]
    lies t = case t of AtFallen _ -> True; _ -> False
    ajar i = case M.lookup i (gDoors g) of Just (DoorState _ opening) -> opening; Nothing -> False

focusName :: World -> Game -> Maybe String
focusName world g = case focus world g of
  _ | gHelping g /= Nothing -> Just "Helping them up"
  Just (AtPortal q) -> Just (ptName q)
  Just (AtMob m) | Just j <- gJob g, gArea g == Crypt -> Just (jbTarget j)
                 | otherwise -> Just (nameOf (mbLook m))
  Just (AtDoor i) | Just d <- lvDoors (level world (gArea g)) V.!? i, known g i d -> Just (case dMake d of Hinged -> "Door"; Portcullis -> "Portcullis"; Flood _ -> "Deep water"; Secret _ _ -> "Secret door")
                  | otherwise -> Nothing
  Just (AtLever _) -> Just "Lever"
  Just (AtFallen _) -> Just "Help them up"
  Nothing -> Nothing

useThing :: World -> Input -> Game -> Game
useThing world inp g
  | not (inUse inp) = g
  | otherwise = case focus world g of
      Nothing -> g
      Just (AtDoor i) | Portcullis <- dMake (doors V.! i) -> say "It is far too heavy to lift. Something else must raise it." g
                      | Flood _ <- dMake (doors V.! i) -> say "It is too deep to cross. There must be a way to drain it." g
      Just (AtDoor i) -> case M.lookup i (gDoors g) of
        Just (DoorState o True) | not (occupied i) -> g { gDoors = M.insert i (DoorState o False) (gDoors g) }
        Just (DoorState _ True) -> say "Something blocks the door." g
        Just (DoorState o False) -> g { gDoors = M.insert i (DoorState o True) (gDoors g) }
        Nothing -> (case dMake (doors V.! i) of Secret _ _ -> say "Part of the wall swings back!"; _ -> id) (open i)
      Just (AtLever l) -> say ((case dMake (doors V.! leDoor l) of Flood _ -> "Water drains away "; _ -> "Bars grind open ") ++ bearing (doors V.! leDoor l) ++ ".") (open (leDoor l))
      Just (AtMob m) | Just j <- gJob g, gArea g == Crypt -> meetCaptive j g
                     | otherwise -> talkTo (mbLook m) g
      Just (AtPortal q) -> enter q
      Just (AtFallen k) -> kneel k g
  where
    doors = lvDoors (level world (gArea g))
    open i = g { gDoors = M.insert i (DoorState 0 True) (gDoors g) }
    bearing d = bearingName (dX d - plX p) (dZ d - plZ p) ++ (if not (storeysApart (dY d) (plY p)) then "" else if dY d < plY p then ", further down" else ", higher up")
      where p = gPlayer g
    occupied i = any (inDoorway (doors V.! i)) (playerAt (gPlayer g) : map (playerAt . mePlayer) (fellowsIn Crypt g) ++ [ mobAt m | m <- mobsHere g, mbState m /= Dead ])
    enter q = case ptService q of
      EnterCrypt i | i == openSite g -> say (airOf (csTheme (wSpec world))) (travel Crypt (lvStart (wCrypt world)))
                   | otherwise -> say "The way is barred. You have no business here." g
      LeaveCrypt -> say "You step out into the open air." (travel Wilds (outside (wWilds world)))
      LeaveHouse | Just r <- roomAt (plX (gPlayer g)) (plZ (gPlayer g)) -> travel Wilds (onto (wWilds world) (rmOutside r))
                 | otherwise -> g
      s | s `elem` [Tavern, Store, Temple, Enchanter], Just r <- roomBehind (ptX q) (ptZ q) -> peopled (travel Indoors (onto (wIndoors world) (rmInside r)))
      House | isNight g -> say "The door is barred for the night." g
            | otherwise -> say "The door is locked. Nobody answers." g
      Signpost i -> g { gScreen = Talk (ptName q) (signText (signs !! i)) Nothing }
      s -> serve (ptName q) s g
    outside lv = case [ q | q <- lvPortals lv, ptService q == EnterCrypt (openSite g) ] of
      (q : _) -> onto lv (ptX q, ptZ q - 1.6, pi)
      [] -> lvStart lv
    onto lv (x, z, yaw) = ((x, groundOf lv x z, z), yaw)
    travel a ((x, y, z), yaw) = onPlayer (\p -> p { plX = x, plZ = z, plY = y, plYaw = yaw, plPitch = 0, plVelY = 0 })
                             (dropShots g) { gArea = a, gWish = Nothing, gSwing = Nothing, gCast = Nothing }

-- | Open a service's menu.
serve :: String -> Service -> Game -> Game
serve who s g = g { gScreen = Talk who (greeting s) (Just s) }

signText :: Sign -> String
signText s = unlines [ tnName t ++ ", " ++ km (sqrt ((tnX t - sgX s) ^ (2 :: Int) + (tnZ t - sgZ s) ^ (2 :: Int))) ++ " " ++ bearingName (tnX t - sgX s) (tnZ t - sgZ s) | t <- map townAt (sgLeads s) ]
  where km d = let n = round (d / 100) :: Int in show (n `div` 10) ++ "." ++ show (n `mod` 10) ++ " km"

greeting :: Service -> String
greeting s = case s of
  Tavern -> "A low fire, a sour smell of ale. \"Bed's clean enough. Mostly.\""
  Store -> "Blades on the wall, mail on a stand, stoppered glass on the shelves. \"Going up to the crypt? Not dressed like that.\""
  Temple -> "The acolyte looks over your wounds. \"Sit where the flame can see you. The chapel asks a little for its upkeep.\""
  Enchanter -> "Crystals hum on the shelves. \"Steel forgets. I can teach it to remember, for a while.\""
  RingCase -> "A tray lined with velvet. \"Two to a person. More than that, and they quarrel.\""
  WeaponRack -> "Oiled and hung with care, each with its price on a tag."
  _ -> ""

-- | Numbered options offered by a service.
choices :: Service -> Game -> [(String, World -> Game -> Game)]
choices s g = case s of
  Tavern -> [ ("Rest until morning (8 gold)", \_ -> rest 7 "morning" "You wake at first light, rested.")
            , ("Rest until night (8 gold)", \_ -> rest 21 "night" "You wake after dark, rested.")
            , work, leave ]
  JobOffer -> [("Take the job", const takeJob), ("Hear about another", const (showOffer . passOver)), ("Not today", const id)]
  JobTerms -> [("Get back to it", const id), ("Give up the job", const (say "You give up the job." . closeJob))]
  Store -> [("Healing potion (15 gold)", \_ -> pay 15 (say "You pocket the potion." . onPlayer (\p -> p { plPotions = plPotions p + 1 })))]
    ++ [ ("Look at the weapons", \_ h -> h { gScreen = Talk shop "\"Swords for flesh, maces for bone. A dagger's quick, and finds the soft parts.\"" (Just WeaponRack) }) | not (null forSale) ]
    ++ [ (armourName a ++ ", blocks " ++ percent (1 - armourLets a) ++ " (" ++ show (armourPrice a) ++ " gold)"
         , \_ -> pay (armourPrice a) (say ("You put on the " ++ map toLower (armourName a) ++ ".") . onPlayer (\p -> p { plArmour = a })))
       | a <- [minBound .. maxBound], a > plArmour p0 ]
    ++ [leave]
  MarkMenu -> [ ("Return to " ++ lowerThe (mkName k), \w -> recall w k) | Just k <- [gMark g] ] ++ [("Move your mark here", const (setMark . spend Recall)), ("Let it be", const id)]
  -- The player always has a weapon, so this never outgrows the number keys.
  WeaponRack -> [ (weaponName w ++ ", " ++ weaponStats w ++ " (" ++ show (weaponPrice w) ++ " gold)"
                  , \_ -> pay (weaponPrice w) (say ("You buckle on the " ++ map toLower (weaponName w) ++ ".") . wield w))
                | w <- forSale ] ++ [leave]
  Enchanter ->
    [ ("Enchant your " ++ inHand, \_ h -> h { gScreen = Talk shop bargain (Just EnchantMenu) }) | not (null newCharms) ]
    ++ [ ("Recharge your " ++ inHand ++ " (" ++ show (rechargePrice c) ++ " gold)", \_ -> pay (rechargePrice c) (say "The glow comes back into it." . recharge [plWeapon p0])) | Just c <- [charmOn p0 (plWeapon p0)], worn c ]
    ++ [ ("Recharge all your weapons (" ++ show total ++ " gold)", \_ -> pay total (say "The glow comes back into them." . recharge (map fst wornOnes))) | any ((/= plWeapon p0) . fst) wornOnes, let total = sum (map (rechargePrice . snd) wornOnes) ]
    ++ [ ("Look at the rings", \_ h -> h { gScreen = Talk shop (greeting RingCase) (Just RingCase) }) | not (null newRings) ]
    ++ [leave]
  EnchantMenu -> [ (enchantName e ++ ", " ++ enchantLine e ++ " (" ++ show (enchantPrice e) ++ " gold)"
                   , \_ -> pay (enchantPrice e) (say ("Your " ++ inHand ++ " holds " ++ enchantName e ++ ".") . imbue e)) | e <- newCharms ] ++ [leave]
  RingCase -> [ (ringName r ++ ", " ++ ringLine r ++ " (" ++ show (ringPrice r) ++ " gold)", \_ -> pay (ringPrice r) (gainRing r)) | r <- newRings ] ++ [leave]
  Temple -> [("Be healed (" ++ show healCost ++ " gold)", \_ -> pay healCost (say "Warmth spreads through you." . onPlayer (\p -> p { plHealth = plMaxHealth p })))]
    ++ [ ("Relight Last Breath (" ++ show relightPrice ++ " gold)", \_ -> pay relightPrice (say "The ring takes the flame, and glows again." . onPlayer (\p -> p { plDim = False }))) | plDim p0 ]
    ++ [leave]
  _ -> [leave]
  where
    leave = ("Leave", const id)
    work = case gJob g of
      Just j | jbState j == Fulfilled -> if tnId (here g) == jbHome j then ("Collect your pay (" ++ show (jbPay j) ++ " gold)", const (getPaid j))
                 else ("Talk about the job", const (innkeeper ("\"That's between you and " ++ lowerThe (tnTavern (townAt (jbHome j))) ++ ", in " ++ tnName (townAt (jbHome j)) ++ ". They'll have your pay.\"") Nothing))
             | jbState j == Underway, jbGoal j == Deliver (tnId (here g)) -> ("Hand over " ++ jbTarget j ++ " (" ++ show (jbPay j) ++ " gold)", const (getPaid j))
             | jbState j == Underway -> ("Talk about the job", const (innkeeper (jobPitch j) (Just JobTerms)))
      _ | gQuest g == Rewarded -> ("Ask about work", const showOffer)
        | tnId (here g) /= 0 -> ("Ask about work", const (innkeeper "\"Not for a stranger. The elder at Harrowmere wants someone with a sword. Do right by her, and folk here will hear of it.\"" Nothing))
        | otherwise -> ("Ask about work", const (innkeeper "\"There'll be work once folk stop fearing the road. See the elder first, out at the crossroads. She's looking for someone with a sword.\"" Nothing))
    shop = case gScreen g of Talk who _ _ -> who; _ -> ""
    -- Nothing worse than what the player has of the same kind.
    forSale = [ w | w <- [minBound .. maxBound], let (kind, material) = weaponMake w
                  , null [ () | o <- carried p0, let (k, m) = weaponMake o, k == kind, m >= material ] ]
    -- Enchanters work on the weapon in hand.
    inHand = map toLower (weaponName (plWeapon p0))
    held = charmOn p0 (plWeapon p0)
    newCharms = [ e | e <- enchantsSold (here g), fmap chKind held /= Just e ]
    newRings = [ r | r <- ringsSold (here g), r `notElem` plRings p0 ]
    worn c = chLeft c < enchantCharge (chKind c)
    wornOnes = [ (w, c) | w <- carried p0, Just c <- [charmOn p0 w], worn c ]
    bargain = case held of
      Just c -> "\"There's " ++ enchantName (chKind c) ++ " in it now. It holds one at a time, and a new one drives out the old.\""
      Nothing -> "\"I work on whatever is in your hand. It will hold one of these at a time.\""
    percent x = show (round (x * 100) :: Int) ++ "%"
    p0 = gPlayer g
    healCost = ceiling ((plMaxHealth p0 - plHealth p0) / 5) :: Int
    pay n act h
      | plGold (gPlayer h) >= n = act (onPlayer (\p -> p { plGold = plGold p - n }) h)
      | otherwise = say "You cannot afford that." h
    -- Everyone pays for their own bed.
    rest hour name waking h
      | not (paying h) = say "You cannot afford that." h
      | agreed wish paying h = asEach (downed h) (carriedTo h) (asEach (living h) (say waking . peopled . onPlayer (refresh . charge)) (settled h) { gClock = nextTime (hour * 60) (gClock h) })
      | otherwise = propose ("rest until " ++ name) wish h
      where wish = RestUntil (hour * 60)
    paying h = plGold (gPlayer h) >= bed
    charge p = p { plGold = max 0 (plGold p - bed) }
    -- Anyone left lying somewhere is found meanwhile, so that no fall is for good.
    carriedTo h f = say "You were found, and carried to where the others slept." $ onPlayer (\p -> (refresh (charge p)) { plX = plX q, plY = plY q, plZ = plZ q, plYaw = plYaw q, plPitch = 0 }) (risen f) { gArea = gArea h }
      where q = gPlayer h
    bed = 8
    refresh p = p { plHealth = plMaxHealth p, plHealing = 0, plFatigue = plMaxFatigue p, plMagicka = magickaCap p }
    nextTime m t = fromIntegral (floor ((t - realToFrac m) / 1440) + 1 :: Int) * 1440 + realToFrac (m :: Float)

talkTo :: Look -> Game -> Game
talkTo LElder g = case gQuest g of
  Unasked -> talk "\"You carry a sword, so perhaps you'll listen. Veldrane lies in the crypt north of here, and he does not lie still. He has taken the Ashen Chalice from our chapel. Bring it back to me, and what gold the village has is yours.\"" g { gQuest = Seeking }
  Seeking -> talk "\"The road north leads straight to the crypt. He will be in the deepest chamber, furthest from the light.\"" g
  Recovered -> asEach (party g) (say "You receive 200 gold." . onPlayer (\p -> p { plGold = plGold p + 200 })) g { gQuest = Rewarded, gScreen = Victory }
  Rewarded -> talk "\"Harrowmere sleeps soundly, thanks to you. If you want more work, ask at the Drowned Lantern.\"" g
  where talk s h = h { gScreen = Talk (nameOf LElder) s Nothing }
talkTo LInnkeeper g = serve (tnTavern (here g)) Tavern g
talkTo LMerchant g = serve (tnStore (here g)) Store g
talkTo LAcolyte g = serve (tnTemple (here g)) Temple g
talkTo LEnchanter g = serve (tnEnchanter (here g)) Enchanter g
talkTo l g = g' { gScreen = Talk (nameOf l) (rumours !! min (length rumours - 1) (floor (r * fromIntegral (length rumours)))) Nothing }
  where
    (r, g') = roll g
    rumours | LPatron _ <- l = overAle
            | tnId (here g) == 0 = ofHarrowmere
            | otherwise = ofElsewhere (here g)
    overAle =
      [ "\"Pull up a stool. Mind that one, it's got a short leg.\""
      , "\"I'd go down a crypt myself, if it weren't for my knees.\""
      , "\"It fills up in here after dark. Nobody likes the walk home.\""
      , "\"The beds are clean. It's the snoring through the wall you pay for.\"" ]
      ++ [ "\"I walked here from " ++ tnName o ++ ". Never again without a dagger. Wolves.\"" | o <- neighbours (here g) ]
      ++ common
    ofElsewhere t =
      [ "\"You've found " ++ tnName t ++ ". Not much of a " ++ kindName (tnKind t) ++ ", but it's ours.\""
      , "\"There's beds at " ++ lowerThe (tnTavern t) ++ ", if you've eight gold.\"" ]
      ++ [ "\"Keep clear of " ++ lowerThe (stName s) ++ ", out " ++ stWhere s ++ ". Nobody goes there now.\"" | s <- sites, stTown s == tnId t ]
      ++ [ "\"Follow the road " ++ bearingName (tnX o - tnX t) (tnZ o - tnZ t) ++ " and you'll come to " ++ tnName o ++ ".\"" | o <- neighbours t ]
      ++ common
    ofHarrowmere =
      [ "\"The Drowned Lantern has beds, west side of the crossroads. Don't ask how it got the name.\""
      , "\"Oswin sells steel and mail across from the tavern. There's silver too, if you've the coin.\""
      , "\"Lights up at the crypt again last night. The elder is beside herself.\""
      , "\"The chapel will close your wounds, for a coin or two.\"" ] ++ common
    common =
      [ "\"A blade just skids off a skeleton. Take a mace to it, and hear it crack.\""
      , "\"A downward chop hits hardest, but it's the easiest to dodge.\""
      , "\"Wolves come down from the hills after dark. You'll hear them before you see them.\""
      , "\"Steel goes through a wraith like smoke. Fire doesn't, nor silver.\""
      , "\"There's armour walks some crypts with nobody in it. It drinks spells. Turn its blow aside and the visor drops, and then you can burn it.\""
      , "\"If a heap of gold winks at you, hit it.\"" ]
      ++ [ "\"" ++ tnEnchanter t ++ " in " ++ tnName t ++ " sells rings of " ++ intercalate " and " (map ringName (ringsSold t)) ++ ", if you've gold to burn.\"" | t <- take 2 (sortOn (away (here g)) (filter hasEnchanter towns)) ]
    away a b = (tnX a - tnX b) ^ (2 :: Int) + (tnZ a - tnZ b) ^ (2 :: Int)
