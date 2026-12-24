{-# LANGUAGE TemplateHaskell #-}
-- | Sprites rendered in Blender beforehand, by the scripts in @art@.
module Daggerhask.Sheet (Actor (..), Motion (..), motionFrames, actorMotions, actorFrame, actorSpan) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as B
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

import Daggerhask.Embed (embedFile)
import Daggerhask.Palette
import Daggerhask.Texture

-- | Creatures that have been rendered.
data Actor = Warrior | Rat | Ghoul | Lich | Wolf | Wraith | Gravecaller | Ironbound
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What an actor can be doing. Each has a row of its sheet, in the order that
-- @art/studio.py@ gives them. 'Walk' comes straight at the viewer, and 'Pass' and
-- 'Flee' go past to the left and away. 'PassRight' is 'Pass' in a mirror.
data Motion = Stand | Walk | Raise | Swing | Stagger | Fall | Pass | Flee | PassRight
  deriving (Eq, Ord, Show, Enum, Bounded)

motionFrames :: Motion -> Int
motionFrames m = case m of Stand -> 4; Raise -> 5; Swing -> 6; Stagger -> 5; _ -> 8

-- | What an actor has been rendered doing. Only wolves are seen from all sides, as
-- the others make straight for the player.
actorMotions :: Actor -> [Motion]
actorMotions a = case a of Wolf -> [minBound .. maxBound]; _ -> [Stand .. Fall]

-- | Metres across and up a frame, with the feet at the bottom.
actorSpan :: Actor -> Float
actorSpan a = case a of Rat -> 1.25; Ironbound -> 2.9; _ -> 2.5

-- | One frame of a motion. Sheets have room for eight in a row, all square.
actorFrame :: Actor -> Motion -> Int -> Texture
actorFrame a m i = mkTexture n n (\x y -> tPix sheet U.! ((fromEnum row * n + y) * tW sheet + i * n + (if m == PassRight then n - 1 - x else x)))
  where
    row = if m == PassRight then Pass else m
    sheet = case a of Warrior -> warriorSheet; Rat -> ratSheet; Ghoul -> ghoulSheet; Lich -> lichSheet; Wolf -> wolfSheet; Wraith -> wraithSheet; Gravecaller -> gravecallerSheet; Ironbound -> ironboundSheet
    n = tW sheet `div` 8

warriorSheet, ratSheet, ghoulSheet, lichSheet, wolfSheet, wraithSheet, gravecallerSheet, ironboundSheet :: Texture
warriorSheet = readTGA $(embedFile "art/skeleton.tga")
ratSheet = readTGA $(embedFile "art/rat.tga")
ghoulSheet = readTGA $(embedFile "art/ghoul.tga")
lichSheet = readTGA $(embedFile "art/lich.tga")
wolfSheet = readTGA $(embedFile "art/wolf.tga")
wraithSheet = readTGA $(embedFile "art/wraith.tga")
gravecallerSheet = readTGA $(embedFile "art/gravecaller.tga")
ironboundSheet = readTGA $(embedFile "art/ironbound.tga")
{-# NOINLINE warriorSheet #-}
{-# NOINLINE ratSheet #-}
{-# NOINLINE ghoulSheet #-}
{-# NOINLINE lichSheet #-}
{-# NOINLINE wolfSheet #-}
{-# NOINLINE wraithSheet #-}
{-# NOINLINE gravecallerSheet #-}
{-# NOINLINE ironboundSheet #-}

-- | An image from a run-length coded TGA with a colour map of 256, stored from
-- the top down. Colour 0 is see-through, and each other becomes whatever is
-- nearest in the palette, so sheets survive changes to it.
readTGA :: B.ByteString -> Texture
readTGA file
  | [B.index file i | i <- [0, 1, 2, 5, 6, 7, 16, 17]] /= [0, 1, 9, 0, 1, 24, 8, 0x20] = error "readTGA: not the kind of TGA that art/sheet.py writes"
  | otherwise = Texture w h (U.unfoldrExactN (w * h) next (18 + 3 * 256, 0, False)) U.empty
  where
    byte = fromIntegral . B.unsafeIndex file :: Int -> Int
    w = byte 12 + 256 * byte 13
    h = byte 14 + 256 * byte 15
    colours = U.generate 256 (\i -> let o = 18 + 3 * i in if i == 0 then 0 else nearest (byte (o + 2), byte (o + 1), byte o)) :: U.Vector Word8
    -- Where to read next, how much is left of a packet, and whether it repeats
    -- one colour.
    next :: (Int, Int, Bool) -> (Word8, (Int, Int, Bool))
    next (at, 0, _) = let c = byte at in next (at + 1, c `mod` 128 + 1, c >= 128)
    next (at, n, same) = (colours U.! byte at, (if same && n > 1 then at else at + 1, n - 1, same))
