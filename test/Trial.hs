-- | A small crypt of two storeys laid out by hand, where tests know what is
-- where.
module Trial (trial) where

import qualified Data.Map.Strict as M

import Daggerhask.Dungeon

-- | North is up, and each letter or sign is a cell. Stairs are marked with
-- the way they climb, and the hall is open to the top of the upper storey.
--
-- > lower                 upper
-- > .....BBBBB...         .....CCCCC...
-- > .....BBBBB...         .....CCCCC...
-- > .....BBBBB...         .....CCCCC...
-- > .......-.....         ......-......
-- > .......-.....         ..-----------
-- > ..^....-.....         ............-
-- > ..^....-.....         ............-
-- > ..^....H>>>..         ...........GG
-- > .AAAA..HHHHH.         ............G
-- > .AAAA..HHHHH.         ............G
-- > .AAAA--HHHHH.         ............G
-- > .AAAA..HHHHH.         ............G
-- > .............         .............
trial :: Plan
trial = Plan
  { plCells = M.fromList (concat
      [ box 0 (1, 4) (1, 4) 0 3.6, box 0 (5, 6) (2, 2) (-1) 2.9
      , box 0 (7, 11) (1, 4) 1 8.4, box 0 (7, 7) (5, 5) 1 8.4, flight (8, 5) (1, 0) 8.4
      , box 0 (7, 7) (6, 9) (-1) 2.9, box 0 (5, 9) (10, 12) 2 3.9
      , flight (2, 5) (0, 1) 7.4, box 1 (2, 12) (8, 8) (-1) 7.4, box 1 (12, 12) (6, 7) (-1) 7.4
      , box 1 (11, 11) (5, 5) 3 8.4, box 1 (12, 12) (1, 5) 3 8.4
      , box 1 (6, 6) (9, 9) (-1) 7.4, box 1 (5, 9) (10, 12) 4 8.4 ])
  , plStart = (3, 3, 0), plBoss = (7, 11, 1)
  , plRooms = [ (0, Chamber 1 1 0 4 4), (1, Chamber 7 1 0 5 4), (2, Chamber 5 10 0 5 3), (3, Chamber 12 1 1 1 5), (4, Chamber 5 10 1 5 3) ]
  , plBarriers = [], plVaults = [], plTraps = [], plPools = []
  }
  where
    -- The upper storey is three stretches of stairs above the lower one.
    box k (x0, x1) (z0, z1) room top = [ ((x, z, k), Cell (3 * flightRise * fromIntegral k) top room Nothing) | x <- [x0 .. x1], z <- [z0 .. z1] ]
    flight (x, z) (dx, dz) top = [ ((x + i * dx, z + i * dz, 0), Cell (flightRise * fromIntegral i) top (-1) (Just (dx, dz))) | i <- [0 .. 2] ]
