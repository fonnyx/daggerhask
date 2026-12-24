-- | Keeping a game in a file.
module Daggerhask.Save (Loaded (..), saveTo, loadFrom) where

import Control.Exception (IOException, try)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (takeDirectory)
import System.IO (readFile')
import System.IO.Error (isDoesNotExistError)

import Daggerhask.Game (Game, readSave)

-- | What came of looking for a saved game.
data Loaded = Missing | Damaged | Loaded Game deriving (Eq, Show)

-- | Save a game, and say whether that worked. The file is written beside the
-- last one and then takes its place, so that the last one is still whole if
-- anything goes wrong on the way.
saveTo :: FilePath -> Game -> IO Bool
saveTo path g = either failed (const True) <$> try (createDirectoryIfMissing True (takeDirectory path) >> writeFile new (show g) >> renameFile new path)
  where
    new = path ++ ".new"
    failed :: IOException -> Bool
    failed _ = False

loadFrom :: FilePath -> IO Loaded
loadFrom path = either failed (maybe Damaged Loaded . readSave) <$> try (readFile' path)
  where failed e = if isDoesNotExistError e then Missing else Damaged
