-- | Building files into the program, so that it needs none beside it.
module Daggerhask.Embed (embedFile, fingerprint) where

import Data.Bits (xor)
import qualified Data.ByteString as B
import Data.List (isSuffixOf, sort)
import Data.Word (Word64)
import Language.Haskell.TH.Syntax (Exp, Q, addDependentFile, lift, runIO)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

-- | A file's contents as a 'B.ByteString', for use in a splice. The path is
-- from the package's own directory.
embedFile :: FilePath -> Q Exp
embedFile path = addDependentFile path >> runIO (B.readFile path) >>= lift

-- | A number that depends on every Haskell file in a directory, as a 'Word64'.
-- Line ends do not count, as Git may write them differently on Windows.
fingerprint :: FilePath -> Q Exp
fingerprint dir = do
  files <- runIO (within dir)
  mapM_ addDependentFile files
  contents <- runIO (mapM (fmap (B.filter (/= 13)) . B.readFile) files)
  lift (foldl' (B.foldl' (\h c -> (h `xor` fromIntegral c) * 1099511628211)) 14695981039346656037 contents :: Word64)
  where
    within d = concat <$> (listDirectory d >>= mapM (\n -> let p = d </> n in doesDirectoryExist p >>= \deeper -> if deeper then within p else pure [ p | ".hs" `isSuffixOf` n ]) . sort)
