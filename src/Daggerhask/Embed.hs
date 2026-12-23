-- | Building files into the program, so that it needs none beside it.
module Daggerhask.Embed (embedFile) where

import qualified Data.ByteString as B
import Language.Haskell.TH.Syntax (Exp, Q, addDependentFile, lift, runIO)

-- | A file's contents as a 'B.ByteString', for use in a splice. The path is
-- from the package's own directory.
embedFile :: FilePath -> Q Exp
embedFile path = addDependentFile path >> runIO (B.readFile path) >>= lift
