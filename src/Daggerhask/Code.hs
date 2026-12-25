-- | What two friends have to tell each other, by chat or however they like,
-- before their games can meet over the internet.
module Daggerhask.Code (Code (..), written, readCode, mostPlaces) where

import Data.Char (digitToInt, intToDigit, isDigit, isHexDigit, isSpace)
import Data.List (intercalate)
import Data.Word (Word64)
import Network.Socket (SockAddr (..), tupleToHostAddress)

data Code = Code
  { cdPass :: !Word64         -- ^ whoever wants to reach the game that this came from has to know it
  , cdPlaces :: [SockAddr] }  -- ^ where that game might be reached, from outside or from the same house
  deriving (Eq, Show)

-- | Such as @0123456789abcdef\@203.0.113.7:40000,192.168.1.5:27272@.
written :: Code -> String
written (Code pass places) = [ intToDigit (fromIntegral (pass `div` 16 ^ i `mod` 16)) | i <- [15, 14 .. 0 :: Int] ] ++ "@" ++ intercalate "," (map show places)

-- | Chats and terminals may have broken it into lines.
readCode :: String -> Maybe Code
readCode text = case break (== '@') (filter (not . isSpace) text) of
  (pass, '@' : places)
    | length pass == 16, all isHexDigit pass, Just as <- mapM place (split ',' places), length as <= mostPlaces ->
        Just (Code (foldl (\n d -> n * 16 + fromIntegral (digitToInt d)) 0 pass) as)
  _ -> Nothing
  where
    place s = case split ':' s of
      [host, port] | Just [a, b, c, d] <- mapM (number 255) (split '.' host), Just p <- number 65535 port, a > 0, a < 224, p > 0 ->
        Just (SockAddrInet (fromIntegral p) (tupleToHostAddress (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d)))
      _ -> Nothing
    number :: Int -> String -> Maybe Int
    number most ds | not (null ds), length ds <= 5, all isDigit ds, read ds <= most = Just (read ds)
                   | otherwise = Nothing
    split c s = case break (== c) s of
      (a, _ : rest) -> a : split c rest
      (a, []) -> [a]

-- | In one code. A game sends to all of them, so there should not be many.
mostPlaces :: Int
mostPlaces = 8
