-- | `Rebus.Hash` — the one string hash everything in Rebus is made from.
-- |
-- | It is a module of its own only so that `Rebus.Assign` can order keys and
-- | shuffle a deck with the same arithmetic the glyphs are dealt with. It is not
-- | a general-purpose hash and is exported for Rebus's own modules.
module Rebus.Hash
  ( hashWith
  , multiplyHashes
  ) where

import Prelude

import Data.Array (index)
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (toCharArray)

-- | A bounded, deterministic string hash of the djb2 family, reduced modulo a
-- | prime at every step so it stays inside the safe integer range no matter how
-- | long the text is — which is also what makes it reproducible on any runtime
-- | that can multiply two small ints. `seed` and `mult` vary to get weakly
-- | independent hashes out of one text.
-- |
-- | Written as an explicit loop rather than a fold to keep the library's
-- | dependency surface at the five packages every PureScript program already has.
hashWith :: Int -> Int -> String -> Int
hashWith seed mult text = abs (go seed 0)
  where
  chars = toCharArray text
  go h i = case index chars i of
    Nothing -> h
    Just c -> go ((h * mult + toCharCode c) `mod` 1000003) (i + 1)
  abs x = if x < 0 then -x else x

-- | The product of two hashes, modulo the prime `hashWith` reduces by.
-- |
-- | `hashWith` is linear in the last characters of its text, so texts that
-- | differ only there ("node 1", "node 2") get hashes that are neighbours. Where
-- | that would show (an ORDER over keys, in `Rebus.Assign`) two differently
-- | seeded hashes are multiplied, which neighbours do not survive.
-- |
-- | The multiplication is done in two halves so that no intermediate leaves the
-- | 32-bit range: both arguments are below 1000003, the first is split at a
-- | thousand, and every product and sum stays under two thousand million.
multiplyHashes :: Int -> Int -> Int
multiplyHashes one other =
  ((((one / 1000) * other) `mod` 1000003) * 1000 + (one `mod` 1000) * other) `mod` 1000003
