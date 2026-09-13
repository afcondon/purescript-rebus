-- | The golden test, and the only test this library really needs.
-- |
-- | Everything Rebus does is a pure function from content to an identity that
-- | someone has already written down. There is no behaviour to characterise
-- | beyond "the same input still produces the same picture", so the test is a
-- | frozen corpus (`Test.Rebus.Cases`) and its frozen outputs
-- | (`Test.Rebus.Golden`), compared line for line.
module Test.Main (main) where

import Prelude

import Data.Array (filter, length, mapWithIndex, zip)
import Data.Foldable (for_)
import Data.Tuple (fst, snd)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Rebus (Chords(..), Glyph, canonical, rebusFromAlias, rebusOf, rebusOfText, sessionAliasOf)
import Test.Rebus.Cases (aliases, seeds, texts)
import Test.Rebus.Golden (golden)

main :: Effect Unit
main = do
  checkChordsWireFormat
  checkGoldens

-- The `Chords` instance is not free to be whatever reads nicely: it has to be
-- the serialisation the existing consumers already hash, or every progression
-- they have saved changes identity. Pin the string itself, and check that going
-- through the class lands on the same rebus as hashing the string by hand.
checkChordsWireFormat :: Effect Unit
checkChordsWireFormat = do
  let chords = Chords [ [ 42, 61, 66, 70, 78 ], [ 46, 58, 65, 72, 74, 79 ] ]
  let text = "42,61,66,70,78 46,58,65,72,74,79"
  when (canonical chords /= text) $
    throw ("Chords canonical form drifted: " <> canonical chords <> " /= " <> text)
  when (rebusOf chords /= rebusOfText text) $
    throw "rebusOf over Chords disagrees with rebusOfText over its canonical form"
  when (canonical (Chords []) /= "") $
    throw "an empty progression should canonicalise to the empty string"

checkGoldens :: Effect Unit
checkGoldens = do
  when (length actual /= length golden) $
    throw ("corpus and goldens are different lengths: " <> show (length actual) <> " vs " <> show (length golden))
  let mismatches = filter (\p -> fst p /= snd p) (zip actual golden)
  for_ mismatches \p ->
    log ("MISMATCH\n  got:      " <> fst p <> "\n  expected: " <> snd p)
  case mismatches of
    [] -> log ("rebus goldens: " <> show (length golden) <> " cases, all matching")
    _ -> throw (show (length mismatches) <> " golden mismatch(es) — the code is wrong, not the goldens")

actual :: Array String
actual =
  mapWithIndex (\i t -> "text " <> show i <> " | " <> renderGlyph (rebusOfText t)) texts
    <> mapWithIndex (\i a -> "alias " <> show i <> " | " <> renderGlyph (rebusFromAlias a)) aliases
    <> mapWithIndex (\i s -> "seed " <> show i <> " | " <> sessionAliasOf s) seeds

-- One case as one line. Kept trivially flat so a mismatch is readable in a diff
-- rather than something you have to decode.
renderGlyph :: Glyph -> String
renderGlyph g =
  g.first.icon <> " | " <> g.first.color <> " | "
    <> g.second.icon
    <> " | "
    <> g.second.color
    <> " | "
    <> g.alias
