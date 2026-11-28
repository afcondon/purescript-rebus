-- | The golden test, and the only test this library really needs.
-- |
-- | Everything Rebus does is a pure function from content to an identity that
-- | someone has already written down. There is no behaviour to characterise
-- | beyond "the same input still produces the same picture", so the test is a
-- | frozen corpus (`Test.Rebus.Cases`) and its frozen outputs
-- | (`Test.Rebus.Golden`), compared line for line.
-- |
-- | There are two corpora, and they are not equals. `Test.Rebus.Golden` is the
-- | ARBITER: 63 lines captured from `Triggerfish.Glyph` before a character of it
-- | was moved here, and a mismatch against it means the code is wrong. The wider
-- | corpus (`Test.Rebus.GoldenWide`) was captured from this library once it could
-- | be widths one to five, and it protects the generalisation rather than
-- | founding it — which is why `Test.Rebus.Wide` also carries the equalities that
-- | tie the wide API back to the narrow one.
module Test.Main (main) where

import Prelude

import Data.Array (filter, length, mapWithIndex, zip)
import Data.Foldable (for_)
import Data.Tuple (fst, snd)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Rebus (Chords(..), canonical, chordsOf, rebusFromAlias, rebusOf, rebusOfText, sessionAliasOf)
import Test.Rebus.Assign (checkAssignLaws)
import Test.Rebus.Cases (aliases, seeds, texts)
import Test.Rebus.Decks (checkDeckLaws)
import Test.Rebus.Golden (golden)
import Test.Rebus.GoldenPinned (goldenPinned)
import Test.Rebus.GoldenWide (goldenWide)
import Test.Rebus.Pinned (actualPinned)
import Test.Rebus.Wide (actualWide, checkWideProperties, renderGlyph)

main :: Effect Unit
main = do
  checkChordsWireFormat
  checkCorpus "rebus goldens" actual golden
  checkWideProperties
  checkCorpus "rebus width goldens" actualWide goldenWide
  checkCorpus "rebus pinned goldens (2026-11-28, before decks and assignment)" actualPinned goldenPinned
  checkDeckLaws
  checkAssignLaws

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
  -- `chordsOf` is the path two programs share, and its whole job is that the
  -- order notes happened to arrive in cannot change the identity. A voicing
  -- engine hands over bass-first, a MIDI capture hands over finger order, a
  -- printer hands over ascending; all three are one chord.
  when (rebusOf (chordsOf [ [ 61, 42, 66 ] ]) /= rebusOf (chordsOf [ [ 42, 61, 66 ] ])) $
    throw "chordsOf let the order within a chord change the identity"
  when (canonical (chordsOf [ [ 61, 42, 66 ], [ 58, 46 ] ]) /= "42,61,66 46,58") $
    throw ("chordsOf normal form drifted: " <> canonical (chordsOf [ [ 61, 42, 66 ], [ 58, 46 ] ]))
  -- The progression's OWN order still counts: backwards is a different piece.
  when (rebusOf (chordsOf [ [ 42, 61 ], [ 46, 58 ] ]) == rebusOf (chordsOf [ [ 46, 58 ], [ 42, 61 ] ])) $
    throw "chordsOf normalised the order of the progression, not just of each chord"
  -- A doubled octave survives the sort, so a thickened voicing keeps its own
  -- identity rather than collapsing onto the thin one.
  when (rebusOf (chordsOf [ [ 42, 54, 54 ] ]) == rebusOf (chordsOf [ [ 42, 54 ] ])) $
    throw "chordsOf dropped duplicate notes"

checkCorpus :: String -> Array String -> Array String -> Effect Unit
checkCorpus label got want = do
  when (length got /= length want) $
    throw (label <> ": corpus and goldens are different lengths: " <> show (length got) <> " vs " <> show (length want))
  let mismatches = filter (\p -> fst p /= snd p) (zip got want)
  for_ mismatches \p ->
    log ("MISMATCH\n  got:      " <> fst p <> "\n  expected: " <> snd p)
  case mismatches of
    [] -> log (label <> ": " <> show (length want) <> " cases, all matching")
    _ -> throw (label <> ": " <> show (length mismatches) <> " golden mismatch(es) — the code is wrong, not the goldens")

actual :: Array String
actual =
  mapWithIndex (\i t -> "text " <> show i <> " | " <> renderGlyph (rebusOfText t)) texts
    <> mapWithIndex (\i a -> "alias " <> show i <> " | " <> renderGlyph (rebusFromAlias a)) aliases
    <> mapWithIndex (\i s -> "seed " <> show i <> " | " <> sessionAliasOf s) seeds
