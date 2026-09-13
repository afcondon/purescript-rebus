-- | The width corpus, and the properties that hold across widths.
-- |
-- | `Test.Rebus.Golden` pins what the library did before it could be anything
-- | other than a pair, and that file is the arbiter. What is here is the second
-- | layer: the same varied inputs at every width, plus the handful of equalities
-- | that say the generalisation did not move anything — that the new general API
-- | at `Two` IS `rebusOfText`, and at `Three` IS `sessionAliasOf`.
-- |
-- | Those equalities are checks rather than goldens on purpose. A golden records
-- | a value; an equality records a RELATIONSHIP, and it is the relationship that
-- | would break if someone reordered the hash seeds or swapped the
-- | de-duplication rule.
module Test.Rebus.Wide
  ( renderGlyph
  , actualWide
  , checkWideProperties
  ) where

import Prelude

import Data.Array (drop, length, mapWithIndex, nub, take, zip)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.Common (joinWith)
import Data.Tuple (fst, snd)
import Effect (Effect)
import Effect.Exception (throw)
import Rebus (Glyph, Width(..), allWidths, rebusFromAlias, rebusFromAliasWidth, rebusFromAnyAlias, rebusOfText, rebusOfTextWidth, seededAliasOf, sessionAliasOf, widthFromInt, widthToInt)
import Test.Rebus.Cases (aliases, seeds, texts)
import Test.Rebus.WideCases (wideAliases)

-- | One case as one line. Kept trivially flat so a mismatch is readable in a
-- | diff rather than something you have to decode. Icon-major and
-- | width-agnostic, so a two-icon line reads exactly as it did before the
-- | library grew wider — which is why the original goldens still match it.
renderGlyph :: Glyph -> String
renderGlyph g =
  joinWith " | " (map (\i -> i.icon <> " | " <> i.color) g.icons) <> " | " <> g.alias

-- | Every text and every seed at every width, and every alias read back without
-- | being told its width.
actualWide :: Array String
actualWide =
  join (map textsAt allWidths)
    <> join (map seedsAt allWidths)
    <> mapWithIndex (\i a -> "any alias " <> show i <> " | " <> renderGlyph (rebusFromAnyAlias a)) allAliases
  where
  textsAt w = mapWithIndex
    (\i t -> tag w <> " text " <> show i <> " | " <> renderGlyph (rebusOfTextWidth w t))
    texts
  seedsAt w = mapWithIndex
    (\i s -> tag w <> " seed " <> show i <> " | " <> seededAliasOf w s)
    seeds
  tag w = "w" <> show (widthToInt w)

allAliases :: Array String
allAliases = aliases <> wideAliases

checkWideProperties :: Effect Unit
checkWideProperties = do
  checkWidthArithmetic
  checkOldApiIsTheNewApiAtItsOwnWidth
  checkShape
  checkAliasRoundTrip
  checkPrefix

-- `widthFromInt` is the only way an `Int` becomes a `Width`, so it is the only
-- place a 0 or a 6 can be turned away. Check both directions, and check that it
-- turns them away rather than clamping.
checkWidthArithmetic :: Effect Unit
checkWidthArithmetic = do
  for_ allWidths \w ->
    when (widthFromInt (widthToInt w) /= Just w) $
      throw ("width does not round-trip through Int at " <> show (widthToInt w))
  for_ [ -1, 0, 6, 64 ] \n ->
    when (widthFromInt n /= Nothing) $
      throw ("widthFromInt accepted " <> show n <> ", which is not a width")
  when (length allWidths /= 5) $
    throw "allWidths is not the five widths"

-- The whole promise of "nothing moves silently": the pre-existing entry points
-- keep the width they shipped with, and the general form at that width is the
-- same function rather than a lookalike.
checkOldApiIsTheNewApiAtItsOwnWidth :: Effect Unit
checkOldApiIsTheNewApiAtItsOwnWidth = do
  for_ texts \t ->
    when (rebusOfTextWidth Two t /= rebusOfText t) $
      throw ("rebusOfTextWidth Two disagrees with rebusOfText on: " <> t)
  for_ seeds \s ->
    when (seededAliasOf Three s /= sessionAliasOf s) $
      throw ("seededAliasOf Three disagrees with sessionAliasOf on seed " <> show s)
  for_ allAliases \a ->
    when (rebusFromAliasWidth Two a /= rebusFromAlias a) $
      throw ("rebusFromAliasWidth Two disagrees with rebusFromAlias on: " <> a)

-- A glyph always has exactly as many icons as the width it was minted at, and
-- they are always distinct shapes — the deck is 64 and the widest run is 5, so
-- there is never an excuse for a repeat. Colours are deliberately NOT checked
-- for distinctness: the palette is 8 and de-duplication is pairwise.
checkShape :: Effect Unit
checkShape =
  for_ allWidths \w ->
    for_ texts \t -> do
      let g = rebusOfTextWidth w t
      when (length g.icons /= widthToInt w) $
        throw ("wrong icon count at width " <> show (widthToInt w) <> " for: " <> t)
      when (length (nub (map _.icon g.icons)) /= widthToInt w) $
        throw ("repeated icon at width " <> show (widthToInt w) <> " for: " <> t)

-- The alias is the typeable form, and "typeable" is worth nothing if the
-- picture cannot be recovered from the characters. Deck names carry no hyphen,
-- so splitting gives back exactly what was joined — at every width.
checkAliasRoundTrip :: Effect Unit
checkAliasRoundTrip =
  for_ allWidths \w ->
    for_ texts \t -> do
      let g = rebusOfTextWidth w t
      when (rebusFromAnyAlias g.alias /= g) $
        throw ("alias does not round-trip at width " <> show (widthToInt w) <> ": " <> g.alias)

-- Position k always reads hash seed k, so a wider rebus EXTENDS a narrower one
-- rather than displacing it. That is what makes appending two seeds for widths
-- four and five a safe change rather than a migration, and it is worth an
-- assertion because a well-meaning refactor of `indicesFor` could quietly
-- reorder them.
checkPrefix :: Effect Unit
checkPrefix =
  for_ texts \t ->
    for_ (zip allWidths (drop 1 allWidths)) \p -> do
      let
        narrow = rebusOfTextWidth (fst p) t
        wide = rebusOfTextWidth (snd p) t
      when (take (length narrow.icons) wide.icons /= narrow.icons) $
        throw
          ( "width " <> show (widthToInt (snd p)) <> " is not an extension of width "
              <> show (widthToInt (fst p))
              <> " for: "
              <> t
          )
