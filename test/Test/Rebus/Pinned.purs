-- | The corpus pinned on 2026-11-28, before decks could be restricted, choices
-- | declared or keys assigned.
-- |
-- | `Test.Rebus.Golden` and `Test.Rebus.GoldenWide` already pin the varied
-- | inputs. This one pins the SHAPES OF KEY the library is now used for (ids in
-- | a namespace, the names of a diagram's nodes, the names of their types) and
-- | the entry points that take a deck, which the earlier corpora never
-- | exercised. Its outputs are in `Test.Rebus.GoldenPinned`, generated from the
-- | library as it stood at commit 051da32 and never typed.
-- |
-- | Like the other corpora it is FROZEN: an edit here is an edit to the evidence.
module Test.Rebus.Pinned
  ( actualPinned
  , pinnedKeys
  , smallDeck
  , tinyDeck
  ) where

import Prelude

import Data.Array (mapWithIndex, range)
import Rebus (Deck(..), Width(..), allWidths, rebusFromAnyAlias, rebusOfTextWidth, rebusOfWith, rebusOfWithWidth, seededAliasOf, seededAliasOfWith, sessionAliasOfWith, widthToInt)
import Test.Rebus.Wide (renderGlyph)

-- | A hundred sequential ids in a namespace (the hash's worst input, and
-- | Marginalia's real one), then the names a flow diagram actually carries.
pinnedKeys :: Array String
pinnedKeys =
  map (\i -> "marginalia:" <> show i) (range 100 199)
    <> map (\i -> "node " <> show i) (range 0 19)
    <>
      [ "deductible"
      , "party"
      , "layer"
      , "quota share"
      , "programme"
      , "package"
      , "step"
      , "table"
      , "pattern"
      , "build:package"
      , "build:step"
      , "reinsurance:deductible"
      , "reinsurance:party"
      , "reinsurance:layer"
      , "energy:source"
      , "energy:store"
      , "energy:use"
      , "loan:asked"
      , "loan:derived"
      , "loan:given"
      , "package prelude"
      , "package arrays"
      , "step compile"
      , "step bundle"
      , "boiler"
      , "heat pump"
      , "solar panels"
      , "hot water tank"
      , "radiators"
      , "grid"
      ]

-- | A deck of a caller's own: ten icons, in an order of its own.
smallDeck :: Deck
smallDeck = Deck [ "cat", "dog", "cow", "fish", "frog", "crow", "dove", "horse", "hippo", "bug" ]

-- | A deck narrower than the widest rebus, which has no distinct run of five to
-- | offer. What the library does then is also a persisted behaviour.
tinyDeck :: Deck
tinyDeck = Deck [ "key", "lock", "gem" ]

actualPinned :: Array String
actualPinned =
  mapWithIndex (\i k -> "w2 key " <> show i <> " | " <> renderGlyph (rebusOfTextWidth Two k)) pinnedKeys
    <> mapWithIndex (\i k -> "w5 key " <> show i <> " | " <> renderGlyph (rebusOfTextWidth Five k)) pinnedKeys
    <> mapWithIndex (\i k -> "small key " <> show i <> " | " <> renderGlyph (rebusOfWith smallDeck k)) pinnedKeys
    <> join (map smallAt allWidths)
    <> join (map tinyAt allWidths)
    <> map (\s -> "seed " <> show s <> " | " <> seededAliasOf Three s <> " | " <> seededAliasOf Five s) seeds
    <> map (\s -> "small seed " <> show s <> " | " <> sessionAliasOfWith smallDeck s <> " | " <> seededAliasOfWith Two tinyDeck s) seeds
    <> mapWithIndex (\i k -> "back " <> show i <> " | " <> renderGlyph (rebusFromAnyAlias (rebusOfTextWidth Four k).alias)) names
  where
  names = map (\i -> "node " <> show i) (range 0 19)
  seeds = range 0 39
  tag w = "w" <> show (widthToInt w)
  smallAt w = mapWithIndex
    (\i k -> "small " <> tag w <> " name " <> show i <> " | " <> renderGlyph (rebusOfWithWidth w smallDeck k))
    names
  tinyAt w = mapWithIndex
    (\i k -> "tiny " <> tag w <> " name " <> show i <> " | " <> renderGlyph (rebusOfWithWidth w tinyDeck k))
    names
