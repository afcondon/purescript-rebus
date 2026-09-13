-- | `Rebus` — identity without a name.
-- |
-- | A rebus is a deterministic map from content to a memorable pictographic
-- | identity: an ORDERED PAIR of coloured icons — "red cow, blue star" — with a
-- | typeable hyphenated alias, `"cow-ambulance"`.
-- |
-- | It exists to dissolve the tension between saving fast and saving named. A
-- | thing worth keeping usually arrives mid-flow, when stopping to invent a name
-- | is exactly the wrong demand; but a pile of anonymous captures is unusable,
-- | because nothing in it can be recognised, referred to, or typed. So every
-- | capture gets an identity derived from its own content, immediately and for
-- | free, and naming becomes a later, optional promotion rather than a toll on
-- | the way in.
-- |
-- | Two halves, and they answer different questions:
-- |
-- |   • **content → icon shapes.** Two weakly-independent hashes of the canonical
-- |     text pick an ordered pair from the deck. Identical content lands on the
-- |     identical pair, which gives deduplication for nothing; a real edit
-- |     avalanches to a visibly different pair. Pairs rather than singles because
-- |     ~64 icons give ~4000 ordered pairs, and because an absurd juxtaposition
-- |     ("cow-ambulance", "star-bomb") is far more memorable than any lone icon —
-- |     the bizarre-imagery trick that mnemonists have used for centuries.
-- |   • **icon name → colour.** Each icon's colour is a hash of its OWN name, so
-- |     `cow` is always red and `star` always blue. This is what makes the alias
-- |     lossless: a rebus reconstructed from the six typed characters of
-- |     `"cow-ambulance"` renders identically to one computed live from the
-- |     content, because nothing about the colour came from the content.
-- |
-- | Rebus is **renderer-free**. It yields an icon NAME and a colour STRING and
-- | draws nothing; mapping those onto FontAwesome classes, SVG symbols, ANSI
-- | escapes or a plotter is the consumer's business.
module Rebus
  ( module Rebus.Canonical
  , module Rebus.Deck
  , GlyphIcon
  , Glyph
  , ChipView
  , rebusOf
  , rebusOfText
  , rebusOfWith
  , rebusFromAlias
  , sessionAliasOf
  , sessionAliasOfWith
  ) where

import Prelude

import Data.Array (elem, index)
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (toCharArray)
import Data.String.Common (joinWith, split)
import Data.String.Pattern (Pattern(..))
import Rebus.Canonical (class Canonical, Chords(..), canonical)
import Rebus.Deck (Deck(..), Palette(..), defaultDeck, defaultPalette, deckIcons, deckSize, paletteColors, paletteSize)

-- | One drawable element: an icon name from the deck, and the colour to tint it.
-- |
-- | A record rather than a newtype on purpose — this is the *output boundary*,
-- | consumed field by field by a renderer that has its own vocabulary. There is
-- | no invariant here to protect; the invariants live upstream, in the deck and
-- | the canonical text.
type GlyphIcon =
  { icon :: String
  , color :: String
  }

-- | A content's identity: the picture (two coloured icons, in order) and the
-- | `alias` that spells it, `"cow-ambulance"`. The alias is the typeable form —
-- | the one that goes in a text field, a filename, a pattern, a completion menu —
-- | and it round-trips through `rebusFromAlias` without loss.
type Glyph =
  { first :: GlyphIcon
  , second :: GlyphIcon
  , alias :: String
  }

-- | An identity plus whether the live thing has drifted from it — the pair a
-- | status indicator needs. `diverged` is the "you have edited this since it was
-- | parked" flag, conventionally drawn as a fade; a thing with no identity at all
-- | is `Nothing`, so `Maybe ChipView` is the whole state of one indicator.
type ChipView =
  { glyph :: Glyph
  , diverged :: Boolean
  }

-- | The rebus for anything that can say what it canonically is.
rebusOf :: forall a. Canonical a => a -> Glyph
rebusOf = rebusOfText <<< canonical

-- | The rebus for text that is ALREADY canonical — a printed eDSL, a normalised
-- | document, whatever the caller's own format says the content is.
-- |
-- | This is the escape hatch for callers whose canonical form is produced
-- | somewhere else entirely (a pretty-printer, a parser's inverse) and would gain
-- | nothing from a `Canonical` instance. It is the same function `rebusOf` ends
-- | up calling, so the two are interchangeable given the same string.
rebusOfText :: String -> Glyph
rebusOfText = rebusOfWith defaultDeck

-- | The rebus for canonical text against a deck of your own.
-- |
-- | Remember what a different deck means: a different identity space. Nothing
-- | here stops two programs using different decks, and nothing will tell them —
-- | they will simply draw different pictures for the same content, which is the
-- | one failure a rebus is supposed to make impossible. Pick a deck once, per
-- | identity space, and treat a change to it as a migration.
rebusOfWith :: Deck -> String -> Glyph
rebusOfWith d text =
  let
    n = deckSize d
    i1 = hashWith 5381 33 text `mod` n
    i2raw = hashWith 7919 37 text `mod` n
    -- Bump the second off the first: a doubled icon reads as a mistake rather
    -- than as an identity, and it wastes half the memorability of the pair.
    i2 = if i2raw == i1 then (i2raw + 1) `mod` n else i2raw
  in
    glyphFor (iconAt d i1) (iconAt d i2)

-- | Recover a rebus from its alias — for drawing an identity that arrived as
-- | text, from a file, a pattern, or someone's notes.
-- |
-- | It consults no deck, and it doesn't need to: the alias already names the
-- | icons, and colour follows the name. That is why a hand-typed or promoted
-- | alias still renders, and why this is the one function in the library that
-- | cannot disagree with another implementation.
rebusFromAlias :: String -> Glyph
rebusFromAlias alias = case split (Pattern "-") alias of
  [ a, b ] -> glyphFor a b
  _ -> glyphFor alias alias

-- | A CONTAINER's identity: three distinct icons from a seed, hyphen-joined —
-- | `"cat-rocket-anchor"`.
-- |
-- | Two differences from `rebusOf`, and both are the point. It is a TRIPLE, so a
-- | container never reads as one of the pairs it contains — a session is not a
-- | take, a folder is not a file, and the eye should know that before it reads
-- | the words. And it is seeded rather than content-hashed, because a container
-- | has no content to hash: it should NOT dedup with another container that
-- | happens to be empty in the same way, and it should not change identity as
-- | things are put into it. Mint the seed once, persist the alias, and recover
-- | the icons by splitting on `-` exactly as `rebusFromAlias` does.
-- |
-- | Consumers conventionally draw a triple monochrome, leaving colour to mean
-- | "this is content".
sessionAliasOf :: Int -> String
sessionAliasOf = sessionAliasOfWith defaultDeck

-- | A container's identity against a deck of your own. The deck warning on
-- | `rebusOfWith` applies here too.
sessionAliasOfWith :: Deck -> Int -> String
sessionAliasOfWith d seed =
  let
    n = deckSize d
    s = show seed
    i1 = hashWith 5381 33 s `mod` n
    i2 = avoid [ i1 ] (hashWith 7919 37 s `mod` n)
    i3 = avoid [ i1, i2 ] (hashWith 104729 41 s `mod` n)
  in
    joinWith "-" (map (iconAt d) [ i1, i2, i3 ])
  where
  avoid used x = if elem x used then avoid used ((x + 1) `mod` deckSize d) else x

-- ---------------------------------------------------------------------------
-- Internals
-- ---------------------------------------------------------------------------

-- Colour a pair of icon names. Each colour is a hash of its own name — never of
-- the content — so the pair survives the round trip through its alias. The
-- second is bumped off the first for the same reason the shapes are: a pair in
-- one colour throws away half of what makes it memorable.
glyphFor :: String -> String -> Glyph
glyphFor n1 n2 =
  let
    c1 = colorIdx n1
    c2raw = colorIdx n2
    c2 = if c2raw == c1 then (c2raw + 1) `mod` paletteSize defaultPalette else c2raw
  in
    { first: { icon: n1, color: colorAt c1 }
    , second: { icon: n2, color: colorAt c2 }
    , alias: n1 <> "-" <> n2
    }

colorIdx :: String -> Int
colorIdx name = hashWith 2749 31 name `mod` paletteSize defaultPalette

colorAt :: Int -> String
colorAt i = fromMaybe "#5a564b" (index (paletteColors defaultPalette) i)

-- A deck index to its icon name. Out of range falls back to a deck entry rather
-- than to nothing, so a malformed deck degrades to a dull rebus instead of a
-- blank one.
iconAt :: Deck -> Int -> String
iconAt d i = fromMaybe "star" (index (deckIcons d) i)

-- A bounded, deterministic string hash of the djb2 family, reduced modulo a
-- prime at every step so it stays inside the safe integer range no matter how
-- long the text is — which is also what makes it reproducible on any runtime
-- that can multiply two small ints. `seed` and `mult` vary to get weakly
-- independent hashes out of one text.
--
-- Written as an explicit loop rather than a fold to keep the library's
-- dependency surface at the five packages every PureScript program already has.
hashWith :: Int -> Int -> String -> Int
hashWith seed mult text = abs (go seed 0)
  where
  chars = toCharArray text
  go h i = case index chars i of
    Nothing -> h
    Just c -> go ((h * mult + toCharCode c) `mod` 1000003) (i + 1)
  abs x = if x < 0 then -x else x
