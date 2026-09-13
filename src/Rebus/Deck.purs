-- | `Rebus.Deck` — the icon deck and the colour palette: the two tables a rebus
-- | is drawn from.
-- |
-- | The deck is a **value**, not a constant, because some consumer will one day
-- | want a deck of its own — animals only, a house icon set, a deck sized to what
-- | a small display can render. But read the warning on `defaultDeck` before
-- | reaching for one: swapping decks is a versioning decision, not a preference.
module Rebus.Deck
  ( Deck(..)
  , defaultDeck
  , deckIcons
  , deckSize
  , Palette(..)
  , defaultPalette
  , paletteColors
  , paletteSize
  ) where

import Prelude

import Data.Array (length)

-- | An ordered list of icon NAMES. Rebus never draws anything; a name is
-- | whatever the consumer's renderer can look up — a FontAwesome class, an SVG
-- | id, a key into a sprite sheet.
-- |
-- | The deck must hold at least as many entries as the widest rebus drawn from
-- | it, since a run is bumped apart so no icon repeats. Size is the whole of the
-- | collision story: 64 entries give 64 identities at width one, 64x63 = 4032 at
-- | two and 249984 at three, so how wide a consumer draws follows from how many
-- | things it must tell apart (see `Rebus.Width`).
newtype Deck = Deck (Array String)

derive instance eqDeck :: Eq Deck

-- | The deck Rebus ships with: sixty-four concrete, drawable nouns, each of
-- | which happens to be a FontAwesome free-solid name so the common case needs
-- | no mapping table at all.
-- |
-- | ORDER IS THE IDENTITY. An index into this array is what a content hash
-- | actually produces, so reordering an entry, removing one, or inserting in the
-- | middle silently re-identifies every rebus ever minted: the alias someone
-- | wrote down stops matching the picture they remember. The array is therefore
-- | FIXED and APPEND-ONLY — and even appending changes identities, because the
-- | hash is reduced modulo the deck size.
-- |
-- | The same goes for `rebusOfWith` and a deck of your own. A different deck is a
-- | different identity space; two programs that must agree have to agree on the
-- | deck first, and a program that changes its deck has performed a data
-- | migration whether or not it migrated anything.
defaultDeck :: Deck
defaultDeck = Deck
  [ "bomb", "star", "moon", "sun", "cloud", "bolt", "fire", "leaf"
  , "tree", "feather", "fish", "frog", "crow", "dove", "cat", "dog"
  , "horse", "hippo", "dragon", "spider", "bug", "ghost", "skull", "heart"
  , "anchor", "bell", "key", "lock", "gem", "crown", "cube", "dice"
  , "flask", "rocket", "bicycle", "car", "plane", "ship", "truck", "bus"
  , "tractor", "compass", "map", "book", "guitar", "drum", "music", "umbrella"
  , "snowflake", "mountain", "tornado", "meteor", "atom", "brain", "eye", "cow"
  , "ambulance", "hammer", "wrench", "gear", "seedling", "spa", "plug", "bath"
  ]

deckIcons :: Deck -> Array String
deckIcons (Deck icons) = icons

deckSize :: Deck -> Int
deckSize (Deck icons) = length icons

-- | An ordered list of colours, as whatever string the consumer's renderer
-- | understands. The shipped palette is CSS, since that is where these were
-- | first drawn, but nothing here parses them.
newtype Palette = Palette (Array String)

derive instance eqPalette :: Eq Palette

-- | Eight hues spaced around the wheel, all mid-dark so a small icon still reads
-- | against a light ground.
-- |
-- | Unlike the deck, the palette is NOT part of the identity: a rebus is
-- | identified by its icons, which is what the alias records, and colour is a
-- | memorability accent laid on top ("red cow, blue star" is easier to hold than
-- | "cow, star"). Recolouring is therefore a visual change and not a migration —
-- | which is why `rebusOfWith` takes a deck and no palette.
-- |
-- | Eight is also why colour de-duplication is only ever pairwise. A run of five
-- | icons cannot be given five well-separated hues out of eight, and should not
-- | try: all that is needed is that two icons standing side by side are not
-- | mistaken for one shape drawn twice.
defaultPalette :: Palette
defaultPalette = Palette
  [ "hsl(0, 62%, 44%)" -- red
  , "hsl(28, 72%, 42%)" -- orange
  , "hsl(45, 80%, 36%)" -- ochre
  , "hsl(142, 55%, 32%)" -- green
  , "hsl(188, 62%, 32%)" -- teal
  , "hsl(214, 62%, 44%)" -- blue
  , "hsl(262, 44%, 50%)" -- violet
  , "hsl(322, 52%, 46%)" -- magenta
  ]

paletteColors :: Palette -> Array String
paletteColors (Palette colors) = colors

paletteSize :: Palette -> Int
paletteSize (Palette colors) = length colors
