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
  , without
  , only
  , Theme(..)
  , allThemes
  , themeName
  , themeFromName
  , themeIcons
  , themeOfIcon
  , themeDeck
  , themesDeck
  , Palette(..)
  , defaultPalette
  , paletteColors
  , paletteSize
  ) where

import Prelude

import Data.Array (any, elem, filter, find, length)
import Data.Maybe (Maybe)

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

-- ---------------------------------------------------------------------------
-- Restricting a deck
-- ---------------------------------------------------------------------------

-- | The deck with the named icons WITHDRAWN, the rest left in their order.
-- |
-- | This is for icons that mean something to your subject. A reader reads a
-- | flame as heat and a skull as danger whether or not anyone meant it, so a
-- | pure hash will sooner or later say something false: a flame on the thing
-- | that is cold. Withdraw every icon that carries meaning for the subject, deal
-- | names from what is left, and place the withdrawn ones only by declaration
-- | (`Rebus.Choice`).
-- |
-- | The library ships no list of "loaded" icons, on purpose: what is loaded
-- | depends on the subject (a bolt means nothing in a build and electricity in
-- | a house), so the list belongs with the subject's vocabulary.
-- |
-- | The warning on `defaultDeck` applies with full force. A restricted deck is a
-- | different identity space: the same text deals to a different glyph, and an
-- | icon withdrawn LATER re-deals everything dealt before. Decide what is
-- | withdrawn once, per identity space.
without :: Array String -> Deck -> Deck
without names (Deck icons) = Deck (filter (\icon -> not (elem icon names)) icons)

-- | The deck with ONLY the named icons kept, in the deck's order (not the order
-- | they are named in, so two callers who list the same icons differently still
-- | hold the same deck). A name the deck does not hold adds nothing.
only :: Array String -> Deck -> Deck
only names (Deck icons) = Deck (filter (\icon -> elem icon names) icons)

-- ---------------------------------------------------------------------------
-- Themes
-- ---------------------------------------------------------------------------

-- | A named part of `defaultDeck`. The six themes PARTITION it: every one of
-- | the sixty-four icons is in exactly one theme.
-- |
-- | A theme is how a picture can say which subject it belongs to before any
-- | word is read: deal one subject's names from `Animals` and another's from
-- | `Travel` and the two cannot share an icon, so they look like two families
-- | rather than one. (`Rebus.Assign.assignThemes` hands themes out to subjects.)
-- |
-- | They are unequal in size, and the size is the limit on what a theme can
-- | name without two things sharing an icon: `Nature` 14, `Animals` 13,
-- | `Travel` and `Emblems` 12, `Tools` 9, `Music` 4. Join themes with
-- | `themesDeck` when one is too small.
-- |
-- | A closed set, like `Width`: the themes are a fact about `defaultDeck`, not
-- | a vocabulary a caller extends. A subset of your own is `only`.
data Theme
  = Animals
  | Travel
  | Nature
  | Tools
  | Music
  | Emblems

derive instance eqTheme :: Eq Theme
derive instance ordTheme :: Ord Theme

-- | Every theme, in a fixed order.
allThemes :: Array Theme
allThemes = [ Animals, Travel, Nature, Tools, Music, Emblems ]

-- | A theme's name as text, for a label or a stored setting.
themeName :: Theme -> String
themeName = case _ of
  Animals -> "animals"
  Travel -> "travel"
  Nature -> "nature"
  Tools -> "tools"
  Music -> "music"
  Emblems -> "emblems"

-- | The theme a stored name spells, if it spells one.
themeFromName :: String -> Maybe Theme
themeFromName name = find (\theme -> themeName theme == name) allThemes

-- | The icons of a theme. Membership is the fact; the order a theme's deck
-- | deals in is always `defaultDeck`'s (see `themeDeck`).
themeIcons :: Theme -> Array String
themeIcons = case _ of
  Animals ->
    [ "feather", "fish", "frog", "crow", "dove", "cat", "dog", "horse", "hippo", "dragon", "spider", "bug", "cow" ]
  Travel ->
    [ "anchor", "rocket", "bicycle", "car", "plane", "ship", "truck", "bus", "tractor", "compass", "map", "ambulance" ]
  Nature ->
    [ "star", "moon", "sun", "cloud", "bolt", "fire", "leaf", "tree", "snowflake", "mountain", "tornado", "meteor", "seedling", "spa" ]
  Tools ->
    [ "key", "lock", "flask", "umbrella", "hammer", "wrench", "gear", "plug", "bath" ]
  Music ->
    [ "bell", "guitar", "drum", "music" ]
  Emblems ->
    [ "bomb", "ghost", "skull", "heart", "gem", "crown", "cube", "dice", "book", "atom", "brain", "eye" ]

-- | Which theme an icon of `defaultDeck` belongs to; `Nothing` for a name that
-- | is not in the default deck.
themeOfIcon :: String -> Maybe Theme
themeOfIcon icon = find (\theme -> elem icon (themeIcons theme)) allThemes

-- | The deck of one theme: its icons, in `defaultDeck`'s order.
-- |
-- | A different deck, so a different identity space, like any other.
themeDeck :: Theme -> Deck
themeDeck theme = themesDeck [ theme ]

-- | The deck of several themes together, in `defaultDeck`'s order whatever
-- | order the themes are named in. `themesDeck allThemes == defaultDeck`.
themesDeck :: Array Theme -> Deck
themesDeck themes =
  Deck (filter (\icon -> any (\theme -> elem icon (themeIcons theme)) themes) (deckIcons defaultDeck))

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
