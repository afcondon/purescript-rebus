-- | `Rebus` — identity without a name.
-- |
-- | A rebus is a deterministic map from content to a memorable pictographic
-- | identity: an ORDERED RUN of one to five coloured icons — "red cow, blue
-- | star" — with a typeable hyphenated alias, `"cow-ambulance"`.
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
-- |   • **content → icon shapes.** One weakly-independent hash per position
-- |     picks an ordered run from the deck. Identical content lands on the
-- |     identical run, which gives deduplication for nothing; a real edit
-- |     avalanches to a visibly different run. Runs rather than singles because
-- |     64 icons give only 64 identities but ~4000 ordered pairs, and because an
-- |     absurd juxtaposition ("cow-ambulance", "star-bomb") is far more memorable
-- |     than any lone icon — the bizarre-imagery trick that mnemonists have used
-- |     for centuries.
-- |   • **icon name → colour.** Each icon's colour is a hash of its OWN name, so
-- |     `cow` is always red and `star` always blue. This is what makes the alias
-- |     lossless: a rebus reconstructed from the thirteen typed characters of
-- |     `"cow-ambulance"` renders identically to one computed live from the
-- |     content, because nothing about the colour came from the content.
-- |
-- | **How many icons** is the caller's decision and it follows from arithmetic,
-- | not taste: an identity must be unique across the set of things it
-- | distinguishes, so the width is set by how many things that is. See `Width`,
-- | and the table in the README.
-- |
-- | Rebus is **renderer-free**. It yields an icon NAME and a colour STRING and
-- | draws nothing; mapping those onto FontAwesome classes, SVG symbols, ANSI
-- | escapes or a plotter is the consumer's business.
-- |
-- | What is here DEALS: content in, identity out, by hash alone. Three things a
-- | hash cannot do live beside it and are imported by name: `Rebus.Choice` (this
-- | one is declared, not dealt), `Rebus.Assign` (a finite set of keys, given
-- | glyphs that share no icon) and `Rebus.Parts` (a family and a member in one
-- | name). The deck they deal from can be restricted and themed in `Rebus.Deck`.
module Rebus
  ( module Rebus.Canonical
  , module Rebus.Deck
  , Width(..)
  , allWidths
  , widthToInt
  , widthFromInt
  , GlyphIcon
  , Glyph
  , ChipView
  , rebusOf
  , rebusOfWidth
  , rebusOfText
  , rebusOfTextWidth
  , rebusOfWith
  , rebusOfWithWidth
  , rebusFromAlias
  , rebusFromAliasWidth
  , rebusFromAnyAlias
  , glyphOfIcons
  , iconNames
  , sessionAliasOf
  , sessionAliasOfWith
  , seededAliasOf
  , seededAliasOfWith
  ) where

import Prelude

import Data.Array (elem, index, length, replicate)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.Common (joinWith, split)
import Data.String.Pattern (Pattern(..))
import Rebus.Canonical (class Canonical, Chords(..), canonical, chordsOf)
import Rebus.Deck (Deck(..), Palette(..), Theme(..), allThemes, defaultDeck, defaultPalette, deckIcons, deckSize, only, paletteColors, paletteSize, themeDeck, themeFromName, themeIcons, themeName, themeOfIcon, themesDeck, without)
import Rebus.Hash (hashWith)

-- ---------------------------------------------------------------------------
-- Width
-- ---------------------------------------------------------------------------

-- | How many icons one identity is made of.
-- |
-- | This is a decision about UNIQUENESS, not about how much room the chip has. A
-- | rebus is only an identity if no two of the things it distinguishes collide,
-- | and with a 64-icon deck the supply is small enough that the arithmetic bites
-- | almost immediately: one icon gives 64 identities, two give 64×63 = 4032,
-- | three 249984. Even a perfect hash puts two of 289 items in the same bucket
-- | of 4032 about ten times over (the birthday problem, not a flaw in the hash).
-- | So: dozens of things → `Two`; hundreds to a few thousand → `Three`; more
-- | only above that.
-- |
-- | `Five` is the ceiling, and deliberately. Past four the mnemonic stops being
-- | one absurd image and becomes a list to recite, and the alias stops being
-- | typeable — `cow-ambulance-anchor-spider-tornado` is thirty-five characters,
-- | which is not something anyone puts in a filename or a pattern by hand.
-- |
-- | A closed set rather than a clamped `Int` because there is no meaning for a
-- | width of 0, 6 or -1: a caller who computes one should be made to say what it
-- | does about it, which is what `widthFromInt` is for.
data Width
  = One
  | Two
  | Three
  | Four
  | Five

derive instance eqWidth :: Eq Width
derive instance ordWidth :: Ord Width

-- | Every width, narrowest first — for a test sweep, or a UI that offers them.
allWidths :: Array Width
allWidths = [ One, Two, Three, Four, Five ]

widthToInt :: Width -> Int
widthToInt = case _ of
  One -> 1
  Two -> 2
  Three -> 3
  Four -> 4
  Five -> 5

-- | A width from a count — for a width that arrived as data (a config field, a
-- | column in a table, the number of parts in an alias). `Nothing` for anything
-- | outside 1–5, because silently clamping would mint identities at a width the
-- | caller did not ask for and could not detect.
widthFromInt :: Int -> Maybe Width
widthFromInt = case _ of
  1 -> Just One
  2 -> Just Two
  3 -> Just Three
  4 -> Just Four
  5 -> Just Five
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- The identity
-- ---------------------------------------------------------------------------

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

-- | A content's identity: the picture (one to five coloured icons, in order) and
-- | the `alias` that spells it, `"cow-ambulance"`. The alias is the typeable
-- | form — the one that goes in a text field, a filename, a pattern, a
-- | completion menu — and it round-trips through `rebusFromAnyAlias` without
-- | loss.
-- |
-- | `icons` is an array and not a tuple of named fields because the width is a
-- | property of the identity SPACE, not of the type: one program mints pairs and
-- | another triples, and a renderer should be able to draw either without
-- | knowing which it was handed. Its length is always `widthToInt` of the width
-- | it was minted at.
type Glyph =
  { icons :: Array GlyphIcon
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

-- ---------------------------------------------------------------------------
-- Content → identity
-- ---------------------------------------------------------------------------

-- | The rebus for anything that can say what it canonically is. Two icons, the
-- | width this library shipped with; say otherwise with `rebusOfWidth`.
rebusOf :: forall a. Canonical a => a -> Glyph
rebusOf = rebusOfWidth Two

-- | The rebus for anything canonical, at a width you have chosen for the number
-- | of things you must tell apart.
rebusOfWidth :: forall a. Canonical a => Width -> a -> Glyph
rebusOfWidth w = rebusOfTextWidth w <<< canonical

-- | The rebus for text that is ALREADY canonical — a printed eDSL, a normalised
-- | document, whatever the caller's own format says the content is.
-- |
-- | This is the escape hatch for callers whose canonical form is produced
-- | somewhere else entirely (a pretty-printer, a parser's inverse) and would gain
-- | nothing from a `Canonical` instance. It is the same function `rebusOf` ends
-- | up calling, so the two are interchangeable given the same string.
rebusOfText :: String -> Glyph
rebusOfText = rebusOfTextWidth Two

-- | Canonical text at a chosen width.
-- |
-- | This is also the DURABLE-identity entry point: hand it an immutable key
-- | (`"marginalia:160"`, a UUID, a content hash) rather than anything a human
-- | can edit, and the picture is pinned to the thing for as long as the key
-- | lives. See the README — content identity and durable identity use the same
-- | machinery with opposite intent, and choosing the wrong input is silent.
rebusOfTextWidth :: Width -> String -> Glyph
rebusOfTextWidth w = rebusOfWithWidth w defaultDeck

-- | The rebus for canonical text against a deck of your own.
-- |
-- | Remember what a different deck means: a different identity space. Nothing
-- | here stops two programs using different decks, and nothing will tell them —
-- | they will simply draw different pictures for the same content, which is the
-- | one failure a rebus is supposed to make impossible. Pick a deck once, per
-- | identity space, and treat a change to it as a migration.
rebusOfWith :: Deck -> String -> Glyph
rebusOfWith = rebusOfWithWidth Two

-- | The general form, and the one every other content entry point is defined in
-- | terms of: a width, a deck, and the canonical text.
rebusOfWithWidth :: Width -> Deck -> String -> Glyph
rebusOfWithWidth w d text = glyphFor (map (iconAt d) (indicesFor d w text))

-- ---------------------------------------------------------------------------
-- Alias → identity
-- ---------------------------------------------------------------------------

-- | Recover a rebus from a PAIR alias — for drawing an identity that arrived as
-- | text, from a file, a pattern, or someone's notes.
-- |
-- | It consults no deck, and it doesn't need to: the alias already names the
-- | icons, and colour follows the name. That is why a hand-typed or promoted
-- | alias still renders, and why this is the one function in the library that
-- | cannot disagree with another implementation.
-- |
-- | This one is FIXED at two, which is a compatibility decision and not a design
-- | one. Anything that is not exactly two hyphen-separated parts degenerates to
-- | the whole string drawn twice, and there are persisted aliases — and goldens —
-- | that record exactly that. New code that may meet a wider alias should use
-- | `rebusFromAnyAlias`, which reads the width off the hyphens instead.
rebusFromAlias :: String -> Glyph
rebusFromAlias = rebusFromAliasWidth Two

-- | Recover a rebus from an alias you already know the width of — the case where
-- | the caller stored triples and a two-part string is therefore not one of its
-- | identities but corrupt data.
-- |
-- | The degenerate for a mismatch is the whole alias repeated to the expected
-- | width: it renders *something*, at the right size, and it looks wrong, which
-- | is the useful combination for a value that should not have got this far.
rebusFromAliasWidth :: Width -> String -> Glyph
rebusFromAliasWidth w alias =
  let
    parts = split (Pattern "-") alias
  in
    if length parts == widthToInt w then glyphFor parts
    else glyphFor (replicate (widthToInt w) alias)

-- | Recover a rebus from an alias of ANY width, read off the hyphens — the entry
-- | point for a renderer that is handed identities minted elsewhere and has no
-- | business knowing how wide they were.
-- |
-- | This is the true inverse of `rebusOfTextWidth`: the default deck's icon names
-- | contain no hyphen, so splitting on `-` recovers exactly the names that were
-- | joined. Anything wider than five parts is not an identity this library could
-- | have minted, so it degenerates to a single icon named by the whole string —
-- | one obviously-broken picture rather than a plausible wrong one.
rebusFromAnyAlias :: String -> Glyph
rebusFromAnyAlias alias =
  let
    parts = split (Pattern "-") alias
  in
    case widthFromInt (length parts) of
      Just _ -> glyphFor parts
      Nothing -> glyphFor [ alias ]

-- | The glyph of icons you NAME, in the order you name them: the same colouring
-- | and the same alias as a dealt glyph, with no hash and no deck involved.
-- |
-- | This is how an icon is placed by declaration rather than by chance (see
-- | `Rebus.Choice`), and how two glyphs are joined into one (`Rebus.Parts`). The
-- | names need not be in any deck: an icon withdrawn from the deck because it
-- | means something, or one drawn specially for a subject, is named here.
-- |
-- | `rebusFromAnyAlias (glyphOfIcons names).alias == glyphOfIcons names` holds
-- | when there are one to five names and none contains a hyphen, which is
-- | exactly the condition for an alias to be read back at all. Outside it the
-- | glyph is still drawn and still has an alias; the alias just cannot be turned
-- | back into the picture by this library.
glyphOfIcons :: Array String -> Glyph
glyphOfIcons = glyphFor

-- | The icon names of a glyph, in order, without their colours: what the alias
-- | spells, as an array.
iconNames :: Glyph -> Array String
iconNames glyph = map _.icon glyph.icons

-- ---------------------------------------------------------------------------
-- Seed → identity
-- ---------------------------------------------------------------------------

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
-- | the icons by splitting on `-` exactly as `rebusFromAnyAlias` does.
-- |
-- | Consumers conventionally draw a triple monochrome, leaving colour to mean
-- | "this is content".
sessionAliasOf :: Int -> String
sessionAliasOf = sessionAliasOfWith defaultDeck

-- | A container's identity against a deck of your own. The deck warning on
-- | `rebusOfWith` applies here too.
sessionAliasOfWith :: Deck -> Int -> String
sessionAliasOfWith = seededAliasOfWith Three

-- | A seeded alias at a chosen width. `sessionAliasOf` is this at `Three`.
-- |
-- | A width narrower than the contents' is the thing to avoid here: the triple
-- | earns its third icon by being unmistakably not a pair, and a seeded `Two`
-- | would collide with the content identities as well as reading as one.
seededAliasOf :: Width -> Int -> String
seededAliasOf w = seededAliasOfWith w defaultDeck

-- | A seeded alias, at a width, against a deck of your own.
-- |
-- | It is literally the alias of the rebus of the seed's decimal digits — the
-- | seed IS its own canonical text — and writing it that way is what guarantees
-- | a triple and a pair are drawn from the same well, with the same
-- | de-duplication, rather than by two rules that only look alike.
seededAliasOfWith :: Width -> Deck -> Int -> String
seededAliasOfWith w d seed = (rebusOfWithWidth w d (show seed)).alias

-- ---------------------------------------------------------------------------
-- Internals
-- ---------------------------------------------------------------------------

-- One seed/multiplier pair per icon position, giving weakly independent hashes
-- of one text. The first three are the ones every rebus ever minted was made
-- with and are FROZEN in this order; the last two were appended when the library
-- grew past three, in the same spirit — a prime seed of ascending magnitude
-- (the 709th, 1000th, 10000th, 100000th and 1000000th primes) and the next odd
-- multiplier. Appending is safe precisely because position k always reads slot
-- k: a wider rebus extends a narrower one's prefix rather than displacing it.
hashSeeds :: Array { seed :: Int, mult :: Int }
hashSeeds =
  [ { seed: 5381, mult: 33 }
  , { seed: 7919, mult: 37 }
  , { seed: 104729, mult: 41 }
  , { seed: 1299709, mult: 43 }
  , { seed: 15485863, mult: 47 }
  ]

-- The deck indices for one text at one width, each bumped clear of the ones
-- already chosen.
--
-- A repeated icon reads as a mistake rather than as an identity, and it wastes
-- the memorability of the run — "cow, cow" is not an image. Bumping until clear
-- generalises the two rules this library was extracted with (one bumped once,
-- the other looped); they agree at width two because with a single prior index
-- one bump always suffices, and the goldens hold that claim to account.
indicesFor :: Deck -> Width -> String -> Array Int
indicesFor d w text = go 0 []
  where
  n = deckSize d
  wanted = widthToInt w
  go i acc
    | i >= wanted = acc
    | otherwise = case index hashSeeds i of
        Nothing -> acc
        Just s -> go (i + 1) (acc <> [ avoid acc (hashWith s.seed s.mult text `mod` n) ])
  -- A deck smaller than the width has no distinct run to offer, so give up on
  -- distinctness rather than searching forever for an index that cannot exist.
  avoid used x
    | length used >= n = x
    | elem x used = avoid used ((x + 1) `mod` n)
    | otherwise = x

-- Colour a run of icon names. Each colour is a hash of its own name — never of
-- the content — so the run survives the round trip through its alias.
--
-- De-duplication is PAIRWISE, against the previous icon only, and stays that way
-- at every width. The palette holds eight colours and a run can hold five, so
-- all-distinct is possible but pointless to chase: colour is a memorability
-- accent rather than identity, and all that matters is that two icons standing
-- next to each other are not mistaken for one shape drawn twice.
glyphFor :: Array String -> Glyph
glyphFor names =
  { icons: go 0 (-1) []
  , alias: joinWith "-" names
  }
  where
  go i prev acc = case index names i of
    Nothing -> acc
    Just name ->
      let
        raw = colorIdx name
        c = if raw == prev then (raw + 1) `mod` paletteSize defaultPalette else raw
      in
        go (i + 1) c (acc <> [ { icon: name, color: colorAt c } ])

colorIdx :: String -> Int
colorIdx name = hashWith 2749 31 name `mod` paletteSize defaultPalette

colorAt :: Int -> String
colorAt i = fromMaybe "#5a564b" (index (paletteColors defaultPalette) i)

-- A deck index to its icon name. Out of range falls back to a deck entry rather
-- than to nothing, so a malformed deck degrades to a dull rebus instead of a
-- blank one.
iconAt :: Deck -> Int -> String
iconAt d i = fromMaybe "star" (index (deckIcons d) i)
