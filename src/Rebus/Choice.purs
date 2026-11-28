-- | `Rebus.Choice` — this one is chosen, that one is dealt.
-- |
-- | A hash has no idea what a flame means. Most things want exactly that: an
-- | arbitrary picture that is a name and nothing more. But some things in a
-- | subject DO have a picture that is theirs (heat is the flame, sunlight is the
-- | sun), and for those the caller says so and the hash is not consulted.
-- |
-- | The two halves go together. An icon that is placed by declaration should not
-- | also turn up by chance, so withdraw the declared icons from the deck the
-- | rest are dealt from (`Rebus.Deck.without`; `chosenIcons` collects them).
module Rebus.Choice
  ( Choice(..)
  , rebusOfChoice
  , chooseAmong
  , chosenIcons
  ) where

import Prelude

import Data.Array (concatMap, find, nub)
import Data.Maybe (Maybe(..))
import Rebus (Glyph, Width, glyphOfIcons, rebusOfWithWidth)
import Rebus.Deck (Deck)

-- | What the caller says about ONE thing: deal it, or it is these icons.
-- |
-- | `Chosen` carries icon NAMES and not a finished glyph, and that is the
-- | decision that keeps the alias honest. A glyph's colours are a function of
-- | its icon names and of nothing else, which is why thirteen typed characters
-- | redraw the same picture. A chosen glyph that brought colours of its own
-- | would be a picture its alias could not reproduce, and a chosen alias that
-- | disagreed with its icons would be worse. So a choice names icons; the
-- | palette colours them as it colours every other; the alias spells them.
-- |
-- | The names are free: they need not be in the deck (the point of withdrawing
-- | a loaded icon is to place it here), nor in any deck Rebus ships (an icon
-- | drawn specially for oil or for money is a name like any other, as long as
-- | the renderer can find it). One to five names with no hyphen in them is a
-- | glyph whose alias reads back; `Chosen []` is a glyph of no icons, which is
-- | what was asked for.
-- |
-- | There is no type parameter and no function inside, though the sketch this
-- | grew from had both (`Choice (a -> Rebus)`). A choice is about one thing, so
-- | the function belongs outside it: a policy for a whole subject is an
-- | ordinary `a -> Choice`, which can say `Dealt` for one thing and `Chosen` for
-- | the next, and which `chooseAmong` builds from a table.
data Choice
  = Dealt
  | Chosen (Array String)

derive instance eqChoice :: Eq Choice

-- | The glyph of one thing, given what was said about it: its canonical text
-- | dealt from the deck at the width, or the chosen icons as they stand.
-- |
-- | `rebusOfChoice width deck Dealt` IS `rebusOfWithWidth width deck`. The width
-- | applies to what is dealt; a choice is as wide as the icons it names.
rebusOfChoice :: Width -> Deck -> Choice -> String -> Glyph
rebusOfChoice width deck choice text = case choice of
  Dealt -> rebusOfWithWidth width deck text
  Chosen icons -> glyphOfIcons icons

-- | A policy from a table: the things that have icons of their own, and
-- | everything else dealt. The common case, so that a subject's vocabulary is
-- | one literal:
-- |
-- |     meaning = chooseAmong
-- |       [ { key: "heat", icons: [ "fire" ] }
-- |       , { key: "sunlight", icons: [ "sun" ] }
-- |       ]
-- |
-- |     meaning "heat" == Chosen [ "fire" ]
-- |     meaning "boiler" == Dealt
-- |
-- | The first entry for a key wins.
chooseAmong :: forall key. Eq key => Array { key :: key, icons :: Array String } -> key -> Choice
chooseAmong table key = case find (\entry -> entry.key == key) table of
  Just entry -> Chosen entry.icons
  Nothing -> Dealt

-- | Every icon a policy declares over a set of things, each once: what to hand
-- | to `without` so that none of them can also be dealt.
chosenIcons :: forall thing. (thing -> Choice) -> Array thing -> Array String
chosenIcons policy things = nub (concatMap (iconsOf <<< policy) things)
  where
  iconsOf = case _ of
    Dealt -> []
    Chosen icons -> icons
