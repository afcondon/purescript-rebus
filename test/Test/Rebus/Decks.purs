-- | The laws of restricted and themed decks, of choices, and of two-part
-- | names.
-- |
-- | These are relationships, not recorded values, in the manner of
-- | `Test.Rebus.Wide`: what must stay true of `without`, `Theme`, `Choice` and
-- | `memberOf` whatever the deck holds. That none of it moved an existing glyph
-- | is not checked here; it is what the three golden corpora are for.
module Test.Rebus.Decks
  ( checkDeckLaws
  , loaded
  , neutralDeck
  , law
  , expect
  ) where

import Prelude

import Data.Array (all, concatMap, drop, elem, filter, length, nub, sort, take)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.Common (joinWith)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Rebus (Deck, Theme(..), Width(..), allThemes, allWidths, defaultDeck, deckIcons, deckSize, glyphOfIcons, iconNames, only, rebusFromAnyAlias, rebusOfWithWidth, themeDeck, themeFromName, themeIcons, themeName, themeOfIcon, themesDeck, widthToInt, without)
import Rebus.Choice (Choice(..), chooseAmong, chosenIcons, rebusOfChoice)
import Rebus.Parts (memberOf, rebusAppend)
import Test.Rebus.Pinned (pinnedKeys, smallDeck)

-- | A law holds or the suite stops, saying which and where.
expect :: String -> Boolean -> Effect Unit
expect label holds = unless holds (throw ("LAW BROKEN: " <> label))

-- | One line per law in the test output, so that a run says what it checked.
law :: String -> Int -> Effect Unit
law name cases = log ("law: " <> name <> " (" <> show cases <> " cases)")

-- | The icons the flow-diagram mock found it had to withdraw: each says
-- | something about heat, weather, growth, machinery or danger whether or not
-- | anyone meant it. Here as test data; the library ships no such list.
loaded :: Array String
loaded =
  [ "fire", "snowflake", "sun", "moon", "bolt", "plug", "cloud", "bath", "leaf", "tree", "seedling"
  , "mountain", "gear", "tornado", "meteor", "skull", "bomb", "ghost", "ambulance", "heart", "brain", "atom"
  ]

neutralDeck :: Deck
neutralDeck = without loaded defaultDeck

decks :: Array Deck
decks = [ defaultDeck, neutralDeck, smallDeck ] <> map themeDeck allThemes

checkDeckLaws :: Effect Unit
checkDeckLaws = do
  checkWithoutAndOnly
  checkThemes
  checkRestrictedDealing
  checkChoice
  checkAliasLimits
  checkParts

checkWithoutAndOnly :: Effect Unit
checkWithoutAndOnly = do
  for_ decks \deck -> do
    let icons = deckIcons deck
    let some = take 3 (drop 2 icons) <> [ "not-in-any-deck" ]
    expect "without [] is the deck" (without [] deck == deck)
    expect "only of all a deck's icons is the deck" (only icons deck == deck)
    expect "without removes exactly the named icons and keeps the order of the rest"
      (deckIcons (without some deck) == filter (\icon -> not (elem icon some)) icons)
    expect "only keeps exactly the named icons, in the deck's order"
      (deckIcons (only some deck) == filter (\icon -> elem icon some) icons)
    expect "only and without split a deck between them"
      (deckSize (only some deck) + deckSize (without some deck) == deckSize deck)
    expect "naming icons in another order is the same deck"
      (only (sort some) deck == only some deck && without (sort some) deck == without some deck)
  expect "the neutral deck is the default deck less the loaded icons"
    (deckSize neutralDeck == 64 - length loaded)
  law "without and only remove and keep exactly what is named, in deck order" (length decks * 6 + 1)

checkThemes :: Effect Unit
checkThemes = do
  let everyIcon = concatMap themeIcons allThemes
  expect "every icon of the default deck is in a theme, and nothing else is"
    (sort everyIcon == sort (deckIcons defaultDeck))
  expect "no icon is in two themes" (length (nub everyIcon) == length everyIcon)
  expect "all the themes together are the default deck, in its order" (themesDeck allThemes == defaultDeck)
  expect "themesDeck does not care what order the themes are named in"
    (themesDeck [ Music, Animals ] == themesDeck [ Animals, Music ])
  for_ allThemes \theme -> do
    expect ("a theme's deck is its icons in the default deck's order: " <> themeName theme)
      (themeDeck theme == only (themeIcons theme) defaultDeck)
    expect ("a theme's name reads back: " <> themeName theme) (themeFromName (themeName theme) == Just theme)
    expect ("every icon of a theme knows its theme: " <> themeName theme)
      (all (\icon -> themeOfIcon icon == Just theme) (themeIcons theme))
  expect "an icon that is in no deck is in no theme" (themeOfIcon "oil" == Nothing)
  expect "a name that is no theme reads back as nothing" (themeFromName "weather" == Nothing)
  law "the six themes partition the default deck" (6 + 3 * length allThemes)

-- Dealing from a restricted deck can only ever show what is left in it: the
-- whole point of withdrawing a flame is that no hash can put it back.
checkRestrictedDealing :: Effect Unit
checkRestrictedDealing = do
  for_ allWidths \width ->
    for_ pinnedKeys \key -> do
      expect ("a withdrawn icon is never dealt: " <> key)
        (all (\icon -> not (elem icon loaded)) (iconNames (rebusOfWithWidth width neutralDeck key)))
      for_ allThemes \theme ->
        when (deckSize (themeDeck theme) >= widthToInt width) $
          expect ("a themed deck deals only its own theme: " <> key)
            (all (\icon -> themeOfIcon icon == Just theme) (iconNames (rebusOfWithWidth width (themeDeck theme) key)))
  law "a restricted or themed deck deals only the icons it holds" (5 * length pinnedKeys * 7)

checkChoice :: Effect Unit
checkChoice = do
  for_ allWidths \width ->
    for_ pinnedKeys \key -> do
      let dealt = rebusOfWithWidth width neutralDeck key
      expect ("a thing that is Dealt is dealt as it always was: " <> key)
        (rebusOfChoice width neutralDeck Dealt key == dealt)
      expect ("naming a dealt glyph's icons is that glyph, colours and alias: " <> key)
        (glyphOfIcons (iconNames dealt) == dealt)
      expect ("a chosen glyph does not depend on the text, the deck or the width: " <> key)
        (rebusOfChoice width neutralDeck (Chosen [ "fire", "bath" ]) key == glyphOfIcons [ "fire", "bath" ])
  for_ chosenRuns \icons -> do
    let glyph = glyphOfIcons icons
    expect "a chosen glyph is the icons that were named, in order" (iconNames glyph == icons)
    expect "a chosen glyph's alias spells its icons" (glyph.alias == joinWith "-" icons)
    expect "a chosen glyph of one to five icons reads back from its alias" (rebusFromAnyAlias glyph.alias == glyph)
  expect "chooseAmong finds what was declared" (meaning "heat" == Chosen [ "fire" ])
  expect "chooseAmong deals what was not" (meaning "boiler" == Dealt)
  expect "chooseAmong takes the first entry for a key" (meaning "sunlight" == Chosen [ "sun" ])
  expect "chosenIcons collects every declared icon once"
    (chosenIcons meaning [ "heat", "boiler", "hot water", "sunlight", "heat" ] == [ "fire", "bath", "sun" ])
  law "a choice is dealt or is exactly its icons, and its alias reads back" (5 * length pinnedKeys * 3 + length chosenRuns * 3 + 4)
  where
  -- Chosen icons need not be in the deck they were withdrawn from, or in any.
  chosenRuns = [ [ "fire" ], [ "sun", "bath" ], [ "oil", "money", "coal" ], [ "cow", "cow", "cow", "cow" ], [ "a", "b", "c", "d", "e" ] ]
  meaning = chooseAmong
    [ { key: "heat", icons: [ "fire" ] }
    , { key: "hot water", icons: [ "fire", "bath" ] }
    , { key: "sunlight", icons: [ "sun" ] }
    , { key: "sunlight", icons: [ "moon" ] }
    ]

-- Where an alias does NOT read back. These are limits, stated in the
-- documentation; they are pinned here so that they stay the stated ones.
checkAliasLimits :: Effect Unit
checkAliasLimits = do
  expect "a glyph of no icons has the empty alias, which reads back as one nameless icon, not as none"
    ((glyphOfIcons []).alias == "" && rebusFromAnyAlias "" /= glyphOfIcons [])
  expect "an icon name with a hyphen in it reads back as two icons"
    (length (rebusFromAnyAlias (glyphOfIcons [ "hot-water" ]).alias).icons == 2)
  expect "six icons are past the width an alias is read at"
    (rebusFromAnyAlias (glyphOfIcons [ "a", "b", "c", "d", "e", "f" ]).alias /= glyphOfIcons [ "a", "b", "c", "d", "e", "f" ])
  law "the three ways an alias does not read back: no icons, a hyphen in a name, more than five" 3

checkParts :: Effect Unit
checkParts = do
  for_ familyGlyphs \family ->
    for_ allWidths \width ->
      for_ (take 40 pinnedKeys) \key -> do
        let whole = memberOf width neutralDeck family key
        let familyIcons = iconNames family
        let total = length familyIcons + widthToInt width
        expect ("a member's name begins with its family: " <> key)
          (take (length familyIcons) (iconNames whole) == familyIcons)
        expect ("a member's own part has the width asked for: " <> key) (length (iconNames whole) == total)
        expect ("no icon stands twice in a two-part name: " <> key) (length (nub (iconNames whole)) == total)
        expect ("the member part is the text dealt from the deck without the family: " <> key)
          (whole == rebusAppend family (rebusOfWithWidth width (without familyIcons neutralDeck) key))
        expect ("a two-part alias is the two aliases joined: " <> key)
          (whole.alias == family.alias <> "-" <> (rebusOfWithWidth width (without familyIcons neutralDeck) key).alias)
        expect ("a two-part name is the glyph of its icons, so colour follows the name as ever: " <> key)
          (whole == glyphOfIcons (iconNames whole))
        when (total <= 5) $
          expect ("a two-part name of five icons or fewer reads back from its alias: " <> key)
            (rebusFromAnyAlias whole.alias == whole)
  let long = rebusAppend (glyphOfIcons [ "cat", "dog", "cow" ]) (glyphOfIcons [ "key", "lock", "gem" ])
  expect "a two-part name of six icons is drawn and spelt in full" (length long.icons == 6 && long.alias == "cat-dog-cow-key-lock-gem")
  expect "a two-part name of six icons does not read back from its alias" (rebusFromAnyAlias long.alias /= long)
  law "a two-part name is its family then its member, with no icon twice" (length familyGlyphs * 5 * 40 * 7 + 2)
  where
  -- a family that was dealt, one that was declared, and one from outside any deck
  familyGlyphs =
    [ rebusOfWithWidth One neutralDeck "reinsurance:deductible"
    , rebusOfWithWidth Two neutralDeck "build:package"
    , glyphOfIcons [ "fire" ]
    , glyphOfIcons [ "oil" ]
    ]
