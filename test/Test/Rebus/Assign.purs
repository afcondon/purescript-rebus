-- | The laws of assignment: what `Rebus.Assign` promises of a set of keys,
-- | checked over a sweep of decks, widths and sets rather than recorded.
-- |
-- | The sweep is every deck here (the default, the default less its loaded
-- | icons, a caller's ten, each theme, and three icons) at every width, over
-- | sets of one to thirty-four keys. That takes in a deck with room to spare, a
-- | deck that is exactly full, a deck that must share, and a deck with more
-- | keys than it has glyphs to give.
module Test.Rebus.Assign
  ( checkAssignLaws
  ) where

import Prelude

import Data.Array (all, any, concatMap, drop, elem, filter, findIndex, foldl, length, nub, range, reverse, sort, take)
import Data.Foldable (for_, maximum, minimum, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import Rebus (Deck, Theme(..), Width(..), allThemes, allWidths, defaultDeck, deckIcons, deckSize, glyphOfIcons, iconNames, rebusFromAnyAlias, rebusOfWithWidth, themeDeck, themeOfIcon, widthToInt)
import Rebus.Assign (Named, assign, assignChoosing, assignMore, assignOrder, assignThemes, assignTwoPart, clashes, deal, dealWidening, glyphOfKey, sharedIcons)
import Rebus.Choice (Choice(..), chooseAmong)
import Test.Rebus.Decks (expect, law, loaded, neutralDeck)
import Test.Rebus.Pinned (pinnedKeys, smallDeck, tinyDeck)

decks :: Array Deck
decks = [ defaultDeck, neutralDeck, smallDeck, tinyDeck ] <> map themeDeck allThemes

-- The names of things, then ids: the first thirty are the type and node names
-- a diagram would have, the rest are the sequential ids the hash likes least.
keys :: Array String
keys = drop 120 pinnedKeys <> take 120 pinnedKeys

sizes :: Array Int
sizes = [ 1, 2, 3, 5, 8, 13, 21, 34 ]

type Case = { deck :: Deck, width :: Width, keys :: Array String }

sweep :: Array Case
sweep = do
  deck <- decks
  width <- allWidths
  size <- sizes
  pure { deck, width, keys: take size keys }

say :: Case -> String
say c = " [deck of " <> show (deckSize c.deck) <> ", width " <> show (widthToInt c.width) <> ", " <> show (length c.keys) <> " keys]"

-- How many ordered runs, and how many sets, of `wanted` icons a deck holds.
runsIn :: Int -> Int -> Int
runsIn size wanted = foldl (\product position -> product * max 0 (size - position)) 1 (range 0 (wanted - 1))

setsIn :: Int -> Int -> Int
setsIn size wanted = runsIn size wanted / foldl (*) 1 (range 1 wanted)

-- How often each icon of the deck is used, over a whole assignment.
usesOf :: Deck -> Array Named -> Array Int
usesOf deck named = map (\icon -> length (filter (elem icon <<< iconNames <<< _.glyph) named)) (deckIcons deck)

spreadOf :: Deck -> Array Named -> Int
spreadOf deck named = fromMaybe 0 (maximum uses) - fromMaybe 0 (minimum uses)
  where
  uses = usesOf deck named

checkAssignLaws :: Effect Unit
checkAssignLaws = do
  checkFunctionOfTheSet
  checkDistinct
  checkNoSharing
  checkEvenSharing
  checkAgreesWithTheHash
  checkStability
  checkAssignMore
  checkAssignChoosing
  checkDealing
  checkTwoPart
  checkThemes

-- Deterministic, and a function of the SET: not of the order the keys came
-- in, nor of how many times each was said.
checkFunctionOfTheSet :: Effect Unit
checkFunctionOfTheSet = do
  for_ sweep \c -> do
    let named = assign c.width c.deck c.keys
    expect ("assign twice is the same assignment" <> say c) (assign c.width c.deck c.keys == named)
    expect ("assign does not depend on the order of the keys" <> say c)
      (assign c.width c.deck (reverse c.keys) == named && assign c.width c.deck (drop 3 c.keys <> take 3 c.keys) == named)
    expect ("assign does not depend on a key being listed twice" <> say c)
      (assign c.width c.deck (c.keys <> take 2 c.keys) == named)
    expect ("assign names every key once, sorted" <> say c) (map _.key named == sort (nub c.keys))
    expect ("an assigned glyph is the glyph of its icons, so its alias reads back as ever" <> say c)
      (all (\entry -> rebusFromAnyAlias entry.glyph.alias == entry.glyph && glyphOfIcons (iconNames entry.glyph) == entry.glyph) named)
    when (deckSize c.deck >= widthToInt c.width) $
      expect ("an assigned glyph has the width asked for, no icon twice, all from the deck" <> say c)
        ( all
            ( \entry ->
                let
                  icons = iconNames entry.glyph
                in
                  length icons == widthToInt c.width && length (nub icons) == length icons && all (\icon -> elem icon (deckIcons c.deck)) icons
            )
            named
        )
  law "assign is a function of the set of keys: deterministic, whatever the order" (length sweep * 6)

-- No two keys the same glyph while the deck has that many runs; no two the
-- same icons in any order while it has that many sets.
checkDistinct :: Effect Unit
checkDistinct = do
  for_ sweep \c -> do
    let named = assign c.width c.deck c.keys
    let size = deckSize c.deck
    let wanted = widthToInt c.width
    when (length c.keys <= runsIn size wanted) $
      expect ("no two keys are assigned the same glyph" <> say c) (clashes named == [])
    when (length c.keys <= setsIn size wanted) $
      expect ("no two keys are assigned the same icons in a different order" <> say c)
        (length (nub (map (sort <<< iconNames <<< _.glyph) named)) == length named)
  law "no two keys get one glyph, nor the same icons reordered, while the deck can tell them apart" (length sweep * 2)

-- The law assignment exists for.
checkNoSharing :: Effect Unit
checkNoSharing = do
  let fitting = filter (\c -> length c.keys * widthToInt c.width <= deckSize c.deck) sweep
  for_ fitting \c ->
    expect ("no icon is in two keys' glyphs while keys × width fits the deck" <> say c)
      (sharedIcons (assign c.width c.deck c.keys) == [])
  -- and that the hash, over the same sets, does share: the law is not vacuous
  let hashShares = length (filter (\c -> sharedIcons (deal c.width c.deck c.keys) /= []) fitting)
  expect "the hash does share icons on sets that assignment keeps apart" (hashShares > length fitting / 4)
  law ("no icon in two glyphs while the deck is large enough (the hash shares in " <> show hashShares <> " of these)") (length fitting)

-- When the deck is too small, sharing is spread: least used first. The most
-- and least used icon differ by one, or by two where a key had to step off
-- the least-used icons because their set was already another key's.
checkEvenSharing :: Effect Unit
checkEvenSharing = do
  let wide = filter (\c -> deckSize c.deck >= widthToInt c.width) sweep
  for_ wide \c -> do
    let named = assign c.width c.deck c.keys
    expect ("the most-used and least-used icon differ by two at most" <> say c) (spreadOf c.deck named <= 2)
    when (length c.keys <= setsIn (deckSize c.deck) (widthToInt c.width) && length c.keys * widthToInt c.width >= deckSize c.deck) $
      expect ("once keys × width fills the deck, every icon is in use" <> say c) (all (_ >= 1) (usesOf c.deck named))
  let exact = length (filter (\c -> spreadOf c.deck (assign c.width c.deck c.keys) <= 1) wide)
  law ("sharing is spread evenly: a spread of two at most (of one or none in " <> show exact <> " of these)") (length wide)

-- Assignment is a repair of dealing. Where the hash was right it is the hash.
checkAgreesWithTheHash :: Effect Unit
checkAgreesWithTheHash = do
  for_ decks \deck ->
    for_ allWidths \width -> do
      for_ (take 40 keys) \key ->
        expect ("a key alone is assigned what the hash deals it: " <> key)
          (assign width deck [ key ] == [ { key, glyph: rebusOfWithWidth width deck key } ])
      for_ sizes \size -> do
        let some = take size keys
        let named = assign width deck some
        when (deckSize deck >= widthToInt width) $
          for_ (take 1 (assignOrder some)) \first ->
            expect ("the first key in assignOrder is assigned what the hash deals it: " <> first)
              (glyphOfKey first named == Just (rebusOfWithWidth width deck first))
        when (sharedIcons (deal width deck some) == []) $
          expect "where the hash shares no icon, assignment is the hash" (named == deal width deck some)
  expect "a deck narrower than the width has no run to give, and falls back to the hash"
    (assign Five tinyDeck (take 8 keys) == deal Five tinyDeck (take 8 keys))
  law "assign agrees with the hash for a key alone, for the first key, and wherever the hash shared nothing" (length decks * 5 * (40 + 2 * length sizes) + 1)

-- THE STABILITY GUARANTEE. Adding a key never changes the glyph of a key that
-- comes before it in `assignOrder`. (Removing one is the same law read
-- backwards: the set without the key is the "before".)
checkStability :: Effect Unit
checkStability = do
  for_ stabilityCases \c -> do
    let before = assign c.width c.deck c.keys
    for_ newcomers \newcomer -> do
      let after = assign c.width c.deck (c.keys <> [ newcomer ])
      let order = assignOrder (c.keys <> [ newcomer ])
      let position key = fromMaybe 0 (findIndex (_ == key) order)
      for_ before \entry ->
        when (position entry.key < position newcomer) $
          expect ("adding " <> newcomer <> " moved " <> entry.key <> ", which comes before it" <> say c)
            (glyphOfKey entry.key after == Just entry.glyph)
  expect "assignOrder of two keys does not depend on what else is in the set"
    (all (\size -> filter (\key -> elem key (take 5 keys)) (assignOrder (take size keys)) == assignOrder (take 5 keys)) [ 5, 8, 13, 21, 34 ])
  expect "assignOrder does not depend on the order it is given" (assignOrder (reverse keys) == assignOrder keys)
  -- How many DO move, measured: twelve pairs from the default deck, and a
  -- thirteenth added. Not a guarantee, but the documentation quotes "a little
  -- under half a key on average", so the run prints the count and the suite
  -- holds it under one.
  let moved = sum (map movedBy newcomers)
  log ("      adding a key to twelve pairs from the default deck moved " <> show moved <> " glyphs in " <> show (length newcomers) <> " additions")
  expect "adding a key to twelve pairs moves fewer than one key on average" (moved < length newcomers)
  law "adding a key never moves a key before it in assignOrder" (length stabilityCases * length newcomers + 3)
  where
  newcomers = take 60 (drop 34 keys)
  stabilityCases = do
    deck <- [ defaultDeck, neutralDeck, smallDeck, themeDeck Animals ]
    width <- [ One, Two, Three ]
    size <- [ 3, 12, 34 ]
    pure { deck, width, keys: take size keys }
  movedBy newcomer =
    let
      twelve = take 12 keys
      before = assign Two defaultDeck twelve
      after = assign Two defaultDeck (twelve <> [ newcomer ])
    in
      length (filter (\entry -> glyphOfKey entry.key after /= Just entry.glyph) before)

-- Growing a stored assignment keeps every glyph that was given.
checkAssignMore :: Effect Unit
checkAssignMore = do
  for_ sweep \c -> do
    let stored = assign c.width c.deck c.keys
    let more = take 9 (drop 40 keys)
    let grown = assignMore c.width c.deck stored more
    expect ("assignMore from nothing is assign" <> say c) (assignMore c.width c.deck [] c.keys == stored)
    expect ("assignMore with no new key changes nothing" <> say c)
      (assignMore c.width c.deck stored [] == stored && assignMore c.width c.deck stored c.keys == stored)
    expect ("assignMore keeps every glyph already given" <> say c)
      (all (\entry -> glyphOfKey entry.key grown == Just entry.glyph) stored)
    expect ("assignMore names the old keys and the new, once each, sorted" <> say c)
      (map _.key grown == sort (nub (c.keys <> more)))
    when (length (nub (c.keys <> more)) <= runsIn (deckSize c.deck) (widthToInt c.width)) $
      expect ("assignMore gives no new key a glyph that is taken" <> say c) (clashes grown == [])
    when (length (nub (c.keys <> more)) * widthToInt c.width <= deckSize c.deck) $
      expect ("assignMore shares no icon while the deck is large enough" <> say c) (sharedIcons grown == [])
  -- It keeps glyphs it did not make, too: a hand-picked one, from outside the deck.
  let byHand = [ { key: "heat", glyph: glyphOfIcons [ "fire" ] }, { key: "party", glyph: glyphOfIcons [ "cat", "dog" ] } ]
  let grown = assignMore Two neutralDeck byHand (take 12 keys)
  expect "assignMore keeps a glyph that was made by hand" (glyphOfKey "heat" grown == Just (glyphOfIcons [ "fire" ]) && glyphOfKey "party" grown == Just (glyphOfIcons [ "cat", "dog" ]))
  expect "assignMore gives no new key an icon that a kept glyph holds" (sharedIcons grown == [])
  law "assignMore keeps every glyph already given, and assigns only the new keys around them" (length sweep * 6 + 2)

checkAssignChoosing :: Effect Unit
checkAssignChoosing = do
  for_ [ One, Two, Three ] \width ->
    for_ sizes \size -> do
      let some = take size keys <> [ "heat", "hot water", "sunlight" ]
      let named = assignChoosing width defaultDeck meaning some
      let declared = [ "fire", "bath", "sun" ]
      expect "a thing with icons of its own is given exactly those"
        (glyphOfKey "heat" named == Just (glyphOfIcons [ "fire" ]) && glyphOfKey "hot water" named == Just (glyphOfIcons [ "fire", "bath" ]))
      expect "a declared icon appears where it was declared and nowhere else"
        (all (\entry -> meaning entry.key /= Dealt || not (any (\icon -> elem icon declared) (iconNames entry.glyph))) named)
      expect "assignChoosing names every key once, sorted" (map _.key named == sort (nub some))
      expect "assignChoosing with nothing chosen is assign"
        (assignChoosing width defaultDeck (const Dealt) some == assign width defaultDeck some)
      expect "assignChoosing does not depend on the order of the keys"
        (assignChoosing width defaultDeck meaning (reverse some) == named)
  law "assignChoosing places declared icons by declaration only" (3 * length sizes * 5)
  where
  meaning = chooseAmong
    [ { key: "heat", icons: [ "fire" ] }
    , { key: "hot water", icons: [ "fire", "bath" ] }
    , { key: "sunlight", icons: [ "sun" ] }
    ]

-- The hash over a set: finding where it clashed, and widening only those.
checkDealing :: Effect Unit
checkDealing = do
  -- Marginalia's ids as the README measured them: twenty pairs clash at width two.
  let ids = map (\number -> "marginalia:" <> show number) (range 1 289)
  let dealt = deal Two defaultDeck ids
  let groups = clashes dealt
  expect "deal is rebusOfWithWidth for every key, sorted"
    (dealt == map (\key -> { key, glyph: rebusOfWithWidth Two defaultDeck key }) (sort ids))
  expect "the 289 sequential ids clash in twenty groups at width two (the README's own table), and clashes finds them"
    (length groups == 20)
  expect "every group clashes: its keys really do have one glyph"
    (all (\group -> length (nub (map (\key -> glyphOfKey key dealt) group)) == 1 && length group > 1) groups)
  expect "every clash is in a group: the keys outside them all differ"
    ( let
        apart = filter (\entry -> not (elem entry.key (concatMap identity groups))) dealt
      in
        length (nub (map (_.glyph.alias) apart)) == length apart
    )
  for_ sweep \c -> do
    let widened = dealWidening c.width c.deck c.keys
    let plain = deal c.width c.deck c.keys
    let clashing = concatMap identity (clashes plain)
    expect ("dealWidening names every key once, sorted" <> say c) (map _.key widened == sort (nub c.keys))
    expect ("dealWidening does not depend on the order of the keys" <> say c) (dealWidening c.width c.deck (reverse c.keys) == widened)
    expect ("a key that clashed with nothing keeps its dealt glyph" <> say c)
      (all (\entry -> elem entry.key clashing || glyphOfKey entry.key widened == Just entry.glyph) plain)
    when (deckSize c.deck >= 5) do
      expect ("a widened glyph is still the hash's own, at the width it reached" <> say c)
        ( all
            ( \entry -> any (\width -> width >= c.width && rebusOfWithWidth width c.deck entry.key == entry.glyph) allWidths
            )
            widened
        )
      expect ("after widening, the only clashes left are keys alike in all five icons" <> say c)
        (all (\group -> all (\key -> map (length <<< _.icons) (glyphOfKey key widened) == Just 5) group) (clashes widened))
  let widened = dealWidening Two defaultDeck ids
  expect "widening settles the 289 ids: none clash" (clashes widened == [])
  expect "widening touches only the ids that clashed"
    (length (filter (\entry -> length entry.glyph.icons > 2) widened) == length (concatMap identity groups))
  log ("      of 289 sequential ids dealt as pairs, " <> show (length (concatMap identity groups)) <> " clash and are widened to three icons")
  law "clashes finds exactly the keys the hash cannot tell apart, and dealWidening widens only those" (length sweep * 5 + 6)

checkTwoPart :: Effect Unit
checkTwoPart = do
  for_ shapes \parts -> do
    let named = assignTwoPart parts memberships
    let familyWidth = widthToInt parts.familyWidth
    let familyOf entry = take familyWidth (iconNames entry.glyph)
    let memberOf entry = drop familyWidth (iconNames entry.glyph)
    let families = nub (map _.family memberships)
    let inFamily family = filter (\entry -> entry.family == family) named
    expect "every member is named once, sorted by family then member"
      (map (\entry -> { family: entry.family, member: entry.member }) named == sort (nub memberships))
    expect "assignTwoPart does not depend on the order of the members"
      (assignTwoPart parts (reverse memberships <> take 3 memberships) == named)
    expect "the members of a family all begin with the family's icons"
      (all (\family -> length (nub (map familyOf (inFamily family))) == 1) families)
    expect "the family part is the family's assignment among the families"
      (all (\entry -> Just (familyOf entry) == map iconNames (glyphOfKey entry.family (assign parts.familyWidth parts.familyDeck families))) named)
    expect "no two families share an icon"
      (length (nub (concatMap (\family -> concatMap familyOf (take 1 (inFamily family))) families)) == length families * familyWidth)
    expect "no two members of a family share a member icon"
      (all (\family -> length (nub (concatMap memberOf (inFamily family))) == length (inFamily family) * widthToInt parts.memberWidth) families)
    expect "no icon stands twice in one name" (all (\entry -> length (nub (iconNames entry.glyph)) == length (iconNames entry.glyph)) named)
    expect "no two things have the same name" (length (nub (map _.glyph.alias named)) == length named)
    when (familyWidth + widthToInt parts.memberWidth <= 5) $
      expect "a two-part name of five icons or fewer reads back from its alias"
        (all (\entry -> rebusFromAnyAlias entry.glyph.alias == entry.glyph) named)
    -- a new member disturbs no other family, and in its own only as assign allows
    let grown = assignTwoPart parts (memberships <> [ { family: "party", member: "a new reinsurer" } ])
    expect "a new member moves nothing in any other family"
      (filter (\entry -> entry.family /= "party") grown == filter (\entry -> entry.family /= "party") named)
  law "a two-part assignment: one family part per family, members told apart within it" (length shapes * 10)
  where
  shapes =
    [ { familyWidth: One, familyDeck: themeDeck Animals, memberWidth: One, memberDeck: neutralDeck }
    , { familyWidth: One, familyDeck: neutralDeck, memberWidth: Two, memberDeck: neutralDeck }
    , { familyWidth: Two, familyDeck: defaultDeck, memberWidth: Two, memberDeck: defaultDeck }
    , { familyWidth: Two, familyDeck: neutralDeck, memberWidth: Three, memberDeck: neutralDeck }
    ]
  memberships =
    map (\name -> { family: "deductible", member: name }) [ "property", "marine", "aviation", "casualty" ]
      <> map (\name -> { family: "party", member: name }) [ "cedent", "broker", "lead reinsurer", "follower", "retrocessionaire" ]
      <> map (\name -> { family: "layer", member: name }) [ "first", "second", "third" ]
      -- a member name that occurs in two families
      <> [ { family: "programme", member: "property" }, { family: "treaty", member: "first" } ]

-- A theme per subject, so that two subjects' pictures are two families.
checkThemes :: Effect Unit
checkThemes = do
  let subjects = [ "build", "reinsurance", "energy", "loan", "music", "garden" ]
  let themed = assignThemes subjects
  expect "every subject is given a theme, sorted" (map _.key themed == sort subjects)
  expect "six subjects or fewer are given different themes" (length (nub (map _.theme themed)) == length subjects)
  expect "assignThemes does not depend on the order of the subjects" (assignThemes (reverse subjects) == themed)
  let seven = assignThemes (subjects <> [ "a seventh" ])
  expect "a seventh subject shares a theme, and only one theme is shared"
    (length (nub (map _.theme seven)) == 6 && length seven == 7)
  -- the point of it: assign two subjects' types from their own themes and no icon is common
  for_ (pairsOf themed) \pair -> do
    let one = assign Two (themeDeck pair.one.theme) (take 5 keys)
    let other = assign Two (themeDeck pair.other.theme) (take 5 keys)
    expect ("two subjects dealt from their own themes share no icon: " <> pair.one.key <> ", " <> pair.other.key)
      (not (any (\icon -> elem icon (concatMap (iconNames <<< _.glyph) other)) (concatMap (iconNames <<< _.glyph) one)))
    expect ("a subject's icons are all of its theme: " <> pair.one.key)
      (all (\icon -> themeOfIcon icon == Just pair.one.theme) (concatMap (iconNames <<< _.glyph) one))
  expect "the loaded icons can be withdrawn from a themed deck like any other"
    (not (any (\icon -> elem icon loaded) (concatMap (iconNames <<< _.glyph) (assign One neutralDeck (take 30 keys)))))
  law "subjects are given themes of their own, and themed subjects share no icon" (5 + 2 * length (pairsOf themed))
  where
  pairsOf entries = do
    one <- entries
    other <- entries
    if one.key < other.key then pure { one, other } else []
