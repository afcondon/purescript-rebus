-- | `Rebus.Assign` — glyphs for a known, finite set of keys.
-- |
-- | Dealing by hash treats every key alone, and for a set that is open-ended
-- | (captures, projects) that is the only thing it can do. But the node types
-- | of a diagram, the parties to a contract, the subjects of a workbench are a
-- | SET, known all at once, and a hash over a set says false things by chance:
-- | two keys land on one glyph, or two unrelated keys share a cow and read as
-- | relatives. A reader takes a shared icon for a family.
-- |
-- | So for a known set the glyphs are ASSIGNED: every key is considered with
-- | the others, and no icon is given to two keys while the deck has icons left.
-- |
-- | What is promised, and tested as laws in `Test.Rebus.Assign`:
-- |
-- |   • **A function of the set.** The same keys, deck and width give the same
-- |     glyphs, in whatever order and however many times the keys are listed.
-- |   • **No two keys the same glyph**, and no two the same icons in a
-- |     different order either, while the deck has that many combinations.
-- |   • **No icon in two glyphs** while keys × width fits in the deck. When it
-- |     does not, icons are reused as evenly as distinct glyphs allow: lowest
-- |     use first, so the most-used and least-used icon differ by one (by two
-- |     where a key had to step off the least-used icons because that set was
-- |     already another key's; held over the test sweep, not proved).
-- |   • **A deck narrower than the width** has no run without a repeat to give,
-- |     and every key falls back to what the hash deals it.
-- |   • **It agrees with the hash where the hash was right.** A key alone, the
-- |     first key in `assignOrder`, and every key of a set the hash dealt
-- |     without sharing, get exactly `rebusOfWithWidth`. Assignment is a
-- |     repair of dealing, not a second scheme.
-- |   • **Stability, which is partial and has to be.** See `assign`.
module Rebus.Assign
  ( Named
  , glyphOfKey
  , assign
  , assignMore
  , assignChoosing
  , assignOrder
  , deal
  , dealWidening
  , clashes
  , sharedIcons
  , TwoPart
  , Membership
  , NamedMember
  , assignTwoPart
  , assignThemes
  ) where

import Prelude

import Data.Array (all, any, concat, concatMap, cons, elem, filter, find, findMap, foldl, groupAllBy, head, index, length, mapMaybe, mapWithIndex, nub, nubByEq, snoc, sort, sortBy, take, uncons)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), fromMaybe)
import Rebus (Glyph, Width(..), glyphOfIcons, iconNames, rebusOfWithWidth, widthToInt)
import Rebus.Choice (Choice(..), chosenIcons)
import Rebus.Deck (Deck(..), Theme, allThemes, deckIcons, themeFromName, themeName, without)
import Rebus.Hash (hashWith, multiplyHashes)
import Rebus.Parts (rebusAppend)

-- | A key and the glyph it was given.
-- |
-- | The key is the thing's canonical text, as everywhere in Rebus: an immutable
-- | id for a durable name, the type's own name for a type. Every function here
-- | returns its keys SORTED, each once, so that two results can be compared
-- | with `==` and a result can be stored and diffed.
type Named =
  { key :: String
  , glyph :: Glyph
  }

-- | The glyph a key was given, if it is among them.
glyphOfKey :: String -> Array Named -> Maybe Glyph
glyphOfKey key named = map _.glyph (find (\entry -> entry.key == key) named)

-- ---------------------------------------------------------------------------
-- Assignment
-- ---------------------------------------------------------------------------

-- | A glyph for every key of a set, such that no two keys share an icon while
-- | the deck allows.
-- |
-- | HOW. The keys are taken in `assignOrder`, a fixed order that is a property
-- | of each key and not of the set. Each key in turn takes the icons it
-- | prefers among the least-used icons of the deck. A key's preference begins
-- | with the icons the hash would have dealt it and continues through the rest
-- | of the deck in an order of the key's own.
-- |
-- | STABILITY. Full stability (adding a key never moves another) and "no icon
-- | shared" cannot both hold for a function of the set alone: if no key ever
-- | moved, each key's glyph would depend on that key only, which is a hash, and
-- | a hash shares. This function keeps "no icon shared" and gives the stability
-- | that is left:
-- |
-- | **Adding a key never changes the glyph of any key that comes before it in
-- | `assignOrder`; a key after it changes only if the newcomer, or a key the
-- | newcomer displaced, took one of its icons.** Removing a key is the same
-- | statement read backwards.
-- |
-- | In a deck with room that is few: adding a thirteenth key to twelve pairs
-- | from the default deck moves a little under half a key on average (measured
-- | in the tests), and more as the deck fills. When an assignment has been SHOWN to someone and must not move at
-- | all, store it and grow it with `assignMore`.
-- |
-- | A deck with fewer icons than the width has no run to give, and each key
-- | falls back to what `rebusOfWithWidth` deals it.
assign :: Width -> Deck -> Array String -> Array Named
assign width deck = assignMore width deck []

-- | Grow a stored assignment: every glyph already given is KEPT exactly, and
-- | only the keys that are new are assigned, around the ones that are there.
-- |
-- | This is the other answer to the stability question. Nothing existing ever
-- | moves, and the price is that the result now depends on history: the same
-- | set reached by a different route can wear different glyphs, so the
-- | assignment has to be stored (it is an `Array Named`; store the aliases).
-- | `assignMore width deck [] keys == assign width deck keys`.
-- |
-- | The existing glyphs are taken as they are, whatever made them: they need
-- | not have come from this deck or this width. The first entry for a key wins.
assignMore :: Width -> Deck -> Array Named -> Array String -> Array Named
assignMore width deck existing keys =
  sortBy (comparing _.key) (foldl give start newcomers).named
  where
  kept = nubByEq (\one other -> one.key == other.key) existing
  newcomers = filter (\key -> not (any (\entry -> entry.key == key) kept)) (assignOrder keys)
  icons = nub (deckIcons deck)
  wanted = widthToInt width
  runOf entry = iconNames entry.glyph
  -- Only a run of this width from this deck can be mistaken for one given here.
  rival run = length run == wanted && all (\icon -> elem icon icons) run
  start =
    { named: kept
    , uses: map (\icon -> { icon, count: length (filter (\entry -> elem icon (runOf entry)) kept) }) icons
    , rivals: filter rival (map runOf kept)
    }
  give state key =
    let
      run = runFor width deck state.uses state.rivals key
    in
      { named: snoc state.named { key, glyph: glyphOfIcons run }
      , uses: map (\use -> if elem use.icon run then use { count = use.count + 1 } else use) state.uses
      , rivals: if rival run then snoc state.rivals run else state.rivals
      }

-- | Assignment for a set in which some things have icons of their own.
-- |
-- | A key the policy says is `Chosen` gets exactly its icons. Every icon any of
-- | them was given is withdrawn from the deck, and the rest are assigned from
-- | what remains: so a declared icon appears where it was declared and nowhere
-- | else. Two keys declared the same icons get the same glyph, since that is
-- | what was declared.
assignChoosing :: Width -> Deck -> (String -> Choice) -> Array String -> Array Named
assignChoosing width deck policy keys =
  sortBy (comparing _.key) (mapMaybe declared distinct <> assign width names (filter dealt distinct))
  where
  distinct = nub keys
  names = without (chosenIcons policy distinct) deck
  dealt key = policy key == Dealt
  declared key = case policy key of
    Chosen icons -> Just { key, glyph: glyphOfIcons icons }
    Dealt -> Nothing

-- | The order `assign` takes keys in: by a hash of each key, then by the key.
-- |
-- | The hash is a product of two, because a single one puts sequential ids in
-- | nearly their numeric order and all of them together, and an order with that
-- | much pattern in it makes "which keys can a newcomer disturb" depend on what
-- | the keys happen to be called.
-- |
-- | It is exported because the stability law is stated in it. The order of two
-- | keys never depends on what other keys are in the set, which is the whole
-- | of why a key cannot be disturbed by one that comes after it.
assignOrder :: Array String -> Array String
assignOrder keys = map _.key (sortBy inOrder (map ranked (nub keys)))
  where
  ranked key = { key, rank: multiplyHashes (hashWith 1009 67 key) (hashWith 2003 71 key) }
  inOrder one other = compare one.rank other.rank <> compare one.key other.key

-- The run of icons for one key, given how often each icon of the deck is
-- already in use and which runs are already given.
--
-- Candidates are the deck's icons, least used first and, among equals, in the
-- key's own preference. The run is the first `wanted` of them that is not
-- already somebody's, looked for in three passes, each giving up something:
-- icons no key has as a set; else, when every set is taken, the least-used
-- set that still has an order no key has, in that order; else, when there are
-- more keys than runs, the first run regardless.
runFor :: Width -> Deck -> Array { icon :: String, count :: Int } -> Array (Array String) -> String -> Array String
runFor width deck uses rivals key =
  if length uses < wanted then iconNames (rebusOfWithWidth width deck key)
  else fromMaybe (take wanted candidates) (findMap identity [ asNewSet, asNewRun ])
  where
  wanted = widthToInt width
  runs = arrangements (length uses) wanted
  countOf icon = fromMaybe 0 (map _.count (find (\use -> use.icon == icon) uses))
  candidates = map _.icon
    ( sortBy (\one other -> compare one.count other.count <> compare one.rank other.rank)
        (mapWithIndex (\rank icon -> { icon, rank, count: countOf icon }) (preferenceOrder width deck (map _.icon uses) key))
    )
  takenSets = map sort rivals
  asNewSet
    | length rivals < runs / factorial wanted = search wanted (\run -> not (elem (sort run) takenSets)) candidates []
    | otherwise = Nothing
  asNewRun
    | length rivals < runs =
        findMap (\run -> if elem run rivals then Nothing else Just run) <<< orderings
          =<< search wanted (any (\run -> not (elem run rivals)) <<< orderings) candidates []
    | otherwise = Nothing

-- The first run of `wanted` distinct candidates, in candidate order, that is
-- accepted. Depth first, so the first run tried is the `wanted` best
-- candidates and each later one differs from it as late as it can.
search :: Int -> (Array String -> Boolean) -> Array String -> Array String -> Maybe (Array String)
search wanted accept candidates run
  | length run >= wanted = if accept run then Just run else Nothing
  | otherwise = findMap
      (\icon -> if elem icon run then Nothing else search wanted accept candidates (snoc run icon))
      candidates

-- Every order of a run, the run's own order first.
orderings :: Array String -> Array (Array String)
orderings run = case uncons run of
  Nothing -> [ [] ]
  Just _ -> concatMap (\icon -> map (cons icon) (orderings (filter (_ /= icon) run))) run

-- How many ordered runs of `wanted` distinct icons a deck of `size` holds,
-- counted only as far as "more than a million", which is more keys than this
-- is for and keeps the arithmetic in small integers on every runtime.
arrangements :: Int -> Int -> Int
arrangements size wanted = go 0 1
  where
  go position product
    | position >= wanted = product
    | product > 1000000 = product
    | otherwise = go (position + 1) (product * min 2000 (size - position))

factorial :: Int -> Int
factorial count = if count <= 1 then 1 else count * factorial (count - 1)

-- A key's order of preference over the deck: first the icons the hash deals
-- it at this width, then the rest of the deck in a shuffle seeded by the key.
--
-- Beginning with the dealt icons is what makes an uncontested key's assigned
-- glyph its hashed glyph. Only this width's, and not the hash's fourth and
-- fifth choices as well: the hash's choices for sequential keys ("node 1",
-- "node 2") are neighbours in the deck, so keys that fell back on them would
-- fall onto one another in a chain. The shuffle has to be the key's OWN for
-- the same reason: if every key walked the deck in one order, the keys that
-- lost their first choice would all want the same second choice.
preferenceOrder :: Width -> Deck -> Array String -> String -> Array String
preferenceOrder width deck icons key =
  nub (filter (\icon -> elem icon icons) (iconNames (rebusOfWithWidth width deck key)) <> shuffled)
  where
  drawn = draws key (length icons)
  shuffled = map _.icon
    ( sortBy (\one other -> compare one.draw other.draw <> compare one.position other.position)
        (mapWithIndex (\position icon -> { icon, position, draw: fromMaybe 0 (index drawn position) }) icons)
    )

-- A run of pseudo-random numbers seeded by a text: two linear congruential
-- generators with prime moduli and full period (421 and 1013 are primitive
-- roots of 1000003 and 999983), summed. Small on purpose, like `hashWith`:
-- no product leaves the 32-bit range, so every runtime draws the same numbers.
draws :: String -> Int -> Array Int
draws key count = go 0 { first: hashWith 3571 59 key, second: hashWith 27449 61 key `mod` 999983 } []
  where
  go drawnSoFar state numbers
    | drawnSoFar >= count = numbers
    | otherwise =
        let
          next =
            { first: (state.first * 421 + 17) `mod` 1000003
            , second: (state.second * 1013 + 29) `mod` 999983
            }
        in
          go (drawnSoFar + 1) next (snoc numbers (next.first + next.second))

-- ---------------------------------------------------------------------------
-- Dealing a set, and finding where the hash was wrong
-- ---------------------------------------------------------------------------

-- | Every key dealt by hash, alone: `rebusOfWithWidth` over a set, in the same
-- | shape `assign` returns, so that the two can be compared and the dealt set
-- | inspected with `clashes` and `sharedIcons`.
deal :: Width -> Deck -> Array String -> Array Named
deal width deck keys = map (\key -> { key, glyph: rebusOfWithWidth width deck key }) (sort (nub keys))

-- | The keys that cannot be told apart: each group is two or more keys with
-- | the same icons in the same order. Empty when every glyph is its own.
clashes :: Array Named -> Array (Array String)
clashes named =
  sort
    ( map (sort <<< map _.key <<< NonEmptyArray.toArray)
        (filter (\group -> NonEmptyArray.length group > 1) (groupAllBy (comparing (iconNames <<< _.glyph)) named))
    )

-- | The icons that stand in more than one key's glyph, each with the keys
-- | that hold it: the false families of a dealt set. Empty for an assignment
-- | that fitted its deck.
sharedIcons :: Array Named -> Array { icon :: String, keys :: Array String }
sharedIcons named = filter (\shared -> length shared.keys > 1) (map holders icons)
  where
  icons = sort (nub (concatMap (iconNames <<< _.glyph) named))
  holders icon = { icon, keys: sort (map _.key (filter (\entry -> elem icon (iconNames entry.glyph)) named)) }

-- | Every key dealt by hash at the width, and the ones that clash WIDENED by an
-- | icon until they do not (or until five, the ceiling).
-- |
-- | This keeps what a hash is good for: a key's glyph is still its own, needs
-- | no stored table, and at whatever width it ends is exactly
-- | `rebusOfWithWidth` at that width, so the narrow glyph is a prefix of the
-- | wide one. Adding a key changes only the keys it clashes with, which grow an
-- | icon. What it does not do is stop two keys sharing an icon; that is
-- | `assign`.
-- |
-- | Two keys that agree in all five icons stay clashing, and `clashes` of the
-- | result says so.
dealWidening :: Width -> Deck -> Array String -> Array Named
dealWidening width deck keys = go (map (\key -> { key, width }) (sort (nub keys)))
  where
  dealt entries = map (\entry -> { key: entry.key, glyph: rebusOfWithWidth entry.width deck entry.key }) entries
  go entries =
    let
      named = dealt entries
      clashing = concat (clashes named)
      widened = map (\entry -> if elem entry.key clashing then entry { width = wider entry.width } else entry) entries
    in
      if map _.width widened == map _.width entries then named else go widened
  wider = case _ of
    One -> Two
    Two -> Three
    Three -> Four
    Four -> Five
    Five -> Five

-- ---------------------------------------------------------------------------
-- Two-part names over a set
-- ---------------------------------------------------------------------------

-- | The two sources of a two-part name: how wide the family part is and the
-- | deck it is assigned from, and the same for the member part.
-- |
-- | Two decks, because the clearest two-part name draws its parts from
-- | different places (the family always an animal, the member never one). The
-- | same deck for both is allowed; a family's own icons are withdrawn from its
-- | members' deck either way.
type TwoPart =
  { familyWidth :: Width
  , familyDeck :: Deck
  , memberWidth :: Width
  , memberDeck :: Deck
  }

-- | One thing to be named: the family it belongs to and its own name.
type Membership =
  { family :: String
  , member :: String
  }

type NamedMember =
  { family :: String
  , member :: String
  , glyph :: Glyph
  }

-- | A two-part name for every member: first its family's icons, the same for
-- | every member of the family, then its own.
-- |
-- | The families are assigned among themselves from the family deck, so no two
-- | families share an icon while that deck allows. Within each family the
-- | members are assigned among themselves from the member deck (less that
-- | family's icons), so no two members of a family share a member icon while
-- | it allows. Members of DIFFERENT families may share member icons, and a
-- | member name that occurs in two families will tend to wear the same ones:
-- | the first part is what tells them apart.
-- |
-- | Stability is `assign`'s, twice: a new family can move only families after
-- | it in `assignOrder`, and a new member only members of its own family
-- | after it. A family that keeps its glyph keeps all its members' glyphs.
-- |
-- | Returned sorted by family, then member, each pair once. The alias reads
-- | back while the two widths add to five or fewer (see `rebusAppend`).
assignTwoPart :: TwoPart -> Array Membership -> Array NamedMember
assignTwoPart parts memberships = concatMap membersOf families
  where
  families = assign parts.familyWidth parts.familyDeck (map _.family memberships)
  membersOf family =
    map (\member -> { family: family.key, member: member.key, glyph: rebusAppend family.glyph member.glyph })
      ( assign parts.memberWidth (without (iconNames family.glyph) parts.memberDeck)
          (map _.member (filter (\membership -> membership.family == family.key) memberships))
      )

-- ---------------------------------------------------------------------------
-- Themes for subjects
-- ---------------------------------------------------------------------------

-- | A theme for every subject, so that each subject's pictures are dealt from
-- | a part of the deck of their own (`themeDeck`) and look like one family.
-- |
-- | It is `assign` over the six themes, with everything that implies: no two
-- | subjects share a theme while there are six or fewer, a seventh shares as
-- | evenly as it can, and the stability is `assign`'s. Themes differ in size
-- | (see `Theme`), and this does not look at how many things a subject has to
-- | name; a subject with many should be given a large theme by hand.
assignThemes :: Array String -> Array { key :: String, theme :: Theme }
assignThemes subjects = mapMaybe themed (assign One (Deck (map themeName allThemes)) subjects)
  where
  themed entry = map (\theme -> { key: entry.key, theme }) (themeFromName =<< head (iconNames entry.glyph))
