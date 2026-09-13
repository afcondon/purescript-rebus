# Rebus

**Identity without a name.**

A rebus is a deterministic map from content to a memorable pictographic
identity: an ordered pair of coloured icons — *red cow, blue star* — together
with a typeable hyphenated alias, `cow-ambulance`.

```purescript
rebusOf (Chords [[42,61,66,70,78],[46,58,65,72,74,79]])
  == { first:  { icon: "bug", color: "hsl(188, 62%, 32%)" }
     , second: { icon: "dog", color: "hsl(214, 62%, 44%)" }
     , alias:  "bug-dog"
     }
```

## What it is for

A thing worth keeping usually arrives mid-flow, when stopping to invent a name
is exactly the wrong demand. But a pile of anonymous captures is unusable,
because nothing in it can be recognised, referred to, or typed. Rebus dissolves
that tension: every capture gets an identity derived from its own content,
immediately and for free, and naming becomes a later, optional promotion rather
than a toll on the way in.

Two halves, answering different questions:

- **content → icon shapes.** Two weakly-independent hashes of the canonical text
  pick an ordered pair from the deck. Identical content lands on the identical
  pair, which gives deduplication for nothing; a real edit avalanches to a
  visibly different pair. Pairs rather than singles because 64 icons give ~4000
  ordered pairs, and because an absurd juxtaposition (`cow-ambulance`,
  `star-bomb`) is far more memorable than any lone icon.
- **icon name → colour.** Each icon's colour is a hash of its *own* name, so
  `cow` is always red and `star` always blue. This is what makes the alias
  lossless: a rebus reconstructed from the typed characters of `"cow-ambulance"`
  renders identically to one computed live from the content.

## The canonical-text contract

Rebus hashes a **string**, and that is a constraint, not an implementation
detail.

The point of a rebus is that two independent programs, with no shared code path,
agree on the identity of the same content — the sequencer that captured a chord
progression and the sampler that later recalls it must draw the same pair of
icons, or the identity is worthless. That agreement is only *checkable* if the
thing being hashed is a readable string someone can print from either side and
compare by eye. A `class Hashable a where hash :: a -> Int` would let the two
disagree invisibly.

So the entry point is a class that produces text:

```purescript
class Canonical a where
  canonical :: a -> String

rebusOf     :: forall a. Canonical a => a -> Glyph
rebusOfText :: String -> Glyph   -- for callers already holding canonical text
```

An instance is a promise about a serialisation. The one shipped instance,
`Chords`, is fixed by the behaviour of its existing consumers:

```purescript
canonical (Chords chords) = joinWith " " (map (joinWith "," <<< map show) chords)
```

That string is the wire format. Sorting the notes, padding them, or changing the
separators would re-identify every rebus ever minted from a progression.

There is deliberately no `Canonical String` instance: claiming that any string
is already canonical is exactly the mistake the class exists to prevent. A
caller who genuinely holds canonical text says so by calling `rebusOfText`.

## The deck is a versioning decision

The icon deck is a value — `defaultDeck`, with `rebusOfWith :: Deck -> String ->
Glyph` for a deck of your own — but a different deck is **a different identity
space**, not a preference.

An index into the deck is what a content hash actually produces. Reordering an
entry, removing one, or inserting in the middle silently re-identifies every
rebus ever minted: the alias someone wrote down stops matching the picture they
remember. `defaultDeck` is therefore fixed and append-only — and even appending
changes identities, because the hash is reduced modulo the deck size.

Two programs that must agree have to agree on the deck first, and a program that
changes its deck has performed a data migration whether or not it migrated
anything.

The **palette** is not like this. A rebus is identified by its icon pair, which
is what the alias records; colour is a memorability accent laid on top.
Recolouring is a visual change, not a migration — which is why `rebusOfWith`
takes a deck and no palette.

## Pairs and triples

`rebusOf` yields a **pair**; `sessionAliasOf` yields a **triple**
(`"cat-rocket-anchor"`). The difference is load-bearing:

- A container is not its contents. A triple never reads as one of the pairs
  inside it — a session is not a take, a folder is not a file — and the eye
  should know that before it reads the words.
- A container has no content to hash, so the triple is **seeded**, not derived.
  It should not dedup with another container that happens to be empty in the
  same way, and it should not change identity as things are put into it. Mint
  the seed once, persist the alias, recover the icons by splitting on `-`.

Consumers conventionally draw a triple monochrome, leaving colour to mean "this
is content".

## Renderer-free

Rebus draws nothing. It yields an icon **name** and a colour **string**, and
mapping those onto FontAwesome classes, SVG symbols, ANSI escapes or a plotter
is the consumer's business. There is no Halogen here, no CSS, no icon font — the
default deck's names happen to be FontAwesome free-solid names, so the common
case needs no lookup table, but nothing in the library knows that.

Dependencies are `prelude`, `arrays`, `strings`, `maybe`. Nothing else.

## API

```purescript
-- Rebus
type GlyphIcon = { icon :: String, color :: String }
type Glyph     = { first :: GlyphIcon, second :: GlyphIcon, alias :: String }
type ChipView  = { glyph :: Glyph, diverged :: Boolean }

rebusOf            :: forall a. Canonical a => a -> Glyph
rebusOfText        :: String -> Glyph
rebusOfWith        :: Deck -> String -> Glyph
rebusFromAlias     :: String -> Glyph
sessionAliasOf     :: Int -> String
sessionAliasOfWith :: Deck -> Int -> String

-- Rebus.Canonical
class Canonical a where canonical :: a -> String
newtype Chords = Chords (Array (Array Int))

-- Rebus.Deck
newtype Deck    = Deck (Array String)
newtype Palette = Palette (Array String)
defaultDeck    :: Deck
defaultPalette :: Palette
deckIcons      :: Deck -> Array String
deckSize       :: Deck -> Int
paletteColors  :: Palette -> Array String
paletteSize    :: Palette -> Int
```

`import Rebus` brings all three modules in.

## Tests

```
spago test
```

The suite is one golden test over a frozen corpus of 63 cases. Its expectations
are the exact outputs of `Triggerfish.Glyph`, the implementation this library was
extracted from, captured before a line of it was moved.

A rebus is a persisted identity: somewhere there is a saved capture whose alias
was minted by that code. So a mismatch is never a stale test — if the goldens and
the code disagree, **the code is wrong**. Fix the code; do not re-record the
goldens.

## Origin

Extracted from `Triggerfish.Glyph` (2026-09-13), where it was minting identities
for captured sequencer states. It is general because the second consumer
(Quadrat, naming sample sets) needed the same map and had to agree with the
first.
