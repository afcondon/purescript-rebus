-- | `Test.Rebus.Golden` — the frozen evidence.
-- |
-- | Each line is one case from `Test.Rebus.Cases`, rendered by `Test.Main`'s
-- | `renderGlyph`, and these are the EXACT outputs of the implementation this
-- | library was extracted from (Triggerfish's `Triggerfish.Glyph`, at commit
-- | 363e7ab, captured before a line of it was moved).
-- |
-- | A rebus is a persisted identity: somewhere there is a saved capture whose
-- | alias was minted by that code, and a chord progression someone recognises by
-- | its picture. So a mismatch here is never a stale test. If this file and the
-- | code disagree, the CODE is wrong — fix the code, do not re-record the
-- | goldens.
module Test.Rebus.Golden (golden) where

golden :: Array String
golden =
  [ "text 0 | bolt | hsl(142, 55%, 32%) | umbrella | hsl(322, 52%, 46%) | bolt-umbrella"
  , "text 1 | bug | hsl(188, 62%, 32%) | dog | hsl(214, 62%, 44%) | bug-dog"
  , "text 2 | bell | hsl(28, 72%, 42%) | dove | hsl(0, 62%, 44%) | bell-dove"
  , "text 3 | tractor | hsl(214, 62%, 44%) | spa | hsl(28, 72%, 42%) | tractor-spa"
  , "text 4 | map | hsl(28, 72%, 42%) | tree | hsl(45, 80%, 36%) | map-tree"
  , "text 5 | anchor | hsl(142, 55%, 32%) | key | hsl(188, 62%, 32%) | anchor-key"
  , "text 6 | skull | hsl(45, 80%, 36%) | seedling | hsl(262, 44%, 50%) | skull-seedling"
  , "text 7 | fire | hsl(188, 62%, 32%) | guitar | hsl(322, 52%, 46%) | fire-guitar"
  , "text 8 | bell | hsl(28, 72%, 42%) | flask | hsl(188, 62%, 32%) | bell-flask"
  , "text 9 | hammer | hsl(214, 62%, 44%) | cloud | hsl(188, 62%, 32%) | hammer-cloud"
  , "text 10 | lock | hsl(262, 44%, 50%) | book | hsl(322, 52%, 46%) | lock-book"
  , "text 11 | music | hsl(28, 72%, 42%) | bolt | hsl(142, 55%, 32%) | music-bolt"
  , "text 12 | guitar | hsl(322, 52%, 46%) | cow | hsl(142, 55%, 32%) | guitar-cow"
  , "text 13 | eye | hsl(28, 72%, 42%) | hammer | hsl(214, 62%, 44%) | eye-hammer"
  , "text 14 | book | hsl(322, 52%, 46%) | leaf | hsl(28, 72%, 42%) | book-leaf"
  , "text 15 | key | hsl(188, 62%, 32%) | fish | hsl(262, 44%, 50%) | key-fish"
  , "text 16 | guitar | hsl(322, 52%, 46%) | bug | hsl(188, 62%, 32%) | guitar-bug"
  , "text 17 | drum | hsl(188, 62%, 32%) | spa | hsl(28, 72%, 42%) | drum-spa"
  , "text 18 | bug | hsl(188, 62%, 32%) | crown | hsl(262, 44%, 50%) | bug-crown"
  , "text 19 | brain | hsl(0, 62%, 44%) | spider | hsl(28, 72%, 42%) | brain-spider"
  , "text 20 | dog | hsl(188, 62%, 32%) | crow | hsl(214, 62%, 44%) | dog-crow"
  , "text 21 | hammer | hsl(214, 62%, 44%) | music | hsl(28, 72%, 42%) | hammer-music"
  , "text 22 | ghost | hsl(214, 62%, 44%) | gear | hsl(262, 44%, 50%) | ghost-gear"
  , "text 23 | skull | hsl(45, 80%, 36%) | bell | hsl(28, 72%, 42%) | skull-bell"
  , "text 24 | bath | hsl(28, 72%, 42%) | bus | hsl(0, 62%, 44%) | bath-bus"
  , "text 25 | bomb | hsl(0, 62%, 44%) | sun | hsl(28, 72%, 42%) | bomb-sun"
  , "text 26 | plane | hsl(322, 52%, 46%) | crown | hsl(262, 44%, 50%) | plane-crown"
  , "text 27 | guitar | hsl(322, 52%, 46%) | bug | hsl(188, 62%, 32%) | guitar-bug"
  , "text 28 | dice | hsl(214, 62%, 44%) | bolt | hsl(142, 55%, 32%) | dice-bolt"
  , "text 29 | ambulance | hsl(142, 55%, 32%) | bug | hsl(188, 62%, 32%) | ambulance-bug"
  , "text 30 | lock | hsl(262, 44%, 50%) | dog | hsl(188, 62%, 32%) | lock-dog"
  , "text 31 | car | hsl(188, 62%, 32%) | gem | hsl(322, 52%, 46%) | car-gem"
  , "text 32 | lock | hsl(262, 44%, 50%) | car | hsl(188, 62%, 32%) | lock-car"
  , "text 33 | leaf | hsl(28, 72%, 42%) | bus | hsl(0, 62%, 44%) | leaf-bus"
  , "text 34 | dog | hsl(188, 62%, 32%) | sun | hsl(28, 72%, 42%) | dog-sun"
  , "alias 0 | cow | hsl(142, 55%, 32%) | ambulance | hsl(188, 62%, 32%) | cow-ambulance"
  , "alias 1 | star | hsl(214, 62%, 44%) | bomb | hsl(0, 62%, 44%) | star-bomb"
  , "alias 2 | moon | hsl(188, 62%, 32%) | moon | hsl(214, 62%, 44%) | moon-moon"
  , "alias 3 | star | hsl(214, 62%, 44%) | star | hsl(262, 44%, 50%) | star-star"
  , "alias 4 |  | hsl(214, 62%, 44%) |  | hsl(262, 44%, 50%) | -"
  , "alias 5 | a-b-c | hsl(322, 52%, 46%) | a-b-c | hsl(0, 62%, 44%) | a-b-c-a-b-c"
  , "alias 6 | cat-rocket-anchor | hsl(214, 62%, 44%) | cat-rocket-anchor | hsl(262, 44%, 50%) | cat-rocket-anchor-cat-rocket-anchor"
  , "alias 7 |  | hsl(214, 62%, 44%) |  | hsl(262, 44%, 50%) | -"
  , "alias 8 | x | hsl(142, 55%, 32%) | y | hsl(188, 62%, 32%) | x-y"
  , "alias 9 | bomb | hsl(0, 62%, 44%) | star | hsl(214, 62%, 44%) | bomb-star"
  , "alias 10 | gear | hsl(214, 62%, 44%) | plug | hsl(28, 72%, 42%) | gear-plug"
  , "alias 11 | fish | hsl(262, 44%, 50%) | fish | hsl(322, 52%, 46%) | fish-fish"
  , "alias 12 | hippo | hsl(28, 72%, 42%) | dragon | hsl(142, 55%, 32%) | hippo-dragon"
  , "alias 13 | 日本 | hsl(142, 55%, 32%) | 語 | hsl(28, 72%, 42%) | 日本-語"
  , "seed 0 | ghost-gear-ship"
  , "seed 1 | skull-seedling-truck"
  , "seed 2 | heart-spa-bus"
  , "seed 3 | gem-moon-guitar"
  , "seed 4 | gem-umbrella-dice"
  , "seed 5 | ambulance-skull-mountain"
  , "seed 6 | dice-drum-key"
  , "seed 7 | car-skull-atom"
  , "seed 8 | seedling-leaf-spa"
  , "seed 9 | star-music-meteor"
  , "seed 10 | atom-book-bath"
  , "seed 11 | brain-gear-plug"
  , "seed 12 | map-snowflake-tractor"
  , "seed 13 | bell-bug-rocket"
  ]
