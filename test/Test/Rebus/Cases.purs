-- | The fixed corpus behind the golden test. Generated once and then FROZEN:
-- | the whole point is that these exact inputs keep producing the exact outputs
-- | recorded in `Test.Rebus.Golden`, so an edit here is an edit to the evidence.
module Test.Rebus.Cases
  ( texts
  , aliases
  , seeds
  ) where

import Prelude (negate)

texts :: Array String
texts =
  [ ""
  , "42,61,66,70,78 46,58,65,72,74,79"
  , "0,4,7 2,5,9 4,7,11"
  , "60,64,67"
  , "60,64,67 60,64,67"
  , "0,3,7"
  , "1"
  , "a"
  , "ab"
  , "ba"
  , "odonus steps=16 gate=0.5 swing=0.12"
  , "bd sn hh*4"
  , "s \"bd*2 [sn cp]\" # n \"0 1\""
  , "  "
  , "line one\nline two"
  , "tab\there"
  , "0,1,2,3,4,5,6,7,8,9,10,11"
  , "62,65,69 64,67,71 66,69,73 67,71,74"
  , "-1,-5,-8"
  , "vetula:1 chord:maj7 root:C"
  , "The quick brown fox jumps over the lazy dog"
  , "the quick brown fox jumps over the lazy dog"
  , "0"
  , "00"
  , "back\\slash\\"
  , "quote\"inside"
  , "cow-ambulance"
  , "star"
  , "z"
  , "日本語のテキスト"
  , "café naïve"
  , "🎹🥁"
  , "Γλυφή"
  , "цветок"
  , "chord 0 of a very long canonical text; chord 1 of a very long canonical text; chord 2 of a very long canonical text; chord 3 of a very long canonical text; chord 4 of a very long canonical text; chord 5 of a very long canonical text; chord 6 of a very long canonical text; chord 7 of a very long canonical text; chord 8 of a very long canonical text; chord 9 of a very long canonical text; chord 10 of a very long canonical text; chord 11 of a very long canonical text; "
  ]

aliases :: Array String
aliases =
  [ "cow-ambulance"
  , "star-bomb"
  , "moon-moon"
  , "star"
  , ""
  , "a-b-c"
  , "cat-rocket-anchor"
  , "-"
  , "x-y"
  , "bomb-star"
  , "gear-plug"
  , "fish"
  , "hippo-dragon"
  , "日本-語"
  ]

seeds :: Array Int
seeds =
  [ 0
  , 1
  , 2
  , 7
  , 42
  , 123
  , 999999
  , 500000
  , 314159
  , 271828
  , (-1)
  , (-42)
  , 1000000
  , 65535
  ]
