-- | Extra inputs that only became meaningful once a rebus could be wider than a
-- | pair: aliases of one, three, four and five parts, and a few that are not
-- | aliases at all.
-- |
-- | Kept separate from `Test.Rebus.Cases` because that corpus is the frozen
-- | evidence for the pre-generalisation implementation and must not grow. This
-- | one is frozen too, for the same reason — its outputs are recorded in
-- | `Test.Rebus.GoldenWide` — but it is free to be appended to, since appending
-- | a case adds a line rather than moving one.
-- |
-- | No case here contains a quote or a backslash. The goldens are a PureScript
-- | array literal generated mechanically from a run, and an alias is echoed into
-- | its own output line, so a case needing escapes would need the generator to
-- | escape it.
module Test.Rebus.WideCases (wideAliases) where

wideAliases :: Array String
wideAliases =
  [ "cow"
  , "cat-rocket-anchor"
  , "bomb-star-moon-sun"
  , "cow-ambulance-anchor-spider-tornado"
  , "bomb-star-moon-sun-cloud-bolt"
  , "gear-gear-gear"
  , "a"
  , "a-b"
  , "a-b-c-d"
  , "a-b-c-d-e"
  , "a-b-c-d-e-f"
  , "--"
  , "日本-語-文字"
  , "spa-plug-bath-cow-ambulance"
  ]
