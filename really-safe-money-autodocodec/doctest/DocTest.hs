module DocTest where

import Test.DocTest

main :: IO ()
main =
  doctest
    [ "-isrc",
      -- Under 'cabal test', the GHC session that doctest starts cannot see the
      -- in-place really-safe-money package, so we point it at the sources.
      -- In a build from the sdist this directory does not exist and the
      -- installed really-safe-money package is used instead.
      "-i../really-safe-money/src",
      "src"
    ]
