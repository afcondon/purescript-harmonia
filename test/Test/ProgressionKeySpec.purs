-- | Goldens for `Harmonia.ProgressionKey`: a progression's key, checked.
module Test.ProgressionKeySpec
  ( runProgressionKeyTests
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Harmonia.Chord (Mode(..), cMajorKey)
import Harmonia.ProgressionKey (ProgressionKey(..), progressionKey, writtenIn)
import Test.Assert (assertEqual)

runProgressionKeyTests :: Effect Unit
runProgressionKeyTests = do
  log ""
  log "--- Harmonia — a progression's key, checked not assumed (golden) ---"

  -- ii V I in C: every note in C major
  let ii_V_I = [ [ 50, 53, 57, 60 ], [ 55, 59, 62, 65 ], [ 48, 52, 55, 59 ] ]
  assertEqual { actual: progressionKey (Just cMajorKey) ii_V_I, expected: InKey cMajorKey }

  -- C D7 G C: the D7's F# leaves C major (V of V), and only that chord
  let vOfV = [ [ 60, 64, 67 ], [ 62, 66, 69, 72 ], [ 55, 59, 62 ], [ 60, 64, 67 ] ]
  assertEqual { actual: progressionKey (Just cMajorKey) vOfV, expected: Leaves cMajorKey [ 1 ] }

  -- C Fm C: the borrowed iv's A♭ leaves C major; in C Aeolian it is the C
  -- major chord's E that leaves
  let borrowed = [ [ 60, 64, 67 ], [ 53, 56, 60 ], [ 60, 64, 67 ] ]
      cMinor = { tonic: 0, mode: Aeolian }
  assertEqual { actual: progressionKey (Just cMajorKey) borrowed, expected: Leaves cMajorKey [ 1 ] }
  assertEqual { actual: progressionKey (Just cMinor) borrowed, expected: Leaves cMinor [ 0, 2 ] }

  -- a tonic other than C, and negative pitch classes fold: D Locrian ♮6
  let dLoc6 = { tonic: 2, mode: LocrianNat6 }
  assertEqual { actual: progressionKey (Just dLoc6) [ [ 2, 5, 8 ], [ -10, 11 ] ], expected: InKey dLoc6 }

  -- nothing declared: no key, however diatonic the chords look
  assertEqual { actual: progressionKey Nothing ii_V_I, expected: Keyless }
  assertEqual { actual: writtenIn (Leaves cMajorKey [ 1 ]), expected: Just cMajorKey }
  assertEqual { actual: writtenIn Keyless, expected: Nothing }

  log "  ✓ in key, leaves (V/V, borrowed iv), other tonics, keyless"
