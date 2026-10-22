-- | Tests for `Harmonia.Modules.PlaitsMcMullen` — the firmware's tables.
-- |
-- | The Ionian slot is checked against the literal list `Test.ChordSpec`
-- | holds for `mcmullenYellow` in C major, so the table the firmware is built
-- | from and Harmonia's own golden test are seen to be the same table. The
-- | Aeolian expectations are worked by hand from the recipes, which is what
-- | makes them a check on the mode arithmetic rather than a copy of it.
module Test.ModuleTablesSpec
  ( runModuleTablesTests
  ) where

import Prelude

import Data.Array (all, concatMap, elem, filter, length, mapWithIndex, range, (!!))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assertEqual', assertTrue')

import Harmonia.Manifest (entryCount)
import Harmonia.Modules.PlaitsMcMullen (entriesOf, jazzEntries, manifest, slotCount)

runModuleTablesTests :: Effect Unit
runModuleTablesTests = do
  log ""
  log "--- Harmonia.Modules.PlaitsMcMullen — the firmware's tables ---"

  -- Copied verbatim from Test.ChordSpec's McMullen Yellow expectations.
  let
    ionianExpected =
      [ [ 0, 2, 5, 7, 8 ]
      , [ 0, 2, 7, 8 ]
      , [ 2, 5, 7, 10 ]
      , [ 0, 2, 7, 10 ]
      , [ 3, 7, 8, 10 ]
      , [ 0, 3, 7, 8 ]
      , [ 0, 2, 3, 8 ]
      , [ 0, 2, 5, 8 ]
      , [ 2, 5, 8 ]
      , [ 2, 5, 11 ]
      , [ 2, 5, 7, 11 ]
      , [ 4, 5, 7, 11 ]
      , [ 0, 4, 7, 11 ]
      , [ 0, 4, 7, 9, 11 ]
      , [ 0, 4, 5, 7, 9 ]
      , [ 0, 2, 5, 9 ]
      , [ 0, 5, 7, 11 ]
      , [ 0, 2, 5, 7 ]
      ]
  assertEqual' "the Ionian slot's 18 entries are exactly Harmonia's C-major golden list"
    { actual: map _.intervals (entriesOf 0), expected: ionianExpected }

  -- C Aeolian is 0 2 3 5 7 8 10. The borrowed-Aeolian recipes land where
  -- they land in Ionian; the rest move with the mode.
  log "  Aeolian slot, worked by hand:"
  let
    aeolian = entriesOf 5
    aeolianExpected =
      [ Tuple 0 { intervals: [ 0, 2, 5, 7, 8 ], root: 5, bass: 5 }        -- iv6/9, borrowed: as in Ionian
      , Tuple 3 { intervals: [ 0, 2, 7, 10 ], root: 7, bass: 7 }          -- v11: G B♭ D + C
      , Tuple 9 { intervals: [ 1, 4, 10 ], root: 10, bass: 10 }           -- vii° on B♭: B♭ D♭ F♭
      , Tuple 10 { intervals: [ 2, 5, 7, 11 ], root: 7, bass: 7 }         -- V7 is still G7 (Dom7 is a quality)
      , Tuple 11 { intervals: [ 3, 4, 6, 10 ], root: 3, bass: 3 }         -- iii♭9 on E♭: E♭ G♭ B♭ + F♭
      , Tuple 12 { intervals: [ 0, 4, 7, 11 ], root: 0, bass: 0 }         -- Imaj7: C E G B
      , Tuple 13 { intervals: [ 3, 6, 8, 10, 11 ], root: 8, bass: 8 }     -- vi9 on A♭: A♭ C♭ E♭ G♭ B♭
      , Tuple 14 { intervals: [ 0, 4, 5, 7, 9 ], root: 5, bass: 5 }       -- IVmaj9 on F: F A C E G
      , Tuple 16 { intervals: [ 0, 5, 7, 10, 11 ], root: 0, bass: 10 }    -- Imaj7sus4 over B♭: the slash adds B♭
      ]
  for_ aeolianExpected \(Tuple i expected) ->
    assertEqual' ("    position " <> show i)
      { actual: (\e -> { intervals: e.intervals, root: e.root, bass: e.bass }) <$> (aeolian !! i)
      , expected: Just expected
      }

  let
    jazz i = map _.intervals (jazzEntries !! i)
  assertEqual' "Jazz 13 = {0,2,4,9,10}" { actual: jazz 11, expected: Just [ 0, 2, 4, 9, 10 ] }
  assertEqual' "Jazz mM9 = {0,2,3,7,11}" { actual: jazz 2, expected: Just [ 0, 2, 3, 7, 11 ] }
  assertEqual' "Jazz 7♭9♯11 = {0,1,4,6,10}" { actual: jazz 7, expected: Just [ 0, 1, 4, 6, 10 ] }
  assertEqual' "Jazz m11 = {0,2,3,5,10}" { actual: jazz 6, expected: Just [ 0, 2, 3, 5, 10 ] }
  assertEqual' "Jazz °7 = {0,3,6,9}" { actual: jazz 0, expected: Just [ 0, 3, 6, 9 ] }
  assertTrue' "every Jazz chord is on root 0, bass 0"
    (all (\e -> e.root == 0 && e.bass == 0) jazzEntries)

  let everyEntry = concatMap entriesOf (range 0 (slotCount - 1))
  assertEqual' "the manifest holds 16 x 18 + 20 entries"
    { actual: entryCount manifest, expected: 16 * 18 + 20 }
  assertEqual' "and entriesOf reaches all of them"
    { actual: length everyEntry, expected: entryCount manifest }
  assertTrue' "no entry has more than 5 notes"
    (all (\e -> length e.intervals <= manifest.maxNotes && length e.intervals >= 2) everyEntry)
  -- A bass that is not a chord tone could only come from a slash, and
  -- `realize` adds a slash bass to the set, so every bass is in its chord.
  assertEqual' "every bass is one of its entry's pitch classes"
    { actual: map _.name (filter (\e -> not (elem e.bass e.intervals)) everyEntry), expected: [] }
  assertTrue' "every entry's position is its index"
    (all (\s -> all (\(Tuple i e) -> e.position == i) (mapWithIndex Tuple (entriesOf s))) (range 0 (slotCount - 1)))
