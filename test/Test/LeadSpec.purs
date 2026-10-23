-- | Tests for `Harmonia.Lead` — candidates, the choice among them, the bass.
-- |
-- | The properties run over every chord the McMullen firmware holds (twenty-one
-- | modes of the Yellow table plus the Jazz table) in every style, because
-- | that is the corpus a firmware implementation will be compared on. The
-- | goldens are worked by hand, so they say what the algorithm MEANS and not
-- | merely what it currently does.
module Test.LeadSpec
  ( runLeadTests
  ) where

import Prelude

import Data.Array (all, any, concatMap, length, nub, range, sort, zip, (!!))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assertEqual', assertTrue')

import Harmonia.Chord (Chord(..))
import Harmonia.Lead (Style(..), bassLow, bassNote, candidates, lead, leadAll, styles, windowLow)
import Harmonia.Manifest (Entry)
import Harmonia.Modules.PlaitsMcMullen (entriesOf, slotCount)
import Harmonia.Voicing (Voicing(..), motionBetween, voicingMidi)

corpus :: Array Entry
corpus = concatMap entriesOf (range 0 (slotCount - 1))

chordOf :: Entry -> Chord
chordOf e = Chord e.intervals

lowest :: Voicing -> Int
lowest v = fromMaybe 0 (Array.head (sort (voicingMidi v)))

pitchClassesOf :: Voicing -> Array Int
pitchClassesOf v = sort (nub (map (\n -> mod n 12) (voicingMidi v)))

runLeadTests :: Effect Unit
runLeadTests = do
  log ""
  log "--- Harmonia.Lead — candidates, lead, bass ---"

  let
    everyCase = do
      style <- styles
      entry <- corpus
      pure (Tuple style entry)

  assertTrue' "every candidate's lowest note is in [54, 66)"
    (all (\(Tuple style e) -> all (\c -> lowest c >= windowLow && lowest c < windowLow + 12) (candidates style (chordOf e))) everyCase)

  assertTrue' "every candidate sounds exactly the chord's pitch classes, once each"
    (all
       (\(Tuple style e) -> all
          (\c -> pitchClassesOf c == e.intervals && length (voicingMidi c) == length e.intervals)
          (candidates style (chordOf e)))
       everyCase)

  assertTrue' "a chord has at least one and at most one candidate per note"
    (all (\(Tuple style e) -> let n = length (candidates style (chordOf e)) in n >= 1 && n <= length e.intervals) everyCase)

  assertTrue' "with no previous voicing, lead puts the bass in the bass whenever a candidate can"
    (all
       (\(Tuple style e) ->
          let
            cs = candidates style (chordOf e)
            possible = any (\c -> mod (lowest c) 12 == e.bass) cs
          in
            not possible || mod (lowest (lead style Nothing (chordOf e) e.bass)) 12 == e.bass)
       everyCase)

  -- Brute force: lead from the voicing of the previous corpus entry, and no
  -- candidate may move less than the one it chose.
  assertTrue' "lead never picks a candidate with more motion than another"
    ( all
        ( \style ->
            all
              ( \(Tuple before after) ->
                  let
                    previous = lead style Nothing (chordOf before) before.bass
                    chosen = lead style (Just previous) (chordOf after) after.bass
                  in
                    all (\c -> motionBetween previous chosen <= motionBetween previous c)
                      (candidates style (chordOf after))
              )
              (zip corpus (Array.drop 1 corpus))
        )
        styles
    )

  assertTrue' "lead always returns one of the candidates"
    (all
       (\(Tuple style e) ->
          let previous = Just (Voicing [ 57, 64, 67, 72 ])
          in Array.elem (lead style previous (chordOf e) e.bass) (candidates style (chordOf e)))
       everyCase)

  assertTrue' "bassNote is in [42, 54) with the right pitch class"
    (all (\pc -> let b = bassNote pc in b >= bassLow && b < bassLow + 12 && mod b 12 == pc) (range 0 11))

  log ""
  log "  Hand-worked goldens:"

  -- C major, close. The third inversion G·C·E starts at 67, outside the
  -- window, so it drops an octave to 55.
  assertEqual' "C major close: one candidate per inversion, placed in the window"
    { actual: map voicingMidi (candidates Close (Chord [ 0, 4, 7 ]))
    , expected: [ [ 60, 64, 67 ], [ 64, 67, 72 ], [ 55, 60, 64 ] ]
    }

  assertEqual' "C major close over E: the first inversion, because E is in the bass"
    { actual: voicingMidi (lead Close Nothing (Chord [ 0, 4, 7 ]) 4)
    , expected: [ 64, 67, 72 ]
    }

  -- `cluster` re-sorts the pitch classes at the bottom note's octave, so
  -- every inversion collapses to C·E·G and the duplicates fold to one.
  assertEqual' "C major cluster: the duplicate inversions fold"
    { actual: map voicingMidi (candidates Cluster (Chord [ 0, 4, 7 ]))
    , expected: [ [ 60, 64, 67 ] ]
    }

  -- ii7 → V7 → Imaj7 in C, drop 2. ii7's candidates (drop the second from top
  -- of each inversion, then window): 65·72·74·81, 57·62·65·72, 60·65·69·74,
  -- 62·69·72·77; the last has D in the bass. From there V7's candidates score
  -- 21, 20, 6, 16 and Imaj7's 22, 14, 6, 12 — the textbook drop-2 cadence.
  assertEqual' "ii7 → V7 → Imaj7 in C, drop 2"
    { actual:
        map voicingMidi
          ( leadAll Drop2
              [ { chord: Chord [ 0, 2, 5, 9 ], bass: 2 }
              , { chord: Chord [ 2, 5, 7, 11 ], bass: 7 }
              , { chord: Chord [ 0, 4, 7, 11 ], bass: 0 }
              ]
          )
    , expected: [ [ 62, 69, 72, 77 ], [ 62, 67, 71, 77 ], [ 60, 67, 71, 76 ] ]
    }

  assertEqual' "V7's drop-2 candidates in C"
    { actual: map voicingMidi (candidates Drop2 (Chord [ 2, 5, 7, 11 ]))
    , expected: [ [ 55, 62, 65, 71 ], [ 59, 65, 67, 74 ], [ 62, 67, 71, 77 ], [ 65, 71, 74, 79 ] ]
    }

  assertEqual' "bassNote 0 is C3, 6 is F♯2, 11 is B2"
    { actual: map bassNote [ 0, 6, 11 ], expected: [ 48, 42, 47 ] }

  assertTrue' "the first style is Close" (styles !! 0 == Just Close)
