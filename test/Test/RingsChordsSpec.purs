-- | Tests for `Harmonia.Modules.RingsChords` — the Rings Chords firmware's
-- | voicings.
-- |
-- | The golden list below is copied verbatim from the BANKS list of the
-- | firmware tree's hand-written generator (`rings/tools/chord_vocabulary.py`),
-- | which is what the firmware played before Harmonia generated it. Matching it
-- | number for number is what lets the firmware switch to the generated table
-- | without changing a sound. The recipe check is what makes the table
-- | Harmonia's: wherever a chord has a recipe, `realize` must give exactly the
-- | voicing's pitch classes.
module Test.RingsChordsSpec
  ( runRingsChordsTests
  ) where

import Prelude

import Data.Array (all, concatMap, elem, filter, length, mapWithIndex, nub, sort)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assertEqual', assertTrue')

import Harmonia.Chord (Chord(..), Mode(..), realize)
import Harmonia.Manifest (entryCount)
import Harmonia.Modules.RingsChords (chordBanks, chordsPerBank, manifest, maxNotes, pitchClassesOf)
import Harmonia.Voicing (Voicing(..), quartal)

-- | BANKS from rings/tools/chord_vocabulary.py: bank, colour, then each
-- | chord's name and semitones above the root, bottom to top.
golden :: Array { bank :: String, colour :: String, chords :: Array (Tuple String (Array Int)) }
golden =
  [ { bank: "Jazz"
    , colour: "green"
    , chords:
        [ Tuple "m9" [ 0, 10, 15, 19, 26, 34 ]
        , Tuple "m11" [ 0, 10, 15, 19, 26, 29, 34 ]
        , Tuple "mM9" [ 0, 7, 11, 15, 26, 31 ]
        , Tuple "m11b5b13" [ 0, 10, 15, 18, 29, 32 ]
        , Tuple "7sus4b9" [ 0, 7, 10, 13, 17, 22, 29 ]
        , Tuple "13" [ -12, 0, 10, 16, 21, 26 ]
        , Tuple "7#9b13" [ -12, 0, 10, 16, 20, 27 ]
        , Tuple "7b9#11" [ 0, 10, 16, 19, 25, 30 ]
        , Tuple "maj7#11" [ 0, 7, 16, 23, 26, 30, 35 ]
        , Tuple "maj13" [ -12, 0, 11, 16, 21, 26, 31 ]
        , Tuple "6/9" [ 0, 7, 14, 16, 21, 31 ]
        ]
    }
  , { bank: "Fourths"
    , colour: "yellow"
    , chords:
        [ Tuple "4ths" [ 0, 5, 10, 15, 20, 25 ]
        , Tuple "So What" [ -12, 0, 5, 10, 15, 19 ]
        , Tuple "So What+" [ 0, 5, 10, 15, 19, 24, 29 ]
        , Tuple "Barron m11" [ 0, 7, 14, 15, 22, 29 ]
        , Tuple "5ths" [ 0, 7, 14, 21, 28, 35 ]
        , Tuple "McCoy" [ -12, 0, 7, 12, 17, 22, 27 ]
        , Tuple "Lydian 4ths" [ 0, 6, 11, 16, 21, 26 ]
        , Tuple "4ths+3" [ 0, 5, 10, 15, 20, 24 ]
        , Tuple "9sus4" [ -12, 0, 7, 10, 14, 17, 22 ]
        , Tuple "4ths/5" [ -12, -5, 0, 5, 10, 15, 20 ]
        , Tuple "5ths+4ths" [ 0, 7, 12, 17, 22, 26, 31 ]
        ]
    }
  , { bank: "Colours"
    , colour: "red"
    , chords:
        [ Tuple "white cluster" [ 0, 2, 4, 5, 7, 9, 11 ]
        , Tuple "whole-tone" [ 0, 2, 4, 6, 8, 10 ]
        , Tuple "pentatonic" [ 0, 2, 4, 7, 9, 12, 14, 16 ]
        , Tuple "crushed 2nds" [ 0, 1, 13, 14, 26, 27 ]
        , Tuple "Mystic" [ 0, 6, 10, 16, 21, 26 ]
        , Tuple "Elektra" [ 0, 4, 7, 15, 19, 22 ]
        , Tuple "Petrushka" [ 0, 7, 16, 18, 25, 34 ]
        , Tuple "wide add9" [ -12, 0, 7, 14, 16, 23, 28 ]
        , Tuple "wide m11" [ -12, 0, 7, 14, 15, 22, 29 ]
        , Tuple "Tristan" [ -12, 0, 6, 15, 22, 27 ]
        , Tuple "Lydian 13" [ -12, 0, 7, 16, 23, 26, 30, 33 ]
        ]
    }
  ]

runRingsChordsTests :: Effect Unit
runRingsChordsTests = do
  log ""
  log "--- Harmonia.Modules.RingsChords — the firmware's voicings ---"

  assertEqual' "the banks, colours, names and notes are exactly chord_vocabulary.py's BANKS"
    { actual: map (\b -> { bank: b.name, colour: b.colour, chords: map (\c -> Tuple c.name c.voicing) b.chords }) chordBanks
    , expected: golden
    }

  let everyChord = concatMap _.chords chordBanks
  assertEqual' "3 banks" { actual: length chordBanks, expected: 3 }
  assertTrue' "of 11 chords each" (all (\b -> length b.chords == chordsPerBank) chordBanks)
  assertEqual' "and the manifest counts 33 entries" { actual: entryCount manifest, expected: 3 * 11 }
  assertEqual' "no voicing has more than 8 notes (or fewer than 6)"
    { actual: map _.name (filter (\c -> length c.voicing > maxNotes || length c.voicing < 6) everyChord)
    , expected: []
    }
  assertEqual' "every voicing ascends strictly and contains its root"
    { actual: map _.name (filter (\c -> sort (nub c.voicing) /= c.voicing || not (elem 0 c.voicing)) everyChord)
    , expected: []
    }

  log "  recipes: realize gives exactly the voicing's pitch classes"
  let key = { tonic: 0, mode: Ionian }
  for_ everyChord \c -> case c.recipe of
    Nothing -> pure unit
    Just recipe ->
      let Chord pcs = realize key recipe
      in assertEqual' ("    " <> c.name) { actual: pcs, expected: pitchClassesOf c.voicing }
  assertEqual' "the chords with a recipe"
    { actual: map _.name (filter (isJust <<< _.recipe) everyChord)
    , expected:
        [ "m9", "m11", "mM9", "m11b5b13", "7sus4b9", "13", "7#9b13", "7b9#11", "maj7#11", "maj13", "6/9"
        , "So What", "So What+", "Barron m11", "McCoy", "9sus4", "5ths+4ths"
        , "Mystic", "wide add9", "wide m11", "Tristan", "Lydian 13"
        ]
    }
  assertEqual' "and the ones no recipe means, tested on their voicing only"
    { actual: map _.name (filter (isNothing <<< _.recipe) everyChord)
    , expected:
        [ "4ths", "5ths", "Lydian 4ths", "4ths+3", "4ths/5"
        , "white cluster", "whole-tone", "pentatonic", "crushed 2nds", "Elektra", "Petrushka"
        ]
    }

  -- `quartal` stacks a chord's pitch classes in fourths from its bottom note;
  -- for these two it lands on the hand-designed voicing exactly.
  for_ [ "4ths", "Lydian 4ths" ] \name ->
    for_ (filter (\c -> c.name == name) everyChord) \c ->
      assertEqual' ("Harmonia.Voicing.quartal reproduces " <> name)
        { actual: quartal (Voicing (map (_ + 60) (pitchClassesOf c.voicing)))
        , expected: Voicing (map (_ + 60) c.voicing)
        }

  let entries = concatMap (\b -> concatMap _.entries b.slots) manifest.banks
  assertTrue' "every entry is on root 0, bass 0, rooted"
    (all (\e -> e.root == 0 && e.bass == 0) entries)
  assertTrue' "every entry carries its voicing, whose pitch classes are its intervals"
    (all (\e -> map pitchClassesOf e.voicing == Just e.intervals) entries)
  assertEqual' "slot index = bank index, panel by LED colour"
    { actual: concatMap (\b -> map (\s -> Tuple s.index s.panel) b.slots) manifest.banks
    , expected:
        [ Tuple 0 "left LED green (left button)"
        , Tuple 1 "left LED yellow (left button)"
        , Tuple 2 "left LED red (left button)"
        ]
    }
  assertTrue' "every entry's position is its index"
    (all (\b -> all (\s -> all (\(Tuple i e) -> e.position == i) (mapWithIndex Tuple s.entries)) b.slots) manifest.banks)
