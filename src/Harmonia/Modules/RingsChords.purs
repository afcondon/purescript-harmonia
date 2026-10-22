-- | `Harmonia.Modules.RingsChords` — what the Rings Chords firmware can play,
-- | as data.
-- |
-- | Rings Chords turns Mutable Instruments Rings into a chord resonator: three
-- | banks (the left button and its LED colour) of eleven chords (STRUCTURE
-- | steps through them), each a fixed voicing of six to eight notes that the
-- | resonator plays from the root the pitch input gives.
-- |
-- | **Why the voicings are literal and McMullen's are not.** McMullen Plaits
-- | holds pitch classes and voices them at play time with `Harmonia.Lead`, so
-- | its table is fully derived from recipes. Rings Chords' voicings are
-- | designed in register by hand: So What is a root doubled an octave down
-- | under four fourths and a third, a crushed-seconds chord is three pairs of
-- | minor seconds three octaves apart. Where the notes sit *is* the chord, and
-- | no `Harmonia.Voicing` transformation yields most of them, so each voicing
-- | is written here exactly as the firmware plays it.
-- |
-- | **What makes them Harmonia's chords anyway.** Wherever a chord is one
-- | Harmonia can spell (most of the Jazz bank, and the tertian chords in the
-- | other two), it carries its `recipe`, and the suite checks that `realize`
-- | of the recipe gives exactly the voicing's pitch classes. A voicing that
-- | drifted from its spelling would fail the test, not ship. Where no recipe
-- | means the chord (stacks of five or six fourths, fifths, polychords,
-- | clusters) the recipe is `Nothing` and a comment says why: spelling a
-- | quintal stack as `Maj7 [Add 9, Add 13]` would get the notes right and the
-- | chord wrong, and that name would follow it into every label downstream.
-- |
-- | Two of the quartal voicings are exactly what `Harmonia.Voicing.quartal`
-- | builds from their pitch classes (`4ths`, `Lydian 4ths`); the suite checks
-- | that too, but the literal stays the source, since the firmware plays it.
-- |
-- | `tools/module-tables` prints the firmware's `chord_tables.cc` and the
-- | JSON manifest from these values. The vocabulary (names, spellings, notes,
-- | order) is the one the Rings Chords tree first wrote by hand in
-- | `rings/tools/chord_vocabulary.py`.
module Harmonia.Modules.RingsChords
  ( FixedChord
  , ChordBank
  , maxNotes
  , chordsPerBank
  , chordBanks
  , pitchClassesOf
  , bankEntries
  , bank
  , manifest
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))

import Harmonia.Chord (DegreeChord, Numeral(..), Quality(..), Tension(..), deg)
import Harmonia.Manifest (Bank, Entry, Manifest, Transposes(..))

-- | One chord as the firmware holds it. `voicing` is semitones above the
-- | root, bottom to top (a note below 0 doubles the bass); `spelling` is the
-- | short description the firmware's comments and manifest give; `recipe` is
-- | the Harmonia chord whose pitch classes the voicing has, when there is one.
type FixedChord =
  { name :: String
  , spelling :: String
  , voicing :: Array Int
  , recipe :: Maybe DegreeChord
  }

-- | A bank: its name, the colour of the left LED that shows it, its chords
-- | in STRUCTURE order.
type ChordBank =
  { name :: String
  , colour :: String
  , chords :: Array FixedChord
  }

maxNotes :: Int
maxNotes = 8

chordsPerBank :: Int
chordsPerBank = 11

chord :: String -> String -> Array Int -> Maybe DegreeChord -> FixedChord
chord name spelling voicing recipe = { name, spelling, voicing, recipe }

-- | The three banks, in left-button order.
-- |
-- | Tension order matters as it does for McMullen's Jazz bank: `NoFifth`
-- | filters every fifth-like interval (6, 7, 8), so it runs before a ♭13 or
-- | ♯11 is added.
chordBanks :: Array ChordBank
chordBanks =
  [ { name: "Jazz"
    , colour: "green"
    , chords:
        [ chord "m9" "Min7 +9" [ 0, 10, 15, 19, 26, 34 ]
            (Just (deg I Min7 [ Add 9 ]))
        , chord "m11" "Min7 +9 +11" [ 0, 10, 15, 19, 26, 29, 34 ]
            (Just (deg I Min7 [ Add 9, Add 11 ]))
        , chord "mM9" "MinMaj7 +9" [ 0, 7, 11, 15, 26, 31 ]
            (Just (deg I MinMaj7 [ Add 9 ]))
        , chord "m11b5b13" "HalfDim +11 b13" [ 0, 10, 15, 18, 29, 32 ]
            (Just (deg I HalfDim [ Add 11, Flat 13 ]))
        , chord "7sus4b9" "Dom7 sus4 b9" [ 0, 7, 10, 13, 17, 22, 29 ]
            (Just (deg I Dom7 [ Sus 4, Flat 9 ]))
        , chord "13" "Dom7 +9 +13" [ -12, 0, 10, 16, 21, 26 ]
            (Just (deg I Dom7 [ NoFifth, Add 9, Add 13 ]))
        , chord "7#9b13" "Dom7 #9 b13" [ -12, 0, 10, 16, 20, 27 ]
            (Just (deg I Dom7 [ NoFifth, Sharp 9, Flat 13 ]))
        , chord "7b9#11" "Dom7 b9 #11" [ 0, 10, 16, 19, 25, 30 ]
            (Just (deg I Dom7 [ Flat 9, Sharp 11 ]))
        , chord "maj7#11" "Maj7 +9 #11" [ 0, 7, 16, 23, 26, 30, 35 ]
            (Just (deg I Maj7 [ Add 9, Sharp 11 ]))
        , chord "maj13" "Maj7 +9 +13" [ -12, 0, 11, 16, 21, 26, 31 ]
            (Just (deg I Maj7 [ Add 9, Add 13 ]))
        , chord "6/9" "Maj +6 +9" [ 0, 7, 14, 16, 21, 31 ]
            (Just (deg I Maj [ Add 6, Add 9 ]))
        ]
    }
  , { name: "Fourths"
    , colour: "yellow"
    , chords:
        -- Six fourths. Harmonia's quartal qualities stop at four
        -- (`Quartal4`); anything longer would need new qualities.
        [ chord "4ths" "Quartal6" [ 0, 5, 10, 15, 20, 25 ] Nothing
        -- Four fourths and a major third on top, which lands on the
        -- bottom's fifth: `Quartal4` plus the fifth, read as a stack rather
        -- than as the m11-without-9 it also is.
        , chord "So What" "Quartal4 +M3" [ -12, 0, 5, 10, 15, 19 ]
            (Just (deg I Quartal4 [ Add 5 ]))
        , chord "So What+" "Quartal4 +M3 +4" [ 0, 5, 10, 15, 19, 24, 29 ]
            (Just (deg I Quartal4 [ Add 5 ]))
        , chord "Barron m11" "Min7 +9 +11" [ 0, 7, 14, 15, 22, 29 ]
            (Just (deg I Min7 [ Add 9, Add 11 ]))
        -- Six fifths. Its pitch classes are a maj13's, but that spelling is
        -- the fiction the Quartal qualities exist to avoid; no quintal
        -- quality yet.
        , chord "5ths" "Quintal6" [ 0, 7, 14, 21, 28, 35 ] Nothing
        -- Root, fifth, octave, then four fourths from the octave: the
        -- `Quartal4` on the octave plus the fifth below it.
        , chord "McCoy" "R R 5 R 4 4 4" [ -12, 0, 7, 12, 17, 22, 27 ]
            (Just (deg I Quartal4 [ Add 5 ]))
        -- An augmented fourth, then a fourth stack on it: quartal on the
        -- ♯4, not a tertian Lydian chord.
        , chord "Lydian 4ths" "A4 + Quartal4" [ 0, 6, 11, 16, 21, 26 ] Nothing
        -- Five fourths and a third: no `Quartal5`.
        , chord "4ths+3" "Quartal5 +M3" [ 0, 5, 10, 15, 20, 24 ] Nothing
        , chord "9sus4" "Dom7 sus4 +9" [ -12, 0, 7, 10, 14, 17, 22 ]
            (Just (deg I Dom7 [ Sus 4, Add 9 ]))
        -- Five fourths over a fifth in the bass: no `Quartal5`.
        , chord "4ths/5" "R 5 + Quartal5" [ -12, -5, 0, 5, 10, 15, 20 ] Nothing
        -- C G C F B♭ D G: the 9sus4 in its fourths voicing.
        , chord "5ths+4ths" "5 4 4 4 M3 4" [ 0, 7, 12, 17, 22, 26, 31 ]
            (Just (deg I Dom7 [ Sus 4, Add 9 ]))
        ]
    }
  , { name: "Colours"
    , colour: "red"
    , chords:
        -- Scale clusters are modes sounded at once, not chords; spelling
        -- the white cluster as a maj13 with an 11 would name the wrong
        -- thing.
        [ chord "white cluster" "Ionian cluster" [ 0, 2, 4, 5, 7, 9, 11 ] Nothing
        , chord "whole-tone" "WholeTone cluster" [ 0, 2, 4, 6, 8, 10 ] Nothing
        -- The major pentatonic: the same pitch classes as 6/9, named here
        -- as the scale it is.
        , chord "pentatonic" "Pentatonic spread" [ 0, 2, 4, 7, 9, 12, 14, 16 ] Nothing
        , chord "crushed 2nds" "m2 pairs, 3 octaves" [ 0, 1, 13, 14, 26, 27 ] Nothing
        , chord "Mystic" "Mystic" [ 0, 6, 10, 16, 21, 26 ]
            (Just (deg I Mystic []))
        -- Polychords: two triads a third / a tritone apart. Their pitch
        -- classes are a 7♯9's and a 7♭9♯11's, but the sound is the two
        -- triads, and Harmonia has no polychord recipe.
        , chord "Elektra" "Maj / Maj +3" [ 0, 4, 7, 15, 19, 22 ] Nothing
        , chord "Petrushka" "Maj / Maj +6" [ 0, 7, 16, 18, 25, 34 ] Nothing
        -- Named add9, but the voicing has a major seventh (23): a maj9.
        , chord "wide add9" "Maj7 +9 spread" [ -12, 0, 7, 14, 16, 23, 28 ]
            (Just (deg I Maj7 [ Add 9 ]))
        , chord "wide m11" "Min7 +9 +11 spread" [ -12, 0, 7, 14, 15, 22, 29 ]
            (Just (deg I Min7 [ Add 9, Add 11 ]))
        -- F B D♯ G♯ on F: a half-diminished seventh, as Wagner wrote it.
        , chord "Tristan" "HalfDim (Tristan)" [ -12, 0, 6, 15, 22, 27 ]
            (Just (deg I HalfDim []))
        , chord "Lydian 13" "Maj7 +9 #11 +13" [ -12, 0, 7, 16, 23, 26, 30, 33 ]
            (Just (deg I Maj7 [ Add 9, Sharp 11, Add 13 ]))
        ]
    }
  ]

-- | A voicing's pitch classes: mod 12 (so -12 and -5 fold onto 0 and 7),
-- | distinct, ascending.
pitchClassesOf :: Array Int -> Array Int
pitchClassesOf = Array.sort <<< Array.nub <<< map (\n -> ((n `mod` 12) + 12) `mod` 12)

-- | A bank's chords as manifest entries. Every chord is on root 0 with the
-- | root in the bass: the notes below 0 are doublings of the root (or, in
-- | `4ths/5`, a fifth under it), and the manifest's bass names the pitch the
-- | module's pitch input sets, which is the root.
bankEntries :: ChordBank -> Array Entry
bankEntries b =
  Array.mapWithIndex
    ( \position c ->
        { position
        , name: c.name
        , intervals: pitchClassesOf c.voicing
        , root: 0
        , bass: 0
        , voicing: Just c.voicing
        }
    )
    b.chords

-- | A bank as the manifest describes it: rooted, one slot, whose index is the
-- | bank's place on the left button.
bank :: Int -> ChordBank -> Bank
bank index b =
  { name: b.name
  , transposes: Rooted
  , slots:
      [ { index
        , name: b.name
        , panel: "left LED " <> b.colour <> " (left button)"
        , entries: bankEntries b
        }
      ]
  }

manifest :: Manifest
manifest =
  { firmware: "rings-chords"
  , moduleName: "Mutable Instruments Rings, Rings Chords firmware"
  , maxNotes
  , pitch: "FREQUENCY plus V/OCT sets the chord's root (the bass)."
  , position: "STRUCTURE (plus its CV) steps through the bank's eleven chords; POSITION picks the spread (narrow, written, open, wide)."
  , styles: [ "narrow", "written", "open", "wide" ]
  , voicing: "rings/dsp/chord_part.cc ChordPart::Voice"
  , banks: Array.mapWithIndex bank chordBanks
  }
