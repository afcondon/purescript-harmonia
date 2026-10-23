-- | `Harmonia.Modules.PlaitsMcMullen` — what the McMullen Plaits firmware can
-- | play, as data.
-- |
-- | The firmware carries Joe McMullen's chord tables in two banks. The Yellow
-- | bank is his scale-relative table (`mcmullenYellow`), realized once in each
-- | of twenty-one modes: the seven of the major scale (the panel's green
-- | bank), and the seven of harmonic minor and of melodic minor (its red
-- | bank, one parent scale at a time), so the buttons pick a mode and the
-- | HARMONICS knob walks the table's positions within it. The Jazz bank is a single rooted
-- | table of twenty chord qualities, played from whatever root the pitch input
-- | gives.
-- |
-- | Nothing here is a second copy of the harmony. Every entry is produced by
-- | `realize`, `chordRoot` and `chordBass` from a recipe, which is the point:
-- | `tools/module-tables` prints the firmware's C header and the JSON manifest
-- | from these values, so the module, its manifest and Harmonia's own tests
-- | describe one table and cannot drift apart.
-- |
-- | Every entry's `voicing` is `Nothing`: the firmware voices each chord at
-- | play time with its port of `Harmonia.Lead`, so no entry has fixed notes.
module Harmonia.Modules.PlaitsMcMullen
  ( modes
  , yellowSize
  , jazzSize
  , jazzSlot
  , slotCount
  , yellowPanel
  , yellowEntries
  , yellowBank
  , jazzRecipes
  , jazzEntries
  , jazzBank
  , entriesOf
  , manifest
  ) where

import Prelude

import Data.Array as Array
import Data.Array ((!!))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))

import Harmonia.Chord
  ( Chord(..)
  , DegreeChord
  , Mode(..)
  , Numeral(..)
  , Quality(..)
  , Tension(..)
  , chordBass
  , chordRoot
  , deg
  , mcmullenYellow
  , mcmullenYellowNames
  , realize
  )
import Harmonia.Lead (styleName, styles)
import Harmonia.Manifest (Bank, Entry, Manifest, Transposes(..))

-- | The twenty-one modes of the Yellow bank, in slot order: each parent
-- | scale's seven modes from its first degree, as the panel's 7-position
-- | ring steps through them.
modes :: Array Mode
modes =
  [ Ionian, Dorian, Phrygian, Lydian, Mixolydian, Aeolian, Locrian
  , HarmonicMinor, LocrianNat6, IonianSharp5, DorianSharp4
  , PhrygianDominant, LydianSharp2, Ultralocrian
  , MelodicMinor, DorianFlat2, LydianAugmented, LydianDominant
  , MixolydianFlat6, LocrianNat2, Altered
  ]

yellowSize :: Int
yellowSize = 18

jazzSize :: Int
jazzSize = 20

-- | The slot-selector index of the Jazz bank: one past the last mode.
jazzSlot :: Int
jazzSlot = 21

-- | Every slot the selector reaches, Yellow modes and Jazz together.
slotCount :: Int
slotCount = 22

-- | How a person finds a Yellow slot on the panel: the bank is LED 8's
-- | colour, the mode the lit one of LEDs 1-7. The red bank plays one parent
-- | scale at a time, set by A + FREQUENCY.
yellowPanel :: Int -> String
yellowPanel slot
  | slot < 7 = "green bank, LED " <> show (slot + 1)
  | slot < 14 = "red bank (harmonic minor), LED " <> show (slot - 6)
  | otherwise = "red bank (melodic minor), LED " <> show (slot - 13)

-- | McMullen's table realized in one mode, with C as the tonic (the module
-- | transposes it).
yellowEntries :: Mode -> Array Entry
yellowEntries mode =
  let
    key = { tonic: 0, mode }
    entry position (Tuple dc name) =
      { position
      , name
      , intervals: pitchClasses (realize key dc)
      , root: chordRoot key dc
      , bass: chordBass key dc
      , voicing: Nothing
      }
  in
    Array.mapWithIndex entry (Array.zip mcmullenYellow mcmullenYellowNames)

yellowBank :: Bank
yellowBank =
  { name: "Yellow"
  , transposes: Keyed
  , slots: Array.mapWithIndex
      (\index mode ->
         { index, name: show mode, panel: yellowPanel index, entries: yellowEntries mode })
      modes
  }

-- | The Jazz table: twenty qualities on one root.
-- |
-- | Tension order matters. `NoFifth` filters every fifth-like interval (6, 7
-- | and 8), so it has to run before a ♯11 is added, or it would remove it.
jazzRecipes :: Array (Tuple String DegreeChord)
jazzRecipes =
  [ Tuple "°7" (deg I FullyDim [])
  , Tuple "ø7" (deg I HalfDim [])
  , Tuple "mM9" (deg I MinMaj7 [ Add 9 ])
  , Tuple "m" (deg I Min [])
  , Tuple "m7" (deg I Min7 [])
  , Tuple "m9" (deg I Min7 [ Add 9 ])
  , Tuple "m11" (deg I Min7 [ NoFifth, Add 9, Add 11 ])
  , Tuple "7♭9♯11" (deg I Dom7 [ NoFifth, Flat 9, Sharp 11 ])
  , Tuple "7♭9" (deg I Dom7 [ Flat 9 ])
  , Tuple "7♯9" (deg I Dom7 [ Sharp 9 ])
  , Tuple "7" (deg I Dom7 [])
  , Tuple "13" (deg I Dom7 [ NoFifth, Add 9, Add 13 ])
  , Tuple "9sus4" (deg I Dom7 [ Sus 4, Add 9 ])
  , Tuple "5" (deg I Maj [ NoThird ])
  , Tuple "sus4" (deg I Maj [ Sus 4 ])
  , Tuple "M" (deg I Maj [])
  , Tuple "6/9" (deg I Maj [ Add 6, Add 9 ])
  , Tuple "M7" (deg I Maj7 [])
  , Tuple "M9" (deg I Maj7 [ Add 9 ])
  , Tuple "M7♯11" (deg I Maj7 [ Sharp 11 ])
  ]

-- | The Jazz table realized: every chord on root 0, bass 0.
jazzEntries :: Array Entry
jazzEntries =
  let key = { tonic: 0, mode: Ionian }
  in
    Array.mapWithIndex
      (\position (Tuple name dc) ->
         { position, name, intervals: pitchClasses (realize key dc), root: 0, bass: 0, voicing: Nothing })
      jazzRecipes

jazzBank :: Bank
jazzBank =
  { name: "Jazz"
  , transposes: Rooted
  , slots: [ { index: jazzSlot, name: "Jazz", panel: "yellow bank (LED 8 yellow)", entries: jazzEntries } ]
  }

-- | The entries at a slot-selector index (0..15 Yellow, 16 Jazz); empty for
-- | an index the module does not have.
entriesOf :: Int -> Array Entry
entriesOf slot
  | slot == jazzSlot = jazzEntries
  | otherwise = fromMaybe [] (yellowEntries <$> (modes !! slot))

manifest :: Manifest
manifest =
  { firmware: "plaits-mcmullen"
  , moduleName: "Mutable Instruments Plaits, McMullen firmware"
  , maxNotes: 5
  , pitch: "FREQUENCY plus V/OCT (per the transpose setting) sets the Yellow key's tonic, or the Jazz chord's root."
  , position: "HARMONICS (plus its CV) steps through the slot's entries; in the walk setting V/OCT adds one step per semitone."
  , styles: map styleName styles
  , voicing: "Harmonia.Lead"
  , banks: [ yellowBank, jazzBank ]
  }

pitchClasses :: Chord -> Array Int
pitchClasses (Chord pcs) = Array.sort (Array.nub pcs)

