-- | `Harmonia.Lead` — how an instrument voices a stream of chords.
-- |
-- | `playFrom` is the right shape for a score: apply a strategy to the first
-- | chord, then let `voiceLead` carry every later chord by least motion. It is
-- | the wrong shape for an instrument, for three reasons:
-- |
-- |   * the strategy only touches the first chord, and an instrument's style
-- |     knob has to be audible on EVERY chord — a drop-2 setting that decays
-- |     into close position after one change is not a setting;
-- |   * `voiceLead` falls back to a close voicing whenever the note count
-- |     changes, and a module's table mixes three-, four- and five-note chords,
-- |     so on a real table the fallback is the common case, not the edge;
-- |   * least-motion leading lets the register drift, a semitone at a time,
-- |     until the chord sits somewhere the instrument was never meant to play.
-- |
-- | So this module turns the problem round. For each chord it builds a SMALL,
-- | FIXED set of candidates — every inversion of the close voicing, shaped by
-- | the style, then moved by whole octaves until its lowest note sits in one
-- | octave window — and `lead` only ever CHOOSES among them, by motion from the
-- | previous voicing. The style holds because every candidate has it, the
-- | register holds because every candidate is in the window, and chord size is
-- | irrelevant because the choice compares finished voicings
-- | (`motionBetween`), not voice-for-voice permutations.
-- |
-- | The algorithm is specified closely enough that a C++ firmware implements
-- | it independently and is golden-tested note for note against this module
-- | (`tools/module-tables` writes the vectors). Hence the plain arithmetic and
-- | the fully stated tie-breaks: nothing here may depend on an incidental
-- | ordering.
-- |
-- | All notes are in "relative space": MIDI numbers with the key's tonic (or
-- | the chord's root, for a rooted table) placed at 60. A caller sounds them
-- | by adding `keyNote - 60`.
module Harmonia.Lead
  ( Style(..)
  , styles
  , styleName
  , shape
  , windowLow
  , bassLow
  , candidates
  , lead
  , bassNote
  , leadAll
  ) where

import Prelude

import Data.Array as Array
import Data.Array (nub, sort, (!!))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)

import Harmonia.Chord (Chord(..))
import Harmonia.Voicing
  ( Voicing(..)
  , cluster
  , drop2
  , drop2and4
  , invert
  , motionBetween
  , quartal
  , spread
  , transposeOctaves
  , voicingMidi
  )

-- | The voicing styles, in the order an instrument's style control steps
-- | through them.
data Style = Close | Drop2 | Drop2and4 | Spread | Quartal | Cluster

derive instance eqStyle :: Eq Style

instance showStyle :: Show Style where
  show = styleName

-- | Every style, in panel order (index 0..5).
styles :: Array Style
styles = [ Close, Drop2, Drop2and4, Spread, Quartal, Cluster ]

-- | The name a manifest and a panel legend use.
styleName :: Style -> String
styleName = case _ of
  Close -> "close"
  Drop2 -> "drop2"
  Drop2and4 -> "drop2and4"
  Spread -> "spread"
  Quartal -> "quartal"
  Cluster -> "cluster"

-- | The `Harmonia.Voicing` strategy each style stands for. Nothing new is
-- | invented here: a style is a name for a strategy the library already has.
shape :: Style -> Voicing -> Voicing
shape = case _ of
  Close -> identity
  Drop2 -> drop2
  Drop2and4 -> drop2and4
  Spread -> spread { low: 3, high: 5 }
  Quartal -> quartal
  Cluster -> cluster

-- | The lowest note of every candidate voicing lies in `[windowLow, windowLow + 12)`.
windowLow :: Int
windowLow = 54

-- | The bass note lies in `[bassLow, bassLow + 12)`, the octave below the window.
bassLow :: Int
bassLow = 42

-- | **The voicings `lead` may choose from: one per inversion, shaped, then
-- | placed in the window.**
-- |
-- | Inversions come from `invert 1` applied to the close voicing at middle C,
-- | so candidate `r` has the chord's `r`-th pitch class (ascending) at the
-- | bottom BEFORE shaping; the shape may then move it. Later duplicates are
-- | dropped (a cluster of every inversion is the same cluster), keeping the
-- | first, so the index order is stable and the tie-break on index means
-- | something.
candidates :: Style -> Chord -> Array Voicing
candidates style (Chord pitchClasses) =
  let
    tones = sort (nub (map (\pc -> mod pc 12) pitchClasses))
    count = Array.length tones
    base = Voicing (map (_ + 60) tones)
    inversion r = if r <= 0 then base else invert 1 (inversion (r - 1))
    build r = intoWindow (shape style (inversion r))
  in
    if count == 0 then []
    else Array.nubByEq (\a b -> notesOf a == notesOf b) (map build (Array.range 0 (count - 1)))

-- | Move a voicing by whole octaves until its lowest note is in the window.
intoWindow :: Voicing -> Voicing
intoWindow v =
  let
    ns = notesOf v
    low = lowestOf ns
    placed = windowLow + mod (low - windowLow) 12
  in
    Voicing (notesOf (transposeOctaves ((placed - low) / 12) (Voicing ns)))

-- | **Choose the next voicing.**
-- |
-- | With no previous voicing (the start of a phrase) the first candidate with
-- | the chord's bass pitch class at the bottom, else the first candidate.
-- | Otherwise the candidate minimising, in order: motion from the previous
-- | voicing; whether its lowest note is NOT the bass (the bass in the bass
-- | wins a tie); distance of its lowest note from 60; its candidate index.
lead :: Style -> Maybe Voicing -> Chord -> Int -> Voicing
lead style previous chord bassPc =
  let
    choices = candidates style chord
    first = fromMaybe (Voicing []) (choices !! 0)
    hasBass c = mod (lowestOf (notesOf c)) 12 == mod bassPc 12
  in
    case previous of
      Nothing -> fromMaybe first (Array.find hasBass choices)
      Just p ->
        let
          score c =
            [ motionBetween p c
            , if hasBass c then 0 else 1
            , absInt (lowestOf (notesOf c) - 60)
            ]
          pick best c = if score c < score best then c else best
        in
          case Array.uncons choices of
            Nothing -> first
            -- Strict `<` keeps the earlier candidate on a full tie, which is
            -- the index tie-break.
            Just { head, tail } -> foldl pick head tail

-- | The note in `[bassLow, bassLow + 12)` with pitch class `pc`.
bassNote :: Int -> Int
bassNote pc = bassLow + mod (pc - bassLow) 12

-- | Voice a whole stream: the first chord with no previous voicing, every
-- | later one led from the voicing before it.
leadAll :: Style -> Array { chord :: Chord, bass :: Int } -> Array Voicing
leadAll style steps = case Array.uncons steps of
  Nothing -> []
  Just { head, tail } ->
    let start = lead style Nothing head.chord head.bass
    in Array.cons start (Array.scanl (\prev s -> lead style (Just prev) s.chord s.bass) start tail)

notesOf :: Voicing -> Array Int
notesOf v = sort (voicingMidi v)

lowestOf :: Array Int -> Int
lowestOf ns = fromMaybe 0 (Array.head ns)

absInt :: Int -> Int
absInt n = if n < 0 then -n else n
