-- | **What key a progression is in, said only as far as it is known.**
-- |
-- | Most progressions anyone writes sit in one key, which is exactly why a key
-- | is so easily assumed. But a progression may borrow a chord, tonicise one,
-- | or leave its key altogether, and a sampler that labels every chord with the
-- | key the progression was written in has said something false about some of
-- | them.
-- |
-- | So the key is checked, not assumed, and the answer has three cases:
-- |
-- | * `InKey` — every chord's notes lie in the key's scale.
-- | * `Leaves` — written in this key, and these chords (by index, from zero)
-- |   have notes outside its scale.
-- | * `Keyless` — nothing declared a key (an imported or overheard set).
-- |
-- | ## Why not name the other keys
-- |
-- | A D major chord in a C major progression could be borrowed from G, be D's
-- | own tonic, or be V of V. Choosing between them is analysis, which is
-- | inference, and a progression's key travels as a declaration. `Leaves` says
-- | what is certain: the key it was written in, and which chords step out of
-- | it. A key that some chords were *declared* in (a family given its own
-- | scale) would earn its own case once it is saved with the progression.
-- |
-- | Pitch content only: no time, no voices, no destination.
module Harmonia.ProgressionKey
  ( ProgressionKey(..)
  , progressionKey
  , outsideOf
  , writtenIn
  ) where

import Prelude

import Data.Array (all, catMaybes, elem, mapWithIndex, null)
import Data.Maybe (Maybe(..))
import Harmonia.Chord (Key, modeIntervals)

data ProgressionKey
  = InKey Key
  | Leaves Key (Array Int)
  | Keyless

derive instance Eq ProgressionKey

instance Show ProgressionKey where
  show = case _ of
    InKey k -> "(InKey " <> showKey k <> ")"
    Leaves k xs -> "(Leaves " <> showKey k <> " " <> show xs <> ")"
    Keyless -> "Keyless"
    where
    showKey k = "{ tonic: " <> show k.tonic <> ", mode: " <> show k.mode <> " }"

-- | Check a progression (each chord as MIDI notes or pitch classes) against
-- | the key it was written in, if one was declared.
progressionKey :: Maybe Key -> Array (Array Int) -> ProgressionKey
progressionKey = case _ of
  Nothing -> const Keyless
  Just k -> \chords -> case outsideOf k chords of
    [] -> InKey k
    xs -> Leaves k xs

-- | The chords (by index, from zero) with a note outside the key's scale.
outsideOf :: Key -> Array (Array Int) -> Array Int
outsideOf k chords =
  catMaybes (mapWithIndex (\i ns -> if fits ns then Nothing else Just i) chords)
  where
  scale = map (\d -> pc (k.tonic + d)) (modeIntervals k.mode)
  fits ns = null ns || all (\n -> elem (pc n) scale) ns
  pc n = ((n `mod` 12) + 12) `mod` 12

-- | The key a progression was written in, whether or not every chord keeps
-- | to it.
writtenIn :: ProgressionKey -> Maybe Key
writtenIn = case _ of
  InKey k -> Just k
  Leaves k _ -> Just k
  Keyless -> Nothing
