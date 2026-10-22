-- | **What a hardware module can play: its chord tables, as data.**
-- |
-- | A chord module's firmware holds a fixed vocabulary, and software that
-- | wants to drive it (map a progression onto it, audition it before the
-- | module is patched) has to know that vocabulary exactly. A `Manifest` is
-- | that knowledge: every chord the module holds, which panel setting reaches
-- | it, and how it moves with the module's pitch input.
-- |
-- | Harmonia is the one source of these tables. `tools/module-tables` prints
-- | a manifest as JSON (for readers that are not PureScript) next to the C
-- | header the firmware is built from, both from the same value, so the
-- | module and the software cannot disagree about what is on it.
-- |
-- | ## The shape
-- |
-- | A module has **banks**; a bank has **slots** (a mode of a scale-relative
-- | table, say, or a single table); a slot has **entries**, one per chord, in
-- | the order a knob or CV steps through them. Each entry's intervals are
-- | pitch classes above the module's pitch reference: the key's tonic for a
-- | `Keyed` bank, the chord's root for a `Rooted` one. Either way the module
-- | transposes the whole entry with its pitch input, so the twelve
-- | transpositions of every entry are all playable.
-- |
-- | Pure data, no codec: JSON printing lives in the tool, so this module stays
-- | `Prelude`-only and builds on purerl.
module Harmonia.Manifest
  ( Manifest
  , Bank
  , Transposes(..)
  , Slot
  , Entry
  , entryCount
  ) where

import Prelude

import Data.Array (length)
import Data.Foldable (sum)

-- | Everything a module's firmware can play.
-- |
-- | `styles` names the voicing styles the module offers, in panel order; how
-- | a style voices a chord is `Harmonia.Lead`'s business, and `voicing` names
-- | the rule (a module that voices some other way says so there).
type Manifest =
  { firmware :: String
  , moduleName :: String
  , maxNotes :: Int
  , pitch :: String
  , position :: String
  , styles :: Array String
  , voicing :: String
  , banks :: Array Bank
  }

-- | A bank: the slots reached on one part of the panel.
type Bank =
  { name :: String
  , transposes :: Transposes
  , slots :: Array Slot
  }

-- | What an entry's intervals are measured from.
-- |
-- | `Keyed`: a scale-relative table. The pitch input sets the key's tonic and
-- | the entries are chords of that key, so their roots differ.
-- | `Rooted`: the pitch input sets the chord's root, as on stock Plaits.
data Transposes = Keyed | Rooted

derive instance eqTransposes :: Eq Transposes

instance showTransposes :: Show Transposes where
  show = case _ of
    Keyed -> "keyed"
    Rooted -> "rooted"

-- | One slot of a bank: `index` is its place on the module's slot selector,
-- | `panel` says in words how to get there ("green LED 3").
type Slot =
  { index :: Int
  , name :: String
  , panel :: String
  , entries :: Array Entry
  }

-- | One chord. `intervals` are pitch classes (0..11) above the pitch
-- | reference, ascending; `root` and `bass` are pitch classes on the same
-- | reference (the bass is a slash bass when the chord has one, else the
-- | root). `position` is the 0-based step of the position control.
type Entry =
  { position :: Int
  , name :: String
  , intervals :: Array Int
  , root :: Int
  , bass :: Int
  }

-- | How many chords the manifest holds, counting each slot's entries once
-- | (not their twelve transpositions).
entryCount :: Manifest -> Int
entryCount m =
  sum (map (\b -> sum (map (\s -> length s.entries) b.slots)) m.banks)
