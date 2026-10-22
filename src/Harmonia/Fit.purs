-- | **The nearest chords a module can actually play.**
-- |
-- | `Harmonia.Manifest` says what a hardware chord module holds; this module
-- | answers the question an app asks of it: *here is the chord I want — what
-- | do I set the module to?* Vetula maps a progression onto a module this way
-- | and auditions the result in software before anything is patched, so the
-- | answer has to be a panel setting (bank, slot, position, and the pitch the
-- | module's pitch input must carry), not just a chord name.
-- |
-- | ## What is playable
-- |
-- | Every entry of every slot of every bank, at each of the twelve
-- | transpositions the pitch input can give it: a `Placement`. For a `Keyed`
-- | bank the transposition is the key's tonic; for a `Rooted` one it is the
-- | chord's root. A real manifest holds a few hundred entries, so a few
-- | thousand placements — few enough to score every one rather than search.
-- |
-- | ## Scoring is Recognise's, turned round
-- |
-- | `Harmonia.Recognise` already knows how much each tone of a chord matters
-- | and how foreign an added note is, and the two questions are the same
-- | question: Recognise asks how well a chord TYPE explains some notes; this
-- | asks how well a PLAYABLE chord stands in for a target. So the target is
-- | read first (`best`), and its tones are weighted by `intervalWeight` for
-- | the reading's quality, by role from the reading's root:
-- |
-- | ```
-- |   score = (matchedWeight - missFactor * missingWeight) / targetWeight
-- |         - Σ extraCost(interval from the target's root)  -- notes it adds
-- |         + bass adjustment                                -- when the target has a bass
-- | ```
-- |
-- | A placement that plays the target note for note scores 1.0 (plus the
-- | bass bonus when a bass was asked for and given). Leaving out the fifth is
-- | cheap and leaving out the third is not, for the reason Recognise gives;
-- | adding a 9th is nearly free and adding a contradicting third is not. No
-- | prior: a placement is not competing to be a name, so how common its chord
-- | type is says nothing about whether it sounds like the target.
-- |
-- | A target Recognise cannot read (too few notes, or nothing like a chord)
-- | still gets an answer: its tones weigh equally, and added notes are priced
-- | from its bass, or its lowest pitch class when no bass is known.
-- |
-- | ## Ranking
-- |
-- | Exact first — the same pitch classes, and the same bass when the target
-- | names one — because an exact placement is the answer and everything else
-- | is a compromise. Then score. Then whether the placement has the target's
-- | root in its bass — the bass it named, or when it named none, the root of
-- | its reading — because a pitch-class set is ambiguous: Dm7 and F6 are the
-- | same four notes, and asked for Dm7 a module should offer its ii7 before
-- | its ♭VII6. Then voice-leading distance (`motionBetween` of the two close
-- | voicings), which separates compromises that score alike by how far the
-- | ear has to move. Then manifest order (bank, slot, entry as
-- | listed, transposition), so the ranking is the same on every call. There is
-- | no score floor: a module that cannot play the chord still has a nearest
-- | thing to play, and the app has to play something.
-- |
-- | ## A whole progression
-- |
-- | On the module the bank, the slot and (for a `Keyed` bank) the key are set
-- | once, and only the position moves from chord to chord. So the useful
-- | question for a progression is which ONE setting plays all of it best:
-- | `fitProgression` scores each setting by the sum of its best match for
-- | every chord.
-- |
-- | Pure `Prelude`/`Data.*` — no `Effect`, no FFI, no new dependency — so it
-- | compiles unchanged under the JS backend and purerl (Erlang).
module Harmonia.Fit
  ( Placement
  , placements
  , Match
  , fit
  , fitTop
  , Within
  , anywhere
  , fitWithin
  , Setting
  , fitProgression
  ) where

import Prelude

import Data.Array (concatMap, cons, filter, head, mapWithIndex, nub, null, range, sort, sortBy, take)
import Data.Foldable (elem, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Tuple (Tuple(..), snd)

import Harmonia.Chord (Chord(..))
import Harmonia.Manifest (Bank, Entry, Manifest, Slot, Transposes(..))
import Harmonia.Recognise
  ( Candidate(..)
  , Fit
  , Observation
  , Score(..)
  , Template(..)
  , best
  , candidateName
  , extraCost
  , intervalWeight
  , missFactor
  , observeWithBass
  , pitchClassName
  , rootBassBonus
  , scoreNumber
  )
import Harmonia.Voicing (Voicing, closeVoicing, motionBetween)

-- ---------------------------------------------------------------------------
-- Placement — one chord the module can play
-- ---------------------------------------------------------------------------

-- | One playable chord and the panel setting that reaches it.
-- |
-- | `transposition` is the pitch class the module's pitch input must set (the
-- | key's tonic for a `Keyed` bank, the chord's root for a `Rooted` one);
-- | `pitches` and `bass` are what then sounds, as absolute pitch classes; and
-- | `name` is Recognise's absolute name for that sound ("Dm7", "G7sus4",
-- | "Cmaj7sus4/B").
type Placement =
  { bank :: String
  , transposes :: Transposes
  , slot :: Int
  , slotName :: String
  , panel :: String
  , position :: Int
  , entryName :: String
  , transposition :: Int
  , pitches :: Array Int
  , bass :: Int
  , name :: String
  }

-- | An entry, read once at transposition 0. Naming costs a full recognition,
-- | so it is done once an entry and moved, not twelve times.
type Read =
  { bankOrdinal :: Int
  , bank :: Bank
  , slot :: Slot
  , entry :: Entry
  , reading :: Maybe Candidate
  }

-- | A placement with its place in manifest order, which is the last key of
-- | every ranking here (and how a setting finds its own placements).
type Indexed =
  { ordinal :: Int
  , bankOrdinal :: Int
  , placement :: Placement
  }

readEntries :: Manifest -> Array Read
readEntries manifest =
  concatMap identity
    ( mapWithIndex
        ( \bankOrdinal bank ->
            concatMap
              ( \slot ->
                  map
                    ( \entry ->
                        { bankOrdinal
                        , bank
                        , slot
                        , entry
                        , reading: best (observeWithBass entry.bass entry.intervals)
                        }
                    )
                    slot.entries
              )
              bank.slots
        )
        manifest.banks
    )

-- | The entry, moved up `transposition` semitones. The bass is folded into
-- | the pitches, as `observeWithBass` folds it — a bass note is a note.
place :: Int -> Read -> Placement
place transposition read =
  let
    shift pc = pmod (pc + transposition) 12
    pitches = normalise (map shift (cons read.entry.bass read.entry.intervals))
    bass = shift read.entry.bass
  in
    { bank: read.bank.name
    , transposes: read.bank.transposes
    , slot: read.slot.index
    , slotName: read.slot.name
    , panel: read.slot.panel
    , position: read.entry.position
    , entryName: read.entry.name
    , transposition
    , pitches
    , bass
    , name: placementName transposition read
    }

-- | Recognise's name for the entry at 0, moved with it. Scores do not depend
-- | on where a chord sits, so a reading moved is a reading exactly as good
-- | where it lands; for a symmetric chord (a °7, an augmented triad) it may
-- | name a different, equally good root from the one `best` would pick there.
-- | An entry Recognise cannot read is named by the manifest: "ii7 in C" for a
-- | keyed table, "maj7 on D" for a rooted one.
placementName :: Int -> Read -> String
placementName transposition read = case read.reading of
  Just (Candidate c) ->
    candidateName
      ( Candidate
          c
            { root = pmod (c.root + transposition) 12
            , bass = map (\b -> pmod (b + transposition) 12) c.bass
            }
      )
  Nothing -> case read.bank.transposes of
    Keyed -> read.entry.name <> " in " <> pitchClassName transposition
    Rooted -> read.entry.name <> " on " <> pitchClassName transposition

indexed :: Manifest -> Array Indexed
indexed manifest =
  mapWithIndex
    (\ordinal (Tuple bankOrdinal placement) -> { ordinal, bankOrdinal, placement })
    ( concatMap
        (\read -> map (\t -> Tuple read.bankOrdinal (place t read)) (range 0 11))
        (readEntries manifest)
    )

-- | Every chord the manifest can play: each entry at each of the twelve
-- | transpositions, in manifest order (bank, slot, entry, transposition).
placements :: Manifest -> Array Placement
placements = map _.placement <<< indexed

-- ---------------------------------------------------------------------------
-- Match — a placement scored against a target
-- ---------------------------------------------------------------------------

-- | A placement, and how near it comes to the target. `fit` is the breakdown,
-- | from the target's side: `matched` are target tones the placement plays,
-- | `missing` target tones it does not, `extra` notes it adds. `exact`: no
-- | missing, no extra, and the target's bass in the bass when it named one.
-- | `bassAgrees`: the placement's bass is the target's bass, or, when the
-- | target named none, the root of its reading. `motion` is the semitone
-- | distance between the two close voicings.
type Match =
  { placement :: Placement
  , score :: Score
  , exact :: Boolean
  , bassAgrees :: Boolean
  , fit :: Fit
  , motion :: Int
  }

-- | The target, read once: how much each of its tones is worth, what an
-- | added note costs, and where its close voicing sits.
type Target =
  { pitches :: Array Int
  , bass :: Maybe Int
  , impliedBass :: Maybe Int
  , weightAt :: Int -> Number
  , extraAt :: Int -> Number
  , voicing :: Voicing
  }

prepare :: Observation -> Target
prepare observation =
  let
    pitches = normalise (maybe observation.pitches (\b -> cons b observation.pitches) observation.bass)
    reading = best observation
    reference = case reading of
      Just (Candidate c) -> c.root
      Nothing -> fromMaybe 0 (case observation.bass of
        Just b -> Just b
        Nothing -> head pitches)
    weightAt = case reading of
      Just (Candidate c) ->
        let
          Template t = c.template
        in
          \pc -> intervalWeight t.quality (pmod (pc - c.root) 12)
      Nothing -> const 1.0
  in
    { pitches
    , bass: map (\b -> pmod b 12) observation.bass
    , impliedBass: case observation.bass of
        Just b -> Just (pmod b 12)
        Nothing -> map (\(Candidate c) -> c.root) reading
    , weightAt
    , extraAt: \pc -> extraCost (pmod (pc - reference) 12)
    , voicing: closeVoicing { centre: 4 } (Chord pitches)
    }

-- | How much of a missing tone's weight is charged: Recognise's `missFactor`,
-- | for Recognise's reason — and here a second one, that a chord module
-- | dropping a tone still sounds like the chord far more often than one
-- | adding a foreign note does.
-- |
-- | The bass the target asked for, in the bass, earns Recognise's
-- | `rootBassBonus`, the same size for the same reason (it settles a tie, it
-- | never outweighs a note).
bassMatchBonus :: Number
bassMatchBonus = rootBassBonus

-- | Some other note in the bass. Small, because a target bass the placement
-- | does not play at all is already charged as a missing tone; this only
-- | prices playing it in the wrong place. Smaller than the cheapest added
-- | note (0.15) plus the bonus, so the right notes in the wrong inversion
-- | still beat a wrong note over the right bass.
bassMismatchCost :: Number
bassMismatchCost = 0.05

scoreAgainst :: Target -> Placement -> Match
scoreAgainst target placement =
  let
    matched = filter (\pc -> pc `elem` placement.pitches) target.pitches
    missing = filter (\pc -> not (pc `elem` placement.pitches)) target.pitches
    extra = filter (\pc -> not (pc `elem` target.pitches)) placement.pitches

    weigh = sum <<< map target.weightAt
    targetWeight = weigh target.pitches

    fitPart =
      if targetWeight <= 0.0 then 0.0
      else (weigh matched - missFactor * weigh missing) / targetWeight

    extraWeight = sum (map target.extraAt extra)

    bassAgrees = maybe true (_ == placement.bass) target.bass

    bassAdjustment = case target.bass of
      Nothing -> 0.0
      Just _
        | bassAgrees -> bassMatchBonus
        | otherwise -> negate bassMismatchCost
  in
    { placement
    , score: Score (fitPart - extraWeight + bassAdjustment)
    , exact: null missing && null extra && bassAgrees
    , bassAgrees: maybe false (_ == placement.bass) target.impliedBass
    , fit: { matched, missing, extra }
    , motion: motionBetween target.voicing (closeVoicing { centre: 4 } (Chord placement.pitches))
    }

-- | Exact first, then score, then the root in the bass, then motion, then
-- | manifest order.
byRank :: Tuple Int Match -> Tuple Int Match -> Ordering
byRank (Tuple i a) (Tuple j b) =
  compare b.exact a.exact
    <> compare b.score a.score
    <> compare b.bassAgrees a.bassAgrees
    <> compare a.motion b.motion
    <> compare i j

rank :: Target -> Array Indexed -> Array Match
rank target =
  map snd <<< sortBy byRank <<< map (\x -> Tuple x.ordinal (scoreAgainst target x.placement))

-- ---------------------------------------------------------------------------
-- fit
-- ---------------------------------------------------------------------------

-- | **The module's chords, nearest first.** Every placement, ranked against
-- | the observation; empty when the observation has no pitches.
fit :: Manifest -> Observation -> Array Match
fit = fitWithin anywhere

fitTop :: Int -> Manifest -> Observation -> Array Match
fitTop n manifest =
  let
    near = fit manifest
  in
    take n <<< near

-- | What is already set on the panel. On the module the bank, slot and key
-- | (or root) are chosen once and only the position moves per chord, so an
-- | app placing one chord of a progression usually wants the answer within
-- | what is already set. `Nothing` leaves that control free.
type Within =
  { bank :: Maybe String
  , slot :: Maybe Int
  , transposition :: Maybe Int
  }

-- | Nothing set: anywhere on the module.
anywhere :: Within
anywhere = { bank: Nothing, slot: Nothing, transposition: Nothing }

-- | `fit`, restricted to the placements `within` allows.
-- |
-- | Reading the manifest (naming every entry) costs far more than ranking it,
-- | so it is done once a partial application: `let near = fit manifest` and
-- | then `near` per chord reads the module once, not once a chord.
fitWithin :: Within -> Manifest -> Observation -> Array Match
fitWithin within manifest =
  let
    allowed = filter (allows within <<< _.placement) (indexed manifest)
  in
    \observation ->
      if null observation.pitches && not (isJust observation.bass) then []
      else rank (prepare observation) allowed

allows :: Within -> Placement -> Boolean
allows within placement =
  maybe true (_ == placement.bank) within.bank
    && maybe true (_ == placement.slot) within.slot
    && maybe true (\t -> pmod t 12 == placement.transposition) within.transposition

-- ---------------------------------------------------------------------------
-- fitProgression
-- ---------------------------------------------------------------------------

-- | One setting of the module — bank, slot, transposition — and how well it
-- | plays a whole progression. `matches` is parallel to the progression:
-- | each chord's best match within this setting, `Nothing` for a chord with
-- | no pitches (a rest has nothing to fit). `score` is their sum, `inexact`
-- | how many are compromises, `motion` their summed distance from the target.
type Setting =
  { bank :: String
  , transposes :: Transposes
  , slot :: Int
  , slotName :: String
  , panel :: String
  , transposition :: Int
  , score :: Score
  , inexact :: Int
  , motion :: Int
  , matches :: Array (Maybe Match)
  }

-- | **The settings that play a whole progression, best first**: highest
-- | total score, then fewest inexact chords, then least total motion, then
-- | manifest order. Every non-empty slot at every transposition is a setting.
fitProgression :: Manifest -> Array Observation -> Array Setting
fitProgression manifest progression =
  map snd (sortBy bySetting (mapWithIndex Tuple (concatMap settingsOf groups)))
  where
  every = indexed manifest

  targets = map (\o -> if null o.pitches && not (isJust o.bass) then Nothing else Just (prepare o)) progression

  -- one group a non-empty slot of a bank, in manifest order
  groups =
    concatMap identity
      ( mapWithIndex
          (\bankOrdinal bank -> map (\slot -> { bankOrdinal, bank, slot }) (filter (not <<< null <<< _.entries) bank.slots))
          manifest.banks
      )

  settingsOf group = map (settingAt group) (range 0 11)

  settingAt group t =
    let
      own =
        filter
          (\x -> x.bankOrdinal == group.bankOrdinal && x.placement.slot == group.slot.index && x.placement.transposition == t)
          every
      matches = map (\target -> target >>= \tg -> head (rank tg own)) targets
      played = concatMap (maybe [] pure) matches
    in
      { bank: group.bank.name
      , transposes: group.bank.transposes
      , slot: group.slot.index
      , slotName: group.slot.name
      , panel: group.slot.panel
      , transposition: t
      , score: Score (sum (map (scoreNumber <<< _.score) played))
      , inexact: sum (map (\m -> if m.exact then 0 else 1) played)
      , motion: sum (map _.motion played)
      , matches
      }

  bySetting (Tuple i a) (Tuple j b) =
    compare b.score a.score
      <> compare a.inexact b.inexact
      <> compare a.motion b.motion
      <> compare i j

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

normalise :: Array Int -> Array Int
normalise = nub <<< sort <<< map (\pc -> pmod pc 12)

-- | Positive modulo, backend-stable (the same reason `Harmonia.PitchSet` has
-- | its own).
pmod :: Int -> Int -> Int
pmod a m = ((a `mod` m) + m) `mod` m
