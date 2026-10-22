-- | Goldens for `Harmonia.Fit`: the nearest chords a module can play.
-- |
-- | The test module is built from harmonia's own vocabulary, so every
-- | expected value can be worked out by hand from `realize`: a keyed bank
-- | holding McMullen's Yellow table realized at tonic C in five modes (one
-- | slot a mode), and a small rooted bank of five chord types on root C.
-- |
-- | One fact about Yellow drives several expectations below: its chords have
-- | FIXED qualities and only their roots move with the mode. So any mode
-- | whose II, V and I sit where Ionian's do (Dorian, Mixolydian, Aeolian)
-- | plays ii7, V7 and Imaj7 exactly as Ionian does, and ties between them
-- | are settled by manifest order, not by anything musical.
module Test.FitSpec
  ( runFitTests
  ) where

import Prelude

import Data.Array (all, drop, filter, head, length, mapWithIndex, nub, nubByEq, take, zip)
import Data.Int (round)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Harmonia.Chord (Chord(..), Mode(..), chordBass, chordRoot, mcmullenYellow, mcmullenYellowNames, realize)
import Harmonia.Fit (Match, fit, fitProgression, fitTop, fitWithin, placements)
import Harmonia.Manifest (Entry, Manifest, Slot, Transposes(..))
import Harmonia.Modules.PlaitsMcMullen as PlaitsMcMullen
import Harmonia.Recognise (observe, observeWithBass, scoreNumber)
import Test.Assert (assertEqual')

yellowModes :: Array Mode
yellowModes = [ Ionian, Dorian, Phrygian, Mixolydian, Aeolian ]

yellowSlot :: Int -> Mode -> Slot
yellowSlot index mode =
  { index
  , name: show mode
  , panel: "yellow LED " <> show (index + 1)
  , entries: mapWithIndex entryOf (zip mcmullenYellow mcmullenYellowNames)
  }
  where
  key = { tonic: 0, mode }
  entryOf position (Tuple chord name) =
    let
      Chord intervals = realize key chord
    in
      { position, name, intervals, root: chordRoot key chord, bass: chordBass key chord, voicing: Nothing }

rootedEntry :: Int -> String -> Array Int -> Entry
rootedEntry position name intervals = { position, name, intervals, root: 0, bass: 0, voicing: Nothing }

testManifest :: Manifest
testManifest =
  { firmware: "test"
  , moduleName: "Test module"
  , maxNotes: 6
  , pitch: "V/oct"
  , position: "knob"
  , styles: [ "close" ]
  , voicing: "close"
  , banks:
      [ { name: "Yellow", transposes: Keyed, slots: mapWithIndex yellowSlot yellowModes }
      , { name: "Jazz"
        , transposes: Rooted
        , slots:
            [ { index: 0
              , name: "jazz"
              , panel: "jazz"
              , entries:
                  [ rootedEntry 0 "maj7" [ 0, 4, 7, 11 ]
                  , rootedEntry 1 "m7" [ 0, 3, 7, 10 ]
                  , rootedEntry 2 "7" [ 0, 4, 7, 10 ]
                  , rootedEntry 3 "6" [ 0, 4, 7, 9 ]
                  , rootedEntry 4 "13" [ 0, 2, 4, 9, 10 ]
                  ]
              }
            ]
        }
      ]
  }

-- | Where a match sits on the panel, and whether it is exact.
type Where = { bank :: String, slot :: Int, position :: Int, transposition :: Int, exact :: Boolean }

whereOf :: Match -> Where
whereOf m =
  { bank: m.placement.bank
  , slot: m.placement.slot
  , position: m.placement.position
  , transposition: m.placement.transposition
  , exact: m.exact
  }

runFitTests :: Effect Unit
runFitTests = do
  log ""
  log "--- Harmonia — fitting chords to a module (golden) ---"

  -- 18 Yellow entries × 5 modes + 5 rooted, twelve transpositions each
  assertEqual' "  every entry at every transposition"
    { actual: length (placements testManifest), expected: (18 * 5 + 5) * 12 }

  -- Dm7, no bass. Its reading is Dm7, so the placements with D in the bass
  -- lead: Yellow's ii7 (position 15) at tonic C in Ionian, Dorian,
  -- Mixolydian and Aeolian, and at tonic C♯ in Phrygian (whose II is a
  -- semitone up), in slot order; then the rooted m7 at root D. All six are
  -- exact. Yellow's ♭VII6 at tonic G is F6 — the same four notes, also exact
  -- — and comes next, behind them only because its bass is F.
  let dm7 = fitTop 7 testManifest (observe [ 2, 5, 9, 0 ])
  assertEqual' "  Dm7 → Yellow ii7 at tonic C, first"
    { actual: map whereOf (head dm7)
    , expected: Just { bank: "Yellow", slot: 0, position: 15, transposition: 0, exact: true }
    }
  assertEqual' "  Dm7 → the five Yellow ii7s, then the rooted m7 at D, then F6"
    { actual: map (\m -> { name: m.placement.name, slot: m.placement.slot, transposition: m.placement.transposition, exact: m.exact, bassAgrees: m.bassAgrees }) dm7
    , expected:
        [ { name: "Dm7", slot: 0, transposition: 0, exact: true, bassAgrees: true }
        , { name: "Dm7", slot: 1, transposition: 0, exact: true, bassAgrees: true }
        , { name: "Dm7", slot: 2, transposition: 1, exact: true, bassAgrees: true }
        , { name: "Dm7", slot: 3, transposition: 0, exact: true, bassAgrees: true }
        , { name: "Dm7", slot: 4, transposition: 0, exact: true, bassAgrees: true }
        , { name: "Dm7", slot: 0, transposition: 2, exact: true, bassAgrees: true }
        , { name: "F6", slot: 0, transposition: 7, exact: true, bassAgrees: false }
        ]
    }
  assertEqual' "  the rooted match is the m7 entry, at root D"
    { actual: map (\m -> { bank: m.placement.bank, position: m.placement.position }) (take 1 (fitWithin { bank: Just "Jazz", slot: Nothing, transposition: Nothing } testManifest (observe [ 2, 5, 9, 0 ])))
    , expected: [ { bank: "Jazz", position: 1 } ]
    }

  -- C9 (C E G B♭ D) is on neither bank. Read as C9 its tones weigh root 3.0,
  -- third 2.5, fifth 1.0, ♭7 1.8, 9th 1.2 = 9.5. The near misses, by distinct
  -- sound:
  --   C7      drops the 9th:          (8.3 - 0.7×1.2) / 9.5           = 0.785
  --   C13     drops the 5th, adds 13: (8.5 - 0.7×1.0) / 9.5 - 0.15    = 0.671
  --   Gm(add11) (Yellow v11 at C, G B♭ C D) drops the third:
  --                                   (7.0 - 0.7×2.5) / 9.5           = 0.553
  --   Gm6     (Yellow iv6 at tonic D, G B♭ D E) drops the root:
  --                                   (6.5 - 0.7×3.0) / 9.5           = 0.463
  -- The ordering is the claim: a lost colour tone, then a lost fifth paid
  -- for with a cheap 13th, then the third, then the root.
  let c9 = fit testManifest (observe [ 0, 4, 7, 10, 2 ])
  assertEqual' "  C9 → C7, C13, Gm(add11), Gm6"
    { actual: take 4 (nub (map _.placement.pitches c9))
    , expected: [ [ 0, 4, 7, 10 ], [ 0, 2, 4, 9, 10 ], [ 0, 2, 7, 10 ], [ 2, 4, 7, 10 ] ]
    }
  assertEqual' "  C9 → nothing exact, and the scores as worked"
    { actual: map (\m -> { exact: m.exact, score: thousandths m }) (take 4 (nubByPitches c9))
    , expected:
        [ { exact: false, score: 785 }, { exact: false, score: 671 }
        , { exact: false, score: 553 }, { exact: false, score: 463 } ]
    }
  assertEqual' "  C9's best C7 is Yellow V7 at tonic F, missing only D"
    { actual: map (\m -> { where: whereOf m, fit: m.fit }) (head c9)
    , expected: Just
        { where: { bank: "Yellow", slot: 0, position: 10, transposition: 5, exact: false }
        , fit: { matched: [ 0, 4, 7, 10 ], missing: [ 2 ], extra: [] }
        }
    }

  -- The bass settles A C E G. Over A it is Am7: exact on Yellow ii7 at
  -- tonic G (position 15); C6 is the same notes with the wrong bass, so it
  -- scores 1.0 - 0.05 = 0.95 and is the first compromise. Over C the two
  -- swap: C6 is Yellow ♭VII6 at tonic D (position 2).
  let overA = fit testManifest (observeWithBass 9 [ 9, 0, 4, 7 ])
      overC = fit testManifest (observeWithBass 0 [ 9, 0, 4, 7 ])
      firstInexact = head <<< filter (not <<< _.exact)
  assertEqual' "  A C E G over A → Am7, Yellow ii7 at tonic G"
    { actual: map (\m -> { name: m.placement.name, bass: m.placement.bass, where: whereOf m }) (head overA)
    , expected: Just { name: "Am7", bass: 9, where: { bank: "Yellow", slot: 0, position: 15, transposition: 7, exact: true } }
    }
  assertEqual' "  over A, the first compromise is C6 at 0.95"
    { actual: map (\m -> { name: m.placement.name, score: thousandths m }) (firstInexact overA)
    , expected: Just { name: "C6", score: 950 }
    }
  assertEqual' "  A C E G over C → C6, Yellow ♭VII6 at tonic D"
    { actual: map (\m -> { name: m.placement.name, bass: m.placement.bass, where: whereOf m }) (head overC)
    , expected: Just { name: "C6", bass: 0, where: { bank: "Yellow", slot: 0, position: 2, transposition: 2, exact: true } }
    }
  assertEqual' "  over C, the first compromise is Am7"
    { actual: map (_.placement.name) (firstInexact overC), expected: Just "Am7" }

  -- Within: what is set on the panel is respected, and nothing else moves.
  -- In Yellow Phrygian at C nothing plays Dm7; the nearest is V7sus4
  -- (G C D F), which keeps D F C and loses only the fifth, adding the 11th
  -- G: (7.3 - 0.7×1.0) / 8.3 - 0.18 = 0.615.
  let jazzOnly = fitWithin { bank: Just "Jazz", slot: Nothing, transposition: Nothing } testManifest (observe [ 2, 5, 9, 0 ])
      phrygianC = fitWithin { bank: Just "Yellow", slot: Just 2, transposition: Just 0 } testManifest (observe [ 2, 5, 9, 0 ])
  assertEqual' "  within a bank: only its placements, all twelve transpositions"
    { actual: { count: length jazzOnly, banks: nub (map _.placement.bank jazzOnly) }
    , expected: { count: 5 * 12, banks: [ "Jazz" ] }
    }
  assertEqual' "  within a slot and a key: its 18 entries, the position the only freedom"
    { actual: { count: length phrygianC, slots: nub (map (\m -> Tuple m.placement.slot m.placement.transposition) phrygianC) }
    , expected: { count: 18, slots: [ Tuple 2 0 ] }
    }
  assertEqual' "  Dm7 in Yellow Phrygian at C → V7sus4, inexact"
    { actual: map (\m -> { name: m.placement.name, position: m.placement.position, exact: m.exact, score: thousandths m, fit: m.fit }) (head phrygianC)
    , expected: Just { name: "G7sus4", position: 17, exact: false, score: 615, fit: { matched: [ 0, 2, 5 ], missing: [ 9 ], extra: [ 7 ] } }
    }
  assertEqual' "  a transposition is a pitch class: 12 is 0"
    { actual: fitWithin { bank: Nothing, slot: Nothing, transposition: Just 12 } testManifest (observe [ 7, 11, 2, 5 ])
    , expected: fitWithin { bank: Nothing, slot: Nothing, transposition: Just 0 } testManifest (observe [ 7, 11, 2, 5 ])
    }

  -- ii–V–I in C. Yellow at tonic C plays all three exactly from one setting
  -- (positions 15, 10, 12) — in Ionian, and equally in Dorian, Mixolydian
  -- and Aeolian, whose II, V and I sit where Ionian's do; slot order puts
  -- Ionian first. Phrygian (II a semitone low) cannot, and no single root
  -- of the rooted bank can play three roots.
  let cadence = [ observe [ 2, 5, 9, 0 ], observe [ 7, 11, 2, 5 ], observe [ 0, 4, 7, 11 ] ]
      settings = fitProgression testManifest cadence
      summary s = { bank: s.bank, slot: s.slot, transposition: s.transposition, inexact: s.inexact, positions: map (map _.placement.position) s.matches }
  assertEqual' "  one setting a non-empty slot and a transposition"
    { actual: length settings, expected: (5 + 1) * 12 }
  assertEqual' "  ii–V–I → Yellow Ionian at C, all exact, then the modes that agree"
    { actual: map summary (take 4 settings)
    , expected:
        [ { bank: "Yellow", slot: 0, transposition: 0, inexact: 0, positions: [ Just 15, Just 10, Just 12 ] }
        , { bank: "Yellow", slot: 1, transposition: 0, inexact: 0, positions: [ Just 15, Just 10, Just 12 ] }
        , { bank: "Yellow", slot: 3, transposition: 0, inexact: 0, positions: [ Just 15, Just 10, Just 12 ] }
        , { bank: "Yellow", slot: 4, transposition: 0, inexact: 0, positions: [ Just 15, Just 10, Just 12 ] }
        ]
    }
  assertEqual' "  …and a perfect score of 3.0, which nothing after them reaches"
    { actual: { first: map (\s -> scoreNumber s.score) (head settings), fifthExact: map (\s -> s.inexact == 0) (head (drop 4 settings)) }
    , expected: { first: Just 3.0, fifthExact: Just false }
    }
  assertEqual' "  a rest has nothing to fit, and keeps its place"
    { actual: map (\s -> map (map _.placement.position) s.matches) (head (fitProgression testManifest [ observe [ 2, 5, 9, 0 ], observe [], observe [ 0, 4, 7, 11 ] ]))
    , expected: Just [ Just 15, Nothing, Just 12 ]
    }
  assertEqual' "  nothing to fit, nothing returned"
    { actual: length (fit testManifest (observe [])), expected: 0 }

  -- Deterministic: the same question, the same answer, in the same order.
  assertEqual' "  fit is deterministic"
    { actual: fit testManifest (observe [ 0, 4, 7, 10, 2 ]), expected: fit testManifest (observe [ 0, 4, 7, 10, 2 ]) }
  assertEqual' "  fitProgression is deterministic"
    { actual: fitProgression testManifest cadence, expected: fitProgression testManifest cadence }
  assertEqual' "  every placement of the module is named"
    { actual: all (\p -> p.name /= "") (placements testManifest), expected: true }

  -- The real thing: the McMullen Plaits manifest, the one the firmware's
  -- tables are generated from. The two chords the jazz bank exists for come
  -- back exact, on the bank and position the module plays them.
  let plaits = PlaitsMcMullen.manifest
      firstOf m = map (\x -> { bank: x.placement.bank, position: x.placement.position, transposition: x.placement.transposition, exact: x.exact }) (head m)
  assertEqual' "  McMullen Plaits: every entry at every transposition"
    { actual: length (placements plaits), expected: (16 * 18 + 20) * 12 }
  assertEqual' "  McMullen Plaits: D13 (D F# C E B) → jazz 13, root D"
    { actual: firstOf (fit plaits (observeWithBass 2 [ 2, 6, 0, 4, 11 ]))
    , expected: Just { bank: "Jazz", position: 11, transposition: 2, exact: true }
    }
  assertEqual' "  McMullen Plaits: C mM9 (C E♭ G B D) → jazz mM9, root C"
    { actual: firstOf (fit plaits (observeWithBass 0 [ 0, 3, 7, 11, 2 ]))
    , expected: Just { bank: "Jazz", position: 2, transposition: 0, exact: true }
    }
  assertEqual' "  McMullen Plaits: ii–V–I in C → one Yellow setting at tonic C, all exact"
    { actual: map (\s -> { bank: s.bank, transposition: s.transposition, inexact: s.inexact }) (head (fitProgression plaits cadence))
    , expected: Just { bank: "Yellow", transposition: 0, inexact: 0 }
    }

  log "fit goldens: ok"

-- | A score in thousandths, rounded: the worked values above are to three
-- | places, and comparing Numbers exactly would test float arithmetic.
thousandths :: Match -> Int
thousandths m = round (scoreNumber m.score * 1000.0)

-- | The first match of each distinct sound.
nubByPitches :: Array Match -> Array Match
nubByPitches = nubByEq (\a b -> a.placement.pitches == b.placement.pitches)
