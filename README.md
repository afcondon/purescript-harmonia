# harmonia

**Functional-harmony recipes and voice leading for PureScript.**

Describe a chord by what it *means* — a scale degree, a quality, some tensions,
maybe a borrowed mode — and `harmonia` resolves it against a key into pitch
classes, lifts it to concrete MIDI, and threads a whole progression together by
smallest motion. Small pure modules, no `Effect`, no FFI, dependencies
limited to `prelude` / `arrays` / `foldable-traversable` / `maybe` / `tuples` —
so the same code compiles unchanged under the JavaScript backend **and**
[purerl](https://github.com/purerl/purescript) (Erlang).

It is the reusable core extracted from a live-coding music stack, where it had
been vendored verbatim across four projects.

```
DegreeChord ──realize──▶ Chord ──closeVoicing──▶ Voicing ──voiceLead──▶ Voicing ──▶ …
 (a recipe)            (pitch-class set)        (sorted MIDI)         (least motion)
   what it means          which notes            where they sit       how they move
            ◀─recognise──┘
      ranked, named readings of a noisy set of pitch classes
```

## Install

```
spago install harmonia
```

## Quick start

```purescript
import Harmonia.Chord (Numeral(..), Quality(..), cMajorKey, deg, realize)
import Harmonia.Voicing (closeVoicing, play)

-- A ii–V–I, as recipes:
cadence = [ deg II Min7 [], deg V Dom7 [], deg I Maj7 [] ]

-- Resolve one chord to its pitch-class set (0..11):
realize cMajorKey (deg V Dom7 [])         -- Chord [2, 5, 7, 11]   (G B D F)

-- Voice-lead the whole progression from a close voicing:
play cMajorKey identity cadence            -- Array Voicing, each near the last
```

Realizing each chord, then taking a close voicing:

```
chord   pitch classes   close voicing
ii7     C D F A         C4 D4 F4 A4
V7      D F G B         D4 F4 G4 B4
Imaj7   C E G B         C4 E4 G4 B4
```

## Voice leading is the point

`play` (and the `voiceLead` underneath it) move from each chord to the next by
the *least total semitone motion* — common tones stay on the same MIDI note,
everything else takes the nearest octave. The same ii–V–I, voice-led:

```
chord   voicing (common tones stay put)
ii7     C4 D4 F4 A4
V7      B3 D4 F4 G4      ← F4 held; A→G, C→B, D stays
Imaj7   B3 C4 E4 G4      ← B3 and G4 held
```

`enumerateVoicings` exposes the whole ranked field (every candidate paired with
its motion score, smallest first), not just the winner — useful when you want to
*offer* voice-leading choices rather than pick one.

## The recipe vocabulary — `Harmonia.Chord`

A `DegreeChord` is scale-degree-relative, so a progression transposes by
changing one `Key`:

| Piece | What it is |
|---|---|
| `Numeral` | `I`…`VII` — scale-degree position |
| `Quality` | `Maj` `Min` `Dim` `Aug` + sevenths (`Maj7` `Min7` `Dom7` `HalfDim` `FullyDim` `MinMaj7`) |
| `Tension` | `Add` / `Sharp` / `Flat` / `Sus` / `NoFifth` / `NoThird` — absolute-interval semantics |
| `Mode` | the church modes, harmonic & melodic minor and *their* modes, plus `Custom [Int]` |
| `DegreeChord` | a recipe — built with `deg`, refined with `slashed` and `borrow` |
| `realize` | `Key -> DegreeChord -> Chord` — the one reduction to a pitch-class set |

```purescript
-- "VII major borrowed from Aeolian" — modal interchange, root drops B→Bb:
borrow Aeolian (deg VII Maj [Add 6])

-- "I maj7sus4 over its leading tone" — a slash bass:
slashed (deg I Maj7 [Sus 4]) VII
```

Tensions are absolute intervals from the root: `Add 7` is the *major* 7th (use
the `Min7` quality for a dominant-style flat 7), `Sharp 11` / `Flat 9` shift a
degree by a semitone, `Sus n` replaces the 3rd.

## The voicing layer — `Harmonia.Voicing`

A `Voicing` is a sorted-ascending array of MIDI notes. One lift in, then
everything composes:

| Function | Role |
|---|---|
| `closeVoicing { centre }` | `Chord -> Voicing` — the single lift to concrete pitch |
| `openTriad` `rootless` `drop2` `drop2and4` `quartal` `cluster` `spread` | `Voicing -> Voicing` strategies, composed with `<<<` |
| `Selector` + `takeChord` / `takeVoicing` | carve sub-chords (`TakeLow` / `TakeHigh` / `TakeRange` / `TakeIndices` / `TakeEvery` / `DropS`) |
| `voiceLead` | `Voicing -> Chord -> Voicing` — minimum-motion next voicing |
| `enumerateVoicings` | every candidate, ranked by motion |
| `play` / `playFrom` | realize + voice-lead a whole `Progression` |

```purescript
-- Strategies compose like any function:
(rootless <<< drop2) (closeVoicing { centre: 4 } cmaj7)
```

## A worked example — McMullen's "Yellow"

`mcmullenYellow` is Joe McMullen's 18-chord table (see [References](#references))
encoded as recipes, with `mcmullenYellowNames` for labels, golden-tested against
C major. In McMullen's scheme the *key* is fixed and each step picks a *scale
position*, so the chord root walks as you move through the table — exactly what
`realize` + `play` reproduce below:

```
#   name        pitch classes     voicing
1   iv6/9       C D F G G#        C4 D4 F4 G4 G#4
2   iiø         C D G G#          C4 D4 G4 G#4
3   ♭VII6       D F G A#          A#3 D4 F4 G4
…
13  Imaj7       C E G B           C3 E3 G3 B3
14  vi9         C E G A B         C3 E3 G3 A3 B3
15  IVmaj9      C E F G A         C3 E3 F3 G3 A3
16  ii7         C D F A           C3 D3 F3 A3
17  Imaj7/7     C F G B           B2 C3 F3 G3
18  V7sus4      C D F G           C3 D3 F3 G3
```

The full tour is a runnable program:

```
spago run -p harmonia-example
```

## Quantisation — `Harmonia.PitchSet` & `Harmonia.Quantise`

A `PitchSet` is a quantisation target: literal semitone offsets from a root, with
an optional tiling `period`. It has two readings — `realize` maps an *index* to a
pitch (a scale is the degenerate octave-periodic set), and `quantiseNearest` snaps
a *pitch* to the nearest member, register following the input. After the
quantisation options Jason Lim built into the Instruo Dáil, three orthogonal axes:

- **pure vs extended** — `chord [0,4,7]` tiles every octave (all D's are the 9th);
  `extendedChord root offsets octaves` spans multiple octaves, so a 9th an octave
  up is a member but a home-octave D is not.
- **nearest vs equal** — `quantiseNearest` snaps a pitch by true pitch distance;
  `quantiseEqual` divides an input range into equal slots per degree, ignoring the
  degrees' pitch spacing.

Where does the 9th live? (`extendedChord 60 [0,4,7,14] 2`, a two-octave span):

```
input   pure add9   extended add9
D4      D4          E4      ← a home-octave D has no 9th here; snaps to E
A#4     C5          G4
B4      C5          D5
D5      D5          D5      ← the 9th, an octave up, is a member
```

Nearest vs equal over an uneven scale (C pentatonic, gaps 2-2-3-2-3):

```
NEAREST  chromatic → nearest tone       EQUAL  knob 0-255 → even slots
  D#4 → E4    F4 → E4    B4 → C5           0→C4   64→E4   128→C5   192→E5   255→A5
```

## The voice pipeline — `Harmonia.Voice`

`Harmonia.Voice` composes the two quantiser modes into the two-stage pipeline an
index-driven instrument uses to turn a raw control knob into a sounding pitch
(the shape reef's Odonus voice ports onto):

```purescript
home ctx knob        = quantiseEqual ctx.scale ctx.span ctx.knobMax knob      -- q1: a scale tone
voiceLabel ctx knob  = quantiseNearest ctx.activeSet (home ctx knob)          -- the live knob label
voiceNote  ctx {knob, offset} =
  quantiseNearest ctx.activeSet (home ctx knob + offset) + ctx.globalOct      -- q2 + global octave
```

`home` (equal over a fixed scale) is the **stable melodic shape** — it does not
move when the harmony moves. `activeSet` (a firing chord, else the scale itself)
is the **constraint** that colours the melody at the very end. Two properties
follow from the quantiser laws, not from special cases: in simple mode
(`activeSet == scale`) the pipeline is transparent (`voiceLabel == home`), and the
register always follows the melody (`quantiseNearest` is local, so the chord
recolours in place). A spread of chromatic offsets over one home makes several
voices sound the whole chord — four voices at home C5, offsets `[-1,2,5,9]`, land
on `C5 E5 F5 A5`:

```
voice  offset  sounds  pc          shared home = C5
v1     -1      C5      C            (nearest-snap over spread
v2      2      E5      E             offsets, no special-casing —
v3      5      F5      F             the whole Fmaj7 falls out)
v4      9      A5      A
```

The full tour — all three axes plus the voice pipeline — is a runnable program
that prints worked tables to stdout:

```
spago run -p harmonia-example --main Example.Quantise
```

## Grades & blame — `Harmonia.Anchor` & `Harmonia.Graded`

The other layer answers a different question: *how much harmonic leverage does a
chord afford, and what happens when you ask it to do something its reading can't
support?* A chord that has been dragged out of its key, hand-entered, or caught
with no context is not an **illegal** state to be made unrepresentable — it is an
**expressive** one. So `harmonia` keeps it representable and makes the operations
honest about where their reading runs out.

An `Anchor` is a chord's *scale reading*, or its absence:

| Piece | What it is |
|---|---|
| `Located key dc` | a chord that knows where it sits — its `DegreeChord` recipe and `Key` |
| `Free` | pitches only; no scale to interpret against |
| `Grade` | `ShiftOnly < Keyed < Diatonic` — an ordinal ladder of leverage, *derived* by `classify`, never stored |
| `Op` | the closed set of verbs: `Shift` `Modulate` `Reflavour` `Substitute` |
| `permitted` | `Grade -> Array Op` — the nested capabilities each rung unlocks |

The grade is a judgment about the chord, and the operations nest — a `Diatonic`
chord can do everything a `Keyed` one can, and more:

```
grade        can do
ShiftOnly    Shift                                  -- no reading — only absolute motion
Keyed        Shift Modulate                         -- has a tonic, but foreign to it
Diatonic     Shift Modulate Reflavour Substitute    -- fully at home in its key
```

`Harmonia.Graded` turns that into two type classes. `Harmonic` gives every chord
a `grade` and an always-total `transpose` (the floor — pure semitone arithmetic,
never blames). `Reflavourable` adds `modulate` and `reflavour`, the operations
that *consult the reading* — and both are **total functions that return a
`Graded`**: a value plus any **blame** it accrued. Empty blame is a clean result;
non-empty blame means the listed positions were passed through untouched, each
tagged with *why* (`NoReading` for a `Free` chord, `Borrowed` for one foreign to
its key).

```purescript
import Harmonia.Chord (Mode(..), Numeral(..), Quality(..), borrow, cMajorKey, deg)
import Harmonia.Anchor (Anchor(..))
import Harmonia.Graded (reflavour, value, blame)

reflavour Aeolian (Located cMajorKey (deg II Min7 []))        -- clean: re-read in Aeolian
reflavour Aeolian (Located cMajorKey (borrow Aeolian (deg VI Maj [])))
  -- value = the chord, unchanged;  blame = [{ index: 0, reason: Borrowed }]
```

The design turns out to be a **fractal**: a `Phrase` (a sequence of readings) is
`Harmonic`/`Reflavourable` too — the same object one level up. Its grade is
*emergent* (the meet of its members), so a single borrowed chord drops the whole
phrase to what all of it can uniformly do, and reflavouring the phrase blames
exactly the positions where the reading stopped — the located spine moves, the
foreign chords pass through, and the blame list names the boundaries:

```
ii–V–I with a borrowed bVI, reflavoured to Aeolian:
  [C D F A]  |  [C D# G#]  |  [C E G B]      grade Keyed
  [C D F G#] |  [C D# G#]  |  [C D# G A#]    ⚠ blamed @1 Borrowed
             ↑ the spine reflavours          ↑ the borrow passes through
```

The blame *is* the leverage — it forces the caller to see the boundaries rather
than silently getting a mangled chord. Rendering the distinction (colour, greyed
buttons, a marked passed-through chord) is the caller's job; these modules only
say *what is true*, never *how to show it*. The full tour is runnable:

```
spago run -p harmonia-example --main Example.Anchor
```

## Going the other way — `Harmonia.Recognise`

`realize` turns a recipe into pitch classes. `Harmonia.Recognise` turns pitch
classes back into ranked, named readings — for a sampler workflow where somebody
strikes a chord, an onset detector cuts it out, a pitch estimator reports which
pitch classes are present and which one is in the bass, and the UI wants a
*suggested* name a human can accept or overtype.

Two facts shape it. The input is **noisy** — a chroma estimate over real audio
invents notes and loses others — so recognition is a scoring problem, never a
lookup. And a pitch-class set is **ambiguous even when perfect**: `{9,0,4,7}` is
Am7 and C6, exactly and equally. Several ranked readings is the correct answer,
not a failure; a known bass is what settles it.

```purescript
import Harmonia.Recognise (best, candidateName, observe, observeWithBass)

candidateName <$> best (observe          [9, 0, 4, 7])   -- Just "Am7"  (prior only)
candidateName <$> best (observeWithBass 0 [9, 0, 4, 7])  -- Just "C6"
candidateName <$> best (observeWithBass 4 [0, 4, 7, 11]) -- Just "Cmaj7/E"
candidateName <$> best (observe          [0, 4, 11])     -- Just "Cmaj7"  (fifth dropped)
```

Every reading carries a `Score` (so a caller can show confidence or set a
threshold) and a `Fit` — the tones matched, the tones missing, and the notes
nothing could explain. Scoring weights tones by ROLE: root and third identify a
chord, the seventh colours it, and the perfect fifth is nearly free, which is
exactly the note players drop and estimators miss. Unexplained notes are charged
by how foreign they are — a 9th over a triad is almost nothing, a contradicting
third is expensive.

`recogniseInKey` answers in the library's own vocabulary, returning an actual
`DegreeChord` (borrowing a parallel mode when the root needs it) so a reading
composes with `realize`, `Harmonia.Voicing` and `Harmonia.Anchor` instead of
dead-ending in a string:

```purescript
keyedChord <$> bestInKey cMajorKey (observeWithBass 7 [7, 11, 2, 5])
  -- Just (deg V Dom7 [])
```

The vocabulary is a fixed table of templates whose pitch classes are produced by
calling `realize` itself, so the recogniser cannot drift away from the thing it
inverts. The test suite makes that a property: realize every `DegreeChord` in a
108-chord corpus (McMullen Yellow, plus common chords across five keys and
modes, plus inversions), feed the pitch classes back, and look for the original.
**With a known bass all 108 rank first; with no bass at all 98 rank first and
none is ever lost** — the other ten are outranked by a reading that describes the
same notes just as well (a 6th chord *is* its relative minor 7th; a °7 has four
equal roots), and the test names every one rather than pretending otherwise.

## Voicing for an instrument — `Harmonia.Lead`

`play` suits a score: the strategy shapes the first chord and least motion
carries the rest. An instrument needs something else. Its style control has to
be audible on *every* chord, its table mixes three-, four- and five-note chords
(where `voiceLead` falls back to close position), and its register must not
drift. `Harmonia.Lead` fixes the candidates instead of searching for them: each
inversion of the close voicing, shaped by the style (`close` `drop2`
`drop2and4` `spread` `quartal` `cluster`), then moved by octaves until its
lowest note is in `[54, 66)`. `lead` only chooses among those, by
`motionBetween` from the last voicing, with the bass in the bass breaking ties.

```purescript
import Harmonia.Lead (Style(..), leadAll)

leadAll Drop2
  [ { chord: Chord [0, 2, 5, 9], bass: 2 }     -- ii7
  , { chord: Chord [2, 5, 7, 11], bass: 7 }    -- V7
  , { chord: Chord [0, 4, 7, 11], bass: 0 } ]  -- Imaj7
  -- D4 A4 C5 F5  ·  D4 G4 B4 F5  ·  C4 G4 B4 E5   (relative space, tonic at 60)
```

The tie-breaks are stated fully on purpose: a C++ firmware implements the same
algorithm and is golden-tested against this module note for note.

## Module tables — `Harmonia.Manifest` & `Harmonia.Modules`

A chord module's firmware holds a fixed vocabulary, and software that drives
the module has to know it exactly. A `Manifest` says what a module can play:
banks of slots of entries, each entry's pitch classes, root and bass, and
whether the pitch input moves the key (`Keyed`) or the root (`Rooted`).
`Harmonia.Modules.PlaitsMcMullen` is the first: McMullen's Yellow table
realized in sixteen modes, plus a twenty-chord Jazz bank, all produced by
`realize` rather than typed in.

`tools/module-tables` prints those values as the firmware's C header, its
host-test golden vectors (voiced by `Harmonia.Lead`), and a JSON manifest
(`tools/module-tables/manifests/`), so module, tests and software are built
from one table. See its README for the commands.

| Module | Role |
|---|---|
| `Harmonia.Lead` | instrument voicing: fixed candidates per style, chosen by motion |
| `Harmonia.Manifest` | the shape of a module's chord tables |
| `Harmonia.Modules.PlaitsMcMullen` | the Mica firmware's banks and manifest (Plaits, McMullen's tables) |

## Fitting chords to a module — `Harmonia.Fit`

A hardware chord module plays a fixed vocabulary, which `Harmonia.Manifest`
describes as data. `Harmonia.Fit` answers the question an app asks of it: *here
is the chord I want — what do I set the module to?* Every entry at each of the
twelve transpositions of the module's pitch input is a `Placement` (bank, slot,
position, and the pitch to set), and each is scored against the target with
Recognise's own weights: a lost fifth is cheap, a lost third is not, an added
9th is nearly free. Exact matches first, then score, then the target's root in
the bass (Dm7 and F6 are the same notes; asked for Dm7, offer the ii7), then
voice-leading distance.

```purescript
import Harmonia.Fit (fit, fitProgression)
import Harmonia.Recognise (observe)

-- yellow :: Manifest — McMullen's Yellow, one slot a mode, keyed
_.placement.name <$> head (fit yellow (observe [2, 5, 9, 0]))
  -- Just "Dm7": Ionian, position 15 (ii7), pitch input at C

-- which ONE setting plays all of ii–V–I?
head (fitProgression yellow [observe [2,5,9,0], observe [7,11,2,5], observe [0,4,7,11]])
  -- Ionian at C: positions 15, 10, 12, all exact
```

On the module the bank, slot and key are set once and only the position moves
per chord, so `fitWithin` answers inside what is already set, and
`fitProgression` ranks whole settings by how well one of them plays the lot.
There is no score floor — a module that cannot play the chord still has a
nearest thing to play.

## Relationship to the School of Music

`harmonia` is **complementary** to
[`purescript-school-of-music`](https://github.com/newlandsvalley/purescript-school-of-music)
(John Watson — [@newlandsvalley](https://github.com/newlandsvalley) — and his
port of the Haskell School of Music / Euterpea), not a competitor. PSoM models *time, performance and notation* — a `Music` algebra
with sequential (`:+:`) and parallel (`:=:`) composition, spelled pitches,
tempo, instruments, ABC and MIDI — but it has no functional-harmony or
voice-leading layer. `harmonia` is exactly that missing layer, one level below:
it answers *which notes form this chord and how to move between them*, leaving
*when they play* to a score algebra above. The two meet cleanly at one type — a
`Voicing` (sorted MIDI) maps directly onto a PSoM parallel stack of notes — so a
thin adapter could hand `harmonia`'s output to PSoM for notation and playback.

## References

- **Joe McMullen** — designer of the chord tables `mcmullenYellow` encodes.
  They are credited as "alt chord tables by Joe McMullen" in the alternative
  Mutable Instruments firmware below. They are not in stock Plaits, whose
  chord engine has Émilie Gillet's 11 chords, or Jon Butler's 17 when built
  with `JON_CHORDS`.
- **Lyle Mills** ([@lylepmills](https://github.com/lylepmills)) — alternative
  firmware for Mutable Instruments modules (Plaits, Rings, …) that ships
  McMullen's chord tables:
  [`lylepmills/eurorack` › `alt_firmwares`](https://github.com/lylepmills/eurorack/tree/master/alt_firmwares).
- **Mutable Instruments Plaits** — the module whose chord engine this vocabulary
  echoes:
  [documentation](https://pichenettes.github.io/mutable-instruments-documentation/modules/plaits/).
- **John Watson** ([@newlandsvalley](https://github.com/newlandsvalley)) —
  [`purescript-school-of-music`](https://github.com/newlandsvalley/purescript-school-of-music),
  the PureScript port of the Haskell School of Music; the score / notation layer
  that sits *above* `harmonia` (see above).
- **The Haskell School of Music** — Paul Hudak & Donya Quick, *The Haskell
  School of Music: From Signals to Symphonies* — the lineage behind PSoM's
  `Music` / Euterpea algebra.

## Develop

```
spago build              # the library
spago test               # golden tests (McMullen Yellow + voice leading)
spago run -p harmonia-example
(cd tools/module-tables && ./generate.sh)   # module tables + firmware copies
```

## License

MIT © Andrew Condon
