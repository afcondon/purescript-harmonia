# module-tables

Writes the chord tables Harmonia holds for hardware modules, so a module's
firmware, its host tests and any software that drives it are all built from
one value and cannot disagree.

For each firmware a `Harmonia.Modules.<Name>` module in the library holds the
tables as data together with a `Harmonia.Manifest`. This tool only prints
those values and decides where the files go.

## McMullen Plaits

The McMullen build of Mutable Instruments Plaits
(`Harmonia.Modules.PlaitsMcMullen`): every entry produced by `realize`, never
typed in, and voiced at play time by the firmware's port of `Harmonia.Lead`
(so each manifest entry has `"voicing": null`). Its outputs:

| Flag | File | What it is |
|---|---|---|
| `--tables` | `mcmullen_tables.h` | the Yellow bank (18 chords in each of 16 modes) and the Jazz bank (20), as C |
| `--candidates` | `mcmullen_candidates.h` | `Harmonia.Lead.candidates` for every chord of every slot in every style, so the firmware only chooses among them |
| `--golden` | `mcmullen_golden.h` | host-test vectors: walks over every slot and style, voiced by `Harmonia.Lead`, that the firmware's C++ voicer must reproduce note for note |
| `--json` | `plaits-mcmullen.json` | the manifest, for readers that are not PureScript |

## Rings Chords

The Rings Chords build of Mutable Instruments Rings
(`Harmonia.Modules.RingsChords`): three banks (Jazz, Fourths, Colours) of
eleven fixed voicings of six to eight notes, designed in register. The
voicings are literal, since where the notes sit is the chord; wherever a chord
is one Harmonia can spell it also carries its recipe, and harmonia's suite
checks `realize` of the recipe gives exactly the voicing's pitch classes. Each
manifest entry carries its `voicing` (semitones above the root, bottom to top,
doublings below the root allowed). Its outputs, under `out/rings-chords/` with
the file names the firmware tree uses:

| Flag | File | What it is |
|---|---|---|
| `--rings-chords-tables` | `rings-chords/chord_tables.cc` | `chord_banks[3][11]`, one `{ count, { n0..n7 } }` row per chord |
| `--rings-chords-header` | `rings-chords/chord_tables.h` | the `ChordShape` struct and `kNumChordBanks` / `kChordsPerBank` / `kMaxChordNotes` |
| `--rings-chords-json` | `rings-chords/chords.json` | the manifest |

`generate.sh` writes these only into `out/rings-chords/` and
`manifests/rings-chords.json`, never into the Rings Chords tree, which has its
own owner. To pick them up, from `music/`:

```
cp harmonia/tools/module-tables/out/rings-chords/chord_tables.cc rings-chords/rings/dsp/chord_tables.cc
cp harmonia/tools/module-tables/out/rings-chords/chord_tables.h  rings-chords/rings/dsp/chord_tables.h
cp harmonia/tools/module-tables/out/rings-chords/chords.json     rings-chords/rings-chords/chords.json
```

The JSON manifests are committed here under `manifests/`; `out/` is scratch
and ignored.

## Run

Everything, including the copies in the McMullen firmware tree (default
`../../../plaits-mcmullen`, i.e. `music/plaits-mcmullen`; set `FIRMWARE` to
point elsewhere):

```
cd tools/module-tables
./generate.sh
```

which is exactly

```
spago run -- \
  --out out \
  --json manifests/plaits-mcmullen.json \
  --rings-chords-json manifests/rings-chords.json \
  --tables ../../../plaits-mcmullen/plaits/dsp/chords/mcmullen_tables.h \
  --candidates ../../../plaits-mcmullen/plaits/dsp/chords/mcmullen_candidates.h \
  --golden ../../../plaits-mcmullen/plaits/test/mcmullen_golden.h \
  --json ../../../plaits-mcmullen/mcmullen/plaits-mcmullen.json
```

`spago run` with no arguments writes every output into `out/`; `--out DIR`
writes every output into `DIR`; `--<flag> PATH` writes one output to one path
and may repeat. Parent directories are created.

## Adding a firmware

1. Add `src/Harmonia/Modules/<Name>.purs` to the library: the banks as data
   built from recipes (or, for fixed voicings, literal voicings checked
   against recipes where they exist), plus `manifest :: Manifest`. Test it in harmonia's own
   suite, against harmonia's existing goldens where it can be.
2. Add its printers under `src/ModuleTables/` here, if it needs more than the
   JSON manifest (`ModuleTables.Json.manifestJson` works for any manifest).
3. Add its entries to `outputs` in `src/Main.purs`, each with a flag unique
   across firmwares and a file name under `<firmware>/`.

## Ownership

These tables are contracts with firmware that is tested against them. Other
agents working in a firmware tree should not edit the generated files or this
tool; ask the owner (Andrew) for a change in harmonia and a regeneration.
