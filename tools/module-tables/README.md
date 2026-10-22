# module-tables

Writes the chord tables Harmonia holds for hardware modules, so a module's
firmware, its host tests and any software that drives it are all built from
one value and cannot disagree.

For each firmware a `Harmonia.Modules.<Name>` module in the library holds the
tables as data (every entry produced by `realize`, never typed in) together
with a `Harmonia.Manifest`. This tool only prints those values and decides
where the files go.

Today there is one firmware, the McMullen build of Mutable Instruments Plaits
(`Harmonia.Modules.PlaitsMcMullen`). Its outputs:

| Flag | File | What it is |
|---|---|---|
| `--tables` | `mcmullen_tables.h` | the Yellow bank (18 chords in each of 16 modes) and the Jazz bank (20), as C |
| `--golden` | `mcmullen_golden.h` | host-test vectors: walks over every slot and style, voiced by `Harmonia.Lead`, that the firmware's C++ voicer must reproduce note for note |
| `--json` | `plaits-mcmullen.json` | the manifest, for readers that are not PureScript |

The JSON is committed here at `manifests/plaits-mcmullen.json`; `out/` is
scratch and ignored.

## Run

Everything, including the copies in the firmware tree (default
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
  --tables ../../../plaits-mcmullen/plaits/dsp/chords/mcmullen_tables.h \
  --golden ../../../plaits-mcmullen/plaits/test/mcmullen_golden.h \
  --json ../../../plaits-mcmullen/mcmullen/plaits-mcmullen.json
```

`spago run` with no arguments writes every output into `out/`; `--out DIR`
writes every output into `DIR`; `--<flag> PATH` writes one output to one path
and may repeat. Parent directories are created.

## Adding a firmware

1. Add `src/Harmonia/Modules/<Name>.purs` to the library: the banks as data
   built from recipes, plus `manifest :: Manifest`. Test it in harmonia's own
   suite, against harmonia's existing goldens where it can be.
2. Add its printers under `src/ModuleTables/` here, if it needs more than the
   JSON manifest (`ModuleTables.Json.manifestJson` works for any manifest).
3. Add its entries to `outputs` in `src/Main.purs`, each with a flag unique
   across firmwares and a file name.

## Ownership

These tables are contracts with firmware that is tested against them. Other
agents working in a firmware tree should not edit the generated files or this
tool; ask the owner (Andrew) for a change in harmonia and a regeneration.
