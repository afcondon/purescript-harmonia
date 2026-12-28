#!/bin/sh
# Regenerate every module table: the harmonia copies (out/ and manifests/) and
# the Mica firmware tree's copies, in one run. FIRMWARE overrides the
# Mica tree (the worktree music/plaits-mcmullen, branch mica).
#
# Rings Chords is written only here (out/rings-chords/ and
# manifests/rings-chords.json), never into its firmware tree: that tree's owner
# copies the files across (see README.md).
set -eu
cd "$(dirname "$0")"
FIRMWARE="${FIRMWARE:-../../../plaits-mcmullen}"
spago run -- \
  --out out \
  --json manifests/mica.json \
  --rings-chords-json manifests/rings-chords.json \
  --tables "$FIRMWARE/plaits/dsp/chords/mcmullen_tables.h" \
  --candidates "$FIRMWARE/plaits/dsp/chords/mcmullen_candidates.h" \
  --golden "$FIRMWARE/plaits/test/mcmullen_golden.h" \
  --json "$FIRMWARE/mica/mica.json"
