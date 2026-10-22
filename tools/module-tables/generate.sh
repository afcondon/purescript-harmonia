#!/bin/sh
# Regenerate every module table: the harmonia copies (out/ and manifests/) and
# the firmware tree's copies, in one run. FIRMWARE overrides the firmware tree.
set -eu
cd "$(dirname "$0")"
FIRMWARE="${FIRMWARE:-../../../plaits-mcmullen}"
spago run -- \
  --out out \
  --json manifests/plaits-mcmullen.json \
  --tables "$FIRMWARE/plaits/dsp/chords/mcmullen_tables.h" \
  --golden "$FIRMWARE/plaits/test/mcmullen_golden.h" \
  --json "$FIRMWARE/mcmullen/plaits-mcmullen.json"
