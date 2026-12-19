#!/bin/sh
# Run from this directory. Leave bandcontrast out of shared libraries.
set -eu
src=$PWD
work=$(mktemp -d "${TMPDIR:-/tmp}/bandcontrast.XXXXXXXX")
cd "$work"
work=$PWD
trap 'cd "$src" && rm -r -- "$work"' EXIT
mkdir lib producer consumer
R CMD build "$src/bandcontrast"
R CMD INSTALL --library="$work/lib" bandcontrast_0.1.0.tar.gz
with_learner() {
  R_LIBS="$work/lib${R_LIBS:+:$R_LIBS}" Rscript --vanilla "$@"
}
cd producer
with_learner "$src/train.R"
mv winner.n4a approved.sha256 challenge.rds ../consumer/
cd ../consumer
rm -r -- ../producer
Rscript --vanilla "$src/replay.R" missing
with_learner "$src/replay.R" predict
with_learner "$src/replay.R" changed
