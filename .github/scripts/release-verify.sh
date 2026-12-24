#!/usr/bin/env bash
# Check that a source tarball holds the generated (untracked) files and installs
# into an empty library.
set -euo pipefail
tarball=$1

contents=$(tar -tzf "$tarball")
required=(
  imuGAP/NAMESPACE
  imuGAP/R/globals.R
  imuGAP/man/sampling.Rd
  imuGAP/data/fit_sim.rda
  imuGAP/data/fit_sim_1layer.rda
  imuGAP/data/fit_sim_2layer.rda
  imuGAP/data/fit_sim_noiseless.rda
  imuGAP/vignettes/figures/fit_predict_workflow.svg
)
for vignette in vignettes/*.Rmd; do
  required+=("imuGAP/inst/doc/$(basename "$vignette" .Rmd).html")
done

missing=0
for file in "${required[@]}"; do
  if ! grep -qxF "$file" <<<"$contents"; then
    echo "missing from $tarball: $file" >&2
    missing=1
  fi
done
[ "$missing" -eq 0 ] || exit 1

lib=$(mktemp -d)
trap 'rm -rf "$lib"' EXIT
R CMD INSTALL --library="$lib" "$tarball"
Rscript -e 'library(imuGAP, lib.loc = commandArgs(TRUE)); data("fit_sim")' "$lib"
echo "$tarball holds the generated files, installs and loads."
