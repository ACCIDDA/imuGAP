#!/usr/bin/env bash
# Decide whether the release for the current version needs to be (re)built.
# Prints `tag`, `build` and `released` as `key=value` lines for GITHUB_OUTPUT.
set -euo pipefail
source "$(dirname "$0")/release-lib.sh"

head=$(git rev-parse HEAD)
final=$(tag_commit "$FINAL_TAG")

if [ -n "$final" ]; then
  if [ "$final" != "$head" ]; then
    echo "::error::$FINAL_TAG is already released from $final. Bump the version." >&2
    exit 1
  fi
  if ! has_tarball "$FINAL_TAG"; then
    echo "::error::$FINAL_TAG exists but its release has no $TARBALL." >&2
    exit 1
  fi
  tag=$FINAL_TAG build=false released=true
elif [ "$(tag_commit "$CANDIDATE_TAG")" = "$head" ] && has_tarball "$CANDIDATE_TAG"; then
  tag=$CANDIDATE_TAG build=false released=false
else
  tag=$CANDIDATE_TAG build=true released=false
fi

printf 'tag=%s\nbuild=%s\nreleased=%s\n' "$tag" "$build" "$released"
