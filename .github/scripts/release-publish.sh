#!/usr/bin/env bash
# Publish the built tarball as the candidate pre-release for the current version.
set -euo pipefail
source "$(dirname "$0")/release-lib.sh"

notes="Source package built from commit $(git rev-parse HEAD).

Install it, with its dependencies, using:

    pak::pak(\"url::https://github.com/${GITHUB_REPOSITORY}/releases/download/${CANDIDATE_TAG}/${TARBALL}\")

You need a C++ toolchain, since the Stan models compile during installation."

put_prerelease "$CANDIDATE_TAG" "imuGAP v${VERSION} (release candidate)" "$notes"
