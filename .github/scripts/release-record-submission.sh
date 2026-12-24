#!/usr/bin/env bash
# Keep the exact tarball sent to CRAN, so that promotion still uses it if the
# candidate release is rebuilt while CRAN is reviewing. Then open a tracking issue.
set -euo pipefail
source "$(dirname "$0")/release-lib.sh"

sha=$(git rev-parse HEAD)
when=$(date -u +'%Y-%m-%d %H:%M UTC')

put_prerelease "$SUBMITTED_TAG" "imuGAP v${VERSION} (submitted to CRAN)" \
  "The source package submitted to CRAN on ${when}, built from commit ${sha}."

gh issue create --title "CRAN Submission: imuGAP ${VERSION}" --body "Submitted on ${when} \
from commit ${sha} ([tarball](https://github.com/${GITHUB_REPOSITORY}/releases/tag/${SUBMITTED_TAG})).

- [ ] Reply to the confirmation email that CRAN sends the maintainer. The submission is not
  complete until then.
- [ ] Once CRAN accepts it, run the 'Promote Release Candidate to Official Release' workflow."
