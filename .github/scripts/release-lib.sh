# Shared names and lookups for the release scripts. Source this file; do not run it.

VERSION=$(sed -nE 's/^Version:[[:space:]]*//p' DESCRIPTION)
TARBALL="imuGAP_${VERSION}.tar.gz"
CANDIDATE_TAG="v${VERSION}-candidate"
SUBMITTED_TAG="v${VERSION}-submitted"
FINAL_TAG="v${VERSION}"

# commit a tag points to, or nothing if the tag does not exist
tag_commit() {
  git rev-list -n 1 "refs/tags/$1" 2>/dev/null || true
}

# succeeds if the GitHub release for tag $1 has the source tarball attached
has_tarball() {
  gh release view "$1" --json assets --jq '.assets[].name' 2>/dev/null | grep -qxF "$TARBALL"
}

# create or update pre-release $1 (title $2, notes $3) so it holds the tarball at HEAD
put_prerelease() {
  local tag=$1 title=$2 notes=$3 sha
  sha=$(git rev-parse HEAD)
  if gh release view "$tag" >/dev/null 2>&1; then
    # remove the old asset first: a failure part way then leaves a release
    # without a tarball, which is rebuilt, never a new tag over an old file
    if has_tarball "$tag"; then
      gh release delete-asset "$tag" "$TARBALL" --yes
    fi
    git tag -f "$tag" "$sha"
    git push --force origin "refs/tags/$tag"
    gh release edit "$tag" --title "$title" --notes "$notes" --prerelease
    gh release upload "$tag" "$TARBALL"
  else
    gh release create "$tag" "$TARBALL" \
      --title "$title" --notes "$notes" --prerelease --target "$sha"
  fi
}
