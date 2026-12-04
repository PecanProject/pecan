#!/usr/bin/env bash
# Run from the CI workspace, after checking out website and package-documentation.
set -euo pipefail

version=${GITHUB_REF##*/}
if [[ "$GITHUB_REF" == refs/heads/main ]]; then
  version=latest
fi
case "$version" in
  ''|.*|assets) echo "Reserved documentation directory: $version" >&2; exit 1 ;;
esac
if [[ "$GITHUB_REF" == refs/tags/* && "$version" =~ ^(latest|develop)$ ]]; then
  echo "Tag name conflicts with a documentation channel: $version" >&2
  exit 1
fi

test -s _pkgdown_docs/index.html
project="$PWD/package-documentation"
mkdir -p -- "$project/$version"
rsync -a --delete _pkgdown_docs/ "$project/$version/"

# Stage the version first so that the prerendered chooser includes this release.
(cd website && PACKAGE_DOCS_DIR="$project" npm run build:package-docs)
test -s website/build/index.html
rsync -a --delete website/build/assets/ "$project/assets/"
cp website/build/index.html "$project/index.html"
touch "$project/.nojekyll"
