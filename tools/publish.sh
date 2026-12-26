#!/bin/sh
# Brings a package from `packages` into its own repository, with the tag of its version:
#
#   tools/publish.sh avro            shows what would be published
#   tools/publish.sh avro --push     publishes it
#
# The repository gets the commits of jez that changed the folder. PUBLISH_TO names another place than GitHub.
set -eu
cd "$(dirname "$0")/.."
name=$1
folder=packages/$name
[ -f "$folder/project.jp" ] || { echo "there is no package '$name'" >&2; exit 1; }
[ -z "$(git status --porcelain -- "$folder")" ] || { echo "$folder has changes that aren't committed" >&2; exit 1; }

target=${PUBLISH_TO:-git@github.com:jez-lang}/$name.git
version=$(sed -n 's/^version = *//p' "$folder/project.jp")
commit=$(git subtree split -q -P "$folder")
git log --oneline "$commit"
git ls-tree -r --name-only "$commit"

if [ "${2:-}" = --push ]; then
  # Neither of the two is forced, so a published version can't change.
  git push --atomic "$target" "$commit:refs/heads/main" "$commit:refs/tags/v$version"
else
  echo "version $version for $target"
fi
