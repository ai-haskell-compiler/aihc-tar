#!/bin/sh
# Replace the vendored tar-minefield suite with one commit of
# https://github.com/haampie/tar-minefield
#
# Usage: scripts/update-minefield.sh COMMIT
# Then:  MINEFIELD_WRITE_BASELINE=1 cabal test minefield
set -eu

commit=${1:?usage: update-minefield.sh COMMIT}
root=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

git clone --depth 1 --filter=blob:none --sparse \
  https://github.com/haampie/tar-minefield.git "$tmp/repo"
git -C "$tmp/repo" sparse-checkout set suite
git -C "$tmp/repo" fetch --depth 1 origin "$commit"
git -C "$tmp/repo" checkout --detach FETCH_HEAD

got=$(git -C "$tmp/repo" rev-parse HEAD)
case "$got" in
  "$commit"*) ;;
  *)
    printf 'checked out %s, wanted %s\n' "$got" "$commit" >&2
    exit 1
    ;;
esac

rm -rf "$root/minefield/suite"
mkdir -p "$root/minefield/suite/archives"
cp "$tmp/repo/suite/check.py" "$tmp/repo/suite/README.md" "$root/minefield/suite/"
cp "$tmp/repo/LICENSE" "$root/minefield/LICENSE"
cp "$tmp/repo/suite/archives/"*.tar "$tmp/repo/suite/archives/"*.json \
  "$root/minefield/suite/archives/"
# Store the full hash. A short COMMIT is a prefix of it.
printf '%s\n%s\n' "$got" "https://github.com/haampie/tar-minefield" \
  > "$root/minefield/REVISION"

printf 'updated %s to %s\n' "$root/minefield" "$got"
printf 'next: MINEFIELD_WRITE_BASELINE=1 cabal test minefield\n'
