#!/usr/bin/env bash
# Package committed sources only. Nothing here tags, publishes or installs.
set -euo pipefail
if (( $# != 1 )); then
  echo "Usage: bash scripts/stage-release.sh NEW-DIRECTORY" >&2
  exit 2
fi
root=$(cd "$(dirname "$0")/.." && pwd)
mkdir -- "$1"
stage=$(cd "$1" && pwd)
mkdir "$stage"/{artifacts,work}
artifacts=$stage/artifacts
work=$stage/work

for name in sextant sextant.nvim sextant-vscode; do
  repo=$root/../$name
  revision=$(git -C "$repo" rev-parse HEAD)
  printf '%s %s\n' "$name" "$revision" >> "$artifacts/REVISIONS"
  archive=$artifacts/$name-${revision:0:12}.tar.gz
  git -C "$repo" archive --prefix="$name/" "$revision" | gzip -n > "$archive"
  tar -xzf "$archive" -C "$work"
done

(
  cd "$work/sextant"
  make doctor build OUTPUT="$work/server"
  make install OUTPUT="$work/server" PREFIX=/usr DESTDIR="$work/install"
  make demo OUTPUT="$work/install/usr/bin/sextant"
)
(
  cd "$work/sextant-vscode"
  npm ci --no-audit --no-fund
  version=$(node -p 'require("./package.json").version')
  vsix=$artifacts/sextant-lsp-$version.vsix
  npm run package -- --out "$vsix"
  unzip -q "$vsix" -d "$work/vsix"
  for file in package.json dist/trace.js dist/extension.js; do
    cmp "$file" "$work/vsix/extension/$file"
  done
  test -f "$work/vsix/extension/node_modules/vscode-languageclient/package.json"
)
(
  cd "$artifacts"
  sha256sum REVISIONS *.tar.gz *.vsix > SHA256SUMS
  sha256sum -c SHA256SUMS
)
printf 'Local candidates: %s\nTest installations: %s\n' "$artifacts" "$work"
