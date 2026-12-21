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
mkdir "$stage"/{artifacts,work,notes}
artifacts=$stage/artifacts
work=$stage/work
server_version=0.5.0
extension_version=0.1.0
neovim_version=0.1.0

for name in sextant sextant.nvim sextant-vscode; do
  repo=$root/../$name
  revision=$(git -C "$repo" rev-parse HEAD)
  case $name in
    sextant) version=$server_version ;;
    sextant.nvim) version=$neovim_version ;;
    sextant-vscode) version=$extension_version ;;
  esac
  printf '%s v%s %s\n' "$name" "$version" "$revision" >> "$artifacts/REVISIONS"
  archive=$artifacts/$name-$version.tar.gz
  git -C "$repo" archive --prefix="$name/" "$revision" | gzip -n > "$archive"
  tar -xzf "$archive" -C "$work"
  # GitHub release bodies need tag-pinned links, unlike the archived Markdown.
  sed -E "s@\\]\\(docs/screenshots/@](https://raw.githubusercontent.com/parenworks/$name/v$version/docs/screenshots/@g;
          s@\\]\\((docs/|TODO.md)@](https://github.com/parenworks/$name/blob/v$version/\\1@g" \
    "$work/$name/CHANGELOG.md" > "$stage/notes/$name.md"
done
grep -Fq "version = \"$neovim_version\"" "$work/sextant.nvim/lua/sextant/init.lua"

(
  cd "$work/sextant"
  make doctor build OUTPUT="$work/server"
  make install OUTPUT="$work/server" PREFIX=/usr DESTDIR="$work/install"
  [[ $("$work/install/usr/bin/sextant" --version) == "Sextant $server_version ("* ]]
  make demo OUTPUT="$work/install/usr/bin/sextant"
)
(
  cd "$work/sextant-vscode"
  node -e '
    const lock = require("./package-lock.json");
    for (const pkg of [require("./package.json"), lock, lock.packages[""]]) {
      if (pkg.version !== process.argv[1]) throw Error(`Unexpected extension version ${pkg.version}`);
    }' "$extension_version"
  npm ci --no-audit --no-fund
  vsix=$artifacts/sextant-lsp-$extension_version.vsix
  npm run package -- --out "$vsix"
  unzip -q "$vsix" -d "$work/vsix"
  grep -F '<Identity ' "$work/vsix/extension.vsixmanifest" | grep -Fq "Version=\"$extension_version\""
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
