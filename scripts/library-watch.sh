#!/usr/bin/env bash
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
if [[ ${1:-} == --compare ]]; then
  [[ $# == 3 ]] || { echo 'usage: library-watch.sh --compare <current-freeze> <new-freeze>' >&2; exit 2; }
  python3 - "$2" "$3" <<'PY'
import re, sys
from pathlib import Path

def versions(path):
    text = Path(path).read_text(encoding='utf-8')
    return dict(re.findall(r'\bany\.([^\s]+)\s+==\s*([^,\s]+)', text, re.M))
old, new = versions(sys.argv[1]), versions(sys.argv[2])
changes = [(name, old.get(name, ''), new.get(name, '')) for name in sorted(old.keys() | new.keys()) if old.get(name) != new.get(name)]
if changes:
    print('Renovate は Hackage の版を追えないため、毎月ここで知らせます。\n`cabal.project.freeze` を消して `cabal freeze` で作り直し、試験が通ることを確かめてから PR にしてください。')
    print('\n| ライブラリ | 今 | 新しい版 |\n| --- | --- | --- |')
    for name, current, latest in changes:
        print(f'| {name} | {current} | {latest} |')
PY
  exit
fi
[[ $# == 0 ]] || { echo 'usage: library-watch.sh [--compare <current-freeze> <new-freeze>]' >&2; exit 2; }
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# Only the files that the solver reads, and without the versions of today.
mkdir "$tmp/work"
cp "$root"/*.cabal "$root/cabal.project" "$tmp/work/"
image=$(sed -n 's/^image=//p' "$root/scripts/api-docs.sh" | head -n 1)
[[ -n $image ]] || { echo 'library-watch: could not read image from scripts/api-docs.sh' >&2; exit 1; }
docker run --rm --init --user "$(id -u):$(id -g)" -e HOME=/tmp -e CABAL_DIR=/tmp/cabal -v "$tmp/work:/src" -w /src "$image" bash -euo pipefail -c 'cabal update >&2; cabal freeze >&2'
"$root/scripts/library-watch.sh" --compare "$root/cabal.project.freeze" "$tmp/work/cabal.project.freeze"
