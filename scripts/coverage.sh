#!/usr/bin/env bash
# Measures the tests together, and fails below 80% of the expressions of src/.
# Uses Docker when GHC 9.12.4 and cabal are not available.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."

image=haskell:9.12.4-slim-bookworm
version=${image#haskell:}
version=${version%%-*}
ghc_ok=false
if command -v ghc >/dev/null 2>&1 && command -v cabal >/dev/null 2>&1; then
  [[ $(ghc --numeric-version) == "$version" ]] && ghc_ok=true
fi
if [[ $ghc_ok != true && -z ${IN_HASKELL_IMAGE:-} ]]; then
  # Not .cache/cabal: a store and its settings fit only the machine that made them.
  mkdir -p .cache/cabal-docker
  exec docker run --rm --init --user "$(id -u):$(id -g)" \
    -e IN_HASKELL_IMAGE=1 -e HOME=/tmp -e CABAL_DIR=/src/.cache/cabal-docker \
    -v "$PWD:/src" -w /src "$image" scripts/coverage.sh "$@"
fi

builddir=dist-newstyle/coverage
if [[ -n ${IN_HASKELL_IMAGE:-} ]]; then
  if [[ ! -f $CABAL_DIR/packages/hackage.haskell.org/01-index.tar ]]; then
    cabal user-config init --force
    # Port 80, which cabal asks by default, stalls behind some networks.
    sed -i 's|url: http://hackage|url: https://hackage|; s|-- secure: True|secure: True|' "$CABAL_DIR/config"
    cabal update
  fi
fi
cabal build all --enable-coverage --builddir="$builddir"

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
pids=()
for suite in domain adapter web recorded; do
  options=()
  # Measured, all the recorded games take minutes. Those of the small board reach the same code.
  [[ $suite == recorded ]] && options=(-p size6)
  binary=$(cabal list-bin "reversihaskell:test:$suite-test" --enable-coverage --builddir="$builddir")
  HPCTIXFILE=$tmp/$suite.tix "$binary" "${options[@]}" >"$tmp/$suite.log" 2>&1 &
  pids+=($!)
done
failed=0
for pid in "${pids[@]}"; do wait "$pid" || failed=1; done
((failed == 0)) || { cat "$tmp"/*.log >&2; exit 1; }

mapfile -t modules < <(grep -rhoE '^module [A-Za-z.]+' src | sed 's/^module /--include=/')
mapfile -t mixes < <(find "$builddir" -type d -path '*/hpc/vanilla/mix' | sed 's/^/--hpcdir=/')
hpc sum --union "${modules[@]}" --output="$tmp/all.tix" "$tmp"/{domain,adapter,web,recorded}.tix
hpc report "${mixes[@]}" "$tmp/all.tix" | tee "$tmp/report"
# Without a module the report says 100% (0/0).
percent=$(sed -nE 's|^ *([0-9]+)% expressions used \([0-9]+/[1-9][0-9]*\)$|\1|p' "$tmp/report")
[[ -n $percent ]] || { echo 'the report has no expressions' >&2; exit 1; }
((percent >= 80)) || { echo "expression coverage is $percent%, below 80%" >&2; exit 1; }
