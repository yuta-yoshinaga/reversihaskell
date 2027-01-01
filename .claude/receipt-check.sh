#!/usr/bin/env bash
# Checks a finished change; `quick` skips the tests.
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
    -v "$PWD:/src" -w /src "$image" .claude/receipt-check.sh "$@"
fi

builddir=dist-newstyle/check
if [[ -n ${IN_HASKELL_IMAGE:-} ]]; then
  builddir=dist-newstyle/check-docker
  if [[ ! -f $CABAL_DIR/packages/hackage.haskell.org/01-index.tar ]]; then
    cabal user-config init --force
    # Port 80, which cabal asks by default, stalls behind some networks.
    sed -i 's|url: http://hackage|url: https://hackage|; s|-- secure: True|secure: True|' "$CABAL_DIR/config"
    cabal update
  fi
fi
cabal build all --ghc-options=-Werror --builddir="$builddir"
[[ ${1:-} == quick ]] || cabal test all --ghc-options=-Werror --builddir="$builddir"
