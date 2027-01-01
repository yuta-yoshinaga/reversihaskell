#!/usr/bin/env bash
# Checks a finished change; `quick` skips the tests.
# Uses Docker when GHC 9.12.4 and cabal are not available.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
image=haskell:9.12.4-slim-bookworm
ghc_ok=false
if command -v ghc >/dev/null 2>&1 && command -v cabal >/dev/null 2>&1; then
  [[ $(ghc --numeric-version) == 9.12.4 ]] && ghc_ok=true
fi
if [[ $ghc_ok != true && -z ${IN_HASKELL_IMAGE:-} ]]; then
  mkdir -p .cache/cabal
  exec docker run --rm --init --user "$(id -u):$(id -g)" \
    -e IN_HASKELL_IMAGE=1 -e CABAL_DIR=/src/.cache/cabal \
    -v "$PWD:/src" -w /src "$image" .claude/receipt-check.sh "$@"
fi

builddir=dist-newstyle/check
cabal build all --ghc-options=-Werror --builddir="$builddir"
[[ ${1:-} == quick ]] || cabal test all --ghc-options=-Werror --builddir="$builddir"
