#!/usr/bin/env bash
# Build Haddock pages for every public library and verify their documentation.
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
  mkdir -p .cache/cabal-docs-docker
  exec docker run --rm --init --user "$(id -u):$(id -g)" \
    -e IN_HASKELL_IMAGE=1 -e HOME=/tmp -e CABAL_DIR=/src/.cache/cabal-docs-docker \
    -v "$PWD:/src" -w /src "$image" scripts/api-docs.sh "$@"
fi
if [[ -n ${IN_HASKELL_IMAGE:-} && ! -f $CABAL_DIR/packages/hackage.haskell.org/01-index.tar ]]; then
  cabal user-config init --force
  sed -i 's|url: http://hackage|url: https://hackage|; s|-- secure: True|secure: True|' "$CABAL_DIR/config"
  cabal update
fi

rm -rf _site
mkdir -p _site
libs=(domain usecase adapter web)
for lib in "${libs[@]}"; do
  out=$(cabal haddock "reversihaskell:lib:$lib" --builddir=dist-newstyle/docs --haddock-options=--fail-on-warning 2>&1) || { echo "$out" >&2; exit 1; }
  echo "$out"
  # Haddock only reports a missing description; it does not fail.
  if ! grep -q '^ 100% ' <<<"$out" || grep -E '^ +[0-9]{1,2}% ' <<<"$out"; then
    echo "api-docs: the library $lib has a module or declaration without a description" >&2; exit 1
  fi
  # Cabal chooses the place and prints it on the line after this one.
  html=$(grep -A1 '^Documentation created:' <<<"$out" | tail -n 1)
  cp -R "$html" "_site/$lib"
  [[ -s _site/$lib/index.html ]] || { echo "Haddock did not create $html/index.html" >&2; exit 1; }
done
{
  echo '<!doctype html>'
  echo '<html lang="en"><head><meta charset="utf-8"><title>ReversiHaskell API</title></head><body>'
  echo '<h1>ReversiHaskell API</h1><ul>'
  for lib in "${libs[@]}"; do echo "<li><a href=\"$lib/index.html\">$lib</a></li>"; done
  echo '</ul></body></html>'
} > _site/index.html
chmod -R a+rX _site
