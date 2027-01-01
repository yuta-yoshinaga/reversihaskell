#!/usr/bin/env bash
# Unit tests for the Haskell PR gate, mutation helper, and API docs builder.
set -euo pipefail
ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"; rm -rf "$ROOT/_site"' EXIT
PASS=0
ok() { echo "ok - $1"; PASS=$((PASS+1)); }

# Mutation proof must recognize Cabal test-suite results and restore exact bytes.
fixture=$TMP/Board.hs
printf 'value = old\r\n' >"$fixture"
cat >"$TMP/fake-test" <<'CASE'
#!/usr/bin/env bash
if grep -q new "$1"; then
  echo 'Test suite domain-test: FAIL'
  exit 1
fi
echo 'Test suite domain-test: PASS'
CASE
chmod +x "$TMP/fake-test"
bash "$ROOT/.claude/skills/mutation-proof/scripts/mutate.sh" "$fixture" old new -- "$TMP/fake-test" "$fixture" >"$TMP/mutate.log"
grep -q '^PROVEN$' "$TMP/mutate.log"
[[ $(od -An -tx1 "$fixture" | tr -d ' \n') == '76616c7565203d206f6c640d0a' ]]
ok 'mutation helper proves a failing test and restores CRLF bytes'

# The gate requires every Haskell CI and CodeQL check.
mkdir "$TMP/bin"
cat >"$TMP/bin/gh" <<'GH'
#!/usr/bin/env bash
case "$1 $2" in
  'pr view') [[ $* == *headRefOid* ]] && echo abc123 || echo 0 ;;
  'pr checks') echo "$GH_CHECKS" ;;
  api*) ;;
esac
GH
chmod +x "$TMP/bin/gh"
required=('Hook Tests' 'Haskell Tests' 'Coverage' 'Docker Image' 'Shared Page' 'Browser Tests' 'CodeQL' 'Analyze (javascript-typescript, none)' 'Build API Docs')
checks='['
for name in "${required[@]}"; do checks+=$(jq -nc --arg n "$name" '{name:$n,bucket:"pass"}')','; done
checks=${checks%,}']'
env PATH="$TMP/bin:$PATH" GH_CHECKS="$checks" bash "$ROOT/.claude/skills/land-pr/scripts/merge-gate.sh" 1 abc123 >"$TMP/gate.log"
grep -q 'VERDICT: gate passed' "$TMP/gate.log"
ok 'PR gate accepts the complete Haskell and CodeQL check set'

# Exercise the docs script with a cabal stand-in so every library and index is checked.
mkdir -p "$TMP/cabal/packages/hackage.haskell.org" "$TMP/bin"
touch "$TMP/cabal/packages/hackage.haskell.org/01-index.tar"
cat >"$TMP/bin/cabal" <<'CABAL'
#!/usr/bin/env bash
[[ $1 == haddock ]]
component=$2
shift 2
for arg in "$@"; do
  [[ $arg == --haddock-options=* ]] || continue
  options=${arg#*=}
  odir=${options#*--odir=}
  odir=${odir%% *}
  mkdir -p "$odir"
  echo "<title>$component</title>" >"$odir/index.html"
done
CABAL
chmod +x "$TMP/bin/cabal"
env IN_HASKELL_IMAGE=1 CABAL_DIR="$TMP/cabal" PATH="$TMP/bin:$PATH" bash "$ROOT/scripts/api-docs.sh"
[[ -s "$ROOT/_site/index.html" ]]
for lib in domain usecase adapter web; do [[ -s "$ROOT/_site/$lib/index.html" ]]; done
ok 'API docs build checks all four libraries and writes the root index'

echo "$PASS passed, 0 failed"
