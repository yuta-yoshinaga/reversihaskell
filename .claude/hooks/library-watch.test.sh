#!/usr/bin/env bash
set -euo pipefail
ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
cat > "$TMP/current" <<'FREEZE'
constraints: any.aeson ==2.3.3.0,
             any.base ==4.21.2.0,
             any.removed ==1.0,
FREEZE
cat > "$TMP/same" <<'FREEZE'
constraints: any.aeson ==2.3.3.0,
             any.base ==4.21.2.0,
             any.removed ==1.0,
FREEZE
cat > "$TMP/new" <<'FREEZE'
constraints: any.aeson ==2.4.0.0,
             any.base ==4.21.2.0,
             any.added ==1.0,
FREEZE
out=$(bash "$ROOT/scripts/library-watch.sh" --compare "$TMP/current" "$TMP/same")
[[ -z $out ]]
echo 'ok - same versions produce no output'
out=$(bash "$ROOT/scripts/library-watch.sh" --compare "$TMP/current" "$TMP/new")
grep -Fq '| aeson | 2.3.3.0 | 2.4.0.0 |' <<<"$out"
grep -Fq '| added |  | 1.0 |' <<<"$out"
grep -Fq '| removed | 1.0 |  |' <<<"$out"
[[ $(grep -c '^|' <<<"$out") == 5 ]]
echo 'ok - changed and one-sided packages appear in the table'
echo 'library-watch tests passed'
