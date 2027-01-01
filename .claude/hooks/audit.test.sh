#!/usr/bin/env bash
set -euo pipefail
ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
mkdir -p "$TMP/bin" "$TMP/cache" "$TMP/work/scripts"
cat > "$TMP/scanner" <<'SCANNER'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$AUDIT_LOG"
if [[ $* != *--config=* ]]; then
  if [[ ${AUDIT_MODE:-good} == bad-negative ]]; then echo 'no vulnerabilities'; exit 0; fi
  echo 'HSEC-2023-0001 negative-control fixture'
  exit 1
fi
if [[ ${AUDIT_MODE:-good} == bad-main ]]; then echo 'HSEC-0000 main finding'; exit 1; fi
exit 0
SCANNER
chmod +x "$TMP/scanner"
expected_sha=$(sha256sum "$TMP/scanner" | awk '{print $1}')
awk -v sha="$expected_sha" 'BEGIN { n=0 } /^sha256=/ { sub(/=.*/, "=" sha); n++ } { print } END { print n > "/dev/stderr" }' "$ROOT/scripts/audit.sh" 2>"$TMP/count" >"$TMP/work/scripts/audit.sh"
[[ $(cat "$TMP/count") == 1 ]]
chmod +x "$TMP/work/scripts/audit.sh"
cp "$ROOT/cabal.project.freeze" "$TMP/work/cabal.project.freeze"
cat > "$TMP/bin/curl" <<'CURL'
#!/usr/bin/env bash
set -euo pipefail
output=''
while (($#)); do case $1 in -o) output=$2; shift 2 ;; *) shift ;; esac; done
cp "$AUDIT_FIXTURE" "$output"
CURL
chmod +x "$TMP/bin/curl"
export PATH="$TMP/bin:/usr/bin:/bin" XDG_CACHE_HOME="$TMP/cache" AUDIT_FIXTURE="$TMP/scanner" AUDIT_LOG="$TMP/log"
run_fails() { if env "$@" bash "$TMP/work/scripts/audit.sh" >"$TMP/out" 2>&1; then echo "FAIL: $* unexpectedly succeeded"; exit 1; fi; }
run_fails AUDIT_MODE=good AUDIT_FIXTURE=/dev/null
[[ -z $(ls "$TMP/cache/reversihaskell") ]]
echo 'ok - rejects scanner SHA-256 mismatch'
: > "$AUDIT_LOG"
run_fails AUDIT_MODE=bad-negative
! grep -q 'HSEC-2023-0001' "$TMP/out"
echo 'ok - rejects a missing negative-control finding'
: > "$AUDIT_LOG"
run_fails AUDIT_MODE=bad-main
[[ $(wc -l < "$AUDIT_LOG") == 2 ]]
grep -q -- '--config=osv-scanner.toml' "$AUDIT_LOG"
echo 'ok - returns a main scan finding'
: > "$AUDIT_LOG"
AUDIT_MODE=good bash "$TMP/work/scripts/audit.sh"
[[ $(wc -l < "$AUDIT_LOG") == 2 ]]
echo 'audit wrapper tests passed'
