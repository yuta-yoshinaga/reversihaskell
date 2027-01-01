#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
version=2.8.1
sha256=57f5f728d1d2e5fe74c38e9e900d3ce707316b206360cfc3a798eb997d183b1f
url="https://github.com/google/osv-scanner/releases/download/v${version}/osv-scanner_linux_amd64"
cache_root=${XDG_CACHE_HOME:-${HOME:?HOME or XDG_CACHE_HOME is required}/.cache}
cache_dir="$cache_root/reversihaskell"
mkdir -p "$cache_dir"
cache="$cache_dir/osv-scanner-$version"
if [[ ! -f $cache ]] || ! printf '%s  %s\n' "$sha256" "$cache" | sha256sum -c --status; then
  tmp="$cache.part"
  curl -fSL -C - --retry 5 --retry-all-errors --retry-delay 2 --max-time 600 "$url" -o "$tmp"
  if ! printf '%s  %s\n' "$sha256" "$tmp" | sha256sum -c --status; then
    rm -f "$tmp"
    echo 'audit: downloaded file SHA-256 mismatch; removed partial download' >&2
    exit 1
  fi
  chmod 0755 "$tmp"; mv -f "$tmp" "$cache"
fi
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
awk 'BEGIN { replaced=0 } /^ *any\.aeson ==/ { sub(/==[^,]+/, "==1.5.6.0"); replaced++ } { print } END { if (replaced != 1) exit 1 }' cabal.project.freeze > "$work/cabal.project.freeze" || {
  echo 'audit: expected exactly one any.aeson constraint in cabal.project.freeze' >&2
  exit 1
}
set +e
negative_output=$("$cache" scan source -L "$work/cabal.project.freeze" 2>&1)
negative_status=$?
set -e
if [[ $negative_status != 1 ]] || ! grep -q 'HSEC-2023-0001' <<<"$negative_output"; then
  echo 'audit: vulnerability check is not working; expected HSEC-2023-0001 from the aeson negative control' >&2
  printf '%s\n' "$negative_output" >&2
  exit 1
fi
"$cache" scan source --config=osv-scanner.toml -L cabal.project.freeze
