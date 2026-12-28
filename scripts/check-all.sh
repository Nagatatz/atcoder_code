#!/usr/bin/env bash
# scripts/setup-hls.sh で依存を準備してから実行する。
# 引数なしでは 1 件でも失敗すれば非 0。CI では失敗したパスを既知一覧と照合する。
set -euo pipefail
case "$#:${1-}" in
  0:) baseline=false ;;
  1:--check-baseline) baseline=true ;;
  *) echo "usage: $0 [--check-baseline]" >&2; exit 2 ;;
esac

cd "$(dirname "$0")/.."
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
log=check-all.log
: > "$log"
: > "$tmp/failed"
# find の失敗で一部の解答が検査対象から漏れないよう、列挙を先に完了させる。
find contests books template -type f -name '*.hs' | LC_ALL=C sort > "$tmp/sources"
if [[ ! -s "$tmp/sources" ]]; then
  echo "型検査対象がありません" >&2
  exit 1
fi

pass=0
fail=0
while IFS= read -r f; do
  if out=$(cabal exec -v0 -- ghc -fno-code -XGHC2021 -DATCODER -v0 "$f" </dev/null 2>&1); then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf '%s\n' "$f" >> "$tmp/failed"
    printf '=== %s\n%s\n' "$f" "$out" >> "$log"
    echo "FAIL $f"
  fi
done < "$tmp/sources"
echo "pass=$pass fail=$fail (詳細: $log)"

if "$baseline"; then
  diff -u scripts/known-failures.txt "$tmp/failed"
  echo "型検査の失敗は既知一覧と一致しました"
else
  [[ "$fail" -eq 0 ]]
fi
