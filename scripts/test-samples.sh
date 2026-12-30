#!/usr/bin/env bash
# 実際のビルド・実行経路を通し、標準出力を末尾の改行も含めて比較する。
set -euo pipefail
cd "$(dirname "$0")/.."
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

sample() {
  local src=$1 input=$2 expected=$3
  printf 'RUN %s (%s)\n' "$src" "${input%%$'\n'*}"
  printf '%s\n' "$expected" > "$tmp/expected"
  scripts/run.sh "$src" <<< "$input" > "$tmp/actual"
  diff -u "$tmp/expected" "$tmp/actual"
}

# https://atcoder.jp/contests/abc117/tasks/abc117_c の入出力例 1〜3
sample contests/abc/117/C.hs $'2 5\n10 12 1 2 14' 5
sample contests/abc/117/C.hs $'3 7\n-10 -3 0 9 -100 2 17' 19
sample contests/abc/117/C.hs $'100 1\n-100000' 0

# 別の Main への切り替えと文字列出力も確認する。
sample contests/abc/131/A.hs 1123 Bad
sample contests/abc/131/A.hs 1234 Good

# B14 は左半分だけで作れる和、両側が必要な和、作れない和。
sample books/tessoku-book/B14.hs $'4 10\n6 4 2 9' Yes
sample books/tessoku-book/B14.hs $'4 13\n6 4 2 9' Yes
sample books/tessoku-book/B14.hs $'3 8\n1 3 6' No

# ABC090 B は両端が回文の区間、その内側、5 桁全体。
sample contests/abc/090/B.hs '10001 10101' 2
sample contests/abc/090/B.hs '10002 10100' 0
sample contests/abc/090/B.hs '10000 99999' 900

# ABC160 C は最大の間隔が円の原点をまたぐ場合と、またがない場合。
sample contests/abc/160/C.hs $'20 3\n2 5 8' 6
sample contests/abc/160/C.hs $'20 3\n1 5 17' 8

# AGC002 A は 0 を含む区間、正のみ、負が奇数個と偶数個。
sample contests/agc/002/A.hs '-2 0' Zero
sample contests/agc/002/A.hs '1 2' Positive
sample contests/agc/002/A.hs '-3 -1' Negative
sample contests/agc/002/A.hs '-4 -1' Positive

# リポジトリ外からの相対パス指定でも入力ファイルを読み込めること。
root=$PWD
echo "RUN books/tessoku-book/A01.hs (7)"
printf '7\n' > "$tmp/input"
printf '49\n' > "$tmp/expected"
(cd "$tmp" && "$root/scripts/run.sh" "$root/books/tessoku-book/A01.hs" input) > "$tmp/actual"
diff -u "$tmp/expected" "$tmp/actual"
echo "サンプル検査成功"
