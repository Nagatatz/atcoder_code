#!/usr/bin/env bash
# 1 つの解答を AtCoder ジャッジと同じ設定 (atcoder.cabal / cabal.project / freeze) でビルドして実行する。
#   使い方: scripts/run.sh contests/abc/117/C.hs [入力ファイル]
#   入力ファイルを省略すると標準入力から読む。
set -euo pipefail
if (( $# < 1 || $# > 2 )); then
  echo "usage: $0 <solution.hs> [input-file]" >&2
  exit 1
fi
root=$(cd "$(dirname "$0")/.." && pwd)
# 入力ファイルの相対パスは呼び出し元から解決する。
if (( $# == 2 )); then
  exec < "$2"
fi
bin=$("$root/scripts/build-solution.sh" "$1")
cd "$root"
exec "$bin"
