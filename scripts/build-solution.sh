#!/usr/bin/env bash
# run.sh と run-samples.sh で共通のビルド手順。標準出力には実行ファイルのパスだけを返す。
set -euo pipefail
if (( $# != 1 )) || [[ ! -f $1 || ! -r $1 ]]; then
  echo "読み込める解答ファイルを指定してください: ${1-}" >&2
  exit 2
fi

root=$(cd "$(dirname "$0")/.." && pwd)
mkdir -p "$root/.solution"
# 変更がなければコピーしない（不要な再ビルドを避ける）
cmp -s -- "$1" "$root/.solution/Main.hs" || cp -- "$1" "$root/.solution/Main.hs"
cd "$root"
cabal build -v0 --flags=+atcoder main </dev/null >&2
cabal list-bin -v0 --flags=+atcoder main </dev/null
