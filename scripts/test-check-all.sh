#!/usr/bin/env bash
# 依存だけがキャッシュ済みの新しい作業ディレクトリで、実際の GHC と一覧比較を検査する。
set -euo pipefail
cd "$(dirname "$0")/.."
tmp=$(mktemp -d)
tmp=$(cd "$tmp" && pwd)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp"/{scripts,contests,books,template,.solution}
cp atcoder.cabal cabal.project cabal.project.freeze LICENSE "$tmp/"
cp scripts/{setup-hls,check-all}.sh "$tmp/scripts/"
cp template/Main.hs "$tmp/template/"
cd "$tmp"

# 入力途中の解答はビルドも上書きもしない。サンプル等の先行ビルドにも依存しない。
echo 'main =' > unfinished
cp unfinished .solution/Main.hs
scripts/setup-hls.sh
cmp unfinished .solution/Main.hs
cat > books/Vector.hs <<'HS'
{-# LANGUAGE CPP #-}
import Data.Vector.Unboxed qualified as V
#ifndef ATCODER
#error ATCODER is missing
#endif
main = print (V.sum (V.fromList [1, 2 :: Int]))
HS
ghc -v0 -fno-code -XGHC2021 -DATCODER books/Vector.hs

# 終了値だけでなく、報告された失敗とログのパスを毎回照合する。
check() {
  local expected=$1 paths=$2 code=0
  shift 2
  scripts/check-all.sh "$@" > result || code=$?
  if [[ $code != "$expected" ]] || ! grep -q '^pass=' result; then
    echo "exit=$code (expected=$expected)" >&2
    cat result check-all.log >&2
    exit 1
  fi
  printf '%s' "$paths" > expected
  sed -n 's/^FAIL //p' result | diff -u expected -
  sed -n 's/^=== //p' check-all.log | diff -u expected -
}

# ABC160 C と同じ型エラーと AGC002 A と同じ import 不足を再現する。
: > scripts/known-failures.txt
check 0 ''
echo 'main = print (10 :: Int) - (3 :: Int)' > contests/Distance.hs
echo 'contests/Distance.hs' > scripts/known-failures.txt
check 1 $'contests/Distance.hs\n'
check 0 $'contests/Distance.hs\n' --check-baseline
echo 'main = print (fromJust (Just True))' > books/Maybe.hs
check 1 $'books/Maybe.hs\ncontests/Distance.hs\n' --check-baseline
echo 'main = print ((10 :: Int) - 3)' > contests/Distance.hs
check 1 $'books/Maybe.hs\n' --check-baseline
printf '%s\n' 'import Data.Maybe (fromJust)' 'main = print (fromJust (Just True))' > books/Maybe.hs
check 1 '' --check-baseline
check 0 ''
echo "型検査の再現テスト成功"
