#!/usr/bin/env bash
# リポジトリ外から実際の Cabal と一時的な解答を使って一括実行を検査する。
set -euo pipefail
runner=$(cd "$(dirname "$0")" && pwd)/run-samples.sh
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"
src='my answer.hs'
dir='my cases'
mkdir "$dir"
cat > "$src" <<'HS'
import Control.Concurrent (threadDelay)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (Handler(Ignore), installHandler, sigTERM)

main :: IO ()
main = do
  input <- getContents
  case input of
    "wait" -> threadDelay 10000000
    "stuck" -> installHandler sigTERM Ignore Nothing >> threadDelay 10000000
    "error" -> exitWith (ExitFailure 23)
    "124" -> exitWith (ExitFailure 124)
    "137" -> exitWith (ExitFailure 137)
    _ -> hPutStrLn stderr "diagnostic" >> putStr input
HS

# 実コマンドに渡す引数を記録し、実行時間の計測に頼らず制限秒数を確認する。
real_cabal=$(command -v cabal)
real_timeout=$(command -v timeout)
export real_cabal real_timeout
cat > cabal <<'SH'
#!/usr/bin/env bash
echo "$1" >> "$(dirname "$0")/calls"
exec "$real_cabal" "$@"
SH
cat > timeout <<'SH'
#!/usr/bin/env bash
# timeout -k 1 <制限秒数> ...
echo "$3" >> "$(dirname "$0")/limits"
exec "$real_timeout" "$@"
SH
chmod +x cabal timeout
export PATH="$PWD:$PATH"

test_failure() {
  echo "一括検査のテスト失敗: $*" >&2
  cat result errors calls limits >&2
  exit 1
}

expect_exit() {
  local expected=$1 code=0
  shift
  : > calls
  : > limits
  "$runner" "$@" > result 2> errors || code=$?
  [[ $code == "$expected" ]] || test_failure "$* (exit=$code, expected=$expected)"
}

expect_limits() {
  [[ $(wc -l < limits) -eq $1 && $(sort -u limits) == "$2" ]] || test_failure "$1 件で各 $2 秒の制限"
}

expect_invalid() {
  expect_exit 2 "$@"
  [[ -s errors && ! -s calls && ! -s limits && ! -s result ]] || test_failure "ビルド前の検査: $*"
}

expect_invalid
expect_invalid "$src" missing
expect_invalid "$src" "$dir"
printf 'ok\n' > "$dir/02 ok.in"
expect_invalid "$src" "$dir"
cp "$dir/02 ok.in" "$dir/02 ok.out"
: > "$dir/01.out"
expect_invalid "$src" "$dir"
: > "$dir/01.in"
expect_invalid --timeout 0 "$src" "$dir"
expect_invalid --timeout bad "$src" "$dir"
expect_invalid missing.hs "$dir"

echo 'main =' > broken.hs
expect_exit 2 broken.hs "$dir"
[[ $(<calls) == build && ! -s limits && ! -s result ]] || test_failure "ビルド失敗後の実行"
grep -q 'ビルド失敗' errors || test_failure "ビルド失敗の診断"

expect_exit 0 "$src" "$dir"
expect_limits 2 2
[[ $(<calls) == $'build\nlist-bin' ]] || test_failure "Cabal の呼び出し回数"
[[ $(<result) == $'PASS 01\nPASS 02 ok\npass=2 fail=0' ]] || test_failure "順序と集計"
grep -q diagnostic errors || test_failure "標準エラー出力"

printf 'ok' > "$dir/02 ok.out"
for name in error 124 137 wait stuck z; do
  printf '%s' "$name" > "$dir/$name.in"
  cp "$dir/$name.in" "$dir/$name.out"
done
expect_exit 1 --timeout 1 "$src" "$dir"
expect_limits 8 1
[[ $(<calls) == $'build\nlist-bin' ]] || test_failure "失敗時の Cabal の呼び出し回数"
for line in '--- 02 ok.out' '+++ 02 ok.actual' '-ok' '+ok' 'FAIL 02 ok (diff)' \
    'FAIL error (exit=23)' 'FAIL 124 (exit=124)' 'FAIL 137 (exit=137)' \
    'TIMEOUT wait (1s)' 'TIMEOUT stuck (1s)' 'PASS z' 'pass=2 fail=6'; do
  grep -Fxq -- "$line" result || test_failure "出力に $line がありません"
done
echo "一括検査のテスト成功"
