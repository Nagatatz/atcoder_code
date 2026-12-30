#!/usr/bin/env bash
# 作業中の解答を使わず、リポジトリ外から問題の準備と実ビルドを試す。
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
command_path=$root/scripts/problem.sh
tmp=$(mktemp -d)
tmp=$(cd "$tmp" && pwd)
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"

expect_exit() {
  local expected=$1 code=0
  shift
  "$command_path" "$@" > result 2> errors || code=$?
  if [[ $code != "$expected" || ( $expected == 2 && ! -s errors ) ]]; then
    echo "problem.sh $* (exit=$code, expected=$expected)" >&2
    cat result errors >&2
    exit 1
  fi
}

for name in '' . .. 'A/' A.hs A/../A A.hs/../A; do
  expect_exit 2 new "$name"
done
expect_exit 2
expect_exit 2 new
expect_exit 2 new A B
expect_exit 2 unknown A
[[ ! -e A && ! -e A.hs ]]

# 実在する親からの相対指定は使える。末尾の改行も親名の一部として扱う。
mkdir child
(cd child && expect_exit 0 new ../P)
cmp "$root/template/Main.hs" P.hs
[[ -d P ]]
expect_exit 0 new $'round\n/A'
cmp "$root/template/Main.hs" $'round\n/A.hs'
[[ -d $'round\n/A' && ! -e round ]]

# 既存の親は再利用し、別問題の解答や入出力には触れない。
a='my contest/A'
b="$tmp/my contest/B"
mkdir empty
for problem in "$a" "$b"; do
  expect_exit 0 new "$problem"
  cmp "$root/template/Main.hs" "$problem.hs"
  diff -ru empty "$problem"
done
expect_exit 2 test "$a"
grep -Fxq "サンプルがありません: $PWD/$a" errors
printf '5\n' > "$a/02.out"
expect_exit 2 test "$a"
grep -Fxq "入力がありません: $PWD/$a/02.in" errors
printf '3\n1 2 3\n' > "$a/01.in"
expect_exit 2 test "$a"
grep -Fxq "期待出力を読めません: $PWD/$a/01.out" errors
printf '9\n' > "$a/01.out"
printf '2\n-1 4\n' > "$a/02.in"
expect_exit 0 test "$a"
printf 'PASS 01\nPASS 02\npass=2 fail=0\n' | diff -u - result

printf '8\n' > "$a/01.out"
expect_exit 1 test "$tmp/$a"
grep -Fxq -- '-8' result
grep -Fxq '+9' result
grep -Fxq 'FAIL 01 (diff)' result
grep -Fxq 'PASS 02' result
grep -Fxq 'pass=1 fail=1' result

# test は編集後の解答を使い、別問題のテンプレートは変化しない。
echo 'main = print (42 :: Int)' > "$a.hs"
printf '42\n' > "$a/01.out"
printf '42\n' > "$a/02.out"
expect_exit 0 test "$a"
grep -Fxq 'pass=2 fail=0' result
cmp "$b.hs" "$root/template/Main.hs"

# 重複時は編集した解答と入出力を残す。片方だけある場合も他方を作らない。
cp -R 'my contest' snapshot
expect_exit 2 new "$a"
diff -ru snapshot 'my contest'
cp "$a.hs" C.hs
expect_exit 2 new C
cmp "$a.hs" C.hs
[[ ! -e C ]]
cp -R "$a" D
expect_exit 2 new D
diff -ru "$a" D
[[ ! -e D.hs ]]
echo 'keep' > E
expect_exit 2 new E
[[ $(<E) == keep && ! -e E.hs ]]

ln -s C.hs F.hs
expect_exit 2 new F
[[ $(readlink F.hs) == C.hs && ! -e F ]]
cmp "$a.hs" C.hs
ln -s missing G.hs
expect_exit 2 new G
[[ $(readlink G.hs) == missing && ! -e G && ! -e missing ]]
ln -s missing H
expect_exit 2 new H
[[ $(readlink H) == missing && ! -e H.hs && ! -e missing ]]

# 作成前の確認後、解答名を付ける直前に別の作業で解答が保存された状況を再現する。
mkdir wrappers
real_link=$(command -v link)
export real_link
cat > wrappers/link <<'SH'
#!/usr/bin/env bash
set -eu
echo 'keep' > "$(dirname "$0")/../race.hs"
exec "$real_link" "$@"
SH
chmod +x wrappers/link
PATH="$PWD/wrappers:$PATH" expect_exit 1 new race
[[ $(<race.hs) == keep && ! -e race ]]

# テンプレートが無いコピーで展開に失敗しても作成途中の問題は残さない。
mkdir scripts
cp "$command_path" scripts/
command_path=$tmp/scripts/problem.sh
expect_exit 1 new I
[[ -s errors && ! -e I && ! -e I.hs ]]
echo "問題の準備とサンプル実行のテスト成功"
