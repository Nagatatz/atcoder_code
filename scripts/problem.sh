#!/usr/bin/env bash
# 例: problem.sh new contests/abc/430/A → 解答 A.hs と入出力用の A/
set -euo pipefail

usage() {
  echo "usage: $0 {new|test} <問題パス（末尾の .hs や / は不要）>" >&2
  exit 2
}

(( $# == 2 )) || usage
problem=$2
case ${problem##*/} in
  ''|.|..|*.hs) usage ;;
esac
root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
solution=$problem.hs
case $1 in
  test) exec "$root/scripts/run-samples.sh" "$solution" "$problem" ;;
  new) ;;
  *) usage ;;
esac

# リンク切れも既存のものとして扱い、両方が空いている場合だけ作成する。
for path in "$solution" "$problem"; do
  if [[ -e $path || -L $path ]]; then
    echo "既に存在します: $path" >&2
    exit 2
  fi
done

# A/../A の親を mkdir -p すると A 自体が先にできる。最後の .. までは実在を確かめる。
if [[ $problem == */../* && ! -d ${problem%/../*}/.. ]]; then
  echo "親ディレクトリをたどれません: ${problem%/../*}/.." >&2
  exit 2
fi
if [[ $problem == */* ]]; then
  mkdir -p -- "${problem%/*}/"
fi
mkdir -- "$problem"
# コピーが完了してから解答名を付ける。確認後に同名の解答ができても link は上書きしない。
tmp=''
trap '[[ -z $tmp ]] || rm -f -- "$tmp"; rmdir -- "$problem"' EXIT
tmp=$(mktemp -- "$problem/.template.XXXXXX")
cat "$root/template/Main.hs" > "$tmp"
link -- "$tmp" "$solution"
trap - EXIT
rm -- "$tmp"
printf '解答: %s\nサンプル: %s/\n' "$solution" "$problem"
