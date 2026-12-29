#!/usr/bin/env bash
# 1つの解答をビルドし、ディレクトリ直下の *.in と *.out を順に検査する。
set -euo pipefail

sample_error() {
  echo "$*" >&2
  exit 2
}

limit=2
if [[ ${1-} == --timeout ]]; then
  [[ ${2-} =~ ^[1-9][0-9]*$ ]] || sample_error "--timeout には正の整数秒を指定してください"
  limit=$2
  shift 2
fi
(( $# == 2 )) || sample_error "usage: $0 [--timeout seconds] <solution.hs> <sample-dir>"
root=$(cd "$(dirname "$0")/.." && pwd)
dir=$2
[[ -d $dir && -r $dir && -x $dir ]] || sample_error "ディレクトリを読めません: $dir"
[[ $dir == /* ]] || dir=$PWD/$dir

# 解答のロケールを変えずにファイル名のバイト順で列挙する。
collect_samples() {
  local LC_ALL=C input output
  shopt -s nullglob
  inputs=("$dir"/*.in)
  for input in "${inputs[@]}"; do
    output=${input%.in}.out
    [[ -f $input && -r $input ]] || sample_error "入力を読めません: $input"
    [[ -f $output && -r $output ]] || sample_error "期待出力を読めません: $output"
  done
  for output in "$dir"/*.out; do
    input=${output%.out}.in
    [[ -f $input ]] || sample_error "入力がありません: $input"
  done
  (( ${#inputs[@]} > 0 )) || sample_error "サンプルがありません: $dir"
}

collect_samples
command -v timeout >/dev/null || sample_error "GNU timeout が必要です"
command -v diff >/dev/null || sample_error "diff が必要です"
bin=$("$root/scripts/build-solution.sh" "$1") || sample_error "ビルド失敗: $1"
cd "$root"
[[ -f $bin && -x $bin ]] || sample_error "実行ファイルを確認できません: $bin"
tmp=$(mktemp -d) || sample_error "一時ディレクトリを作成できません"
trap 'rm -rf "$tmp"' EXIT

pass=0
fail=0
for input in "${inputs[@]}"; do
  name=${input##*/}
  name=${name%.in}
  # 解答自身の exit 124 / 137 も時間切れと区別する。内側の Bash は
  # TERM 後も解答を待ち、応答しない場合は timeout が1秒後に強制終了する。
  # $1 と $2 は内側の Bash で展開する。
  # shellcheck disable=SC2016
  if status=$(timeout -k 1 "$limit" bash -c '
    trap : TERM
    code=0
    "$1" > "$2" || code=$?
    echo "$code"
  ' bash "$bin" "$tmp/actual" < "$input"); then
    if [[ $status != 0 ]]; then
      echo "FAIL $name (exit=$status)"
    elif diff -u -L "$name.out" -L "$name.actual" -- "${input%.in}.out" "$tmp/actual"; then
      echo "PASS $name"
      pass=$((pass + 1))
      continue
    else
      (( $? == 1 )) || sample_error "比較できません: $name"
      echo "FAIL $name (diff)"
    fi
  else
    status=$?
    case $status in
      124|137) echo "TIMEOUT $name (${limit}s)" ;;
      *) sample_error "実行できません: $name (exit=$status)" ;;
    esac
  fi
  fail=$((fail + 1))
done
echo "pass=$pass fail=$fail"
(( fail == 0 ))
