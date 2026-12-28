#!/usr/bin/env bash
# Docker とネイティブ環境で同じコンパイラ・ビルドツールを使う。
set -euo pipefail
ghc_version=$(ghc --numeric-version)
cabal_version=$(cabal --numeric-version)
echo "GHC $ghc_version, cabal $cabal_version"
if [[ "$ghc_version" != 9.8.4 || "$cabal_version" != 3.14.2.0 ]]; then
  echo 'GHC 9.8.4 と cabal 3.14.2.0 を PATH に設定してください' >&2
  exit 1
fi

for tool in opt llc; do
  version=$("$tool" --version)
  echo "$tool ${version%%$'\n'*}"
  if [[ "$version" != *"LLVM version 15."* ]]; then
    echo "$tool は LLVM 15 が必要です" >&2
    exit 1
  fi
done
