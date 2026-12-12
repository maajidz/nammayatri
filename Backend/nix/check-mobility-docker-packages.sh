#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
CABAL_PROJECT="$ROOT/cabal.project.mobility-docker"
NIX_MAP="$ROOT/nix/mobility-docker-haskell-packages.nix"

mapfile -t cabal_paths < <(grep -E '^\s+(app|lib)/' "$CABAL_PROJECT" | awk '{print $1}' | sort)
mapfile -t nix_paths < <(grep '= pkg "' "$NIX_MAP" | sed 's/.*pkg "\/\(.*\)".*/\1/' | sort)

diff -u <(printf '%s\n' "${cabal_paths[@]}") <(printf '%s\n' "${nix_paths[@]}") || {
  echo "FATAL: cabal.project.mobility-docker paths != mobility-docker-haskell-packages.nix"
  exit 1
}

while IFS= read -r rel; do
  cabal_file="$(find "$ROOT/$rel" -maxdepth 1 -name '*.cabal' | head -1)"
  if [[ -z "$cabal_file" ]]; then
    echo "FATAL: no .cabal under $rel"
    exit 1
  fi
  name="$(grep -E '^name:' "$cabal_file" | awk '{print $2}')"
  attr="$(grep -F "pkg \"/$rel\"" "$NIX_MAP" | sed 's/[[:space:]]*=.*//' | xargs)"
  if [[ "$name" != "$attr" ]]; then
    echo "FATAL: $rel cabal name=$name nix attr=$attr"
    exit 1
  fi
done < <(printf '%s\n' "${cabal_paths[@]}")

echo "OK: mobility-docker package lists aligned (${#cabal_paths[@]} packages)"