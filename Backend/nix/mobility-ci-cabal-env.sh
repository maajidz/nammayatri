# shellcheck shell=bash
# Cabal env for docker-mobility CI (same pattern as cabal-main-push.yaml).
mobility_ci_cabal_env() {
  export CABAL_DIR="${CABAL_DIR:-${GITHUB_WORKSPACE:-$PWD}/Backend/.cabal-dir-mobility}"
  mkdir -p "$CABAL_DIR"
  printf 'active-repositories: :none\n' >"$CABAL_DIR/config"
  export CABAL_CONFIG="$CABAL_DIR/config"
  rm -rf "$CABAL_DIR/store"
  mkdir -p "$CABAL_DIR/store/ghc-$(ghc --numeric-version)"
  ghc-pkg init "$CABAL_DIR/store/ghc-$(ghc --numeric-version)/package.db" 2>/dev/null || true
}