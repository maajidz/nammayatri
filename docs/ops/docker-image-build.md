# Docker image build — `dockerImage` flake output

Source: [`Backend/nix/docker.nix`](https://github.com/nammayatri/nammayatri/blob/4b742bf/Backend/nix/docker.nix) and [`Backend/default.nix`](https://github.com/nammayatri/nammayatri/blob/4b742bf/Backend/default.nix) (`packages.nammayatri` → `/opt/app` layout).

## Prerequisites

- **OS:** Linux `x86_64` (`dockerImage` is `lib.optionalAttrs pkgs.stdenv.isLinux`).
- **Nix:** flakes enabled; same `nixConfig.max-call-depth` as upstream `flake.nix`.
- **Resources:** Full Haskell compile inside the image build can take **hours** and **≥32 GB RAM** without cache hits. Upstream `cabal-main-push` prebuilds binaries and sets `LOCAL_BINARIES_PATH` for faster images — see §4.
- **Docker:** optional locally; output is an OCI layer tarball loadable via `docker load`.

## Standard build (from-source binaries)

From repository root with **clean git** (short tag uses `self.rev`; dirty trees use `dev`):

```bash
cd nammayatri
nix build .#dockerImage --print-out-paths
```

Equivalent per-system attribute (CI):

```bash
nix build .#packages.x86_64-linux.dockerImage --print-out-paths
```

### Expected artifacts

| Output | Description |
|--------|-------------|
| Store path printed by `--print-out-paths` | gzip-compressed Docker image (Nix `dockerTools.buildImage`) |
| `./result` | Symlink to that path when not using `--no-link` |
| Image name | `ghcr.io/nammayatri/nammayatri` (override in fork — see §5) |
| Image tag | 6-char git `rev` or `dev`; prefix with env `DOCKER_TAG_PREFIX` |

Load locally:

```bash
docker load -i "$(nix build .#dockerImage --no-link --print-out-paths)"
```

Inspect:

```bash
nix eval --raw .#packages.x86_64-linux.dockerImage.imageName
nix eval --raw .#packages.x86_64-linux.dockerImage.imageTag
```

### Image filesystem layout

- **`/bin/*`** — Haskell executables from `packages.nammayatri`.
- **`/opt/app/*`** — symlinks to each exe; **`/opt/app/dhall-configs`**, **`/opt/app/swagger`**.
- **Extra tools in image:** `cacert`, `awscli`, `postgresql+postgis`, `gdal`, `curl`, `wkhtmltopdf`, `zbar`, `qrencode`, `openssh`, `sshpass`, etc. (see `copyToRoot` in `docker.nix`).
- **Default `Cmd`:** `rider-app-exe` (override in orchestrator).
- **Build-time check:** `extraCommands` runs `ls opt/app/swagger`.

Smoke after load:

```bash
docker run --rm IMAGE:TAG /opt/app/rider-app-exe --help
# or binary on PATH:
docker run --rm IMAGE:TAG rider-app-exe --help
```

## Push to GHCR (manual)

```bash
IMAGE="$(nix eval --raw .#packages.x86_64-linux.dockerImage.imageName):$(nix eval --raw .#packages.x86_64-linux.dockerImage.imageTag)"
nix build .#packages.x86_64-linux.dockerImage -o ./docker-result
gunzip -c ./docker-result > image.tar || cp ./docker-result image.tar
echo "$GITHUB_TOKEN" | crane auth login ghcr.io -u YOUR_USER --password-stdin
crane push image.tar "ghcr.io/YOUR_ORG/nammayatri-mobility:${GITHUB_SHA::7}"
```

## Fast path — `LOCAL_BINARIES_PATH` (upstream CI)

When `LOCAL_BINARIES_PATH` is set to an absolute path of prebuilt `bin/` (+ layout), `docker.nix` wraps those exes instead of building `self'.packages.nammayatri`:

```bash
export LOCAL_BINARIES_PATH=/path/to/staging/bin
export DOCKER_TAG_PREFIX="ci-"
nix build .#packages.x86_64-linux.dockerImage --impure
```

Staging dir must match what `cabal-main-push.yaml` uploads (binaries + `opt/app` tree). Use this on GitHub Actions large runners if full Nix compile is too slow.

## Mobility cabal CI shell (do not regress)

XOXO `docker-mobility.yml` uses **`nix develop .#mobility-cabal-ci`**, not `.#backend`:

- **`haskellProjects.mobility-docker`**: `defaults.packages = lib.mkForce { }`; mobility locals only in `packages = mobilityDockerLocalPackages // …` (run **#15** dual-`source`).
- **`devShells.mobility-cabal-ci`**: `shellFor { packages = p: map (n: p.${n}) mobilityDockerPackageNames; }` — never `inputsFrom` the default Haskell devShell (runs **#7**, **#14** fat `shellFor`).
- **`lib/whatsapp-bot`** must stay in mobility-docker locals (IFD for `rider-app`, run **#17**) even though it is not a shard exe.
- Cabal isolation: `Backend/nix/mobility-ci-cabal-env.sh` → `active-repositories: :none`; use inside single-quoted `bash -c '…'` in CI.
- Shared Hackage pins: `Backend/nix/haskell-project-common.nix` (used by `default` and `mobility-docker`).
- List lint: `Backend/nix/check-mobility-docker-packages.sh` (+ pre-commit hook `mobility-docker-packages`).

Preflight smoke (Linux):

```bash
export NIX_CONFIG='max-call-depth = 1000000'
nix develop .#mobility-cabal-ci --accept-flake-config --command bash -lc '
  source Backend/nix/mobility-ci-cabal-env.sh
  mobility_ci_cabal_env
  ghc-pkg field uri-encode version
  cd Backend && cabal build --project-file=cabal.project.mobility-docker --disable-tests \
    producer:exe:producer-exe --dry-run
'
```

## Fork-specific: GHCR image name

Upstream hardcodes:

```nix
imageName = "ghcr.io/nammayatri/nammayatri";
```

In your fork, change `imageName` in `Backend/nix/docker.nix` to e.g. `ghcr.io/YOUR_ORG/nammayatri-mobility`, or push with `crane` to a different tag after build.

## VM status (Task 4 worker)

This Project VM at Task 4 time: **`nix` not installed** — build **not executed** here. Commands above are validated against upstream sources @ `4b742bf` only.