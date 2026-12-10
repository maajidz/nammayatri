# Flake input pins — `nammayatri` @ `4b742bf`

Captured from upstream `flake.lock` at commit [`4b742bf92496e4976bf1e52e0ba84c0fbbf1ddba`](https://github.com/nammayatri/nammayatri/commit/4b742bf92496e4976bf1e52e0ba84c0fbbf1ddba). After you fork, **record any deliberate repoint** in git history (do not float inputs on prod branches).

## When to fork/pin inputs

| Input | Upstream URL | Locked `rev` @ 4b742bf | Fork? |
|-------|--------------|------------------------|-------|
| `common` | `github:nammayatri/common` | `deccce98dbefdc8e26dc2fb71c35fa1eed604fd9` | Rarely |
| `shared-kernel` | `github:nammayatri/shared-kernel` | `f72c71a549dcacb4b01217a9bf7085963a900a70` | **Yes** for Razorpay / payment patches |
| `beckn-gateway` | `github:nammayatri/beckn-gateway` | `7a27f9e305a3dad4f20900b96b24c4e2610a7496` | If you patch gateway |
| `location-tracking-service` | `github:nammayatri/location-tracking-service` | `0e9a41b0ac1b2d58e78e1ef6924309fb2b1e688c` | If you patch LTS |
| `notification-service` | `github:nammayatri/notification-service` | `02e4346bcde205442268ee1e581591b4270b84a5` | If you patch notifications |
| `namma-dsl` | `github:nammayatri/namma-dsl` | `ed53621945c6cab006d442ca84c5170dfbc8d90f` | Unlikely for Srinagar MVP |
| `passetto` | `github:nammayatri/passetto/use-crypton` | `a1e0a291115125de01458f8830f781b868bf5eb4` | Only if encryption service patched |
| `services-flake` | `github:juspay/services-flake` | (see lock) | Pin; third-party |

**Note:** Full 40-char revs are in `/agent/repos/nammayatri/flake.lock` or your fork after `git checkout 4b742bf`.

## Repointing `flake.nix` to your forks

Example (after creating `YOUR_ORG/shared-kernel`):

```nix
shared-kernel = {
  url = "github:YOUR_ORG/shared-kernel";
  inputs.nixpkgs.follows = "nixpkgs";
};
```

Then update the lockfile in a controlled commit:

```bash
nix flake lock --update-input shared-kernel
# or pin exact commit:
nix flake lock --override-input shared-kernel github:YOUR_ORG/shared-kernel/<full-sha>
```

Keep `inputs.*.follows` chains aligned with upstream `flake.nix` unless you know the transitive breakage risk.

## Inputs you will change for Srinagar (later tasks)

| Task | Input / file | Change |
|------|----------------|--------|
| Task 3 OSRM | `osrm-pbf` (non-flake URL) | Point to northern-zone or vendored Kashmir PBF; sync `openStreetDataFileName` in `osrm.nix` |
| Task 7 dhall | In-repo only | `Backend/dhall-configs/srinagar-staging/` — no flake input |
| Task 11 Razorpay | `shared-kernel` | Fork + pin |

## Optional: Multi-Cloud DB Manager

XOXO Cabs defaults **off** so `nix flake` never fetches the private upstream repo. The flake input `db-manager-src` points at `Backend/nix/stubs/db-manager-src`.

```bash
export NAMMA_DB_MANAGER=1
nix develop .#backend --override-input db-manager-src github:nammayatri/Multi-Cloud-DB-Manager
```

## Verification

```bash
nix flake metadata
nix flake check   # may be heavy; CI uses targeted builds
```

## AGPL reminder

`shared-kernel` and `nammayatri` are AGPL-3.0. Forks that modify and deploy over a network must comply with AGPL source-offer obligations — see `docs/legal/agpl-review-notes.md`.