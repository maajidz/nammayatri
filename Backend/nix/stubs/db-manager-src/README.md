Stub source tree for the optional Multi-Cloud DB Manager flake input.

The real upstream repo is private (`github:nammayatri/Multi-Cloud-DB-Manager`). This
path satisfies `flake.nix` so `nix flake metadata` / `nix develop` work without
fetching it. `Backend/nix/db-manager.nix` is only imported when
`NAMMA_DB_MANAGER=1`.

To enable db-manager in the dev stack:

```bash
export NAMMA_DB_MANAGER=1
nix develop .#backend --override-input db-manager-src github:nammayatri/Multi-Cloud-DB-Manager
```