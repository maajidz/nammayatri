# Backup and restore drill — Srinagar MVP

**Targets (MVP):** RPO **≤ 1 h**, RTO **≤ 4 h** (plan global constraints).  
**Gate:** Complete **staging** drill before Task 9 prod merchant bootstrap; repeat annually and after major schema migrations.

## What to back up

| Asset | Method | Retention | Notes |
|-------|--------|-----------|--------|
| **PostgreSQL** (mobility OLTP + schemas) | Managed **PITR** + nightly logical snapshot (`pg_dump` or provider snapshot) | PITR 7–10 d; nightly 30 d | Railway Postgres HA — enable PITR in dashboard |
| **Passetto Postgres** | Separate instance; same PITR + nightly | Match OLTP policy | Keys loss = ciphertext unrecoverable |
| **Redis cluster** | **Not** primary source of truth | — | Rebuild from Postgres + `nammayatri-init`; document stream loss window |
| **Kafka** | Topic retention + optional mirror to object storage | `location-updates` 3–7 d | MVP: replay from retention; document offset reset for consumers |
| **OSRM graph volume** | Snapshot object storage (S3/R2) | Last 2 monthly builds | Task 3 runbook blue/green |
| **Dhaland secrets metadata** | Git + Passetto key backup procedure | — | No plaintext secrets in git |

## Postgres (operator setup)

1. Enable **continuous backup / PITR** on staging and prod Railway Postgres (or equivalent).  
2. Schedule **verified** nightly snapshot export to sealed bucket (operator credentials).  
3. Record recovery point objective in run log: `max(data_loss_minutes) <= 60`.

## Restore drill (staging) — checklist

Perform on **isolated** scratch DB or empty Railway Postgres **in the staging project** — never against prod.

### Phase A — Prep

- [ ] Announce maintenance window; scale BAP/BPP/allocator to 0 on staging.  
- [ ] Note latest **application migration version** from logs or schema_migrations.  
- [ ] Export current `merchant_id` / test driver IDs for replay comparison (sanitized).

### Phase B — Restore

- [ ] Create new Postgres from **PITR** point `T-30min` OR restore latest nightly snapshot into `atlas_restore_test` database.  
- [ ] Point **jump pod** `DATABASE_URL` at restored instance (via PgBouncer test listener).  
- [ ] Run **read-only** checks:

```bash
psql "$DATABASE_URL" -c "SELECT schema_name FROM information_schema.schemata WHERE schema_name LIKE 'atlas%';"
psql "$DATABASE_URL" -c "SELECT COUNT(*) FROM atlas_app.person;"  # adjust table if empty in stg
```

- [ ] Run mobility **migrations** only if restore is **behind** current release (forward migrate on clone).  
- [ ] Redeploy **passetto** against its restored DB or re-seed keys per `infra/passetto/README.md`.

### Phase C — Replay one ride

- [ ] Wire **one** BAP + BPP pair to restored DB (temporary staging services or feature branch).  
- [ ] Ensure Kafka topic `stg.location-updates` (or unprefixed per env) and Redis cluster available.  
- [ ] Run `nammayatri-init` if fresh Redis.  
- [ ] Execute **search → confirm → track → complete** with **Cash** (Task 8 flow).  
- [ ] Confirm ride row in `atlas_app.booking` / BPP ride tables matches expected lifecycle.

### Phase D — Sign-off

- [ ] **RTO:** Record wall-clock from “restore started” to “ride completed” — target **≤ 4 h** (first drill may be longer; document gap).  
- [ ] **RPO:** Record delta between ride `created_at` and PITR timestamp — target **≤ 1 h** data loss in worst case.  
- [ ] File results in internal task report / ops log.  
- [ ] Tear down scratch DB or revert staging to primary.

## Kafka offset strategy (MVP)

If OLTP restored to time `T0` while Kafka retained later messages:

- Stop `kafka-consumers-exe` (LOCATION_UPDATE).  
- Reset consumer group offset to **earliest** at `T0` **or** recreate group after topic trim (operator choice — document in env).  
- Accept duplicate location events; rely on idempotent consumer paths where present.

For full disaster, prefer **topic prefix per env** (`stg.` / `prod.`) so restored DB and broker retention align by rebuild.

## Secrets rotation (linked)

- No production plaintext in Railway for master keys; use Passetto `ENCRYPT:` fields.  
- Calendar: quarterly **Passetto** key rotation drill (encrypt round-trip from BAP) — separate from DB restore.  
- After restore, **rotate** DB passwords if backup spanned a compromise event.

## Automation (future)

- Provider-native “restore test” job monthly.  
- CI job: restore snapshot to ephemeral instance + migration smoke (no ride replay).

## References

- Task 5 templates: `infra/railway/postgres-pgbouncer.md`  
- Manifest verification: `docs/ops/deploy-manifest.md` §8  
- SLO paging: `docs/ops/slo-alerts.md`