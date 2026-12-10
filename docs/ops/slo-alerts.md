# SLOs and alerting — Srinagar MVP

**Authority:** Service level targets in [`/cursor/stores/self/docs/ops/deploy-manifest.md`](../../../../docs/ops/deploy-manifest.md) §6.  
**Implementation:** Prometheus rules in [`deploy/observability/prometheus/rules/srinagar-slo-alerts.yml.example`](../../deploy/observability/prometheus/rules/srinagar-slo-alerts.yml.example).

Measure on **staging** before Task 8 sign-off; tune histogram metric names after first scrape.

## SLI / SLO table

| SLI | Pilot target | Alert when | Severity | Runbook anchor |
|-----|--------------|------------|----------|----------------|
| Rider **search** latency | **p95 ≤ 3 s** | p95 > 3 s for 10 m | warning | Check OSRM, LTS nearby, BAP DB pool |
| **Allocator** assign time | **p95 ≤ 12 s** | p95 > 12 s for 10 m | warning | Allocator logs, notification-service, Redis streams |
| **GPS ingest** accept | **p95 ≤ 500 ms** | p95 > 500 ms for 10 m | warning | driver-proxy → LTS path, Redis cluster |
| Core API availability (BAP, driver-proxy, gateway) | **≥ 99.5%** / month | Synthetic probe fail 2 m | **critical** | Ingress TLS, Railway health, dependency graph |
| Kafka `LOCATION_UPDATE` lag | **< 30 s** steady state | lag > 30 s for 5 m | **critical** | Consumer pods, broker, topic partitions |
| LTS Redis memory | **< 80%** maxmemory | > 80% 10 m / > 90% 5 m | warn / **critical** | Geo key TTL, driver count, cluster scale |

## Error budget — page immediately

Per deploy-manifest §6 (no deferral):

| Condition | Alert name (example) |
|-----------|----------------------|
| Allocator process down or panic loop | `AllocatorDown` |
| `kafka-consumers-exe` LOCATION_UPDATE crash | `LocationUpdateConsumerLag` + process alert |
| Passetto unreachable from BAP/BPP | `PassettoUnreachable` |
| BAP or driver-proxy down | `BAPDown`, `DriverProxyDown` |

**Task 11+:** `PaymentWebhookSignatureFailures` on Razorpay webhook surface.

## Routing

| Severity | Channel | Response target |
|----------|---------|-----------------|
| critical | PagerDuty / phone | Ack ≤ 15 min (pilot on-call) |
| warning | Slack `#srinagar-ops` | Triage ≤ 4 h business hours |
| info | Slack or email digest | Weekly SLO review |

## Synthetic monitoring

Blackbox checks (see `deploy/observability/prometheus/prometheus.yml.example`):

- `https://api-rider.<domain>/ready` (or documented health)
- `https://api-driver.<domain>/ui/driver/health` (**verify path**)
- TLS cert expiry < 14 days → warning

Record **availability** and **latency** as SLI inputs; exclude planned maintenance windows.

## Dashboards (minimum panels)

1. **Edge:** probe success, search p95, 5xx rate by service  
2. **Allocation:** assign latency p95, allocator errors, notification send latency  
3. **Data plane:** Kafka lag, Redis memory %, Postgres connections via PgBouncer  
4. **Business (pilot):** active rides, searches/min (from logs or metrics if exposed)

## Review cadence

- **Weekly:** compare SLI vs target; adjust alert thresholds after Kashmir map + real GPS (Task 8).  
- **Pre prod (Task 9):** sign off that critical alerts fired at least once in staging (game day or chaos toggle).

## Related

- Ingress probes: [`deploy/ingress/probe-matrix.md`](../../deploy/ingress/probe-matrix.md)  
- Backup / RPO-RTO: [`backup-restore-drill.md`](backup-restore-drill.md)  
- Data plane: [`/cursor/stores/self/docs/ops/data-plane-checklist.md`](../../../../docs/ops/data-plane-checklist.md)