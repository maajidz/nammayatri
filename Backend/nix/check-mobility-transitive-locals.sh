#!/usr/bin/env bash
# Static closure: every local build-depends reachable from mobility exe hosts must be
# listed in cabal.project.mobility-docker (catches whatsapp-bot-class drift without Nix).
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
exec python3 - "$ROOT" <<'PY'
import re
import sys
from pathlib import Path

root = Path(sys.argv[1])
cabal_project = (root / "cabal.project.mobility-docker").read_text()

def project_paths() -> list[str]:
    paths = []
    in_packages = False
    for line in cabal_project.splitlines():
        if line.strip() == "packages:":
            in_packages = True
            continue
        if in_packages:
            s = line.strip()
            if not s:
                break
            if s.startswith("app/") or s.startswith("lib/"):
                paths.append(s)
            else:
                break
    return paths

def cabal_file_for(rel: str) -> Path:
    d = root / rel
    cabs = list(d.glob("*.cabal"))
    if not cabs:
        raise SystemExit(f"FATAL: no .cabal under {rel}")
    return cabs[0]

def cabal_name(path: Path) -> str:
    for line in path.read_text().splitlines():
        m = re.match(r"^name:\s*(\S+)", line)
        if m:
            return m.group(1)
    raise SystemExit(f"FATAL: no name: in {path}")

path_to_name = {rel: cabal_name(cabal_file_for(rel)) for rel in project_paths()}
name_to_path = {v: k for k, v in path_to_name.items()}
mobility_locals = set(name_to_path)

monorepo_local_names: set[str] = set()
for cabal in root.rglob("*.cabal"):
    if "dist-newstyle" in cabal.parts:
        continue
    try:
        monorepo_local_names.add(cabal_name(cabal))
    except SystemExit:
        pass

# Exe host package directories (cabal package names resolved at runtime)
exe_host_paths = [
    "app/rider-platform/rider-app/Main",
    "app/provider-platform/dynamic-offer-driver-app/Main",
    "app/rider-platform/rider-app-drainer",
    "app/provider-platform/dynamic-offer-driver-drainer",
    "app/provider-platform/dynamic-offer-driver-app/Allocator",
    "app/rider-platform/rider-app/Scheduler",
    "lib/producer",
    "app/kafka-consumers",
]

def build_dep_names(cabal: Path) -> set[str]:
    text = cabal.read_text()
    names: set[str] = set()
    in_deps = False
    for line in text.splitlines():
        if re.match(r"^\s*build-depends:\s*", line):
            in_deps = True
            rest = re.sub(r"^\s*build-depends:\s*", "", line)
            if rest.strip():
                line = rest
            else:
                continue
        if in_deps:
            if re.match(r"^\S", line) and not line.startswith(","):
                in_deps = False
                continue
            stripped = line.strip()
            if not stripped or stripped == "--":
                continue
            chunk = re.sub(r"--.*", "", line)
            chunk = chunk.lstrip(" ,")
            if not chunk:
                continue
            chunk = chunk.replace("{", " ").replace("}", " ")
            for token in re.split(r"[,\s]+", chunk):
                token = token.strip().lstrip(",")
                if not token or token in ("(", ")"):
                    continue
                pkg = re.sub(r"[>=<].*$", "", token).split(":")[0]
                if pkg and pkg[0].islower() and pkg != "base":
                    names.add(pkg)
    return names

visited: set[str] = set()
missing: set[str] = set()
stack = [cabal_name(cabal_file_for(p)) for p in exe_host_paths]

while stack:
    pkg = stack.pop()
    if pkg in visited:
        continue
    visited.add(pkg)
    if pkg not in name_to_path:
        if pkg in monorepo_local_names:
            missing.add(pkg)
        continue
    rel = name_to_path[pkg]
    for dep in build_dep_names(cabal_file_for(rel)):
        if dep in monorepo_local_names:
            stack.append(dep)

if missing:
    print("FATAL: local packages missing from cabal.project.mobility-docker closure:")
    for m in sorted(missing):
        print(f"  {m}")
    raise SystemExit(1)

required = mobility_locals
if not required.issubset(visited):
    extra = sorted(required - visited)
    print("FATAL: mobility-docker lists locals not reachable from exe hosts (stale entries?):")
    for m in extra[:20]:
        print(f"  {m}")
    raise SystemExit(1)

print(f"OK: transitive local closure covered ({len(visited)} locals reachable from exe hosts)")
PY