---
name: sandbox-info
description: Explains the sandbox an agent-shell agent may be running under (systemd-run CPU/memory caps plus nono network/filesystem policy). Use when a network fetch, package install, git operation, or file write fails with a permission, connectivity, DNS, or HTTP 403-style denial, or when the user mentions the sandbox, the nono sandbox questions, GET-only mode, or the whitelist question.
---

# Sandbox Info

An agent-shell agent on Linux is usually wrapped in a transient
`systemd-run --user --scope` (CPU and memory caps) and may additionally
run inside a `bwrap` sandbox that imposes filesystem restrictions.

## Diagnosing

- Connection refused / DNS failures / dropped TLS to a host that is not
  on the allowlist, or HTTP 403 `{"error":"Forbidden"}` from the proxy,
  mean the GET-only whitelist is in effect for that domain.
- `EACCES`/`Permission denied` on writes outside the work directory and
  `/tmp` mean the restricted filesystem profile is in effect.
- OOM kills or unexplained slowness under load may just be the
  systemd-run caps — not the sandbox.

## What to do

- Always ask, never try to work around: if the task genuinely needs access that
  the sandbox denies, tell the user exactly which access is blocked and why and
  **stop** and wait for the user to take action – do not try to tunnel, proxy
  through other hosts, or otherwise defeat the sandbox. A working-around agent
  is exactly what the sandbox is there to stop.
