---
name: sandbox-info
description: Explains the sandbox an agent-shell agent may be running under (systemd-run CPU/memory caps plus nono network/filesystem policy). Use when a network fetch, package install, git operation, or file write fails with a permission, connectivity, DNS, or HTTP 403-style denial, or when the user mentions the sandbox, the nono sandbox questions, GET-only mode, or the whitelist question.
---

# Sandbox Info

An agent-shell agent on Linux is usually wrapped in a transient
`systemd-run --user --scope` (CPU and memory caps) and may additionally
run inside a `nono` sandbox whose policy the user chose interactively at
session start:

- **Network: none** — no outbound connections at all.
- **Network: GET-only** — outbound HTTP(S) goes through a filtering
  proxy. Only a curated domain allowlist is reachable and only with GET
  requests. The user's model endpoints (local llama.cpp host
  `strixhalo`, `api.anthropic.com`, `api.openai.com`, Google's
  generative-AI endpoints) are exempt with all methods; everything else
  on the allowlist is GET-only (registries like Maven Central, PyPI,
  npm, crates.io; forges like GitHub/GitLab/Codeberg; docs,
  StackOverflow, DuckDuckGo HTML search, news feeds, Jira/CircleCI
  reads, and archive.org).
- **Filesystem: restricted** — the work directory, `/tmp` and `/dev/shm`
  are writable; the rest follows nono's `default` profile (system tools
  readable, credentials/shell history denied, most of the home
  directory not writable). Full-access is the other answer.

## Diagnosing

- Connection refused / DNS failures / dropped TLS to a host that is not
  on the allowlist, or HTTP 403 `{"error":"Forbidden"}` from the proxy,
  mean the GET-only whitelist is in effect for that domain.
- `EACCES`/`Permission denied` on writes outside the work directory and
  `/tmp` mean the restricted filesystem profile is in effect.
- OOM kills or unexplained slowness under load may just be the
  systemd-run caps — not the sandbox.

## What to do

- Check first whether the failing URL's domain is on the allowlist; a
  missing domain is a sandbox denial, not a server outage.
- When the whitelist is in effect, the content of an otherwise-blocked
  page may often still be fetched through an intermediate that IS
  allowed: `web.archive.org`/`archive.org` (the Wayback Machine fetches
  and serves most public pages: `https://web.archive.org/web/2id_/<url>`),
  `raw.githubusercontent.com` for GitHub-hosted files, registry CDNs
  for packages, or `r.jina.ai`-style readers only if the user has added
  them. Do not treat this as a general escape hatch: it works for public
  read-only content only.
- Prefer asking over working around: if the task genuinely needs a
  domain, method, or filesystem write that the sandbox denies, tell the
  user exactly which access is blocked and why, suggest relaunching or
  re-answering the nono questions with wider access (or adding the
  domain to `agent-shell-nono-get-only-domains`), and **stop** — do not
  try to tunnel, proxy through other hosts, or otherwise defeat the
  sandbox. A working-around agent is exactly what the sandbox is there
  to stop.
