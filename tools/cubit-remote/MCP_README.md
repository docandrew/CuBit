# CuBit MCP Bridge (`cubit-mcp`)

`cubit-mcp` is a zero-dependency (Python 3 stdlib) **Model Context Protocol (MCP) JSON-RPC 2.0 stdio server** that lets a host AI agent (Antigravity, Claude Code, etc.) inspect, build, test, and screenshot a CuBit machine over `ccl-remote`'s mTLS transport.

## Security Model: Dedicated Agent Trust Domain

Every remote agent session on CuBit is gated by two layers:

1. **Device-side Unspoofable Compositor Agent Consent Card (`Agent_Consent_Protocol`):**
   - `ccl-remote` authenticates the host's mTLS client certificate fingerprint (SHA-256) and asks `desktop.svc` to display the Compositor Consent Card.
   - Upon human approval, CuBit spawns a dedicated **Agent Trust Domain** (`Agent_Domain`) with explicit TTL (`1 hour`), live Pause/Wipe controls, and per-scope checkboxes (`Build & test`, `Upgrade apps`, `Capture screenshots`, `Network LAN`, `Read personal`).
   - Personal/Vault secrets (`secrets.svc`) are never ambiently readable by the remote session.
2. **Client-side Guardrails (`cubit-mcp`):**
   - `--read-only` removes and blocks all mutating tools (`cubit_write_file`, `cubit_rm`, `cubit_build`).
   - `--audit-log PATH` appends a structured JSONL audit record for every tool invocation (file contents redacted to byte length).

## Quick Start

1. Pair the host with your CuBit machine (once):
   ```bash
   tools/cubit-remote/cubit-remote pair 192.168.1.42 --name laptop \
     --ca /path/to/ca.pem --cert /path/to/agent.crt --key /path/to/agent.key
   ```

2. Add `cubit-mcp` to your MCP client configuration:
   ```json
   {
     "mcpServers": {
       "cubit": {
         "command": "/home/doc/git/cubit/tools/cubit-remote/cubit-mcp",
         "args": ["--host", "laptop", "--audit-log", "/tmp/cubit-mcp-audit.jsonl"]
       }
     }
   }
   ```
   For pure observation agents (logs, metrics, ps, eval, read-only files, screenshots), add `"--read-only"` to `"args"`.

## Exposed MCP Tools (14)

| Tool | Scope | Description |
| :--- | :--- | :--- |
| `cubit_hello` | `diagnose` | Verify mTLS link and list active Agent Trust Domain grants |
| `cubit_ps` | `diagnose` | List running CuBit processes (`(proc.list)`) |
| `cubit_logs` | `diagnose` | Read structured `logstore` records (`service`, optional `from_ms`/`to_ms`) |
| `cubit_metrics_series` | `diagnose` | Discover `metrics.svc` series |
| `cubit_metrics_window` | `diagnose` | Compute count, rate, and p50/p90/p99/p999 window statistics |
| `cubit_eval` | `diagnose` | Evaluate typed CCL within the remote session's granted interfaces |
| `cubit_ls` | `files` | List files in `workspace`, `to-device`, `to-host`, or `captures` |
| `cubit_stat` | `files` | Stat file size and SHA-256 digest |
| `cubit_read_file` | `files` | Download UTF-8 file with SHA-256 verification |
| `cubit_write_file` | `files` (mutating) | Upload UTF-8 file atomically with SHA-256 verification |
| `cubit_rm` | `files` (mutating) | Delete file in workspace |
| `cubit_build` | `builds` (mutating) | Run `ccl-build` on a workspace component and stream output |
| `cubit_screenshot` | `capture` | Capture desktop PNG (returns MCP `image` content block) |
| `cubit_system_generations` | `diagnose` | Inspect immutable system generations and active pins |
