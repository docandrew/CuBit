#!/usr/bin/env python3
"""
Async HTTP/1.1 load generator & verification harness for live CuBit KVM
`httpd-bench.app` (stress-testing scaled netstack.svc + filesystem.svc).
"""
import asyncio
import json
import os
import statistics
import sys
import time


async def read_http_response(reader: asyncio.StreamReader) -> tuple[int, bytes]:
    hdr = await reader.readuntil(b"\r\n\r\n")
    lines = hdr.split(b"\r\n")
    status = int(lines[0].split(b" ")[1])
    clen = 0
    for ln in lines[1:]:
        low = ln.lower()
        if low.startswith(b"content-length:"):
            clen = int(low.split(b":", 1)[1].strip())
    body = await reader.readexactly(clen) if clen > 0 else b""
    return status, body


async def keepalive_worker(
    host: str,
    port: int,
    path: str,
    reqs: int,
    expected_body: bytes | None,
    latencies_ms: list[float],
    errors: list[str],
    ready_barrier: asyncio.Barrier | None = None,
    t_start: list[float] | None = None,
) -> None:
    req_bytes = (
        f"GET {path} HTTP/1.1\r\nHost: cubit\r\nConnection: keep-alive\r\n\r\n"
    ).encode("ascii")
    try:
        reader, writer = await asyncio.open_connection(host, port)
    except Exception as exc:
        errors.append(f"connect failed: {exc}")
        if ready_barrier is not None:
            try:
                await ready_barrier.wait()
            except Exception:
                pass
        return

    try:
        # Warmup request ensures the TCP handshake through SLIRP to CuBit is
        # fully established before synchronizing all workers at the barrier.
        writer.write(req_bytes)
        await writer.drain()
        status, body = await read_http_response(reader)
        if status != 200:
            errors.append(f"warmup HTTP {status} on {path}")
            return
        if ready_barrier is not None:
            await ready_barrier.wait()
        if t_start is not None and t_start[0] == 0.0:
            t_start[0] = time.perf_counter()
        for _ in range(reqs):
            t0 = time.perf_counter()
            writer.write(req_bytes)
            await writer.drain()
            status, body = await read_http_response(reader)
            dt_ms = (time.perf_counter() - t0) * 1000.0
            if status != 200:
                errors.append(f"HTTP {status} on {path}")
                return
            if expected_body is not None and body != expected_body:
                errors.append(
                    f"body mismatch on {path}: got {len(body)} bytes, expected {len(expected_body)}"
                )
                return
            latencies_ms.append(dt_ms)
    except Exception as exc:
        errors.append(f"worker error on {path}: {exc}")
    finally:
        writer.close()
        try:
            await writer.wait_closed()
        except Exception:
            pass


async def run_keepalive_phase(
    name: str,
    host: str,
    port: int,
    path: str,
    conns: int,
    reqs_per_conn: int,
    expected_body: bytes | None,
) -> dict:
    latencies: list[float] = []
    errors: list[str] = []
    t_start = [0.0]
    barrier = asyncio.Barrier(conns) if conns > 1 else None
    t0 = time.perf_counter()
    await asyncio.gather(
        *[
            keepalive_worker(
                host, port, path, reqs_per_conn, expected_body, latencies, errors, barrier, t_start
            )
            for _ in range(conns)
        ]
    )
    elapsed = time.perf_counter() - (t_start[0] if t_start[0] > 0.0 else t0)
    if errors:
        raise RuntimeError(f"Phase {name} failed with {len(errors)} errors: {errors[:3]}")
    total = len(latencies)
    latencies.sort()
    rps = total / elapsed if elapsed > 0 else 0.0
    p50 = latencies[int(total * 0.50)]
    p95 = latencies[int(total * 0.95)]
    p99 = latencies[min(total - 1, int(total * 0.99))]
    mbps = (
        (total * len(expected_body) / (1024 * 1024)) / elapsed
        if expected_body and elapsed > 0
        else 0.0
    )
    extra = f" | {mbps:6.2f} MiB/s" if expected_body and len(expected_body) >= 1024 else ""
    print(
        f"httpd-stress: [{name:22s}] C={conns:3d} reqs={total:5d} "
        f"time={elapsed:5.2f}s | {rps:8.1f} req/s | "
        f"p50={p50:5.2f}ms p95={p95:5.2f}ms p99={p99:5.2f}ms{extra}",
        flush=True,
    )
    return {"reqs": total, "rps": rps, "p50": p50, "p95": p95, "p99": p99}


async def run_churn_phase(host: str, port: int, waves: int, width: int) -> None:
    req_bytes = b"GET /health HTTP/1.1\r\nHost: cubit\r\nConnection: close\r\n\r\n"
    errors: list[str] = []
    t0 = time.perf_counter()

    async def one_conn() -> None:
        try:
            reader, writer = await asyncio.open_connection(host, port)
            writer.write(req_bytes)
            await writer.drain()
            status, body = await read_http_response(reader)
            if status != 200 or body != b"OK":
                errors.append(f"bad churn response {status} {body!r}")
            writer.close()
            await writer.wait_closed()
        except Exception as exc:
            errors.append(f"churn err: {exc}")

    for _ in range(waves):
        await asyncio.gather(*[one_conn() for _ in range(width)])
        await asyncio.sleep(0.05)
    elapsed = time.perf_counter() - t0
    if errors:
        raise RuntimeError(f"Churn phase failed: {errors[:3]}")
    total = waves * width
    print(
        f"httpd-stress: [{'conn-churn':22s}] C={width:3d} conns={total:4d} "
        f"time={elapsed:5.2f}s | {total / elapsed:8.1f} conn/s | 0 errors",
        flush=True,
    )


async def single_get(host: str, port: int, path: str) -> tuple[int, bytes]:
    reader, writer = await asyncio.open_connection(host, port)
    try:
        req = f"GET {path} HTTP/1.1\r\nHost: cubit\r\nConnection: close\r\n\r\n".encode("ascii")
        writer.write(req)
        await writer.drain()
        return await read_http_response(reader)
    finally:
        writer.close()
        try:
            await writer.wait_closed()
        except Exception:
            pass


async def run_all(host: str, port: int, serial_log: str, timeout_s: float) -> int:
    # Wait for guest server to announce READY in serial log
    deadline = time.monotonic() + timeout_s
    ready = False
    while time.monotonic() < deadline:
        if os.path.exists(serial_log):
            if b"httpd-bench: READY " in open(serial_log, "rb").read():
                ready = True
                break
        await asyncio.sleep(0.1)
    if not ready:
        print("httpd-stress: FAIL guest httpd-bench did not become READY", file=sys.stderr)
        return 1

    # Give QEMU hostfwd a moment to settle
    await asyncio.sleep(0.1)

    expected_4k = (b"CuBit-HTTP-Static-Payload-4096B!" * 128)[:4096]

    # Phase 1: Pure netstack keep-alive concurrency sweep
    # (Note: QEMU libslirp caps simultaneous hostfwd sockets around ~60, so
    #  C=48 exercises live KVM without hitting libslirp's host-side cap;
    #  TAP/bridge networking unlocks CuBit's full 1,024-session ceiling.)
    await run_keepalive_phase("keepalive-C1", host, port, "/health", 1, 250, b"OK")
    await run_keepalive_phase("keepalive-C16", host, port, "/health", 16, 150, b"OK")
    await run_keepalive_phase("keepalive-C32", host, port, "/health", 32, 150, b"OK")
    await run_keepalive_phase("keepalive-C48", host, port, "/health", 48, 125, b"OK")

    # Phase 2: 4 KiB cached static payload (netstack bulk throughput)
    await run_keepalive_phase(
        "static-cached-4K-C32", host, port, "/static/cached", 32, 60, expected_4k
    )

    # Phase 3: 4 KiB live filesystem.svc read per HTTP request
    await run_keepalive_phase(
        "static-disk-4K-C16", host, port, "/static/disk", 16, 25, expected_4k
    )

    # Phase 4: Short-lived connection churn (slot recycle stress)
    await asyncio.sleep(0.15)
    await run_churn_phase(host, port, waves=8, width=8)

    # Phase 5: Inspect /metrics and verify counts
    status, body = await single_get(host, port, "/metrics")
    if status != 200:
        print(f"httpd-stress: FAIL /metrics returned {status}", file=sys.stderr)
        return 1
    metrics = json.loads(body.decode("utf-8"))
    print(f"httpd-stress: METRICS {json.dumps(metrics)}", flush=True)

    if metrics["peak_conns"] < 48:
        print(f"httpd-stress: FAIL peak_conns={metrics['peak_conns']} < 48", file=sys.stderr)
        return 1
    if metrics["fs_reads"] < 400:
        print(f"httpd-stress: FAIL fs_reads={metrics['fs_reads']} < 400", file=sys.stderr)
        return 1
    expected_min_reqs = 250 + 2400 + 4800 + 6000 + 1920 + 400 + 64 + 1
    if metrics["total_requests"] < expected_min_reqs:
        print(
            f"httpd-stress: FAIL total_requests={metrics['total_requests']} < {expected_min_reqs}",
            file=sys.stderr,
        )
        return 1

    # Clean shutdown
    status, body = await single_get(host, port, "/shutdown")
    if status != 200 or body != b"BYE":
        print(f"httpd-stress: FAIL /shutdown returned {status} {body!r}", file=sys.stderr)
        return 1

    print("httpd-stress: PASS", flush=True)
    return 0


def main() -> int:
    if len(sys.argv) < 4:
        print("usage: stress.py <port> <serial_log> <timeout_s>", file=sys.stderr)
        return 2
    port = int(sys.argv[1])
    serial_log = sys.argv[2]
    timeout_s = float(sys.argv[3])
    return asyncio.run(run_all("127.0.0.1", port, serial_log, timeout_s))


if __name__ == "__main__":
    raise SystemExit(main())
