#!/usr/bin/env python3
"""Replay three unsaved edits against Pine's stdio server and capture managed stacks."""

import argparse
import asyncio
import gzip
import hashlib
import json
import os
from pathlib import Path
import platform
import pty
import re
import shutil
import signal
import subprocess
import tempfile
import time


ROOT = Path(__file__).resolve().parents[3]
TARGET = Path("pine-elm-syntax/src/ElmSyntax/Concrete/Parser/FromString.elm")
ANCHOR = 'isEqualsToken source offset =\n    if String.left 1 (String.dropLeft offset source) == "=" then\n'
COMMENTS = [
    "        -- A lone `=` is only an operator if it is followed by another operator character.",
    "        -- This ensures that a lone `=` is treated as an operator only when it is followed by another operator character.",
    "        -- If the next character is not an operator character, then this `=` is not part of a multi-character operator.",
]
BASELINE_DEBOUNCE_MS = 250
SETTLE = 0.100
TIMEOUT = 180
EXCLUDED = {".git", "elm-stuff", "node_modules"}


def ms(seconds):
    return round(seconds * 1000, 3)


async def stop(process):
    if process.returncode is None:
        process.kill()
    await process.wait()


class Client:
    def __init__(self, process, log):
        self.process = process
        self.pending = {}
        self.next_id = 0
        self.log = log
        self.lines = asyncio.Queue()
        self.tasks = [asyncio.create_task(reader()) for reader in (self.read_rpc, self.read_log)]

    def send(self, **message):
        payload = json.dumps({"jsonrpc": "2.0", **message}, ensure_ascii=False).encode()
        self.process.stdin.write(f"Content-Length: {len(payload)}\r\n\r\n".encode() + payload)

    async def request(self, method, params=None):
        self.next_id += 1
        request_id = self.next_id
        future = self.pending[request_id] = asyncio.get_running_loop().create_future()
        self.send(id=request_id, method=method, **({"params": params} if params is not None else {}))
        try:
            await self.process.stdin.drain()
            response = await future
        except asyncio.CancelledError:
            future.cancel()
            self.send(method="$/cancelRequest", params={"id": request_id})
            raise
        if "error" in response:
            raise RuntimeError(f"{method}: {response['error']}")
        return response.get("result")

    async def read_rpc(self):
        stream = self.process.stdout
        while header := await stream.readline():
            headers = {}
            while header not in (b"\r\n", b"\n"):
                name, value = header.decode("ascii").split(":", 1)
                headers[name.lower()] = value.strip()
                header = await stream.readline()
            message = json.loads(await stream.readexactly(int(headers["content-length"])))
            if "id" not in message:
                continue
            if "method" in message:
                self.send(id=message["id"], error={"code": -32601, "message": "Method not implemented"})
            else:
                pending = self.pending.pop(message["id"])
                if not pending.cancelled():
                    pending.set_result(message)
        if any(not request.cancelled() for request in self.pending.values()):
            raise RuntimeError("Server closed stdout with pending JSON-RPC requests; see server.log")

    async def read_log(self):
        async for line in self.process.stderr:
            text = line.decode(errors="replace").rstrip()
            self.log.write(text + "\n")
            if (
                "RPC method textDocument/did" in text
                or "Accepted document update" in text
                or "Completed diagnostics for" in text
            ):
                self.lines.put_nowait(text)
        self.lines.put_nowait("")

    async def document_update(self, method, version):
        rpc_id = None
        accepted = None
        diagnostics = None
        while line := await self.lines.get():
            if match := re.search(rf"RPC method {method} (\d+) invoked .* version {version}$", line):
                rpc_id = match[1]
            if match := re.search(rf"Accepted document update .* version {version} .* in ([\d_]+) ms$", line):
                accepted = int(match[1])
            if accepted is not None and (match := re.search(
                r"Completed diagnostics for .*FromString\.elm in ([\d_]+) ms", line
            )):
                diagnostics = int(match[1])
            if rpc_id is not None and (match := re.search(
                rf"RPC method {method} {rpc_id} (completed|failed)(?: after| in) (\d+) ms", line
            )):
                if match[1] != "completed" or accepted is None:
                    raise RuntimeError(f"Document version {version} did not finish: {line}")
                return {
                    "accept_ms": accepted,
                    "diagnostics_ms": diagnostics,
                    "rpc_ms": int(match[2]),
                }
        raise RuntimeError(f"Server exited before accepting document version {version}")


async def discover(client, projects, uri, version):
    async def one(name, project_uri):
        start = time.monotonic()
        result = await client.request("pine/tests/discover", {"projectUri": project_uri})
        if not result["complete"] or not result.get("discoveryId"):
            raise RuntimeError(f"Incomplete discovery for {name}: {result.get('error')}")
        if result["documentVersions"].get(uri) != version:
            raise RuntimeError(f"{name} did not discover document version {version}")
        return name, {
            "rpc_ms": ms(time.monotonic() - start),
            "items": len(result["items"]),
            "tree_hash": result["treeHash"],
        }

    return dict(await asyncio.gather(*(one(*project) for project in projects)))


def cpu_seconds(pid):
    # /proc stat after the comm field: utime and stime, including all server threads.
    fields = Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()
    return (int(fields[11]) + int(fields[12])) / os.sysconf("SC_CLK_TCK")


def save_profile(source, output, server):
    profile = json.loads(source.read_text(encoding="utf-8"))
    # TraceEvent labels the process root with the apphost's absolute DLL path.
    for frame in profile["shared"]["frames"]:
        if frame["name"].startswith("Process"):
            directory = str(server.resolve().parent) + os.sep
            frame["name"] = frame["name"].replace("Args: " + directory, "Args: ", 1)
    with gzip.GzipFile(output, "wb", mtime=0) as compressed:
        compressed.write(json.dumps(profile, separators=(",", ":"), ensure_ascii=False).encode())


async def replay(args, client, trace_path):
    workspace = args.workspace.resolve()
    source_path = workspace / TARGET
    uri = source_path.as_uri()
    source = source_path.read_text(encoding="utf-8")
    if source.count(ANCHOR) != 1:
        raise RuntimeError(f"Could not uniquely locate isEqualsToken in {TARGET}")
    before, after = source.split(ANCHOR)
    comments = COMMENTS.copy()
    projects = [
        (path.parent.relative_to(workspace).as_posix(), path.parent.as_uri() + "/")
        for path in sorted(workspace.rglob("elm.json"))
        if not EXCLUDED.intersection(path.relative_to(workspace).parts)
    ]
    if not projects:
        raise RuntimeError(f"No Elm manifests found under {workspace}")

    def text():
        return before + ANCHOR + "\n".join(comments) + "\n" + after

    with_discovery = not args.no_discovery
    result = await client.request("initialize", {
        "processId": os.getpid(),
        "rootUri": workspace.as_uri(),
        "workspaceFolders": [{"uri": workspace.as_uri(), "name": workspace.name}],
        "capabilities": {"experimental": {"pineTests": {"protocolVersion": 1}}} if with_discovery else {},
    })
    if result["capabilities"]["textDocumentSync"]["change"] != 1:
        raise RuntimeError("The replay expects Full text sync")
    client.send(method="initialized", params={})
    client.send(method="textDocument/didOpen", params={"textDocument": {
        "uri": uri, "languageId": "elm", "version": 1, "text": text(),
    }})
    warmup_update = await client.document_update("textDocument/didOpen", 1)
    warmup = await discover(client, projects, uri, 1) if with_discovery else None
    print("Workspace warmup finished; attaching profiler.", flush=True)

    pid = client.process.pid
    debounce = args.debounce_ms / 1000
    trace = await asyncio.create_subprocess_exec(
        args.trace, "collect", "--process-id", str(pid),
        "--profile", "dotnet-sampled-thread-time", "--format", "Speedscope",
        "--output", str(trace_path), stdin=asyncio.subprocess.DEVNULL,
        stdout=asyncio.subprocess.PIPE, stderr=asyncio.subprocess.STDOUT,
        env=dict(os.environ, NO_COLOR="1"),
    )
    counters = None
    counter_input = None
    try:
        async with asyncio.timeout(30):
            # Redirected dotnet-trace does not print the interactive readiness prompt.
            while not (trace_path.exists() and trace_path.stat().st_size >= 8):
                if trace.returncode is not None:
                    output = (await trace.stdout.read()).decode(errors="replace")
                    raise RuntimeError(f"dotnet-trace exited before recording:\n{output}")
                await asyncio.sleep(0.010)
        if args.counters:
            # dotnet-counters flushes CSV when it receives Q from an interactive terminal.
            counter_input, counter_terminal = pty.openpty()
            try:
                counters = await asyncio.create_subprocess_exec(
                    args.counters, "collect", "--process-id", str(pid),
                    "--counters", "System.Runtime[dotnet.gc.heap.total_allocated,dotnet.gc.last_collection.heap.size]",
                    "--format", "csv", "--output", str(args.output.resolve() / "runtime-counters.csv"),
                    stdin=counter_terminal,
                    stdout=asyncio.subprocess.PIPE, stderr=asyncio.subprocess.STDOUT,
                )
            finally:
                os.close(counter_terminal)
            # Let the one-second allocation intervals begin before sending the first edit.
            await asyncio.sleep(2)
        start = time.monotonic()
        await asyncio.sleep(SETTLE)
        edits = []
        for index, character in enumerate("112"):
            version = index + 2
            comments[index] += character
            updated_text = text()
            edit_start = time.monotonic()
            cpu_start = cpu_seconds(pid)
            client.send(method="textDocument/didChange", params={
                "textDocument": {"uri": uri, "version": version},
                "contentChanges": [{"text": updated_text}],
            })

            sent = None

            async def refresh():
                nonlocal sent
                await asyncio.sleep(max(0, edit_start + debounce - time.monotonic()))
                sent = time.monotonic()
                found = await discover(client, projects, uri, version)
                return {"sent_ms": ms(sent - start), "projects": found}

            burst_deadline = edit_start + args.burst_ms / 1000 if args.burst_ms and index < 2 else None

            async def refresh_until_next_edit():
                if burst_deadline is None:
                    return await refresh()
                try:
                    return await asyncio.wait_for(refresh(), max(0, burst_deadline - time.monotonic()))
                except TimeoutError:
                    return {
                        "sent_ms": ms(sent - start) if sent is not None else None,
                        "canceled_ms": ms(time.monotonic() - start),
                    }

            async with asyncio.TaskGroup() as group:
                update = group.create_task(client.document_update("textDocument/didChange", version))
                discovery = group.create_task(refresh_until_next_edit()) if with_discovery else None
            edit_end = time.monotonic()
            # Burst mode keeps a minimum edit-to-edit spacing; paced mode waits for completion.
            minimum_interval = debounce if with_discovery else BASELINE_DEBOUNCE_MS / 1000
            settle_until = burst_deadline or max(edit_start + minimum_interval, edit_end) + SETTLE
            await asyncio.sleep(max(0, settle_until - time.monotonic()))
            edit = {
                "version": version,
                "character": character,
                "line": before.count("\n") + ANCHOR.count("\n") + index + 1,
                "text_length": len(updated_text),
                "sent_ms": ms(edit_start - start),
                "completed_ms": ms(edit_end - start),
                "settled_ms": ms(time.monotonic() - start),
                "process_cpu_ms": ms(cpu_seconds(pid) - cpu_start),
                "document_update": update.result(),
            }
            if discovery:
                edit["discovery"] = discovery.result()
            edits.append(edit)
            print(f"Version {version}: {edit['process_cpu_ms']:.0f} ms process CPU", flush=True)

        if counters:
            await asyncio.sleep(1.2)
            if counters.returncode is None:
                os.write(counter_input, b"q\n")
            counter_output, _ = await asyncio.wait_for(counters.communicate(), timeout=10)
            if counters.returncode != 0:
                raise RuntimeError(f"dotnet-counters failed:\n{counter_output.decode(errors='replace')}")
            if not (args.output.resolve() / "runtime-counters.csv").is_file():
                raise RuntimeError("dotnet-counters did not write runtime-counters.csv")

        trace.send_signal(signal.SIGINT)
        output, _ = await trace.communicate()
        print(output.decode(errors="replace").rstrip(), flush=True)
        if trace.returncode != 0:
            raise RuntimeError(f"dotnet-trace exited with {trace.returncode}")
    finally:
        if counters:
            await stop(counters)
        if counter_input is not None:
            os.close(counter_input)
        await stop(trace)

    await client.request("shutdown")
    client.send(method="exit")
    await client.process.stdin.drain()
    if await client.process.wait() != 0:
        raise RuntimeError("Pine did not exit cleanly")

    core_assembly = args.server.resolve().with_name("Pine.Core.dll")
    return {
        "git_revision": subprocess.check_output(
            ["git", "-C", str(workspace), "rev-parse", "HEAD"], text=True).strip(),
        "platform": platform.platform(),
        "server_info": result["serverInfo"],
        "server_core_sha256": hashlib.sha256(core_assembly.read_bytes()).hexdigest() if core_assembly.is_file() else None,
        "target": TARGET.as_posix(),
        "source_sha256": hashlib.sha256(source.encode()).hexdigest(),
        "process_cpu_ticks_per_second": os.sysconf("SC_CLK_TCK"),
        "discovery_enabled": with_discovery,
        "debounce_ms": args.debounce_ms,
        "burst_interval_ms": args.burst_ms,
        "settle_ms": ms(SETTLE),
        "warmup_document_update": warmup_update,
        "warmup_discovery": warmup,
        "edits": edits,
    }


async def record(args):
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    with tempfile.TemporaryDirectory() as temp, (output / "server.log").open(
        "w", encoding="utf-8", buffering=1
    ) as log:
        trace = Path(temp) / "edits.nettrace"
        process = await asyncio.create_subprocess_exec(
            str(args.server.resolve()), "lsp", "--stdio", cwd=args.workspace,
            stdin=asyncio.subprocess.PIPE, stdout=asyncio.subprocess.PIPE, stderr=asyncio.subprocess.PIPE,
        )
        client = Client(process, log)
        run = asyncio.create_task(asyncio.wait_for(replay(args, client, trace), TIMEOUT))
        try:
            done, _ = await asyncio.wait([run, *client.tasks], return_when=asyncio.FIRST_EXCEPTION)
            for reader in client.tasks:
                if reader in done:
                    reader.result()
            summary = await run
        finally:
            run.cancel()
            await asyncio.gather(run, return_exceptions=True)
            await stop(process)
            await asyncio.gather(*client.tasks, return_exceptions=True)
        save_profile(trace.with_suffix(".speedscope.json"), output / "edits.speedscope.json.gz", args.server)
        (output / "timings.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--workspace", type=Path, default=ROOT / "implement/elm-in-elm")
    parser.add_argument("--server", type=Path, default=ROOT / "implement/pine/bin/Release/net10.0/pine")
    parser.add_argument("--trace", default=shutil.which("dotnet-trace") or str(Path.home() / ".dotnet/tools/dotnet-trace"))
    parser.add_argument("--counters", metavar="DOTNET_COUNTERS", help="Also collect one-second .NET allocation and heap metrics")
    parser.add_argument("--no-discovery", action="store_true")
    parser.add_argument("--debounce-ms", type=int, default=BASELINE_DEBOUNCE_MS, help="Client refresh delay in milliseconds")
    parser.add_argument("--burst-ms", type=int, help="Minimum gap between edits; cancel earlier refreshes at the gap")
    parser.add_argument("output", type=Path, help="New directory for the profile, timings and local server log")
    arguments = parser.parse_args()
    if not Path("/proc/self/stat").is_file():
        parser.error("Linux /proc is required for per-edit CPU measurements")
    if arguments.debounce_ms < 0 or arguments.burst_ms is not None and arguments.burst_ms <= 0:
        parser.error("Expected a nonnegative debounce and a positive burst interval")
    asyncio.run(record(arguments))
