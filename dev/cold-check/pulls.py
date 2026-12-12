"""Time packaged LSP diagnostic pulls and verify an unsaved edit and revert."""
import argparse
import hashlib
import json
import os
from pathlib import Path
from statistics import median
import subprocess
import sys
import threading
import time


def exercise(proc, document, text, root):
    times = {}
    replies = []

    def send(method, params, phase=None):
        message = dict(jsonrpc="2.0", method=method, params=params)
        if phase:
            message["id"] = len(replies) + 1
        body = json.dumps(message).encode()
        start = time.monotonic()
        proc.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        proc.stdin.flush()
        if not phase:
            return
        headers = {}
        while True:
            line = proc.stdout.readline()
            if line == b"\r\n":
                break
            if not line:
                raise RuntimeError(f"Server closed stdout during {phase}")
            key, value = line.decode("ascii").split(":", 1)
            headers[key.lower()] = value.strip()
        data = proc.stdout.read(int(headers["content-length"]))
        times[phase] = time.monotonic() - start
        reply = json.loads(data)
        if reply.get("id") != message["id"] or "result" not in reply:
            raise ValueError(f"Unexpected reply during {phase}: {reply}")
        replies.append(reply)
        return reply["result"]

    send("initialize", {"rootUri": root.as_uri(), "capabilities": {}}, "initialize")
    send("initialized", {})
    doc = dict(uri=document.as_uri())
    send("textDocument/didOpen", dict(textDocument=dict(doc, text=text, languageId="clojure", version=1)))
    marker = "typespec-pull-probe"
    changed = text + f'\n(inc "{marker}")\n'
    previous = None
    for phase in ("first", "repeat1", "repeat2", "edit", "repeat3", "revert", "repeat4"):
        if phase in ("edit", "revert"):
            send("textDocument/didChange", dict(
                textDocument=dict(doc, version=2 if phase == "edit" else 3),
                contentChanges=[dict(text=changed if phase == "edit" else text)]))
        params = dict(textDocument=doc)
        if previous is not None:
            params["previousResultId"] = previous
        report = send("textDocument/diagnostic", params, phase)
        if phase.startswith("repeat"):
            if report["kind"] != "unchanged" or report["resultId"] != previous:
                raise ValueError(f"Expected unchanged diagnostics during {phase}")
        else:
            if report["kind"] != "full":
                raise ValueError(f"Expected full diagnostics during {phase}")
            hits = sum(d["code"] == "TSP2345" and marker in d["message"] for d in report["items"])
            if hits != int(phase == "edit"):
                raise ValueError(f"Unexpected probe diagnostics during {phase}: {hits}")
            if phase == "first":
                original = report
            if phase == "revert" and original != report:
                raise ValueError("Reverting the edit did not restore the initial report")
        previous = report["resultId"]
    send("shutdown", None, "shutdown")
    send("exit", None)
    return times, replies


def run(args, label, name, document, text):
    jar = getattr(args, label).resolve()
    cp = str(jar)
    if args.classpath_file:
        cp += os.pathsep + args.classpath_file.read_text().strip()
    extra = getattr(args, label + "_jvm_arg")
    cmd = [args.java, "-Xmx" + args.heap, "-XX:+UseParallelGC", *args.jvm_arg, *extra, "-cp", cp,
           "typespec.main", "lsp", "--root", str(args.root.resolve()), args.source]
    with (args.output / (name + ".stderr")).open("wb") as err:
        with subprocess.Popen(cmd, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=err) as proc:
            timer = threading.Timer(args.timeout, proc.kill)
            timer.start()
            try:
                times, replies = exercise(proc, document, text, args.root.resolve())
                proc.stdin.close()
                _, status, usage = os.wait4(proc.pid, 0)
                proc.returncode = os.waitstatus_to_exitcode(status)
                if proc.returncode:
                    raise subprocess.CalledProcessError(proc.returncode, cmd)
            finally:
                timer.cancel()
                if proc.returncode is None:
                    proc.kill()
    (args.output / (name + ".json")).write_text(json.dumps(replies, indent=2))
    return dict(label=label, command=cmd, seconds=times, cpu_seconds=usage.ru_utime + usage.ru_stime,
                jar_sha256=hashlib.sha256(jar.read_bytes()).hexdigest(),
                rss_bytes=usage.ru_maxrss * (1 if sys.platform == "darwin" else 1024)), replies


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("source")
    parser.add_argument("document", type=Path, help="source file relative to the project root")
    parser.add_argument("baseline", type=Path)
    parser.add_argument("candidate", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--classpath-file", type=Path)
    parser.add_argument("--java", default="java")
    parser.add_argument("--heap", default="384m")
    parser.add_argument("--jvm-arg", action="append", default=[])
    parser.add_argument("--baseline-jvm-arg", action="append", default=[])
    parser.add_argument("--candidate-jvm-arg", action="append", default=[])
    parser.add_argument("--require-identical", action="store_true",
                        help="also require matching decoded replies between builds")
    parser.add_argument("--timeout", type=int, default=300, help="maximum seconds per JVM")
    args = parser.parse_args()
    document = (args.root / args.document).resolve()
    document.relative_to((args.root / args.source).resolve())
    text = document.read_text(encoding="utf-8")
    args.output.mkdir(parents=True, exist_ok=False)
    rows = []
    checked = {}
    for label in ("baseline", "candidate", "candidate", "baseline"):
        name = f"{len(rows) + 1}-{label}"
        row, replies = run(args, label, name, document, text)
        if checked.setdefault(label, replies) != replies:
            raise ValueError(f"Inconsistent LSP replies between runs of {label}")
        if args.require_identical and replies != checked["baseline"]:
            raise ValueError(f"LSP replies differ between 1-baseline and {name}")
        rows.append(row)
        (args.output / "runs.json").write_text(json.dumps(rows, indent=2))
        print(name, row["seconds"], flush=True)
    for label in ("baseline", "candidate"):
        runs = [r for r in rows if r["label"] == label]
        for phase in ("first", "repeat", "edit", "revert"):
            values = [t for r in runs for k, t in r["seconds"].items() if k.startswith(phase)]
            print(label, phase, round(median(values), 4))
        print(label, "CPU seconds", round(median(r["cpu_seconds"] for r in runs), 3))
        print(label, "peak MiB", round(median(r["rss_bytes"] for r in runs) / 2**20, 1))


if __name__ == "__main__":
    main()
