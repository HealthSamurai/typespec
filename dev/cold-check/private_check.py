#!/usr/bin/env python3
"""Compare two cold CLI runs in ABBA order. Only aggregate metrics go to stdout."""
import argparse
import collections
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import time


def run(java, jar, flags, args):
    cp = os.pathsep.join(filter(None, [str(jar), os.getenv("TYPESPEC_CLASSPATH")]))
    # Keep all raw output in a private temporary directory. In particular, JVM
    # logging can include paths, class names and environment variable values.
    with tempfile.TemporaryDirectory() as temp:
        log = Path(temp) / "jit.log"
        cmd = [java, "-Xmx" + args.heap, *flags, "-Xlog:jit+compilation=debug:file=" + str(log),
               "-cp", cp, "typespec.main", "check", args.source, "--json", "--no-incremental"]
        if args.config:
            cmd.extend(["--config", args.config])
        if args.strict_nil:
            cmd.append("--strict-nil")
        with tempfile.TemporaryFile() as output:
            start = time.monotonic()
            with subprocess.Popen(cmd, stdout=output, stderr=subprocess.DEVNULL) as process:
                _, status, usage = os.wait4(process.pid, 0)
                process.returncode = os.waitstatus_to_exitcode(status)
            elapsed = time.monotonic() - start
            if process.returncode not in (0, 1):
                raise ValueError("Check failed")
            output.seek(0)
            report = json.load(output)
        coverage = report["source-coverage"]
        found, read = int(coverage["found"]), int(coverage["read"])
        if coverage["status"] != "complete" or found != read or not read:
            raise ValueError("Incomplete input")
        diagnostics = report["diagnostics"]
        # Compare locally. Do not include hashes of customer content in the report.
        fingerprint = sorted(hashlib.sha256(json.dumps(item, sort_keys=True).encode()).digest()
                             for item in diagnostics)
        errors = collections.Counter(item["code"] for item in diagnostics
                                     if item["severity"] == "error" and
                                     re.fullmatch(r"TSP[0-9]+(?:-[0-9]+)?", item["code"]))
        with log.open(errors="replace") as stream:
            compiled = [int(m[1]) for line in stream if
                        (m := re.search(r"typespec\.types\$sub1_QMARK_::invokeStatic \((\d+) bytes\)", line))]
        metrics = dict(files=read, seconds=round(elapsed, 3),
                       cpu_seconds=round(usage.ru_utime + usage.ru_stime, 3),
                       peak_rss_mib=round(usage.ru_maxrss / (1048576 if sys.platform == "darwin" else 1024), 1),
                       exit=process.returncode, sub1_jit_seen=bool(compiled),
                       sub1_jit_bytes=max(compiled, default=None), errors_by_code=dict(errors),
                       errors=sum(i["severity"] == "error" for i in diagnostics),
                       warnings=sum(i["severity"] == "warning" for i in diagnostics))
        return metrics, (sorted(coverage["files"]), fingerprint, process.returncode)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("jar", type=Path)
    parser.add_argument("source", nargs="?", default="src")
    parser.add_argument("--candidate", type=Path, help="Compare two JARs instead of toggling the JIT flag")
    parser.add_argument("--config")
    parser.add_argument("--strict-nil", action="store_true")
    parser.add_argument("--heap", default="8g", type=lambda s: s.lower())
    args = parser.parse_args()
    if not re.fullmatch("[1-9][0-9]*[mg]", args.heap) or not (sys.platform.startswith("linux") or sys.platform == "darwin"):
        parser.error("Requires macOS or Linux and --heap like 8g or 512m")
    java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if os.getenv("JAVA_HOME") else "java"
    version = subprocess.check_output([java, "-version"], stderr=subprocess.STDOUT)
    major = re.search(rb'version "(\d+)', version)
    jars = {"A": args.jar, "B": args.candidate or args.jar}
    results = dict(java_major=int(major[1]) if major else None, heap=args.heap, strict_nil=args.strict_nil,
                   comparison="jars" if args.candidate else "B disables DontCompileHugeMethods",
                   jar_sha256={k: hashlib.sha256(v.read_bytes()).hexdigest() for k, v in jars.items()},
                   runs=[])
    reference = None
    for variant in "ABBA":
        flags = ["-XX:-DontCompileHugeMethods"] if not args.candidate and variant == "B" else []
        metrics, observed = run(java, jars[variant], flags, args)
        if reference is None:
            reference = observed
        results["runs"].append(dict(variant=variant, matches_first=observed == reference, **metrics))
    print(json.dumps(results, indent=2, sort_keys=True))
    return 0 if all(r["matches_first"] for r in results["runs"]) else 1


if __name__ == "__main__":
    try:
        sys.exit(main())
    except Exception:
        sys.exit("Benchmark failed. Check JDK, heap, classpath and source coverage locally. No raw logs exported.")
