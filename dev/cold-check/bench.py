"""Compare packaged check commands in fresh JVMs. Run once per project and nil mode."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import sys
import time

p = argparse.ArgumentParser(description=__doc__)
p.add_argument("root", type=Path)
p.add_argument("source")
p.add_argument("baseline", type=Path)
p.add_argument("candidate", type=Path)
p.add_argument("output", type=Path)
p.add_argument("--classpath-file", type=Path)
p.add_argument("--config", type=Path)
p.add_argument("--java", default="java")
p.add_argument("--heap", default="3072m", help="heap for both JVMs unless overridden, or default to omit -Xmx")
p.add_argument("--baseline-heap", help="baseline heap or default to omit -Xmx")
p.add_argument("--candidate-heap", help="candidate heap or default to omit -Xmx")
p.add_argument("--baseline-jvm-arg", action="append", default=[])
p.add_argument("--candidate-jvm-arg", action="append", default=[])
p.add_argument("--strict-nil", action="store_true")
p.add_argument("--expected-reports", type=Path, help="JSON file with a reviewed sha256 and exit for each JAR")
a = p.parse_args()
expected_reports = None
if a.expected_reports:
    try:
        expected_reports = json.loads(a.expected_reports.read_text())
        if not isinstance(expected_reports, dict) or set(expected_reports) != {"baseline", "candidate"}:
            raise ValueError("expected baseline and candidate entries")
        for label, expected in expected_reports.items():
            if not isinstance(expected, dict) or set(expected) != {"sha256", "exit"}:
                raise ValueError(f"expected sha256 and exit for {label}")
            digest, exit_code = expected["sha256"], expected["exit"]
            if not isinstance(digest, str) or len(digest) != 64 or any(c not in "0123456789abcdef" for c in digest):
                raise ValueError(f"invalid SHA-256 for {label}")
            if type(exit_code) is not int or exit_code not in (0, 1):
                raise ValueError(f"invalid exit status for {label}")
    except (OSError, ValueError) as error:
        p.error(f"invalid --expected-reports: {error}")
a.output.mkdir(parents=True, exist_ok=False)
cp = a.classpath_file.read_text().strip() if a.classpath_file else ""


def digest_file(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


src = a.root / a.source
files = sorted(f for f in src.rglob("*") if f.suffix in (".clj", ".cljc")) if src.is_dir() else [src]
metabase_revision = None
if a.config and a.config.resolve() == Path(__file__).with_name("metabase.edn").resolve():
    artifacts = Path(__file__).with_name("classpath.txt").read_text().splitlines()
    classpath = cp.split(os.pathsep)
    if len(artifacts) != len(classpath) or any(not Path(jar).match(suffix) for jar, suffix in zip(classpath, artifacts)):
        raise ValueError("Expected the ordered Metabase partial classpath in classpath.txt")
    head = subprocess.check_output(["git", "-C", str(a.root), "rev-parse", "HEAD"], text=True).strip()
    tracked = subprocess.check_output(
        ["git", "-C", str(a.root), "ls-tree", "-r", "-z", "--name-only", "HEAD", "--", a.source]
    ).decode().split("\0")
    sources = {str(f.relative_to(a.root)) for f in files}
    if sources != {path for path in tracked if path.endswith((".clj", ".cljc"))}:
        raise ValueError("Source paths differ from the committed tree")
    subprocess.run(["git", "-C", str(a.root), "diff", "--quiet", "HEAD", "--", a.source], check=True)
    fixtures = {
        "41c8541962e84ce7e3202d01875c0c56ff8d407f": 1966,
        "6b828bd31bf1cdd9875c367ea7d931a76463bac6": 965,
    }
    if fixtures.get(head) != len(files):
        raise ValueError(f"Unexpected Metabase fixture: {head}, {len(files)} source files")
    metabase_revision = head
manifest = {
    "sources": {str(f.relative_to(a.root)): digest_file(f) for f in files},
    "classpath": {p: digest_file(Path(p)) for p in cp.split(os.pathsep) if p},
    "config": digest_file(a.config) if a.config else None,
}
if metabase_revision:
    manifest["metabase_revision"] = metabase_revision
if expected_reports is not None:
    manifest["expected_reports"] = expected_reports
(a.output / "inputs.json").write_text(json.dumps(manifest, indent=2))
java = shutil.which(a.java)
version = subprocess.check_output([java, "-version"], stderr=subprocess.STDOUT, text=True)
reference = None
runs = []
for label in ["baseline", "candidate", "candidate", "baseline"]:
    jar = getattr(a, label).resolve()
    vm_args = getattr(a, label + "_jvm_arg")
    heap = getattr(a, label + "_heap") or a.heap
    heap_args = [] if heap == "default" else ["-Xmx" + heap]
    cmd = [java, *vm_args, *heap_args, "-cp", str(jar) + (os.pathsep + cp if cp else ""),
           "typespec.main", "check", "--root", str(a.root.resolve()), a.source,
           "--json", "--no-incremental"]
    if a.config:
        cmd.extend(["--config", str(a.config.resolve())])
    if a.strict_nil:
        cmd.append("--strict-nil")
    name = f"{len(runs) + 1}-{label}"
    report = a.output / (name + ".json")
    with report.open("wb") as out, (a.output / (name + ".stderr")).open("wb") as err:
        start = time.monotonic()
        proc = subprocess.Popen(cmd, stdout=out, stderr=err)
        _, status, usage = os.wait4(proc.pid, 0)
        proc.returncode = os.waitstatus_to_exitcode(status)
        seconds = time.monotonic() - start
    data = report.read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    row = dict(label=label, java=version, command=cmd, seconds=seconds,
               user_seconds=usage.ru_utime, system_seconds=usage.ru_stime,
               rss_bytes=usage.ru_maxrss * (1 if sys.platform == "darwin" else 1024),
               exit=proc.returncode, sha256=digest, jar_sha256=hashlib.sha256(jar.read_bytes()).hexdigest())
    runs.append(row)
    (a.output / "runs.json").write_text(json.dumps(runs, indent=2))
    if proc.returncode not in (0, 1) or not isinstance(json.loads(data)["diagnostics"], list):
        raise ValueError(f"Invalid CLI report in {name}")
    if expected_reports is not None:
        if {"sha256": digest, "exit": proc.returncode} != expected_reports[label]:
            raise ValueError(f"Exit status or report differs from the reviewed result in {name}")
    else:
        current = data, proc.returncode
        if reference is None:
            reference = current
        if current != reference:
            raise ValueError(f"Exit status or report differs in {name}")
    print(name, round(seconds, 3), row["rss_bytes"], flush=True)
for label in ["baseline", "candidate"]:
    print(label, statistics.median(r["seconds"] for r in runs if r["label"] == label))
