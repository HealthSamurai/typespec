#!/usr/bin/env python3
"""Summarize or compare saved check reports, or compare two cold CLI runs in ABBA order. Only aggregate metrics go to stdout."""
import argparse
import collections
import hashlib
import json
import math
import os
from pathlib import Path
import re
from statistics import median
import subprocess
import sys
import tempfile
import time


WALL_PHASES = ("discovery", "inputs", "environment", "contracts", "macro-contracts",
               "macro-preparation", "cache", "guards", "private-inputs", "multimethods",
               "bodies", "effects", "diagnostics", "output", "other")
RETURN_COUNTS = ("returns-computed", "returns-reused", "returns-from-guards", "return-waits",
                 "return-miss-empty", "return-miss-mode", "return-miss-display",
                 "return-miss-guards", "return-miss-replay", "return-bypass", "return-empty-repeat",
                 "return-stored", "return-skip-definition", "return-skip-observations")
ANALYSIS_PHASES = ("assignability", "narrowing", "return-inference", "callback-inference", "java-overloads",
                   "return-check", "malli-schema", "return-wait")
WORKER_PHASES = ("read-decode", "parse", "return-wait")
PROJECT_COUNTS = ("files", "reused-files", "forms", "errors", "warnings", "body-workers", "sequential-fallback-forms")
PARALLEL_METRICS = ("workers", "chunks", "worker-ms", "longest-chunk-ms", "await-ms", "retry-ms")


def analysis_costs(phases):
    counts = phases.get("analysis-counts", {})
    costs = phases.get("analysis-us-per-call", {})
    return {key: costs.get(key, ms * 1000 / counts[key]) for key, ms in phases.get("analysis-ms", {}).items()
            if counts.get(key)}


def numbers(obj, keys):
    return {k: obj[k] for k in keys if type(obj.get(k)) in (int, float)
            and 0 <= obj[k] < math.inf}


def slow_form_summary(entries):
    """Reduce the ranked sample without copying locations or arbitrary labels."""
    durations = []
    modes = collections.Counter()
    dominant = collections.Counter()
    analysis = collections.Counter()
    other = 0
    for entry in entries:
        if not isinstance(entry, dict):
            continue
        times = numbers(entry, ("elapsed-ms", "other-ms"))
        if "elapsed-ms" not in times:
            continue
        durations.append(times["elapsed-ms"])
        mode = entry.get("mode")
        if mode in ("parallel", "sequential", "retry"):
            modes[mode] += 1
        raw = entry.get("analysis-ms")
        costs = numbers(raw, ANALYSIS_PHASES) if isinstance(raw, dict) else {}
        analysis.update(costs)
        if "other-ms" in times:
            costs["other"] = times["other-ms"]
            other += times["other-ms"]
        if costs and max(costs.values()) > 0:
            dominant[max(costs, key=costs.get)] += 1
    if not durations:
        return {"count": 0}
    return {"count": len(durations), "worker-ms": round(sum(durations), 3),
            "max-ms": max(durations), "median-ms": round(median(durations), 3),
            "by-mode": dict(modes), "dominant": dict(dominant), "other-ms": round(other, 3),
            "analysis-ms": {key: round(value, 3) for key, value in analysis.items()}}


def phase_metrics(stream):
    """Extract only known numeric metrics. Libraries can also write JSON to stderr."""
    for line in stream:
        try:
            data = json.loads(line)
        except (ValueError, UnicodeError, RecursionError):
            continue
        if not isinstance(data, dict) or not isinstance(data.get("wall-ms"), dict):
            continue
        result = numbers(data, ("total-ms", "check-ms", "heap-used-mib"))
        wall = numbers(data["wall-ms"], WALL_PHASES)
        if "total-ms" not in result or not wall:
            continue
        result["wall-ms"] = wall
        if isinstance(data.get("slow-forms"), list):
            result["slow-forms"] = slow_form_summary(data["slow-forms"])
        if isinstance(data.get("worker-ms"), dict):
            result["worker-ms"] = numbers(data["worker-ms"], WORKER_PHASES)
        if isinstance(data.get("parallel-bodies"), dict):
            result["parallel-bodies"] = numbers(data["parallel-bodies"], PARALLEL_METRICS)
        if isinstance(data.get("counts"), dict):
            result["counts"] = {key: value for key, value in numbers(data["counts"], RETURN_COUNTS + PROJECT_COUNTS).items()
                                if type(value) is int}
        if isinstance(data.get("analysis-ms"), dict):
            result["analysis-ms"] = numbers(data["analysis-ms"], ANALYSIS_PHASES)
        if isinstance(data.get("analysis-counts"), dict):
            result["analysis-counts"] = {key: value for key, value in
                                         numbers(data["analysis-counts"], ANALYSIS_PHASES).items()
                                         if type(value) is int}
            # New JARs average before rounding totals to milliseconds.
            supplied = data.get("analysis-us-per-call")
            if isinstance(supplied, dict):
                result["analysis-us-per-call"] = numbers(supplied, ANALYSIS_PHASES)
            costs = analysis_costs(result)
            result.pop("analysis-us-per-call", None)
            if costs:
                result["analysis-us-per-call"] = {k: round(v, 3) for k, v in costs.items()}
        return result
    raise ValueError("Missing extended diagnostics")


def compare_process(runs):
    """Report ABBA process medians and observed ranges in the original units."""
    result = {}
    for metric in ("seconds", "cpu_seconds", "peak_rss_mib"):
        left, right = ([run[metric] for run in runs if run["variant"] == v] for v in "AB")
        a, b = median(left), median(right)
        result[metric] = dict(a=round(a, 4), b=round(b, 4), delta=round(b - a, 4),
                              delta_percent=round(100 * (b - a) / a, 2) if a else None,
                              a_range=[min(left), max(left)], b_range=[min(right), max(right)])
    return result


def compare_phases(runs, group="wall-ms"):
    """Rank timing changes. A metric absent from one run is not a zero."""
    common = set.intersection(*(set(run["phases"].get(group, {})) for run in runs))
    changes = []
    for phase in sorted(common):
        a, b = (median(run["phases"][group][phase] for run in runs
                       if run["variant"] == variant) for variant in "AB")
        row = dict(phase=phase, a_ms=round(a, 3), b_ms=round(b, 3), delta_ms=round(b - a, 3))
        if group == "analysis-ms":
            for variant in "AB":
                samples = [run["phases"] for run in runs if run["variant"] == variant]
                counts = [sample.get("analysis-counts", {}).get(phase) for sample in samples]
                if None in counts:
                    continue
                row[variant.lower() + "_calls"] = median(counts)
                if all(counts):
                    costs = (analysis_costs(sample)[phase] for sample in samples)
                    row[variant.lower() + "_us_per_call"] = round(median(costs), 3)
        changes.append(row)
    return sorted(changes, key=lambda row: abs(row["delta_ms"]), reverse=True)


def source_kind_counts(diagnostics):
    """Count locally so older JARs work and arbitrary labels never leave the process."""
    counts = {kind: {"errors": 0, "warnings": 0} for kind in ("source", "test", "unclassified")}
    for item in diagnostics:
        kind = item.get("source-kind")
        severity = item.get("severity")
        if severity in ("error", "warning"):
            bucket = kind if kind in ("source", "test") else "unclassified"
            counts[bucket][severity + "s"] += 1
    return counts


def diagnostic_code(item):
    code = item.get("code")
    return code if isinstance(code, str) and re.fullmatch(r"TSP[0-9]+(?:-[0-9]+)?", code) else None


# Only stable checker labels may leave the process. In particular, do not
# forward the per-project keys from unknown-summary or arbitrary note text.
ARGUMENT_REASONS = frozenset({"parameter-hint", "malli-instance", "malli-regex",
                              "nullable-element", "collection-element"})
ARITY_REASONS = frozenset({"empty-input", "possibly-empty-input", "callback-arity"})
NULLABLE_REASONS = frozenset({"optional-key", "parse-failure", "missing-extern", "stored-nil", "nullable-default",
                              "exception-message", "search-miss", "untyped-parameter", "keyword-conversion",
                              "short-sequence", "nil-element", "nullable-return", "nullable-lookup", "nullable-class"})
ORIGIN_REASONS = frozenset("""
    untyped-parameter untyped-parameter-pattern untyped-destructured-field
    untyped-rest-element missing-extern missing-extern-var missing-contract
    missing-source-var-type missing-multimethod-signature unresolved-inferred-return
    untyped-atom-content untyped-volatile-content unknown-map-key recursive-return
    unknown-instance-field unsupported-macro unresolved-map-path-key unresolved-call
    unresolved-malli-schema malli-schema-reading-disabled unknown
    unresolved-value unresolved-java untyped-dynamic-var unresolved-setting-getter
    missing-protocol-return-contract ambiguous-java-return unknown-var-root
    unknown-keyword-receiver loop-analysis-budget reduction-analysis-budget
    unchecked-transducer-invocation missing-map-value-type possibly-unbound-var
    unresolved-map-selection setting-type-reading-disabled unresolved-setting-setter
    unknown-parameter-contract unknown-rest-contract missing-map-key-type
    unresolved-vector-path-index java-object-parameter unknown-extern-return
    unknown-return-contract missing-spec-definition missing-core-function-signature
    unknown-java-receiver callback-argument-mismatch
""".split())


UNCHECKED_REASONS = frozenset("""
    unknown accumulator atom-content java-downcast java-type-arguments unsupported-function
    integer-range sequence-kind string-length map-entries key-presence
    analysis-budget apply-tail associated-receiver associated-type close-method
    collection-elements collection-length deferred-conditional depth function-implementation
    integer-representation java-type-argument-nullness possibly-unbound-var protocol-dispatch
    record-empty structural-union tuple-length type-hint unresolved-protocol unresolved-row
    unresolved-type-hint unresolved-variable unsupported unsupported-macro-shape
""".split())

# Older reports distinguish these cases only through the related note.
ACCUMULATOR_NOTES = {
    "the reducer's return type could not be established": "unknown-return",
    "the accumulator type could not be proved stable within the analysis budget": "analysis-budget",
}


def shared_dependencies(located):
    """Group qualified external calls across locations without exporting names."""
    sites = collections.defaultdict(collections.Counter)
    for (reason, symbol, location), count in located.items():
        if not isinstance(symbol, str) or symbol.find("/") <= 0:
            continue
        if reason in ("missing-extern", "missing-extern-var"):
            kind = "external-declaration"
        elif reason == "unsupported-macro":
            kind = "unsupported-macro"
        else:
            continue
        sites[kind, symbol][location] += count
    groups = collections.defaultdict(list)
    for (kind, _), counts in sites.items():
        if len(counts) > 1:
            groups[kind].append((sum(counts.values()), len(counts)))
    return [dict(kind=kind, symbols=len(entries), diagnostics=sum(n for n, _ in entries),
                 largest_group=max(n for n, _ in entries), max_locations=max(k for _, k in entries))
            for kind, entries in sorted(groups.items())]


def saved_summary(report):
    """Reconstruct shared notes locally, including reports from older JARs."""
    diagnostics = report["diagnostics"]
    if not isinstance(diagnostics, list):
        raise ValueError("Invalid diagnostics")
    counts = collections.Counter()
    origins = collections.Counter()
    located = collections.Counter()
    reasons = collections.Counter()
    nullable = collections.Counter()
    arguments = collections.Counter()
    arities = collections.Counter()
    categories = {"TSP2531": (nullable, NULLABLE_REASONS),
                  "TSP2345": (arguments, ARGUMENT_REASONS),
                  "TSP2554": (arities, ARITY_REASONS)}
    accumulators = collections.Counter()
    related = collections.defaultdict(set)
    for item in diagnostics:
        severity = item.get("severity")
        if severity not in ("error", "warning"):
            raise ValueError("Invalid severity")
        code = diagnostic_code(item) or "unclassified"
        counts[severity, code] += 1
        if code in categories:
            bucket, allowed = categories[code]
            known = allowed.intersection(item.get("reasons", []))
            bucket[next(iter(known)) if len(known) == 1 else "unclassified"] += 1
        if code == "TSP210-01":
            origin = item.get("unknown-origin") or {}
            reason = origin.get("reason")
            label = reason if reason in ORIGIN_REASONS else "unclassified"
            origins[label] += 1
            if origin.get("file") and origin.get("range") and reason in ORIGIN_REASONS:
                location = json.dumps((origin["file"], origin["range"]), sort_keys=True)
                located[label, origin.get("symbol"), location] += 1
            labels = {r if r in UNCHECKED_REASONS else "unclassified" for r in item.get("reasons", [])}
            reasons.update(labels or {"unclassified"})
            if "accumulator" in labels:
                details = {ACCUMULATOR_NOTES[n["message"]] for n in item.get("related", [])
                           if n.get("message") in ACCUMULATOR_NOTES}
                accumulators[details.pop() if len(details) == 1 else "unclassified"] += 1
        if item.get("range") and item.get("file"):
            site = (item["file"], json.dumps(item["range"], sort_keys=True))
            for note in item.get("related", []):
                if note.get("range"):
                    key = (note.get("file") or item["file"], note["range"],
                           note.get("message"), note.get("schema-pointer"))
                    related[severity, code, json.dumps(key, sort_keys=True)].add(site)
    groups = collections.defaultdict(list)
    for (level, code, _), sites in related.items():
        if len(sites) > 1:
            groups[level, code].append(len(sites))
    repeated = collections.defaultdict(list)
    for (reason, _, _), count in located.items():
        if count > 1:
            repeated[reason].append(count)
    coverage = report.get("source-coverage") or {}
    status = coverage.get("status")
    files = coverage.get("files")
    return dict(source_coverage=dict(status=status if status in ("complete", "empty", "partial") else "unknown",
                                     files_read=len(files) if isinstance(files, list) else None),
                source_kind_counts=source_kind_counts(diagnostics),
                diagnostics=len(diagnostics),
                by_code=[dict(severity=level, code=code, count=n)
                         for (level, code), n in sorted(counts.items())],
                unchecked_by_origin=dict(origins),
                shared_dependencies=shared_dependencies(located),
                shared_origins=[dict(reason=reason, groups=len(sizes), diagnostics=sum(sizes),
                                     largest_group=max(sizes))
                                for reason, sizes in sorted(repeated.items())],
                unchecked_by_reason=dict(reasons),
                nullable_by_reason=dict(nullable),
                argument_by_reason=dict(arguments),
                arity_by_reason=dict(arities),
                accumulator_failures=dict(accumulators),
                shared_notes=[dict(severity=level, code=code, groups=len(sizes),
                                   largest_group_sites=max(sizes))
                              for (level, code), sizes in sorted(groups.items())])


def diagnostic_inventory(diagnostics):
    """Local multisets keep repeated diagnostics at one site distinct."""
    def digest(value):
        return hashlib.sha256(json.dumps(value, sort_keys=True).encode()).digest()

    full, sites = collections.Counter(), collections.Counter()
    for item in diagnostics:
        severity = item.get("severity")
        bucket = (severity if severity in ("error", "warning") else "unclassified",
                  diagnostic_code(item) or "unclassified")
        full[bucket, digest(item)] += 1
        site = [item.get(key) for key in ("file", "range", "severity", "code")]
        sites[bucket, digest(site)] += 1
    return full, sites


def compare_reports(reference, observed):
    before_files, (before, before_sites), before_exit = reference
    after_files, (after, after_sites), after_exit = observed
    # A matching diagnostic always has a matching site. The remaining pairs
    # at the same site differ in text, evidence, fixes or other details.
    def totals(counter):
        result = collections.Counter()
        for (bucket, _), count in counter.items():
            result[bucket] += count
        return result

    shared = totals(before_sites & after_sites)
    changes = dict(added=totals(after_sites) - shared, removed=totals(before_sites) - shared,
                   changed=shared - totals(before & after))
    result = dict(same_files=before_files == after_files, same_exit=before_exit == after_exit,
                  **{key: sum(counts.values()) for key, counts in changes.items()})
    buckets = sorted(set().union(*changes.values()))
    if buckets:
        result["by_code"] = [dict(severity=level, code=code,
                                  **{key: counts[level, code] for key, counts in changes.items()})
                             for level, code in buckets]
    return result


def saved_inventory(path):
    with path.open(encoding="utf-8") as stream:
        report = json.load(stream)
    coverage = report["source-coverage"]
    files = coverage["files"]
    diagnostics = report["diagnostics"]
    if (coverage["status"] != "complete" or not isinstance(files, list) or not files
            or not all(isinstance(f, str) and f for f in files) or len(set(files)) != len(files)
            or coverage["read"] != len(files) or coverage["found"] != len(files)
            or not isinstance(diagnostics, list)):
        raise ValueError("Incomplete report")
    for item in diagnostics:
        if not isinstance(item["file"], str) or not item["file"]:
            raise ValueError("Missing file")
        for key in ("start", "end"):
            point = item["range"][key]
            if not isinstance(point, list) or len(point) != 2 or not all(type(x) is int for x in point):
                raise ValueError("Missing location")
    return sorted(files), diagnostic_inventory(diagnostics), None


def compare_saved_reports(before, after):
    baseline = saved_inventory(before)
    candidate = saved_inventory(after)
    if baseline[0] != candidate[0]:
        raise ValueError("Different source coverage")
    result = compare_reports(baseline, candidate)
    del result["same_exit"]  # Saved JSON does not include the process exit code.
    return dict(files=len(baseline[0]), **result)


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
        if args.extended_diagnostics:
            cmd.append("--extended-diagnostics")
        with tempfile.TemporaryFile() as output, tempfile.TemporaryFile() as timings:
            start = time.monotonic()
            stderr = timings if args.extended_diagnostics else subprocess.DEVNULL
            with subprocess.Popen(cmd, stdout=output, stderr=stderr) as process:
                _, status, usage = os.wait4(process.pid, 0)
                process.returncode = os.waitstatus_to_exitcode(status)
            elapsed = time.monotonic() - start
            if process.returncode not in (0, 1):
                raise ValueError("Check failed")
            output.seek(0)
            report = json.load(output)
            if args.extended_diagnostics:
                timings.seek(0)
                phases = phase_metrics(timings)
        coverage = report["source-coverage"]
        found, read = int(coverage["found"]), int(coverage["read"])
        if coverage["status"] != "complete" or found != read or not read:
            raise ValueError("Incomplete input")
        diagnostics = report["diagnostics"]
        # Compare locally. Do not include hashes of customer content in the report.
        fingerprint = diagnostic_inventory(diagnostics)
        errors = collections.Counter(code for item in diagnostics
                                     if item["severity"] == "error" and (code := diagnostic_code(item)))
        with log.open(errors="replace") as stream:
            compiled = [int(m[1]) for line in stream if
                        (m := re.search(r"typespec\.types\$sub1_QMARK_::invokeStatic \((\d+) bytes\)", line))]
        metrics = dict(files=read, seconds=round(elapsed, 3),
                       cpu_seconds=round(usage.ru_utime + usage.ru_stime, 3),
                       peak_rss_mib=round(usage.ru_maxrss / (1048576 if sys.platform == "darwin" else 1024), 1),
                       exit=process.returncode, sub1_jit_seen=bool(compiled),
                       sub1_jit_bytes=max(compiled, default=None), errors_by_code=dict(errors),
                       source_kind_counts=source_kind_counts(diagnostics),
                       errors=sum(i["severity"] == "error" for i in diagnostics),
                       warnings=sum(i["severity"] == "warning" for i in diagnostics))
        if args.extended_diagnostics:
            metrics["phases"] = phases
        return metrics, (sorted(coverage["files"]), fingerprint, process.returncode)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("jar", nargs="?", type=Path)
    offline = parser.add_mutually_exclusive_group()
    offline.add_argument("--compare-reports", type=Path, nargs=2, metavar=("OLD.json", "NEW.json"),
                         help="Compare saved reports with identical file coverage without running Java")
    offline.add_argument("--summarize-report", type=Path, metavar="REPORT.json",
                        help="Print aggregate counts from a saved check --json report without running Java")
    offline.add_argument("--summarize-timings", type=Path, metavar="STDERR.log",
                         help="Summarize JSON timing output locally without file paths or raw logs")
    parser.add_argument("source", nargs="?", default="src")
    parser.add_argument("--candidate", type=Path, help="Compare two JARs instead of toggling the JIT flag")
    parser.add_argument("--config")
    parser.add_argument("--strict-nil", action="store_true")
    parser.add_argument("--extended-diagnostics", action="store_true",
                        help="Include aggregate phase timings from both JARs")
    parser.add_argument("--heap", default="8g", type=lambda s: s.lower())
    args = parser.parse_args()
    if args.summarize_report is not None or args.compare_reports or args.summarize_timings:
        if args.jar or args.candidate or args.config or args.strict_nil or args.extended_diagnostics:
            parser.error("Saved report mode takes only report paths")
        try:
            if args.summarize_timings:
                with args.summarize_timings.open("rb") as stream:
                    result = phase_metrics(stream)
            elif args.compare_reports:
                result = compare_saved_reports(*args.compare_reports)
            else:
                with args.summarize_report.open(encoding="utf-8") as stream:
                    result = saved_summary(json.load(stream))
        except (OSError, ValueError, AttributeError, KeyError, TypeError, RecursionError, OverflowError):
            if args.summarize_timings:
                sys.exit("Cannot process timing report. Check for JSON extended diagnostics locally.")
            sys.exit("Cannot process report. Check JSON and matching complete file coverage locally.")
        print(json.dumps(result, indent=2, sort_keys=True))
        return 0
    if args.jar is None:
        parser.error("provide a JAR or --summarize-report REPORT.json")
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
        results["runs"].append(dict(variant=variant, matches_first=observed == reference,
                                    comparison_to_first=compare_reports(reference, observed), **metrics))
    results["process_changes"] = compare_process(results["runs"])
    if args.extended_diagnostics:
        results["wall_changes"] = compare_phases(results["runs"])
        analysis = compare_phases(results["runs"], "analysis-ms")
        if analysis:
            results["analysis_changes"] = analysis
    print(json.dumps(results, indent=2, sort_keys=True))
    return 0 if all(r["matches_first"] for r in results["runs"]) else 1


if __name__ == "__main__":
    try:
        sys.exit(main())
    except Exception:
        sys.exit("Benchmark failed. Check JDK, heap, classpath and source coverage locally. No raw logs exported.")
