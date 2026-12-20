import io
import json
import unittest

from private_check import compare_phases, compare_reports, diagnostic_inventory, phase_metrics, source_kind_counts


class DiagnosticComparisonTest(unittest.TestCase):
    def test_source_kind_counts_use_fixed_labels_even_for_legacy_reports(self):
        result = source_kind_counts([
            {"source-kind": "source", "severity": "warning"},
            {"source-kind": "test", "severity": "error"},
            {"source-kind": "private-project", "severity": "error"},
            {"file": "private.clj", "severity": "warning"},
            {"source-kind": "test", "severity": "private-note"}])
        self.assertEqual(result, {"source": {"errors": 0, "warnings": 1},
                                  "test": {"errors": 1, "warnings": 0},
                                  "unclassified": {"errors": 1, "warnings": 1}})

    def test_only_counts_leave_the_process(self):
        issue = dict(file="private.clj", range={"start": [4, 2], "end": [4, 3]},
                     severity="error", code="TSP2531", message="private text")
        before = diagnostic_inventory([issue, issue, dict(issue, code="TSP2345")])
        after = diagnostic_inventory([dict(issue, message="other"), issue,
                                      dict(issue, severity="warning"), dict(issue, file="other.clj")])
        result = compare_reports((["private.clj"], before, 1), (["other.clj"], after, 0))
        self.assertEqual(result, dict(same_files=False, same_exit=False,
                                      removed=1, added=2, changed=1))

    def test_diagnostic_order_does_not_change_the_report(self):
        issues = [dict(code="TSP2531", message=m) for m in ["first", "second", "first"]]
        before = diagnostic_inventory(issues)
        after = diagnostic_inventory(reversed(issues))
        self.assertEqual(before, after)
        self.assertEqual(compare_reports(([], before, 1), ([], after, 1)),
                         dict(same_files=True, same_exit=True, removed=0, added=0, changed=0))


class PhaseMetricsTest(unittest.TestCase):
    def test_comparison_ranks_both_directions_and_ignores_missing_phases(self):
        runs = [dict(variant=v, phases={"wall-ms": dict(bodies=b, guards=g, output=0)})
                for v, b, g in zip("ABBA", [10, 4, 6, 12], [1, 5, 3, 1])]
        del runs[-1]["phases"]["wall-ms"]["output"]
        self.assertEqual(compare_phases(runs), [
            dict(phase="bodies", a_ms=11, b_ms=5, delta_ms=-6),
            dict(phase="guards", a_ms=1, b_ms=4, delta_ms=3)])
        for run in runs:
            run["phases"]["analysis-ms"] = {"assignability": 2 if run["variant"] == "A" else 5}
        self.assertEqual(compare_phases(runs, "analysis-ms"), [
            dict(phase="assignability", a_ms=2, b_ms=5, delta_ms=3)])
        del runs[0]["phases"]["analysis-ms"]
        self.assertEqual(compare_phases(runs, "analysis-ms"), [])

    def test_only_known_numeric_metrics_leave_the_process(self):
        data = {"total-ms": 15.5, "check-ms": 10, "heap-used-mib": 128,
                "counts": {"return-miss-empty": 2, "return-miss-mode": "private", "private": 1,
                           "return-empty-repeat": 1, "return-skip-definition": 1,
                           "return-skip-observations": 0, "return-stored": 1},
                "analysis-ms": {"assignability": 5, "private class": 8, "narrowing": "private"},
                "analysis-counts": {"assignability": 17, "private class": 42, "java-overloads": 0,
                                    "narrowing": True, "return-inference": 1.5, "callback-inference": -2},
                "file": "private.clj", "diagnostics": ["private error"],
                "parallel-bodies": {"workers": 8, "chunks": 20, "worker-ms": 52.1,
                                    "await-ms": "private", "retry-ms": -1, "private-file": 100},
                "wall-ms": {"bodies": 10, "other": 0, "inputs": "private path",
                            "private namespace": 42, "guards": True, "output": -1},
                "worker-ms": {"parse": 4, "return-wait": float("inf"),
                              "read-decode": float("nan"), "private task": 1}}
        stream = io.BytesIO(b'JVM warning\xff\n{"wall-ms": null}\n[]\n' +
                            json.dumps(data).encode() + b'\nprivate log\n')
        self.assertEqual(phase_metrics(stream), {
            "total-ms": 15.5, "check-ms": 10, "heap-used-mib": 128,
            "counts": {"return-miss-empty": 2, "return-empty-repeat": 1, "return-skip-definition": 1,
                       "return-skip-observations": 0, "return-stored": 1},
            "analysis-ms": {"assignability": 5},
            "analysis-counts": {"assignability": 17, "java-overloads": 0},
            "parallel-bodies": {"workers": 8, "chunks": 20, "worker-ms": 52.1},
            "wall-ms": {"bodies": 10, "other": 0}, "worker-ms": {"parse": 4}})

    def test_missing_metrics_fail_without_echoing_input(self):
        for data in [b'private log', b'{"total-ms":1,"wall-ms":{"private":1}}',
                     b'{"total-ms":"private","wall-ms":{"inputs":1}}']:
            with self.assertRaisesRegex(ValueError, "^Missing extended diagnostics$"):
                phase_metrics(io.BytesIO(data))


if __name__ == "__main__":
    unittest.main()
