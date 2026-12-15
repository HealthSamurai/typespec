import io
import json
import unittest

from private_check import compare_phases, phase_metrics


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
                "counts": {"return-miss-empty": 2, "return-miss-mode": "private", "private": 1},
                "analysis-ms": {"assignability": 5, "private class": 8, "narrowing": "private"},
                "file": "private.clj", "diagnostics": ["private error"],
                "wall-ms": {"bodies": 10, "other": 0, "inputs": "private path",
                            "private namespace": 42, "guards": True, "output": -1},
                "worker-ms": {"parse": 4, "return-wait": float("inf"),
                              "read-decode": float("nan"), "private task": 1}}
        stream = io.BytesIO(b'JVM warning\xff\n{"wall-ms": null}\n[]\n' +
                            json.dumps(data).encode() + b'\nprivate log\n')
        self.assertEqual(phase_metrics(stream), {
            "total-ms": 15.5, "check-ms": 10, "heap-used-mib": 128,
            "counts": {"return-miss-empty": 2},
            "analysis-ms": {"assignability": 5},
            "wall-ms": {"bodies": 10, "other": 0}, "worker-ms": {"parse": 4}})

    def test_missing_metrics_fail_without_echoing_input(self):
        for data in [b'private log', b'{"total-ms":1,"wall-ms":{"private":1}}',
                     b'{"total-ms":"private","wall-ms":{"inputs":1}}']:
            with self.assertRaisesRegex(ValueError, "^Missing extended diagnostics$"):
                phase_metrics(io.BytesIO(data))


if __name__ == "__main__":
    unittest.main()
