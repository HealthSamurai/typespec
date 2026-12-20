import contextlib
import io
import json
import unittest
from unittest import mock

from private_check import compare_process, compare_phases, compare_reports, diagnostic_inventory, main, phase_metrics, saved_summary, source_kind_counts


class SavedReportTest(unittest.TestCase):
    def test_argument_and_arity_summaries_allow_only_known_reasons(self):
        issue = dict(code="TSP2345", severity="error", file="private.clj")
        call = dict(issue, code="TSP2554")
        summary = saved_summary({"diagnostics": [
            dict(issue, reasons=["nullable-element"]), dict(issue, reasons=["collection-element"]),
            dict(issue, reasons=["parameter-hint"]), dict(issue, reasons=["malli-instance"]),
            dict(issue, reasons=["malli-regex"]), dict(issue, reasons=["private"]), issue,
            dict(call, reasons=["callback-arity"]), dict(call, reasons=["possibly-empty-input"]),
            dict(call, reasons=["empty-input"]), dict(call, reasons=["private"])]})
        self.assertEqual(summary["argument_by_reason"], {"parameter-hint": 1, "malli-regex": 1,
                                                         "nullable-element": 1, "collection-element": 1,
                                                         "malli-instance": 1, "unclassified": 2})
        self.assertEqual(summary["arity_by_reason"], {"callback-arity": 1, "empty-input": 1,
                                                      "possibly-empty-input": 1, "unclassified": 1})
        self.assertNotIn("private", json.dumps(summary))

    def test_nullable_reasons_count_each_site_once_and_hide_private_labels(self):
        issue = dict(code="TSP2531", severity="error", file="secret.clj")
        summary = saved_summary({"diagnostics": [
            issue, dict(issue, reasons=["secret"]), dict(issue, reasons=["optional-key"] * 2),
            dict(issue, reasons=["parse-failure"]), dict(issue, reasons=["missing-extern"]),
            dict(issue, reasons=["exception-message"]), dict(issue, reasons=["search-miss"]),
            dict(issue, reasons=["nullable-return"]), dict(issue, reasons=["nullable-lookup"]),
            dict(issue, reasons=["nullable-class"]),
            dict(issue, reasons=["short-sequence"]), dict(issue, reasons=["nil-element"]),
            dict(issue, reasons=["untyped-parameter"]), dict(issue, reasons=["keyword-conversion"]),
            dict(issue, reasons=["optional-key", "parse-failure"]),
            dict(issue, code="TSP2345", reasons=["parse-failure"])]})
        self.assertEqual(summary["nullable_by_reason"],
                         {"unclassified": 3, "optional-key": 1, "parse-failure": 1, "missing-extern": 1,
                          "exception-message": 1, "search-miss": 1,
                          "nullable-return": 1, "short-sequence": 1, "nil-element": 1,
                          "nullable-class": 1, "nullable-lookup": 1,
                          "untyped-parameter": 1, "keyword-conversion": 1})
        self.assertNotIn("secret", json.dumps(summary))

    def test_legacy_report_counts_distinct_sites_and_filters_names(self):
        note = {"file": "secret.clj", "range": {"start": [4, 3]}, "message": "secret"}
        d = {"file": "secret-api.clj", "range": {"start": [2, 4]}, "id": "secret",
             "code": "TSP210-01", "severity": "warning", "related": [note, note],
             "unknown-origin": {"reason": "missing-extern", "symbol": "secret"}}
        other = dict(d, range={"start": [3, 4]}, **{"unknown-origin": {"reason": "secret"}})
        report = {"diagnostics": [d, d, other, dict(other, code="secret")],
                  "source-coverage": {"status": "partial", "files": ["secret.clj"]},
                  "shared-notes": [{"code": "secret", "use-sites": 999}]}
        summary = saved_summary(report)
        self.assertEqual(summary["shared_notes"], [
            dict(code="TSP210-01", severity="warning", groups=1, largest_group_sites=2)])
        self.assertEqual(summary["unchecked_by_origin"], {"missing-extern": 2, "unclassified": 1})
        self.assertEqual(summary["diagnostics"], 4)
        self.assertEqual(summary["source_coverage"], {"status": "partial", "files_read": 1})
        self.assertNotIn("secret", json.dumps(summary))
        self.assertEqual(saved_summary({"diagnostics": [d, d]})["shared_notes"], [])

    def test_shared_unknown_origins_group_by_location_and_symbol_without_disclosure(self):
        def issue(symbol, row, reason="unresolved-java"):
            origin = {"symbol": symbol, "file": "secret.clj", "range": {"start": [row, 1]},
                      "reason": reason}
            return {"code": "TSP210-01", "severity": "warning", "unknown-origin": origin,
                    "reasons": ["apply-tail", "possibly-unbound-var"]}

        items = [issue("secret", 1), issue("secret", 1), issue("secret", 2),
                 issue("secret2", 1), issue("secret", 1, "secret-reason")]
        items.extend([dict(items[0], **{"unknown-origin": {"reason": "unresolved-java"}})] * 2)
        summary = saved_summary({"diagnostics": items})
        self.assertEqual(summary["unchecked_by_reason"], {"apply-tail": 7, "possibly-unbound-var": 7})
        self.assertEqual(summary["unchecked_by_origin"], {"unresolved-java": 6, "unclassified": 1})
        self.assertEqual(summary["shared_origins"], [
            dict(reason="unresolved-java", groups=1, diagnostics=2, largest_group=2)])
        self.assertNotIn("secret", json.dumps(summary))

    def test_shared_external_dependencies_require_distinct_sites_and_qualified_symbols(self):
        def issue(symbol, row, reason="missing-extern"):
            origin = {"symbol": symbol, "file": "secret.clj", "range": {"start": [row, 1]},
                      "reason": reason}
            return {"code": "TSP210-01", "severity": "warning", "unknown-origin": origin}

        items = [issue("secret/load", 1), issue("secret/load", 1),
                 issue("secret/load", 2, "missing-extern-var"), issue("secret/other", 3),
                 issue("secret/other", 3), issue("secret/load", 4, "untyped-parameter")]
        items += [issue(sym, row, "unsupported-macro") for row in (1, 2)
                  for sym in ("secret/run", "secret", None)]
        summary = saved_summary({"diagnostics": items})
        self.assertEqual(summary["shared_dependencies"], [
            dict(kind="external-declaration", symbols=1, diagnostics=3, largest_group=3, max_locations=2),
            dict(kind="unsupported-macro", symbols=1, diagnostics=2, largest_group=2, max_locations=2)])
        self.assertNotIn("secret", json.dumps(summary))

    def test_unchecked_reasons_and_reducer_details_never_copy_free_text(self):
        issue = {"severity": "warning", "code": "TSP210-01", "reasons": ["accumulator"]}
        unknown = "the reducer's return type could not be established"
        budget = "the accumulator type could not be proved stable within the analysis budget"
        items = [dict(issue, related=[{"message": msg}, {"message": msg}])
                 for msg in (unknown, budget, "secret", unknown + " secret")]
        items.extend([dict(issue, reasons=["unknown", "unknown", "secret", "secret2"]),
                      dict(issue, reasons=[]), dict(issue, code="TSP2531")])
        summary = saved_summary({"diagnostics": items})
        self.assertEqual(summary["unchecked_by_reason"], {"accumulator": 4, "unknown": 1, "unclassified": 2})
        self.assertEqual(summary["accumulator_failures"], {"unknown-return": 1, "analysis-budget": 1,
                                                           "unclassified": 2})
        self.assertNotIn("secret", json.dumps(summary))

    def test_saved_report_never_starts_java_or_prints_malformed_input(self):
        out = io.StringIO()
        with mock.patch("sys.argv", ["private_check.py", "--summarize-report", "secret.json"]), \
                mock.patch("subprocess.check_output") as java, contextlib.redirect_stdout(out):
            with mock.patch("pathlib.Path.open", return_value=io.StringIO('{"diagnostics":[]}')):
                self.assertEqual(main(), 0)
            self.assertEqual(json.loads(out.getvalue())["diagnostics"], 0)
            with mock.patch("pathlib.Path.open", return_value=io.StringIO("secret")), \
                    self.assertRaises(SystemExit) as caught:
                main()
            self.assertNotIn("secret", str(caught.exception))
            self.assertNotIn("secret", out.getvalue())
            java.assert_not_called()

    def test_compare_saved_reports_requires_matching_complete_inputs(self):
        coverage = {"status": "complete", "found": 1, "read": 1, "files": ["secret.clj"]}
        issue = {"code": "TSP2345", "file": "secret.clj", "severity": "error",
                 "range": {"start": [1, 2], "end": [1, 3]}, "message": "secret"}
        before = {"diagnostics": [issue], "source-coverage": coverage}
        after = {"diagnostics": [dict(issue, message="changed secret"), dict(issue, code="TSP2531")],
                 "source-coverage": coverage}

        def compare(candidate):
            streams = [io.StringIO(json.dumps(r)) for r in (before, candidate)]
            with mock.patch("pathlib.Path.open", side_effect=streams):
                return main()

        out = io.StringIO()
        with mock.patch("sys.argv", ["private_check.py", "--compare-reports", "old.json", "new.json"]), \
                mock.patch("subprocess.check_output") as java, contextlib.redirect_stdout(out):
            self.assertEqual(compare(after), 0)
            result = json.loads(out.getvalue())
            self.assertEqual(result["files"], 1)
            self.assertEqual((result["added"], result["removed"], result["changed"]), (1, 0, 1))
            self.assertEqual([x["code"] for x in result["by_code"]], ["TSP2345", "TSP2531"])
            self.assertNotIn("same_exit", result)
            for invalid in [dict(coverage, files=["other.clj"]), dict(coverage, status="partial"),
                            dict(coverage, read=2), dict(coverage, found=2), {}]:
                with self.assertRaises(SystemExit) as caught:
                    compare({"source-coverage": invalid, "diagnostics": []})
                self.assertNotIn("secret", str(caught.exception))
            with self.assertRaises(SystemExit):
                compare({"source-coverage": coverage, "diagnostics": [dict(issue, range=None)]})
            self.assertNotIn("secret", out.getvalue())
            java.assert_not_called()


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
                                      removed=1, added=2, changed=1, by_code=[
            dict(severity="error", code="TSP2345", removed=1, added=0, changed=0),
            dict(severity="error", code="TSP2531", removed=0, added=1, changed=1),
            dict(severity="warning", code="TSP2531", removed=0, added=1, changed=0)]))

    def test_unrecognized_codes_and_severities_are_never_exported(self):
        issue = dict(file="secret", code="TSP123-secret", severity="secret", message="secret")
        result = compare_reports(([], diagnostic_inventory([]), 1),
                                 ([], diagnostic_inventory([issue, dict(issue, code=None)]), 1))
        self.assertNotIn("secret", json.dumps(result))
        self.assertEqual(result["by_code"], [
            dict(severity="unclassified", code="unclassified", removed=0, added=2, changed=0)])

    def test_diagnostic_order_does_not_change_the_report(self):
        issues = [dict(code="TSP2531", message=m) for m in ["first", "second", "first"]]
        before = diagnostic_inventory(issues)
        after = diagnostic_inventory(reversed(issues))
        self.assertEqual(before, after)
        self.assertEqual(compare_reports(([], before, 1), ([], after, 1)),
                         dict(same_files=True, same_exit=True, removed=0, added=0, changed=0))


class PhaseMetricsTest(unittest.TestCase):
    def test_offline_timings_do_not_disclose_locations_or_user_categories(self):
        data = {"total-ms": 50, "wall-ms": {"bodies": 48}, "slow-forms": [
            {"file": "secret.clj", "row": 562, "col": 823, "mode": "parallel", "elapsed-ms": 20,
             "other-ms": 3, "analysis-ms": {"return-wait": 15, "assignability": 2, "secret": 42}},
            {"file": "secret.clj", "mode": "retry", "elapsed-ms": 10, "other-ms": 8,
             "analysis-ms": {"assignability": 2, "secret": "value"}},
            {"file": "secret.clj", "mode": "secret", "elapsed-ms": 6,
             "analysis-ms": {"narrowing": 6, "return-wait": False}},
            {"file": "secret.clj", "elapsed-ms": -1}, False, {"elapsed-ms": float("nan")}]}
        stream = io.BytesIO(b"private log\xff\n" + json.dumps(data).encode() + b"\nsecret")
        out = io.StringIO()
        with mock.patch("sys.argv", ["private_check.py", "--summarize-timings", "secret.log"]), \
                mock.patch("pathlib.Path.open", return_value=stream), \
                mock.patch("subprocess.check_output") as java, contextlib.redirect_stdout(out):
            self.assertEqual(0, main())
        java.assert_not_called()
        summary = json.loads(out.getvalue())
        self.assertEqual(summary["slow-forms"], {
            "count": 3, "max-ms": 20, "median-ms": 10, "worker-ms": 36,
            "by-mode": {"parallel": 1, "retry": 1},
            "dominant": {"return-wait": 1, "other": 1, "narrowing": 1},
            "analysis-ms": {"assignability": 4, "narrowing": 6, "return-wait": 15}, "other-ms": 11})
        self.assertNotRegex(out.getvalue(), 'secret|private|562|823|"file"|"row"|"col"')

    def test_cached_and_missing_timing_profiles(self):
        self.assertEqual({"count": 0}, phase_metrics(io.BytesIO(
            b'{"total-ms":1,"wall-ms":{"cache":1},"slow-forms":[]}'))["slow-forms"])
        with mock.patch("sys.argv", ["private_check.py", "--summarize-timings", "secret.log"]), \
                mock.patch("pathlib.Path.open", return_value=io.BytesIO(b"secret")):
            with self.assertRaisesRegex(SystemExit, "^Cannot process timing report"):
                main()


    def test_process_medians_include_spread_and_avoid_zero_division(self):
        runs = [dict(variant=v, seconds=t, cpu_seconds=0, peak_rss_mib=rss, secret=42)
                for v, t, rss in zip("ABBA", [12, 8, 7, 8], [100, 108, 112, 100])]
        result = compare_process(runs)
        self.assertEqual(result["seconds"], dict(a=10, b=7.5, delta=-2.5, delta_percent=-25,
                                                 a_range=[8, 12], b_range=[7, 8]))
        self.assertEqual(result["peak_rss_mib"]["delta_percent"], 10)
        self.assertIsNone(result["cpu_seconds"]["delta_percent"])
        self.assertNotIn("secret", result)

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

    def test_analysis_cost_uses_per_run_ratios_and_handles_legacy_jars(self):
        runs = [dict(variant=v, phases={"analysis-ms": {"narrowing": ms},
                                        "analysis-counts": {"narrowing": count}})
                for v, ms, count in zip("ABBA", [1, 2, 4, 9], [2, 4, 4, 6])]
        row, = compare_phases(runs, "analysis-ms")
        self.assertEqual(row, dict(phase="narrowing", a_ms=5, b_ms=3, delta_ms=-2,
                                   a_calls=4, b_calls=4, a_us_per_call=1000, b_us_per_call=750))
        del runs[0]["phases"]["analysis-counts"]
        runs[1]["phases"]["analysis-counts"]["narrowing"] = 0
        row, = compare_phases(runs, "analysis-ms")
        self.assertEqual(row, dict(phase="narrowing", a_ms=5, b_ms=3, delta_ms=-2, b_calls=2))

    def test_costs_survive_comparison_with_a_jar_without_analysis_timings(self):
        old = phase_metrics([b'{"total-ms":1,"wall-ms":{"bodies":1}}'])
        new = phase_metrics([b'{"total-ms":1,"wall-ms":{"bodies":1},'
                             b'"analysis-ms":{"assignability":1,"narrowing":0},'
                             b'"analysis-counts":{"assignability":3,"narrowing":0},'
                             b'"analysis-us-per-call":{"untrusted":42}}'])
        self.assertNotIn("analysis-us-per-call", old)
        self.assertEqual(new["analysis-us-per-call"], {"assignability": 333.333})
        self.assertEqual(compare_phases([dict(variant="A", phases=old),
                                         dict(variant="B", phases=new)], "analysis-ms"), [])

    def test_preserve_per_call_costs_only_for_measured_checks(self):
        metrics = phase_metrics([b'{"total-ms":1,"wall-ms":{"bodies":1},'
                                 b'"analysis-ms":{"return-wait":4,"return-check":0.003,"malli-schema":0,"narrowing":2},'
                                 b'"analysis-counts":{"return-wait":2,"return-check":4,"malli-schema":0,"narrowing":2},'
                                 b'"analysis-us-per-call":{"return-check":0.763,"malli-schema":0,"narrowing":"x",'
                                 b'"private":12,"assignability":33}}'])
        self.assertEqual(metrics["analysis-us-per-call"], {"return-check": 0.763, "narrowing": 1000, "return-wait": 2000})
        changes = compare_phases([dict(variant=v, phases=metrics) for v in "AB"], "analysis-ms")
        row, = [x for x in changes if x["phase"] == "return-check"]
        self.assertEqual(row["b_us_per_call"], 0.763)

    def test_only_known_numeric_metrics_leave_the_process(self):
        data = {"total-ms": 15.5, "check-ms": 10, "heap-used-mib": 128,
                "counts": {"files": 5, "errors": 2, "forms": 1.5, "warnings": False,
                           "return-miss-empty": 2, "return-miss-mode": "private", "private": 1,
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
            "counts": {"files": 5, "errors": 2, "return-miss-empty": 2, "return-empty-repeat": 1, "return-skip-definition": 1,
                       "return-skip-observations": 0, "return-stored": 1},
            "analysis-ms": {"assignability": 5},
            "analysis-us-per-call": {"assignability": 294.118},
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
