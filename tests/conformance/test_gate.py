"""Exercise the loop's stop conditions without making API requests."""

import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest import mock

import check


class GateTests(unittest.TestCase):
    def test_html_precedes_css_even_in_other_suites(self):
        core = {"html/p": "PASS", "css/box": "FAIL"}
        wpt = {"html/wpt/ref": "ERROR"}
        self.assertEqual(check.next_case([core, wpt]), "html/wpt/ref")
        wpt["html/wpt/ref"] = "PASS"
        self.assertEqual(check.next_case([core, wpt]), "css/box")
        core["css/box"] = "PASS"
        self.assertIsNone(check.next_case([core, wpt]))

    def test_same_pass_count_can_hide_regressions(self):
        old = {"a": "PASS", "b": "FAIL", "c": "FAIL", "d": "ERROR"}
        new = {"a": "FAIL", "b": "PASS", "c": "ERROR"}
        self.assertEqual(list(check.regressions(old, new)), [
            "a: PASS -> FAIL", "c: FAIL -> ERROR", "d: ERROR -> MISSING"])

    def test_only_a_green_target_and_green_suites_can_advance(self):
        with tempfile.TemporaryDirectory() as temp:
            baseline = Path(temp) / "baseline.tsv"
            before = {"html/a": "FAIL", "css/b": "PASS"}
            check.save(baseline, before)
            with (mock.patch.object(check, "BASELINE", baseline),
                  mock.patch.object(check.subprocess, "check_output", return_value=temp),
                  mock.patch("sys.argv", ["check.py", "--advance", "html/a"]),
                  mock.patch.object(check, "measure") as measure,
                  mock.patch.object(check, "regression_suites") as suites):
                measure.return_value = before
                self.assertEqual(check.main(), 1)
                measure.return_value = {"html/a": "PASS", "css/b": "FAIL"}
                self.assertEqual(check.main(), 1)
                self.assertEqual(check.read_results(baseline), before)
                measure.return_value = {"html/a": "PASS", "css/b": "PASS"}
                suites.side_effect = subprocess.CalledProcessError(1, "sbcl")
                with self.assertRaises(subprocess.CalledProcessError):
                    check.main()
                self.assertEqual(check.read_results(baseline), before)
                suites.side_effect = None
                self.assertEqual(check.main(), 0)
                self.assertEqual(check.read_results(baseline), measure.return_value)

    def test_usage_gate(self):
        with tempfile.TemporaryDirectory() as temp:
            usage = Path(temp) / "cursor-usage"
            usage.write_text('#!/bin/sh\nprintf "%s\\n" "$REPORT"\nexit "$STATUS"\n')
            usage.chmod(0o700)

            def guard(report, status="0"):
                env = dict(os.environ, PATH=temp + ":" + os.environ["PATH"],
                           REPORT=report, STATUS=status)
                return subprocess.run([check.ROOT / "scripts/closure-loop.sh", "--usage"],
                                      text=True, capture_output=True, env=env)

            at_limit = guard("Cursor models 100% used\n  API   95% used")
            self.assertEqual(at_limit.returncode, 0)
            self.assertNotIn("paused", at_limit.stdout)
            self.assertIn("paused", guard("API 95.1% used").stdout)
            self.assertNotEqual(guard("Cursor models 40% used").returncode, 0)
            self.assertNotEqual(guard("API 30% used", "1").returncode, 0)
            self.assertNotEqual(guard("API 30% used\nAPI 99% used").returncode, 0)


if __name__ == "__main__":
    unittest.main()
