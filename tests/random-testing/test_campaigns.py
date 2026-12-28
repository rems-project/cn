"""Synthetic report and baseline regressions; no Austen installation required."""

import contextlib
import copy
import io
import json
from pathlib import Path
import tempfile
import unittest
from unittest import mock

import campaigns


BLOCKER = {
    "outcome": "blocked", "stage": "generate", "kind": "driver.unrunnable", "blame": "spec",
    "message": "the generator is structurally unrunnable: no scalar width for base type Integer",
    "reason": "Austen 0.0.1 cannot generate unbounded CN Integer arguments.",
}
CONVERSION_BLOCKER = {
    "outcome": "blocked", "stage": "convert", "kind": "driver.convert", "blame": "spec",
    "message": "convert target: Transform(UnsupportedIndexType { bt: Integer })",
    "reason": "Austen 0.0.1 rejects bounded integer map indices during conversion.",
}
PARTIAL_BLOCKER = {
    **BLOCKER,
    "message": "the generator is structurally unrunnable: input defaults do not support base type Integer",
    "reason": "Austen cannot generate a later recursive branch after executing earlier inputs.",
}
INCONCLUSIVE = {"outcome": "inconclusive", "reason": "No inputs were dispatched within the budget."}
UNSUPPORTED = {"outcome": "unsupported", "reason": "Every selected input has an unsupported precondition oracle."}


def function_counts(report):
    """Keep the singleton fixture's native per-function counters coherent."""
    report["functions"] = [{
        "id": 0, "name": "target", "gave_up": False,
        **{key: report[key] for key in ("inputs", "rejected", "dispatched", "crashes")},
        "post_failed": report["findings"]["post_failed"],
        "pre_failed": report["oracle"]["pre_failed"] if report["oracle"] else 0,
        "parse_rejected": report["oracle"]["parse_rejected"] if report["oracle"] else 0,
    }]
    return report


def successful_report(engine="bennet", confirmed=0):
    return function_counts({
        "schema_version": 1, "function": "target", "engine": engine,
        "budget": "function-seconds", "duration": 1, "seed": 0,
        "inputs": 5, "rejected": 2, "rejections": {"retries-exhausted": 2},
        "provenance": {"configuration": {
            "engine": engine, "duration_seconds": None, "function_duration_seconds": 1,
            "seed": 0, "mode": "campaign", "check_heap_ownership": True,
        }},
        "check_heap_ownership": True, "effective_check_heap_ownership": True,
        "status": "ok", "stage": "complete", "error": None,
        "exit": 1 if confirmed else 0, "seen": 5, "selected": 5, "dispatched": 3,
        "crashes": confirmed,
        "findings": {"unit": "crashing-executions", "confirmed": confirmed,
                     "post_failed": confirmed, "capped": False},
        "oracle": {"parse_rejected": 1, "pre_passed": 3, "pre_failed": 1,
                   "pre_unsupported": 0, "pre_internal_error": 0, "post_unsupported": 0},
    })


def blocked_report(engine="bennet"):
    report = successful_report(engine)
    report.update(status="error", stage="generate", exit=2, seen=0, selected=0, dispatched=0,
                  inputs=0, rejected=0, rejections={}, oracle=None,
                  error={key: BLOCKER[key] for key in ("kind", "blame", "message")})
    return function_counts(report)


def conversion_report(engine="bennet"):
    report = successful_report(engine)
    report.update(status="error", stage="convert", exit=2,
                  error={key: CONVERSION_BLOCKER[key] for key in ("kind", "blame", "message")})
    report.update({key: None for key in campaigns.CONVERSION_NULL_FIELDS})
    return report


def partial_blocker_report(engine="bennet"):
    report = successful_report(engine)
    report.update(status="error", stage="generate", exit=2,
                  error={key: PARTIAL_BLOCKER[key] for key in ("kind", "blame", "message")})
    return report


def inconclusive_report(engine="bennet"):
    report = successful_report(engine)
    report.update(seen=0, selected=0, dispatched=0, oracle=None, inputs=0, rejected=3,
                  rejections={"solver-unknown": 1, "retries-exhausted": 2})
    return function_counts(report)


def unsupported_report(engine="bennet"):
    report = successful_report(engine)
    report.update(seen=106, selected=106, dispatched=0, inputs=106, rejected=0, rejections={})
    report["oracle"] = {key: 106 if key == "pre_unsupported" else 0
                        for key in campaigns.ORACLE_COUNTERS}
    return function_counts(report)


class CampaignTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="cn campaign tests ")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name).resolve()
        self.fixture = self.root / "fixtures/campaigns/fixture.pass.c"
        self.fixture.parent.mkdir(parents=True)
        self.fixture.write_text("int target(void) { return 0; }\n")
        self.manifest = self.root / "campaigns.json"
        self.contents = {
            "version": 1, "duration_seconds": 1, "seed": 0,
            "cases": [{"id": "fixture", "source": "fixtures/campaigns/fixture.pass.c",
                       "function": "target", "intent": "pass",
                       "expected": {engine: {"outcome": "pass"} for engine in campaigns.ENGINES}}],
        }
        self.manifest.write_text(json.dumps(self.contents))
        self.output = self.root / "output"
        self.output.mkdir()
        self.stdout = io.StringIO()
        self.enterContext(contextlib.redirect_stdout(self.stdout))
        self.commands = []
        self.quiet = []

    def write_manifest(self):
        self.manifest.write_text(json.dumps(self.contents))

    def expect(self, outcome, *, intent="pass"):
        self.contents["cases"][0]["intent"] = intent
        self.contents["cases"][0]["expected"] = {engine: copy.deepcopy(outcome) for engine in campaigns.ENGINES}
        self.write_manifest()

    def fake_command(self, reports=None, *, status=None, contents=None):
        def run(command, log_path, timeout, quiet=False):
            self.commands.append(command)
            self.quiet.append(quiet)
            log_path.write_text("command output\n")
            if command[0] == "dune":
                return 0
            engine = command[2]
            report_path = log_path.parent / "report.json"
            report_path.parent.mkdir(parents=True, exist_ok=True)
            if reports is not None:
                report = reports(engine)
                report_path.write_text(json.dumps(report))
                return report["exit"] if status is None else status
            if contents is not None:
                report_path.write_text(contents)
            return 0 if status is None else status
        return run

    def run_campaigns(self, run, **kwargs):
        return campaigns.check_campaigns(self.output, 30, run, manifest_path=self.manifest, **kwargs)

    def summary(self):
        return json.loads((self.output / "campaigns/summary.json").read_text())

    def classify(self, report, status=None):
        return campaigns.classify_report(report, report["exit"] if status is None else status,
                                         fn="target", engine="bennet", duration=1, seed=0)

    def assert_rejects(self, factory, mutations, status=None):
        for name, mutate in mutations:
            with self.subTest(name=name):
                report = factory()
                mutate(report)
                with self.assertRaises(RuntimeError):
                    self.classify(report, status=status)

    def test_runs_both_engines_with_explicit_seed_and_budget(self):
        self.run_campaigns(self.fake_command(successful_report))
        self.assertEqual(len(self.commands), 3)
        self.assertEqual(self.commands[0], ["dune", "build", "bin/main.exe", "--profile=dev"])
        for command in self.commands[1:]:
            self.assertIn("--seed=0", command)
            self.assertIn("--until-timeout=1", command)
            self.assertIn("--only=target", command)
            self.assertEqual(command[-1], str(self.fixture))
        self.assertEqual([row["actual"] for row in self.summary()], ["pass", "pass"])
        self.assertTrue(all(not row["changed"] for row in self.summary()))
        self.assertTrue((self.output / "campaigns/summary.md").is_file())

    @staticmethod
    def configured_report(top=(), **configuration):
        """A successful report with top-level and configuration fields replaced."""
        def report(engine):
            contents = successful_report(engine)
            contents.update(top)
            contents["provenance"]["configuration"].update(configuration)
            return contents
        return report

    def test_forwards_a_case_generator_size(self):
        self.contents["cases"][0]["max_generator_size"] = 32
        self.write_manifest()
        self.run_campaigns(self.fake_command(self.configured_report(max_generator_size=32)))
        for command in self.commands[1:]:
            self.assertIn("--max-generator-size=32", command)
        self.assertTrue(all(row["actual"] == "pass" for row in self.summary()))

    def test_forwards_fulminate_to_both_engines(self):
        self.contents["cases"][0]["with_fulminate"] = True
        self.write_manifest()
        self.run_campaigns(self.fake_command(successful_report))
        for command in self.commands[1:]:
            self.assertIn("--with-fulminate", command)

    def test_a_case_overrides_the_manifest_fulminate_default(self):
        self.contents["with_fulminate"] = True
        for override, expected in ((None, True), (False, False)):
            with self.subTest(override=override):
                if override is not None:
                    self.contents["cases"][0]["with_fulminate"] = override
                self.write_manifest()
                self.commands.clear()
                self.output = self.root / f"output-{override}"
                self.output.mkdir()
                self.run_campaigns(self.fake_command(successful_report))
                self.assertEqual(len(self.commands), 3)
                for command in self.commands[1:]:
                    self.assertEqual("--with-fulminate" in command, expected)

    def test_rejects_a_non_boolean_fulminate_default(self):
        self.contents["with_fulminate"] = "yes"
        self.write_manifest()
        with self.assertRaisesRegex(RuntimeError, "with_fulminate must be a boolean"):
            self.run_campaigns(self.fake_command(successful_report))

    def test_seed_override_replaces_the_manifest_seed(self):
        report = self.configured_report({"seed": 7}, seed=7)
        self.run_campaigns(self.fake_command(report), seed=7)
        for command in self.commands[1:]:
            self.assertIn("--seed=7", command)
        self.assertTrue(all(row["actual"] == "pass" for row in self.summary()))
        self.assertIn("Campaign seed: 7", (self.output / "campaigns/summary.md").read_text())

    def test_rejects_an_invalid_or_unhonoured_seed_override(self):
        with self.assertRaisesRegex(RuntimeError, "seed"):
            self.run_campaigns(self.fake_command(successful_report), seed=-1)
        with self.assertRaisesRegex(RuntimeError, "seed"):
            self.run_campaigns(self.fake_command(successful_report), seed=7)

    def test_forwards_a_case_duration(self):
        self.contents["cases"][0]["duration_seconds"] = 5
        report = self.configured_report({"duration": 5}, function_duration_seconds=5)
        self.write_manifest()
        self.run_campaigns(self.fake_command(report))
        for command in self.commands[1:]:
            self.assertIn("--until-timeout=5", command)
        self.assertTrue(all(row["actual"] == "pass" for row in self.summary()))

    def test_rejects_a_report_at_the_default_duration_for_a_widened_case(self):
        self.contents["cases"][0]["duration_seconds"] = 5
        self.write_manifest()
        with self.assertRaisesRegex(RuntimeError, "duration"):
            self.run_campaigns(self.fake_command(successful_report))

    def test_rejects_a_report_at_another_generator_size(self):
        self.contents["cases"][0]["max_generator_size"] = 32
        self.write_manifest()
        for configuration in ({"max_generator_size": 100}, {}):
            with self.subTest(configuration=configuration):
                report = self.configured_report(**configuration)("bennet")
                with self.assertRaisesRegex(RuntimeError, "max_generator_size"):
                    campaigns.classify_report(report, 0, fn="target", engine="bennet", duration=1,
                                              seed=0, max_generator_size=32)

    def test_engine_filter_keeps_both_expected_engines_in_manifest(self):
        self.run_campaigns(self.fake_command(successful_report), engine="darcy")
        self.assertEqual(len(self.commands), 2)
        self.assertEqual(self.summary()[0]["engine"], "darcy")

    def test_runs_the_binary_in_the_selected_dune_build_directory(self):
        build = self.root / "isolated build"
        with mock.patch.dict(campaigns.os.environ, {"DUNE_BUILD_DIR": str(build)}):
            self.run_campaigns(self.fake_command(successful_report))
        self.assertEqual(self.commands[1][0], str(build / "default/bin/main.exe"))

    def test_accepts_report_backed_finding(self):
        self.expect({"outcome": "finding"}, intent="finding")
        self.run_campaigns(self.fake_command(lambda engine: successful_report(engine, 1)))
        self.assertTrue(all(row["confirmed"] == 1 for row in self.summary()))

    def test_accepts_only_exact_reviewed_blocker(self):
        self.expect(BLOCKER)
        self.run_campaigns(self.fake_command(blocked_report))
        self.assertTrue(all(row["actual"] == "blocked" and not row["changed"] for row in self.summary()))

    def test_generator_blocker_after_partial_dispatch_preserves_executed_count(self):
        self.expect(PARTIAL_BLOCKER)
        self.run_campaigns(self.fake_command(partial_blocker_report))
        self.assertTrue(all(row["actual"] == "blocked" and not row["changed"] for row in self.summary()))
        self.assertTrue(all(row["dispatched"] == 3 and row["confirmed"] == 0 for row in self.summary()))

    def test_partial_generator_blocker_requires_consistent_supported_oracles(self):
        mutations = [
            ("missing oracle", lambda report: report.pop("oracle")),
            ("null oracle", lambda report: report.update(oracle=None)),
            ("dispatch exceeds preconditions", lambda report: report["oracle"].update(pre_passed=2)),
            ("oracle exceeds selected", lambda report: report["oracle"].update(pre_failed=3)),
            ("dispatch exceeds selected", lambda report: report.update(selected=2)),
            ("confirmed finding", lambda report: (report.update(crashes=1),
                 report["findings"].update(confirmed=1, post_failed=1))),
        ]
        for field in ("pre_unsupported", "post_unsupported", "pre_internal_error"):
            mutations.append((field, lambda report, field=field: report["oracle"].update({field: 1})))
        for field in campaigns.ORACLE_COUNTERS:
            mutations.append(("missing " + field, lambda report, field=field: report["oracle"].pop(field)))
            mutations.append(("bool " + field, lambda report, field=field: report["oracle"].update({field: False})))
        self.assert_rejects(partial_blocker_report, mutations)

    def test_zero_dispatch_generator_blocker_still_requires_explicit_null_oracle(self):
        report = blocked_report()
        report["oracle"] = successful_report()["oracle"]
        with self.assertRaises(RuntimeError):
            self.classify(report)

    def test_accepts_sparse_conversion_report_with_verified_provenance(self):
        self.expect(CONVERSION_BLOCKER)
        self.run_campaigns(self.fake_command(conversion_report))
        self.assertTrue(all(row["actual"] == "blocked" and not row["changed"] for row in self.summary()))
        self.assertTrue(all(row["confirmed"] is None and row["dispatched"] is None for row in self.summary()))

    def test_conversion_blocker_rejects_missing_or_inconsistent_identity_and_counters(self):
        mutations = [
            ("wrong top-level duration", lambda report: report.update(duration=2)),
            ("wrong exit", lambda report: report.update(exit=0)),
            ("wrong status", lambda report: report.update(status="ok")),
            ("wrong blame", lambda report: report["error"].update(blame="environment")),
            ("wrong kind", lambda report: report["error"].update(kind="build.cc")),
            ("missing error", lambda report: report.pop("error")),
            ("empty message", lambda report: report["error"].update(message="")),
        ]
        for field in campaigns.CONVERSION_NULL_FIELDS:
            mutations.append(("missing nullable " + field,
                              lambda report, field=field: report.pop(field)))
            mutations.append(("non-null " + field,
                              lambda report, field=field: report.update({field: 0})))
        self.assert_rejects(conversion_report, mutations, status=2)
        with self.assertRaises(RuntimeError):
            self.classify(conversion_report(), status=0)

    def test_inconclusive_campaign_records_rejections_without_fingerprinting_counts(self):
        self.expect(INCONCLUSIVE)
        def rejected(engine):
            report = inconclusive_report(engine)
            report["rejections"]["solver-unknown"] = 1 if engine == "bennet" else 9
            return report
        self.run_campaigns(self.fake_command(rejected, status=2))
        rows = self.summary()
        self.assertTrue(all(row["actual"] == "inconclusive" and not row["changed"] for row in rows))
        self.assertEqual([row["rejections"]["solver-unknown"] for row in rows], [1, 9])
        self.assertTrue(all(row["observed"] == {"outcome": "inconclusive"} for row in rows))
        self.assertIn("solver-unknown", (self.output / "campaigns/summary.md").read_text())

    def test_tracks_campaigns_with_only_unsupported_preconditions(self):
        self.expect(UNSUPPORTED)
        self.run_campaigns(self.fake_command(unsupported_report, status=2))
        self.assertTrue(all(row["actual"] == "unsupported" and not row["changed"] for row in self.summary()))
        self.assertTrue(all(row["dispatched"] == row["confirmed"] == 0 for row in self.summary()))

    def test_unsupported_requires_exact_precondition_only_failure_shape(self):
        mutations = [
            ("wrong report exit", lambda report: report.update(exit=2)),
            ("wrong report status", lambda report: report.update(status="error")),
            ("wrong stage", lambda report: report.update(stage="generate")),
            ("error object", lambda report: report.update(error={})),
            ("dispatch", lambda report: report.update(dispatched=1)),
            ("findings", lambda report: (report.update(crashes=1, dispatched=1),
                 report["findings"].update(confirmed=1, post_failed=1))),
            ("too few seen", lambda report: report.update(seen=105)),
            ("missing selected input", lambda report: report.update(selected=105)),
            ("unaccounted selected input", lambda report: report.update(seen=107, selected=107)),
            ("zero unsupported", lambda report: report["oracle"].update(pre_unsupported=0)),
            ("unknown oracle counter", lambda report: report["oracle"].update(post_internal_error=0)),
        ]
        for field in campaigns.ORACLE_COUNTERS:
            mutations.append(("missing " + field, lambda report, field=field: report["oracle"].pop(field)))
            mutations.append(("bool " + field, lambda report, field=field: report["oracle"].update({field: False})))
            mutations.append(("negative " + field, lambda report, field=field: report["oracle"].update({field: -1})))
            if field != "pre_unsupported":
                mutations.append(("nonzero " + field,
                                  lambda report, field=field: report["oracle"].update({field: 1})))
        self.assert_rejects(unsupported_report, mutations, status=2)
        for status in (0, 1):
            with self.subTest(status=status), self.assertRaises(RuntimeError):
                self.classify(unsupported_report(), status=status)

    def test_inconclusive_rejects_inconsistent_status_counters_and_rejections(self):
        mutations = [
            ("wrong exit", lambda report: report.update(exit=2)),
            ("wrong status", lambda report: report.update(status="error")),
            ("wrong stage", lambda report: report.update(stage="generate")),
            ("error present", lambda report: report.update(error={})),
            ("missing error", lambda report: report.pop("error")),
            ("oracle present", lambda report: report.update(oracle={})),
            ("missing oracle", lambda report: report.pop("oracle")),
            ("missing rejections", lambda report: report.pop("rejections")),
            ("negative rejection", lambda report: report.update(rejections={"solver-unknown": -1})),
            ("bool rejection", lambda report: report.update(rejections={"solver-unknown": True})),
            ("empty rejection name", lambda report: report.update(rejections={"": 1})),
        ]
        for field in ("seen", "selected", "dispatched", "crashes"):
            mutations.append(("nonzero " + field, lambda report, field=field: report.update({field: 1})))
        for field in ("confirmed", "post_failed"):
            mutations.append(("nonzero " + field,
                              lambda report, field=field: report["findings"].update({field: 1})))
        self.assert_rejects(inconclusive_report, mutations, status=2)
        for status in (0, 1):
            with self.subTest(status=status), self.assertRaises(RuntimeError):
                self.classify(inconclusive_report(), status=status)

    def test_any_change_from_the_baseline_fails(self):
        def reworded(engine):
            report = blocked_report(engine)
            report["error"]["message"] = "a different unsupported type"
            return report
        for name, expected, reports, actual in (
            ("improvement", BLOCKER, successful_report, "pass"),
            ("regression", {"outcome": "pass"}, lambda engine: successful_report(engine, 1), "finding"),
            ("different blocker", BLOCKER, reworded, "blocked"),
        ):
            with self.subTest(name=name), tempfile.TemporaryDirectory(dir=self.root) as output:
                self.output = Path(output)
                self.expect(expected)
                with self.assertRaisesRegex(RuntimeError, "baseline changed"):
                    self.run_campaigns(self.fake_command(reports))
                self.assertEqual([(row["actual"], row["changed"]) for row in self.summary()],
                                 [(actual, True)] * 2)

    def failure(self, run, **kwargs):
        with self.assertRaises(campaigns.CampaignFailure) as raised:
            self.run_campaigns(run, **kwargs)
        return raised.exception

    def test_failure_names_only_the_changed_case_and_how_to_rerun_it(self):
        self.contents["cases"][0]["intent"] = "finding"
        self.contents["cases"][0]["expected"] = {
            "bennet": {"outcome": "finding"},
            "darcy": {"outcome": "pass", "reason": "Darcy does not reach the bug."},
        }
        self.contents["cases"][0]["max_generator_size"] = 16
        self.write_manifest()
        error = self.failure(self.fake_command(
            self.configured_report({"seed": 7}, seed=7, max_generator_size=16)), seed=7)
        message = str(error)
        self.assertIn("1 of 2 campaigns", message)
        self.assertIn("seed 7", message)
        self.assertIn("fixture/bennet: expected finding, got pass (3 inputs dispatched, 0 findings)", message)
        self.assertNotIn("fixture/darcy", message)
        rerun = next(line for line in message.splitlines() if "rerun:" in line)
        for argument in ("test bennet", "--only=target", "--until-timeout=1", "--seed=7",
                         "--max-generator-size=16", "fixture.pass.c"):
            self.assertIn(argument, rerun)
        self.assertNotIn("--output-dir", rerun)
        self.assertEqual([case.log for case in error.cases],
                         [self.output / "campaigns/fixture/bennet/campaign.log"])

    def test_failure_distinguishes_blockers_with_the_same_outcome(self):
        def reworded(engine):
            report = blocked_report(engine)
            report["error"]["message"] = "a different unsupported type"
            return report
        self.expect(BLOCKER)
        message = str(self.failure(self.fake_command(reworded)))
        self.assertIn(BLOCKER["message"], message)
        self.assertIn("a different unsupported type", message)

    def test_infrastructure_failure_names_its_case_and_log(self):
        def empty(engine):
            return {**successful_report(engine), "dispatched": 0}
        error = self.failure(self.fake_command(empty))
        self.assertIn("fixture/bennet: campaign dispatched zero inputs", str(error))
        self.assertIn("rerun:", str(error))
        self.assertEqual(len(error.cases), 1)
        self.assertIn("ERROR    fixture/bennet: campaign dispatched zero inputs", self.stdout.getvalue())

    def test_infrastructure_failure_keeps_earlier_changes(self):
        self.expect({"outcome": "finding"}, intent="finding")
        def second_is_malformed(engine):
            report = successful_report(engine)
            if engine == "darcy":
                report["schema_version"] = 2
            return report
        error = self.failure(self.fake_command(second_is_malformed))
        self.assertEqual([case.label for case in error.cases], ["fixture/bennet", "fixture/darcy"])

    def test_campaigns_are_quiet_but_the_build_is_streamed(self):
        self.run_campaigns(self.fake_command(successful_report))
        self.assertEqual(self.quiet, [False, True, True])
        self.assertEqual(self.stdout.getvalue().splitlines(), [
            "Campaign seed: 0",
            "ok       fixture/bennet: pass (3 inputs dispatched, 0 findings)",
            "ok       fixture/darcy: pass (3 inputs dispatched, 0 findings)",
        ])

    def test_markdown_summary_puts_changes_before_the_collapsed_table(self):
        self.expect({"outcome": "finding"}, intent="finding")
        self.failure(self.fake_command(
            lambda engine: successful_report(engine, 1 if engine == "darcy" else 0)))
        changed, table = (self.output / "campaigns/summary.md").read_text().split("<details>")
        self.assertIn("1 of 2 campaigns", changed)
        self.assertIn("fixture/bennet: expected finding, got pass", changed)
        self.assertNotIn("fixture/darcy", changed)
        self.assertIn("| fixture | darcy |", table)
        self.assertIn("</details>", table)

    def test_markdown_summary_of_an_unchanged_run_reports_no_changes(self):
        self.run_campaigns(self.fake_command(successful_report))
        summary = (self.output / "campaigns/summary.md").read_text()
        self.assertIn("All 2 campaigns match the baseline", summary)

    def test_markdown_summary_never_reports_a_match_after_an_unexpected_error(self):
        def classify(report, status, *, engine, **kwargs):
            if engine == "darcy":
                raise TypeError("unhashable type")
            return {"outcome": "pass"}
        with mock.patch.object(campaigns, "classify_report", side_effect=classify), \
             self.assertRaisesRegex(TypeError, "unhashable type"):
            self.run_campaigns(self.fake_command(successful_report))
        summary = (self.output / "campaigns/summary.md").read_text()
        self.assertNotIn("match the baseline", summary)
        self.assertIn("Only 1 of 2 campaigns completed.", summary)
        self.assertEqual(self.summary()[1]["error"], "TypeError: unhashable type")

    def test_counts_pluralization_and_multiline_failure_indentation(self):
        self.assertEqual(
            campaigns._counts({"dispatched": 1, "findings": {"confirmed": 1}}),
            "1 input dispatched, 1 finding",
        )
        self.assertEqual(
            campaigns._counts({"dispatched": 2, "findings": {"confirmed": 0}}),
            "2 inputs dispatched, 0 findings",
        )
        error = campaigns.CampaignFailure("1 of 1 campaigns failed:", [
            campaigns.FailedCase("fixture/bennet", Path("fixture.c"),
                                 "first line\nsecond line", "cn test bennet", Path("campaign.log")),
        ])
        self.assertIn("  fixture/bennet: first line\n    second line\n    rerun: cn test bennet", str(error))

    def test_progress_lines_indent_multiline_details(self):
        def reworded(engine):
            report = blocked_report(engine)
            report["error"]["message"] = "first\nsecond"
            return report
        self.expect(BLOCKER)
        self.failure(self.fake_command(reworded))
        self.assertIn("first\n    second (no inputs dispatched)\n", self.stdout.getvalue())

        def failed(command, log_path, timeout, quiet=False):
            if command[0] == "dune":
                return 0
            raise RuntimeError("first\nsecond")
        with tempfile.TemporaryDirectory(dir=self.root) as output:
            self.output = Path(output)
            self.failure(failed)
        self.assertIn("ERROR    fixture/bennet: first\n    second\n", self.stdout.getvalue())

    def test_missing_report_never_satisfies_blocked_expectation(self):
        self.expect(BLOCKER)
        with self.assertRaisesRegex(RuntimeError, "Cannot read JSON artifact"):
            self.run_campaigns(self.fake_command(status=2))
        self.assertEqual(self.summary()[0]["actual"], "infrastructure-error")
        self.assertEqual(len(self.commands), 2)

    def test_native_timing_provenance_is_required_for_completed_campaigns(self):
        mutations = [
            ("no provenance", lambda report: report.pop("provenance")),
            ("no configuration", lambda report: report["provenance"].pop("configuration")),
        ]
        for field, value in (("engine", "darcy"), ("duration_seconds", 1),
                             ("function_duration_seconds", 2), ("seed", 1),
                             ("mode", "build-only"), ("check_heap_ownership", False)):
            mutations.append(("wrong " + field,
                              lambda report, field=field, value=value:
                              report["provenance"]["configuration"].update({field: value})))
            mutations.append(("missing " + field,
                              lambda report, field=field:
                              report["provenance"]["configuration"].pop(field)))
        self.assert_rejects(successful_report, mutations)

    def test_compiler_error_is_infrastructure_even_with_report(self):
        self.expect(BLOCKER)
        def failed(engine):
            report = blocked_report(engine)
            report.update(stage="compile-target")
            report["error"].update(kind="build.cc", blame="environment", message="clang failed")
            return report
        with self.assertRaisesRegex(RuntimeError, "infrastructure"):
            self.run_campaigns(self.fake_command(failed))
        self.assertEqual(len(self.commands), 2)

    def test_blocker_signature_of_the_wrong_type_is_infrastructure(self):
        self.assert_rejects(blocked_report, [
            ("stage", lambda report: report.update(stage=["generate"])),
            ("kind", lambda report: report["error"].update(kind=["driver.unrunnable"])),
            ("blame", lambda report: report["error"].update(blame={"spec": True})),
        ])
        def malformed(engine):
            report = blocked_report(engine)
            report["error"]["kind"] = ["driver.unrunnable"]
            return report
        error = self.failure(self.fake_command(malformed))
        self.assertEqual([case.label for case in error.cases], ["fixture/bennet"])
        self.assertIn("rerun:", str(error))

    def test_signal_and_unexpected_exit_are_infrastructure(self):
        for status in (-15, 3):
            with self.subTest(status=status):
                with tempfile.TemporaryDirectory(dir=self.root) as output:
                    self.output = Path(output)
                    with self.assertRaisesRegex(RuntimeError, "unexpected campaign"):
                        self.run_campaigns(self.fake_command(status=status))

    def test_interruption_remains_interruption(self):
        with self.assertRaises(KeyboardInterrupt):
            self.run_campaigns(self.fake_command(status=130))
        self.assertEqual(self.summary()[0]["error"], "interrupted")
        self.assertIn("fixture/bennet: interrupted", self.stdout.getvalue())

    def fail_summary_writes(self, failing):
        """Make the numbered summary writes fail; the first precedes the build."""
        write, count = campaigns._write_summary, 0
        def flaky(*args, **kwargs):
            nonlocal count
            count += 1
            if count in failing:
                raise OSError(28, "No space left on device")
            write(*args, **kwargs)
        self.enterContext(mock.patch.object(campaigns, "_write_summary", side_effect=flaky))

    def test_summary_write_failure_does_not_hide_a_campaign_error(self):
        self.fail_summary_writes({2})
        error = self.failure(self.fake_command(
            lambda engine: {**successful_report(engine), "dispatched": 0}))
        self.assertIn("fixture/bennet: campaign dispatched zero inputs", str(error))
        self.assertIn("Could not write the campaign summary: [Errno 28]", self.stdout.getvalue())

    def test_summary_write_failure_does_not_hide_baseline_changes(self):
        self.expect({"outcome": "finding"}, intent="finding")
        self.fail_summary_writes({2, 3})
        error = self.failure(self.fake_command(successful_report))
        self.assertEqual([case.label for case in error.cases], ["fixture/bennet", "fixture/darcy"])

    def test_summary_write_failure_does_not_hide_an_interruption(self):
        self.fail_summary_writes({2})
        with self.assertRaises(KeyboardInterrupt):
            self.run_campaigns(self.fake_command(status=130))

    def test_unwritten_final_summary_fails_an_otherwise_passing_run(self):
        self.fail_summary_writes({3})
        with self.assertRaisesRegex(OSError, "No space left"):
            self.run_campaigns(self.fake_command(successful_report))

    def test_later_summary_replaces_one_that_could_not_be_written(self):
        self.fail_summary_writes({2})
        self.run_campaigns(self.fake_command(successful_report))
        self.assertEqual([row["actual"] for row in self.summary()], ["pass", "pass"])

    def test_unwritable_summary_stops_the_run_before_the_build(self):
        self.fail_summary_writes({1})
        with self.assertRaisesRegex(OSError, "No space left"):
            self.run_campaigns(self.fake_command(successful_report))
        self.assertEqual(self.commands, [])

    def test_build_failure_aborts_before_campaigns(self):
        def failed(command, log_path, timeout):
            self.commands.append(command)
            return 2
        with self.assertRaisesRegex(RuntimeError, "CN campaign build"):
            self.run_campaigns(failed)
        self.assertEqual(len(self.commands), 1)

    def test_report_contract_rejects_inconclusive_and_mismatched_runs(self):
        mutations = [
            ("wrong function", lambda report: report.update(function="other")),
            ("wrong engine", lambda report: report.update(engine="darcy")),
            ("unknown schema", lambda report: report.update(schema_version=2)),
            ("bool schema", lambda report: report.update(schema_version=True)),
            ("wrong seed", lambda report: report.update(seed=1)),
            ("wrong budget", lambda report: report.update(budget="unbounded")),
            ("wrong duration", lambda report: report.update(duration=10)),
            ("disabled ownership", lambda report: report.update(effective_check_heap_ownership=False)),
            ("zero inputs", lambda report: report.update(dispatched=0)),
            ("bool inputs", lambda report: report.update(dispatched=True)),
            ("inconsistent tally", lambda report: report.update(selected=1)),
            ("missing oracle", lambda report: report.update(oracle=None)),
            ("no pre pass", lambda report: report["oracle"].update(pre_passed=0)),
            ("unsupported pre", lambda report: report["oracle"].update(pre_unsupported=1)),
            ("unsupported post", lambda report: report["oracle"].update(post_unsupported=1)),
            ("internal oracle error", lambda report: report["oracle"].update(pre_internal_error=1)),
            ("oracle tally", lambda report: report["oracle"].update(pre_failed=100)),
            ("bad crash count", lambda report: report.update(crashes=1)),
            ("no findings", lambda report: report.update(findings=None)),
            ("wrong exit", lambda report: report.update(exit=1)),
            ("wrong stage", lambda report: report.update(stage="generate")),
            ("error object", lambda report: report.update(error={})),
        ]
        self.assert_rejects(successful_report, mutations)

    def test_json_duplicate_fields_and_nonstandard_numbers_are_rejected(self):
        for contents in ('{"schema_version":1,"schema_version":1}', '{"number":NaN}'):
            self.manifest.write_text(contents)
            with self.assertRaisesRegex(RuntimeError, "Cannot read JSON artifact"):
                campaigns.read_json(self.manifest)

    def test_inventory_and_manifest_validation(self):
        original = copy.deepcopy(self.contents)
        mutations = [
            ("version", lambda contents: contents.update(version=2)),
            ("duration", lambda contents: contents.update(duration_seconds=0)),
            ("seed", lambda contents: contents.update(seed=True)),
            ("empty", lambda contents: contents.update(cases=[])),
            ("duplicate id", lambda contents: contents["cases"].append(copy.deepcopy(contents["cases"][0]))),
            ("duplicate selection", lambda contents: contents["cases"].append(dict(contents["cases"][0], id="other"))),
            ("path escape", lambda contents: contents["cases"][0].update(source="../elsewhere.c")),
            ("missing file", lambda contents: contents["cases"][0].update(source="fixtures/campaigns/missing.c")),
            ("missing engine", lambda contents: contents["cases"][0]["expected"].pop("darcy")),
            ("bad intent", lambda contents: contents["cases"][0].update(intent="skip")),
            ("zero case duration", lambda contents: contents["cases"][0].update(duration_seconds=0)),
            ("zero size", lambda contents: contents["cases"][0].update(max_generator_size=0)),
            ("unknown outcome", lambda contents: contents["cases"][0]["expected"]["bennet"].update(outcome="skip")),
            ("no differing reason", lambda contents: contents["cases"][0]["expected"]["bennet"].update(outcome="finding")),
            ("inconclusive needs reason", lambda contents: contents["cases"][0]["expected"]["bennet"].update(outcome="inconclusive")),
            ("inconclusive rejects fingerprints", lambda contents: contents["cases"][0]["expected"].update(bennet={
                **INCONCLUSIVE, "rejections": {"solver-unknown": 1},
            })),
            ("arbitrary blocker", lambda contents: contents["cases"][0]["expected"].update(bennet={
                "outcome": "blocked", "stage": "compile-target", "kind": "build.cc", "blame": "environment",
                "message": "compiler failed", "reason": "not supported",
            })),
        ]
        for name, mutate in mutations:
            with self.subTest(name=name):
                self.contents = copy.deepcopy(original)
                mutate(self.contents)
                self.write_manifest()
                with self.assertRaises(RuntimeError):
                    campaigns.load_manifest(self.manifest)
        self.contents = original
        self.write_manifest()
        (self.fixture.parent / "unlisted.pass.c").write_text("int unlisted(void) { return 0; }\n")
        with self.assertRaisesRegex(RuntimeError, "omitted from manifest"):
            campaigns.load_manifest(self.manifest)


if __name__ == "__main__":
    unittest.main()
