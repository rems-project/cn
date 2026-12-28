"""Run migrated fixtures against a reviewed, report-backed outcome baseline."""

import json
import os
from pathlib import Path
import re
import shlex
from typing import NamedTuple


TEST_ROOT = Path(__file__).resolve().parent
REPO_ROOT = TEST_ROOT.parents[1]
ENGINES = ("bennet", "darcy")
UINT64_MAX = (1 << 64) - 1
ORACLE_COUNTERS = (
    "parse_rejected", "pre_passed", "pre_failed", "pre_unsupported",
    "pre_internal_error", "post_unsupported",
)
# A compiler/tool failure must never satisfy a known migration blocker.
SPEC_BLOCKERS = {
    ("generate", "driver.unrunnable", "spec"),
    ("convert", "driver.convert", "spec"),
}
# Counters a conversion failure reports as null because no campaign ran.
CONVERSION_NULL_FIELDS = (
    "engine", "seen", "selected", "dispatched", "crashes", "findings",
    "oracle", "inputs", "rejected", "rejections", "functions",
)


class FailedCase(NamedTuple):
    """One campaign to investigate: what went wrong, how to rerun it, and its log."""
    label: str
    source: Path
    detail: str
    rerun: str
    log: Path


def _indented(detail):
    """Indent continuation lines, keeping a multi-line detail under its case."""
    return "\n    ".join(detail.splitlines())


class CampaignFailure(RuntimeError):
    """A failure confined to particular campaigns, listed in its message."""
    def __init__(self, headline, cases):
        self.cases = list(cases)
        blocks = [f"\n  {case.label}: {_indented(case.detail)}\n    rerun: {case.rerun}"
                  for case in self.cases]
        super().__init__("\n".join([headline, *blocks]))


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def _unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"duplicate JSON field: {key}")
        result[key] = value
    return result


def read_json(path):
    def invalid_constant(value):
        raise ValueError(f"invalid JSON constant: {value}")

    try:
        value = json.loads(
            path.read_text(encoding="utf-8"),
            object_pairs_hook=_unique_object,
            parse_constant=invalid_constant,
        )
    except (OSError, UnicodeError, ValueError) as error:
        raise RuntimeError(f"Cannot read JSON artifact {path}: {error}") from error
    require(type(value) is dict, f"Expected a JSON object: {path}")
    return value


def counter(obj, field):
    value = obj.get(field)
    require(
        type(value) is int and 0 <= value <= UINT64_MAX,
        f"{field} must be a nonnegative 64-bit integer",
    )
    return value


def _expect(obj, field, value):
    require(
        field in obj and type(obj[field]) is type(value) and obj[field] == value,
        f"{field}: expected {value!r}, got {obj.get(field)!r}",
    )


def load_manifest(path):
    manifest = read_json(path)
    _expect(manifest, "version", 1)
    duration = counter(manifest, "duration_seconds")
    require(duration > 0, "duration_seconds must be positive")
    counter(manifest, "seed")
    require(type(manifest.get("with_fulminate", False)) is bool,
            "with_fulminate must be a boolean")
    cases = manifest.get("cases")
    require(type(cases) is list and cases, "manifest cases must be a nonempty list")
    fixture_root = (path.parent / "fixtures/campaigns").resolve()
    ids, selections, sources = set(), set(), set()
    for case in cases:
        require(type(case) is dict, "each manifest case must be an object")
        case_id = case.get("id")
        require(
            type(case_id) is str and re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_.-]*", case_id),
            f"invalid campaign case id: {case_id!r}",
        )
        require(case_id not in ids, f"duplicate campaign case id: {case_id}")
        ids.add(case_id)
        name = case.get("function")
        require(
            type(name) is str and re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", name),
            f"{case_id}: invalid function name",
        )
        relative = case.get("source")
        require(type(relative) is str and relative, f"{case_id}: missing fixture source")
        source = (path.parent / relative).resolve()
        require(
            not Path(relative).is_absolute() and fixture_root in source.parents,
            f"{case_id}: fixture path escapes fixtures/campaigns",
        )
        require(source.is_file() and source.suffix == ".c", f"{case_id}: missing C fixture: {source}")
        selection = (source, name)
        require(selection not in selections, f"duplicate fixture/function selection: {relative}:{name}")
        selections.add(selection)
        sources.add(source)
        require(type(case.get("with_fulminate", False)) is bool,
                f"{case_id}: with_fulminate must be a boolean")
        for field in ("max_generator_size", "duration_seconds"):
            if field in case:
                require(type(case[field]) is int and 0 < case[field] <= UINT64_MAX,
                        f"{case_id}: {field} must be a positive integer")
        intent = case.get("intent")
        require(intent in ("pass", "finding"), f"{case_id}: invalid fixture intent")
        expected = case.get("expected")
        require(
            type(expected) is dict and set(expected) == set(ENGINES),
            f"{case_id}: expected outcomes must name both engines",
        )
        for engine, outcome in expected.items():
            require(type(outcome) is dict, f"{case_id}/{engine}: expected outcome must be an object")
            kind = outcome.get("outcome")
            require(kind in ("pass", "finding", "blocked", "inconclusive", "unsupported"),
                    f"{case_id}/{engine}: invalid expected outcome")
            allowed = {"outcome", "reason"}
            if kind == "blocked":
                allowed |= {"stage", "kind", "blame", "message"}
                signature = tuple(outcome.get(key) for key in ("stage", "kind", "blame"))
                require(all(type(value) is str for value in signature) and signature in SPEC_BLOCKERS,
                        f"{case_id}/{engine}: unsupported blocker signature")
                require(
                    type(outcome.get("message")) is str and outcome["message"],
                    f"{case_id}/{engine}: blocker message must be explicit",
                )
            require(not (set(outcome) - allowed), f"{case_id}/{engine}: unknown expectation fields")
            if kind != intent or "reason" in outcome:
                require(
                    type(outcome.get("reason")) is str and outcome["reason"].strip(),
                    f"{case_id}/{engine}: a differing expectation needs a reason",
                )
    inventory = {source.resolve() for source in fixture_root.rglob("*.c")}
    omitted = sorted(str(source) for source in inventory - sources)
    require(not omitted, "active fixtures omitted from manifest: " + ", ".join(omitted))
    return manifest


def _oracle_counts(report):
    oracle = report.get("oracle")
    require(type(oracle) is dict, "campaign report has no oracle counters")
    return {key: counter(oracle, key) for key in ORACLE_COUNTERS}


def validate_oracle(report, *, dispatched, selected):
    counts = _oracle_counts(report)
    require(not any(counts[key] for key in ("pre_unsupported", "pre_internal_error", "post_unsupported")),
            "campaign oracle is unsupported or has internal errors")
    require(dispatched <= counts["pre_passed"], "dispatch exceeds successful preconditions")
    require(sum(counts[key] for key in ("parse_rejected", "pre_passed", "pre_failed")) <= selected,
            "oracle counters exceed selected inputs")


def _blocked(report):
    _expect(report, "status", "error")
    error = report.get("error")
    require(type(error) is dict, "failed campaign report has no error object")
    signature = (report.get("stage"), error.get("kind"), error.get("blame"))
    require(all(type(value) is str for value in signature) and signature in SPEC_BLOCKERS,
            f"infrastructure or unrecognized campaign error: {signature!r}")
    require(type(error.get("message")) is str and error["message"], "campaign error has no message")
    return {
        "outcome": "blocked", "stage": signature[0], "kind": signature[1],
        "blame": signature[2], "message": error["message"],
    }


def classify_report(report, status, *, fn, engine, duration, seed, max_generator_size=None):
    """Classify executed campaigns and narrowly validated migration failures.

    A case's generator size must be the one Austen reports having applied.
    Without one, Austen reports its own default, which is not pinned here.
    """
    require(type(report) is dict, "campaign report must be an object")
    require(type(status) is int and status in (0, 1, 2), f"unexpected campaign exit status {status}")
    for field, value in (
        ("schema_version", 1), ("function", fn),
        ("budget", "function-seconds"), ("seed", seed),
        ("check_heap_ownership", True), ("effective_check_heap_ownership", True),
    ):
        _expect(report, field, value)
    _expect(report, "duration", duration)
    provenance = report.get("provenance")
    require(type(provenance) is dict, "campaign report has no provenance object")
    configuration = provenance.get("configuration")
    require(type(configuration) is dict, "campaign report has no configuration object")
    for field, value in (("engine", engine), ("duration_seconds", None),
                         ("function_duration_seconds", duration), ("seed", seed),
                         ("mode", "campaign"), ("check_heap_ownership", True)):
        _expect(configuration, field, value)
    if max_generator_size is not None:
        _expect(configuration, "max_generator_size", max_generator_size)
    if report.get("stage") == "convert":
        require(status == 2, "conversion blocker must exit with status 2")
        _expect(report, "exit", 2)
        blocked = _blocked(report)
        for field in CONVERSION_NULL_FIELDS:
            _expect(report, field, None)
        return blocked
    _expect(report, "engine", engine)
    seen, selected, dispatched = (counter(report, key) for key in ("seen", "selected", "dispatched"))
    require(dispatched <= selected <= seen, "inconsistent campaign dispatch counters")
    findings = report.get("findings")
    require(type(findings) is dict, "campaign report has no findings object")
    _expect(findings, "unit", "crashing-executions")
    confirmed, post_failed = counter(findings, "confirmed"), counter(findings, "post_failed")
    require("capped" in findings and (findings["capped"] is None or type(findings["capped"]) is bool),
            "findings.capped must be a boolean or null")
    require(counter(report, "crashes") == confirmed, "crashes and confirmed findings disagree")
    require(post_failed <= confirmed <= dispatched, "inconsistent campaign findings counters")
    if status == 2 and report.get("exit") == 0:
        _expect(report, "status", "ok")
        _expect(report, "stage", "complete")
        _expect(report, "error", None)
        require(dispatched == confirmed == post_failed == 0,
                "incomplete campaign has nonzero execution counters")
        rejections = report.get("rejections")
        require(type(rejections) is dict, "incomplete campaign has no rejection counters")
        for key in rejections:
            require(type(key) is str and key, "invalid campaign rejection name")
            counter(rejections, key)
        if report.get("oracle") is not None:
            counts = _oracle_counts(report)
            require(set(report["oracle"]) == set(ORACLE_COUNTERS),
                    "unsupported campaign has invalid oracle counters")
            require(counts["pre_unsupported"] > 0 and counts["pre_unsupported"] == selected,
                    "unsupported preconditions must account for every selected input")
            require(not any(value for key, value in counts.items() if key != "pre_unsupported"),
                    "unsupported campaign has mixed oracle results or internal errors")
            return {"outcome": "unsupported"}
        _expect(report, "oracle", None)
        require(seen == selected == 0, "inconclusive campaign has nonzero input counters")
        return {"outcome": "inconclusive"}
    _expect(report, "exit", status)
    if status == 2:
        blocked = _blocked(report)
        require(confirmed == 0, "unrunnable generator report has confirmed findings")
        if dispatched:
            validate_oracle(report, dispatched=dispatched, selected=selected)
        else:
            _expect(report, "oracle", None)
        return blocked
    _expect(report, "status", "ok")
    _expect(report, "stage", "complete")
    require("error" in report and report["error"] is None, "completed campaign has an error")
    require(dispatched > 0, "campaign dispatched zero inputs")
    validate_oracle(report, dispatched=dispatched, selected=selected)
    require(status == (1 if confirmed else 0), "process exit does not match confirmed findings")
    return {"outcome": "finding" if confirmed else "pass"}


def _describe(outcome):
    """Name an outcome; blockers also differ in their stage, error and message."""
    if outcome["outcome"] != "blocked":
        return outcome["outcome"]
    return "blocked at {stage} ({kind}, blames {blame}): {message}".format(**outcome)


def _plural(count, singular):
    return f"{count} {singular}" if count == 1 else f"{count} {singular}s"


def _counts(report):
    dispatched = report["dispatched"]
    if not dispatched:
        return "no inputs dispatched"
    confirmed = report["findings"]["confirmed"]
    return f"{_plural(dispatched, 'input')} dispatched, {_plural(confirmed, 'finding')}"


def _write_summary(root, rows, failed, *, seed, total):
    """Write every row as JSON, and as Markdown led by the cases to look at."""
    (root / "summary.json").write_text(json.dumps(rows, indent=2) + "\n", encoding="utf-8")
    completed = sum("error" not in row for row in rows)
    lines = [f"Campaign seed: {seed}", ""]
    if completed < total:
        lines += [f"Only {completed} of {total} campaigns completed.", ""]
    elif not failed:
        lines += [f"All {total} campaigns match the baseline.", ""]
    if failed:
        lines += [f"**{len(failed)} of {total} campaigns failed or changed:**", ""]
        for case in failed:
            lines += [f"- {case.label}: {case.detail}".replace("\n", " "),
                      "  ```sh", f"  {case.rerun}", "  ```"]
        lines.append("")
    lines += [f"<details><summary>Outcomes of {len(rows)} campaigns</summary>", "",
              "| Case | Engine | Intent | Expected | Actual | Changed | Rejections |",
              "|---|---|---|---|---|---|---|"]
    for row in rows:
        lines.append("| " + " | ".join(str(row[key]).replace("|", "\\|").replace("\n", " ")
                                      for key in ("id", "engine", "intent", "expected", "actual", "changed", "rejections")) + " |")
    lines += ["", "</details>"]
    (root / "summary.md").write_text("\n".join(lines) + "\n", encoding="utf-8")


def check_campaigns(output_root, timeout, run_command, *, manifest_path=None, engine=None, seed=None):
    """Run each selected function/engine once and fail on any baseline change.

    `seed` replaces the manifest's seed. The expected outcomes stay the same:
    a finding that only one seed reaches is not reliably found.
    """
    manifest_path = Path(manifest_path) if manifest_path is not None else TEST_ROOT / "campaigns.json"
    manifest = load_manifest(manifest_path)
    require(engine is None or engine in ENGINES, f"unknown campaign engine: {engine}")
    seed = manifest["seed"] if seed is None else counter({"seed": seed}, "seed")
    root = output_root / "campaigns"
    root.mkdir()
    engines = (engine,) if engine else ENGINES
    rows, failed = [], []
    total = len(manifest["cases"]) * len(engines)

    summary_error = None

    def write_summary():
        _write_summary(root, rows, failed, seed=seed, total=total)

    def update_summary():
        """Rewrite the summary without replacing a campaign's own exception."""
        nonlocal summary_error
        try:
            write_summary()
            summary_error = None
        except OSError as error:
            summary_error = error
            print(f"Could not write the campaign summary: {error}", flush=True)

    print(f"Campaign seed: {seed}", flush=True)
    write_summary()
    status = run_command(["dune", "build", "bin/main.exe", "--profile=dev"], root / "build.log", timeout)
    require(status == 0, f"CN campaign build exited with status {status}")
    build_directory = Path(os.environ.get("DUNE_BUILD_DIR", "_build"))
    executable = (REPO_ROOT / build_directory / "default/bin/main.exe").resolve()
    for case in manifest["cases"]:
        # A case may override the manifest's window and use of Fulminate.
        duration = case.get("duration_seconds", manifest["duration_seconds"])
        with_fulminate = case.get("with_fulminate", manifest.get("with_fulminate", False))
        for selected_engine in engines:
            expected = case["expected"][selected_engine]
            output = root / case["id"] / selected_engine
            output.mkdir(parents=True)
            row = {
                "id": case["id"], "engine": selected_engine, "intent": case["intent"],
                "expected": expected["outcome"], "actual": "infrastructure-error", "changed": True,
                "rejections": None,
            }
            rows.append(row)
            size = case.get("max_generator_size")
            label = f"{case['id']}/{selected_engine}"
            source = (manifest_path.parent / case["source"]).resolve()
            relative_source = os.path.relpath(source, REPO_ROOT)
            log = output / "campaign.log"
            arguments = [
                "test", selected_engine,
                "--only=" + case["function"], "--until-timeout=" + str(duration),
                "--seed=" + str(seed),
                *(["--with-fulminate"] if with_fulminate else []),
                *([] if size is None else ["--max-generator-size=" + str(size)]),
            ]
            rerun = shlex.join(
                ["dune", "exec", "--profile=dev", "cn", "--", *arguments, relative_source])

            def fail(detail):
                failed.append(FailedCase(label, Path(relative_source), detail, rerun, log))

            try:
                status = run_command(
                    [str(executable), *arguments, "--print-steps", "--output-dir", str(output), str(source)],
                    log, timeout, quiet=True)
                if status == 130:
                    raise KeyboardInterrupt
                require(status in (0, 1, 2), f"unexpected campaign process exit: {status}")
                report = read_json(output / "report.json")
                actual = classify_report(report, status, fn=case["function"], engine=selected_engine,
                                         duration=duration, seed=seed,
                                         max_generator_size=size)
                row["actual"] = actual["outcome"]
                row["observed"] = actual
                row["dispatched"] = report["dispatched"]
                row["confirmed"] = report["findings"]["confirmed"] if report["findings"] else None
                row["rejections"] = report.get("rejections")
                fingerprint = {key: value for key, value in expected.items() if key != "reason"}
                row["changed"] = actual != fingerprint
                if row["changed"]:
                    detail = (f"expected {_describe(expected)}, got {_describe(actual)} "
                              f"({_counts(report)})")
                    fail(detail)
                    print(f"CHANGED  {label}: {_indented(detail)}", flush=True)
                else:
                    print(f"ok       {label}: {actual['outcome']} ({_counts(report)})", flush=True)
            except KeyboardInterrupt:
                row["error"] = "interrupted"
                print(f"{label}: interrupted", flush=True)
                raise
            except (OSError, RuntimeError) as error:
                row["error"] = str(error)
                fail(str(error))
                print(f"ERROR    {label}: {_indented(str(error))}", flush=True)
                raise CampaignFailure(
                    f"Campaigns stopped by an error at {label}, "
                    f"{len(rows)} of {total} (seed {seed}):", failed) from error
            except Exception as error:
                # A runner bug keeps its traceback, but the campaign did not complete.
                row["error"] = f"{type(error).__name__}: {error}"
                raise
            finally:
                update_summary()
    if failed:
        raise CampaignFailure(
            f"Campaign outcome baseline changed for {len(failed)} of {total} campaigns "
            f"(seed {seed}):", failed)
    # Each write covers every campaign so far, so only the last one has to succeed.
    if summary_error is not None:
        raise summary_error
