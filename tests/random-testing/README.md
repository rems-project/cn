# Random-testing regressions

From an active OPAM environment with CN's test dependencies installed, run:

```sh
python3 tests/random-testing/run.py
```

The runner uses only the Python standard library. It locates the repository from
its own path, so it can also be invoked by absolute path from another directory.
It builds and tests the current checkout through Dune; CN need not be installed.

The default run checks:

- Generic IndexTerms regressions in `../ounit/`.
- Specification export with Austen removed from `PATH`.
- The Bennet/Darcy adapter using a controlled fake Austen executable.
  This covers failure and interruption statuses, signals, process startup errors,
  frontend failures, empty selections, and early rejection of campaign options
  combined with `--no-run`. Campaign checks cover bounded engine arguments,
  heap ownership, confirmed findings, report schema and oracle validation, stale
  reports, and one native campaign that tests selected functions in source order.
- Real Bennet and Darcy harness builds using `--no-run`, with macro/include
  forwarding and source/output paths containing spaces. These check the exported
  specification, prepared harness engine and schema version, executable, compiled
  coverage instrumentation, ready evaluation harness, and the build-success
  message for the selected function. They execute no testing campaigns.
- Real Bennet and Darcy campaigns for migrated fixtures, compared with the
  reviewed expectations in `campaigns.json`. Each selected function gets one
  second (or the case's own `duration_seconds`) with seed 0 by default,
  ownership checking enabled, and a fresh report.

To run just the OUnit suites without real Austen or its build dependencies:

```sh
python3 tests/random-testing/run.py --unit-only
```

`--builds-only` runs just the real harness builds. `--campaigns-only` runs the
fixture outcome baseline. `--austen-only` runs both.

`--seed N` or `--seed random` replaces the manifest's seed for the campaigns;
`random` draws a fresh seed and prints it (also at the top of `summary.md`).
The expected outcomes do not change with the seed. The Austen CI job runs
`--austen-only --seed random` and uploads no artifacts, so a bug that only some
seeds reach, or a pass that only some seeds produce, fails there. Reproduce
such a failure with the `rerun:` command printed at the end of the log, then
widen the case's window, set its generator size, or record the difference in the
manifest.

The runner's own failure-handling tests require only Python, using real child
processes for timeout and interruption checks:

```sh
python3 -m unittest discover -s tests/random-testing -p 'test_*.py' -v
```

## Dependencies

Both modes require Python 3, Dune, CN's OPAM dependencies installed with
`--with-test`, and a working C preprocessor. Activate the intended OPAM switch
before invoking the runner, for example with `eval $(opam env)`.

The full run additionally requires Austen with both `bennet,darcy` features, its
installed runtime, Clang available as `clang`, native build tools, and Z3's native
library available to Austen. The runner also prints versions of Rust, Clang, Z3,
and Austen, so `rustc` and `z3` must be on `PATH`.

The Random Testing workflow separates Austen-independent unit checks from real
harness builds and campaigns on OCaml 4.14.1. Unit checks require none of the
Rust/Austen installation steps. Real checks require Austen at revision
`e9a9821eb877ebbdca5716d84063ab3d7d6c7e67`, which has native per-function timing
and multi-function selection; the published Austen 0.0.1 package predates this
support. Install that revision and its runtime with:

```sh
cargo install austen --git https://github.com/ZippeyKeys12/austen \
  --rev e9a9821eb877ebbdca5716d84063ab3d7d6c7e67 --locked --features bennet,darcy
```

CI pins the same revision (`AUSTEN_REV` in `random-testing.yml`).
The existing native dependency setup uses Rust 1.99.1, Clang 22, and OPAM Z3 5.1.0.

When installing Austen against OPAM's native Z3, CI supplies
`Z3_NO_PKG_CONFIG=1`, `Z3_LIBRARY_PATH_OVERRIDE=$(opam var lib)/stublibs`, and
`Z3_SYS_Z3_VERSION=5.1.0`, and adds that library directory to `LD_LIBRARY_PATH`.
The runner uses the supplied environment and installs nothing.

## Layout and diagnostics

`ounit/` contains the export and fake-Austen suites; `fixtures/` holds their shared
fixtures, the real-Austen scalar build fixture, and migrated campaign fixtures.
`fixtures/pending/` holds migrated specifications that still cannot produce a
complete export. That directory is excluded from native campaigns.
Generic OUnit tests stay in
`../ounit/` and are included by the centralized runner.

Within CN's `--output-dir`, the complete exported module is `spec.json`.
CN invokes Austen once with the selected roots in module order. Austen shares one
harness and generator, giving each function a fresh testing window through
`--function-duration`; CN's `--until-timeout` sets that per-function budget and
defaults to ten seconds. Build and post-run analysis take additional time.
Artifacts are shared at `work/`, `report.json`, and `findings/`. Build-only runs
use the same work directory and execute no inputs.

Confirmed findings allow testing to continue with later functions. A fatal
preparation, generation, or execution error stops the native campaign; CN returns
2 for errors or invalid/inconclusive reports, 1 for report-backed confirmed
findings, and 0 for completed testing without findings. Every selected function
must dispatch inputs before a successful campaign can count as testing.
Interruption stops the campaign and returns 130.

Native reports use `budget: "function-seconds"`; their `duration` is the nominal
sum of selected function budgets. The requested per-function budget is recorded
at `provenance.configuration.function_duration_seconds`, while
`duration_seconds` is null. A conversion failure has a null top-level `duration`
because no native campaign was staged.

Command output is saved in a fresh temporary directory. Builds and OUnit also
stream to the terminal; each campaign prints one line, marked `ok`, `CHANGED`, or
`ERROR`, and keeps its output in `campaign.log`. `ERROR` means that the campaign
gave no usable outcome, for example after a timeout or an invalid report, and it
stops the remaining campaigns. Each external command has a 600-second timeout,
configurable with `--timeout SECONDS`. Timed-out or interrupted commands have
their child processes terminated as well, including Austen's separate process
group. CN receives an interrupt first so it can forward it and reap Austen before
forced cleanup.

Successful runs remove their temporary directory by default. Use `--output-dir`
to keep artifacts from every run, including successful ones:

```sh
python3 tests/random-testing/run.py --output-dir /tmp/cn-test-results
```

Each invocation creates a fresh `run-*` subdirectory beneath that path, so old
artifacts cannot satisfy a new run's checks. When campaigns fail, the runner
prints only their logs. It ends with each one's expected and actual outcome, how
many inputs it dispatched, and a command that reruns it with the same seed. For
any other failure it prints the logs, generated build scripts, and
prepared-harness metadata. The retained output directory is reported in both
cases and after an interruption. Failed commands, missing tools, and
failed assertions all make the runner exit unsuccessfully. Keyboard interruption
returns exit status 130.

CI runs the runner's own regressions before dependency installation, bounds job
execution, and uploads the unit job's logs and OUnit results for seven days. The
Austen job uploads nothing. Each failed or changed campaign becomes an error
annotation on the run, its log is folded in the job log, and the job summary
lists it with its rerun command above the collapsed table of every outcome.
GitHub shows at most ten error annotations per step, so when more campaigns fail,
the tenth annotation gives the number left out and points to the job summary.
The workflow also supports manual dispatch; a failed real-Austen setup does not
prevent the independent unit jobs from finishing.

## Campaign outcome baseline

`campaigns.json` lists each fixture/function pair with an intended result and
explicit current expectations for Bennet and Darcy. After the initial 11 scalar
fixtures, a further 42 legacy fixtures have been migrated: 41 join the active
campaign fixtures, while MKM remains pending export support. The active corpus
now includes heap ownership, arrays, globals, records, recursive lists and trees,
queues, and the runway state machine. Migration does not imply that either
backend can execute every specification.

The reviewed manifest covers 114 functions in 56 C fixtures: 228 engine/function
expectations comprising 207 passes, 18 confirmed findings, and 3 inconclusive
cases. No case is currently blocked.

Specifications use mathematical integers while preserving finite C domains,
overflow exclusions, and the original algorithms and C types. Where old casts
wrapped, explicit modulo arithmetic retains their behavior: signed lengths cast
to `u64` use modulo `2^64`, and narrowed signed indices reconstruct their signed
value after modulo `2^32`. Recursive arithmetic retains wrapping where reachable;
widening casts are removed only when they preserve the value. Queue specifications
use `rem` for the old signed remainder operation. Their original bounds remain
in place; negative lengths are not silently excluded to make generation easier.

Calls to the retired `cn_malloc`/`cn_free_sized` helpers use standard
`malloc`/`free`. Normal allocation and algorithm behavior is retained, but the
old runtime's ownership bookkeeping and allocation-failure retry handling are
not reproduced. The spec-only static global in `non_access_global.pass.c` has a
Clang-only `used` attribute so the native harness can locate it without adding a
C access to that global.

The exporter gives Austen finite-width C arguments and owned values, then casts
them to mathematical integers for specification expressions. Logical structs
use records, with their C storage layouts retained for native calls and memory.
The width regressions exercise signed boundaries, `UINT64_MAX` with mathematical
addition, canonical Boolean values, scalar ownership, nested structs passed and
returned by value, ownership-only structs with arrays, uninitialized ownership,
and a confirmed postcondition failure.
The original scalar-width blockers were resolved. Equivalent
raw-bitvector equality constraints supplement the original integer equalities
so finite draws can be solved without expensive mixed integer/bitvector search.

`no_args.pass.c:pred_no_args` executes with both engines.
`test_macro.fail.c:always_fail` also executes successfully: its legacy
finding depended on per-access ownership instrumentation, while Austen checks
entry/exit oracles. The manifest retains its intended finding and records this
current difference with a reason; filenames do not determine observed outcomes.
The same distinction matters for `runway.fail.c:tick`, whose original regression
targets an internal callee's precondition. Entry/exit testing does not establish
that every internal call or annotated statement satisfies its specification.

The array functions in `export_widths.pass.c` (`aggregate_echo`,
`owned_aggregate`, `fixed_array`, `quantified_array`, and `empty_array`) have
explicit campaign expectations alongside their structural export coverage.
Standalone owned fixed arrays now use their C shape during generation;
`fixed_array` passes with both engines without changing its specification.
The historical integer-map conversion blockers (`UnsupportedIndexType { bt:
Integer }`) are resolved in updated Austen: the affected Bennet cases in
`export_widths.pass.c`, `ini_queue.pass.c`, `memcpy.pass.c`, and `range.pass.c`
now pass, and `ini_queue.fail.c:put` and `range.fail.c:range` produce findings.
Darcy also dispatches inputs for most formerly inconclusive cases, including the
dynamic quantified array. Three cases remain inconclusive: Darcy on
`ini_queue.pass.c:get` and `put`, and Bennet on `learn_multiple.special.c:p`.
A case may set `max_generator_size`, which the runner passes as
`--max-generator-size`; Austen's default is 100. The BST cases need small trees,
because one ownership repair on a large tree can use Darcy's whole two-second
solver timeout. The `bst.pass.c` cases use 16: at 32, `deleteKey`, `findParent`
and `map_insert` dispatched nothing in one second under one seed in twelve.
`map_insert` also gets ten seconds, having dispatched as few as four inputs in
one second at 16. `bst.flaky.c:map_insert` uses 12: at 32, Darcy missed its bug
in ten seconds under two seeds in twelve.
`range.fail.c:range` sets it to 16. Its bug needs `len >= 10` with every
`A[i] == i`, and Bennet draws each element from a range that grows with the size,
so most sizes up to 100 only waste the window: 4 of 24 seeds found nothing in ten
seconds. At 16 every seed did, averaging 50 findings each.
A case may set `duration_seconds` to replace the one-second window. Twelve do,
at ten seconds or more, because one second left no margin on a slower machine or
under another seed: Darcy dispatched only one to four inputs for the
`slf_sized_stack.pass.c` functions, `array_shift.pass.c:f`,
`avl.pass.c:get_height` and `avl_bounded.pass.c:avl_id`, and the bugs in
`sorted_list.insert.flaky.c`, `sorted_list_alt.insert.flaky.c`, `bst.flaky.c`
and `range.fail.c` were reached by at most one input, or by none on other
seeds. At ten seconds both engines find the `bst.flaky.c` bug.
The `slf_sized_stack.pass.c` functions get twenty seconds, and `pop` and `top`
thirty: a generator size does not help there, and about four solver timeouts took
most of a ten-second window, leaving one to eight inputs.
`range.fail.c:range` still passes under Darcy: its postcondition fails only
when `len >= 10`, and Darcy's inputs in ten seconds do not reach that length
under any seed tried. The manifest records that difference with a reason. Reproductions and
upstream work are recorded in
[the Austen handoff](../../docs/austen-integer-export-followups.md).

`sorted_list_alt2.pass.c` retains its option-based ordering specification,
including `default<integer>`. Updated Austen supports mathematical-integer
defaults through generation, replay, and oracle evaluation; both `insert` and
`sum` now require passes with both engines.

`avl_bounded.pass.c:avl_id` requires a pass with both engines. Darcy derives
exact results of logical functions over fixed constructor shapes before solving,
so impossible AVL shapes are rejected before expensive solver search. Its
mathematical integer specifications, signed height wrapping, and recursive key
bounds remain unchanged.

`mps_1.pass.c:Coincidence_2_4` requires a pass with both engines. Darcy
translates mathematical-integer array offsets using the same wrapping pointer
arithmetic as concrete execution. The four byte-ownership requests and voting
specification remain unchanged.

Only a completed report with dispatched inputs and supported oracle results can
count as a pass or finding. The baseline distinguishes the other supported
outcomes explicitly:

- `blocked`: a report-backed specification conversion or generation error with
  an exact stage, error kind, blame, and message. Conversion reports must identify
  the requested configuration. A generator may fail after dispatching some
  inputs; its counters and supported oracle results must remain consistent, and
  it must have no confirmed findings. Partial execution does not turn it into a
  pass.
- `inconclusive`: Austen reports a completed campaign with exit 0, but CN exits
  2 because no inputs were seen, selected, or dispatched. Execution and finding
  counters must be zero; rejection counters are retained for diagnosis.
- `unsupported`: a completed Austen report exits 0 while CN exits 2, every
  selected input has an unsupported precondition result, and no inputs are
  dispatched. All other oracle and finding counters must be zero. This narrow
  case records an unsupported oracle without treating it as successful testing.

These expectations track known limitations without counting them as passes or
findings. Missing or malformed reports, compiler/tool failures, timeouts,
signals, inconsistent counters, internal oracle errors, and other unsupported
oracle combinations remain errors; they cannot satisfy one of these
expectations. Active fixture files omitted from the manifest are rejected.

Every expectation change fails the run, including an unexpected improvement or
a different error replacing a known blocker. To investigate locally:

```sh
python3 tests/random-testing/run.py --campaigns-only --output-dir /tmp/cn-campaign-results
```

Inspect `run-*/campaigns/summary.md`, `summary.json`, and the per-case reports and
logs. Confirm the new behavior, then edit the relevant engine expectation in
`campaigns.json` for review. Differences from the fixture's intent need a reason.
The runner never rewrites its baseline automatically. CI publishes the seed and
outcome table even when the baseline comparison fails.

## Pending export

`fixtures/pending/mkm.pass.c` has migrated integer specifications, preserved
unsigned offset and signed-narrowing behavior, and Cerberus-compatible POSIX
type includes. Its predicates read values obtained from uninitialized ownership,
which the exporter cannot yet represent. Reproduce from the repository root:

```sh
dune build cn.install --profile=dev
case_dir=$(mktemp -d /tmp/cn-mkm-export.XXXXXX)
_build/default/bin/main.exe test export \
  tests/random-testing/fixtures/pending/mkm.pass.c -o "$case_dir/spec.json"
```

The current diagnostic is `AustenTest cannot represent a specification reading
an uninitialized Owned value`. The whole module is refused, so
the command exits 1 and writes no `spec.json`.
MKM stays outside `campaigns.json` until it produces a complete specification.

`fixtures/legacy/` keeps the four fixtures that could not be adapted. The old
per-fixture runner that used them (`legacy/run-cn-test-gen.py`) was removed; it
needed the retired engines, options, and runtime. Each fixture now has a golden
test recording how it breaks: `cn test export` must reject it at the CN frontend
with exit status 1, the exact diagnostic in `ounit/legacy_golden/NAME.golden`, and
no JSON. The rules are in `ounit/dune` and run with the unit tier. A changed
diagnostic fails the run; after reviewing it, accept it with `dune promote`.
A fixture that starts exporting cleanly fails too, and should be migrated to
`fixtures/campaigns/` with a `campaigns.json` entry.

| Fixture | Current failure | Reason retained |
| --- | --- | --- |
| `cast_equality.pass.c` | `Unsupported cast from integer to u64` | The unsupported cast is the regression's purpose; an integer-only rewrite would erase it. |
| `learn_cast.special.c` | `x` has type `integer`, expected `i32` | Tests learning across mixed-width casts; an integer-only rewrite would remove the behavior under test. |
| `array2d.buggy.c` | `Mismatched types`: expected `integer`, found `u32` in `each(u32 j; ...)` | Preserves the known-bug exclusion. |
| `bitwise_mask.pass.c` | `-256i32` has type `i32`, expected `integer` | Targets the retired Lucas/tristate abstract-domain behavior; retained for a separate retirement decision. |

Flaky-fixture retries and retained option support remain migration work. CN uses
native multi-function campaigns; this outcome-baseline runner still selects each
fixture/function pair explicitly in a separate CN invocation so its reviewed
expectations remain independent.
