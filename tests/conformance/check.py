"""Run Closure's tests, comparing individual outcomes rather than pass counts."""

import argparse
from collections import Counter
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BASELINE = HERE / "baseline.tsv"
RANK = {"ERROR": 0, "FAIL": 1, "PASS": 2}


def read_results(path):
    results = {}
    for line in path.read_text().splitlines():
        case, status = line.split("\t")
        if (case in results or not re.fullmatch(r"(html|css)/[\w./-]+", case)
                or status not in RANK):
            raise ValueError(f"Bad or duplicate result in {path}: {line}")
        results[case] = status
    if not results:
        raise ValueError(f"No results: {path}")
    return results


def next_case(baselines):
    # Always include imported HTML cases before *any* CSS case.
    for phase in ("html/", "css/"):
        for suite in baselines:
            for case, status in suite.items():
                if case.startswith(phase) and status != "PASS":
                    return case
    return None


def regressions(old, new):
    for case, status in old.items():
        if case not in new or RANK[new[case]] < RANK[status]:
            yield f"{case}: {status} -> {new.get(case, 'MISSING')}"
    for case in new.keys() - old.keys():
        if new[case] != "PASS":
            yield f"{case}: new {new[case]}"


def sbcl(*args, **variables):
    env = os.environ.copy()
    for key in ("DISPLAY", "CLOSURE_WPT", "CLOSURE_RESULTS", "CLOSURE_CASE"):
        env.pop(key, None)
    env.update({k: str(v) for k, v in variables.items() if v is not None})
    subprocess.run(["sbcl", "--noinform", "--non-interactive", *args],
                   check=True, cwd=ROOT, env=env, timeout=900)


def regression_suites():
    sbcl("--eval", "(require :asdf)",
         "--eval", '(asdf:load-asd (truename "closure.asd"))',
         "--eval", "(asdf:load-system :cl-html5-parser-tests)",
         "--eval", """(let ((*standard-output* (make-broadcast-stream)))
                         (handler-bind ((warning #'muffle-warning))
                           (html5-parser-tests::test-tokenizer)
                           (html5-parser-tests::test-parser))
                         (asdf:test-system :closure/engine))""")
    print("html5lib and closure/engine passed", flush=True)


def measure(manifest=None, target=None):
    with tempfile.TemporaryDirectory() as temp:
        output = Path(temp) / "results.tsv"
        sbcl("--load", HERE / "run.lisp", CLOSURE_RESULTS=output,
             CLOSURE_CASE=target, CLOSURE_WPT=manifest)
        return read_results(output)


def save(path, results):
    with tempfile.NamedTemporaryFile("w", dir=path.parent, delete=False) as out:
        for case, status in results.items():
            print(case, status, sep="\t", file=out)
    os.replace(out.name, path)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    modes = parser.add_mutually_exclusive_group()
    modes.add_argument("--case", help="run one case; exit 1 unless it passes")
    modes.add_argument("--next", action="store_true", help="print the next unmet test ID")
    modes.add_argument("--strict", action="store_true", help="fail on any unmet test")
    modes.add_argument("--init", action="store_true", help="initialize missing baselines only")
    modes.add_argument("--advance", metavar="ID", help="require ID to turn green, then record gains")
    args = parser.parse_args()
    gitdir = Path(subprocess.check_output(
        ["git", "rev-parse", "--absolute-git-dir"], cwd=ROOT, text=True).strip())
    manifest = gitdir / "closure-wpt.tsv"
    wpt_baseline = gitdir / "closure-wpt-baseline.tsv"
    if args.case:
        wpt = "/wpt/" in args.case
        if wpt:
            for row in manifest.read_text().splitlines():
                if row.startswith(args.case + "\t"):
                    print(row, flush=True)
        result = measure(manifest if wpt else None, args.case)[args.case]
        print(args.case, result)
        return int(result != "PASS")

    suites = {BASELINE: None}
    if manifest.exists():
        suites[wpt_baseline] = manifest
    elif wpt_baseline.exists():
        raise ValueError("WPT manifest missing; refusing to drop regression checks")
    old = {path: read_results(path) for path in suites if path.exists()}
    if not args.init and old.keys() != suites.keys():
        raise ValueError("Missing baseline; run --init before developing")
    if args.next:
        print(next_case(old.values()) or "")
        return 0
    if args.advance and not any(s.get(args.advance) in ("FAIL", "ERROR") for s in old.values()):
        raise ValueError("Target is not a recorded failure")

    current = {}
    problems = []
    for path, source in suites.items():
        results = current[path] = measure(source)
        for phase in ("html", "css"):
            counts = Counter(s for k, s in results.items() if k.startswith(phase + "/"))
            if not counts:
                raise ValueError(f"Missing {phase} tests in {path}")
            print("WPT" if source else "Core", phase, dict(counts), flush=True)
        if path in old:
            problems.extend(regressions(old[path], results))
    if args.advance and not any(s.get(args.advance) == "PASS" for s in current.values()):
        problems.append(f"Target still failing: {args.advance}")
    if problems:
        print("\n".join(problems), file=sys.stderr)
        return 1
    regression_suites()
    for path, results in current.items():
        if args.advance or (args.init and path not in old):
            save(path, results)
    unmet = next_case(current.values())
    if unmet:
        print("Next:", unmet)
    return int(args.strict and unmet is not None)


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, subprocess.SubprocessError) as exc:
        print(f"Check aborted: {exc}", file=sys.stderr)
        sys.exit(2)
