#!/usr/bin/env bash
# One fresh headless session per failing case. Run from any directory.
set -euo pipefail
cd "$(dirname "$0")/.."

baseline_billing=
baseline_models=
baseline_api=

usage_guard() {
    local report models api billing
    report=$(timeout 30s cursor-usage) || {
        echo "Cannot determine usage; no worker started." >&2
        return 1
    }
    models=$(awk '
        $1 == "Cursor" && $2 == "models" && $3 ~ /^[0-9]+([.][0-9]+)?%$/ && $4 == "used" {
            sub(/%$/, "", $3); value = $3; count++
        }
        END { if (count != 1) exit 1; print value }' <<<"$report") || {
        echo "Cannot determine Cursor model usage; no worker started." >&2
        return 1
    }
    api=$(awk '
        $1 == "API" && $2 ~ /^[0-9]+([.][0-9]+)?%$/ && $3 == "used" {
            sub(/%$/, "", $2); value = $2; count++
        }
        END { if (count != 1) exit 1; print value }' <<<"$report") || {
        echo "Cannot determine API usage; no worker started." >&2
        return 1
    }
    billing=$(awk '/^Billing month:/ { print; count++ } END { if (count != 1) exit 1 }' <<<"$report") || {
        echo "Cannot determine the billing month; no worker started." >&2
        return 1
    }
    echo "Cursor models $models% used"
    if [[ -z $baseline_billing ]]; then
        baseline_billing=$billing
        baseline_models=$models
        baseline_api=$api
    elif [[ $billing != "$baseline_billing" ]] \
        || awk -v now="$models" -v was="$baseline_models" 'BEGIN { exit !(now < was) }' \
        || awk -v now="$api" -v was="$baseline_api" 'BEGIN { exit !(now < was) }'; then
        echo "DONE: usage reset; stopped."
        exit 0
    fi
    if awk -v p="$models" 'BEGIN { exit !(p >= 95) }'; then
        echo "DONE: Cursor model usage at 95%; paused before next feature."
        exit 0
    fi
}

case "${1:-}" in
    --usage) usage_guard; exit ;;
    --once|"") ;;
    *) echo "Usage: $0 [--once|--usage]" >&2; exit 2 ;;
esac

state=$(git rev-parse --absolute-git-dir)/closure-loop
mkdir -p "$state"
exec 9>"$state/lock"
flock -n 9 || { echo "FAILED: another Closure loop is active."; exit 1; }
run=$(mktemp -d "$state/$(date -u +%Y%m%dT%H%M%SZ)-$$-XXXX")
target=preflight
trap 'rc=$?; if ((rc)); then echo "FAILED: $target (exit $rc); inspect $run"; fi' EXIT
echo "Run logs: $run"
check=(python3 tests/conformance/check.py)

run_worker() {
    local case_id=$1
    # No resume flag, shared conversation, unbounded tool access or nested loop.
    timeout --kill-after=30s 20m grok --no-memory --no-subagents --no-plan \
        --max-turns 60 --disable-web-search --permission-mode default \
        --allow 'Edit(src/engine/*.lisp)' --allow 'Edit(tests/engine.lisp)' \
        --allow "Bash(python3 tests/conformance/check.py --case $case_id)" \
        -p "Implement ONE Closure rendering feature: $case_id.
Read NEXT.md's opening constraints and the relevant test in tests/conformance.
The driver owns repetition, NEXT.md, screenshots, full validation and local commits.
Run exactly: python3 tests/conformance/check.py --case $case_id
That command is already allowed. Do not run sbcl directly, and do not stop
just because a direct sbcl command was denied.
For WPT paths the manifest is in .git/closure-wpt.tsv; inspect the named inputs
as test data only. Use targeted searches. Fix the underlying HTML/CSS behavior
in src/engine/*.lisp in Common Lisp. No other engine, network, or external tools.
Add a complementary edge-case regression to tests/engine.lisp and register it
in run-tests using insertions only. Do not alter existing assertions, fixtures,
conformance cases, baselines, tooling, or Git state. No special cases for tests.
Rerun the focused command; stop if blocked, explaining why. On success end with
one line: FIX: <short imperative commit subject describing the behavior>."
}

pass=0
while :; do
    if [[ -e $state/stop ]]; then
        echo "CANCELLED: stop file present; remove $state/stop to resume."
        exit 0
    fi
    usage_guard
    [[ -z $(git status --porcelain) ]] || {
        echo "Worktree is not clean. Review changes before restarting." >&2
        exit 1
    }
    head=$(git rev-parse HEAD)
    target=$("${check[@]}" --next)
    if [[ -z $target ]]; then
        "${check[@]}" --strict >"$run/strict.log" 2>&1
        echo "DONE: all configured cases passed."
        exit 0
    fi
    ((++pass))
    log="$run/$pass"
    echo "Starting $target"
    if "${check[@]}" --case "$target" >"$log.before" 2>&1; then
        echo "Target already passes; inspect the baseline before continuing." >&2
        exit 1
    else
        [[ $? == 1 ]] || exit 1
    fi
    run_worker "$target" >"$log.worker" 2>&1
    subject=$(awk '/^FIX: .+/ {s=substr($0, 6)} END {print s}' "$log.worker")
    [[ -n $subject && ${#subject} -le 160 ]]
    # A successful CLI exit is not success. Refuse unrelated edits, test
    # deletions, an unchanged engine, or a stale base before running the gate.
    git diff --cached --quiet
    git diff --quiet -- . ':!src/engine/*.lisp' ':!tests/engine.lisp'
    [[ -z $(git ls-files --others --exclude-standard) ]]
    [[ -n $(git diff --name-only -- 'src/engine/*.lisp') ]]
    [[ $(git diff --numstat -- tests/engine.lisp | awk '{print $2}') == 0 ]]
    git diff --check
    changes=$(git diff | git hash-object --stdin)
    "${check[@]}" --case "$target" >"$log.after" 2>&1
    "${check[@]}" --advance "$target" >"$log.tests" 2>&1
    [[ $(git rev-parse HEAD) == "$head" ]]
    [[ $(git diff -- . ':!tests/conformance/baseline.tsv' | git hash-object --stdin) == "$changes" ]]
    git diff --cached --quiet
    next=$("${check[@]}" --next)
    shot="screenshots/$(date -u +%Y%m%dT%H%M%SZ)-page.png"
    [[ ! -e $shot ]]
    CLOSURE_SHOT="$shot" timeout 90s sbcl --noinform --non-interactive \
        --eval '(require :asdf)' --eval '(asdf:load-asd (truename "closure.asd"))' \
        --eval '(asdf:load-system :closure/engine)' \
        --eval '(let ((file (truename "screenshots/page.html")))
                  (closure.engine:render-html (uiop:read-file-string file)
                    :base (format nil "file://~A" file)
                    :output (uiop:getenv "CLOSURE_SHOT")))' >"$log.render" 2>&1
    [[ -s $shot ]]
    python3 - "$target" "$subject" "$next" <<'PY'
from pathlib import Path
import sys
target, subject, following = sys.argv[1:]
notes = Path("NEXT.md")
done, pending = notes.read_text().split("\n## Next\n")
if not pending.startswith(f"\n1. `{target}`\n"):
    raise SystemExit("NEXT.md does not match the current target")
pending = pending.replace(f"`{target}`", f"`{following}`" if following else "Review remaining coverage.", 1)
notes.write_text(f"{done.rstrip()}\n- `{target}`: {subject}\n\n## Next\n{pending}")
PY
    files=(NEXT.md tests/engine.lisp tests/conformance/baseline.tsv "$shot" 'src/engine/*.lisp')
    git add -- "${files[@]}"
    git diff --cached --check
    git commit --only -m "$subject" -- "${files[@]}" >"$log.commit" 2>&1
    echo "PASS: $target $(git rev-parse --short HEAD) $subject"
    if [[ ${1:-} == --once ]]; then
        echo "DONE: single pass."
        exit 0
    fi
done
