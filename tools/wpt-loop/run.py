#!/usr/bin/env python3
"""On beta.local: add one CSS 2.1 conformance test, ask the local model to
make it pass, then commit and push. Stops when the catalog is green or a
case is still failing after four attempts."""

import json
import shutil
import subprocess
import sys
import time
import urllib.request
from pathlib import Path

REPO = Path("/home/jmercouris/Source/closure")
ENGINE = REPO / "src" / "engine"
WPT = REPO / "tests" / "wpt.lisp"
STATE = Path.home() / ".local" / "state" / "closure-wpt-loop.json"
BACKUP = Path("/tmp/closure-engine-bak")
MODEL = "qwen3.5:9b-q4_K_M"
REMOTE = "git@github.com:atlas-engineer/closure.git"

HEADER = r''';;; CSS 2.1 layout conformance for Closure.
;;;
;;; The cases are the same box-geometry checks as the CSS 2.1 suite shipped
;;; in WebKit's LayoutTests and imported by Servo through web-platform-tests
;;; (css/CSS2/positioning and css/css-sizing). tools/wpt-loop/run.py adds one
;;; case at a time and edits the engine until that case passes.

(defpackage :closure.wpt
  (:use :cl)
  (:export #:run-wpt))

(in-package :closure.wpt)

(defun ~ (a b &optional (eps 0.6d0))
  (<= (abs (- (float a 1d0) (float b 1d0))) eps))

(defun check (label ok)
  (format t "~&  ~A ~A~%" (if ok "ok" "FAIL") label)
  (unless ok
    (error "WPT failed: ~A" label))
  ok)

(defun lay (html)
  (closure.engine:layout-html html :width 400 :height 300
                             :stylesheet "body{margin:0;font-size:16px}"))
'''

CATALOG = [
    {
        "name": "test-absolute-padding-edge",
        "message": "Place absolute boxes on the padding edge of the containing block.",
        "hint": (
            "CSS 2.1 section 10.1.4: the containing block of an absolutely "
            "positioned element is the padding edge of the positioned ancestor. "
            "layout-absolute currently uses the border box (box-x, box-y, box-w, box-h). "
            "After the fixed-position reset, inset the origin by the ancestor's "
            "border widths and shrink the containing-block width and height by "
            "those borders. A fixed box stays on the viewport, which has no border. "
            "Use border4 on the containing box's style."
        ),
        "lisp": r'''(defun test-absolute-padding-edge ()
  ;; CSS 2.1 section 10.1.4. WebKit LayoutTests/css2.1 and Servo via
  ;; web-platform-tests css/CSS2/positioning: left:0 and top:0 sit on the
  ;; padding edge, so the ancestor's border insets the child.
  (let ((a (closure.engine:find-box
            (lay "<div style='position:relative;border:10px solid #000;padding:20px;width:100px;height:80px'><div id='a' style='position:absolute;left:0;top:0;width:10px;height:10px'></div></div>")
            "a")))
    (check "absolute child exists" a)
    (check "left:0 is inset by the ancestor border"
           (and a (~ (closure.engine:box-x a) 10d0)))
    (check "top:0 is inset by the ancestor border"
           (and a (~ (closure.engine:box-y a) 10d0)))))''',
    },
    {
        "name": "test-absolute-right-offset",
        "message": "Inset an absolute box from the right padding edge.",
        "hint": (
            "When left is auto and right is a length, the used x is "
            "cbx + cbw - right - border-box-width. The current subtraction "
            "adds right instead of subtracting it. cbw must be the padding-box "
            "width, not the border-box width."
        ),
        "lisp": r'''(defun test-absolute-right-offset ()
  ;; CSS 2.1 section 10.3.7. WebKit's CSS2.1 absolute-right tests: right:10px
  ;; insets the margin edge from the right padding edge.
  (let ((a (closure.engine:find-box
            (lay "<div style='position:relative;width:200px;height:40px'><div id='a' style='position:absolute;right:10px;top:0;width:20px;height:10px'></div></div>")
            "a")))
    (check "right-offset box exists" a)
    (check "right:10px leaves the box 10px inside the right edge"
           (and a (~ (closure.engine:box-x a) 170d0)
                (~ (closure.engine:box-width a) 20d0)))))''',
    },
    {
        "name": "test-absolute-percentage-padding-box",
        "message": "Resolve absolute percentages against the padding box.",
        "hint": (
            "Percentage left and width refer to the padding-box width of the "
            "containing block (content width plus padding, excluding border). "
            "The left offset is then added to the padding edge, which already "
            "sits inside the border."
        ),
        "lisp": r'''(defun test-absolute-percentage-padding-box ()
  ;; CSS 2.1 sections 10.1.4 and 10.2. Servo WPT css/CSS2/positioning and
  ;; css/css-sizing: percentages use the padding box. Here that width is
  ;; 200px of content plus 20px of padding on each side, 240px. The border
  ;; is outside it, so left:10% starts at 10px + 24px.
  (let ((a (closure.engine:find-box
            (lay "<div style='position:relative;border:10px solid #000;padding:20px;width:200px;height:100px'><div id='a' style='position:absolute;left:10%;top:0;width:50%;height:10px'></div></div>")
            "a")))
    (check "percentage absolute box exists" a)
    (check "left:10% is 10px of border plus 24px"
           (and a (~ (closure.engine:box-x a) 34d0)))
    (check "width:50% is half of the 240px padding box"
           (and a (~ (closure.engine:box-width a) 120d0)))))''',
    },
    {
        "name": "test-absolute-top-bottom-stretch",
        "message": "Stretch an absolute box between top and bottom.",
        "hint": (
            "CSS 2.1 section 10.6.4: if top and bottom are both specified and "
            "height is auto, the used border-box height is the padding-box "
            "height minus top minus bottom, then minus the element's own "
            "margins. Also set y to the padding edge plus top. An empty box "
            "must not stay at height 0."
        ),
        "lisp": r'''(defun test-absolute-top-bottom-stretch ()
  ;; CSS 2.1 section 10.6.4. WebKit css2.1 absolute height tests: top and
  ;; bottom together stretch the border box to the padding box. The 8px
  ;; border insets both edges and is not part of the padding-box height.
  (let ((a (closure.engine:find-box
            (lay "<div style='position:relative;border:8px solid #000;width:100px;height:40px'><div id='a' style='position:absolute;top:0;bottom:0;left:0;width:10px'></div></div>")
            "a")))
    (check "stretched absolute box exists" a)
    (check "the stretch starts at the padding edge"
           (and a (~ (closure.engine:box-x a) 8d0)
                (~ (closure.engine:box-y a) 8d0)))
    (check "top and bottom fill the 40px padding box"
           (and a (~ (closure.engine:box-height a) 40d0)))))''',
    },
    {
        "name": "test-inline-block-shrink-to-fit",
        "message": "Shrink an auto-width inline-block to its contents.",
        "hint": (
            "CSS 2.1 section 10.3.9 shrink-to-fit. layout-block's shrink branch "
            "measures line boxes that were laid out at the full available width, "
            "so an inline-block stays as wide as its container. Measure the "
            "widest text, the way legend-fit-width walks text boxes, and set "
            "the border box to that width plus the inline-block's own padding "
            "and border. Do not change blocks whose width is a length."
        ),
        "lisp": r'''(defun test-inline-block-shrink-to-fit ()
  ;; CSS 2.1 section 10.3.9. WebKit fast/css/inline-block and the CSS2.1
  ;; shrink-to-fit tests: width:auto on an inline-block is the contents,
  ;; not the containing block.
  (let ((a (closure.engine:find-box
            (lay "<div style='width:300px'><div id='a' style='display:inline-block'>Hello</div></div>")
            "a")))
    (check "inline-block exists" a)
    (check "inline-block is wider than one letter"
           (and a (> (closure.engine:box-width a) 20d0)))
    (check "inline-block does not stretch to the 300px container"
           (and a (< (closure.engine:box-width a) 120d0)))))''',
    },
]


def log(msg):
    print(msg, flush=True)


def load_state():
    if STATE.exists():
        return json.loads(STATE.read_text())
    return {"index": 0, "attempts": 0}


def save_state(state):
    STATE.parent.mkdir(parents=True, exist_ok=True)
    STATE.write_text(json.dumps(state))


def write_suite(n):
    tests = CATALOG[:n]
    calls = "\n  ".join(f"({t['name']})" for t in tests)
    parts = [HEADER]
    if tests:
        parts.append("\n\n".join(t["lisp"] for t in tests))
    body = "\n  ".join(calls.splitlines()) if calls else ""
    run = "(defun run-wpt ()\n  (format t \"~&Closure WPT conformance~%\")\n"
    if body:
        run += "  " + body + "\n"
    run += "  t)\n"
    parts.append(run)
    text = "\n\n".join(parts) + "\n"
    if not WPT.exists() or WPT.read_text() != text:
        WPT.write_text(text)


def run_wpt():
    proc = subprocess.run(
        [
            "sbcl",
            "--disable-debugger",
            "--eval",
            "(ql:quickload :closure/engine-tests :silent t)",
            "--eval",
            "(handler-case (progn (closure.wpt:run-wpt) (sb-ext:exit :code 0)) (error (c) (format *error-output* \"~&~A~%\" c) (sb-ext:exit :code 1)))",
        ],
        cwd=REPO,
        text=True,
        capture_output=True,
        timeout=600,
    )
    return proc.returncode, (proc.stdout or "") + (proc.stderr or "")


def run_engine_suite():
    log("running the full engine suite before push")
    proc = subprocess.run(
        [
            "sbcl",
            "--disable-debugger",
            "--eval",
            "(ql:quickload :closure/engine-tests :silent t)",
            "--eval",
            "(handler-case (progn (asdf:test-system :closure/engine) (sb-ext:exit :code 0)) (error (c) (format *error-output* \"~&~A~%\" c) (sb-ext:exit :code 1)))",
        ],
        cwd=REPO,
        text=True,
        capture_output=True,
        timeout=1800,
    )
    out = (proc.stdout or "") + (proc.stderr or "")
    return proc.returncode == 0, out


def excerpt(marker, following=80):
    lines = (ENGINE / "layout.lisp").read_text(errors="replace").splitlines()
    for i, line in enumerate(lines):
        if marker in line:
            return "\n".join(lines[i : i + following])
    return ""


def ask(prompt):
    body = {
        "model": MODEL,
        "think": False,
        "stream": False,
        "keep_alive": "45m",
        "messages": [{"role": "user", "content": prompt}],
        "options": {
            "num_thread": 4,
            "num_ctx": 8192,
            "num_predict": 1800,
            "temperature": 0.1,
        },
    }
    req = urllib.request.Request(
        "http://127.0.0.1:11434/api/chat",
        data=json.dumps(body).encode(),
        headers={"Content-Type": "application/json"},
    )
    with urllib.request.urlopen(req, timeout=700) as resp:
        data = json.load(resp)
    message = data.get("message") or {}
    return message.get("content") or ""


def extract_diff(text):
    fence = text.find("```")
    if fence >= 0:
        rest = text[fence + 3 :]
        if rest.startswith("diff"):
            rest = rest[4:]
        end = rest.find("```")
        text = rest[:end] if end >= 0 else rest
    lines = text.splitlines()
    start = None
    for i, line in enumerate(lines):
        if line.startswith("diff --git ") or line.startswith("--- "):
            start = i
            break
    if start is None:
        return None
    diff = "\n".join(lines[start:]).strip() + "\n"
    if len(diff.splitlines()) > 220:
        raise ValueError("diff is longer than 220 lines")
    return diff


def check_paths(diff):
    for line in diff.splitlines():
        if not line.startswith("diff --git "):
            continue
        path = line.split()[-1]
        if path.startswith("b/"):
            path = path[2:]
        if not (path.startswith("src/engine/") and path.endswith(".lisp")):
            raise ValueError("refusing to patch " + path)


def apply_diff(diff):
    check_paths(diff)
    dry = subprocess.run(
        ["patch", "-p1", "--forward", "--dry-run", "--batch"],
        input=diff,
        text=True,
        cwd=REPO,
        capture_output=True,
    )
    if dry.returncode != 0:
        raise ValueError(dry.stdout + dry.stderr)
    live = subprocess.run(
        ["patch", "-p1", "--forward", "--batch"],
        input=diff,
        text=True,
        cwd=REPO,
        capture_output=True,
    )
    if live.returncode != 0:
        raise ValueError(live.stdout + live.stderr)


def backup():
    if BACKUP.exists():
        shutil.rmtree(BACKUP)
    shutil.copytree(ENGINE, BACKUP)


def restore():
    if not BACKUP.exists():
        return
    shutil.rmtree(ENGINE)
    shutil.copytree(BACKUP, ENGINE)


def git_dirty():
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "tests/wpt.lisp", "src/engine", "closure.asd"],
        cwd=REPO,
        text=True,
        capture_output=True,
        check=True,
    )
    return bool(proc.stdout.strip())


def commit_and_push(message):
    subprocess.check_call(
        ["git", "add", "--", "tests/wpt.lisp", "closure.asd", "src/engine", "tools/wpt-loop/run.py"],
        cwd=REPO,
    )
    staged = subprocess.run(
        ["git", "diff", "--cached", "--quiet"],
        cwd=REPO,
    )
    if staged.returncode == 0:
        log("nothing staged")
        return
    subprocess.check_call(["git", "commit", "-m", message], cwd=REPO)
    subprocess.check_call(["git", "push", REMOTE, "HEAD:master"], cwd=REPO)
    subprocess.check_call(["git", "fetch", "origin"], cwd=REPO)
    log("pushed: " + message)


def prompt_for(item, output):
    tail = "\n".join(output.splitlines()[-40:])
    absolute = excerpt("(defun layout-absolute")
    shrink = excerpt("(when (and shrink")
    return (
        "Fix the Closure Common Lisp layout engine so this test passes.\n"
        "Edit only src/engine/*.lisp. Do not change the test.\n"
        "Reply with one unified diff that applies with patch -p1 from the "
        "repository root, and no other text.\n\n"
        f"Spec hint: {item['hint']}\n\n"
        "Test:\n"
        f"{item['lisp']}\n\n"
        "Failure:\n"
        f"{tail}\n\n"
        "layout-absolute:\n"
        f"{absolute}\n\n"
        "shrink-to-fit branch:\n"
        f"{shrink}\n"
    )


def main():
    log("closure wpt loop starting")
    state = load_state()
    patched = False
    while state["index"] < len(CATALOG):
        item = CATALOG[state["index"]]
        write_suite(state["index"] + 1)
        log(f"case {state['index'] + 1}/{len(CATALOG)} {item['name']} attempt {state['attempts']}")
        try:
            code, out = run_wpt()
        except subprocess.TimeoutExpired as exc:
            log("wpt run timed out")
            out = (exc.stdout or "") + (exc.stderr or "")
            code = 1
        if code == 0:
            log(item["name"] + " passed")
            try:
                suite_ok, suite_out = run_engine_suite()
            except subprocess.TimeoutExpired:
                log("full suite timed out; reverting the engine edit")
                restore()
                suite_ok = False
                suite_out = ""
            if not suite_ok:
                log("full engine suite failed; reverting the engine edit")
                log("\n".join(suite_out.splitlines()[-30:]))
                if patched:
                    restore()
                    patched = False
                state["attempts"] += 1
                save_state(state)
                if state["attempts"] > 4:
                    log("BLOCKED on " + item["name"] + " after 4 attempts")
                    return 0
                continue
            if git_dirty():
                commit_and_push(item["message"])
            state["index"] += 1
            state["attempts"] = 0
            save_state(state)
            continue
        state["attempts"] += 1
        save_state(state)
        log("\n".join(out.splitlines()[-20:]))
        if state["attempts"] > 4:
            log("BLOCKED on " + item["name"] + " after 4 attempts")
            return 0
        log("asking " + MODEL)
        try:
            answer = ask(prompt_for(item, out))
        except Exception as exc:
            log("model request failed: " + str(exc))
            time.sleep(20)
            continue
        try:
            diff = extract_diff(answer)
            if not diff:
                raise ValueError("no diff in the reply")
            backup()
            apply_diff(diff)
            patched = True
            log("applied a diff of %d lines" % len(diff.splitlines()))
        except Exception as exc:
            log("patch rejected: " + str(exc))
            log(answer[:1500])
            restore()
    log("DONE all %d conformance tests pass" % len(CATALOG))
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except Exception as exc:
        log("loop crashed: " + str(exc))
        sys.exit(1)
