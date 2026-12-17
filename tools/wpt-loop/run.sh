#!/bin/bash
# Keep improving Closure until each CSS 2.1 case in catalog.lisp passes.
# A failure is retried until the test is green. A green case is committed
# with its test output and a screenshot of screenshots/page.html, then pushed.

set -u
export GIT_AUTHOR_NAME="John Mercouris"
export GIT_AUTHOR_EMAIL="jmercouris@beta.lan"
export GIT_COMMITTER_NAME="John Mercouris"
export GIT_COMMITTER_EMAIL="jmercouris@beta.lan"

REPO=/home/jmercouris/Source/closure
CATALOG=$REPO/tools/wpt-loop/catalog.lisp
STATE=$HOME/.local/state/closure-wpt-loop.index
LLAMA=http://127.0.0.1:8080
REMOTE=git@github.com:atlas-engineer/closure.git
WORKDIR=/tmp/closure-wpt-loop
BACKUP=/tmp/closure-engine-bak

mkdir -p "$WORKDIR" "$(dirname "$STATE")"
exec 9>"$WORKDIR/lock"
flock -n 9 || { echo "loop already running"; exit 0; }
cd "$REPO"

log() { printf '%s %s\n' "$(date -Is)" "$*"; }

load_catalog() {
  CASE_NAMES=()
  CASE_MSGS=()
  CASE_HINTS=()
  CASE_BODIES=()
  local name="" msg="" hint="" body="" have=0
  while IFS= read -r line || [[ -n "$line" ]]; do
    if [[ "$line" == ";;; CASE "* ]]; then
      if (( have )); then
        CASE_NAMES+=("$name")
        CASE_MSGS+=("$msg")
        CASE_HINTS+=("$hint")
        CASE_BODIES+=("$body")
      fi
      name=${line#;;; CASE }
      msg=""
      hint=""
      body=""
      have=1
    elif [[ "$line" == ";;; MESSAGE "* ]]; then
      msg=${line#;;; MESSAGE }
    elif [[ "$line" == ";;; HINT "* ]]; then
      hint=${line#;;; HINT }
    elif [[ -n "$name" && ( "$line" == "(defun "* || -n "$body" ) ]]; then
      body+="$line"$'\n'
    fi
  done < "$CATALOG"
  if (( have )); then
    CASE_NAMES+=("$name")
    CASE_MSGS+=("$msg")
    CASE_HINTS+=("$hint")
    CASE_BODIES+=("$body")
  fi
}

write_suite() {
  local n=$1
  local path=$REPO/tests/wpt.lisp
  local tmp=$WORKDIR/wpt.lisp
  cat > "$tmp" << 'EOF'
;;; CSS 2.1 layout conformance for Closure.
;;;
;;; The cases are the same box-geometry checks as the CSS 2.1 suite shipped
;;; in WebKit's LayoutTests and imported by Servo through web-platform-tests
;;; (css/CSS2/positioning and css/css-sizing). tools/wpt-loop/run.sh adds one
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

EOF
  local i
  for (( i = 0; i <= n; i++ )); do
    printf '\n%s\n' "${CASE_BODIES[$i]}" >> "$tmp"
  done
  {
    printf '\n(defun run-wpt ()\n'
    printf '%s\n' '  (format t "~&Closure WPT conformance~%")'
    for (( i = 0; i <= n; i++ )); do
      printf '  (%s)\n' "${CASE_NAMES[$i]}"
    done
    printf '  t)\n'
  } >> "$tmp"
  if ! cmp -s "$tmp" "$path"; then
    cp "$tmp" "$path"
  fi
}

excerpt() {
  local marker=$1
  local limit=$2
  awk -v marker="$marker" -v limit="$limit" '
    index($0, marker) { p = 1 }
    p { print; if (++n == limit) exit }
  ' "$REPO/src/engine/layout.lisp"
}

turn_settings() {
  local n=$1
  if (( n <= 4 )); then
    TURN_TEMP=0.1
    TURN_MAX_TOKENS=2048
    TURN_EXCERPT=160
  elif (( n <= 8 )); then
    TURN_TEMP=0.2
    TURN_MAX_TOKENS=3072
    TURN_EXCERPT=280
  else
    TURN_TEMP=0.3
    TURN_MAX_TOKENS=4096
    TURN_EXCERPT=480
  fi
}

run_wpt() {
  timeout 600 sbcl --disable-debugger --non-interactive \
    --eval '(ql:quickload :closure/engine-tests :silent t)' \
    --eval '(handler-case (progn (closure.wpt:run-wpt) (sb-ext:exit :code 0)) (error (c) (format *error-output* "~&~A~%" c) (sb-ext:exit :code 1)))'
}

run_suite() {
  log "running the full engine suite before commit"
  timeout 1800 sbcl --disable-debugger --non-interactive \
    --eval '(ql:quickload :closure/engine-tests :silent t)' \
    --eval '(handler-case (progn (asdf:test-system :closure/engine) (sb-ext:exit :code 0)) (error (c) (format *error-output* "~&~A~%" c) (sb-ext:exit :code 1)))'
}

wait_for_server() {
  local body
  while true; do
    body=$(curl -sf --max-time 5 "$LLAMA/health" || true)
    if [[ "$body" == *'"ok"'* ]]; then
      return 0
    fi
    log "waiting for llama-server"
    sleep 5
  done
}

ask_model() {
  local prompt req resp
  prompt=$(cat)
  req=$WORKDIR/request.json
  resp=$WORKDIR/response.json
  wait_for_server
  jq -n --arg content "$prompt" \
    --argjson temperature "$TURN_TEMP" \
    --argjson max_tokens "$TURN_MAX_TOKENS" \
    '{messages:[{role:"user",content:$content}],temperature:$temperature,max_tokens:$max_tokens,stream:false}' \
    > "$req"
  if ! curl -sS --max-time 7200 -H 'Content-Type: application/json' \
      --data-binary @"$req" "$LLAMA/v1/chat/completions" -o "$resp"; then
    log "model request failed"
    return 1
  fi
  jq -r '.choices[0].message.content // .choices[0].message.reasoning_content // empty' "$resp" \
    > "$WORKDIR/answer.txt"
  [[ -s "$WORKDIR/answer.txt" ]]
}

extract_diff() {
  local src=$WORKDIR/answer.txt
  local out=$WORKDIR/fix.diff
  awk '
    BEGIN { go = 0 }
    /^```/ && go { exit }
    /^```/ { next }
    /^diff --git / || /^--- / { go = 1 }
    go { print }
  ' "$src" > "$out"
  if [[ ! -s "$out" ]]; then
    log "no diff in the reply"
    return 1
  fi
  local lines
  lines=$(wc -l < "$out")
  if (( lines > 400 )); then
    log "diff is $lines lines, refusing"
    return 1
  fi
  local path
  while IFS= read -r line; do
    [[ "$line" == "diff --git "* ]] || continue
    path=${line##* b/}
    case "$path" in
      src/engine/*.lisp) ;;
      *) log "refusing to patch $path"; return 1 ;;
    esac
  done < "$out"
  if ! grep -q '^diff --git ' "$out" && ! grep -q '^--- a/src/engine/' "$out"; then
    log "diff does not touch src/engine"
    return 1
  fi
}

apply_diff() {
  rm -rf "$BACKUP"
  cp -a "$REPO/src/engine" "$BACKUP"
  if ! patch -p1 --forward --dry-run --batch < "$WORKDIR/fix.diff" > "$WORKDIR/patch.out" 2>&1; then
    log "patch rejected"
    cat "$WORKDIR/patch.out"
    return 1
  fi
  if ! patch -p1 --forward --batch < "$WORKDIR/fix.diff" > "$WORKDIR/patch.out" 2>&1; then
    log "patch failed after a dry run"
    cat "$WORKDIR/patch.out"
    restore_engine
    return 1
  fi
  log "applied a diff of $(wc -l < "$WORKDIR/fix.diff") lines"
}

restore_engine() {
  if [[ -d "$BACKUP" ]]; then
    rm -rf "$REPO/src/engine"
    cp -a "$BACKUP" "$REPO/src/engine"
    log "restored the engine"
  fi
}

take_screenshot() {
  local stamp png
  stamp=$(date -u +%Y%m%dT%H%M%SZ)
  png="screenshots/${stamp}-page.png"
  if timeout 300 sbcl --disable-debugger --non-interactive \
      --eval '(ql:quickload :closure/engine :silent t)' \
      --eval "(let ((html (uiop:read-file-string \"screenshots/page.html\")))
                (closure.engine:render-html html :width 1200 :height 1600
                  :output #p\"${png}\"
                  :base \"file:///home/jmercouris/Source/closure/screenshots/page.html\")
                (sb-ext:exit :code 0))" > "$WORKDIR/shot.out" 2>&1; then
    if [[ -s "$REPO/$png" ]]; then
      printf '%s\n' "$png"
      return 0
    fi
  fi
  log "screenshot failed"
  return 1
}

commit_and_push() {
  local message=$1
  local png=$2
  local msgfile=$WORKDIR/commitmsg.txt
  printf '%s\n' "$message" > "$msgfile"
  git add -- tests/wpt.lisp src/engine
  if [[ -n "$png" && -s "$REPO/$png" ]]; then
    git add -- "$png"
  fi
  if git diff --cached --quiet; then
    log "nothing staged"
    return 0
  fi
  git commit -F "$msgfile"
  local try
  for try in 1 2 3 4 5; do
    if git push "$REMOTE" HEAD:master; then
      git fetch origin
      log "pushed: ${message%%$'\n'*}"
      return 0
    fi
    log "push failed, retry $try"
    sleep 15
  done
  log "push still failing; the commit remains local"
  return 1
}

prompt_for() {
  local i=$1
  local failure=$2
  local prior=""
  if [[ -s "$WORKDIR/fix.diff" || -s "$WORKDIR/patch.out" ]]; then
    prior=$(printf '\nThe previous diff did not apply. patch said:\n%s\n\nPrevious diff:\n%s\n' \
      "$(tail -n 20 "$WORKDIR/patch.out" 2>/dev/null || true)" \
      "$(tail -n 80 "$WORKDIR/fix.diff" 2>/dev/null || true)")
  fi
  cat << EOF
Fix the Closure Common Lisp layout engine so this test passes.
This is turn $attempt of 16. Use the extra room: read the surrounding functions and return a complete unified diff.
Edit only src/engine/*.lisp. Do not change the test.
Every hunk must be a complete unified diff that applies with patch -p1. Do not stop in the middle of a hunk.
Reply with the diff and no other text.

Spec hint: ${CASE_HINTS[$i]}

Test:
${CASE_BODIES[$i]}

Failure:
$(tail -n 60 <<< "$failure")
${prior}
layout-absolute and the following code:
$(excerpt "(defun layout-absolute" "$TURN_EXCERPT")

shrink-to-fit branch:
$(excerpt "(when (and shrink" "$TURN_EXCERPT")
EOF
}

read_index() {
  if [[ -f "$STATE" ]]; then
    cat "$STATE"
  else
    echo 0
  fi
}

save_index() { printf '%s\n' "$1" > "$STATE"; }

main() {
  local index attempt failure last_sig sig same png message wpt_out suite_out
  index=$(read_index)
  log "closure wpt loop starting at case index $index"
  while true; do
    load_catalog
    local count=${#CASE_NAMES[@]}
    if (( index >= count )); then
      log "all $count cases are committed; checking again in 5 minutes"
      sleep 300
      continue
    fi
    write_suite "$index"
    attempt=0
    last_sig=""
    same=0
    while (( attempt < 16 )); do
      attempt=$((attempt + 1))
      turn_settings "$attempt"
      log "case $((index + 1))/$count ${CASE_NAMES[$index]} turn $attempt/16 context ${TURN_EXCERPT} lines, ${TURN_MAX_TOKENS} tokens"
      wpt_out=$WORKDIR/wpt.out
      if run_wpt > "$wpt_out" 2>&1; then
        log "${CASE_NAMES[$index]} passed"
        suite_out=$WORKDIR/suite.out
        if ! run_suite > "$suite_out" 2>&1; then
          log "full engine suite failed; reverting this edit"
          tail -n 30 "$suite_out"
          restore_engine
          continue
        fi
        png=$(take_screenshot) || png=""
        if [[ -z "$png" ]]; then
          log "screenshot failed, retrying once"
          png=$(take_screenshot) || true
        fi
        message=$(printf '%s\n\nWPT %s:\n%s\nEngine suite: pass\n' \
          "${CASE_MSGS[$index]}" "${CASE_NAMES[$index]}" \
          "$(grep -E '^  (ok|FAIL) ' "$wpt_out" || true)")
        if [[ -n "${png:-}" && -s "$REPO/$png" ]]; then
          message+=$(printf 'Screenshot: %s\n' "$png")
        else
          message+=$'Screenshot: failed to render screenshots/page.html\n'
          png=""
        fi
        commit_and_push "$message" "$png" || true
        index=$((index + 1))
        save_index "$index"
        break
      fi
      failure=$(cat "$wpt_out")
      sig=$(grep -m1 -E 'WPT failed:|^  FAIL ' <<< "$failure" || true)
      log "${sig:-test run failed}"
      if [[ -z "$sig" ]]; then
        log "the test run crashed; restoring the last edit"
        restore_engine
      fi
      last_sig=$sig
      if ! prompt_for "$index" "$failure" | ask_model; then
        sleep 20
        continue
      fi
      if ! extract_diff || ! apply_diff; then
        tail -n 40 "$WORKDIR/answer.txt" || true
        restore_engine
      fi
    done
    log "16 turns without a pass; restoring the committed engine and starting another 16"
    git checkout -- src/engine
    rm -rf "$BACKUP" "$WORKDIR/fix.diff" "$WORKDIR/patch.out"
  done
}

main
