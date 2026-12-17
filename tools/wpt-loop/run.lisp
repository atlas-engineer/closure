;;; CSS 2.1 conformance loop. Each pass adds one case from catalog.lisp, asks
;;; the local llama.cpp server for a source diff, and pushes when the engine
;;; suite is green. Cold MoE experts stay on disk; this only sends a prompt.

(defpackage :closure.wpt-loop
  (:use :cl))

(in-package :closure.wpt-loop)

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload '(:drakma :yason) :silent t)

(defparameter *repo* #p"/home/jmercouris/Source/closure/")
(defparameter *state* (merge-pathnames ".local/state/closure-wpt-loop.lisp"
                                       (user-homedir-pathname)))
(defparameter *backup* #p"/tmp/closure-engine-bak/")
(defparameter *server* "http://127.0.0.1:8080")
(defparameter *remote* "git@github.com:atlas-engineer/closure.git")

(defparameter *header*
  ";;; CSS 2.1 layout conformance for Closure.
;;;
;;; The cases are the same box-geometry checks as the CSS 2.1 suite shipped
;;; in WebKit's LayoutTests and imported by Servo through web-platform-tests
;;; (css/CSS2/positioning and css/css-sizing). tools/wpt-loop/run.lisp adds one
;;; case at a time and edits the engine until that case passes.

(defpackage :closure.wpt
  (:use :cl)
  (:export #:run-wpt))

(in-package :closure.wpt)

(defun ~ (a b &optional (eps 0.6d0))
  (<= (abs (- (float a 1d0) (float b 1d0))) eps))

(defun check (label ok)
  (format t \"~&  ~A ~A~%\" (if ok \"ok\" \"FAIL\") label)
  (unless ok
    (error \"WPT failed: ~A\" label))
  ok)

(defun lay (html)
  (closure.engine:layout-html html :width 400 :height 300
                             :stylesheet \"body{margin:0;font-size:16px}\"))
")

(defun log-line (fmt &rest args)
  (let ((line (apply #'format nil fmt args)))
    (format t "~&~A~%" line)
    (finish-output)))

(defun repo-file (name)
  (merge-pathnames name *repo*))

(defun set-git-identity ()
  (require :sb-posix)
  (sb-posix:setenv "GIT_AUTHOR_NAME" "John Mercouris" 1)
  (sb-posix:setenv "GIT_AUTHOR_EMAIL" "jmercouris@beta.lan" 1)
  (sb-posix:setenv "GIT_COMMITTER_NAME" "John Mercouris" 1)
  (sb-posix:setenv "GIT_COMMITTER_EMAIL" "jmercouris@beta.lan" 1))

(defun slurp (stream)
  (if stream
      (uiop:slurp-stream-string stream)
      ""))

(defun run (argv &key (timeout 120) input)
  "Returns (values output exit-code). Output merges stderr. The child is killed on timeout."
  (let ((proc (apply #'uiop:launch-program argv
                      :output :stream
                      :error-output :stream
                      :directory *repo*
                      (when input (list :input input)))))
    (handler-case
        (sb-sys:with-deadline (:seconds timeout)
          (let ((out (slurp (uiop:process-info-output proc)))
                (err (slurp (uiop:process-info-error-output proc))))
            (values (concatenate 'string out err) (uiop:wait-process proc))))
      (sb-sys:deadline-timeout ()
        (uiop:terminate-process proc :urgent t)
        (values "timed out" 1)))))

(defun load-state ()
  (if (probe-file *state*)
      (with-open-file (in *state*)
        (let ((*read-eval* nil))
          (read in)))
      (list :index 0 :attempts 0)))

(defun save-state (state)
  (ensure-directories-exist *state*)
  (with-open-file (out *state* :direction :output :if-exists :supersede)
    (prin1 state out)
    (terpri out)))

(defun split-cases (text)
  (let ((mark ";;; CASE ")
        (start 0)
        (out nil))
    (loop for at = (search mark text :start2 start)
          while at
          do (let ((next (search mark text :start2 (+ at (length mark)))))
               (push (subseq text at (or next (length text))) out)
               (if next
                   (setf start next)
                   (loop-finish))))
    (nreverse out)))

(defun meta-line (text key)
  (let ((prefix (format nil ";;; ~A " key)))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          when (and (>= (length line) (length prefix))
                    (string= line prefix :end1 (length prefix)))
            do (return (subseq line (length prefix))))))

(defun load-catalog ()
  (let ((text (uiop:read-file-string
               (repo-file "tools/wpt-loop/catalog.lisp"))))
    (mapcar (lambda (chunk)
              (let ((nl (position #\Newline chunk))
                    (defun-at (search "(defun " chunk)))
                (list :name (subseq chunk (length ";;; CASE ") nl)
                      :message (meta-line chunk "MESSAGE")
                      :hint (meta-line chunk "HINT")
                      :lisp (string-trim '(#\Space #\Newline #\Tab)
                                         (subseq chunk defun-at)))))
            (split-cases text))))

(defun write-suite (catalog n)
  (let* ((tests (subseq catalog 0 n))
         (path (repo-file "tests/wpt.lisp"))
         (text (with-output-to-string (out)
                 (write-string *header* out)
                 (when tests
                   (write-string (format nil "~%~%~{~A~^~%~%~}"
                                         (mapcar (lambda (test) (getf test :lisp)) tests))
                                 out))
                 (format out "~%~%(defun run-wpt ()~%  (format t \"~~&Closure WPT conformance~~%\")~%")
                 (dolist (test tests)
                   (format out "  (~A)~%" (getf test :name)))
                 (write-string "  t)~%" out))))
    (unless (and (probe-file path) (string= text (uiop:read-file-string path)))
      (with-open-file (out path :direction :output :if-exists :supersede)
        (write-string text out)))))

(defun run-wpt ()
  (run '("sbcl" "--disable-debugger" "--non-interactive"
         "--eval" "(ql:quickload :closure/engine-tests :silent t)"
         "--eval" "(handler-case (progn (closure.wpt:run-wpt) (sb-ext:exit :code 0)) (error (c) (format *error-output* \"~&~A~%\" c) (sb-ext:exit :code 1)))")
       :timeout 600))

(defun run-engine-suite ()
  (log-line "running the full engine suite before push")
  (run '("sbcl" "--disable-debugger" "--non-interactive"
         "--eval" "(ql:quickload :closure/engine-tests :silent t)"
         "--eval" "(handler-case (progn (asdf:test-system :closure/engine) (sb-ext:exit :code 0)) (error (c) (format *error-output* \"~&~A~%\" c) (sb-ext:exit :code 1)))")
       :timeout 1800))

(defun excerpt (marker &optional (lines 80))
  (let* ((text (uiop:read-file-string (repo-file "src/engine/layout.lisp")))
         (all (uiop:split-string text :separator '(#\Newline)))
         (at (position-if (lambda (line) (search marker line)) all)))
    (if at
        (format nil "~{~A~%~}" (subseq all at (min (length all) (+ at lines))))
        "")))

(defun json-string (text)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for ch across text do
      (case ch
        (#\" (write-string "\\\"" out))
        (#\\ (write-string "\\\\" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        (t (write-char ch out))))
    (write-char #\" out)))

(defun as-string (body)
  (etypecase body
    (string body)
    ((vector (unsigned-byte 8))
     (sb-ext:octets-to-string body :external-format :utf-8))))

(defun server-ready-p ()
  (handler-case
      (let ((body (as-string (drakma:http-request (format nil "~A/health" *server*)
                                                  :connection-timeout 2))))
        (search "\"ok\"" body))
    (error () nil)))

(defun wait-for-server ()
  (loop until (server-ready-p)
        do (log-line "waiting for llama-server")
           (sleep 5)))

(defun tail-lines (text n)
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (format nil "~{~A~%~}" (subseq lines (max 0 (- (length lines) n))))))

(defun ask (prompt)
  (wait-for-server)
  (let* ((body (format nil "{\"messages\":[{\"role\":\"user\",\"content\":~A}],\"temperature\":0.1,\"max_tokens\":1800,\"stream\":false}"
                       (json-string prompt)))
         (raw (multiple-value-bind (payload status)
                  ;; No socket timeout. A 2,000-token prompt at this machine's
                  ;; speed can take most of an hour before the first byte.
                  (drakma:http-request (format nil "~A/v1/chat/completions" *server*)
                                       :method :post
                                       :content body
                                       :content-type "application/json"
                                       :connection-timeout nil)
                (unless (eql status 200)
                  (error "llama-server returned ~A: ~A" status (as-string payload)))
                (as-string payload)))
         (json (yason:parse raw))
         (choice (first (gethash "choices" json)))
         (message (gethash "message" choice))
         (content (gethash "content" message)))
    (or content
        (gethash "reasoning_content" message)
        "")))

(defun extract-diff (text)
  (let* ((fence (search "```" text))
         (body (if fence
                   (let* ((rest (subseq text (+ fence 3)))
                          (rest (if (and (>= (length rest) 4) (string= rest "diff" :end1 4))
                                    (subseq rest 4)
                                    rest))
                          (end (search "```" rest)))
                     (subseq rest 0 (or end (length rest))))
                   text))
         (git (search "diff --git " body))
         (dash (search "--- " body))
         (start (or git dash)))
    (unless start
      (return-from extract-diff nil))
    (let ((diff (string-trim '(#\Space #\Newline #\Tab) (subseq body start))))
      (when (> (count #\Newline diff) 220)
        (error "diff is longer than 220 lines"))
      (concatenate 'string diff #(#\Newline)))))

(defun allowed-diff-p (diff)
  (loop for line in (uiop:split-string diff :separator '(#\Newline))
        when (and (>= (length line) 11) (string= line "diff --git " :end1 11))
          do (let* ((path (car (last (uiop:split-string line))))
                    (path (if (and (>= (length path) 2) (string= path "b/" :end1 2))
                              (subseq path 2)
                              path)))
               (unless (and (>= (length path) 16)
                            (string= path "src/engine/" :end1 11)
                            (string= path ".lisp" :start1 (- (length path) 5)))
                 (error "refusing to patch ~A" path))))
  t)

(defun apply-diff (diff)
  (allowed-diff-p diff)
  (multiple-value-bind (out code)
      (run '("patch" "-p1" "--forward" "--dry-run" "--batch") :input diff :timeout 30)
    (unless (zerop code)
      (error "~A" out)))
  (multiple-value-bind (out code)
      (run '("patch" "-p1" "--forward" "--batch") :input diff :timeout 30)
    (unless (zerop code)
      (error "~A" out))
    out))

(defun backup-engine ()
  (run '("rm" "-rf" "/tmp/closure-engine-bak") :timeout 30)
  (run '("cp" "-a" "src/engine" "/tmp/closure-engine-bak") :timeout 60))

(defun restore-engine ()
  (when (probe-file *backup*)
    (run '("rm" "-rf" "src/engine") :timeout 30)
    (run '("cp" "-a" "/tmp/closure-engine-bak" "src/engine") :timeout 60)))

(defun dirty-p ()
  (multiple-value-bind (out code)
      (run '("git" "status" "--porcelain" "--" "tests/wpt.lisp" "src/engine" "closure.asd")
           :timeout 30)
    (declare (ignore code))
    (not (string= (string-trim '(#\Space #\Newline) out) ""))))

(defun commit-and-push (message)
  (run '("git" "add" "--" "tests/wpt.lisp" "closure.asd" "src/engine"
         "tools/wpt-loop/run.lisp" "tools/wpt-loop/catalog.lisp")
       :timeout 30)
  (multiple-value-bind (out code)
      (run '("git" "diff" "--cached" "--quiet") :timeout 30)
    (declare (ignore out))
    (when (zerop code)
      (log-line "nothing staged")
      (return-from commit-and-push nil)))
  (multiple-value-bind (out code)
      (run (list "git" "commit" "-m" message) :timeout 60)
    (unless (zerop code)
      (error "commit failed: ~A" out)))
  (multiple-value-bind (out code)
      (run (list "git" "push" *remote* "HEAD:master") :timeout 120)
    (unless (zerop code)
      (error "push failed: ~A" out)))
  (run '("git" "fetch" "origin") :timeout 120)
  (log-line "pushed: ~A" message))

(defun prompt-for (item failure)
  (format nil "Fix the Closure Common Lisp layout engine so this test passes.
Edit only src/engine/*.lisp. Do not change the test.
Reply with one unified diff that applies with patch -p1 from the repository root, and no other text.

Spec hint: ~A

Test:
~A

Failure:
~A
layout-absolute:
~A
shrink-to-fit branch:
~A"
          (getf item :hint)
          (getf item :lisp)
          (tail-lines failure 40)
          (excerpt "(defun layout-absolute")
          (excerpt "(when (and shrink")))

(defun main ()
  (set-git-identity)
  (let ((catalog (load-catalog))
        (state (load-state))
        (patched nil))
    (log-line "closure wpt loop starting")
    (loop while (< (getf state :index) (length catalog))
          do (let ((item (nth (getf state :index) catalog)))
               (write-suite catalog (1+ (getf state :index)))
               (log-line "case ~A/~A ~A attempt ~A"
                         (1+ (getf state :index)) (length catalog)
                         (getf item :name) (getf state :attempts))
               (multiple-value-bind (out code) (run-wpt)
                 (cond
                   ((zerop code)
                    (log-line "~A passed" (getf item :name))
                    (multiple-value-bind (suite-out suite-code) (run-engine-suite)
                      (cond
                        ((zerop suite-code)
                         (when (dirty-p)
                           (commit-and-push (getf item :message)))
                         (setf (getf state :index) (1+ (getf state :index))
                               (getf state :attempts) 0
                               patched nil)
                         (save-state state))
                        (t
                         (log-line "full engine suite failed; reverting the engine edit")
                         (log-line "~A" (tail-lines suite-out 30))
                         (when patched
                           (restore-engine)
                           (setf patched nil))
                         (incf (getf state :attempts))
                         (save-state state)
                         (when (> (getf state :attempts) 4)
                           (log-line "BLOCKED on ~A after 4 attempts" (getf item :name))
                           (return-from main 0))))))
                   (t
                    (log-line "~A" (tail-lines out 20))
                    (when (>= (getf state :attempts) 4)
                      (log-line "BLOCKED on ~A after 4 attempts" (getf item :name))
                      (return-from main 0))
                    (log-line "asking llama.cpp")
                    (handler-case
                        (let ((answer (ask (prompt-for item out))))
                          (incf (getf state :attempts))
                          (save-state state)
                          (handler-case
                              (let ((diff (extract-diff answer)))
                                (unless diff
                                  (error "no diff in the reply"))
                                (backup-engine)
                                (apply-diff diff)
                                (setf patched t)
                                (log-line "applied a diff of ~A lines" (count #\Newline diff)))
                            (error (c)
                              (log-line "patch rejected: ~A" c)
                              (log-line "~A" (subseq answer 0 (min 1500 (length answer))))
                              (restore-engine)
                              (setf patched nil))))
                      (serious-condition (c)
                        (log-line "model request failed: ~A" c)
                        (sleep 20))))))))
    (log-line "DONE all ~A conformance tests pass" (length catalog))
    0))

(when (member "--run" (uiop:command-line-arguments) :test #'string=)
  (handler-case
      (sb-ext:exit :code (main))
    (error (c)
      (log-line "loop crashed: ~A" c)
      (sb-ext:exit :code 1))))
