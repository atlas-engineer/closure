;;; Loaded by check.py from the checkout root. Run the same engine as the browser.
(require :asdf)
(asdf:load-asd (truename "closure.asd"))
(asdf:load-system :closure/engine)
(in-package :closure.engine)

(defvar *cases* nil)
(defvar *case-ids* (make-hash-table :test 'equal))

(defun add-case (id thunk)
  (when (gethash id *case-ids*) (error "Duplicate case ~A" id))
  (setf (gethash id *case-ids*) t)
  (push (cons id thunk) *cases*))

(defmacro deftest (id &body body)
  `(add-case ,id (lambda () ,@body)))

(defun test-layout (html &optional (css "") (width 320) (height 240))
  (layout-html html :width width :height height
                    :stylesheet (concatenate 'string "body{margin:0}" css)))

(defun test-box (html &optional (id "x") (css ""))
  (find-box (test-layout html css) id))

(defun call-with-pixels (html css w h fn)
  (let* ((root (layout-html html :width w :height h :stylesheet css))
         (surface (cairo-image-surface-create 0 w h))
         (cr (cairo-create surface)))
    (unwind-protect
         (progn
           (unless root (error "No layout root"))
           (paint-cr cr root w h)
           (cairo-surface-flush surface)
           (unless (zerop (cffi:foreign-funcall "cairo_status" :pointer cr :int))
             (error "Cairo paint error"))
           (funcall fn (cairo-image-surface-get-data surface)))
      (cairo-destroy cr)
      (cairo-surface-destroy surface))))

(defun compare-paint (html reference css w h match)
  ;; Cairo ARGB32 rows are 4*w bytes. Do not count two blank renderings
  ;; as evidence, or a failed render as a successful mismatch.
  (ensure-cairo)
  (let ((*viewport-width* (float w 1d0)) (*viewport-height* (float h 1d0)))
    (call-with-pixels
     html css w h
     (lambda (a)
       (call-with-pixels
        reference css w h
        (lambda (b)
          (let ((same (zerop (cffi:foreign-funcall
                              "memcmp" :pointer a :pointer b :size (* 4 w h) :int))))
            (if match
                (and same (loop for i below (* w h)
                                thereis (/= #xffffffff (cffi:mem-aref a :uint32 i))))
                (not same)))))))))

(defun same-paint (html reference &optional (css ""))
  (compare-paint html reference (concatenate 'string "body{margin:0}" css) 320 240 t))

(defun property-result (name value)
  ;; Unknown properties are preserved as :raw for round-tripping. That is
  ;; not a parsed value, and CSS-wide keywords alone don't prove support.
  (let ((expansion (expand-declaration (intern (string-upcase name) :keyword) value)))
    (cond ((null expansion) :invalid)
          ((some (lambda (pair) (and (consp (cdr pair)) (eq (cadr pair) :raw)))
                 expansion)
           :unsupported)
          (t :valid))))

(defun property-cases ()
  (with-open-file (in "tests/conformance/properties.tsv")
    (loop for line = (read-line in nil) while line do
      (destructuring-bind (name value) (uiop:split-string line :separator '(#\Tab))
        (deftest (concatenate 'string "css/parse/" name)
          (eq :valid (property-result name value)))
        (deftest (concatenate 'string "css/supports/" name)
          (and (supports-matches (format nil "(~A: ~A)" name value))
               (not (supports-matches (format nil "(~A: !)" name)))))))))

(defun check-elements ()
  (dolist (tag (split-ws (uiop:read-file-string "tests/conformance/elements.txt")))
    (let ((prefix (concatenate 'string "html/" tag)))
      (unless (or (gethash prefix *case-ids*)
                  (some (lambda (entry)
                          (uiop:string-prefix-p (concatenate 'string prefix "/") (car entry)))
                        *cases*))
        (error "No rendering case for <~A>" tag)))))

(defun wpt-cases (manifest)
  (with-open-file (in manifest)
    (let ((root (uiop:ensure-directory-pathname (read-line in))))
      (flet ((source (path)
               (uiop:read-file-string (merge-pathnames path root) :external-format :utf-8)))
        (loop for line = (read-line in nil) while line do
          (destructuring-bind (id kind a b &optional origin)
              (uiop:split-string line :separator '(#\Tab))
            (cond
              ((member kind '("valid" "invalid") :test #'equal)
               (deftest id
                 (eq (if (equal kind "valid") :valid :invalid)
                     (property-result a b))))
              ((member kind '("match" "mismatch") :test #'equal)
               ;; Read outside the case handler: a missing fixture is a
               ;; broken suite, not a new expected engine failure.
               (let ((first (merge-pathnames a root)) (second (merge-pathnames b root)))
                 (unless (and (probe-file first) (probe-file second))
                   (error "Missing WPT input for ~A" id))
                 (deftest id
                   (let ((*script-evaluator* (constantly nil)) (*navigation-enabled* nil))
                     (compare-paint (source a) (source b) "" 800 600 (equal kind "match"))))))
              (t (error "Unknown WPT case ~A ~A" id origin)))))))))

(defun run-case (id thunk)
  (handler-case
      (if (sb-ext:with-timeout 3 (funcall thunk)) "PASS" "FAIL")
    ((or sb-ext:timeout error) (e)
      (when (uiop:getenv "CLOSURE_CASE")
        (format *error-output* "~&~A: ~A~%" id e))
      "ERROR")))

(defun run-conformance ()
  (let ((wpt (uiop:getenv "CLOSURE_WPT"))
        (target (uiop:getenv "CLOSURE_CASE"))
        (*read-eval* nil))
    (if wpt
        (wpt-cases wpt)
        (progn
          (load "tests/conformance/html.lisp")
          (check-elements)
          (load "tests/conformance/css.lisp")
          (property-cases)))
    (when (and target (not (gethash target *case-ids*)))
      (error "Unknown case: ~A" target))
    (with-open-file (out (uiop:getenv "CLOSURE_RESULTS") :direction :output
                                                        :if-exists :error)
      (loop for (id . thunk) in (nreverse *cases*)
            when (or (null target) (equal target id)) do
              (format out "~A~C~A~%" id #\Tab (run-case id thunk))
              (finish-output out)))))

(run-conformance)
