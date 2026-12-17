;;; CSS 2.1 layout conformance for Closure.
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
  (format t "~&  ~A ~A~%" (if ok "ok" "FAIL") label)
  (unless ok
    (error "WPT failed: ~A" label))
  ok)

(defun lay (html)
  (closure.engine:layout-html html :width 400 :height 300
                             :stylesheet "body{margin:0;font-size:16px}"))


(defun run-wpt ()
  (format t "~&Closure WPT conformance~%")
  t)~%