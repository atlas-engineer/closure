;;; DOM built from the HTML5 parser. Layout never touches McCLIM or the old PT tree.

(in-package :closure.engine)

(defstruct dom-node
  parent
  (children nil))

(defstruct (dom-document (:include dom-node))
  (stylesheets nil)
  (keyframes nil))

(defstruct (dom-element (:include dom-node))
  (tag "")
  (id nil)
  (classes nil)
  (attrs nil)
  style
  before-style
  after-style
  first-letter-style
  placeholder-style
  details-content-style
  details-content-before-style
  details-content-after-style
  details-content-box
  shadow-root)

(defstruct (dom-text (:include dom-node))
  (text ""))

(defstruct (dom-shadow-root (:include dom-node))
  host
  (mode :open))

(defun whitespace-char-p (c)
  (and (characterp c)
       (member c '(#\space #\tab #\newline #\return #\page))))

(defun split-ws (string)
  (let ((out nil) (start nil) (n (length string)))
    (loop for i from 0 below n
          for c = (char string i)
          do (if (whitespace-char-p c)
                 (when start
                   (push (subseq string start i) out)
                   (setf start nil))
                 (unless start (setf start i))))
    (when start (push (subseq string start) out))
    (nreverse out)))

(defun whitespace-only-p (string)
  (or (null string) (every #'whitespace-char-p string)))

(defun dom-attr (el name)
  (cdr (assoc name (dom-element-attrs el) :test #'string-equal)))

(defun set-dom-attr (el name value)
  "Set or replace an attribute. VALUE is stored as a string."
  (let* ((key (string-downcase name))
         (text (if (stringp value) value (princ-to-string value)))
         (cell (assoc key (dom-element-attrs el) :test #'string-equal)))
    (if cell
        (setf (cdr cell) text)
        (push (cons key text) (dom-element-attrs el)))
    text))

(defun remove-dom-attr (el name)
  (setf (dom-element-attrs el)
        (remove name (dom-element-attrs el) :key #'car :test #'string-equal))
  nil)

(defun select-list-items (el)
  "List-select rows in source order. A group label is its own row."
  (let ((items nil))
    (labels ((walk (node)
               (dolist (child (element-children node))
                 (cond
                   ((string-equal (dom-element-tag child) "option")
                    (push (list :option child) items))
                   ((string-equal (dom-element-tag child) "optgroup")
                    (push (list :label child) items)
                    (walk child))
                   (t (walk child))))))
      (walk el))
    (nreverse items)))

(defun form-options (el)
  (let ((opts nil))
    (labels ((walk (n)
               (dolist (c (element-children n))
                 (if (string-equal (dom-element-tag c) "option")
                     (push c opts)
                     (walk c)))))
      (walk el))
    (nreverse opts)))

(defun ascii-digit-p (c)
  (and (characterp c) (char<= #\0 c #\9)))

(defun valid-floating-point-number-p (string)
  "HTML valid floating-point number: optional minus, digits, optional fraction,
and optional exponent. A leading plus, surrounding space, or leftover text fail."
  (let ((n (length string))
        (i 0))
    (labels ((peek () (and (< i n) (char string i)))
             (take () (prog1 (peek) (incf i)))
             (digits ()
               (let ((start i))
                 (loop while (ascii-digit-p (peek)) do (incf i))
                 (> i start))))
      (when (eql (peek) #\-) (take))
      (let ((whole (digits)))
        (cond
          ((eql (peek) #\.)
           (take)
           (unless (digits)
             (return-from valid-floating-point-number-p nil)))
          ((not whole)
           (return-from valid-floating-point-number-p nil))))
      (when (member (peek) '(#\e #\E))
        (take)
        (when (member (peek) '(#\+ #\-)) (take))
        (unless (digits)
          (return-from valid-floating-point-number-p nil)))
      (and (plusp n) (= i n)))))

(defun number-input-value (raw)
  "A number field keeps a valid floating-point number and otherwise is empty."
  (let ((value (or raw "")))
    (if (valid-floating-point-number-p value) value "")))

(defun html-floating-point-number (string)
  "Parse a valid HTML floating-point number to a rational, or NIL."
  (when (and (stringp string) (valid-floating-point-number-p string))
    (let ((n (length string))
          (i 0)
          (sign 1)
          (whole 0)
          (frac 0)
          (frac-digits 0)
          (exp-sign 1)
          (exponent 0))
      (when (char= (char string 0) #\-)
        (setf sign -1)
        (incf i))
      (loop while (and (< i n) (ascii-digit-p (char string i)))
            do (setf whole (+ (* whole 10)
                              (- (char-code (char string i)) (char-code #\0))))
               (incf i))
      (when (and (< i n) (char= (char string i) #\.))
        (incf i)
        (loop while (and (< i n) (ascii-digit-p (char string i)))
              do (setf frac (+ (* frac 10)
                               (- (char-code (char string i)) (char-code #\0))))
                 (incf frac-digits)
                 (incf i)))
      (when (and (< i n) (member (char string i) '(#\e #\E)))
        (incf i)
        (when (and (< i n) (member (char string i) '(#\+ #\-)))
          (when (char= (char string i) #\-)
            (setf exp-sign -1))
          (incf i))
        (loop while (< i n)
              do (setf exponent (+ (* exponent 10)
                                   (- (char-code (char string i)) (char-code #\0))))
                 (incf i)))
      (* sign
         (+ whole (/ frac (expt 10 frac-digits)))
         (expt 10 (* exp-sign exponent))))))

(defun range-minimum (el)
  "The range minimum: a valid min, otherwise 0."
  (or (html-floating-point-number (dom-attr el "min")) 0))

(defun range-maximum (el minimum)
  "The range maximum: a valid max, otherwise 100, and never below MINIMUM."
  (let ((maximum (or (html-floating-point-number (dom-attr el "max")) 100)))
    (if (< maximum minimum) minimum maximum)))

(defun range-allowed-step (el)
  "The positive step for a range, or NIL when the step is any."
  (let ((raw (dom-attr el "step")))
    (cond
      ((and raw (string-equal raw "any")) nil)
      (t (let ((step (html-floating-point-number raw)))
           (if (and step (plusp step)) step 1))))))

(defun snap-range-value (value minimum maximum step)
  "Clamp VALUE to the range and, when STEP is a number, to the nearest step.
Halfway cases round toward positive infinity. A snap past MAXIMUM falls
back to the last step that still fits."
  (let ((clamped (max minimum (min maximum value))))
    (if (null step)
        clamped
        (let* ((steps (floor (+ (/ (- clamped minimum) step) 1/2)))
               (snapped (+ minimum (* steps step))))
          (when (> snapped maximum)
            (setf snapped (+ minimum
                             (* step (floor (/ (- maximum minimum) step))))))
          (max minimum snapped)))))

(defun range-input-number (el &optional (raw (dom-attr el "value")))
  "The sanitized numeric value of a range control."
  (let* ((minimum (range-minimum el))
         (maximum (range-maximum el minimum))
         (step (range-allowed-step el))
         (parsed (html-floating-point-number raw)))
    (if parsed
        (snap-range-value parsed minimum maximum step)
        (snap-range-value (+ minimum (/ (- maximum minimum) 2))
                          minimum maximum step))))

(defun range-value-string (number)
  "Serialize a sanitized range number as a floating-point value string."
  (let ((number (rational number)))
    (if (integerp number)
        (format nil "~d" number)
        (let* ((negative (minusp number))
               (magnitude (abs number))
               (scaled magnitude)
               (places 0))
          (loop while (and (not (integerp scaled)) (< places 18))
                do (setf scaled (* scaled 10)
                         places (1+ places)))
          (if (integerp scaled)
              (let* ((digits (format nil "~d" scaled))
                     (pad (max 0 (- (1+ places) (length digits))))
                     (digits (concatenate 'string
                                          (make-string pad :initial-element #\0)
                                          digits))
                     (split (- (length digits) places))
                     (text (concatenate 'string
                                        (subseq digits 0 split)
                                        "."
                                        (string-right-trim "0" (subseq digits split)))))
                (if negative (concatenate 'string "-" text) text))
              (let* ((text (string-downcase (princ-to-string (float number 1d0))))
                     (marker (position #\d text)))
                (if marker
                    (concatenate 'string (subseq text 0 marker) "e" (subseq text (1+ marker)))
                    text)))))))

(defun range-input-value (el &optional (raw (dom-attr el "value")))
  "The sanitized value string of a range control."
  (range-value-string (range-input-number el raw)))

(defun leap-year-p (year)
  "A Gregorian leap year: divisible by 4, except centuries not divisible by 400."
  (and (zerop (mod year 4))
       (or (not (zerop (mod year 100)))
           (zerop (mod year 400)))))

(defun days-in-month (year month)
  (case month
    ((1 3 5 7 8 10 12) 31)
    ((4 6 9 11) 30)
    (2 (if (leap-year-p year) 29 28))
    (t 0)))

(defun valid-date-string-p (string)
  "HTML valid date string: year of four or more digits and year > 0, then
two-digit month and day, separated by hyphens, naming a real calendar day."
  (let ((n (length string))
        (i 0))
    (labels ((digit-at (j)
               (and (< j n) (ascii-digit-p (char string j))))
             (two-digits (j)
               (when (and (digit-at j) (digit-at (1+ j)))
                 (+ (* 10 (- (char-code (char string j)) (char-code #\0)))
                    (- (char-code (char string (1+ j))) (char-code #\0))))))
      (loop while (digit-at i) do (incf i))
      (unless (and (>= i 4)
                   (< i n)
                   (char= (char string i) #\-))
        (return-from valid-date-string-p nil))
      (let ((year (parse-integer string :end i)))
        (unless (plusp year)
          (return-from valid-date-string-p nil))
        (incf i)
        (let ((month (two-digits i)))
          (unless (and month
                       (<= 1 month 12)
                       (< (+ i 2) n)
                       (char= (char string (+ i 2)) #\-))
            (return-from valid-date-string-p nil))
          (incf i 3)
          (let ((day (two-digits i)))
            (and day
                 (= n (+ i 2))
                 (<= 1 day (days-in-month year month)))))))))

(defun date-input-value (raw)
  "A date field keeps a valid date string and otherwise is empty."
  (let ((value (or raw "")))
    (if (valid-date-string-p value) value "")))

(defun valid-month-string-p (string)
  "HTML valid month string: year of four or more digits and year > 0, then
a hyphen and a two-digit month from 01 through 12."
  (let ((n (length string))
        (i 0))
    (labels ((digit-at (j)
               (and (< j n) (ascii-digit-p (char string j))))
             (two-digits (j)
               (when (and (digit-at j) (digit-at (1+ j)))
                 (+ (* 10 (- (char-code (char string j)) (char-code #\0)))
                    (- (char-code (char string (1+ j))) (char-code #\0))))))
      (loop while (digit-at i) do (incf i))
      (unless (and (>= i 4)
                   (< i n)
                   (char= (char string i) #\-))
        (return-from valid-month-string-p nil))
      (let ((year (parse-integer string :end i)))
        (unless (plusp year)
          (return-from valid-month-string-p nil))
        (incf i)
        (let ((month (two-digits i)))
          (and month
               (= n (+ i 2))
               (<= 1 month 12)))))))

(defun month-input-value (raw)
  "A month field keeps a valid month string and otherwise is empty."
  (let ((value (or raw "")))
    (if (valid-month-string-p value) value "")))

(defun january-first-weekday (year)
  "Proleptic Gregorian weekday of January 1: 0 Sunday through 6 Saturday."
  (let ((y (1- year)))
    (mod (+ y (floor y 4) (- (floor y 100)) (floor y 400) 1) 7)))

(defun weeks-in-week-year (year)
  "ISO week-year length: 53 when January 1 is Thursday, or Wednesday in a leap year."
  (let ((jan1 (january-first-weekday year)))
    (if (or (= jan1 4)
            (and (leap-year-p year) (= jan1 3)))
        53
        52)))

(defun valid-week-string-p (string)
  "HTML valid week string: year of four or more digits and year > 0, a hyphen,
a capital W, and a two-digit week that exists in that week-year."
  (let ((n (length string))
        (i 0))
    (labels ((digit-at (j)
               (and (< j n) (ascii-digit-p (char string j))))
             (two-digits (j)
               (when (and (digit-at j) (digit-at (1+ j)))
                 (+ (* 10 (- (char-code (char string j)) (char-code #\0)))
                    (- (char-code (char string (1+ j))) (char-code #\0))))))
      (loop while (digit-at i) do (incf i))
      (unless (and (>= i 4)
                   (< (+ i 1) n)
                   (char= (char string i) #\-)
                   (char= (char string (1+ i)) #\W))
        (return-from valid-week-string-p nil))
      (let ((year (parse-integer string :end i)))
        (unless (plusp year)
          (return-from valid-week-string-p nil))
        (incf i 2)
        (let ((week (two-digits i)))
          (and week
               (= n (+ i 2))
               (<= 1 week (weeks-in-week-year year))))))))

(defun week-input-value (raw)
  "A week field keeps a valid week string and otherwise is empty."
  (let ((value (or raw "")))
    (if (valid-week-string-p value) value "")))

(defun valid-time-string-p (string)
  "HTML valid time string: two-digit hour 00-23, a colon, two-digit minute
00-59, optionally a colon and two-digit second 00-59, and optionally a dot
with one to three fractional digits."
  (let ((n (length string)))
    (labels ((digit-at (j)
               (and (< j n) (ascii-digit-p (char string j))))
             (two-digits (j)
               (when (and (digit-at j) (digit-at (1+ j)))
                 (+ (* 10 (- (char-code (char string j)) (char-code #\0)))
                    (- (char-code (char string (1+ j))) (char-code #\0))))))
      (when (and (>= n 5)
                 (char= (char string 2) #\:))
        (let ((hour (two-digits 0))
              (minute (two-digits 3)))
          (when (and hour minute (<= hour 23) (<= minute 59))
            (cond
              ((= n 5) t)
              ((and (>= n 8)
                    (char= (char string 5) #\:)
                    (let ((second (two-digits 6)))
                      (and second (<= second 59))))
               (or (= n 8)
                   (and (<= 10 n 12)
                        (char= (char string 8) #\.)
                        (loop for j from 9 below n always (digit-at j)))))
              (t nil))))))))

(defun time-input-value (raw)
  "A time field keeps a valid time string and otherwise is empty."
  (let ((value (or raw "")))
    (if (valid-time-string-p value) value "")))

(defun valid-datetime-local-string-p (string)
  "HTML valid local date and time string: a valid date string, a T or space,
and a valid time string. A timezone suffix is not part of the value."
  (let ((n (length string))
        (i 0))
    (labels ((digit-at (j)
               (and (< j n) (ascii-digit-p (char string j))))
             (two-digits (j)
               (when (and (digit-at j) (digit-at (1+ j)))
                 (+ (* 10 (- (char-code (char string j)) (char-code #\0)))
                    (- (char-code (char string (1+ j))) (char-code #\0))))))
      (loop while (digit-at i) do (incf i))
      (unless (and (>= i 4)
                   (< i n)
                   (char= (char string i) #\-))
        (return-from valid-datetime-local-string-p nil))
      (let ((year (parse-integer string :end i)))
        (unless (plusp year)
          (return-from valid-datetime-local-string-p nil))
        (incf i)
        (let ((month (two-digits i)))
          (unless (and month
                       (<= 1 month 12)
                       (< (+ i 2) n)
                       (char= (char string (+ i 2)) #\-))
            (return-from valid-datetime-local-string-p nil))
          (incf i 3)
          (let ((day (two-digits i)))
            (and day
                 (<= 1 day (days-in-month year month))
                 (< (+ i 2) n)
                 (member (char string (+ i 2)) '(#\T #\Space))
                 (valid-time-string-p (subseq string (+ i 3))))))))))

(defun datetime-local-input-value (raw)
  "A datetime-local field keeps a valid local date and time string and
otherwise is empty."
  (let ((value (or raw "")))
    (if (valid-datetime-local-string-p value) value "")))

(defun ascii-hex-digit-p (c)
  "True when C is an ASCII hexadecimal digit."
  (and (characterp c)
       (or (char<= #\0 c #\9)
           (char<= #\A c #\F)
           (char<= #\a c #\f))))

(defun valid-simple-color-p (string)
  "HTML valid simple color: # followed by six ASCII hex digits."
  (and (stringp string)
       (= (length string) 7)
       (char= (char string 0) #\#)
       (ascii-hex-digit-p (char string 1))
       (ascii-hex-digit-p (char string 2))
       (ascii-hex-digit-p (char string 3))
       (ascii-hex-digit-p (char string 4))
       (ascii-hex-digit-p (char string 5))
       (ascii-hex-digit-p (char string 6))))

(defun color-input-value (raw)
  "A color field keeps a valid simple color in lowercase ASCII and otherwise is #000000."
  (let ((value (if (stringp raw) raw "")))
    (if (valid-simple-color-p value)
        (string-downcase value)
        "#000000")))

(defun form-control-value (el)
  "The current value of a form control. Empty string when EL is not one."
  (let ((tag (and (dom-element-p el) (dom-element-tag el))))
    (cond
      ((string= tag "textarea") (dom-text-content el))
      ((string= tag "output") (dom-text-content el))
      ((string= tag "button") (or (dom-attr el "value") (dom-text-content el)))
      ((string= tag "select")
       (let ((hit (select-selected-option el)))
         (if hit (option-control-value hit) "")))
      ((string= tag "input")
       (let ((type (string-downcase (or (dom-attr el "type") "text"))))
         (cond
           ((member type '("search" "tel" "url" "email") :test #'string=)
            (let ((value (remove-if (lambda (c) (member c '(#\return #\newline)))
                                    (or (dom-attr el "value") ""))))
              (cond
                ((and (string= type "email") (dom-attr el "multiple"))
                 (format nil "~{~a~^,~}"
                         (mapcar #'trim-ws (uiop:split-string value :separator '(#\,)))))
                ((member type '("url" "email") :test #'string=) (trim-ws value))
                (t value))))
           ((string= type "number")
            (number-input-value (dom-attr el "value")))
           ((string= type "date")
            (date-input-value (dom-attr el "value")))
           ((string= type "month")
            (month-input-value (dom-attr el "value")))
           ((string= type "week")
            (week-input-value (dom-attr el "value")))
           ((string= type "time")
            (time-input-value (dom-attr el "value")))
           ((string= type "datetime-local")
            (datetime-local-input-value (dom-attr el "value")))
           ((string= type "color")
            (color-input-value (dom-attr el "value")))
           ((string= type "range")
            (range-input-value el))
           ((member type '("checkbox" "radio") :test #'string=)
            (or (dom-attr el "value") "on"))
           ((member type '("submit" "button" "reset") :test #'string=)
            (or (dom-attr el "value")
                (cond ((string= type "submit") "Submit")
                      ((string= type "reset") "Reset")
                      (t ""))))
           (t (or (dom-attr el "value") "")))))
      (t ""))))

(defun set-form-control-value (el text)
  (let ((tag (and (dom-element-p el) (dom-element-tag el))))
    (cond
      ((or (string= tag "textarea") (string= tag "button") (string= tag "output"))
       (set-element-text el text))
      ((string= tag "select")
       (set-dom-attr el "value" text)
       (dolist (o (form-options el))
         (if (or (string= text (dom-text-content o))
                 (and (dom-attr o "value") (string= text (dom-attr o "value"))))
             (set-dom-attr o "selected" "selected")
             (remove-dom-attr o "selected")))
       (update-selectedcontent el))
      ((string= tag "input")
       (let ((type (string-downcase (or (dom-attr el "type") "text"))))
         (cond
           ((member type '("checkbox" "radio") :test #'string=)
            (if (or (string= text "") (string-equal text "false") (string= text "off"))
                (remove-dom-attr el "checked")
                (progn
                  (set-dom-attr el "checked" "checked")
                  (when (string= type "radio")
                    (uncheck-radio-group-except el)))))
           ((string= type "number")
            (set-dom-attr el "value" (number-input-value text)))
           ((string= type "date")
            (set-dom-attr el "value" (date-input-value text)))
           ((string= type "month")
            (set-dom-attr el "value" (month-input-value text)))
           ((string= type "week")
            (set-dom-attr el "value" (week-input-value text)))
           ((string= type "time")
            (set-dom-attr el "value" (time-input-value text)))
           ((string= type "datetime-local")
            (set-dom-attr el "value" (datetime-local-input-value text)))
           ((string= type "color")
            (set-dom-attr el "value" (color-input-value text)))
           ((string= type "range")
            (set-dom-attr el "value" (range-input-value el text)))
           (t (set-dom-attr el "value" text))))))
    text))

(defun url-encode (string)
  "application/x-www-form-urlencoded. Space is +."
  (with-output-to-string (out)
    (flet ((emit (n) (format out "%~2,'0X" n)))
      (loop for c across (or string "")
            for code = (char-code c)
            do (cond
                 ((or (alphanumericp c) (find c "-._~")) (write-char c out))
                 ((char= c #\space) (write-char #\+ out))
                 ((< code 128) (emit code))
                 ((< code 2048)
                  (emit (logior #xc0 (ldb (byte 5 6) code)))
                  (emit (logior #x80 (ldb (byte 6 0) code))))
                 (t
                  (emit (logior #xe0 (ldb (byte 4 12) code)))
                  (emit (logior #x80 (ldb (byte 6 6) code)))
                  (emit (logior #x80 (ldb (byte 6 0) code)))))))))

(defun form-ancestor (el)
  (loop for n = el then (and n (dom-node-parent n))
        while (dom-element-p n)
        when (string-equal (dom-element-tag n) "form")
          return n))

(defun document-tree-root (node)
  "The top of NODE's tree, usually the document."
  (loop with current = node
        while (and current (dom-node-parent current))
        do (setf current (dom-node-parent current))
        finally (return current)))

(defun listed-form-owner (el)
  "The form that owns EL. A form attribute wins over an ancestor form."
  (when (dom-element-p el)
    (let ((id (dom-attr el "form")))
      (if id
          (let ((owner (find-element-by-id (document-tree-root el) id)))
            (and owner (string-equal (dom-element-tag owner) "form") owner))
          (form-ancestor el)))))

(defun radio-button-p (el)
  (and (dom-element-p el)
       (string= (dom-element-tag el) "input")
       (string= (string-downcase (or (dom-attr el "type") "text")) "radio")))

(defun radio-group-name (el)
  "Nonempty name of a radio button, or NIL when EL is not in a group."
  (let ((name (and (radio-button-p el) (dom-attr el "name"))))
    (and name (plusp (length name)) name)))

(defun same-radio-group-p (a b)
  (let ((name (radio-group-name a)))
    (and name
         (equal name (radio-group-name b))
         (eq (listed-form-owner a) (listed-form-owner b)))))

(defun uncheck-radio-group-except (el)
  "When EL is a checked named radio, uncheck every other member of its group."
  (when (and (radio-group-name el) (dom-attr el "checked"))
    (let ((root (document-tree-root el)))
      (when root
        (map-elements root
                      (lambda (other)
                        (when (and (not (eq other el))
                                   (same-radio-group-p el other))
                          (remove-dom-attr other "checked"))))))))

(defun enforce-radio-groups (root)
  "Keep the last checked radio in each name and form-owner group.
Walking backward lets that last checked member uncheck the earlier ones."
  (when root
    (let ((radios nil))
      (map-elements root (lambda (el)
                           (when (radio-button-p el)
                             (push el radios))))
      (dolist (el radios)
        (uncheck-radio-group-except el)))))

(defun subtree-radios (nodes)
  (let ((radios nil))
    (labels ((walk (node)
               (when (dom-element-p node)
                 (when (radio-button-p node)
                   (push node radios))
                 (dolist (child (dom-node-children node))
                   (walk child)))))
      (dolist (node nodes)
        (walk node)))
    (nreverse radios)))

(defun enforce-inserted-radio-groups (root inserted)
  "A radio already checked in the document stays checked.
Among newly inserted radios, the last checked member of a free group wins."
  (let ((fresh (subtree-radios inserted)))
    (dolist (el fresh)
      (when (and (radio-group-name el) (dom-attr el "checked"))
        (let ((held nil))
          (map-elements root
                        (lambda (other)
                          (when (and (not (member other fresh))
                                     (same-radio-group-p el other)
                                     (dom-attr other "checked"))
                            (setf held t))))
          (if held
              (remove-dom-attr el "checked")
              (uncheck-radio-group-except el)))))))

(defun submit-control-p (el)
  (and (dom-element-p el)
       (let ((tag (string-downcase (dom-element-tag el)))
             (type (string-downcase (or (dom-attr el "type") ""))))
         (or (and (string= tag "button")
                  (not (member (if (plusp (length type)) type "submit")
                               '("button" "reset") :test #'string=)))
             (and (string= tag "input")
                  (member type '("submit" "image") :test #'string=))))))

(defun submittable-control-p (el)
  (and (dom-element-p el)
       (member (dom-element-tag el) '("input" "select" "textarea" "button")
               :test #'string-equal)))

(defun form-controls (form)
  "Listed submittable controls owned by FORM, in tree order."
  (let ((out nil)
        (root (or (document-tree-root form) form)))
    (map-elements root
                  (lambda (el)
                    (when (and (submittable-control-p el)
                               (eq (listed-form-owner el) form))
                      (push el out))))
    (nreverse out)))

(defun first-legend-child (fieldset)
  (find-if (lambda (child)
             (and (dom-element-p child)
                  (string-equal (dom-element-tag child) "legend")))
           (dom-node-children fieldset)))

(defun submission-disabled-p (el)
  "A control is disabled for submission by its own attribute or a disabled fieldset."
  (or (dom-attr el "disabled")
      (loop for node = (dom-node-parent el) then (dom-node-parent node)
            while (dom-element-p node)
            thereis (and (string-equal (dom-element-tag node) "fieldset")
                         (dom-attr node "disabled")
                         (let ((legend (first-legend-child node)))
                           (not (and legend
                                     (loop for up = el then (dom-node-parent up)
                                           while (and up (not (eq up node)))
                                           thereis (eq up legend)))))))))

(defun option-disabled-p (option)
  "An option is disabled by its own attribute or by a disabled parent optgroup."
  (or (dom-attr option "disabled")
      (let ((parent (dom-node-parent option)))
        (and (dom-element-p parent)
             (string-equal (dom-element-tag parent) "optgroup")
             (dom-attr parent "disabled")))))

(defun option-submission-disabled-p (option)
  (option-disabled-p option))

(defun control-successful-p (el submit)
  (let ((tag (string-downcase (dom-element-tag el)))
        (type (string-downcase (or (dom-attr el "type") "")))
        (name (dom-attr el "name")))
    (cond
      ((or (null name) (zerop (length name)) (submission-disabled-p el)) nil)
      ((and (string= tag "input") (member type '("checkbox" "radio") :test #'string=))
       (not (null (dom-attr el "checked"))))
      ((and (string= tag "input") (member type '("submit" "image") :test #'string=))
       (eq el submit))
      ((and (string= tag "input") (member type '("button" "reset") :test #'string=))
       nil)
      ((string= tag "button")
       (and (eq el submit)
            (not (member (if (plusp (length type)) type "submit")
                         '("button" "reset") :test #'string=))))
      (t t))))

(defun form-query (form submit)
  (with-output-to-string (out)
    (let ((first t))
      (flet ((emit (name value)
               (unless first (write-char #\& out))
               (setf first nil)
               (write-string (url-encode name) out)
               (write-char #\= out)
               (write-string (url-encode value) out)))
        (dolist (el (form-controls form))
          (when (control-successful-p el submit)
            (let* ((tag (string-downcase (dom-element-tag el)))
                   (type (string-downcase (or (dom-attr el "type") "")))
                   (name (dom-attr el "name")))
              (cond
                ((and (string= tag "input") (string= type "image"))
                 (emit (concatenate 'string name ".x") "0")
                 (emit (concatenate 'string name ".y") "0")
                 (let ((value (dom-attr el "value")))
                   (when (and value (plusp (length value)))
                     (emit name value))))
                ((string= tag "select")
                 (if (dom-attr el "multiple")
                     (dolist (option (form-options el))
                       (when (and (option-selected-p option)
                                  (not (option-submission-disabled-p option)))
                         (emit name (option-control-value option))))
                     (let ((option (select-selected-option el)))
                       (when (and option (not (option-submission-disabled-p option)))
                         (emit name (option-control-value option))))))
                ((string= tag "button")
                 (emit name (or (dom-attr el "value") "")))
                (t
                 (emit name (form-control-value el)))))))))))

(defun form-method (form)
  (if (string-equal (or (dom-attr form "method") "get") "post")
      :post
      :get))

(defun form-request (form submit base)
  "Returns the method, the request URL, and the body. POST carries the query in the body."
  (if (eq (form-method form) :post)
      (let* ((action (dom-attr form "action"))
             (abs (if (and action (plusp (length action)))
                      (or (resolve-url action base) action)
                      (or base "")))
             (hash (position #\# abs)))
        (values :post (subseq abs 0 (or hash (length abs))) (form-query form submit)))
      (values :get (form-action-url form submit base) "")))

(defun form-action-url (form submit base)
  "Absolute GET URL for FORM, including the encoded query."
  (let* ((action (dom-attr form "action"))
         (abs (if (and action (plusp (length action)))
                  (or (resolve-url action base) action)
                  (or base "")))
         (query (form-query form submit))
         (hash (position #\# abs))
         (body (subseq abs 0 (or hash (length abs))))
         (frag (if hash (subseq abs hash) "")))
    (if (plusp (length query))
        (concatenate 'string body (if (position #\? body) "&" "?") query frag)
        abs)))

(defun select-list-rows (el)
  "Visible rows when SELECT is a list, or NIL for a dropdown."
  (when (and (dom-element-p el) (string= (dom-element-tag el) "select"))
    (let* ((raw (dom-attr el "size"))
           (n (and raw (ignore-errors (parse-integer raw :junk-allowed t)))))
      (cond
        ((and n (> n 1)) n)
        ((dom-attr el "multiple") 4)
        (t nil)))))

(defun input-supports-placeholder-p (el)
  "The placeholder attribute applies to text-like inputs. Unknown types are text."
  (let ((type (string-downcase (or (dom-attr el "type") "text"))))
    (not (member type '("hidden" "button" "submit" "reset" "image" "checkbox" "radio"
                        "file" "range" "color" "date" "month" "week" "time"
                        "datetime-local")
                 :test #'string=))))

(defun placeholder-shown-p (el)
  "True when a supporting field is showing its placeholder: the attribute is
present and the control's value is empty. Whitespace in a textarea is a value."
  (when (and (dom-element-p el)
             (dom-attr el "placeholder"))
    (let ((tag (dom-element-tag el)))
      (cond
        ((string= tag "textarea")
         (zerop (length (form-control-value el))))
        ((string= tag "input")
         (and (input-supports-placeholder-p el)
              (zerop (length (form-control-value el)))))
        (t nil)))))

(defun html-date-parts (string)
  "Year, month, and day of a valid date string, or NIL."
  (when (and (stringp string) (valid-date-string-p string))
    (let ((dash (position #\- string)))
      (list (parse-integer string :end dash)
            (parse-integer string :start (1+ dash) :end (+ dash 3))
            (parse-integer string :start (+ dash 4))))))

(defun html-month-parts (string)
  "Year and month of a valid month string, or NIL."
  (when (and (stringp string) (valid-month-string-p string))
    (let ((dash (position #\- string)))
      (list (parse-integer string :end dash)
            (parse-integer string :start (1+ dash))))))

(defun html-week-parts (string)
  "Week-year and week of a valid week string, or NIL."
  (when (and (stringp string) (valid-week-string-p string))
    (let ((dash (position #\- string)))
      (list (parse-integer string :end dash)
            (parse-integer string :start (+ dash 2))))))

(defun html-time-milliseconds (string)
  "Milliseconds after midnight for a valid time string, or NIL."
  (when (and (stringp string) (valid-time-string-p string))
    (let* ((hour (parse-integer string :end 2))
           (minute (parse-integer string :start 3 :end 5))
           (second (if (>= (length string) 8)
                       (parse-integer string :start 6 :end 8)
                       0))
           (fraction (if (>= (length string) 10)
                         (let* ((digits (subseq string 9))
                                (n (parse-integer digits)))
                           (* n (expt 10 (- 3 (length digits)))))
                         0)))
      (+ (* (+ (* (+ (* hour 60) minute) 60) second) 1000) fraction))))

(defun html-datetime-local-parts (string)
  "Date parts plus milliseconds for a valid local date and time, or NIL."
  (when (and (stringp string) (valid-datetime-local-string-p string))
    (let* ((sep (or (position #\T string) (position #\Space string)))
           (date (html-date-parts (subseq string 0 sep)))
           (time (html-time-milliseconds (subseq string (1+ sep)))))
      (append date (list time)))))

(defun html-range-comparable (type string)
  "A comparable min, max, or value for TYPE, or NIL when STRING is invalid."
  (cond
    ((member type '("number" "range") :test #'string=)
     (html-floating-point-number string))
    ((string= type "date") (html-date-parts string))
    ((string= type "month") (html-month-parts string))
    ((string= type "week") (html-week-parts string))
    ((string= type "time") (html-time-milliseconds string))
    ((string= type "datetime-local") (html-datetime-local-parts string))
    (t nil)))

(defun range-comparable< (a b)
  "True when comparable range value A is strictly before B."
  (cond
    ((and (numberp a) (numberp b)) (< a b))
    ((and (consp a) (consp b))
     (loop for left in a
           for right in b
           do (cond ((< left right) (return t))
                    ((> left right) (return nil)))
           finally (return nil)))
    (t nil)))

(defun input-range-type (el)
  "The input type when EL has HTML range limitations, otherwise NIL."
  (when (and (dom-element-p el) (string-equal (dom-element-tag el) "input"))
    (let ((type (string-downcase (or (dom-attr el "type") "text"))))
      (when (member type '("number" "range" "date" "month" "week" "time"
                           "datetime-local")
                    :test #'string=)
        type))))

(defun input-range-bounds (el type)
  "Comparable minimum and maximum for EL. RANGE always has both limits."
  (if (string= type "range")
      (let* ((minimum (range-minimum el))
             (maximum (range-maximum el minimum)))
        (values minimum maximum))
      (values (html-range-comparable type (dom-attr el "min"))
              (html-range-comparable type (dom-attr el "max")))))

(defun input-value-out-of-range-p (el)
  "True when EL has range limitations, a non-empty value, and that value sits
outside min/max. Date and time types wrap when the minimum is after the maximum."
  (let ((type (input-range-type el)))
    (when type
      (multiple-value-bind (minimum maximum) (input-range-bounds el type)
        (when (or minimum maximum)
          (let* ((raw (form-control-value el))
                 (value (and (plusp (length raw))
                             (html-range-comparable type raw))))
            (when value
              (let ((reversed (and (member type '("date" "month" "week" "time"
                                                  "datetime-local")
                                           :test #'string=)
                                   minimum maximum
                                   (range-comparable< maximum minimum)))
                    (under (and minimum (range-comparable< value minimum)))
                    (over (and maximum (range-comparable< maximum value))))
                (if reversed
                    (and under over)
                    (or under over))))))))))

(defun input-type-name (el)
  "Lowercased input type, defaulting to text."
  (string-downcase (or (dom-attr el "type") "text")))

(defun js-space-p (c)
  "JavaScript \\s: ASCII whitespace plus Unicode space separators."
  (let ((code (and (characterp c) (char-code c))))
    (and code
         (or (member c '(#\tab #\newline #\return #\page #\space))
             (member code '(#x0b #xa0 #xfeff #x1680 #x2028 #x2029
                            #x202f #x205f #x3000))
             (<= #x2000 code #x200a)))))

(defun js-word-p (c)
  "JavaScript \\w: ASCII letters, digits, and underscore."
  (and (characterp c)
       (or (ascii-digit-p c)
           (char= c #\_)
           (char<= #\A c #\Z)
           (char<= #\a c #\z))))

(defun js-line-terminator-p (c)
  (and (characterp c)
       (member (char-code c) '(10 13 #x2028 #x2029))))

(defun regex-syntax-error ()
  (throw 'regex-syntax nil))

(defun compile-js-regex (pattern)
  "Compile PATTERN as a JavaScript regular expression with the u flag.
Return a matcher node, or NIL when PATTERN is not a valid Unicode pattern."
  (when (stringp pattern)
    (catch 'regex-syntax
      (let ((n (length pattern))
            (i 0)
            (captures 0))
        (labels
            ((peek () (and (< i n) (char pattern i)))
             (take ()
               (prog1 (peek)
                 (when (peek) (incf i))))
             (hex-value (c)
               (or (digit-char-p c 16) (regex-syntax-error)))
             (read-hex (count)
               (let ((value 0))
                 (dotimes (_ count value)
                   (let ((c (take)))
                     (unless c (regex-syntax-error))
                     (setf value (+ (* value 16) (hex-value c)))))))
             (read-braced-hex ()
               (let ((value 0) (digits 0))
                 (loop for c = (take)
                       do (cond
                            ((null c) (regex-syntax-error))
                            ((char= c #\})
                             (when (zerop digits) (regex-syntax-error))
                             (return value))
                            (t
                             (incf digits)
                             (when (> digits 6) (regex-syntax-error))
                             (setf value (+ (* value 16) (hex-value c))))))))
             (code-character (code)
               (or (and (<= 0 code #x10ffff) (code-char code))
                   (regex-syntax-error)))
             (control-escape (letter)
               (code-character (logand (char-code (char-upcase letter)) #x1f)))
             (parse-escape-atom (&optional in-class)
               (let ((c (take)))
                 (unless c (regex-syntax-error))
                 (cond
                   ((char= c #\d) :d)
                   ((char= c #\D) :D)
                   ((char= c #\w) :w)
                   ((char= c #\W) :W)
                   ((char= c #\s) :s)
                   ((char= c #\S) :S)
                   ((char= c #\n) #\newline)
                   ((char= c #\r) #\return)
                   ((char= c #\t) #\tab)
                   ((char= c #\f) #\page)
                   ((char= c #\v) (code-char #x0b))
                   ((char= c #\0)
                    (when (ascii-digit-p (peek)) (regex-syntax-error))
                    (code-char 0))
                   ((char= c #\x) (code-character (read-hex 2)))
                   ((char= c #\u)
                    (if (eql (peek) #\{)
                        (progn (take) (code-character (read-braced-hex)))
                        (code-character (read-hex 4))))
                   ((char= c #\c)
                    (let ((letter (take)))
                      (unless (and letter (alpha-char-p letter)
                                   (< (char-code letter) 128))
                        (regex-syntax-error))
                      (control-escape letter)))
                   ((and (not in-class) (member c '(#\b #\B)))
                    (list :boundary (char= c #\B)))
                   ((digit-char-p c)
                    (regex-syntax-error))
                   ((member c '(#\k #\p #\P))
                    (regex-syntax-error))
                   (t c))))
             (class-item (atom)
               (cond
                 ((characterp atom) atom)
                 ((member atom '(:d :D :w :W :s :S)) atom)
                 (t (regex-syntax-error))))
             (parse-class ()
               (let ((negated (when (eql (peek) #\^) (take) t))
                     (items nil)
                     (first t))
                 (loop
                   (let ((c (peek)))
                     (unless c (regex-syntax-error))
                     (when (and (char= c #\]) (not first))
                       (take)
                       (return))
                     (setf first nil)
                     (let ((start (if (char= c #\\)
                                      (progn (take) (class-item (parse-escape-atom t)))
                                      (progn (take) c))))
                       (if (and (characterp start)
                                (eql (peek) #\-)
                                (not (eql (char pattern (min (1+ i) (1- n))) #\]))
                                (< (1+ i) n)
                                (not (char= (char pattern (1+ i)) #\])))
                           (progn
                             (take)
                             (let ((end (if (eql (peek) #\\)
                                            (progn (take)
                                                   (class-item (parse-escape-atom t)))
                                            (take))))
                               (unless (characterp end) (regex-syntax-error))
                               (when (char> start end) (regex-syntax-error))
                               (push (list :range start end) items)))
                           (push start items)))))
                 (list :class negated (nreverse items))))
             (parse-quantifier-bounds ()
               (unless (eql (peek) #\{) (return-from parse-quantifier-bounds nil))
               (let ((save i))
                 (take)
                 (unless (ascii-digit-p (peek))
                   (setf i save)
                   (regex-syntax-error))
                 (let ((min 0) (max nil) (comma nil))
                   (loop while (ascii-digit-p (peek))
                         do (setf min (+ (* min 10) (digit-char-p (take)))))
                   (when (eql (peek) #\,)
                     (setf comma t)
                     (take)
                     (when (ascii-digit-p (peek))
                       (setf max 0)
                       (loop while (ascii-digit-p (peek))
                             do (setf max (+ (* max 10) (digit-char-p (take)))))))
                   (unless (eql (take) #\}) (regex-syntax-error))
                   (unless comma (setf max min))
                   (when (and max (< max min)) (regex-syntax-error))
                   (list min max))))
             (parse-atom ()
               (let ((c (peek)))
                 (unless c (regex-syntax-error))
                 (cond
                   ((char= c #\()
                    (take)
                    (cond
                      ((eql (peek) #\?)
                       (take)
                       (let ((kind (take)))
                         (cond
                           ((eql kind #\:)
                            (prog1 (parse-alt) (unless (eql (take) #\)) (regex-syntax-error))))
                           ((eql kind #\=)
                            (prog1 (list :lookahead (parse-alt) t)
                              (unless (eql (take) #\)) (regex-syntax-error))))
                           ((eql kind #\!)
                            (prog1 (list :lookahead (parse-alt) nil)
                              (unless (eql (take) #\)) (regex-syntax-error))))
                           ((eql kind #\<)
                            (let ((next (take)))
                              (cond
                                ((eql next #\=)
                                 (prog1 (list :lookbehind (parse-alt) t)
                                   (unless (eql (take) #\)) (regex-syntax-error))))
                                ((eql next #\!)
                                 (prog1 (list :lookbehind (parse-alt) nil)
                                   (unless (eql (take) #\)) (regex-syntax-error))))
                                (t
                                 (loop until (eql (peek) #\>)
                                       do (unless (take) (regex-syntax-error)))
                                 (take)
                                 (incf captures)
                                 (prog1 (list :group captures (parse-alt))
                                   (unless (eql (take) #\)) (regex-syntax-error)))))))
                           (t (regex-syntax-error)))))
                      (t
                       (incf captures)
                       (prog1 (list :group captures (parse-alt))
                         (unless (eql (take) #\)) (regex-syntax-error))))))
                   ((char= c #\[) (take) (parse-class))
                   ((char= c #\.) (take) '(:any))
                   ((char= c #\^) (take) '(:bol))
                   ((char= c #\$) (take) '(:eol))
                   ((char= c #\\)
                    (take)
                    (let ((atom (parse-escape-atom)))
                      (cond ((characterp atom) (list :char atom))
                            ((consp atom) atom)
                            (t (list atom)))))
                   ((member c '(#\) #\|)) (regex-syntax-error))
                   ((member c '(#\* #\+ #\?)) (regex-syntax-error))
                   ((member c '(#\{ #\} #\])) (regex-syntax-error))
                   (t (take) (list :char c)))))
             (parse-repeat ()
               (let ((atom (parse-atom))
                     (bounds nil)
                     (greedy t))
                 (cond
                   ((eql (peek) #\*) (take) (setf bounds '(0 nil)))
                   ((eql (peek) #\+) (take) (setf bounds '(1 nil)))
                   ((eql (peek) #\?) (take) (setf bounds '(0 1)))
                   ((eql (peek) #\{) (setf bounds (parse-quantifier-bounds))))
                 (when (and bounds (eql (peek) #\?))
                   (take)
                   (setf greedy nil))
                 (if bounds
                     (list :repeat atom (first bounds) (second bounds) greedy)
                     atom)))
             (parse-concat ()
               (let ((parts nil))
                 (loop while (and (peek) (not (member (peek) '(#\| #\)))))
                       do (push (parse-repeat) parts))
                 (list :seq (nreverse parts))))
             (parse-alt ()
               (let ((alts (list (parse-concat))))
                 (loop while (eql (peek) #\|)
                       do (take)
                          (push (parse-concat) alts))
                 (if (cdr alts)
                     (list :alt (nreverse alts))
                     (first alts)))))
          (let ((node (parse-alt)))
            (unless (= i n) (regex-syntax-error))
            (list node captures)))))))

(defun regex-class-p (class c)
  (destructuring-bind (negated items) (cdr class)
    (let ((hit (some (lambda (item)
                       (cond
                         ((characterp item) (char= item c))
                         ((eq item :d) (ascii-digit-p c))
                         ((eq item :D) (not (ascii-digit-p c)))
                         ((eq item :w) (js-word-p c))
                         ((eq item :W) (not (js-word-p c)))
                         ((eq item :s) (js-space-p c))
                         ((eq item :S) (not (js-space-p c)))
                         ((and (consp item) (eq (car item) :range))
                          (char<= (second item) c (third item)))))
                     items)))
      (if negated (not hit) hit))))

(defun regex-match (node string pos captures k)
  "Match NODE at POS, then call K with the position after the match."
  (when (<= 0 pos (length string))
    (cond
      ((null node) (funcall k pos))
      ((eq (car node) :char)
       (and (< pos (length string))
            (char= (char string pos) (second node))
            (funcall k (1+ pos))))
      ((eq (car node) :any)
       (and (< pos (length string))
            (not (js-line-terminator-p (char string pos)))
            (funcall k (1+ pos))))
      ((eq (car node) :class)
       (and (< pos (length string))
            (regex-class-p node (char string pos))
            (funcall k (1+ pos))))
      ((member (car node) '(:d :D :w :W :s :S))
       (and (< pos (length string))
            (regex-class-p (list :class nil (list (car node))) (char string pos))
            (funcall k (1+ pos))))
      ((eq (car node) :bol) (and (zerop pos) (funcall k pos)))
      ((eq (car node) :eol) (and (= pos (length string)) (funcall k pos)))
      ((eq (car node) :boundary)
       (let* ((before (and (plusp pos) (js-word-p (char string (1- pos)))))
              (after (and (< pos (length string)) (js-word-p (char string pos))))
              (boundary (not (eq (not before) (not after)))))
         (and (if (second node) (not boundary) boundary)
              (funcall k pos))))
      ((eq (car node) :seq)
       (labels ((walk (nodes at)
                  (if (null nodes)
                      (funcall k at)
                      (regex-match (car nodes) string at captures
                                   (lambda (next) (walk (cdr nodes) next))))))
         (walk (second node) pos)))
      ((eq (car node) :alt)
       (some (lambda (alt) (regex-match alt string pos captures k))
             (second node)))
      ((eq (car node) :group)
       (let ((index (second node)))
         (regex-match (third node) string pos captures
                      (lambda (next)
                        (let ((old (aref captures index)))
                          (setf (aref captures index) (cons pos next))
                          (or (funcall k next)
                              (progn (setf (aref captures index) old) nil)))))))
      ((eq (car node) :lookahead)
       (let ((ok (regex-match (second node) string pos captures (lambda (next) next))))
         (and (if (third node) ok (not ok))
              (funcall k pos))))
      ((eq (car node) :lookbehind)
       (let ((ok (loop for start from 0 to pos
                       thereis (regex-match (second node) string start captures
                                            (lambda (next) (= next pos))))))
         (and (if (third node) ok (not ok))
              (funcall k pos))))
      ((eq (car node) :repeat)
       (destructuring-bind (atom min max greedy) (cdr node)
         (labels ((continue-from (count at)
                    (let ((more (or (null max) (< count max))))
                      (if greedy
                          (or (and more
                                   (regex-match atom string at captures
                                                (lambda (next)
                                                  (and (> next at)
                                                       (continue-from (1+ count) next)))))
                              (and (>= count min) (funcall k at)))
                          (or (and (>= count min) (funcall k at))
                              (and more
                                   (regex-match atom string at captures
                                                (lambda (next)
                                                  (and (> next at)
                                                       (continue-from (1+ count) next))))))))))
           (continue-from 0 pos))))
      (t nil))))

(defun regex-full-match-p (compiled value)
  "True when VALUE matches the compiled pattern from start to end."
  (when compiled
    (let* ((node (first compiled))
           (captures (make-array (1+ (second compiled)) :initial-element nil)))
      (and (regex-match node value 0 captures
                        (lambda (pos) (= pos (length value))))
           t))))

(defun valid-email-address-p (string)
  "HTML valid email address: local part, @, and a dotted or simple domain."
  (when (and (stringp string) (plusp (length string)))
    (let* ((at (position #\@ string))
           (local (and at (subseq string 0 at)))
           (domain (and at (subseq string (1+ at)))))
      (and at
           (plusp (length local))
           (plusp (length domain))
           (every (lambda (c)
                    (or (ascii-digit-p c)
                        (char<= #\A c #\Z)
                        (char<= #\a c #\z)
                        (find c ".!#$%&'*+/=?^_`{|}~-")))
                  local)
           (loop with start = 0
                 with n = (length domain)
                 for i from 0 to n
                 always (cond
                          ((or (= i n) (char= (char domain i) #\.))
                           (let ((label (subseq domain start i)))
                             (setf start (1+ i))
                             (and (plusp (length label))
                                  (<= (length label) 63)
                                  (ascii-alphanumeric-p (char label 0))
                                  (ascii-alphanumeric-p (char label (1- (length label))))
                                  (every (lambda (c)
                                           (or (ascii-alphanumeric-p c) (char= c #\-)))
                                         label))))
                          (t t)))))))

(defun ascii-alphanumeric-p (c)
  (or (ascii-digit-p c)
      (char<= #\A c #\Z)
      (char<= #\a c #\z)))

(defun url-scheme-end (string)
  "Index of the colon after a valid URL scheme, or NIL."
  (let ((n (length string)))
    (when (and (plusp n) (alpha-char-p (char string 0))
               (< (char-code (char string 0)) 128))
      (loop for i from 1 below n
            for c = (char string i)
            do (cond
                 ((char= c #\:) (return i))
                 ((not (or (ascii-alphanumeric-p c)
                           (member c '(#\+ #\- #\.))))
                  (return nil)))))))

(defun valid-absolute-url-p (string)
  "True when STRING is an absolute URL the HTML URL parser can accept."
  (when (and (stringp string) (plusp (length string)))
    (let ((colon (url-scheme-end string)))
      (when colon
        (let* ((scheme (string-downcase (subseq string 0 colon)))
               (rest (subseq string (1+ colon)))
               (special (member scheme '("ftp" "file" "http" "https" "ws" "wss")
                                :test #'string=)))
          (cond
            ((and special (uiop:string-prefix-p "//" rest))
             (let* ((after (subseq rest 2))
                    (slash (position #\/ after))
                    (auth (if slash (subseq after 0 slash) after))
                    (host (let ((at (position #\@ auth :from-end t)))
                            (if at (subseq auth (1+ at)) auth))))
               (and (or (string= scheme "file") (plusp (length host)))
                    (not (find #\[ host))
                    (not (find #\space string)))))
            ((plusp (length rest)) t)
            (t (not special))))))))

(defun input-supports-pattern-p (el)
  "The pattern attribute applies to text-like inputs except number."
  (member (input-type-name el)
          '("text" "search" "url" "tel" "email" "password")
          :test #'string=))

(defun split-email-values (value)
  (mapcar #'trim-ws (uiop:split-string value :separator '(#\,))))

(defun input-pattern-mismatch-p (el)
  "True when a non-empty supporting value fails the compiled pattern."
  (let ((pattern (dom-attr el "pattern")))
    (when (and pattern (input-supports-pattern-p el))
      (let ((compiled (compile-js-regex pattern))
            (value (form-control-value el)))
        (when compiled
          (if (and (string= (input-type-name el) "email")
                   (dom-attr el "multiple"))
              (some (lambda (part)
                      (and (plusp (length part))
                           (not (regex-full-match-p compiled part))))
                    (split-email-values value))
              (and (plusp (length value))
                   (not (regex-full-match-p compiled value)))))))))

(defun input-type-mismatch-p (el)
  "True when an email or URL value is not empty and not valid for its type."
  (let ((type (input-type-name el))
        (value (form-control-value el)))
    (cond
      ((zerop (length value)) nil)
      ((string= type "email")
       (if (dom-attr el "multiple")
           (some (lambda (part) (not (valid-email-address-p part)))
                 (split-email-values value))
           (not (valid-email-address-p value))))
      ((string= type "url") (not (valid-absolute-url-p value)))
      (t nil))))

(defun option-control-value (option)
  (or (dom-attr option "value") (dom-text-content option)))

(defun option-label (option)
  "The text an option shows. A nonempty label attribute wins over the option text."
  (let ((label (dom-attr option "label")))
    (if (and label (plusp (length label)))
        label
        (dom-text-content option))))

(defun option-select (option)
  "The select that owns OPTION, including through an optgroup."
  (loop for node = (and (dom-element-p option) (dom-node-parent option))
          then (dom-node-parent node)
        while (dom-element-p node)
        when (string-equal (dom-element-tag node) "select")
          return node))

(defun select-selected-option (select)
  "The option a select currently shows. A single-select keeps the last selected option.
When nothing is selected, a single-select uses the first option that is not disabled."
  (when (and (dom-element-p select) (string-equal (dom-element-tag select) "select"))
    (let ((opts (form-options select)))
      (or (find-if (lambda (option) (dom-attr option "selected"))
                   opts
                   :from-end (not (dom-attr select "multiple")))
          (unless (dom-attr select "multiple")
            (find-if-not #'option-disabled-p opts))))))

(defun clone-dom-node (node parent)
  "Deep-copy NODE under PARENT. Styles are left unset for the next cascade."
  (cond
    ((dom-text-p node)
     (make-dom-text :parent parent :text (dom-text-text node)))
    ((dom-element-p node)
     (let ((el (make-dom-element
                :parent parent
                :tag (dom-element-tag node)
                :id (dom-element-id node)
                :classes (copy-list (dom-element-classes node))
                :attrs (mapcar (lambda (pair) (cons (car pair) (cdr pair)))
                               (dom-element-attrs node)))))
       (setf (dom-node-children el)
             (mapcar (lambda (child) (clone-dom-node child el))
                     (dom-node-children node)))
       el))))

(defun select-selectedcontent (select)
  "The selectedcontent descendant of SELECT, or NIL."
  (and (dom-element-p select)
       (string-equal (dom-element-tag select) "select")
       (find-element select "selectedcontent")))

(defun update-selectedcontent (select)
  "Replace SELECT's selectedcontent children with a clone of the chosen option."
  (let ((host (select-selectedcontent select)))
    (when host
      (let ((option (select-selected-option select)))
        (setf (dom-node-children host)
              (if option
                  (mapcar (lambda (child) (clone-dom-node child host))
                          (dom-node-children option))
                  nil))))))

(defun update-document-selectedcontent (root)
  "Refresh every selectedcontent under ROOT."
  (when root
    (map-elements root
                  (lambda (el)
                    (when (string-equal (dom-element-tag el) "select")
                      (update-selectedcontent el))))))

(defun option-selected-p (option)
  "HTML selectedness: a single-select keeps only its chosen option selected."
  (and (dom-element-p option)
       (string-equal (dom-element-tag option) "option")
       (let ((select (option-select option)))
         (cond
           ((null select) (and (dom-attr option "selected") t))
           ((dom-attr select "multiple") (and (dom-attr option "selected") t))
           (t (eq option (select-selected-option select)))))))

(defun select-placeholder-option (select)
  "The first empty option of a required dropdown, or NIL."
  (when (and (dom-attr select "required")
             (not (dom-attr select "multiple"))
             (not (select-list-rows select)))
    (let ((first (first (form-options select))))
      (when (and first (zerop (length (option-control-value first))))
        first))))

(defun radio-group-checked-p (el)
  (or (dom-attr el "checked")
      (let ((root (document-tree-root el)))
        (and root
             (let ((found nil))
               (map-elements root
                             (lambda (other)
                               (when (and (not (eq other el))
                                          (same-radio-group-p el other)
                                          (dom-attr other "checked"))
                                 (setf found t))))
               found)))))

(defun control-value-missing-p (el)
  "HTML valueMissing: a required control whose value is absent."
  (when (dom-attr el "required")
    (let ((tag (dom-element-tag el)))
      (cond
        ((string-equal tag "textarea")
         (zerop (length (form-control-value el))))
        ((string-equal tag "select")
         (let ((selected (select-selected-option el)))
           (or (null selected)
               (eq selected (select-placeholder-option el))
               (and (dom-attr el "multiple")
                    (notany (lambda (option) (dom-attr option "selected"))
                            (form-options el))))))
        ((string-equal tag "input")
         (let ((type (input-type-name el)))
           (cond
             ((member type '("hidden" "button" "submit" "reset" "image"
                             "range" "color")
                      :test #'string=)
              nil)
             ((string= type "checkbox") (not (dom-attr el "checked")))
             ((string= type "radio")
              (and (not (dom-attr el "checked"))
                   (not (radio-group-checked-p el))))
             ((string= type "file") (zerop (length (or (dom-attr el "value") ""))))
             (t (zerop (length (form-control-value el)))))))
        (t nil)))))

(defun date-ordinal (year month day)
  "Days since 1970-01-01 for a civil date."
  (let* ((y (- year (if (<= month 2) 1 0)))
         (era (floor (if (>= y 0) y (- y 399)) 400))
         (yoe (- y (* era 400)))
         (doy (+ (floor (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5)
                 (1- day)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (- (+ (* era 146097) doe) 719468)))

(defun week-ordinal (year week)
  "Days since 1970-01-01 for the Monday of an ISO week."
  (let* ((jan4 (date-ordinal year 1 4))
         (dow (mod (+ jan4 3) 7)))
    (+ (- jan4 dow) (* 7 (1- week)))))

(defun input-step-scalar (type string)
  "A numeric step position for TYPE and STRING, or NIL."
  (cond
    ((member type '("number" "range") :test #'string=)
     (html-floating-point-number string))
    ((string= type "date")
     (let ((parts (html-date-parts string)))
       (and parts (apply #'date-ordinal parts))))
    ((string= type "month")
     (let ((parts (html-month-parts string)))
       (and parts (+ (* (first parts) 12) (second parts)))))
    ((string= type "week")
     (let ((parts (html-week-parts string)))
       (and parts (week-ordinal (first parts) (second parts)))))
    ((string= type "time")
     (html-time-milliseconds string))
    ((string= type "datetime-local")
     (let ((parts (html-datetime-local-parts string)))
       (and parts
            (+ (* (date-ordinal (first parts) (second parts) (third parts))
                  86400000)
               (fourth parts)))))
    (t nil)))

(defun input-default-step (type)
  (if (member type '("time" "datetime-local") :test #'string=) 60 1))

(defun input-default-step-base (type)
  (cond
    ((member type '("number" "range" "time") :test #'string=) 0)
    ((string= type "date") (date-ordinal 1970 1 1))
    ((string= type "month") (+ (* 1970 12) 1))
    ((string= type "week") (week-ordinal 1970 1))
    ((string= type "datetime-local")
     (* (date-ordinal 1970 1 1) 86400000))
    (t 0)))

(defun input-step-mismatch-p (el)
  "True when EL has a step and its value is not on that step grid."
  (let ((type (input-range-type el)))
    (when type
      (let ((raw-step (dom-attr el "step")))
        (unless (and raw-step (string-equal raw-step "any"))
          (let* ((parsed-step (and raw-step (html-floating-point-number raw-step)))
                 (step (if (and parsed-step (plusp parsed-step))
                           parsed-step
                           (input-default-step type)))
                 (scale (if (member type '("time" "datetime-local") :test #'string=)
                            1000
                            (if (string= type "week") 7 1)))
                 (value (input-step-scalar type (form-control-value el))))
            (when value
              (let* ((minimum (input-step-scalar type (dom-attr el "min")))
                     (attr (input-step-scalar type (dom-attr el "value")))
                     (base (or minimum attr (input-default-step-base type)))
                     (delta (- value base)))
                (not (integerp (/ delta (* step scale))))))))))))

(defun control-constraints-unsatisfied-p (el)
  "True when EL fails required, type, pattern, range, or step constraints."
  (or (control-value-missing-p el)
      (and (string-equal (dom-element-tag el) "input")
           (or (input-type-mismatch-p el)
               (input-pattern-mismatch-p el)
               (input-value-out-of-range-p el)
               (input-step-mismatch-p el)))))

(defun control-label (el)
  "Text painted inside a form control."
  (let ((tag (dom-element-tag el)))
    (cond
      ((and (string= tag "input")
            (member (string-downcase (or (dom-attr el "type") "text"))
                    '("checkbox" "radio") :test #'string=))
       "")
      ((string= tag "select")
       (if (select-list-rows el)
           ""
           (let ((hit (select-selected-option el)))
             (if (and hit (select-shown-node-p hit el))
                 (option-label hit)
                 ""))))
      ((string= tag "textarea")
       (if (placeholder-shown-p el)
           (dom-attr el "placeholder")
           (dom-text-content el)))
      ((string= tag "input")
       (let ((type (string-downcase (or (dom-attr el "type") "text"))))
         (cond
           ((member type '("color" "range" "file" "image") :test #'string=) "")
           ;; A password's discs are painted separately. A placeholder stays text.
           ((string= type "password")
            (let ((value (dom-attr el "value")))
              (if (and value (plusp (length value)))
                  ""
                  (or (dom-attr el "placeholder") ""))))
           ((member type '("submit" "reset" "button") :test #'string=)
            (form-control-value el))
           (t (let ((value (form-control-value el)))
                (if (plusp (length value)) value (or (dom-attr el "placeholder") "")))))))
      (t ""))))

(defun element-children (node)
  (when node
    (remove-if-not #'dom-element-p (dom-node-children node))))

(defun dom-text-content (el)
  (with-output-to-string (out)
    (labels ((walk (n)
               (dolist (c (dom-node-children n))
                 (cond ((dom-text-p c) (write-string (dom-text-text c) out))
                       ((dom-element-p c) (walk c))))))
      (walk el))))

(defun element-kids (el)
  (remove-if-not #'dom-element-p (dom-node-children el)))

(defun isindex-expansion-p (el)
  "The HTML parser turns isindex into a form Chrome does not paint."
  (when (and (dom-element-p el) (string-equal (dom-element-tag el) "form"))
    (let ((kids (element-kids el)))
      (and (= (length kids) 3)
           (string-equal (dom-element-tag (first kids)) "hr")
           (string-equal (dom-element-tag (second kids)) "label")
           (string-equal (dom-element-tag (third kids)) "hr")
           (some (lambda (inner)
                   (and (string-equal (dom-element-tag inner) "input")
                        (string-equal (or (dom-attr inner "name") "") "isindex")))
                 (element-kids (second kids)))))))

(defun drop-isindex-forms (node)
  (when (dom-element-p node)
    (setf (dom-node-children node)
          (remove-if #'isindex-expansion-p (dom-node-children node)))
    (dolist (c (dom-node-children node))
      (drop-isindex-forms c))))

(defun enforce-details-groups (parent)
  "Keep only the first open details per nonempty, case-sensitive name."
  (let ((groups (make-hash-table :test #'equal)))
    (labels ((visit (node)
               (when (and (dom-element-p node)
                          (string= (dom-element-tag node) "details")
                          (dom-attr node "open"))
                 (let ((name (dom-attr node "name")))
                   (when (plusp (length name))
                     (if (gethash name groups)
                         (remove-dom-attr node "open")
                         (setf (gethash name groups) t)))))
               (unless (eq node parent)
                 (dolist (child (dom-node-children node))
                   (visit child)))))
      ;; Existing members take precedence over newly inserted innerHTML,
      ;; even when the insertion point precedes them in tree order.
      (loop for root = parent then (dom-node-parent root)
            while (dom-node-parent root)
            finally (visit root))
      (dolist (child (dom-node-children parent))
        (visit child)))))

(defun import-document (html5-document)
  (let ((doc (make-dom-document)))
    (html5-parser:element-map-children
     (lambda (c)
       (let ((k (import-document-child c doc)))
         (when k (push k (dom-node-children doc)))))
     html5-document)
    (setf (dom-node-children doc) (nreverse (dom-node-children doc)))
    (dolist (c (dom-node-children doc))
      (drop-isindex-forms c))
    (enforce-details-groups doc)
    (enforce-radio-groups doc)
    (update-document-selectedcontent doc)
    (realize-declarative-shadow-roots doc)
    doc))

(defun document-title-text (doc)
  "Text of the first title with ASCII whitespace stripped and collapsed."
  (let ((title (and doc (find-element doc "title"))))
    (if title
        (format nil "~{~a~^ ~}" (split-ws (dom-text-content title)))
        "")))

(defun set-document-title (doc text)
  "Replace the title element's text, creating the element when it is missing."
  (let ((title (or (find-element doc "title")
                   (let ((head (or (find-element doc "head")
                                   (let ((html (find-element doc "html")))
                                     (when html
                                       (let ((created (make-dom-element :parent html :tag "head")))
                                         (push created (dom-node-children html))
                                         created))))))
                     (when head
                       (let ((created (make-dom-element :parent head :tag "title")))
                         (push created (dom-node-children head))
                         created))))))
    (when title
      (set-element-text title text))
    text))

(defun template-element-p (node)
  "A template holds inert contents that are not part of the document tree."
  (and (dom-element-p node)
       (string-equal (dom-element-tag node) "template")))

(defun shadow-root-mode (template)
  "Declarative shadow roots accept only open and closed, ASCII case-insensitively."
  (let ((mode (and (template-element-p template) (dom-attr template "shadowrootmode"))))
    (when mode
      (cond ((string-equal mode "open") :open)
            ((string-equal mode "closed") :closed)
            (t nil)))))

(defun valid-shadow-host-name-p (tag)
  "Elements that may host a shadow root, including custom element names."
  (let ((name (string-downcase (or tag ""))))
    (or (member name '("article" "aside" "blockquote" "body" "div" "footer"
                       "h1" "h2" "h3" "h4" "h5" "h6" "header" "main"
                       "nav" "p" "section" "span")
                :test #'string=)
        (and (>= (length name) 2)
             (alpha-char-p (char name 0))
             (find #\- name)))))

(defun maybe-attach-declarative-shadow (host)
  "Turn the first eligible template child into HOST's shadow tree."
  (when (and (dom-element-p host)
             (null (dom-element-shadow-root host))
             (valid-shadow-host-name-p (dom-element-tag host)))
    (let ((template (find-if (lambda (child)
                               (and (template-element-p child)
                                    (shadow-root-mode child)))
                             (dom-node-children host))))
      (when template
        (let ((root (make-dom-shadow-root :parent host
                                          :host host
                                          :mode (shadow-root-mode template))))
          (setf (dom-element-shadow-root host) root
                (dom-node-children root) (dom-node-children template))
          (dolist (child (dom-node-children root))
            (setf (dom-node-parent child) root))
          (setf (dom-node-children template) nil
                (dom-node-children host)
                (remove template (dom-node-children host))
                (dom-node-parent template) nil)
          root)))))

(defun realize-declarative-shadow-roots (node)
  "Attach declarative shadow roots in tree order after a document parse."
  (when node
    (dolist (child (copy-list (dom-node-children node)))
      (realize-declarative-shadow-roots child))
    (when (dom-element-p node)
      (maybe-attach-declarative-shadow node)
      (when (dom-element-shadow-root node)
        (realize-declarative-shadow-roots (dom-element-shadow-root node))))))

(defun containing-shadow-root (node)
  "The shadow root NODE lives in, or NIL in a light tree."
  (loop for current = (dom-node-parent node) then (dom-node-parent current)
        while current
        when (dom-shadow-root-p current)
          return current))

(defun composed-parent-element (node)
  "The element NODE inherits style from, crossing a shadow root to its host."
  (let ((parent (dom-node-parent node)))
    (cond ((dom-shadow-root-p parent) (dom-shadow-root-host parent))
          ((dom-element-p parent) parent)
          (t nil))))

(defun slot-attribute-name (slot)
  (or (dom-attr slot "name") ""))

(defun node-slot-name (node)
  "The slot a node is assigned to. Text uses the default slot."
  (cond ((dom-text-p node) "")
        ((dom-element-p node) (or (dom-attr node "slot") ""))
        (t nil)))

(defun assigned-slot-for (node)
  "The slot NODE is assigned to in its parent's shadow tree, or NIL."
  (let ((parent (dom-node-parent node)))
    (when (and (dom-element-p parent)
               (dom-element-shadow-root parent)
               (or (dom-element-p node) (dom-text-p node)))
      (first-shadow-slot (dom-element-shadow-root parent)
                         (or (node-slot-name node) "")))))

(defun flat-tree-parent-element (node)
  "The element parent of NODE in the flattened tree used for rendering."
  (when node
    (let ((slot (assigned-slot-for node)))
      (if slot
          slot
          (let ((parent (dom-node-parent node)))
            (cond ((dom-shadow-root-p parent) (dom-shadow-root-host parent))
                  ((dom-element-p parent) parent)
                  (t nil)))))))

(defun first-shadow-slot (root name)
  "The first slot named NAME in ROOT, in tree order."
  (labels ((walk (node)
             (dolist (child (dom-node-children node))
               (when (dom-element-p child)
                 (when (and (string-equal (dom-element-tag child) "slot")
                            (string= (slot-attribute-name child) name))
                   (return-from first-shadow-slot child))
                 (walk child)))))
    (walk root)
    nil))

(defun slot-assigned-nodes (slot)
  "Light-tree nodes assigned to SLOT. NIL when SLOT is not in a shadow tree
or is not the first slot of its name. An empty assignment is also NIL."
  (let ((root (containing-shadow-root slot)))
    (when root
      (let* ((host (dom-shadow-root-host root))
             (name (slot-attribute-name slot)))
        (when (eq slot (first-shadow-slot root name))
          (loop for child in (dom-node-children host)
                when (equal (node-slot-name child) name)
                  collect child))))))

(defun rendered-children (element)
  "Children that participate in the flattened tree used for rendering."
  (cond
    ((and (dom-element-p element) (dom-element-shadow-root element))
     (dom-node-children (dom-element-shadow-root element)))
    ((and (dom-element-p element)
          (string-equal (dom-element-tag element) "slot")
          (containing-shadow-root element))
     (or (slot-assigned-nodes element)
         (dom-node-children element)))
    (t (dom-node-children element))))

(defun map-elements-including-shadow (node fn)
  "Visit elements in NODE, including those inside attached shadow trees."
  (labels ((walk (n)
             (dolist (child (dom-node-children n))
               (when (dom-element-p child)
                 (funcall fn child)
                 (unless (template-element-p child)
                   (walk child))
                 (when (dom-element-shadow-root child)
                   (walk (dom-element-shadow-root child)))))))
    (walk node)))

(defun find-element (node tag)
  (labels ((walk (n)
             (dolist (c (dom-node-children n))
               (when (dom-element-p c)
                 (when (string-equal (dom-element-tag c) tag)
                   (return-from find-element c))
                 (unless (template-element-p c)
                   (walk c))))))
    (walk node)
    nil))

(defun map-elements (node fn)
  (labels ((walk (n)
             (dolist (c (dom-node-children n))
               (when (dom-element-p c)
                 (funcall fn c)
                 (unless (template-element-p c)
                   (walk c))))))
    (walk node)))

(defun find-element-by-id (node id)
  (when (and node id)
    (labels ((walk (n)
               (dolist (c (dom-node-children n))
                 (when (dom-element-p c)
                   (when (and (dom-element-id c) (string= (dom-element-id c) id))
                     (return-from find-element-by-id c))
                   (unless (template-element-p c)
                     (walk c))))))
      (walk node)
      nil)))

(defun labelable-element-p (el)
  "HTML labelable elements: button, non-hidden input, meter, output, progress, select, textarea."
  (when (dom-element-p el)
    (let ((tag (string-downcase (dom-element-tag el))))
      (cond
        ((string= tag "input")
         (not (string= (input-type-name el) "hidden")))
        ((member tag '("button" "meter" "output" "progress" "select" "textarea")
                 :test #'string=)
         t)
        (t nil)))))

(defun first-labelable-descendant (el)
  "The first labelable element inside EL, in tree order."
  (labels ((walk (n)
             (dolist (c (dom-node-children n))
               (when (dom-element-p c)
                 (when (labelable-element-p c)
                   (return-from first-labelable-descendant c))
                 (walk c)))))
    (walk el)
    nil))

(defun labeled-control (label)
  "The control a label activates. A for attribute names an id; otherwise the first labelable descendant."
  (when (and (dom-element-p label)
             (string-equal (dom-element-tag label) "label"))
    (let ((id (dom-attr label "for")))
      (if id
          (let ((target (find-element-by-id (document-tree-root label) id)))
            (and target (labelable-element-p target) target))
          (first-labelable-descendant label)))))

(defun form-control-click-disabled-p (el)
  "HTMLElement.click() does nothing on a disabled form control."
  (and (dom-element-p el)
       (member (string-downcase (dom-element-tag el))
               '("button" "input" "select" "textarea")
               :test #'string=)
       (submission-disabled-p el)))

(defvar *elements-being-clicked* nil
  "Elements whose click activation is already running, to stop label/control loops.")

(defun click-element (el)
  "Run HTMLElement.click() for EL: labels forward to the labeled control."
  (when (and (dom-element-p el)
             (not (member el *elements-being-clicked*))
             (not (form-control-click-disabled-p el)))
    (let ((*elements-being-clicked* (cons el *elements-being-clicked*)))
      (let ((tag (string-downcase (dom-element-tag el))))
        (cond
          ((string= tag "label")
           (let ((control (labeled-control el)))
             (when control
               (click-element control))))
          ((and (string= tag "input") (string= (input-type-name el) "checkbox"))
           (if (dom-attr el "checked")
               (remove-dom-attr el "checked")
               (set-dom-attr el "checked" "checked")))
          ((and (string= tag "input") (string= (input-type-name el) "radio"))
           (set-dom-attr el "checked" "checked")
           (uncheck-radio-group-except el)))))))

(defun set-element-text (el text)
  (let ((node (make-dom-text :parent el :text (or text ""))))
    (setf (dom-node-children el) (list node))
    text))

(defun set-element-inner-html (el html)
  (let* ((frag (html5-parser:parse-html5-fragment (or html "")
                                                  :container (or (dom-element-tag el) "div")))
         (kids nil))
    (html5-parser:element-map-children
     (lambda (child)
       (let ((imported (import-document-child child el)))
         (when imported (push imported kids))))
     frag)
    (setf (dom-node-children el) (nreverse kids))
    (when (find-element el "details")
      (enforce-details-groups el))
    (enforce-inserted-radio-groups (document-tree-root el) kids)
    (update-document-selectedcontent (document-tree-root el))
    html))

(defun import-document-child (node parent)
  "Import one HTML5 parser node. Used by innerHTML and by import-document."
  (case (html5-parser:node-type node)
    (:element
     (let ((el (make-dom-element
                :parent parent
                :tag (string-downcase (html5-parser:node-name node)))))
       (html5-parser:element-map-attributes
        (lambda (name namespace value)
          (declare (ignore namespace))
          (let ((n (string-downcase name)))
            (push (cons n value) (dom-element-attrs el))
            (cond ((string= n "id") (setf (dom-element-id el) value))
                  ((string= n "class")
                   (setf (dom-element-classes el) (split-ws value))))))
        node)
       (html5-parser:element-map-children
        (lambda (c)
          (let ((k (import-document-child c el)))
            (when k (push k (dom-node-children el)))))
        node)
       (setf (dom-node-children el) (nreverse (dom-node-children el)))
       el))
    (:text
     (let ((v (html5-parser:node-value node)))
       (when (and v (plusp (length v)))
         (make-dom-text :parent parent :text v))))
    ((:document :document-fragment)
     (let ((wrapper (make-dom-element :parent parent :tag "fragment")))
       (html5-parser:element-map-children
        (lambda (c)
          (let ((k (import-document-child c wrapper)))
            (when k (push k (dom-node-children wrapper)))))
        node)
       (setf (dom-node-children wrapper) (nreverse (dom-node-children wrapper)))
       wrapper))
    (t nil)))

(defun sibling-index (el &key of-type from-end)
  (let* ((parent (dom-node-parent el))
         (sibs (remove-if-not
                (lambda (c)
                  (and (dom-element-p c)
                       (or (not of-type)
                           (string-equal (dom-element-tag c) (dom-element-tag el)))))
                (dom-node-children parent))))
    (let ((pos (position el sibs)))
      (when pos
        (if from-end
            (- (length sibs) pos)
            (1+ pos))))))

;;; The 2024 html5lib port still drops button and selectedcontent inside select.
;;; Current HTML parses those tags in the select, which customizable selects need.
(defun select-phrasing-tag-p (name)
  (member name '("button" "selectedcontent") :test #'string=))

(defmethod html5-parser::%start-tag-other ((html5-parser::*phase* (eql :in-select)) token)
  (let ((name (getf token :name)))
    (if (select-phrasing-tag-p name)
        (html5-parser::insert-element token)
        (html5-parser::perror :unexpected-start-tag-in-select :name name)))
  nil)

(defmethod html5-parser::%end-tag-other ((html5-parser::*phase* (eql :in-select)) token)
  (let ((name (getf token :name)))
    (if (select-phrasing-tag-p name)
        (html5-parser::with-slots (html5-parser::open-elements) html5-parser::*parser*
          (loop for node = (html5-parser::last-open-element)
                while node
                for tag = (html5-parser::node-name node)
                do (cond
                     ((string= tag name)
                      (html5-parser::pop-end html5-parser::open-elements)
                      (return))
                     ((string= tag "select")
                      (return))
                     (t
                      (html5-parser::pop-end html5-parser::open-elements)))))
        (html5-parser::perror :unexpected-end-tag-in-select :name name)))
  nil)
