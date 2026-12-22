;;; Layout: block, inline, flex, grid, table, float, and positioned boxes.

(in-package :closure.engine)

(defstruct box
  (kind :block)
  element
  style
  (id nil)
  (tag nil)
  (x 0d0) (y 0d0) (w 0d0) (h 0d0)
  (advance nil)
  (text nil)
  (children nil)
  (baseline 0d0)
  (bidi-level 0)
  (marker nil)
  (marker-inside nil)
  (sticky-top nil)
  (collapsed-top 0d0)
  (collapsed-bottom 0d0))

(defun pad4 (style avail)
  (values (px (computed-pt style) avail)
          (px (computed-pr style) avail)
          (px (computed-pb style) avail)
          (px (computed-pl style) avail)))

(defun border4 (style)
  (values (used-border-width (computed-bt style) (computed-bts style))
          (used-border-width (computed-br style) (computed-brs style))
          (used-border-width (computed-bb style) (computed-bbs style))
          (used-border-width (computed-bl style) (computed-bls style))))

(defun px (value container)
  (or (resolve-px value container) 0d0))

(defun calendar-placeholder (type)
  "The empty text Chromium shows for a date, month, or week field."
  (cond ((string-equal type "month") "--------- ----")
        ((string-equal type "week") "Week --, ----")
        ((string-equal type "datetime-local") "mm/dd/yyyy, --:-- --")
        (t "mm/dd/yyyy")))

(defun snap-used-margin (px)
  "A used margin is a whole 1/64px, truncated toward zero. 0.83em of 24px
is 19.92, and Chromium lays that out as 19.90625."
  (/ (float (truncate (* (float px 1d0) 64d0)) 1d0) 64d0))

(defun definite-length (value container)
  (resolve-px value container))

(defun ruby-display-p (display)
  "Ruby box displays stay inline-level until a rendered legend blockifies them."
  (member display '(:ruby :ruby-base :ruby-text
                    :ruby-base-container :ruby-text-container)))

(defun inline-level-p (node)
  (or (dom-text-p node)
      (and (dom-element-p node)
           (let ((display (computed-display (dom-element-style node))))
             (or (member display '(:inline :inline-block :inline-flex
                                   :inline-grid :inline-table))
                 (ruby-display-p display))))))

(defun details-summary (element)
  (find-if (lambda (child)
             (and (dom-element-p child)
                  (string-equal (dom-element-tag child) "summary")))
           (dom-node-children element)))

(defun details-content-pseudo-p (element)
  (and (dom-element-p element)
       (string= (dom-element-tag element) "::details-content")))

(defun details-content-display (element)
  (let ((style (dom-element-details-content-style element)))
    (if style (computed-display style) :block)))

(defun details-content-hidden-p (element)
  "Closed details hide ::details-content through content-visibility.
An author can override the user-agent hidden value and reveal the body."
  (let ((style (dom-element-details-content-style element)))
    (if style
        (eq (style-value style :content-visibility) :hidden)
        (not (dom-attr element "open")))))

(defun details-content-nodes (element)
  "Rendered details children other than the first summary."
  (let ((summary (details-summary element)))
    (remove summary (rendered-children element))))

(defun flow-children (element)
  ;; Media, canvas, progress, and meter fallback stay in the DOM but never participate in layout.
  (when (member (dom-element-tag element) '("audio" "video" "canvas" "progress" "meter") :test #'string=)
    (return-from flow-children nil))
  (when (details-content-pseudo-p element)
    (let ((details (dom-node-parent element)))
      (return-from flow-children
        (if (and (dom-element-p details)
                 (string-equal (dom-element-tag details) "details")
                 (not (details-content-hidden-p details)))
            (details-content-nodes details)
            nil))))
  ;; Select the first direct summary before filtering or flattening CSS boxes.
  (if (string-equal (dom-element-tag element) "details")
      (let ((summary (details-summary element)))
        (cond
          ((details-content-hidden-p element)
           (when summary (list summary)))
          ((eq (details-content-display element) :none)
           (when summary (list summary)))
          ((eq (details-content-display element) :contents)
           (rendered-children element))
          (t
           (append (when summary (list summary))
                   (let ((box (dom-element-details-content-box element)))
                     (when box (list box)))))))
      (rendered-children element)))

(defun hidden-until-found-p (element)
  "The HTML until-found state, unless revealed by the author's stylesheet."
  (and (string-equal (dom-attr element "hidden") "until-found")
       (eq (style-value (dom-element-style element) :content-visibility) :hidden)))

(defun image-button-p (el)
  (and (dom-element-p el)
       (string-equal (dom-element-tag el) "input")
       (string-equal (trim-ws (or (dom-attr el "type") "")) "image")))

(defun image-alt-fallback-text (el)
  "Alt text for an image button whose image is not shown and whose size is auto.
NIL when the control still paints as a replaced image or a broken-image box."
  (when (image-button-p el)
    (let ((alt (dom-attr el "alt"))
          (style (dom-element-style el)))
      (when (and alt (plusp (length alt))
                 (null (nth-value 0 (element-image-surface el)))
                 (or (null style)
                     (and (eq (computed-width style) :auto)
                          (eq (computed-height style) :auto))))
        alt))))

(defun flow-nodes (element)
  ;; Keep the element's box, but don't size it from descendants or pseudo-elements.
  ;; An object's children are fallback content only if its image fails to load.
  (when (or (hidden-until-found-p element)
            (and (string= (dom-element-tag element) "object")
                 (element-image-surface element)))
    (return-from flow-nodes nil))
  ;; A missing image button represents its alt text, so that text can wrap.
  (let ((alt (image-alt-fallback-text element)))
    (when alt
      (return-from flow-nodes
        (list (make-dom-text :parent element :text alt)))))
  (let ((out nil)
        (details-shown (and (string-equal (dom-element-tag element) "details")
                            (not (details-content-hidden-p element))))
        (summary (and (string-equal (dom-element-tag element) "details")
                      (details-summary element)))
        (content-started nil)
        (content-display (and (string-equal (dom-element-tag element) "details")
                              (details-content-display element))))
    (labels ((add-generated (text style)
               (when (and text (not (string= text "")))
                 (push (list :gen text style) out)))
             (walk (nodes)
               (dolist (c nodes)
                 (cond
                   ((dom-text-p c) (push c out))
                   ((not (dom-element-p c)))
                   ((eq (computed-display (dom-element-style c)) :none))
                   ((eq (computed-display (dom-element-style c)) :contents)
                    (walk (flow-children c)))
                   (t (push c out)))))
             (start-details-content ()
               (unless content-started
                 (setf content-started t)
                 (add-generated
                  (generated-text (dom-element-details-content-before-style element) element
                                  :resolve-attr t)
                  (dom-element-details-content-before-style element)))))
      (cond
        ((details-content-pseudo-p element)
         (let ((details (dom-node-parent element)))
           (add-generated
            (generated-text (dom-element-before-style element) details :resolve-attr t)
            (dom-element-before-style element))
           (walk (flow-children element))
           (add-generated
            (generated-text (dom-element-after-style element) details :resolve-attr t)
            (dom-element-after-style element))))
        (t
         (add-generated (generated-text (dom-element-before-style element) element)
                        (dom-element-before-style element))
         (cond
           ((and details-shown (eq content-display :contents))
            (dolist (c (flow-children element))
              (if (and summary (eq c summary))
                  (walk (list c))
                  (progn
                    (start-details-content)
                    (walk (list c)))))
            (start-details-content)
            (add-generated
             (generated-text (dom-element-details-content-after-style element) element
                             :resolve-attr t)
             (dom-element-details-content-after-style element)))
           (t
            (walk (flow-children element))))
         (add-generated (generated-text (dom-element-after-style element) element)
                        (dom-element-after-style element))))
      (nreverse out))))

(defun object-fallback-p (el)
  "An object with visible fallback and no data renders its contents."
  (and (dom-element-p el)
       (string-equal (dom-element-tag el) "object")
       (zerop (length (string-trim '(#\space #\newline #\tab #\return)
                                   (or (dom-attr el "data") ""))))
       (some (lambda (c)
               (cond
                 ((dom-text-p c)
                  (not (whitespace-only-p (dom-text-text c))))
                 ((dom-element-p c)
                  (and (dom-element-style c)
                       (not (eq (computed-display (dom-element-style c)) :none))))
                 (t nil)))
             (dom-node-children el))))

(defun embed-replaced-p (el)
  (and (dom-element-p el)
       (string-equal (dom-element-tag el) "embed")
       (let ((src (dom-attr el "src")))
         (and src (plusp (length (string-trim '(#\space #\newline #\tab) src)))))))

(defun select-widget-p (el)
  "A select is a widget, so display:inline still generates an atomic box."
  (and (dom-element-p el)
       (string-equal (dom-element-tag el) "select")))

(defun replaced-p (el)
  (and (dom-element-p el)
       (member (dom-element-tag el) '("img" "video" "canvas" "audio" "svg" "input" "iframe")
               :test #'string=)))

(defun attr-px (el name)
  "A pixel length from an HTML attribute. A percentage is left for CSS."
  (let* ((a (and (dom-element-p el) (dom-attr el name)))
         (s (and a (string-trim '(#\space #\newline #\tab #\return) a))))
    (when (and s (plusp (length s))
               (not (char= (char s (1- (length s))) #\%)))
      (let ((n (ignore-errors (parse-integer s :junk-allowed t))))
        (when n (float n 1d0))))))

(defun svg-viewbox-ratio (el)
  "ViewBox height divided by width. NIL when the element has no viewBox."
  (let ((raw (and el (dom-attr el "viewBox"))))
    (when raw
      (let ((nums (ignore-errors
                    (with-input-from-string (in (substitute #\space #\, raw))
                      (loop for x = (read in nil nil)
                            while (numberp x)
                            collect (float x 1d0))))))
        (when (and nums (>= (length nums) 4)
                   (> (third nums) 0d0) (> (fourth nums) 0d0))
          (/ (fourth nums) (third nums)))))))

(defun apply-svg-size (box el avail-w avail-h)
  "Size an svg from CSS, then its attributes. With neither, Chromium uses
300 by 150, or the containing block width and the viewBox ratio."
  (let* ((style (box-style box))
         (aw (attr-px el "width"))
         (ah (attr-px el "height"))
         (ratio (svg-viewbox-ratio el)))
    (multiple-value-bind (bt br bb bl) (border4 style)
      (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
        (let* ((extra-w (+ bl br pl pr))
               (extra-h (+ bt bb pt pb))
               (css-w (definite-length (computed-width style) avail-w))
               (css-h (definite-length (computed-height style) avail-h))
               (cw (or css-w aw))
               (ch (or css-h ah)))
          (cond
            ((and cw ch))
            (cw (setf ch (if (and ratio (> cw 0d0)) (* cw ratio) 150d0)))
            (ch (setf cw (if (and ratio (> ratio 0d0)) (/ ch ratio) 300d0)))
            (ratio (setf cw (float (or avail-w 300d0) 1d0)
                         ch (* cw ratio)))
            (t (setf cw 300d0 ch 150d0)))
          (setf (box-w box) (+ (or cw 0d0) extra-w)
                (box-h box) (+ (or ch 0d0) extra-h)))))))

(defun parse-srcset-number (desc)
  "The leading number of a w or x descriptor."
  (let* ((end (position-if-not (lambda (c) (or (digit-char-p c) (char= c #\.))) desc))
         (num (subseq desc 0 (or end (length desc)))))
    (when (and (plusp (length num)) (find-if #'digit-char-p num))
      (let ((n (ignore-errors (read-from-string num))))
        (when (numberp n) (float n 1d0))))))

(defun srcset-candidates (srcset)
  "Parse SRCSET into (url width density). A bare URL is density 1."
  (let ((s (string-trim '(#\space #\newline #\tab #\return) (or srcset "")))
        (out nil)
        (start 0))
    (when (plusp (length s))
      (loop
        (let* ((comma (position #\, s :start start))
               (end (or comma (length s)))
               (part (string-trim '(#\space) (subseq s start end))))
          (unless (zerop (length part))
            (let ((sp (position #\space part)))
              (if (null sp)
                  (push (list part nil 1d0) out)
                  (let* ((desc (string-downcase (string-trim '(#\space) (subseq part (1+ sp)))))
                         (n (parse-srcset-number desc))
                         (url (subseq part 0 sp)))
                    (cond
                      ((and n (char= (char desc (1- (length desc))) #\w))
                       (push (list url n nil) out))
                      ((and n (char= (char desc (1- (length desc))) #\x))
                       (push (list url nil n) out))
                      (t (push (list url nil 1d0) out)))))))
          (unless comma (return))
          (setf start (1+ comma)))))
    (nreverse out)))

(defun srcset-length (token)
  "A sizes length in pixels. Npx is N. Nvw is that share of the viewport."
  (let ((s (string-downcase (string-trim '(#\space #\tab #\newline #\return) (or token "")))))
    (cond
      ((and (> (length s) 2) (string= (subseq s (- (length s) 2)) "vw"))
       (let ((n (ignore-errors (parse-integer s :junk-allowed t))))
         (and n (* n 0.01d0 (float *viewport-width* 1d0)))))
      ((and (> (length s) 2) (string= (subseq s (- (length s) 2)) "px"))
       (let ((n (ignore-errors (parse-integer s :junk-allowed t))))
         (and n (float n 1d0))))
      (t nil))))

(defun srcset-slot (sizes)
  "The layout width a w descriptor is chosen against. The default is 100vw.
A sizes list uses the first source size whose media condition matches."
  (let ((s (string-trim '(#\space #\tab #\newline #\return) (or sizes ""))))
    (if (zerop (length s))
        (float *viewport-width* 1d0)
        (or (dolist (part (split-top-level s #\,))
              (let ((piece (string-downcase
                            (string-trim '(#\space #\tab #\newline #\return) part))))
                (unless (zerop (length piece))
                  (multiple-value-bind (media length)
                      (if (char= (char piece 0) #\()
                          (let ((end (loop with depth = 0
                                           for i from 0 below (length piece)
                                           for c = (char piece i)
                                           do (cond ((char= c #\() (incf depth))
                                                    ((char= c #\))
                                                     (decf depth)
                                                     (when (zerop depth) (return i)))))))
                            (if end
                                (values (subseq piece 0 (1+ end))
                                        (string-trim '(#\space) (subseq piece (1+ end))))
                                (values nil piece)))
                          (values nil piece))
                    (when (or (null media)
                              (zerop (length media))
                              (media-matches media *viewport-width* *viewport-height*))
                      (let ((n (srcset-length length)))
                        (when n (return n))))))))
            (float *viewport-width* 1d0)))))

(defun closer-density (a b)
  "The candidate whose x descriptor is closer to a 1x screen."
  (let ((da (abs (- (or (third a) 1d0) 1d0)))
        (db (abs (- (or (third b) 1d0) 1d0))))
    (cond ((< da db) a)
          ((> da db) b)
          ((>= (or (third a) 1d0) (or (third b) 1d0)) a)
          (t b))))

(defun select-srcset (srcset &optional sizes)
  "Return the selected (url width density) candidate for the current viewport."
  (let* ((cands (srcset-candidates srcset))
         (widths (remove-if-not #'second cands)))
    (cond
      (widths
       (let* ((slot (srcset-slot sizes))
              (fits (remove-if (lambda (c) (< (second c) slot)) widths))
              (chosen (if fits
                          (reduce (lambda (a b) (if (<= (second a) (second b)) a b)) fits)
                          (reduce (lambda (a b) (if (>= (second a) (second b)) a b)) widths))))
         ;; A w descriptor gives image pixels; the source size gives CSS pixels.
         (when (plusp slot)
           (setf (third chosen) (/ (second chosen) slot)))
         chosen))
      (cands (reduce #'closer-density cands)))))

(defun source-type-ok (type)
  "Accept an omitted or empty type, or a supported image MIME type without regard to parameters."
  (let ((s (trim-ws type)))
    (or (zerop (length s))
        (member (trim-ws (subseq s 0 (position #\; s)))
                '("image/png" "image/x-png" "image/gif"
                  "image/jpeg" "image/jpg" "image/pjpeg")
                :test #'string-equal))))

(defun picture-source-candidate (el)
  "The first matching picture source before this img, or NIL."
  (let ((parent (and (dom-element-p el) (dom-node-parent el))))
    (when (and (dom-element-p parent)
               (string-equal (dom-element-tag parent) "picture"))
      (dolist (c (dom-node-children parent))
        (when (eq c el) (return nil))
        (when (and (dom-element-p c)
                   (string-equal (dom-element-tag c) "source"))
          (let ((media (string-trim '(#\space #\newline #\tab #\return)
                                    (or (dom-attr c "media") "")))
                (candidate (select-srcset (dom-attr c "srcset") (dom-attr c "sizes"))))
            (when (and candidate
                       (source-type-ok (dom-attr c "type"))
                       (or (zerop (length media))
                           (media-matches media *viewport-width* *viewport-height*)))
              (return-from picture-source-candidate candidate))))))))

(defun image-url (el)
  "Return the selected URL and its number of image pixels per CSS pixel."
  (when (dom-element-p el)
    (let* ((tag (dom-element-tag el))
           (candidate (and (member tag '("img" "image") :test #'string-equal)
                           (or (picture-source-candidate el)
                               (select-srcset (dom-attr el "srcset") (dom-attr el "sizes")))))
           (density (third candidate))
           (url (cond (candidate (first candidate))
                      ((string-equal tag "object")
                       (when (source-type-ok (dom-attr el "type"))
                         (dom-attr el "data")))
                      (t (dom-attr el "src")))))
      (values (trim-ws url) (if (and density (plusp density)) density 1d0)))))

(defun element-image-surface (el)
  (multiple-value-bind (src density) (image-url el)
    (let ((path (image-pathname src)))
      (values (and path (load-image-surface path)) density))))

(defun image-alt-icon-width (el)
  "Only an omitted or empty src puts an icon before the alternate text."
  (if (zerop (length (trim-ws (dom-attr el "src")))) 16d0 0d0))

(defun image-content-rect (box)
  "The origin and size shared by image painting and image-map coordinates."
  (let ((style (box-style box)))
    (multiple-value-bind (bt br bb bl) (border4 style)
      (multiple-value-bind (pt pr pb pl) (pad4 style (box-w box))
        (values (+ (box-x box) bl pl)
                (+ (box-y box) bt pt)
                (max 0d0 (- (box-w box) bl br pl pr))
                (max 0d0 (- (box-h box) bt bb pt pb)))))))

(defun apply-image-size (box el avail-w avail-h)
  "Size an img from CSS, then HTML width/height, then its density-corrected size.
A replaced image does not stretch to the container the way an ordinary block does."
  (multiple-value-bind (src density) (image-url el)
    (let* ((path (image-pathname src))
           (style (box-style box))
           (attr-w (attr-px el "width"))
           (attr-h (attr-px el "height"))
           (spec-w (definite-length (computed-width style) avail-w))
           (spec-h (definite-length (computed-height style) avail-h)))
      (multiple-value-bind (iw ih) (and path (image-intrinsic-size path))
        (when (and iw ih)
          (setf iw (/ iw density) ih (/ ih density)))
        (unless (or iw ih attr-w attr-h spec-w spec-h)
          ;; An img without a resolvable resource uses its alt text. A local
          ;; file that fails to load retains its collapsed dimensions.
          ;; An image button with no source still occupies the broken-image
          ;; icon, so the control remains a visible replaced box.
          (let ((alt (or (dom-attr el "alt") "")))
            (cond
              ((and (plusp (length alt))
                    (or (zerop (length src))
                        (and (null path) (string= (dom-element-tag el) "img"))))
               (setf iw (+ (image-alt-icon-width el)
                           (text-advance alt (computed-font-size style)
                                         (computed-font-family style)
                                         (computed-font-weight style)
                                         (computed-font-style style)))
                     ih (used-line-height style)
                     (box-text box) alt))
              ((and (string= (dom-element-tag el) "input")
                    (string-equal (or (dom-attr el "type") "") "image")
                    (zerop (length src)))
               (setf iw 16d0 ih 16d0))
              (t
               (when (plusp (length src))
                 (setf (box-w box) 0d0 (box-h box) 0d0))
               (return-from apply-image-size nil)))))
        (multiple-value-bind (bt br bb bl) (border4 style)
          (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
            (let* ((extra-w (+ bl br pl pr))
                   (extra-h (+ bt bb pt pb))
                   (border-box (eq (computed-box-sizing style) :border-box))
                   (cw spec-w)
                   (ch spec-h)
                   (css-ratio (computed-aspect-ratio style))
                   (ratio (cond
                            ((and (numberp css-ratio) (> css-ratio 0d0))
                             (/ 1d0 css-ratio))
                            ((and iw ih (> iw 0d0) (> ih 0d0))
                             (/ ih iw)))))
              (when (and cw border-box) (setf cw (max 0d0 (- cw extra-w))))
              (when (and ch border-box) (setf ch (max 0d0 (- ch extra-h))))
              (cond
                ((and cw ch))
                (cw (setf ch (cond (attr-h attr-h)
                                   (ratio (* cw ratio))
                                   (ih ih)
                                   (t 0d0))))
                (ch (setf cw (cond (attr-w attr-w)
                                   (ratio (/ ch ratio))
                                   (iw iw)
                                   (t 0d0))))
                (t (setf cw (or attr-w iw 0d0)
                         ch (or attr-h ih 0d0))
                   (when (and attr-w (not attr-h) ratio)
                     (setf ch (* attr-w ratio)))
                   (when (and attr-h (not attr-w) ratio)
                     (setf cw (/ attr-h ratio)))))
              (setf (box-w box) (+ (or cw 0d0) extra-w)
                    (box-h box) (+ (or ch 0d0) extra-h)))))))))

(defvar *layout-boxes* (make-hash-table :test #'eq)
  "Element to principal box for the layout in progress.")

(defvar *subgrid-col-sizes* nil
  "Adopted column sizes while laying out a column subgrid, or NIL.")
(defvar *subgrid-row-sizes* nil
  "Adopted row sizes while laying out a row subgrid, or NIL.")
(defvar *subgrid-col-gap* nil
  "Parent column gap inherited by a column subgrid, or NIL.")
(defvar *subgrid-row-gap* nil
  "Parent row gap inherited by a row subgrid, or NIL.")

(defun make-element-box (el kind style)
  (let ((box (make-box :kind kind
                       :element el
                       :style style
                       :id (and (dom-element-p el) (dom-element-id el))
                       :tag (and (dom-element-p el) (dom-element-tag el)))))
    (when (dom-element-p el)
      (setf (gethash el *layout-boxes*) box))
    box))

(defun solve-width (style avail)
  "Return (values border-box-width margin-left margin-right content-width)."
  (multiple-value-bind (bt br bb bl) (border4 style)
    (declare (ignore bt bb))
    (multiple-value-bind (pt pr pb pl) (pad4 style avail)
      (declare (ignore pt pb))
      (let* ((extra (+ bl br pl pr))
             (ml (computed-ml style))
             (mr (computed-mr style))
             (mlv (if (eq ml :auto) nil (definite-length ml avail)))
             (mrv (if (eq mr :auto) nil (definite-length mr avail)))
             (specified (definite-length (computed-width style) avail)))
        (cond
          ((null specified)
           (let ((ml* (or mlv 0d0)) (mr* (or mrv 0d0)))
             (let ((bw (max 0d0 (- avail ml* mr*))))
               (values bw ml* mr* (max 0d0 (- bw extra))))))
          (t
           (let* ((bw (if (eq (computed-box-sizing style) :border-box)
                          specified
                          (+ specified extra)))
                  (ml* mlv)
                  (mr* mrv))
             (cond
               ((and (null ml*) (null mr*))
                (let ((free (- avail bw)))
                  (setf ml* (/ (max 0d0 free) 2d0)
                        mr* (- (max 0d0 free) ml*))))
               ((null ml*) (setf ml* (max 0d0 (- avail bw (or mr* 0d0)))))
               ((null mr*) (setf mr* (- avail bw ml*)))
               (t (setf mr* (- avail bw ml*))))
             (values (max 0d0 bw) (or ml* 0d0) (or mr* 0d0) (max 0d0 (- bw extra))))))))))

(defun clamp-size (size min-v max-v)
  (let ((s size))
    (when (numberp min-v) (setf s (max s min-v)))
    (when (numberp max-v) (setf s (min s max-v)))
    s))

(defun extra-raw-text (style property)
  "Raw text of an unparsed longhand, or NIL."
  (let ((value (and style (style-value style property))))
    (cond ((and (consp value) (eq (car value) :raw)) (cdr value))
          ((stringp value) value)
          ((keywordp value) (string-downcase (symbol-name value)))
          (t nil))))

(defun contain-tokens (style)
  (let ((text (extra-raw-text style :contain)))
    (and text (split-ws (string-downcase text)))))

(defun contain-inline-size-p (style)
  "Inline-size containment keeps a box from sizing to its contents."
  (let ((tokens (contain-tokens style)))
    (or (member "inline-size" tokens :test #'string=)
        (member "size" tokens :test #'string=)
        (member "strict" tokens :test #'string=))))

(defun contain-size-p (style)
  "Size containment ignores contents when computing the used size.
Internal table boxes are not size containers."
  (let ((tokens (contain-tokens style))
        (display (and style (computed-display style))))
    (and (not (member display '(:table-cell :table-row :table-row-group
                                :table-header-group :table-footer-group
                                :table-column :table-column-group)))
         (or (member "size" tokens :test #'string=)
             (member "strict" tokens :test #'string=)))))

(defun contain-layout-p (style)
  "Layout containment, including the paint and strict shorthands."
  (let ((tokens (contain-tokens style)))
    (or (member "layout" tokens :test #'string=)
        (member "paint" tokens :test #'string=)
        (member "strict" tokens :test #'string=)
        (member "content" tokens :test #'string=))))

(defun contain-paint-p (style)
  "Paint containment clips overflow and captures fixed boxes."
  (let ((tokens (contain-tokens style)))
    (or (member "paint" tokens :test #'string=)
        (member "strict" tokens :test #'string=)
        (member "content" tokens :test #'string=))))

(defun transform-containing-block-p (style)
  (and style (computed-transform style)))

(defun filter-containing-block-p (style)
  "A filter other than none makes STYLE a containing block for abs and fixed boxes."
  (let ((text (extra-raw-text style :filter)))
    (and text
         (plusp (length (string-trim '(#\Space #\Tab #\Newline) text)))
         (not (string-equal (string-trim '(#\Space #\Tab #\Newline) text) "none")))))

(defun fixed-containing-block-style-p (style)
  "A transform, filter, or paint containment makes STYLE the containing block for fixed boxes."
  (or (transform-containing-block-p style)
      (contain-paint-p style)
      (filter-containing-block-p style)))

(defun absolute-containing-block-style-p (style)
  "STYLE establishes the containing block for absolute boxes."
  (or (and style (member (computed-position style) '(:relative :absolute :fixed :sticky)))
      (transform-containing-block-p style)
      (contain-layout-p style)
      (filter-containing-block-p style)))

(defun viewport-absolute-p (box)
  "Absolute BOX uses a definite inset against the viewport.
A root margin shift must not move that inset. A static position still
moves with the document, and a legend whose fieldset is the containing
block stays with that fieldset."
  (let ((el (box-element box))
        (st (box-style box)))
    (and el st (eq (computed-position st) :absolute)
         (eq (computed-left st) :auto)
         (or (not (eq (computed-top st) :auto))
             (not (eq (computed-bottom st) :auto)))
         ;; Layout still resolves a body child's inset against the body, whose
         ;; origin is the viewport before the root margin shift. A nested
         ;; absolute box is placed against its parent, so it must keep that
         ;; parent's shift.
         (let ((parent (dom-node-parent el)))
           (and (dom-element-p parent)
                (member (dom-element-tag parent) '("body" "html")
                        :test #'string-equal)))
         (let ((fieldset (legend-fieldset-box el)))
           (if (and fieldset (box-style fieldset)
                    (absolute-containing-block-style-p (box-style fieldset)))
               nil
               (loop for node = (dom-node-parent el) then (dom-node-parent node)
                     while (dom-element-p node)
                     never (absolute-containing-block-style-p
                            (dom-element-style node))))))))

(defun restore-viewport-absolute (box dy)
  "Undo a root margin shift for viewport-absolute boxes. Descendants move with them."
  (when box
    (if (viewport-absolute-p box)
        (translate-box box 0d0 (- dy))
        (dolist (c (box-children box))
          (restore-viewport-absolute c dy)))))

(defun legend-fieldset-box (el)
  "Fieldset box when EL is inside that fieldset's legend."
  (let ((legend nil))
    (loop for node = (and (dom-element-p el) (dom-node-parent el))
            then (dom-node-parent node)
          while (dom-element-p node)
          do (cond
               ((string-equal (dom-element-tag node) "legend")
                (setf legend node))
               ((and legend (string-equal (dom-element-tag node) "fieldset"))
                (return (gethash node *layout-boxes*)))))))

(defun intrinsic-length-px (value)
  (cond ((numberp value) (float value 1d0))
        ((consp value) (resolve-px value nil))
        (t nil)))

(defun raw-token-px (tok)
  "A stored raw length keeps its number after the serializer drops the unit."
  (or (intrinsic-length-px (parse-length-tok tok))
      (and tok (member (tok-kind tok) '(:number :dimension)) (tok-number tok)
           (float (tok-number tok) 1d0))))

(defun raw-px-values (text)
  "Numbers from a stored raw value. The serializer writes lengths as 20.0d0."
  (let ((vals nil))
    (when text
      (with-input-from-string (in text)
        (loop for form = (let ((*read-eval* nil)) (read in nil nil))
              while form
              when (numberp form) do (push (float form 1d0) vals))))
    (nreverse vals)))

(defun contain-intrinsic-block-size (style)
  "Block size from contain-intrinsic-size, or NIL when it does not apply."
  (let ((height (raw-px-values (extra-raw-text style :contain-intrinsic-height)))
        (size (raw-px-values (extra-raw-text style :contain-intrinsic-size))))
    (cond (height (first height))
          (size (or (second size) (first size))))))

(defun size-contained-content-height (style specified-h content-h)
  "A size-contained auto height uses the intrinsic block size, not the contents."
  (if (and (null specified-h) (contain-size-p style))
      (or (contain-intrinsic-block-size style) 0d0)
      content-h))

(defun box-out-of-flow-p (box)
  "Absolute and fixed boxes do not size or shift with in-flow legend content."
  (let ((st (box-style box)))
    (and st (member (computed-position st) '(:absolute :fixed)))))

(defun legend-fit-width (legend)
  "The legend's border box, shrunk to its contents the way Chromium does."
  (let ((widest 0d0)
        (st (box-style legend)))
    (unless (contain-inline-size-p st)
      (labels ((walk (b)
                 (unless (box-out-of-flow-p b)
                   (cond ((eq (box-kind b) :text)
                          (setf widest (max widest (box-w b))))
                         ((box-children b)
                          (dolist (c (box-children b)) (walk c)))
                         (t
                          (setf widest (max widest (box-w b))))))))
        (dolist (c (box-children legend)) (walk c))))
    (+ widest
       (if st
           (+ (px (computed-pl st) (box-w legend))
              (px (computed-pr st) (box-w legend))
              (used-border-width (computed-bl st) (computed-bls st))
              (used-border-width (computed-br st) (computed-brs st)))
           0d0))))

(defun legend-used-margin-left (legend content-w used-w)
  "Used margin-left for a legend inside the fieldset content box.
Auto margins absorb the leftover inline space after the used width and
any specified opposite margin. Two auto margins split that space."
  (let* ((st (box-style legend))
         (ml (and st (computed-ml st)))
         (mr (and st (computed-mr st)))
         (ml-auto (eq ml :auto))
         (mr-auto (eq mr :auto))
         (mlv (if (or (null st) ml-auto) 0d0 (px ml content-w)))
         (mrv (if (or (null st) mr-auto) 0d0 (px mr content-w)))
         (free (max 0d0 (- content-w used-w
                           (if ml-auto 0d0 mlv)
                           (if mr-auto 0d0 mrv)))))
    (cond ((and ml-auto mr-auto) (/ free 2d0))
          (ml-auto free)
          (t mlv))))

(defun legend-block-margin (value width)
  "Used block-axis margin. Auto computes to zero."
  (snap-used-margin (px value width)))

(defun fieldset-legend-block-offsets (fieldset legend)
  "Legend and top-border offsets from the fieldset layout top.
A non-negative margin box that fits in the top border is centered on that
border. A taller margin box places the legend after its top margin. The
border then follows a tall legend, or the side of the margin box that has
the larger margin. Negative margins can pull the legend or the border up,
but the border stays at or below the layout top and the legend bottom stays
at or below the bottom of the top border. A margin box that already fits
inside the border ignores negative margins."
  (let* ((st (box-style fieldset))
         (lst (box-style legend))
         (bt (if st (used-border-width (computed-bt st) (computed-bts st)) 0d0))
         (h (box-h legend))
         (width (box-w fieldset))
         (mt (if lst (legend-block-margin (computed-mt lst) width) 0d0))
         (mb (if lst (legend-block-margin (computed-mb lst) width) 0d0))
         (mt0 (max mt 0d0))
         (mb0 (max mb 0d0))
         (span (+ mt0 h mb0)))
    (if (<= span bt)
        (values (+ (/ (- bt span) 2d0) mt0) 0d0)
        (let ((legend-off mt0)
              (border-off
                (if (>= h bt)
                    (+ mt0 (/ (- h bt) 2d0))
                    (let ((extra (- span bt))
                          (pull (+ mt0 mb0)))
                      (if (plusp pull)
                          (* extra (/ mt0 pull))
                          0d0)))))
          (when (< mt 0d0)
            (incf legend-off mt)
            (incf border-off mt))
          (when (< mb 0d0)
            (incf border-off mb))
          (setf border-off (max 0d0 border-off))
          ;; A negative margin can pull the legend up. Keep its bottom on the
          ;; border. A short legend with a positive margin stays where the
          ;; margin box places it, even when that leaves it above the border end.
          (when (and (or (< mt 0d0) (< mb 0d0))
                     (< (+ legend-off h) (+ border-off bt)))
            (setf legend-off (- (+ border-off bt) h)))
          (values legend-off border-off)))))

(defun fieldset-legend-content-offset (fieldset legend)
  "Offset from the fieldset layout top to the start of in-flow content.
Content stays below the top border and its padding, and below the legend's
margin box."
  (multiple-value-bind (legend-off border-off)
      (fieldset-legend-block-offsets fieldset legend)
    (let* ((st (box-style fieldset))
           (lst (box-style legend))
           (bt (if st (used-border-width (computed-bt st) (computed-bts st)) 0d0))
           (pt (if st (px (computed-pt st) (box-w fieldset)) 0d0))
           (mb (if lst (legend-block-margin (computed-mb lst) (box-w fieldset)) 0d0)))
      (max (+ border-off bt pt)
           (+ legend-off (box-h legend) mb pt)))))

(defun place-fieldset-legend (box)
  "Sit the legend on the fieldset's top border, then pad before the rest.
When the top border is thicker than the legend, the legend is centered on
that border. Block margins move the legend and the border, and a relative
legend keeps its inset after that placement.
Auto inline margins place the legend in the fieldset content box.
In-flow content keeps its own margins below the legend, so a negative
top margin can still overlap the legend. The first content margin no
longer collapses with the legend, and a bottom margin still stretches
an auto-height fieldset."
  (let ((legend (find-if (lambda (k) (string= (or (box-tag k) "") "legend"))
                         (box-children box))))
    (when legend
      (let* ((st (box-style box))
             (pb (px (computed-pb st) (box-w box)))
             (bb (used-border-width (computed-bb st) (computed-bbs st)))
             (top (box-y box))
             (legend-drop (nth-value 0 (fieldset-legend-block-offsets box legend)))
             (legend-flow-bottom (+ (box-y legend) (box-h legend)))
             (mb (if (box-style legend)
                     (legend-block-margin (computed-mb (box-style legend)) (box-w box))
                     0d0))
             (yy (+ top (fieldset-legend-content-offset box legend))))
        (let* ((bl (used-border-width (computed-bl st) (computed-bls st)))
               (br (used-border-width (computed-br st) (computed-brs st)))
               (pl (px (computed-pl st) (box-w box)))
               (pr (px (computed-pr st) (box-w box)))
               (content-w (max 0d0 (- (box-w box) bl pl br pr)))
               (fit (legend-fit-width legend))
               (shrink (or (null (box-style legend))
                           (eq (computed-width (box-style legend)) :auto)))
               (used-w (if shrink fit (box-w legend)))
               (align (and (box-style legend) (computed-text-align (box-style legend))))
               (lst (box-style legend))
               (ml-auto (and lst (eq (computed-ml lst) :auto)))
               (mr-auto (and lst (eq (computed-mr lst) :auto)))
               (ml (legend-used-margin-left legend content-w used-w))
               (dx (if (or ml-auto mr-auto)
                       0d0
                       (cond
                         ((eq align :right)
                          (max 0d0 (- content-w used-w)))
                         ((eq align :center)
                          (max 0d0 (/ (- content-w used-w) 2d0)))
                         (t 0d0)))))
          (when (and shrink (< fit (box-w legend)))
            (setf (box-w legend) fit)
            (labels ((pin (b)
                       (unless (or (eq (box-kind b) :text) (box-out-of-flow-p b))
                         (setf (box-x b) (box-x legend)
                               (box-w b) (min (box-w b) fit))
                         (dolist (c (box-children b)) (pin c)))))
              (dolist (child (box-children legend)) (pin child)))
            (let ((text-x (+ (box-x legend)
                             (if (box-style legend)
                                 (+ (px (computed-pl (box-style legend)) fit)
                                    (used-border-width (computed-bl (box-style legend))
                                                       (computed-bls (box-style legend))))
                                 0d0))))
              (labels ((move-text (b)
                         (unless (box-out-of-flow-p b)
                           (if (eq (box-kind b) :text)
                               (setf (box-x b) text-x)
                               (dolist (c (box-children b)) (move-text c))))))
                (dolist (child (box-children legend)) (move-text child)))))
          (let ((ldx (- (+ (box-x box) bl pl dx ml) (box-x legend)))
                (ldy (- (+ top legend-drop) (box-y legend))))
            (when (and (box-style legend)
                       (eq (computed-position (box-style legend)) :relative))
              (incf ldx (px (computed-left (box-style legend)) content-w))
              (incf ldy (px (computed-top (box-style legend))
                            (or (definite-length (computed-height st) (box-h box))
                                0d0))))
            (incf (box-x legend) ldx)
            (incf (box-y legend) ldy)
            (labels ((shift (b)
                       (dolist (c (box-children b))
                         (unless (box-out-of-flow-p c)
                           (incf (box-x c) ldx)
                           (incf (box-y c) ldy)
                           (shift c)))))
              (shift legend))))
        ;; The legend has left the content flow and sits on the border.
        ;; Shift the rest so the content edge is the legend margin box.
        ;; Flow layout collapsed the first content margin with the legend,
        ;; so that margin is applied again from the content edge. A negative
        ;; top margin stays measured from the same edge.
        ;; Flow layout drops a negative bottom margin, so the content edge
        ;; after the legend uses the non-negative part of that margin.
        (let* ((content-edge yy)
               (bl (used-border-width (computed-bl st) (computed-bls st)))
               (br (used-border-width (computed-br st) (computed-brs st)))
               (pl (px (computed-pl st) (box-w box)))
               (pr (px (computed-pr st) (box-w box)))
               (cw (max 0d0 (- (box-w box) bl br pl pr)))
               (delta (- content-edge
                         (+ legend-flow-bottom
                            (max mb (box-collapsed-bottom legend)))))
               (first nil)
               (last nil))
          (dolist (k (box-children box))
            (unless (or (eq k legend) (box-out-of-flow-p k))
              (translate-box k 0d0 delta)
              (unless first (setf first k))
              (setf last k)))
          (when first
            (let* ((fst (box-style first))
                   (mt (if fst (snap-used-margin (px (computed-mt fst) cw)) 0d0))
                   (extra (- (+ content-edge mt) (box-y first))))
              (unless (zerop extra)
                (dolist (k (box-children box))
                  (unless (or (eq k legend) (box-out-of-flow-p k))
                    (translate-box k 0d0 extra))))))
          (setf yy content-edge)
          (dolist (k (box-children box))
            (unless (or (eq k legend) (box-out-of-flow-p k))
              (setf yy (max yy (+ (box-y k) (box-h k))))))
          ;; Padding or a border keeps the last margin inside the fieldset.
          (when (and last (or (> pb 0d0) (> bb 0d0)))
            (let* ((lst (box-style last))
                   (end (if lst (snap-used-margin (px (computed-mb lst) cw)) 0d0)))
              (incf yy (max end (box-collapsed-bottom last))))))
        ;; A legend that is not the first in-flow child leaves a hole when it
        ;; moves onto the border. Close that hole so later siblings follow the
        ;; content that preceded the legend.
        (let ((prev nil)
              (after nil)
              (seen nil))
          (dolist (k (box-children box))
            (cond
              ((eq k legend) (setf seen t))
              ((box-out-of-flow-p k))
              (seen (push k after))
              (t (setf prev k))))
          (when (and prev after)
            (setf after (nreverse after))
            (let ((close (- (box-y (first after))
                            (+ (box-y prev) (box-h prev)))))
              (when (> close 0d0)
                (dolist (k after)
                  (translate-box k 0d0 (- close)))
                (decf yy close)))))
        ;; A specified height stays when the legend already fits in that box.
        ;; A taller legend moves the top border down and consumes the specified
        ;; interior, so the fieldset grows just enough for the borders and any
        ;; interior the legend did not cover. A legend that fits can still
        ;; shift the border without growing a short specified height.
        ;; Auto height is the legend plus in-flow content; absolute and fixed
        ;; children do not stretch the fieldset.
        (if (eq (computed-height st) :auto)
            (setf (box-h box) (+ (- yy top) pb bb))
            (multiple-value-bind (legend-off border-off)
                (fieldset-legend-block-offsets box legend)
              (let* ((bt (used-border-width (computed-bt st) (computed-bts st)))
                     (legend-end (+ legend-off (box-h legend) (max mb 0d0)))
                     (below (max 0d0 (- legend-end (+ border-off bt))))
                     (interior (max 0d0 (- (box-h box) bt bb)))
                     (remain (max 0d0 (- interior below)))
                     (need (+ border-off bt remain bb)))
                (when (and (> legend-end (box-h box))
                           (> need (box-h box)))
                  (setf (box-h box) need)))))))))

(defun select-base-appearance-p (el)
  "True when EL is a select using appearance: base-select."
  (when (and (dom-element-p el)
             (string-equal (dom-element-tag el) "select"))
    (let* ((style (dom-element-style el))
           (value (style-value style :appearance))
           (raw (extra-raw-text style :appearance)))
      (or (eq value :base-select)
          (eq value :base)
          (and raw (member (string-downcase (string-trim '(#\Space #\Tab #\Newline) raw))
                           '("base-select" "base")
                           :test #'string=))))))

(defun clamp-base-select-min-size (box el style avail-w)
  "A customizable dropdown keeps a used size of at least 24px by max(1lh, 24px)."
  (when (and (select-base-appearance-p el)
             (null (select-list-rows el)))
    (multiple-value-bind (bt br bb bl) (border4 style)
      (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
        (let* ((extra-w (+ bl br pl pr))
               (extra-h (+ bt bb pt pb))
               (min-w 24d0)
               (min-h (max 24d0 (used-line-height style)))
               (border-box (eq (computed-box-sizing style) :border-box))
               (floor-w (if border-box (max min-w extra-w) (+ min-w extra-w)))
               (floor-h (if border-box (max min-h extra-h) (+ min-h extra-h))))
          (when (< (box-w box) floor-w)
            (setf (box-w box) floor-w))
          (when (< (box-h box) floor-h)
            (setf (box-h box) floor-h)))))))

(defun clamp-form-control-height (box style avail-h)
  "Apply min-height and max-height after a control chooses its auto size.
The constraints follow box-sizing, so a border-box min-height is the used
border box and a content-box min-height still adds padding and border."
  (multiple-value-bind (bt br bb bl) (border4 style)
    (declare (ignore br bl))
    (multiple-value-bind (pt pr pb pl) (pad4 style (box-w box))
      (declare (ignore pr pl))
      (let* ((extra (+ bt bb pt pb))
             (border-box (eq (computed-box-sizing style) :border-box))
             (min-h (definite-length (computed-min-height style) avail-h))
             (max-h (definite-length (computed-max-height style) avail-h))
             (content (max 0d0 (- (box-h box) extra))))
        (flet ((content-floor (value)
                 (if border-box (max 0d0 (- value extra)) value)))
          (when min-h
            (setf content (max content (content-floor min-h))))
          (when max-h
            (setf content (min content (content-floor max-h))))
          ;; CSS min-height wins when it exceeds max-height.
          (when min-h
            (setf content (max content (content-floor min-h)))))
        (setf (box-h box) (+ content extra))))))

(defun select-shown-node-p (node select)
  "True unless NODE or an ancestor inside SELECT is display:none.
A hidden option stays in the form, but it does not size or paint the widget."
  (loop for current = node then (dom-node-parent current)
        while (and (dom-element-p current) (not (eq current select)))
        always (let ((style (dom-element-style current)))
                 (or (null style)
                     (not (eq (computed-display style) :none))))))

(defun select-choice-width (el style &key indent-groups)
  "Widest option or optgroup label, which is what sets a select's width.
Indented group options count only for a list select."
  (let ((best 0d0))
    (labels ((consider (text &optional (weight (computed-font-weight style)) (pad 0d0))
               (when (and text (plusp (length text)))
                 (setf best (max best (+ pad
                                         (text-advance text
                                                       (computed-font-size style)
                                                       (computed-font-family style)
                                                       weight
                                                       (computed-font-style style)))))))
             (grouped-option-p (node)
               (let ((parent (dom-node-parent node)))
                 (and (dom-element-p parent)
                      (string-equal (dom-element-tag parent) "optgroup"))))
             (walk (node)
               (dolist (c (dom-node-children node))
                 (when (dom-element-p c)
                   (cond
                     ((string= (dom-element-tag c) "option")
                      (when (select-shown-node-p c el)
                        ;; A closed select ignores an option's own text-transform.
                        (consider (control-shown-text (option-label c) el style)
                                  (computed-font-weight style)
                                  (if (and indent-groups (grouped-option-p c)) 16d0 0d0))))
                     ((string= (dom-element-tag c) "optgroup")
                      (when (select-shown-node-p c el)
                        ;; Group labels are bold, which is what widens the control.
                        (consider (control-shown-text (dom-attr c "label") el style) :bold)
                        (walk c)))
                     (t (walk c)))))))
      (consider (control-shown-text (control-label el) el style))
      (walk el)
      best)))

(defun layout-element (el x y avail-w avail-h containing &key shrink
                                                   intrude-left intrude-right intrude-span)
  (let* ((style (dom-element-style el))
         (disp (computed-display style)))
    (cond
      ((eq disp :none) nil)
      ((member disp '(:flex :inline-flex))
       (layout-flex el x y avail-w avail-h containing :shrink shrink))
      ((or (member disp '(:grid :inline-grid))
           (grid-lanes-subgrid-parent-p el style))
       (layout-grid el x y avail-w avail-h containing))
      ((member disp '(:table :inline-table))
       (layout-table el x y avail-w avail-h containing))
      ((and (string-equal (dom-element-tag el) "object")
            (not (object-fallback-p el)))
       ;; An empty object is replaced, so its width and height apply.
       (layout-block el x y avail-w avail-h containing :shrink t))
      ((member disp '(:inline :ruby :ruby-base :ruby-text
                      :ruby-base-container :ruby-text-container))
       ;; An embed with a resource is replaced. Without one, width does not apply.
       ;; A select stays an atomic widget even when display computes to inline.
       ;; Ruby displays stay inline until a rendered legend blockifies them.
       (if (and (eq disp :inline)
                (or (embed-replaced-p el) (select-widget-p el)))
           (layout-block el x y avail-w avail-h containing :shrink t)
           (layout-inline-element el x y avail-w)))
      (t
       (layout-block el x y avail-w avail-h containing
                     :shrink (or shrink (eq disp :inline-block))
                     :intrude-left intrude-left
                     :intrude-right intrude-right
                     :intrude-span intrude-span)))))

(defun editing-host-p (el)
  "True when EL itself starts a contenteditable or plaintext-only editing host."
  (member (contenteditable-state el) '(:true :plaintext-only)))

(defun empty-editing-host-content-height (el style specified-h content-h)
  "Empty editing hosts keep one line of used height, including when overflow clips."
  (if (and (null specified-h)
           (<= content-h 0d0)
           (editing-host-p el))
      (used-line-height style)
      content-h))

(defun zero-margin-p (value)
  (or (null value) (and (numberp value) (zerop value))))

(defun parent-block-align (el)
  "Inherited HTML align of EL's parent, or NIL."
  (let ((parent (and (dom-element-p el) (dom-node-parent el))))
    (when (dom-element-p parent)
      (let ((style (dom-element-style parent)))
        (and style (computed-block-align style))))))

(defun aligned-block-margin-left (el style avail bw ml)
  "Used margin-left after a parent's align=left/center/right.
Auto margins already place the block. A specified margin on the side that
alignment would keep is preserved, matching the legacy block alignment of
the HTML align attribute."
  (let ((align (parent-block-align el)))
    (if (or (null align)
            (inline-level-p el)
            (member (computed-position style) '(:absolute :fixed))
            (member (computed-float style) '(:left :right))
            (eq (computed-ml style) :auto)
            (eq (computed-mr style) :auto))
        ml
        (cond
          ((and (eq align :center)
                (zero-margin-p (computed-ml style))
                (zero-margin-p (computed-mr style)))
           (/ (max 0d0 (- avail bw)) 2d0))
          ((and (eq align :right)
                (zero-margin-p (computed-ml style)))
           (max 0d0 (- avail bw (or (definite-length (computed-mr style) avail) 0d0))))
          (t ml)))))

(defun layout-block (el x y avail-w avail-h containing &key shrink
                                                 intrude-left intrude-right intrude-span)
  (let* ((style (dom-element-style el))
         (box (make-element-box el :block style)))
    (multiple-value-bind (bw ml mr cw) (solve-width style avail-w)
      (let* ((min-w (definite-length (computed-min-width style) avail-w))
             (max-w (definite-length (computed-max-width style) avail-w))
             (bw (clamp-size bw (or min-w 0d0) max-w)))
        (multiple-value-bind (bt br bb bl) (border4 style)
          (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
            (setf cw (max 0d0 (- bw bl br pl pr)))
            (let ((ratio (computed-aspect-ratio style))
                  (specified-h (definite-length (computed-height style) avail-h)))
              (when (and (eq (computed-width style) :auto)
                         (numberp ratio) (> ratio 0d0)
                         (numberp specified-h) (> specified-h 0d0))
                (let ((content-h (if (eq (computed-box-sizing style) :border-box)
                                     (max 0d0 (- specified-h pt pb bt bb))
                                     specified-h)))
                  (setf cw (* content-h ratio)
                        bw (+ cw bl br pl pr)))))
            (setf ml (aligned-block-margin-left el style avail-w bw ml))
            (setf (box-x box) (+ x ml)
                  (box-y box) y
                  (box-w box) bw)
            (let* ((pos (computed-position style))
                   (cont (if (member pos '(:relative :absolute :fixed :sticky)) box containing))
                   (content-x (+ (box-x box) bl pl))
                   (flow-y 0d0)
                   (kids nil)
                   (pending nil)
                   (abs nil)
                   (float-clear (max 0d0 (- (or intrude-span 0d0) bt pt)))
                   (float-right (if (and (> float-clear 0d0) (> (or intrude-left 0d0) 0d0))
                                    (+ content-x intrude-left)
                                    0d0))
                   (float-avoid (if (> float-clear 0d0) (or intrude-right 0d0) 0d0))
                   (open-margin 0d0)
                   (flow-started nil)
                   (child-h (unless (eq (computed-height style) :auto)
                              (definite-length (computed-height style) avail-h))))
              (labels ((consume-margin ()
                         (when (> open-margin 0d0)
                           (incf flow-y open-margin)
                           (setf open-margin 0d0)))
                       (flush-inline ()
                         (when pending
                           (setf flow-started t)
                           (consume-margin)
                           (let* ((beside (and (< flow-y float-clear)
                                                     (or (> float-right content-x) (> float-avoid 0d0))))
                                  (line-box (layout-inline-run (nreverse pending) content-x
                                                               (+ (box-y box) bt pt flow-y)
                                                               cw style
                                                               :container el
                                                               :first-letter (dom-element-first-letter-style el)
                                                               :lang (element-language el)
                                                               :avail-h child-h
                                                               :float-inset (if beside
                                                                                (max 0d0 (- float-right content-x))
                                                                                0d0)
                                                               :float-avoid (if beside float-avoid 0d0)
                                                               :float-span (if beside
                                                                               (max 0d0 (- float-clear flow-y))
                                                                               0d0))))
                             (when line-box
                               (incf flow-y (box-h line-box))
                               (push line-box kids)))
                           (setf pending nil)))
                       (take (node)
                         (cond
                           ((and (consp node) (eq (car node) :gen))
                            (push node pending))
                           ((dom-text-p node)
                            ;; A whitespace-only node between blocks is discarded.
                            ;; Between inlines it is the space that separates them.
                            (unless (and (whitespace-only-p (dom-text-text node))
                                         (not (member (computed-white-space style) '(:pre :pre-wrap :break-spaces)))
                                         (not pending))
                              (push node pending)))
                           ((dom-element-p node)
                            (let ((cs (dom-element-style node)))
                              (cond
                                ((member (computed-position cs) '(:absolute :fixed))
                                 ;; An inline abspos keeps the current line as its
                                 ;; static top. A block abspos starts after that line.
                                 (let ((line-static (and pending
                                                         (inline-level-p node)
                                                         (+ (max flow-y float-clear)
                                                            (if flow-started 0d0 open-margin)))))
                                   (flush-inline)
                                   (push (cons node (or line-static
                                                        (+ (max flow-y float-clear) open-margin)))
                                         abs)))
                                ((member (computed-float cs) '(:left :right))
                                 (flush-inline)
                                 (consume-margin)
                                 (let ((fb (layout-element node content-x
                                                           (+ (box-y box) bt pt flow-y)
                                                           cw child-h cont :shrink t)))
                                   (when fb
                                     ;; A later float sits beside the ones already
                                     ;; on this line, and drops below them when
                                     ;; the remaining width cannot hold it.
                                     (let* ((left (if (> float-right content-x)
                                                      float-right
                                                      content-x))
                                            (right (- (+ content-x cw) float-avoid))
                                            (fw (box-w fb))
                                            (blocked (or (> float-right content-x)
                                                         (> float-avoid 0d0)))
                                            (drop (and blocked
                                                       (> fw (+ (- right left) 0.01d0))))
                                            (y (if drop
                                                   (+ (box-y box) bt pt float-clear)
                                                   (+ (box-y box) bt pt flow-y))))
                                       (when drop
                                         (setf left content-x
                                               right (+ content-x cw)
                                               float-right 0d0
                                               float-avoid 0d0))
                                       (if (eq (computed-float cs) :right)
                                           (progn
                                             (place-box fb (- right fw) y)
                                             (setf float-avoid (+ float-avoid fw)))
                                           (progn
                                             (place-box fb left y)
                                             (setf float-right (+ left fw)))))
                                     (push fb kids)
                                     (setf flow-started t)
                                     (setf float-clear (max float-clear
                                                            (- (+ (box-y fb) (box-h fb))
                                                               (+ (box-y box) bt pt)))))))
                                ((inline-level-p node)
                                 (push node pending))
                                (t
                                 (flush-inline)
                                 ;; A normal block keeps its place. Its lines
                                 ;; shorten beside the floats. A cleared block
                                 ;; or a new block formatting context drops below.
                                 (when (or (member (computed-clear cs) '(:left :right :both))
                                           (not (member (or (computed-overflow cs) :visible)
                                                        '(:visible))))
                                   (setf flow-y (max flow-y float-clear)))
                                 (let* ((mt (snap-used-margin
                                             (px (computed-mt cs) cw)))
                                        (guess (max open-margin mt))
                                        (span (max 0d0 (- float-clear flow-y guess)))
                                        (cb (layout-element node content-x
                                                           (+ (box-y box) bt pt flow-y)
                                                           cw child-h cont
                                                           :shrink (string= (dom-element-tag node) "legend")
                                                           :intrude-left (if (> span 0d0)
                                                                             (max 0d0 (- float-right content-x))
                                                                             0d0)
                                                           :intrude-right (if (> span 0d0)
                                                                              float-avoid
                                                                              0d0)
                                                           :intrude-span span)))
                                   (when cb
                                     (let* ((mt (snap-used-margin
                                                 (px (computed-mt (dom-element-style node)) cw)))
                                            (mb (max (snap-used-margin
                                                      (px (computed-mb (dom-element-style node)) cw))
                                                     (box-collapsed-bottom cb)))
                                            (through (box-collapsed-top cb))
                                            (collapse (and (not flow-started)
                                                           (<= pt 0d0) (<= bt 0d0)
                                                           ;; Abspos and fixed boxes do not
                                                           ;; collapse margins with children.
                                                           (not (member (computed-position style)
                                                                        '(:absolute :fixed)))))
                                            (used (if collapse 0d0 (max mt through)))
                                            ;; A negative top margin still shifts the box.
                                            ;; max would otherwise clamp it to the open margin.
                                            (gap (if (< mt 0d0)
                                                     (+ (max 0d0 open-margin) mt)
                                                     (max open-margin used))))
                                       (setf (box-y cb) (+ (box-y cb) gap))
                                       (dolist (k (box-children cb))
                                         (translate-box k 0d0 gap))
                                       (when collapse
                                         (setf (box-collapsed-top box)
                                               (max (box-collapsed-top box) (max mt through))))
                                       (setf open-margin mb
                                             flow-started t)
                                       (incf flow-y (+ gap (box-h cb)))
                                       (push cb kids)))))))))))
                (unless (and (member (dom-element-tag el) '("svg" "input" "select" "textarea")
                                     :test #'string=)
                             (not (image-alt-fallback-text el)))
                  (dolist (n (flow-nodes el)) (take n)))
                (flush-inline)
                (if (and (eq (computed-height style) :auto)
                         (<= pb 0d0)
                         (<= bb 0d0)
                         (> open-margin 0d0))
                    (setf (box-collapsed-bottom box) open-margin)
                    (consume-margin))
                (setf flow-y (max flow-y float-clear))
                ;; Chromium draws a disclosure row even when details has no summary.
                (when (and (string-equal (dom-element-tag el) "details")
                           (not (hidden-until-found-p el))
                           (not (details-summary el)))
                  (let* ((lh (used-line-height style))
                         (row (make-box :kind :block :style style
                                        :x content-x
                                        :y (+ (box-y box) bt pt)
                                        :w cw :h lh
                                        :marker (if (dom-attr el "open")
                                                    :disclosure-open
                                                    :disclosure-closed)
                                        :marker-inside t)))
                    (dolist (k kids) (translate-box k 0d0 lh))
                    (incf flow-y lh)
                    (setf kids (append kids (list row)))))
                (let* ((specified-h (definite-length (computed-height style) avail-h))
                       (content-h (if specified-h
                                      (if (eq (computed-box-sizing style) :border-box)
                                          (max 0d0 (- specified-h pt pb bt bb))
                                          specified-h)
                                      flow-y))
                       (ratio (computed-aspect-ratio style))
                       (content-h (if (and (null specified-h)
                                           (numberp ratio) (> ratio 0d0) (> cw 0d0))
                                      (max content-h (/ cw ratio))
                                      content-h))
                       (content-h (empty-editing-host-content-height
                                   el style specified-h content-h))
                       (content-h (size-contained-content-height style specified-h content-h))
                       (min-h (definite-length (computed-min-height style) avail-h))
                       (max-h (definite-length (computed-max-height style) avail-h)))
                  (setf content-h (clamp-size content-h (or min-h 0d0) max-h))
                  (when (and shrink (eq (computed-width style) :auto) kids)
                    (let ((need (if (string= (dom-element-tag el) "legend")
                                    (max 0d0 (- (reduce #'max kids
                                                        :key #'content-ink-right
                                                        :initial-value content-x)
                                                content-x))
                                    (reduce #'max kids
                                            :key (lambda (k) (max 0d0 (- (+ (box-x k) (box-w k)) content-x)))
                                            :initial-value 0d0))))
                      (setf cw (min cw need))
                      (setf (box-w box) (+ cw bl br pl pr))))
                  (setf (box-h box) (+ content-h bt bb pt pb))
                  (when (eq pos :relative)
                    (let ((dx (px (computed-left style) avail-w))
                          (dy (px (computed-top style) (or avail-h 0d0))))
                      (incf (box-x box) dx)
                      (incf (box-y box) dy)
                      (dolist (k kids)
                        (translate-box k dx dy))))
                  (when (and (eq pos :sticky) (not (eq (computed-top style) :auto)))
                    (setf (box-sticky-top box) (px (computed-top style) (or avail-h 0d0))))
                  (dolist (a (nreverse abs))
                    (let ((ab (layout-absolute (car a) box content-x
                                               (+ (box-y box) bt pt) cw content-h
                                               (+ (box-y box) bt pt (cdr a)))))
                      (when ab (push ab kids))))
                  (when (and (numberp (computed-column-count style))
                             (> (computed-column-count style) 1)
                             kids)
                    (pack-columns box kids cw content-h))
                  (setf (box-children box) (nreverse kids))
                  (when (and (eq (computed-display style) :list-item)
                             ;; A fieldset keeps its own frame. display:list-item
                             ;; does not generate a marker for it.
                             (not (string= (dom-element-tag el) "fieldset")))
                    (let ((marker (list-item-marker el style)))
                      (setf (box-marker box) marker)
                      (when (and (eq (computed-list-style-position style) :inside)
                                 (not (eq marker :none)))
                        (setf (box-marker-inside box) t)
                        (let ((first (car (box-children box)))
                              (dx (cond
                                    ((stringp marker)
                                     (+ (text-advance marker
                                                      (computed-font-size style)
                                                      (computed-font-family style)
                                                      (computed-font-weight style)
                                                      (computed-font-style style))
                                        6d0))
                                    ((member marker '(:disclosure-closed :disclosure-open))
                                     17d0)
                                    (t 16d0))))
                          (when first (translate-box first dx 0d0))))))
                  (when (string= (dom-element-tag el) "fieldset")
                    (place-fieldset-legend box))
                  (when (and (or (member (dom-element-tag el) '("img" "embed") :test #'string=)
                                 (image-button-p el))
                             (not (image-alt-fallback-text el)))
                    (apply-image-size box el avail-w avail-h))
                  (when (string= (dom-element-tag el) "svg")
                    (apply-svg-size box el avail-w avail-h))
                  (when (and (string= (dom-element-tag el) "input")
                             (member (string-downcase (or (dom-attr el "type") "text"))
                                     '("checkbox" "radio") :test #'string=))
                    (setf (box-w box) 13d0
                          (box-h box) 13d0))
                  (when (and (string= (dom-element-tag el) "input")
                             (member (string-downcase (or (dom-attr el "type") ""))
                                     '("date" "month" "week" "datetime-local") :test #'string=)
                             (eq (computed-width style) :auto))
                    (let ((adv (text-advance (calendar-placeholder
                                              (string-downcase (dom-attr el "type")))
                                             (computed-font-size style)
                                             (computed-font-family style)
                                             (computed-font-weight style)
                                             (computed-font-style style))))
                      (multiple-value-bind (bt br bb bl) (border4 style)
                        (declare (ignore bt bb))
                        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
                          (declare (ignore pt pb))
                          ;; The placeholder, the calendar button, and the borders.
                          ;; The button is wider than the glyph so the field
                          ;; matches the room Chromium leaves after the text.
                          (setf (box-w box) (+ adv pl pr bl br 38d0))))))
                  (when (and (string= (dom-element-tag el) "input")
                             (member (string-downcase (or (dom-attr el "type") ""))
                                     '("submit" "reset" "button") :test #'string=))
                    (let* ((label (control-shown-text (control-label el) el style))
                           (adv (text-advance label
                                              (computed-font-size style)
                                              (computed-font-family style)
                                              (computed-font-weight style)
                                              (computed-font-style style))))
                      (multiple-value-bind (bt br bb bl) (border4 style)
                        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
                          (when (eq (computed-width style) :auto)
                            (setf (box-w box) (+ adv bl br pl pr)))
                          (when (eq (computed-height style) :auto)
                            (setf (box-h box)
                                  (+ (font-height (computed-font-size style)
                                                  (computed-font-family style)
                                                  (computed-font-weight style)
                                                  (computed-font-style style))
                                     pt pb bt bb)))))))
                  (when (and (string= (dom-element-tag el) "button")
                             (eq (computed-width style) :auto))
                    (let ((adv (text-advance (control-shown-text (dom-text-content el) el style)
                                             (computed-font-size style)
                                             (computed-font-family style)
                                             (computed-font-weight style)
                                             (computed-font-style style))))
                      (multiple-value-bind (bt br bb bl) (border4 style)
                        (declare (ignore bt bb))
                        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
                          (declare (ignore pt pb))
                          (setf (box-w box) (+ adv bl br pl pr))))))
                  (when (string= (dom-element-tag el) "select")
                    (let* ((rows (select-list-rows el))
                           (adv (select-choice-width el style :indent-groups (and rows t)))
                           (font-h (font-height (computed-font-size style)
                                                (computed-font-family style)
                                                (computed-font-weight style)
                                                (computed-font-style style)))
                           (auto-w (eq (computed-width style) :auto))
                           (auto-h (null (definite-length (computed-height style) avail-h))))
                      (multiple-value-bind (bt br bb bl) (border4 style)
                        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
                          (cond
                            (rows
                             (when auto-w
                               (setf (computed-background style)
                                     (color-bytes 255 255 255)
                                     (box-w box) (+ adv bl br pl pr 4d0)))
                             (when auto-h
                               ;; A list has no arrow. Each row is 17px at the
                               ;; default control font, the row Chromium uses.
                               (let ((row (max 17d0 font-h)))
                                 (setf (box-h box) (+ (* row (float rows 1d0))
                                                      bt bb pt pb)))))
                            (t
                             (when auto-w
                               ;; The dropdown arrow sits past the label.
                               (setf (box-w box) (+ adv bl br pl pr 17.5d0)))
                             (when auto-h
                               ;; The control is a couple of pixels taller than
                               ;; the font, and grows with the used line-height.
                               (setf (box-h box)
                                     (+ (max (used-line-height style) (+ font-h 2d0))
                                        bt bb pt pb)))))))))
                  (clamp-base-select-min-size box el style avail-w)
                  (when (member (dom-element-tag el) '("button" "input" "select") :test #'string=)
                    (clamp-form-control-height box style avail-h))
                  (when (member (dom-element-tag el) '("button" "input" "select") :test #'string=)
                    (let* ((fs (computed-font-size style))
                           (fam (computed-font-family style))
                           (wt (computed-font-weight style))
                           (fst (computed-font-style style))
                           (ascent (font-ascent fs fam wt fst))
                           (descent (font-descent fs fam wt fst))
                           (font-h (+ ascent descent))
                           (type (if (string= (dom-element-tag el) "input")
                                     (string-downcase (or (dom-attr el "type") "text"))
                                     "")))
                      (multiple-value-bind (bt br bb bl) (border4 style)
                        (declare (ignore br bl))
                        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
                          (declare (ignore pr pl))
                          (setf (box-baseline box)
                                (cond
                                  ;; A slider, checkbox, or radio sits on the baseline.
                                  ((or (member type '("range" "checkbox" "radio") :test #'string=)
                                       (and (string= type "image")
                                            (not (image-alt-fallback-text el))))
                                   (box-h box))
                                  ;; A color input keeps the text field's 6px under the baseline.
                                  ((string= type "color")
                                   (- (box-h box) (+ 2d0 1d0 descent)))
                                  ;; Other controls center the font in the content box.
                                  (t
                                   (let ((offset (/ (max 0d0
                                                         (- (box-h box) bt bb pt pb font-h))
                                                    2d0)))
                                     (+ bt pt offset ascent)))))))))
          box)))))))))

(defun column-span-all-p (box)
  (let ((text (and (box-style box) (extra-raw-text (box-style box) :column-span))))
    (and text (string= (string-downcase (string-trim '(#\space #\tab #\newline) text))
                       "all"))))

(defun pack-column-run (box kids n col-w gap y0)
  "Place KIDS into columns starting at Y0. Returns the run's bottom."
  (let* ((total (reduce #'+ kids :key #'box-h :initial-value 0d0))
         (target (max 1d0 (/ total n)))
         (col 0) (y y0) (max-h y0))
    (dolist (k kids)
      (when (and (> y y0) (> (+ (- y y0) (box-h k)) target) (< col (1- n)))
        (incf col)
        (setf y y0))
      (setf (box-x k) (+ (box-x box) (* col (+ col-w gap)))
            (box-y k) (+ (box-y box) y))
      (incf y (box-h k))
      (setf max-h (max max-h y)))
    max-h))

(defun pack-columns (box kids cw content-h)
  (declare (ignore content-h))
  (let* ((n (computed-column-count (box-style box)))
         (gap (computed-column-gap (box-style box)))
         (col-w (max 1d0 (/ (- cw (* gap (1- n))) n)))
         (ordered (reverse kids)))
    (if (notany #'column-span-all-p ordered)
        (setf (box-h box) (max (box-h box) (pack-column-run box kids n col-w gap 0d0)))
        (let ((y 0d0) (run nil))
          (labels ((flush ()
                     (when run
                       (setf y (pack-column-run box (nreverse run) n col-w gap y))
                       (setf run nil))))
            (dolist (k ordered)
              (cond ((column-span-all-p k)
                     (flush)
                     (setf (box-x k) (box-x box)
                           (box-y k) (+ (box-y box) y)
                           (box-w k) cw)
                     (incf y (box-h k)))
                    (t (push k run))))
            (flush))
          (setf (box-h box) (max (box-h box) y))))))

(defvar *skip-text-transform* nil)

(defun transform-text (text transform)
  "Apply text-transform. NONE and an empty string stay as they are."
  (cond
    (*skip-text-transform* text)
    ((or (null text) (zerop (length text))) text)
    ((eq transform :uppercase) (string-upcase text))
    ((eq transform :lowercase) (string-downcase text))
    ((eq transform :capitalize)
     (concatenate 'string
                  (string-upcase (subseq text 0 1))
                  (string-downcase (subseq text 1))))
    (t text)))

(defun control-shown-text (text node style)
  "TEXT after the text-transform of NODE, or of STYLE when NODE has none."
  (transform-text (or text "")
                  (computed-text-transform
                   (or (and (dom-element-p node) (dom-element-style node))
                       style))))

(defun spaced-advance (text size family weight fstyle spacing)
  "Advance of TEXT plus letter-spacing between its characters."
  (let ((base (text-advance text size family weight fstyle))
        (gap (if (and (numberp spacing) (> (length text) 1))
                 (* (float spacing 1d0) (1- (length text)))
                 0d0)))
    (+ base gap)))

(defun spaced-cursor (text size family weight fstyle spacing)
  "Pen movement to the next glyph, plus letter-spacing."
  (let ((base (text-cursor text size family weight fstyle))
        (gap (if (and (numberp spacing) (> (length text) 1))
                 (* (float spacing 1d0) (1- (length text)))
                 0d0)))
    (+ base gap)))

(defun box-step (box)
  "How far the next item starts after BOX. The border box can extend past it."
  (let ((a (box-advance box)))
    (if (numberp a) a (box-w box))))

(defun inline-control-margin (item width)
  "Margins that join an inline line: checkbox, radio, range, replaced
images, and marquee. Other inline boxes stay at zero so a paragraph margin
is not applied again. Returns top, right, bottom, left."
  (let ((st (box-style item))
        (el (box-element item))
        (tag (string-downcase (or (box-tag item) ""))))
    (if (and st
             (not (eq (box-kind item) :text))
             (or (member tag '("img" "image" "object" "embed" "marquee") :test #'string=)
                 (and el (string= tag "input")
                      (member (string-downcase (or (dom-attr el "type") ""))
                              '("checkbox" "radio" "range" "image") :test #'string=))))
        (values (px (computed-mt st) width)
                (px (computed-mr st) width)
                (px (computed-mb st) width)
                (px (computed-ml st) width))
        (values 0d0 0d0 0d0 0d0))))

(defun used-text-indent (style width)
  "Pixels to shift the first line. A percentage is of WIDTH."
  (let ((v (and style (computed-text-indent style))))
    (cond
      ((numberp v) (float v 1d0))
      ((and (consp v) (eq (car v) :%))
       (* 0.01d0 (float (cdr v) 1d0) (float (or width 0d0) 1d0)))
      (t 0d0))))

(defun ellipsis-run-p (style)
  (and style
       (eq (computed-text-overflow style) :ellipsis)
       (member (computed-white-space style) '(:nowrap :pre))
       (member (computed-overflow style) '(:hidden :clip :scroll :auto))))

(defun fit-ellipsis (text style limit)
  "Shorten TEXT so it and an ellipsis fit in LIMIT pixels."
  (let* ((fs (computed-font-size style))
         (fam (computed-font-family style))
         (wt (computed-font-weight style))
         (fst (computed-font-style style))
         (spacing (computed-letter-spacing style))
         (ell (string #\…))
         (measure (lambda (s) (spaced-advance s fs fam wt fst spacing))))
    (cond
      ((<= (funcall measure text) limit) text)
      (t
       (let ((best ell))
         (loop for i from 1 below (length text)
               for prefix = (concatenate 'string (subseq text 0 i) ell)
               while (<= (funcall measure prefix) limit)
               do (setf best prefix))
         best)))))

(defun break-all-p (style)
  (and style
       (eq (computed-word-break style) :break-all)
       (not (member (computed-white-space style) '(:nowrap :pre)))))

(defun fit-prefix (text style limit)
  "Longest prefix of TEXT that fits in LIMIT. One character stays whole."
  (let* ((fs (computed-font-size style))
         (fam (computed-font-family style))
         (wt (computed-font-weight style))
         (fst (computed-font-style style))
         (spacing (computed-letter-spacing style))
         (measure (lambda (s) (spaced-advance s fs fam wt fst spacing))))
    (if (or (<= (length text) 1)
            (<= (funcall measure text) limit))
        text
        (let ((end 1))
          (loop while (and (< end (length text))
                           (<= (funcall measure (subseq text 0 (1+ end))) limit))
                do (incf end))
          (subseq text 0 end)))))

(defun break-word-p (style)
  (and style
       (member (computed-overflow-wrap style) '(:break-word :anywhere))
       (not (member (computed-white-space style) '(:nowrap :pre)))))

(defun split-to-width (text style limit)
  "Split TEXT into pieces that each fit in LIMIT. A single character always stays whole."
  (let* ((fs (computed-font-size style))
         (fam (computed-font-family style))
         (wt (computed-font-weight style))
         (fst (computed-font-style style))
         (spacing (computed-letter-spacing style))
         (measure (lambda (s) (spaced-advance s fs fam wt fst spacing)))
         (parts nil)
         (start 0))
    (loop while (< start (length text))
          do (let ((end (1+ start)))
               (loop while (and (< end (length text))
                                (<= (funcall measure (subseq text start (1+ end))) limit))
                     do (incf end))
               (push (subseq text start end) parts)
               (setf start end)))
    (nreverse parts)))

(defun baseline-shift (em divisor)
  "Sub and super shift. A browser divides the parent size in 1/64px units,
then adds one pixel: size/5 for sub, size/3 for super."
  (float (+ (/ (floor (* em 64d0) divisor) 64d0) 1d0) 1d0))

(defun ruby-plain-text (nodes &key skip-annot)
  "Visible text under NODES. RT and RP are the annotation, not the base."
  (with-output-to-string (out)
    (dolist (n nodes)
      (cond
        ((dom-text-p n)
         (write-string (collapse-space (dom-text-text n)) out))
        ((and (dom-element-p n)
              (dom-element-style n)
              (not (eq (computed-display (dom-element-style n)) :none))
              (not (and skip-annot
                        (member (dom-element-tag n) '("rt" "rp") :test #'string=))))
         (write-string (ruby-plain-text (dom-node-children n) :skip-annot skip-annot) out))))))

(defun ruby-sole-base (el)
  "The rb element when it is the ruby's only base text."
  (let ((rb nil)
        (extra nil))
    (dolist (c (dom-node-children el))
      (cond
        ((and (dom-element-p c)
              (member (dom-element-tag c) '("rt" "rp") :test #'string-equal)))
        ((and (dom-element-p c) (string-equal (dom-element-tag c) "rb"))
         (if rb (setf extra t) (setf rb c)))
        ((and (dom-text-p c) (whitespace-only-p (dom-text-text c))))
        (t (setf extra t))))
    (and rb (not extra) rb)))

(defun layout-ruby-box (el)
  "Base text with its annotation above it. A long annotation widens the base
so each character takes an equal share of the extra width."
  (let* ((style (dom-element-style el))
         (rt (find-if (lambda (c)
                        (and (dom-element-p c) (string= (dom-element-tag c) "rt")))
                      (dom-node-children el)))
         (rtc (find-if (lambda (c)
                         (and (dom-element-p c) (string-equal (dom-element-tag c) "rtc")))
                       (dom-node-children el)))
         (rt-style (or (and rt (dom-element-style rt)) style))
         (base-text (string-trim '(#\space #\newline #\tab)
                                 (ruby-plain-text (dom-node-children el) :skip-annot t)))
         (ann-text (if rt
                       (string-trim '(#\space #\newline #\tab)
                                    (ruby-plain-text (dom-node-children rt)))
                       ""))
         ;; An rt inside rtc stays full size and follows the base on the line.
         (rtc-text (if (and rtc (not rt))
                       (string-trim '(#\space #\newline #\tab)
                                    (ruby-plain-text (dom-node-children rtc)))
                       ""))
         (fs (computed-font-size style))
         (fam (computed-font-family style))
         (wt (computed-font-weight style))
         (fst (computed-font-style style))
         (afs (computed-font-size rt-style))
         (afam (computed-font-family rt-style))
         (awt (computed-font-weight rt-style))
         (afst (computed-font-style rt-style))
         (base-w (if (plusp (length base-text)) (text-advance base-text fs fam wt fst) 0d0))
         (rtc-w (if (plusp (length rtc-text)) (text-advance rtc-text fs fam wt fst) 0d0))
         (ann-w (if (plusp (length ann-text)) (text-advance ann-text afs afam awt afst) 0d0))
         (ruby-w (cond
                   ((plusp rtc-w) (+ base-w rtc-w))
                   ((> ann-w base-w) ann-w)
                   (t base-w)))
         (base-asc (font-ascent fs fam wt fst))
         (base-h (+ base-asc (font-descent fs fam wt fst)))
         (ann-asc (font-ascent afs afam awt afst))
         (ann-h (+ ann-asc (font-descent afs afam awt afst)))
         (base-el (or (ruby-sole-base el) el))
         (base-style (if (and base-el (not (eq base-el el)) (dom-element-style base-el))
                         (dom-element-style base-el)
                         style))
         (rtc-style (if (and rtc (dom-element-style rtc)) (dom-element-style rtc) style))
         (rt-lead 0d0)
         (rt-trail 0d0)
         (ann-extra (if (plusp (length ann-text)) afs 0d0)))
    (when rt
      ;; Margins, borders, and padding on the annotation itself shift the base.
      ;; Container boxes still ignore those edges.
      (multiple-value-bind (rbt rbr rbb rbl) (border4 rt-style)
        (declare (ignore rbr rbl))
        (multiple-value-bind (rpt rpr rpb rpl) (pad4 rt-style fs)
          (declare (ignore rpr rpl))
          (setf rt-lead (+ (px (computed-mt rt-style) fs) rbt rpt)
                rt-trail (+ rpb rbb (px (computed-mb rt-style) fs))
                ann-extra (+ ann-extra rt-lead rt-trail)))))
    (let ((box (make-box :kind :inline :style style :element el
                        :tag (dom-element-tag el) :id (dom-element-id el)
                        :w ruby-w :h (+ ann-extra base-h)
                        :baseline (+ ann-extra base-asc)))
         (kids nil))
    (when (plusp (length ann-text))
      ;; A short annotation stretches to the base. The glyphs stay centered.
      ;; A long one keeps its own width and overhangs by half its font size.
      (let* ((stretch (> ruby-w ann-w))
             (rt-w (if stretch ruby-w ann-w))
             (rt-x (if stretch 0d0 (/ (- ruby-w ann-w) 2d0)))
             (glyph-x (+ rt-x (if stretch (/ (- ruby-w ann-w) 2d0) 0d0))))
        (push (make-box :kind :inline :style rt-style :element rt
                        :tag (dom-element-tag rt) :id (dom-element-id rt)
                        :x rt-x :y rt-lead :w rt-w :h ann-h :baseline ann-asc
                        :children (list (make-box :kind :text :style rt-style
                                                  :element rt
                                                  :text ann-text
                                                  :x glyph-x :y rt-lead
                                                  :w ann-w :h ann-h :baseline ann-asc)))
              kids)))
    (when (plusp (length base-text))
      (if (and (not (plusp rtc-w)) (> ann-w base-w))
          (let ((extra (/ (- ruby-w base-w) (length base-text)))
                (pen 0d0))
            (loop for i from 0 below (length base-text)
                  for ch = (subseq base-text i (1+ i))
                  for adv = (text-advance ch fs fam wt fst)
                  for slot = (+ adv extra)
                  do (push (make-box :kind :text :style base-style :element base-el
                                     :text ch
                                     :x (+ pen (/ (max 0d0 (- slot adv)) 2d0))
                                     :y ann-extra
                                     :w adv :h base-h :baseline base-asc)
                           kids)
                     (incf pen slot)))
          (push (make-box :kind :text :style base-style :element base-el :text base-text
                          :tag (unless (eq base-el el) (dom-element-tag base-el))
                          :id (unless (eq base-el el) (dom-element-id base-el))
                          :x (if (plusp rtc-w) 0d0 (/ (- ruby-w base-w) 2d0))
                          :y ann-extra
                          :w base-w :h base-h :baseline base-asc)
                kids)))
    (when (plusp (length rtc-text))
      (push (make-box :kind :text :style rtc-style :element rtc :text rtc-text
                      :tag (dom-element-tag rtc) :id (dom-element-id rtc)
                      :x base-w :y 0d0
                      :w rtc-w :h base-h :baseline base-asc)
            kids))
    (setf (box-children box) (nreverse kids))
    box)))

(defun math-operator-form (el)
  "prefix, infix, or postfix. The form attribute wins. Otherwise the
operator's place among its siblings decides."
  (let ((raw (string-downcase (string-trim '(#\space #\newline #\tab #\return)
                                           (or (dom-attr el "form") "")))))
    (if (member raw '("prefix" "infix" "postfix") :test #'string=)
        raw
        (let* ((parent (dom-node-parent el))
               (sibs (and (dom-element-p parent)
                          (remove-if-not
                           (lambda (c)
                             (and (dom-element-p c)
                                  (dom-element-style c)
                                  (not (eq (computed-display (dom-element-style c)) :none))))
                           (dom-node-children parent)))))
          (cond
            ((or (null sibs) (eq el (first sibs))) "prefix")
            ((eq el (car (last sibs))) "postfix")
            (t "infix"))))))

(defun math-operator-gaps (el)
  "lspace and rspace, in ems. An infix operator keeps 5/18 em on each
side, and a comma keeps a thin space after it. Fences and a prefix or
postfix operator stay tight."
  (let ((text (string-trim '(#\space #\newline #\tab #\return) (inline-text el)))
        (form (math-operator-form el)))
    (cond
      ((member text '("(" ")" "[" "]" "{" "}" "|") :test #'string=)
       (values 0d0 0d0))
      ((string= text ",")
       (values 0d0 (/ 3d0 18d0)))
      ((or (string= form "prefix") (string= form "postfix"))
       (values 0d0 0d0))
      (t (values (/ 5d0 18d0) (/ 5d0 18d0))))))

(defun math-token-box (el)
  "One math token, measured in its own font."
  (let* ((st (dom-element-style el))
         (text (string-trim '(#\space #\newline #\tab #\return) (inline-text el)))
         (fs (if st (computed-font-size st) 16d0))
         (fam (if st (computed-font-family st) "serif"))
         (wt (if st (computed-font-weight st) :normal))
         (fst (if st (computed-font-style st) :normal))
         (adv (if (plusp (length text)) (text-advance text fs fam wt fst) 0d0))
         (asc (font-ascent fs fam wt fst))
         (desc (font-descent fs fam wt fst)))
    (make-box :kind :text :style st :element el :text text
              :tag (dom-element-tag el) :id (dom-element-id el)
              :w adv :h (+ asc desc) :baseline asc)))

(defun layout-math-script (el)
  "A superscript sits above the base and a subscript sits below it.
The script is the smaller second child."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (base-el (first kids))
         (script-el (second kids))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (sup (string-equal (dom-element-tag el) "msup")))
    (when (and base-el script-el)
      (let* ((base (math-token-box base-el))
             (script (math-token-box script-el))
             (shift (* em (if sup 0.4d0 0.48d0)))
             (base-y (if sup shift 0d0))
             (script-y (if sup 0d0 shift)))
        (setf (box-x base) 0d0
              (box-y base) base-y
              (box-x script) (box-w base)
              (box-y script) script-y)
        (make-box :kind :inline :style st :element el
                  :tag (dom-element-tag el) :id (dom-element-id el)
                  :w (+ (box-w base) (box-w script))
                  :h (max (+ base-y (box-h base))
                          (+ script-y (box-h script)))
                  :baseline (+ base-y (or (box-baseline base) 0d0))
                  :children (list base script))))))

(defun layout-math-fraction (el)
  "A numerator over a bar over a denominator. Both are centered and smaller."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (num-el (first kids))
         (den-el (second kids))
         (st (dom-element-style el)))
    (when (and num-el den-el)
      (let* ((num (math-token-box num-el))
             (den (math-token-box den-el))
             (gap 1d0)
             (bar 1d0)
             (pad 1d0)
             (inner (max (box-w num) (box-w den)))
             (bar-y (+ (box-h num) gap))
             (den-y (+ bar-y bar gap)))
        (setf (box-x num) (+ pad (/ (max 0d0 (- inner (box-w num))) 2d0))
              (box-y num) 0d0
              (box-x den) (+ pad (/ (max 0d0 (- inner (box-w den))) 2d0))
              (box-y den) den-y)
        (make-box :kind :inline :style st :element el
                  :tag (dom-element-tag el) :id (dom-element-id el)
                  :w (+ inner (* 2 pad))
                  :h (+ den-y (box-h den))
                  :baseline (+ bar-y (* bar 0.5d0))
                  :children (list num den))))))

(defun layout-math-subsup (el)
  "A base with a subscript and a superscript in one column."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (base-el (first kids))
         (sub-el (second kids))
         (sup-el (third kids))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0)))
    (when (and base-el sub-el sup-el)
      (let* ((base (math-token-box base-el))
             (sub (math-token-box sub-el))
             (sup (math-token-box sup-el))
             (base-y (* em 0.4d0))
             (sub-y (+ base-y (* em 0.29d0)))
             (script-w (max (box-w sub) (box-w sup))))
        (setf (box-x base) 0d0
              (box-y base) base-y
              (box-x sub) (box-w base)
              (box-y sub) sub-y
              (box-x sup) (box-w base)
              (box-y sup) 0d0)
        (make-box :kind :inline :style st :element el
                  :tag (dom-element-tag el) :id (dom-element-id el)
                  :w (+ (box-w base) script-w)
                  :h (max (+ base-y (box-h base))
                          (+ sub-y (box-h sub))
                          (box-h sup))
                  :baseline (+ base-y (or (box-baseline base) 0d0))
                  :children (list base sub sup))))))

(defun layout-math-limit (el)
  "An accent over or under a base. The narrower one is centered."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (base-el (first kids))
         (script-el (second kids))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (over (string-equal (dom-element-tag el) "mover")))
    (when (and base-el script-el)
      (let* ((base (math-token-box base-el))
             (script (math-token-box script-el))
             (gap (* em 0.15d0))
             (w (max (box-w base) (box-w script))))
        (setf (box-x base) (/ (max 0d0 (- w (box-w base))) 2d0)
              (box-x script) (/ (max 0d0 (- w (box-w script))) 2d0))
        (if over
            (setf (box-y script) 0d0
                  (box-y base) (+ (box-h script) gap))
            (setf (box-y base) 0d0
                  (box-y script) (+ (box-h base) gap)))
        (make-box :kind :inline :style st :element el
                  :tag (dom-element-tag el) :id (dom-element-id el)
                  :w w
                  :h (if over
                         (+ (box-y base) (box-h base))
                         (+ (box-y script) (box-h script)))
                  :baseline (if over
                                (+ (box-y base) (or (box-baseline base) 0d0))
                                (or (box-baseline base) 0d0))
                  :children (list base script))))))

(defun math-length (raw em)
  "A math length in pixels. em is the element's font size."
  (let ((s (string-trim '(#\space #\newline #\tab #\return) (or raw ""))))
    (when (plusp (length s))
      (let ((len (parse-one-length (css-tokenize s))))
        (cond
          ((and (consp len) (eq (car len) :px)) (float (cdr len) 1d0))
          ((and (consp len) (eq (car len) :em)) (* (cdr len) em))
          ((and (consp len) (eq (car len) :%)) (* 0.01d0 (cdr len) em))
          (t nil))))))

(defun layout-math-space (el)
  "mspace width is horizontal. height sits above the baseline and depth below it."
  (let* ((st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (w (or (math-length (dom-attr el "width") em) 0d0))
         (h (or (math-length (dom-attr el "height") em) 0d0))
         (d (or (math-length (dom-attr el "depth") em) 0d0)))
    (make-box :kind :inline :style st :element el
              :tag (dom-element-tag el) :id (dom-element-id el)
              :w (max 0d0 w) :h (max 0d0 (+ h d)) :baseline (max 0d0 h))))

(defun math-cell-content (mtd)
  "The contents of a math cell, shrunk to the line they occupy."
  (let* ((st (or (dom-element-style mtd)
                 (and (dom-element-p (dom-node-parent mtd))
                      (dom-element-style (dom-node-parent mtd)))))
         (flow (layout-inline-run (dom-node-children mtd) 0d0 0d0 800d0 st))
         (kids nil)
         (w 0d0))
    (dolist (line (box-children flow))
      (dolist (c (box-children line))
        (translate-box c (box-x line) (box-y line))
        (setf w (max w (+ (box-x c) (box-w c))))
        (push c kids)))
    (make-box :kind :inline :w w :h (box-h flow)
              :baseline (or (and kids (box-baseline (car kids))) 0d0)
              :children (nreverse kids))))

(defun layout-math-table (el)
  "Rows and columns. A column is as wide as its widest cell, and each cell's
contents are centered. A row is at least the math strut."
  (let* ((rows (remove-if-not (lambda (c)
                                (and (dom-element-p c)
                                     (member (dom-element-tag c) '("mtr" "mlabeledtr")
                                             :test #'string=)))
                              (dom-node-children el)))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (min-row (* em (/ 25.34d0 16d0)))
         (grid nil)
         (ncols 0))
    (dolist (row rows)
      (let ((cells nil))
        (dolist (cell (dom-node-children row))
          (when (and (dom-element-p cell)
                     (string-equal (dom-element-tag cell) "mtd"))
            (push (cons cell (math-cell-content cell)) cells)))
        (setf cells (nreverse cells))
        (setf ncols (max ncols (length cells)))
        (push cells grid)))
    (setf grid (nreverse grid))
    (when (and grid (> ncols 0))
      (let ((cols (make-array ncols :initial-element 0d0))
            (row-h nil))
        (dolist (cells grid)
          (loop for i from 0
                for (nil . content) in cells
                do (setf (aref cols i) (max (aref cols i) (box-w content)))))
        (dolist (cells grid)
          (push (max min-row
                     (reduce #'max cells
                             :key (lambda (pair) (box-h (cdr pair)))
                             :initial-value 0d0))
                row-h))
        (setf row-h (nreverse row-h))
        (let ((table-w (reduce #'+ cols))
              (y 0d0)
              (row-boxes nil))
          (loop for cells in grid
                for row in rows
                for rh in row-h
                do (let ((x 0d0)
                         (cell-boxes nil))
                     (loop for i from 0
                           for (cell . content) in cells
                           for cw = (aref cols i)
                           do (let ((dx (/ (max 0d0 (- cw (box-w content))) 2d0))
                                    (dy (/ (max 0d0 (- rh (box-h content))) 2d0)))
                                (dolist (c (box-children content))
                                  (translate-box c dx dy))
                                (push (make-box :kind :inline
                                                :style (dom-element-style cell)
                                                :element cell
                                                :tag "mtd"
                                                :id (dom-element-id cell)
                                                :x x :y y :w cw :h rh
                                                :baseline (+ dy (or (box-baseline content) 0d0))
                                                :children (box-children content))
                                      cell-boxes))
                              (incf x cw))
                     (push (make-box :kind :block
                                     :style (dom-element-style row)
                                     :element row
                                     :tag (dom-element-tag row)
                                     :id (dom-element-id row)
                                     :y y :w table-w :h rh
                                     :children (nreverse cell-boxes))
                           row-boxes)
                     (incf y rh)))
          (make-box :kind :inline :style st :element el
                    :tag (dom-element-tag el) :id (dom-element-id el)
                    :w table-w :h y :baseline (/ y 2d0)
                    :children (nreverse row-boxes)))))))

(defun layout-math-padded (el)
  "width sets the advance. lspace shifts the contents right and voffset shifts them up."
  (let* ((st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (content (math-cell-content el))
         (width (math-length (string-left-trim '(#\+ #\space)
                                               (or (dom-attr el "width") ""))
                             em))
         (lspace (or (math-length (dom-attr el "lspace") em) 0d0))
         (voffset (or (math-length (dom-attr el "voffset") em) 0d0)))
    (dolist (c (box-children content))
      (translate-box c lspace (- voffset)))
    (make-box :kind :inline :style st :element el
              :tag (dom-element-tag el) :id (dom-element-id el)
              :w (if width (max 0d0 width) (box-w content))
              :h (box-h content)
              :baseline (or (box-baseline content) 0d0)
              :children (box-children content))))

(defun layout-math-enclose (el)
  "The enclosure is the size of its contents. The notation is painted on that box."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (st (dom-element-style el))
         (pieces nil)
         (x 0d0)
         (asc 0d0))
    (dolist (kid kids)
      (let ((piece (math-piece kid)))
        (when piece
          (setf (box-x piece) x)
          (incf x (box-w piece))
          (setf asc (max asc (or (box-baseline piece) 0d0)))
          (push piece pieces))))
    (when pieces
      (dolist (piece pieces)
        (setf (box-y piece) (- asc (or (box-baseline piece) 0d0))))
      (make-box :kind :inline :style st :element el
                :tag (dom-element-tag el) :id (dom-element-id el)
                :w x
                :h (reduce #'max pieces
                           :key (lambda (p) (+ (box-y p) (box-h p)))
                           :initial-value 0d0)
                :baseline asc
                :children (nreverse pieces)))))

(defun display-math-p (el)
  "True when EL is inside a display=block math element."
  (loop for node = (dom-node-parent el) then (dom-node-parent node)
        while (dom-element-p node)
        thereis (and (string-equal (dom-element-tag node) "math")
                     (dom-element-style node)
                     (eq (computed-display (dom-element-style node)) :block))))

(defun layout-math-underover-limits (el)
  "Display-style limits: overscript, base, underscript, each centered."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (base-el (first kids))
         (under-el (second kids))
         (over-el (third kids))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0)))
    (when (and base-el under-el over-el)
      (let* ((base (math-token-box base-el))
             (under (math-token-box under-el))
             (over (math-token-box over-el))
             (gap (* em 0.15d0))
             (w (max (box-w base) (box-w under) (box-w over))))
        (setf (box-y over) 0d0
              (box-y base) (+ (box-h over) gap)
              (box-y under) (+ (box-y base) (box-h base) gap)
              (box-x base) (/ (max 0d0 (- w (box-w base))) 2d0)
              (box-x under) (/ (max 0d0 (- w (box-w under))) 2d0)
              (box-x over) (/ (max 0d0 (- w (box-w over))) 2d0))
        (make-box :kind :inline :style st :element el
                  :tag (dom-element-tag el) :id (dom-element-id el)
                  :w w
                  :h (+ (box-y under) (box-h under))
                  :baseline (+ (box-y base) (or (box-baseline base) 0d0))
                  :children (list base under over))))))

(defun layout-math-underover (el)
  "Inline limits sit beside the base. Display limits stack above and below it."
  (if (display-math-p el)
      (layout-math-underover-limits el)
      (layout-math-subsup el)))

(defun layout-script-column (sub-el sup-el em x base-y)
  "One subscript and superscript sharing a column at X. Returns the width and the boxes."
  (let ((sub (and sub-el
                  (not (string-equal (dom-element-tag sub-el) "none"))
                  (math-piece sub-el)))
        (sup (and sup-el
                  (not (string-equal (dom-element-tag sup-el) "none"))
                  (math-piece sup-el))))
    (let ((w (max (if sub (box-w sub) 0d0)
                  (if sup (box-w sup) 0d0))))
      (when sub
        (setf (box-x sub) x
              (box-y sub) (+ base-y (* em 0.29d0))))
      (when sup
        (setf (box-x sup) x
              (box-y sup) 0d0))
      (values w (remove nil (list sub sup))))))

(defun layout-math-multiscripts (el)
  "Postscripts sit to the right of the base and prescripts sit to the left.
Each pair shares a column, with the superscript above the subscript."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (base-el (first kids))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (pre nil)
         (post nil)
         (after nil))
    (dolist (kid (rest kids))
      (cond
        ((string-equal (dom-element-tag kid) "mprescripts")
         (setf after t))
        (after (push kid pre))
        (t (push kid post))))
    (setf pre (nreverse pre)
          post (nreverse post))
    (when base-el
      (let* ((base (math-piece base-el))
             (base-y (* em 0.4d0))
             (pre-w 0d0)
             (pieces nil))
        (loop for tail on pre by #'cddr
              do (multiple-value-bind (w boxes)
                     (layout-script-column (first tail) (second tail) em pre-w base-y)
                   (incf pre-w w)
                   (setf pieces (append pieces boxes))))
        (setf (box-x base) pre-w
              (box-y base) base-y)
        (push base pieces)
        (let ((x (+ pre-w (box-w base))))
          (loop for tail on post by #'cddr
                do (multiple-value-bind (w boxes)
                       (layout-script-column (first tail) (second tail) em x base-y)
                     (incf x w)
                     (setf pieces (append pieces boxes))))
          (make-box :kind :inline :style st :element el
                    :tag (dom-element-tag el) :id (dom-element-id el)
                    :w x
                    :h (reduce #'max pieces
                               :key (lambda (p) (+ (box-y p) (box-h p)))
                               :initial-value 0d0)
                    :baseline (+ base-y (or (box-baseline base) 0d0))
                    :children pieces))))))

(defun math-piece (el)
  "One child of a square root: a script, a fraction, or a token."
  (cond
    ((member (dom-element-tag el) '("msup" "msub") :test #'string=)
     (layout-math-script el))
    ((string-equal (dom-element-tag el) "msubsup")
     (layout-math-subsup el))
    ((string-equal (dom-element-tag el) "mfrac")
     (layout-math-fraction el))
    ((member (dom-element-tag el) '("mover" "munder") :test #'string=)
     (layout-math-limit el))
    ((string-equal (dom-element-tag el) "munderover")
     (layout-math-underover el))
    ((string-equal (dom-element-tag el) "menclose")
     (layout-math-enclose el))
    ((string-equal (dom-element-tag el) "mmultiscripts")
     (layout-math-multiscripts el))
    (t (math-token-box el))))

(defun layout-math-sqrt (el)
  "A radical. The sign takes about 0.55em, and a bar sits just above the radicand."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (gutter (* em 0.55d0))
         (top (* em 0.16d0))
         (tail (* em 0.2d0))
         (pieces nil)
         (x 0d0)
         (asc 0d0))
    (dolist (kid kids)
      (let ((piece (math-piece kid)))
        (when piece
          (when (string-equal (dom-element-tag kid) "mo")
            (multiple-value-bind (ls rs) (math-operator-gaps kid)
              (incf x (* ls em))
              (setf (box-x piece) x)
              (incf x (+ (box-w piece) (* rs em)))))
          (unless (string-equal (dom-element-tag kid) "mo")
            (setf (box-x piece) x)
            (incf x (box-w piece)))
          (setf asc (max asc (or (box-baseline piece) 0d0)))
          (push piece pieces))))
    (when pieces
      (dolist (piece pieces)
        (incf (box-x piece) gutter)
        (setf (box-y piece) (+ top (- asc (or (box-baseline piece) 0d0)))))
      (make-box :kind :inline :style st :element el
                :tag (dom-element-tag el) :id (dom-element-id el)
                :w (+ gutter x)
                :h (+ tail
                      (reduce #'max pieces
                              :key (lambda (p) (+ (box-y p) (box-h p)))
                              :initial-value 0d0))
                :baseline (+ top asc)
                :children (nreverse pieces)))))

(defun layout-math-root (el)
  "An nth root. The index is half size and sits in the radical's upper corner."
  (let* ((kids (remove-if-not #'dom-element-p (dom-node-children el)))
         (base-el (first kids))
         (index-el (second kids))
         (st (dom-element-style el))
         (em (if st (computed-font-size st) 16d0))
         (gutter (* em (+ 0.55d0 (/ 5d0 18d0))))
         (top (* em 0.16d0))
         (tail (* em 0.2d0))
         (base (and base-el (math-piece base-el))))
    (when base
      (setf (box-x base) gutter
            (box-y base) top)
      (let ((children (list base))
            (bottom (+ top (box-h base))))
        (when index-el
          (let ((index (math-token-box index-el)))
            (setf (box-x index) (* em (/ 5d0 18d0))
                  (box-y index) 0d0)
            (push index children)
            (setf bottom (max bottom (box-h index)))))
        (make-box :kind :inline :style st :element el
                  :tag (dom-element-tag el) :id (dom-element-id el)
                  :w (+ gutter (box-w base))
                  :h (+ bottom tail)
                  :baseline (+ top (or (box-baseline base) 0d0))
                  :children (nreverse children))))))

(defun computed-unicode-bidi (style)
  (or (and style (style-value style :unicode-bidi)) :normal))

(defun bidi-isolate-element-p (element)
  (and (dom-element-p element)
       (member (computed-unicode-bidi (dom-element-style element))
               '(:isolate :isolate-override :plaintext))))

(defun bidi-isolate-chain (element)
  "Isolate ancestors of ELEMENT, outer first."
  (let ((chain nil))
    (loop for node = element then (dom-node-parent node)
          while (dom-element-p node)
          do (when (bidi-isolate-element-p node)
               (push node chain)))
    chain))

(defun bidi-chain-prefix-p (prefix chain)
  (and (<= (length prefix) (length chain))
       (loop for a in prefix for b in chain always (eq a b))))

(defun bidi-next-level (level odd)
  (if odd
      (if (oddp level) (+ level 2) (1+ level))
      (if (evenp level) (+ level 2) (1+ level))))

(defun bidi-class-keyword (ch)
  (sb-unicode:bidi-class ch))

(defun bidi-removed-p (class)
  (member class '(:bn :lre :rle :lro :rlo :pdf)))

(defun bidi-ni-p (class)
  (member class '(:on :ws :s :b :lri :rli :fsi :pdi)))

(defun bidi-neutral-strong (class)
  (cond ((eq class :l) :l)
        ((member class '(:r :en :an)) :r)))

(defun bidi-resolve-classes (classes paragraph)
  "Resolve embedding levels for CLASSES. Removed controls keep a NIL level."
  (let* ((n (length classes))
         (types (make-array n :initial-contents classes))
         (levels (make-array n :initial-element paragraph))
         (removed (make-array n :initial-element nil))
         (stack (list (list paragraph nil)))
         (overflow 0)
         (overflow-isolate 0)
         (isolate-count 0))
    (labels ((current () (car stack))
             (push-level (level override isolate)
               (if (and (<= level 125) (zerop overflow) (zerop overflow-isolate))
                   (push (list level override) stack)
                   (if isolate (incf overflow-isolate) (incf overflow)))))
      (loop for i from 0 below n
            for class = (aref types i)
            do (case class
                 (:lre (push-level (bidi-next-level (first (current)) nil) nil nil)
                       (setf (aref removed i) t))
                 (:rle (push-level (bidi-next-level (first (current)) t) nil nil)
                       (setf (aref removed i) t))
                 (:lro (push-level (bidi-next-level (first (current)) nil) :l nil)
                       (setf (aref removed i) t))
                 (:rlo (push-level (bidi-next-level (first (current)) t) :r nil)
                       (setf (aref removed i) t))
                 (:pdf (cond ((plusp overflow-isolate))
                             ((plusp overflow) (decf overflow))
                             ((cdr stack) (pop stack)))
                       (setf (aref removed i) t))
                 (:bn (setf (aref removed i) t))
                 ((:lri :rli :fsi)
                  (incf isolate-count)
                  (setf (aref levels i) (first (current)))
                  (push-level (bidi-next-level (first (current)) (eq class :rli)) nil t))
                 (:pdi
                  (cond ((plusp overflow-isolate) (decf overflow-isolate))
                        ((plusp isolate-count)
                         (setf overflow 0)
                         (loop while (and (cdr stack) (cddr stack)) do (pop stack))
                         (when (cdr stack) (pop stack))
                         (decf isolate-count)))
                  (setf (aref levels i) (first (current))))
                 (t
                  (setf (aref levels i) (first (current)))
                  (case (second (current))
                    (:l (setf (aref types i) :l))
                    (:r (setf (aref types i) :r))))))
      ;; Weak types, then neutrals, then implicit levels, on each isolating run.
      ;; Isolates in this engine are CSS boxes, so one run covers the sequence.
      (let ((last :l)
            (sos (if (oddp paragraph) :r :l)))
        (setf last sos)
        (loop for i from 0 below n
              unless (aref removed i)
                do (let ((class (aref types i)))
                     (cond
                       ((eq class :nsm) (setf (aref types i) last))
                       ((eq class :en)
                        (when (eq last :al) (setf (aref types i) :an)))
                       ((eq class :al) (setf (aref types i) :r) (setf last :r))
                       ((member class '(:l :r)) (setf last class)))))
        (setf last sos)
        (loop for i from 0 below n
              unless (aref removed i)
                do (let ((class (aref types i)))
                     (when (and (eq class :en) (eq last :l))
                       (setf (aref types i) :l))
                     (when (member (aref types i) '(:l :r))
                       (setf last (aref types i)))
                     (when (member (aref types i) '(:es :cs :et))
                       (setf (aref types i) :on))))
        (let ((i 0))
          (loop while (< i n)
                do (if (or (aref removed i) (not (bidi-ni-p (aref types i))))
                       (incf i)
                       (let ((start i)
                             (before (or (loop for j from (1- i) downto 0
                                               when (and (not (aref removed j))
                                                         (bidi-neutral-strong (aref types j)))
                                                 return (bidi-neutral-strong (aref types j)))
                                         sos)))
                         (loop while (and (< i n)
                                          (or (aref removed i) (bidi-ni-p (aref types i))))
                               do (incf i))
                         (let* (                                (after (or (loop for j from i below n
                                                 when (and (not (aref removed j))
                                                           (bidi-neutral-strong (aref types j)))
                                                   return (bidi-neutral-strong (aref types j)))
                                           (if (oddp paragraph) :r :l)))
                                (fill (if (eq before after) before
                                          (if (oddp paragraph) :r :l))))
                           (loop for j from start below i
                                 unless (aref removed j)
                                   do (setf (aref types j) fill)))))))
        (loop for i from 0 below n
              unless (aref removed i)
                do (let ((level (aref levels i))
                         (class (aref types i)))
                     (setf (aref levels i)
                           (if (evenp level)
                               (cond ((eq class :r) (1+ level))
                                     ((member class '(:an :en)) (+ level 2))
                                     (t level))
                               (cond ((member class '(:l :en :an)) (1+ level))
                                     (t level)))))))
      (values levels removed types))))

(defun bidi-visual-indices (levels removed)
  "Left-to-right visual order of the characters that were not removed."
  (let* ((kept (loop for i from 0 below (length levels)
                     unless (aref removed i) collect i))
         (order (coerce kept 'vector))
         (max-level (loop for i across order maximize (aref levels i) into m finally (return (or m 0))))
         (min-odd (loop for i across order
                        for level = (aref levels i)
                        when (and (integerp level) (oddp level)) minimize level into m
                        finally (return m))))
    ;; SBCL initializes MINIMIZE to 0, and 0 is true, so require a real odd level.
    (when (and (integerp min-odd) (oddp min-odd) (plusp (length order)))
      (loop for level from max-level downto min-odd
            do (let ((i 0)
                     (n (length order)))
                 (loop while (< i n)
                       do (if (< (aref levels (aref order i)) level)
                              (incf i)
                              (let ((start i))
                                (loop while (and (< i n)
                                                 (>= (aref levels (aref order i)) level))
                                      do (incf i))
                                (loop for a from start below i
                                      for b from (1- i) downto start
                                      while (< a b)
                                      do (rotatef (aref order a) (aref order b)))))))))
    (coerce order 'list)))

(defun bidi-box-chain (box &optional container)
  (let ((el (box-element box)))
    (bidi-isolate-chain (cond ((dom-element-p el) el)
                              ((and el (dom-node-parent el)) (dom-node-parent el))
                              (t container)))))

(defun bidi-paragraph-level (style)
  (if (eq (computed-direction style) :rtl) 1 0))

(defun bidi-strong-level (ch)
  "0 for a strong LTR character, 1 for a strong RTL character, otherwise NIL."
  (case (sb-unicode:bidi-class ch)
    (:l 0)
    ((:r :al) 1)))

(defun bidi-box-first-strong (box)
  (when (and (eq (box-kind box) :text) (stringp (box-text box)))
    (loop for ch across (box-text box)
          thereis (bidi-strong-level ch))))

(defun bidi-nested-isolate-p (box style)
  "True when BOX sits inside an isolate nested in the plaintext container STYLE."
  (let* ((chain (bidi-box-chain box))
         (tail (member-if (lambda (el) (eq (dom-element-style el) style)) chain)))
    (and tail (cdr tail))))

(defun bidi-boxes-first-strong (boxes style)
  (loop for box in boxes
        for level = (unless (bidi-nested-isolate-p box style)
                      (bidi-box-first-strong box))
        when level return level))

(defun bidi-items-first-strong-level (items)
  "Paragraph level from the first strong character, skipping nested isolates."
  (or (loop for item in items
            thereis (and (eq (car item) :box)
                         (bidi-box-first-strong (cdr item))))
      0))

(defun plaintext-line-levels (lines paras style)
  "Base level of each plaintext paragraph, shared by that paragraph's wrapped lines."
  (let ((levels (make-hash-table)))
    (loop for line in lines
          for para in paras
          do (unless (nth-value 1 (gethash para levels))
               (setf (gethash para levels)
                     (or (loop for other in lines
                               for other-para in paras
                               for level = (and (= other-para para)
                                                (bidi-boxes-first-strong other style))
                               when level return level)
                         0))))
    (mapcar (lambda (para) (gethash para levels 0)) paras)))

(defun bidi-visual-text (text paragraph)
  "TEXT in left-to-right visual order at PARAGRAPH level, with RTL mirroring."
  (let ((text (or text "")))
    (if (zerop (length text))
        text
        (let ((classes (loop for ch across text collect (bidi-class-keyword ch))))
          (multiple-value-bind (levels removed)
              (bidi-resolve-classes classes (or paragraph 0))
            (coerce
             (loop for i in (bidi-visual-indices levels removed)
                   for ch = (char text i)
                   unless (bidi-control-p ch)
                     collect (if (oddp (or (aref levels i) 0))
                                 (or (sb-unicode:bidi-mirroring-glyph ch) ch)
                                 ch))
             'string))))))

(defun field-paragraph-level (style paragraph)
  "Base bidi level of one textarea paragraph. Plaintext uses the first strong
character of PARAGRAPH, or LTR when none is found."
  (cond
    ((null style) 0)
    ((eq (computed-unicode-bidi style) :plaintext)
     (or (and paragraph
              (loop for ch across paragraph
                    thereis (bidi-strong-level ch)))
         0))
    ((eq (computed-direction style) :rtl) 1)
    (t 0)))

(defun bidi-piece-box (box text level)
  (let* ((st (box-style box))
         (shown (or text ""))
         (fs (if st (computed-font-size st) 16d0))
         (fam (if st (computed-font-family st) '("serif")))
         (wt (if st (computed-font-weight st) :normal))
         (fst (if st (computed-font-style st) :normal))
         (spacing (if st (computed-letter-spacing st) 0d0))
         (adv (spaced-advance shown fs fam wt fst spacing))
         (step (spaced-cursor shown fs fam wt fst spacing)))
    (make-box :kind :text :style st :text shown
              :element (box-element box) :tag (box-tag box) :id (box-id box)
              :w adv :advance step :h (box-h box) :baseline (box-baseline box)
              :bidi-level level)))

(defun bidi-emit-text-box (box chars)
  "Keep BOX when its characters stay together. CHARS is visual (index . level)."
  (let* ((text (or (box-text box) ""))
         (indices (mapcar #'car chars))
         (kept (loop for i from 0 below (length text)
                     unless (bidi-control-p (char text i)) collect i)))
    (cond
      ((null chars) nil)
      ((and (equal indices kept)
            (every (lambda (cell) (eql (cdr cell) (cdr (first chars)))) chars))
       (setf (box-bidi-level box) (or (cdr (first chars)) 0))
       (list box))
      ((and (equal indices (reverse kept))
            (every (lambda (cell) (eql (cdr cell) (cdr (first chars)))) chars))
       (setf (box-bidi-level box) (or (cdr (first chars)) 0))
       (list box))
      (t
       (let ((pieces nil)
             (run nil))
         (labels ((flush ()
                    (when run
                      (let* ((ordered (sort (mapcar #'car run) #'<))
                             (start (first ordered))
                             (end (1+ (car (last ordered))))
                             (level (cdr (first run))))
                        (push (bidi-piece-box box (subseq text start end) (or level 0)) pieces)
                        (setf run nil)))))
           (dolist (cell chars)
             (if (and run
                      (= (abs (- (car cell) (car (first run)))) 1)
                      (eql (cdr cell) (cdr (first run))))
                 (push cell run)
                 (progn (flush) (push cell run))))
           (flush))
         (nreverse pieces))))))

(defun reorder-bidi-items (items paragraph)
  "Return ITEMS' boxes in visual order. An isolate is one neutral in the parent."
  (let ((classes nil)
        (owners nil))
    (dolist (item items)
      (cond
        ((eq (car item) :isolate)
         (push :on classes)
         (push item owners))
        ((and (eq (box-kind (cdr item)) :text)
              (plusp (length (or (box-text (cdr item)) ""))))
         (loop for ch across (box-text (cdr item))
               for index from 0
               do (push (bidi-class-keyword ch) classes)
                  (push (cons (cdr item) index) owners)))
        (t
         (push :on classes)
         (push (cdr item) owners))))
    (setf classes (nreverse classes)
          owners (nreverse owners))
    (if (null classes)
        (mapcar (lambda (item) (if (eq (car item) :isolate) (cdr item) (list (cdr item)))) items)
        (multiple-value-bind (levels removed) (bidi-resolve-classes classes paragraph)
          (let ((visual (bidi-visual-indices levels removed))
                (out nil)
                (run-box nil)
                (run-chars nil))
            (labels ((flush-run ()
                       (when run-box
                         (setf out (nconc out (bidi-emit-text-box run-box (nreverse run-chars))))
                         (setf run-box nil run-chars nil))))
              (dolist (slot visual)
                (let ((owner (nth slot owners)))
                  (cond
                    ((and (consp owner) (box-p (car owner)))
                     (if (eq run-box (car owner))
                         (push (cons (cdr owner) (aref levels slot)) run-chars)
                         (progn (flush-run)
                                (setf run-box (car owner)
                                      run-chars (list (cons (cdr owner) (aref levels slot)))))))
                    ((and (consp owner) (eq (car owner) :isolate))
                     (flush-run)
                     (setf out (nconc out (second owner))))
                    (t
                     (flush-run)
                     (setf out (nconc out (list owner)))))))
              (flush-run))
            out)))))

(defun line-edge-space-p (box)
  (and (eq (box-kind box) :text)
       (let ((text (box-text box)))
         (and (stringp text)
              (plusp (length text))
              (every (lambda (ch) (member ch '(#\space #\tab #\newline #\return)))
                     text)))))

(defun trim-line-edges (line style)
  "Drop collapsible spaces at the start and end of LINE."
  (if (member (computed-white-space style) '(:pre :pre-wrap :break-spaces))
      line
      (let ((trimmed line))
        (loop while (and trimmed (line-edge-space-p (car trimmed)))
              do (pop trimmed))
        (loop while (and trimmed (line-edge-space-p (car (last trimmed))))
              do (setf trimmed (butlast trimmed)))
        trimmed)))

(defun same-text-paint-p (a b)
  (and (eq (box-kind a) :text) (eq (box-kind b) :text)
       (plusp (length (or (box-text a) "")))
       (plusp (length (or (box-text b) "")))
       (let ((sa (box-style a))
             (sb (box-style b)))
         (and sa sb
              (= (computed-font-size sa) (computed-font-size sb))
              (equal (computed-font-family sa) (computed-font-family sb))
              (equal (computed-font-weight sa) (computed-font-weight sb))
              (equal (computed-font-style sa) (computed-font-style sb))
              (equal (computed-color sa) (computed-color sb))
              (= (float (or (computed-letter-spacing sa) 0d0) 1d0)
                 (float (or (computed-letter-spacing sb) 0d0) 1d0))))))

(defun visual-box-text (box)
  (let* ((text (or (box-text box) ""))
         (level (or (box-bidi-level box) 0))
         (shown (if (oddp level)
                    (map 'string
                         (lambda (ch)
                           (or (sb-unicode:bidi-mirroring-glyph ch) ch))
                         text)
                    text)))
    (if (oddp level) (reverse shown) shown)))

(defun arabic-letter-p (ch)
  (eq (sb-unicode:bidi-class ch) :al))

(defun cursive-boundary-p (left right)
  "Arabic letters join across an inline boundary when the style does not change."
  (let ((a (visual-box-text left))
        (b (visual-box-text right)))
    (and (plusp (length a))
         (plusp (length b))
         (arabic-letter-p (char a (1- (length a))))
         (arabic-letter-p (char b 0)))))

(defun merge-bidi-text-runs (boxes)
  "Join adjacent Arabic runs that must shape as one span, including across inline boxes."
  (unless (some (lambda (box) (oddp (or (box-bidi-level box) 0))) boxes)
    (return-from merge-bidi-text-runs boxes))
  (let ((out nil))
    (dolist (box boxes)
      (let ((prev (car out)))
        (if (and prev (same-text-paint-p prev box) (cursive-boundary-p prev box))
            (let* ((st (box-style prev))
                   (text (concatenate 'string (visual-box-text prev) (visual-box-text box)))
                   (size (computed-font-size st))
                   (family (computed-font-family st))
                   (weight (computed-font-weight st))
                   (fstyle (computed-font-style st))
                   (spacing (computed-letter-spacing st)))
              (setf (box-text prev) text
                    (box-bidi-level prev) 0
                    (box-w prev) (spaced-advance text size family weight fstyle spacing)
                    (box-advance prev) (spaced-cursor text size family weight fstyle spacing)))
            (push box out))))
    (nreverse out)))

(defun reorder-inline-line (boxes style &optional base-level container)
  "Reorder one line by the Unicode bidi algorithm, isolating dir/bdi boxes."
  (labels ((level-style (chain)
             (if chain
                 (dom-element-style (car (last chain)))
                 style))
           (isolate-strong-p (items)
             (some (lambda (item)
                     (and (eq (car item) :box)
                          (bidi-box-first-strong (cdr item))))
                   items))
           (direction-level (chain items)
             (let* ((el (and chain (car (last chain))))
                    (explicit (and el (member (html-dir-state el) '("ltr" "rtl")
                                              :test #'equal)))
                    (st (if (and explicit (not (isolate-strong-p items)))
                            style
                            (level-style chain))))
               (cond
                 ((and (integerp base-level)
                       (eq st style)
                       (eq (computed-unicode-bidi st) :plaintext))
                  base-level)
                 ((eq (computed-unicode-bidi st) :plaintext)
                  (bidi-items-first-strong-level items))
                 (t (bidi-paragraph-level st)))))
           (take (rest chain)
             (let ((items nil))
               (loop while rest
                     for box = (car rest)
                     for box-chain = (bidi-box-chain box container)
                     do (cond
                          ((not (bidi-chain-prefix-p chain box-chain))
                           (return))
                          ((equal chain box-chain)
                           (push (cons :box box) items)
                           (pop rest))
                          (t
                           (let ((next (nth (length chain) box-chain)))
                             (multiple-value-bind (inner more)
                                 (take rest (append chain (list next)))
                               (push (list :isolate inner) items)
                               (setf rest more))))))
               (setf items (nreverse items))
               (values (reorder-bidi-items items (direction-level chain items))
                       rest))))
    (take boxes nil)))

(defun element-language (el)
  (loop for n = el then (dom-node-parent n)
        while (dom-element-p n)
        for lang = (dom-attr n "lang")
        when (and lang (plusp (length lang)))
          return lang))

(defun dutch-lang-p (lang)
  (let ((s (string-downcase (or lang ""))))
    (or (string= s "nl")
        (and (>= (length s) 3) (string= (subseq s 0 3) "nl-")))))

(defun first-letter-space-p (c)
  (or (whitespace-char-p c)
      (member (char-code c) '(#x00a0 #x2002 #x2003 #x2009 #x2007 #x202f))))

(defun first-letter-end (text lang)
  "End index of the first-letter unit, including leading punctuation."
  (let ((n (length text))
        (i 0))
    (loop while (and (< i n) (first-letter-space-p (char text i)))
          do (incf i))
    (loop while (and (< i n)
                     (not (alphanumericp (char text i)))
                     (not (first-letter-space-p (char text i))))
          do (incf i))
    (when (and (< i n) (alphanumericp (char text i)))
      (let ((a (char text i)))
        (incf i)
        (when (and (dutch-lang-p lang)
                   (< i n)
                   (or (and (char= a #\I) (char= (char text i) #\J))
                       (and (char= a #\i) (char= (char text i) #\j))))
          (incf i)))
      i)))

(defun last-line-box (box)
  "Last line box inside BOX, ignoring lines inside nested inline-blocks."
  (let ((found nil))
    (labels ((walk (b)
               (dolist (c (box-children b))
                 (cond ((eq (box-kind c) :line)
                        (setf found c)
                        (walk c))
                       ((and (box-element c)
                             (box-style c)
                             (member (computed-display (box-style c))
                                     '(:inline-block :inline-flex :inline-grid :inline-table)))
                        nil)
                       (t (walk c))))))
      (walk box))
    found))

(defun baseline-aligned-item-p (item)
  (let ((align (and (box-style item) (computed-vertical-align (box-style item)))))
    (or (null align) (eq align :baseline))))

(defun line-baseline-offset (line)
  "Distance from the line top to the baseline of its baseline-aligned contents."
  (let ((base 0d0))
    (dolist (item (box-children line))
      (when (baseline-aligned-item-p item)
        (let ((b (if (plusp (box-baseline item)) (box-baseline item) (box-h item))))
          (setf base (max base (+ (- (box-y item) (box-y line)) b))))))
    (if (plusp base) base (box-h line))))

(defun inline-block-baseline (box)
  "An inline-block uses its last line baseline unless overflow is not visible."
  (let ((overflow (and (box-style box) (computed-overflow (box-style box)))))
    (if (member overflow '(:hidden :clip :scroll :auto))
        (box-h box)
        (let ((line (last-line-box box)))
          (if line
              (+ (- (box-y line) (box-y box)) (line-baseline-offset line))
              (box-h box))))))

(defun flex-box-for-item (container item)
  "Laid-out child of CONTAINER that came from flex ITEM."
  (cond
    ((dom-element-p item)
     (find item (box-children container) :key #'box-element :test #'eq))
    ((dom-text-p item)
     (find (dom-text-text item) (box-children container)
           :key #'box-text :test #'equal))
    (t nil)))

(defun flex-item-align (item container-style)
  (if (and (dom-element-p item)
           (dom-element-style item)
           (not (eq (computed-align-self (dom-element-style item)) :auto)))
      (computed-align-self (dom-element-style item))
      (computed-align-items container-style)))

(defun flex-item-baseline-offset (item-box)
  "Distance from ITEM-BOX top to its alignment baseline."
  (cond
    ((null item-box) 0d0)
    ((plusp (box-baseline item-box)) (box-baseline item-box))
    ((and (box-style item-box)
          (member (computed-display (box-style item-box)) '(:flex :inline-flex)))
     (flex-container-first-baseline item-box))
    (t (inline-block-baseline item-box))))

(defun flex-container-first-baseline (box)
  "First baseline of a flex container, from the startmost line or item."
  (let* ((style (box-style box))
         (el (box-element box)))
    (if (or (null style) (null el) (null (box-children box)))
        (box-h box)
        (let* ((dir (computed-flex-direction style))
               (row (member dir '(:row :row-reverse)))
               (wrap (member (computed-flex-wrap style) '(:wrap :wrap-reverse)))
               (items (if wrap
                          (flex-items el)
                          (remove-if #'out-of-flow-p (flex-items el))))
               (line-items items))
          (when (and wrap items)
            (multiple-value-bind (bt br bb bl) (border4 style)
              (multiple-value-bind (pt pr pb pl) (pad4 style (box-w box))
                (let* ((cw (max 0d0 (- (box-w box) bl br pl pr)))
                       (ch (max 0d0 (- (box-h box) bt bb pt pb)))
                       (inner (if row cw ch))
                       (gap (if row (computed-column-gap style) (computed-row-gap style)))
                       (bases (mapcar (lambda (it) (item-main-base it row cw)) items))
                       (lines (flex-line-indexes bases inner gap)))
                  (when lines
                    (setf line-items (mapcar (lambda (i) (nth i items)) (first lines))))))))
          (let* ((line-boxes (remove nil (mapcar (lambda (it) (flex-box-for-item box it))
                                                line-items)))
                 (aligned (loop for it in line-items
                                for kid = (flex-box-for-item box it)
                                when (and kid (eq (flex-item-align it style) :baseline))
                                  collect kid))
                 (chosen (or aligned
                             (let ((first (flex-box-for-item box (first items))))
                               (and first (list first)))
                             line-boxes)))
            (if chosen
                (loop for kid in chosen
                      maximize (+ (- (box-y kid) (box-y box))
                                  (flex-item-baseline-offset kid)))
                (box-h box)))))))

(defun inline-flex-baseline (box)
  "An inline-flex uses its flex container first baseline."
  (flex-container-first-baseline box))

(defun layout-inline-run (nodes x y width style &key (float-inset 0d0) (float-avoid 0d0) (float-span 0d0) avail-h first-letter lang container)
  (let ((font (computed-font-size style))
        (family (computed-font-family style))
        (weight (computed-font-weight style))
        (fstyle (computed-font-style style))
        (lh (used-line-height style))
        (white (computed-white-space style))
        (lines nil)
        (next-starts nil)
        (line-paras nil)
        (paragraph 0)
        (current nil)
        (current-w 0d0)
        (previous nil)
        (line-y 0d0)
        (ellipsized nil)
        (first-letter-done nil)
        (wrap-limit (max 1d0 (- width
                                (max 0d0 (used-text-indent style width))
                                (if (and (> float-span 0d0)
                                         (or (> float-inset 0d0) (> float-avoid 0d0)))
                                    (+ float-inset float-avoid)
                                    0d0)))))
    (labels (             (break-line (&optional clear)
               (push (nreverse current) lines)
               (push paragraph line-paras)
               (incf line-y lh)
               (when (and (member clear '(:left :right :both))
                          (< line-y float-span)
                          (or (and (member clear '(:left :both)) (> float-inset 0d0))
                              (and (member clear '(:right :both)) (> float-avoid 0d0))))
                 (setf line-y float-span))
               (push line-y next-starts)
               (setf current nil current-w 0d0 previous nil
                     wrap-limit (max 1d0 (- width
                                            (if (and (< line-y float-span)
                                                     (or (> float-inset 0d0) (> float-avoid 0d0)))
                                                (+ float-inset float-avoid)
                                                0d0)))))
             (keeps-together (st)
               "nowrap and pre glue to the previous run of the same kind."
               (and previous st
                    (member (computed-white-space previous) '(:nowrap :pre))
                    (member (computed-white-space st) '(:nowrap :pre))))
             (emit-word (text st &optional element)
               (when ellipsized
                 (return-from emit-word nil))
               (when (and first-letter (not first-letter-done) text
                          (not (first-letter-space-p (char text 0))))
                 (let* ((shown (transform-text text (computed-text-transform (or st style))))
                        (end (first-letter-end shown lang)))
                   (when end
                     (setf first-letter-done t)
                     (let ((*skip-text-transform* t))
                       (emit-word (subseq shown 0 end) first-letter element)
                       (when (< end (length shown))
                         (emit-word (subseq shown end) st element)))
                     (return-from emit-word nil))))
               (let ((use (or st style)))
                 (when (and (break-all-p use)
                            (not (member white '(:nowrap :pre)))
                            (> (length text) 1))
                   (let* ((shown (transform-text text (computed-text-transform use)))
                          (fs (computed-font-size use))
                          (fam (computed-font-family use))
                          (wt (computed-font-weight use))
                          (fst (computed-font-style use))
                          (spacing (computed-letter-spacing use))
                          (adv (spaced-advance shown fs fam wt fst spacing)))
                     (when (> (+ current-w adv) wrap-limit)
                       (let ((rest shown))
                         (loop while (plusp (length rest))
                               do (let ((room (if (> current-w 0d0)
                                                  (- wrap-limit current-w)
                                                  wrap-limit)))
                                    (when (and (> current-w 0d0)
                                               (or (<= room 0d0)
                                                   (> (spaced-advance (subseq rest 0 1)
                                                                      fs fam wt fst spacing)
                                                      room)))
                                      (break-line)
                                      (setf room wrap-limit))
                                    (let ((prefix (fit-prefix rest use (max 1d0 room))))
                                      (emit-word prefix st element)
                                      (setf rest (subseq rest (length prefix)))))))
                       (return-from emit-word nil))))
                 (when (and (break-word-p use)
                            (not (member white '(:nowrap :pre)))
                            (> (length text) 1))
                   (let* ((shown (transform-text text (computed-text-transform use)))
                          (adv (spaced-advance shown
                                               (computed-font-size use)
                                               (computed-font-family use)
                                               (computed-font-weight use)
                                               (computed-font-style use)
                                               (computed-letter-spacing use))))
                     (when (> adv wrap-limit)
                       (when (> current-w 0d0)
                         (break-line))
                       (dolist (part (split-to-width shown use (max 1d0 wrap-limit)))
                         (when (> current-w 0d0)
                           (break-line))
                         (emit-word part st element))
                       (return-from emit-word nil)))))
               (let* ((use (or st style))
                      (shown (transform-text text (computed-text-transform use)))
                      (fs (computed-font-size use))
                      (fam (computed-font-family use))
                      (wt (computed-font-weight use))
                      (fst (computed-font-style use))
                      (gap (if (and (string= shown " ")
                                   (numberp (computed-word-spacing use)))
                              (computed-word-spacing use)
                              0d0))
                      (adv (+ (spaced-advance shown fs fam wt fst (computed-letter-spacing use))
                              gap))
                      (step (+ (spaced-cursor shown fs fam wt fst (computed-letter-spacing use))
                               gap)))
                 (when (and (ellipsis-run-p use)
                            (> (+ current-w adv) wrap-limit))
                   (setf shown (fit-ellipsis shown use (max 0d0 (- wrap-limit current-w)))
                         adv (spaced-advance shown fs fam wt fst (computed-letter-spacing use))
                         ellipsized t))
                 (let* ((asc (font-ascent fs fam wt fst))
                        (desc (font-descent fs fam wt fst))
                        (tb (make-box :kind :text :style use :text shown
                                      :element element
                                      :tag (and (dom-element-p element) (dom-element-tag element))
                                      :id (and (dom-element-p element) (dom-element-id element))
                                      :w adv :advance step :h (+ asc desc) :baseline asc)))
                   (let ((k 0d0))
                     (when (and current (plusp (length shown)))
                       (let* ((prev (car current))
                              (pt (box-text prev)))
                         (when (and pt (plusp (length pt)))
                           (let ((pst (or (box-style prev) style)))
                             (setf k (snap-layout-unit
                                      (pair-kern (char pt (1- (length pt)))
                                                 (char shown 0)
                                                 (computed-font-size pst)
                                                 (computed-font-family pst)
                                                 (computed-font-weight pst)
                                                 (computed-font-style pst))))))))
                     (when (and (> current-w 0d0) (> (+ current-w k adv) wrap-limit)
                                (not (member white '(:nowrap :pre)))
                                (not (keeps-together use)))
                       (break-line)
                       (setf k 0d0)
                       ;; A collapsible space that does not fit ends the line.
                       ;; It must not become a blank line of its own.
                       (when (string= shown " ")
                         (return-from emit-word nil)))
                     (when (and current (not (zerop k)))
                       (incf (box-w (car current)) k)
                       (when (numberp (box-advance (car current)))
                         (incf (box-advance (car current)) k))
                       (incf current-w k)))
                   (push tb current)
                   (incf current-w step)
                   (setf previous use))))
             (emit-gap (px element)
               (when (and px (> px 0.01d0))
                 (let* ((st (or (and (dom-element-p element) (dom-element-style element))
                                style))
                        (asc (font-ascent (computed-font-size st)
                                          (computed-font-family st)
                                          (computed-font-weight st)
                                          (computed-font-style st)))
                        (desc (font-descent (computed-font-size st)
                                            (computed-font-family st)
                                            (computed-font-weight st)
                                            (computed-font-style st))))
                   (push (make-box :kind :text :style st
                                   :text ""
                                   :element element
                                   :tag (and (dom-element-p element) (dom-element-tag element))
                                   :w px :advance px :h (+ asc desc) :baseline asc)
                         current)
                   (incf current-w px))))
             (emit-math-root (el)
               (let ((b (layout-math-root el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-sqrt (el)
               (let ((b (layout-math-sqrt el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-fraction (el)
               (let ((b (layout-math-fraction el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-subsup (el)
               (let ((b (layout-math-subsup el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-multiscripts (el)
               (let ((b (layout-math-multiscripts el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-padded (el)
               (let ((b (layout-math-padded el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-table (el)
               (let ((b (layout-math-table el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-space (el)
               (let ((b (layout-math-space el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-enclose (el)
               (let ((b (layout-math-enclose el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-underover (el)
               (let ((b (layout-math-underover el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-limit (el)
               (let ((b (layout-math-limit el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-math-script (el)
               (let ((b (layout-math-script el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-ruby (el)
               (let ((b (layout-ruby-box el)))
                 (when b
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (emit-atomic (el)
               (let ((b (layout-element el 0d0 0d0 width avail-h nil :shrink t)))
                 (when b
                   (when (zerop (box-baseline b))
                     (setf (box-baseline b)
                           (cond ((and (box-element b)
                                       (eq (computed-display (box-style b)) :inline-block))
                                  (inline-block-baseline b))
                                 ((and (box-element b)
                                       (eq (computed-display (box-style b)) :inline-flex))
                                  (inline-flex-baseline b))
                                 (t (box-h b)))))
                   (when (and (> current-w 0d0) (> (+ current-w (box-w b)) wrap-limit)
                              (not (member white '(:nowrap :pre)))
                              (not (keeps-together (dom-element-style el))))
                     (break-line))
                   (push b current)
                   (incf current-w (box-w b))
                   (setf previous (dom-element-style el)))))
             (feed-words (text st &optional element)
               (let* ((lead (and (plusp (length text))
                                 (whitespace-char-p (char text 0))))
                      (trail (and (plusp (length text))
                                  (whitespace-char-p (char text (1- (length text))))))
                      (words (split-ws (collapse-space text))))
                 (when (and lead (or words trail) (> current-w 0d0))
                   (emit-word " " st element))
                 (loop for w in words
                       for first = t then nil
                       do (unless first (emit-word " " st element))
                          (when (plusp (length w)) (emit-word w st element)))
                 (when (and trail words)
                   (emit-word " " st element))))
             (feed-lines (text st collapse &optional element)
               (let ((parts (split-lines text)))
                 (loop for line in parts
                       for more = (cdr parts) then (cdr more)
                       do (if collapse
                              (feed-words line st element)
                              (when (plusp (length line))
                                (let ((start 0)
                                      (size (computed-font-size st))
                                      (fam (computed-font-family st))
                                      (wt (computed-font-weight st))
                                      (fst (computed-font-style st))
                                      (spacing (computed-letter-spacing st)))
                                  (flet ((tab-gap (at)
                                           (let* ((space (+ (text-advance " " size fam wt fst)
                                                            (if (numberp spacing) spacing 0d0)))
                                                  (ch (+ (text-advance "0" size fam wt fst)
                                                         (if (numberp spacing) spacing 0d0)))
                                                  (stops (let ((n (computed-tab-size st)))
                                                           (if (and (numberp n) (> n 0d0)) n 8d0)))
                                                  (cell (max 0.01d0 (* space stops)))
                                                  (next (* cell (ceiling (/ (+ at 1d-6) cell))))
                                                  (next (if (< (- next at) (* 0.5d0 ch))
                                                            (+ next cell)
                                                            next)))
                                             (values (- next at) space))))
                                    (if (not (find #\tab line))
                                        (emit-word line st element)
                                        (let ((expanded (make-array 0 :element-type 'character
                                                                      :adjustable t :fill-pointer 0))
                                              (at current-w)
                                              (exact t))
                                          (loop for c across line
                                                do (if (char= c #\tab)
                                                       (multiple-value-bind (gap space) (tab-gap at)
                                                         (let ((n (round (/ gap space))))
                                                           (if (and (> n 0) (< (abs (- gap (* n space))) 0.05d0))
                                                               (progn
                                                                 (loop repeat n do (vector-push-extend #\space expanded))
                                                                 (incf at (* n space)))
                                                               (setf exact nil))))
                                                       (progn
                                                         (vector-push-extend c expanded)
                                                         (incf at (text-advance (string c) size fam wt fst)))))
                                          (if exact
                                              (emit-word expanded st element)
                                              (loop for i from 0 to (length line)
                                                    when (or (= i (length line))
                                                             (char= (char line i) #\tab))
                                                      do (when (> i start)
                                                           (emit-word (subseq line start i) st element))
                                                         (when (< i (length line))
                                                           (multiple-value-bind (gap space) (tab-gap current-w)
                                                             (declare (ignore space))
                                                             (emit-gap gap element)))
                                                         (setf start (1+ i))))))))))
                          (when more
                            (break-line)
                            (incf paragraph)))))
             (feed-inline (nodes st element)
               "Lay out inline descendants, keeping each element's own font."
               (dolist (n nodes)
                 (cond
                   ((and (consp n) (eq (car n) :gen))
                    (feed-words (second n) (or (third n) st)))
                   ((dom-text-p n)
                    (cond
                      ((member white '(:pre :pre-wrap :break-spaces))
                       (feed-lines (dom-text-text n) st nil element))
                      ((eq white :pre-line)
                       (feed-lines (dom-text-text n) st t element))
                      (t (feed-words (dom-text-text n) st element))))
                   ((dom-element-p n)
                    (cond
                      ((eq (computed-display (dom-element-style n)) :none))
                      ((image-alt-fallback-text n)
                       (let ((st (dom-element-style n))
                             (alt (image-alt-fallback-text n)))
                         (if (eq (computed-display st) :inline)
                             (progn
                               (let ((before (generated-text (dom-element-before-style n) n))
                                     (after (generated-text (dom-element-after-style n) n)))
                                 (when before
                                   (feed-words before (or (dom-element-before-style n) st) n))
                                 (feed-words alt st n)
                                 (when after
                                   (feed-words after (or (dom-element-after-style n) st) n))))
                             (emit-atomic n))))
                      ((embed-replaced-p n)
                       (emit-atomic n))
                      ((select-widget-p n)
                       (emit-atomic n))
                      ((and (string-equal (dom-element-tag n) "object")
                            (not (object-fallback-p n)))
                       (emit-atomic n))
                      ((string= (dom-element-tag n) "ruby")
                       (emit-ruby n))
                      ((member (dom-element-tag n) '("msup" "msub") :test #'string=)
                       (emit-math-script n))
                      ((string= (dom-element-tag n) "msubsup")
                       (emit-math-subsup n))
                      ((member (dom-element-tag n) '("mover" "munder") :test #'string=)
                       (emit-math-limit n))
                      ((string= (dom-element-tag n) "munderover")
                       (emit-math-underover n))
                      ((string= (dom-element-tag n) "menclose")
                       (emit-math-enclose n))
                      ((string= (dom-element-tag n) "mspace")
                       (emit-math-space n))
                      ((string= (dom-element-tag n) "mtable")
                       (emit-math-table n))
                      ((string= (dom-element-tag n) "mpadded")
                       (emit-math-padded n))
                      ((string= (dom-element-tag n) "mmultiscripts")
                       (emit-math-multiscripts n))
                      ((string= (dom-element-tag n) "mfrac")
                       (emit-math-fraction n))
                      ((string= (dom-element-tag n) "msqrt")
                       (emit-math-sqrt n))
                      ((string= (dom-element-tag n) "mroot")
                       (emit-math-root n))
                      ((string= (dom-element-tag n) "br")
                       (break-line (and (dom-element-style n)
                                        (computed-clear (dom-element-style n)))))
                      ((string= (dom-element-tag n) "wbr"))
                      ((string= (dom-element-tag n) "mo")
                       (let ((st (dom-element-style n)))
                         (multiple-value-bind (ls rs) (math-operator-gaps n)
                           (let ((em (if st (computed-font-size st) 16d0)))
                             (emit-gap (* ls em) n)
                             (feed-inline (dom-node-children n) st n)
                             (emit-gap (* rs em) n)))))
                      ((eq (computed-display (dom-element-style n)) :contents)
                       (feed-inline (flow-children n) st element))
                      ((and (string-equal (dom-element-tag n) "bdo")
                            (dom-element-style n)
                            (eq (computed-direction (dom-element-style n)) :rtl))
                       (feed-reversed n))
                      ((and (let ((display (computed-display (dom-element-style n))))
                              (or (eq display :inline) (ruby-display-p display)))
                            (not (grid-lanes-subgrid-parent-p n (dom-element-style n))))
                       (let ((before (generated-text (dom-element-before-style n) n))
                             (after (generated-text (dom-element-after-style n) n)))
                         (when before
                           (feed-words before (or (dom-element-before-style n)
                                                  (dom-element-style n))
                                       n))
                         (feed-inline (flow-children n) (dom-element-style n) n)
                         (when after
                           (feed-words after (or (dom-element-after-style n)
                                                 (dom-element-style n))
                                       n))))
                      (t (emit-atomic n)))))))
             (feed-reversed (el)
               "A rtl bdo paints its characters in reverse order."
               (let ((st (dom-element-style el))
                     (before (generated-text (dom-element-before-style el) el))
                     (after (generated-text (dom-element-after-style el) el)))
                 (when after
                   (feed-words (reverse after)
                               (or (dom-element-after-style el) st)
                               el))
                 (dolist (child (reverse (flow-children el)))
                   (cond
                     ((dom-text-p child)
                      (let ((text (reverse (dom-text-text child))))
                        (cond
                          ((member white '(:pre :pre-wrap :break-spaces))
                           (feed-lines text st nil el))
                          ((eq white :pre-line)
                           (feed-lines text st t el))
                          (t (feed-words text st el)))))
                     ((dom-element-p child)
                      (cond
                        ((eq (computed-display (dom-element-style child)) :none))
                        ((image-alt-fallback-text child)
                         (if (eq (computed-display (dom-element-style child)) :inline)
                             (feed-words (reverse (image-alt-fallback-text child))
                                         (dom-element-style child)
                                         child)
                             (emit-atomic child)))
                        ((embed-replaced-p child) (emit-atomic child))
                        ((select-widget-p child) (emit-atomic child))
                        ((and (string-equal (dom-element-tag child) "object")
                              (not (object-fallback-p child)))
                         (emit-atomic child))
                        ((string= (dom-element-tag child) "ruby") (emit-ruby child))
                        ((string= (dom-element-tag child) "br")
                         (break-line (and (dom-element-style child)
                                          (computed-clear (dom-element-style child)))))
                        ((string= (dom-element-tag child) "wbr"))
                        ((and (string-equal (dom-element-tag child) "bdo")
                              (not (eq (computed-direction (dom-element-style child)) :rtl)))
                         (feed-inline (dom-node-children child) (dom-element-style child) child))
                        ((and (or (member (computed-display (dom-element-style child))
                                          '(:inline :contents))
                                  (ruby-display-p (computed-display (dom-element-style child)))
                                  (string-equal (dom-element-tag child) "bdo"))
                              (not (grid-lanes-subgrid-parent-p child (dom-element-style child))))
                         (feed-reversed child))
                        (t (emit-atomic child))))))
                 (when before
                   (feed-words (reverse before)
                               (or (dom-element-before-style el) st)
                               el))))
             (align-kind (item)
               ;; Direct text borrows the container's style. Its vertical-align
               ;; positions the container in its parent, not these text runs.
               (let ((st (or (box-style item) style)))
                 (if (or (and (eq (box-kind item) :text) (eq st style))
                         (eq (computed-display st) :table-cell))
                     :baseline
                     (or (computed-vertical-align st) :baseline))))
             (leading-above (height text-height)
               ;; Split even negative leading the same way for the strut
               ;; and text runs, leaving any odd pixel below the baseline.
               (floor (- height text-height) 2))
             (raw-y (item)
               "Item top relative to the parent baseline. Smaller is higher."
               (let* ((base (if (plusp (box-baseline item)) (box-baseline item) (box-h item)))
                      (em (computed-font-size style))
                      (kind (align-kind item)))
                 (cond
                   ((numberp kind) (- (- base) kind))
                   ((eq kind :super) (- (+ base (baseline-shift em 3))))
                   ((eq kind :sub) (+ (- base) (baseline-shift em 5)))
                   ((eq kind :middle) (- (* -0.25d0 em) (/ (box-h item) 2d0)))
                   ;; align=middle puts the image center on the baseline.
                   ((eq kind :baseline-middle) (- (/ (box-h item) 2d0)))
                   (t (- base))))))
      (feed-inline nodes style nil)
      (when current (break-line))
      (setf lines (nreverse lines)
            next-starts (nreverse next-starts)
            line-paras (nreverse line-paras))
      (when lines
        (let* ((line-boxes nil)
               (yy y)
               (parent-asc (font-ascent font family weight fstyle))
               (parent-desc (font-descent font family weight fstyle))
               (strut-asc (+ parent-asc (leading-above lh (+ parent-asc parent-desc))))
               (plain-levels (when (eq (computed-unicode-bidi style) :plaintext)
                               (plaintext-line-levels lines line-paras style))))
          ;; Reorder before placement so the last line stays the same object
          ;; and justify can leave it packed at the start.
          (setf lines (loop for line in lines
                            for level in (or plain-levels (make-list (length lines)))
                            collect (merge-bidi-text-runs
                                     (reorder-inline-line (trim-line-edges line style)
                                                          style level container))))
          (let ((line-i 0))
          (dolist (line lines)
            (when (> line-i 0)
              (let ((want (nth (1- line-i) next-starts)))
                (when (and want (> want (+ (- yy y) 0.1d0)))
                  (setf yy (+ y want)))))
            (let* ((offset (- yy y))
                   (fudge (if (and (> float-span 0d0) (< offset float-span)) float-inset 0d0))
                   (avoid (if (and (> float-span 0d0) (< offset float-span)) float-avoid 0d0))
                   (indent (if (zerop line-i) (used-text-indent style width) 0d0))
                   (used (reduce #'+ line :key #'box-step :initial-value 0d0))
                   ;; A text run is painted at its layout advance, which can
                   ;; be a fraction wider than the cursor step. Align to that
                   ;; painted edge so an RTL or end-aligned run stays inside.
                   (painted (let ((at 0d0)
                                  (end 0d0))
                              (dolist (item line end)
                                (setf end (max end (+ at (box-w item))))
                                (incf at (box-step item)))))
                   (align (computed-text-align style))
                   (slack (max 0d0 (- width fudge avoid indent (max used painted))))
                   (justify-extra (if (and (eq align :justify)
                                           (not (eq line (car (last lines)))))
                                      (let* ((last-word (find-if (lambda (item)
                                                                   (and (stringp (box-text item))
                                                                        (not (string= (box-text item) " "))))
                                                                 line :from-end t))
                                             (gaps 0)
                                             (ink 0d0)
                                             (seen nil))
                                        (dolist (item line)
                                          (unless seen
                                            (incf ink (box-w item))
                                            (when (and (stringp (box-text item))
                                                       (string= (box-text item) " "))
                                              (incf gaps))
                                            (when (eq item last-word)
                                              (setf seen t))))
                                        (let ((room (max 0d0 (- width fudge avoid indent ink))))
                                          (if (and (> gaps 0) (> room 0.5d0))
                                              (/ room gaps)
                                              0d0)))
                                      0d0))
                   (xx (let ((rtl (eq (computed-direction style) :rtl)))
                         (+ x fudge indent (cond
                                             ((eq align :center) (/ slack 2d0))
                                             ((or (eq align :right)
                                                  (and (eq align :end) (not rtl))
                                                  (and (eq align :start) rtl))
                                              slack)
                                             (t 0d0)))))
                   (top (- strut-asc))
                   (bottom (- lh strut-asc)))
              (incf line-i)
              (dolist (item line)
                (unless (member (align-kind item) '(:top :bottom :text-top :text-bottom))
                  (let* ((ry (raw-y item))
                         (st (or (box-style item) style))
                         ;; Glyphs can extend outside the CSS line height.
                         ;; Replaced and atomic boxes contribute their own height.
                         (extent (if (eq (box-kind item) :text)
                                     (used-line-height st)
                                     (box-h item)))
                         (above (leading-above extent (box-h item))))
                    (multiple-value-bind (mt mr mb ml) (inline-control-margin item width)
                      (declare (ignore mr ml))
                      (setf top (min top (- ry mt above))
                            bottom (max bottom (+ ry mb (- extent above))))))))
              (dolist (item line)
                (case (align-kind item)
                  ((:top :text-top)
                   (setf top (min top (if (eq (align-kind item) :text-top) (- parent-asc) top))))
                  ((:bottom :text-bottom)
                   (let ((edge (if (eq (align-kind item) :text-bottom) parent-desc bottom)))
                     (setf bottom (max bottom (+ edge (box-h item))))))))
              (let ((lh-line (max lh (- bottom top)))
                    (lb (make-box :kind :line :style style :x x :y yy :w width)))
                (dolist (item line)
                  (let ((ry (case (align-kind item)
                              (:top top)
                              (:text-top (- parent-asc))
                              (:bottom (- bottom (box-h item)))
                              (:text-bottom (- parent-desc (box-h item)))
                              (t (raw-y item)))))
                    (let* ((ox (box-x item))
                           (oy (box-y item))
                           (ny (+ yy (- ry top)))
                           (ml 0d0)
                           (mr 0d0))
                      (multiple-value-bind (mt mr2 mb ml2) (inline-control-margin item width)
                        (declare (ignore mt mb))
                        (setf ml ml2 mr mr2))
                      (setf (box-x item) (+ xx ml)
                            (box-y item) ny)
                      (dolist (child (box-children item))
                        (translate-box child (- (+ xx ml) ox) (- ny oy)))
                      (when (and (> justify-extra 0d0)
                               (stringp (box-text item))
                               (string= (box-text item) " "))
                      (if (find-if (lambda (next)
                                     (and (stringp (box-text next))
                                          (not (string= (box-text next) " "))))
                                   (cdr (member item line)))
                          (progn
                            (incf (box-w item) justify-extra)
                            (when (numberp (box-advance item))
                              (incf (box-advance item) justify-extra)))
                          (progn
                            (setf (box-w item) 0d0)
                            (when (numberp (box-advance item))
                              (setf (box-advance item) 0d0)))))
                      (incf xx (+ ml (box-step item) mr)))))
                (setf (box-h lb) lh-line
                      (box-children lb) line)
                (push lb line-boxes)
                (incf yy lh-line)))))
          ;; A clearing br records the next line start past the floats.
          ;; When that br ends the inline run, keep the clearance in the
          ;; used height so a following block starts below those floats.
          (let ((cleared (car (last next-starts))))
            (when (and cleared (> cleared (- yy y)))
              (setf yy (+ y cleared))))
          (make-box :kind :block :style style :x x :y y :w width
                    :h (- yy y) :children (nreverse line-boxes)))))))

(defun split-lines (text)
  (let ((out nil) (start 0))
    (loop for i from 0 below (length text)
          when (char= (char text i) #\newline)
            do (push (subseq text start i) out)
               (setf start (1+ i)))
    (push (subseq text start) out)
    (nreverse out)))

(defun expand-tabs (text style &optional (start 0d0))
  "Turn tabs into the spaces that reach Chromium's tab stops."
  (if (or (null text) (zerop (length text)) (not (find #\tab text)) (null style))
      text
      (let* ((size (computed-font-size style))
             (fam (computed-font-family style))
             (wt (computed-font-weight style))
             (fst (computed-font-style style))
             (space (text-advance " " size fam wt fst))
             (stops (let ((n (computed-tab-size style)))
                      (if (and (numberp n) (> n 0d0)) n 8d0)))
             (cell (max 0.01d0 (* space stops)))
             (x (float start 1d0)))
        (with-output-to-string (out)
          (loop for c across text
                do (if (char= c #\tab)
                       (let* ((next (* cell (ceiling (/ (+ x 1d-6) cell))))
                              (gap (max space (- next x)))
                              (n (max 1 (round (/ gap space)))))
                         (loop repeat n do (write-char #\space out))
                         (incf x (* n space)))
                       (progn
                         (write-char c out)
                         (incf x (text-advance (string c) size fam wt fst)))))))))

(defun collapse-space (text)
  (let* ((s (substitute #\space #\newline text))
         (s2 (substitute #\space #\tab s)))
    (with-output-to-string (o)
      (let ((sp nil))
        (loop for c across s2 do
          (if (char= c #\space)
              (unless sp (write-char #\space o) (setf sp t))
              (progn (write-char c o) (setf sp nil))))))))

(defun list-item-box-p (el)
  "EL generates a list-item principal box."
  (and (dom-element-p el)
       (let ((style (dom-element-style el)))
         (and style (eq (computed-display style) :list-item)))))

(defun list-item-counter-p (el)
  "EL takes a list number. An li keeps its place even when display changes."
  (and (dom-element-p el)
       (or (string-equal (dom-element-tag el) "li")
           (list-item-box-p el))))

(defun list-item-number (el)
  "Ordinal of EL among list-item siblings. ol start sets the first number,
reversed counts down from the length or from start, and li value resets
the sequence. A legend or other element with display:list-item takes the
next number in source order, even when the legend is painted first."
  (let ((parent (dom-node-parent el)))
    (if (not (dom-element-p parent))
        1
        (let* ((items (remove-if-not #'list-item-counter-p (dom-node-children parent)))
               (start (let ((raw (dom-attr parent "start")))
                        (and raw (ignore-errors (parse-integer raw :junk-allowed t)))))
               (reversed (and (string-equal (dom-element-tag parent) "ol")
                              (dom-attr parent "reversed")))
               (origin (cond (start start)
                             (reversed (max 1 (length items)))
                             (t 1)))
               (step (if reversed -1 1))
               (counter (if reversed (1+ origin) (1- origin))))
          (dolist (c items origin)
            (let* ((raw (and (string-equal (dom-element-tag c) "li")
                             (dom-attr c "value")
                             (string-trim '(#\space #\newline #\tab #\return)
                                          (dom-attr c "value"))))
                   (v (and raw (plusp (length raw))
                           (ignore-errors (parse-integer raw :junk-allowed t)))))
              (setf counter (if v v (+ counter step))))
            (when (eq c el) (return counter)))))))

(defun alphabetic-marker (n upcase)
  "CSS alphabetic numbering. 1 is a, 26 is z, 27 is aa."
  (if (< n 1)
      (format nil "~D" n)
      (let ((letters (if upcase "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
                         "abcdefghijklmnopqrstuvwxyz"))
            (chars nil)
            (x n))
        (loop while (> x 0) do
          (decf x)
          (push (char letters (mod x 26)) chars)
          (setf x (floor x 26)))
        (coerce chars 'string))))

(defun roman-marker (n upcase)
  "CSS additive roman numbering. Non-positive values stay decimal."
  (if (< n 1)
      (format nil "~D" n)
      (let ((pairs '((1000 "m") (900 "cm") (500 "d") (400 "cd")
                     (100 "c") (90 "xc") (50 "l") (40 "xl")
                     (10 "x") (9 "ix") (5 "v") (4 "iv") (1 "i")))
            (out ""))
        (dolist (pair pairs)
          (loop while (>= n (car pair)) do
            (decf n (car pair))
            (setf out (concatenate 'string out (cadr pair)))))
        (if upcase (string-upcase out) out))))

(defun list-item-marker (el style)
  "A numbered item is its marker text. Other markers stay the list-style keyword."
  (cond
    ((eq (computed-list-style style) :none) :none)
    ((eq (computed-list-style style) :decimal)
     (format nil "~D." (list-item-number el)))
    ((eq (computed-list-style style) :lower-alpha)
     (format nil "~A." (alphabetic-marker (list-item-number el) nil)))
    ((eq (computed-list-style style) :upper-alpha)
     (format nil "~A." (alphabetic-marker (list-item-number el) t)))
    ((eq (computed-list-style style) :lower-roman)
     (format nil "~A." (roman-marker (list-item-number el) nil)))
    ((eq (computed-list-style style) :upper-roman)
     (format nil "~A." (roman-marker (list-item-number el) t)))
    (t (computed-list-style style))))

(defun inline-text (el)
  (with-output-to-string (o)
    (dolist (c (dom-node-children el))
      (when (dom-text-p c) (write-string (dom-text-text c) o)))))

(defun layout-inline-element (el x y avail)
  (let ((b (layout-inline-run (list el) x y avail (dom-element-style el))))
    b))

(defun layout-absolute (el containing cx cy cw ch &optional static-y)
  "Place an absolute or fixed box. Insets resolve against the containing
block's padding edge, not its border box."
  (declare (ignore cy cw ch))
  (let* ((style (dom-element-style el))
         (fixed (eq (computed-position style) :fixed))
         (fieldset (legend-fieldset-box el))
         (cb (cond
               ((and fieldset fixed
                     (fixed-containing-block-style-p (box-style fieldset)))
                fieldset)
               ((and fieldset (not fixed)
                     (absolute-containing-block-style-p (box-style fieldset)))
                fieldset)
               (t containing))))
    (multiple-value-bind (cbt cbr cbb cbl)
        (if (and cb (box-style cb))
            (border4 (box-style cb))
            (values 0d0 0d0 0d0 0d0))
      (let* ((cbx (if cb (+ (box-x cb) cbl) 0d0))
             (cby (if cb (+ (box-y cb) cbt) 0d0))
             (cbw (if cb (max 0d0 (- (box-w cb) cbl cbr)) *viewport-width*))
             (cbh (if cb (max 0d0 (- (box-h cb) cbt cbb)) *viewport-height*))
             (left (definite-length (computed-left style) cbw))
             (right (definite-length (computed-right style) cbw))
             (top (definite-length (computed-top style) cbh))
             (bottom (definite-length (computed-bottom style) cbh))
             (width (computed-width style)))
        (when (and fixed
                   (not (and cb (box-style cb)
                             (fixed-containing-block-style-p (box-style cb))))
                   (not (and fieldset
                             (fixed-containing-block-style-p (box-style fieldset)))))
          (setf cbx 0d0 cby 0d0 cbw *viewport-width* cbh *viewport-height*))
        (let ((avail (cond
                       ((and left right (eq width :auto)) (max 0d0 (- cbw left right)))
                       (left cbw)
                       (t cbw))))
          (let ((b (layout-block el
                                 (cond (left (+ cbx left))
                                       ((numberp cx) cx)
                                       (t cbx))
                                 (if top (+ cby top) (or static-y cby))
                                 avail cbh containing)))
            ;; A text-only absolute div with auto width shrinks to its text
            ;; unless both insets stretch it. Broader shrink-to-fit changes
            ;; tables, percentages, and fixed boxes that still fill their
            ;; containing block. Line boxes stay as wide as the available
            ;; space, so the used width comes from the ink.
            (when (and b (eq width :auto) (not (and left right))
                       (eq (computed-position style) :absolute)
                       (string= (dom-element-tag el) "div")
                       (not (labels ((element-descendant-p (kid)
                                       (or (box-element kid)
                                           (some #'element-descendant-p
                                                 (box-children kid)))))
                              (some #'element-descendant-p (box-children b)))))
              (let ((fit (ink-border-box style b)))
                (when (and (> fit 0d0) (< fit (box-w b)))
                  (setf (box-w b) fit))))
            (when (and b (string= (dom-element-tag el) "dialog"))
              (let ((ink (line-items-width b))
                    (old-x (box-x b)))
                (multiple-value-bind (bt br bb bl) (border4 style)
                  (declare (ignore bt bb))
                  (multiple-value-bind (pt pr pb pl) (pad4 style cbw)
                    (declare (ignore pt pb))
                    (setf (box-w b) (+ ink pl pr bl br)
                          (box-x b) (+ cbx (max 0d0 (/ (- cbw (box-w b)) 2d0))))
                    ;; The block was laid out at the static x. The centered box
                    ;; has to carry its text with it.
                    (dolist (k (box-children b))
                      (translate-box k (- (box-x b) old-x) 0d0))
                    (when top (setf (box-y b) (+ cby top))))))
              (return-from layout-absolute b))
            (when (and b left) (setf (box-x b) (+ cbx left)))
            (when (and b right (null left))
              (setf (box-x b) (- (+ cbx cbw) right (box-w b))))
            (when (and b top) (setf (box-y b) (+ cby top)))
            (when (and b bottom (null top))
              (setf (box-y b) (- (+ cby cbh bottom) (box-h b))))
            ;; A static absolute box still keeps its margin-top.
            (when (and b (null top))
              (translate-box b 0d0 (px (computed-mt style) cbw)))
            b))))))

(defun flex-items (el)
  (let ((items nil))
    (dolist (n (flow-nodes el))
      (cond
        ((dom-element-p n) (push n items))
        ((dom-text-p n)
         (unless (whitespace-only-p (dom-text-text n))
           (push n items)))
        ((and (consp n) (eq (car n) :gen))
         (push n items))))
    (stable-sort (nreverse items) #'<
                 :key (lambda (n)
                        (if (dom-element-p n)
                            (computed-order (dom-element-style n))
                            0)))))

(defun item-main-base (item row inner-w)
  (if (dom-element-p item)
      (let* ((st (dom-element-style item))
             (basis (computed-flex-basis st))
             (main-prop (if row (computed-width st) (computed-height st))))
        (cond
          ((numberp basis) (float basis 1d0))
          ((and (not (eq basis :auto)) (definite-length basis inner-w))
           (definite-length basis inner-w))
          ((definite-length main-prop inner-w)
           (definite-length main-prop inner-w))
          (t
           (let ((b (layout-element item 0d0 0d0 inner-w nil nil :shrink t)))
             (if b (if row (box-w b) (box-h b)) 0d0)))))
      (text-advance (if (dom-text-p item) (dom-text-text item) (second item))
                    16d0 "sans-serif" :normal :normal)))

(defun flex-line-indexes (bases inner gap)
  "Group item indexes into lines that fit INNER. One item always keeps a line."
  (let ((lines nil)
        (line nil)
        (used 0d0))
    (loop for b in bases
          for i from 0
          do (when (and line (> (+ used gap b) inner))
               (push (nreverse line) lines)
               (setf line nil
                     used 0d0))
             (push i line)
             (incf used (if (cdr line) (+ gap b) b)))
    (when line (push (nreverse line) lines))
    (nreverse lines)))

(defun flex-line-mains (indexes bases grows shrinks inner gap)
  (let* ((bs (mapcar (lambda (i) (float (nth i bases) 1d0)) indexes))
         (gs (mapcar (lambda (i) (nth i grows)) indexes))
         (ss (mapcar (lambda (i) (nth i shrinks)) indexes))
         (n (length indexes))
         (gap-total (if (plusp n) (* gap (1- n)) 0d0))
         (free (- inner (reduce #'+ bs :initial-value 0d0) gap-total))
         (mains (mapcar #'float bs)))
    (cond
      ((and (> free 0d0) (some (lambda (g) (> g 0d0)) gs))
       (let ((sg (reduce #'+ gs :initial-value 0d0)))
         (when (> sg 0d0)
           (loop for i from 0 below n do
             (incf (nth i mains) (* free (/ (nth i gs) sg)))))))
      ((and (< free 0d0) (some (lambda (s) (> s 0d0)) ss))
       (let* ((weighted (loop for b in bs for s in ss collect (* b s)))
              (sw (reduce #'+ weighted :initial-value 0d0)))
         (when (> sw 0d0)
           (loop for i from 0 below n do
             (incf (nth i mains) (* free (/ (nth i weighted) sw))))))))
    (mapcar (lambda (m) (max 0d0 m)) mains)))

(defun place-flex-wrap (box items bases grows shrinks style
                        &key row rev inner gap x y ml bt bb bl br pt pb pl pr bw avail-h cw)
  (let* ((cross-gap (if row (computed-row-gap style) (computed-column-gap style)))
         (lines (flex-line-indexes bases inner gap))
         (lines (if rev (mapcar #'reverse lines) lines))
         (lines (if (eq (computed-flex-wrap style) :wrap-reverse) (reverse lines) lines))
         (specified-h (definite-length (computed-height style) avail-h))
         (cross-definite (when specified-h
                           (if (eq (computed-box-sizing style) :border-box)
                               (max 0d0 (- specified-h pt pb bt bb))
                               specified-h)))
         (cross-cursor 0d0)
         (main-max 0d0)
         (kids nil)
         (groups nil)
         (nlines (length lines)))
    (loop for indexes in lines
          for line-i from 0
          do (let* ((mains (flex-line-mains indexes bases grows shrinks inner gap))
                    (n (length indexes))
                    (used (+ (reduce #'+ mains :initial-value 0d0)
                             (if (plusp n) (* gap (1- n)) 0d0)))
                    (slack (max 0d0 (- inner used)))
                    (justify (computed-justify-content style))
                    (offset 0d0)
                    (between 0d0)
                    (cursor 0d0)
                    (line-cross 0d0)
                    (line-kids nil))
               (cond
                 ((member justify '(:flex-end :end :right)) (setf offset slack))
                 ((eq justify :center) (setf offset (/ slack 2d0)))
                 ((and (eq justify :space-between) (> n 1))
                  (setf between (/ slack (1- n))))
                 ((eq justify :space-around)
                  (setf between (/ slack n) offset (/ between 2d0)))
                 ((eq justify :space-evenly)
                  (setf between (/ slack (1+ n)) offset between)))
               (setf cursor offset)
               (loop for i in indexes
                     for main in mains
                     for it = (nth i items)
                     do (let ((child
                               (cond
                                 ((dom-element-p it)
                                  (if row
                                      (layout-element it 0d0 0d0 main avail-h nil)
                                      (layout-element it 0d0 0d0 cw main nil)))
                                (t
                                 (let ((text (if (dom-text-p it) (dom-text-text it) (second it))))
                                   (make-box :kind :text :style style :text text
                                             :w (if row
                                                    main
                                                    (text-advance text
                                                                  (computed-font-size style)
                                                                  (computed-font-family style)
                                                                  (computed-font-weight style)
                                                                  (computed-font-style style)))
                                             :h (if row (used-line-height style) main)))))))
                          (when child
                            (let ((cross (if row (box-h child) (box-w child))))
                              (when (and cross-definite
                                         (= nlines 1)
                                         (eq (computed-align-items style) :stretch)
                                         (dom-element-p it)
                                         (eq (if row
                                                 (computed-height (dom-element-style it))
                                                 (computed-width (dom-element-style it)))
                                             :auto))
                                (if row
                                    (setf (box-h child) cross-definite)
                                    (setf (box-w child) cross-definite))
                                (setf cross cross-definite))
                              (setf line-cross (max line-cross cross))
                              (if row
                                  (place-box child
                                             (+ x ml bl pl cursor)
                                             (+ y bt pt cross-cursor))
                                  (place-box child
                                             (+ x ml bl pl cross-cursor)
                                             (+ y bt pt cursor)))
                              (incf cursor (+ main gap between))
                              (push child line-kids)))))
               (setf main-max (max main-max cursor))
               (let ((line-size (if (and cross-definite (= nlines 1))
                                    cross-definite
                                    line-cross)))
                 (dolist (k line-kids)
                   (let ((align (if (and (box-element k)
                                         (dom-element-p (box-element k))
                                         (not (eq (computed-align-self (box-style k)) :auto)))
                                    (computed-align-self (box-style k))
                                    (computed-align-items style)))
                         (cross (if row (box-h k) (box-w k))))
                     (when (member align '(:flex-end :end))
                       (if row
                           (translate-box k 0d0 (- line-size cross))
                           (translate-box k (- line-size cross) 0d0)))
                     (when (eq align :center)
                       (if row
                           (translate-box k 0d0 (/ (- line-size cross) 2d0))
                           (translate-box k (/ (- line-size cross) 2d0) 0d0)))))
                 (let ((ordered (nreverse line-kids)))
                   (dolist (k ordered) (push k kids))
                   (push ordered groups))
                 (incf cross-cursor line-size)
                 (when (< line-i (1- nlines))
                   (incf cross-cursor cross-gap)))))
    (let* ((extra (if (and row cross-definite (> cross-definite cross-cursor))
                      (- cross-definite cross-cursor)
                      0d0))
           (align (computed-align-content style))
           (shift (cond
                    ((eq align :center) (/ extra 2d0))
                    ((member align '(:flex-end :end)) extra)
                    ((and (eq (computed-flex-wrap style) :wrap-reverse)
                          (not (member align '(:space-between :space-around :space-evenly))))
                     extra)
                    (t 0d0))))
      (when (and (eq align :space-between) (> nlines 1) (> extra 0d0))
        (let ((between (/ extra (1- nlines))))
          (loop for group in (reverse groups)
                for i from 0
                do (dolist (k group)
                     (translate-box k 0d0 (* i between))))))
      (when (and (eq align :space-around) (> nlines 0) (> extra 0d0))
        (let* ((slot (/ extra nlines))
               (edge (/ slot 2d0)))
          (loop for group in (reverse groups)
                for i from 0
                do (dolist (k group)
                     (translate-box k 0d0 (+ edge (* i slot)))))))
      (when (and (eq align :space-evenly) (> nlines 0) (> extra 0d0))
        (let ((gap (/ extra (1+ nlines))))
          (loop for group in (reverse groups)
                for i from 0
                do (dolist (k group)
                     (translate-box k 0d0 (* (1+ i) gap))))))
      (when (> shift 0d0)
        (dolist (k kids)
          (translate-box k 0d0 shift))))
    (setf (box-x box) (+ x ml)
          (box-y box) y
          (box-w box) (if row bw (max bw (+ cross-cursor pl pr bl br)))
          (box-h box) (+ (if row
                             (or cross-definite cross-cursor)
                             (if specified-h
                                 (max main-max (or cross-definite 0d0))
                                 main-max))
                         bt bb pt pb)
          (box-children box) (nreverse kids))
    box))

(defun out-of-flow-p (node)
  (and (dom-element-p node)
       (member (computed-position (dom-element-style node)) '(:absolute :fixed))))

(defun self-align-value (style container-items)
  (let ((self (computed-align-self style)))
    (if (eq self :auto) container-items self)))

(defun resolve-self-side (align item container axis)
  "self-start and self-end follow the item, then map onto the container axis."
  (cond
    ((eq align :self-start)
     (if (eq axis :justify)
         (if (eq (computed-direction item) (computed-direction container)) :start :end)
         (if (eq (computed-writing-mode item) (computed-writing-mode container)) :start :end)))
    ((eq align :self-end)
     (if (eq axis :justify)
         (if (eq (computed-direction item) (computed-direction container)) :end :start)
         (if (eq (computed-writing-mode item) (computed-writing-mode container)) :end :start)))
    (t align)))

(defun self-justify-value (style container)
  (let ((self (computed-justify-self style)))
    (if (eq self :auto) (computed-justify-items container) self)))

(defun align-offset (align safe area item &key rtl vertical)
  "Offset of ITEM inside AREA. START is the left or top unless the axis is reversed."
  (let* ((slack (- area item))
         (align (if (and safe (< slack 0d0)) :start align))
         (reverse (or rtl vertical))
         (end (member align '(:end :flex-end :self-end :last-baseline)))
         (start (or (member align '(:start :flex-start :self-start :baseline :normal :stretch :auto nil))
                    (and vertical (member align '(:left :right))))))
    (cond
      ((eq align :center) (/ slack 2d0))
      ((and (not vertical) (eq align :right)) slack)
      ((and (not vertical) (eq align :left)) 0d0)
      ((and end reverse) 0d0)
      ((or end (and start reverse)) slack)
      (t 0d0))))

(defun grid-named-area (areas name)
  "Return the 0-based column, row, column span, and row span of NAME in AREAS."
  (when (and areas name)
    (let ((min-c nil) (min-r nil) (max-c nil) (max-r nil))
      (loop for row in areas
            for r from 0
            do (loop for cell in row
                     for c from 0
                     when (string= cell name)
                       do (setf min-c (if min-c (min min-c c) c)
                                max-c (if max-c (max max-c c) c)
                                min-r (if min-r (min min-r r) r)
                                max-r (if max-r (max max-r r) r))))
      (when min-c
        (values min-c min-r (1+ (- max-c min-c)) (1+ (- max-r min-r)))))))

(defun grid-stretch-align-p (align)
  "Normal and stretch both fill a grid area when the item's size is auto."
  (member align '(:stretch :normal :auto nil)))

(defun grid-area-tracks (style axis &optional fieldset)
  "Explicit tracks. A fieldset with only named areas gets one auto track per line."
  (let ((explicit (if (eq axis :columns)
                      (computed-grid-columns style)
                      (computed-grid-rows style)))
        (areas (and fieldset (computed-grid-areas style))))
    (or explicit
        (when areas
          (make-list (if (eq axis :columns)
                         (length (first areas))
                         (length areas))
                     :initial-element :auto))
        (when (eq axis :columns) (list :auto)))))

(defun grid-line-number (line count)
  "Resolve a grid line. Negative lines count back from the end of COUNT tracks."
  (cond ((null line) nil)
        ((minusp line) (max 1 (+ count 2 line)))
        (t line)))

(defun grid-placement-start-span (spec count)
  "Return the 1-based start line and span of a parsed grid placement."
  (let* ((start (grid-line-number (car spec) count))
         (raw (cdr spec))
         (end (and (consp raw) (eq (car raw) :end)
                   (grid-line-number (cdr raw) count))))
    (cond (end
           (let ((origin (or start (max 1 (1- end)))))
             (values origin (max 1 (- end origin)))))
          (t (values start (if (integerp raw) raw 1))))))

(defun grid-span-size (tracks span gap)
  (multiple-value-bind (start-line count)
      (grid-placement-start-span span (length tracks))
    (let* ((start (max 0 (1- (or start-line 1))))
           (count (max 1 (or count 1)))
           (end (min (length tracks) (+ start count))))
      (when (< start (length tracks))
        (+ (loop for i from start below end sum (nth i tracks))
           (* gap (max 0 (1- (- end start)))))))))

(defun grid-track-list (tracks)
  "Track lists are sequences. The subgrid keyword is not a track list."
  (and (listp tracks) tracks))

(defun grid-track-flexible-p (track)
  "True when a spanning item may still grow TRACK."
  (or (null track)
      (member track '(:auto :min-content :max-content))
      (and (consp track) (eq (car track) :minmax)
           (grid-track-flexible-p (third track)))))

(defun grid-span-used-size (sizes start span gap)
  (let ((end (min (length sizes) (+ start (max 1 span)))))
    (+ (loop for i from start below end sum (nth i sizes))
       (* (or gap 0d0) (max 0 (1- (- end start)))))))

(defun grow-grid-span (sizes tracks start span item-size gap)
  "Share a spanning item's extra size across the flexible tracks it covers."
  (let* ((span (max 1 (or span 1)))
         (end (min (length sizes) (+ start span)))
         (extra (- item-size (grid-span-used-size sizes start span gap)))
         (flex (loop for i from start below end
                     when (grid-track-flexible-p (nth i tracks))
                       collect i)))
    (when (and (> extra 0.01d0) flex)
      (let ((share (/ extra (length flex))))
        (dolist (i flex)
          (incf (nth i sizes) share))))))

(defun abspos-safe-area (container child content-w content-h)
  "Return the grid area size used to decide safe overflow."
  (let* ((cols (computed-grid-abs-cols container))
         (rows (computed-grid-abs-rows container))
         (col (computed-grid-abs-column child))
         (row (computed-grid-abs-row child))
         (col-sizes (when (listp cols) (resolve-track-sizes cols content-w (computed-column-gap container))))
         (row-sizes (when (listp rows) (resolve-track-sizes rows content-h (computed-row-gap container)))))
    (values (or (and col-sizes col (grid-span-size col-sizes col (computed-column-gap container)))
                content-w)
            (or (and row-sizes row (grid-span-size row-sizes row (computed-row-gap container)))
                content-h))))

(defun place-abspos-child (child x y)
  (place-box child x y)
  child)

(defun percentage-size-p (value)
  "True when VALUE is a percentage or a calc that still depends on one."
  (labels ((walk (expr)
             (cond ((and (consp expr) (eq (car expr) :%)) t)
                   ((consp expr) (some #'walk (cdr expr)))
                   (t nil))))
    (walk value)))

(defun layout-flex (el x y avail-w avail-h containing &key shrink)
  (declare (ignore containing))
  (let* ((style (dom-element-style el))
         (box (make-element-box el :flex style)))
    (multiple-value-bind (bw0 ml mr cw0) (solve-width style avail-w)
      (declare (ignore mr cw0))
      (multiple-value-bind (bt br bb bl) (border4 style)
        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
          (let* ((min-w (definite-length (computed-min-width style) avail-w))
                 ;; A percentage max-width on a flex item is resolved again
                 ;; against the item's used main size, which shrinks it twice.
                 (max-w (unless (percentage-size-p (computed-max-width style))
                          (definite-length (computed-max-width style) avail-w)))
                 (bw (clamp-size bw0 (or min-w 0d0) max-w))
                 (cw (max 0d0 (- bw bl br pl pr)))
                 (dir (computed-flex-direction style))
                 (row (member dir '(:row :row-reverse)))
                 (rev (member dir '(:row-reverse :column-reverse)))
                 (inner (if row cw (or (definite-length (computed-height style) avail-h) cw)))
                 (wrap (member (computed-flex-wrap style) '(:wrap :wrap-reverse)))
                 (abs-items (remove-if-not #'out-of-flow-p (flex-items el)))
                 ;; Wrapped flex still lays abspos children out as items. The
                 ;; baseline wrap-reverse squares depend on that older paint.
                 (items (if wrap
                            (flex-items el)
                            (remove-if #'out-of-flow-p (flex-items el))))
                 (gap (if row (computed-column-gap style) (computed-row-gap style)))
                 (bases (mapcar (lambda (it) (item-main-base it row cw)) items))
                 (grows (mapcar (lambda (it)
                                  (if (dom-element-p it) (computed-flex-grow (dom-element-style it)) 0d0))
                                items))
                 (shrinks (mapcar (lambda (it)
                                    (if (dom-element-p it) (computed-flex-shrink (dom-element-style it)) 1d0))
                                  items))
                 (n (length items))
                 (gap-total (if (plusp n) (* gap (1- n)) 0d0))
                 (sum (reduce #'+ bases :initial-value 0d0))
                 (free (- inner sum gap-total))
                 (mains (mapcar #'float bases)))
            (flet ((finish (box)
                     (when (and shrink box
                                (eq (computed-width style) :auto)
                                (box-children box))
                       (let* ((content-x (+ (box-x box) bl pl))
                              (need (reduce #'max (box-children box)
                                            :key (lambda (k)
                                                   (max 0d0 (- (+ (box-x k) (box-w k))
                                                               content-x)))
                                            :initial-value 0d0)))
                         (setf (box-w box) (+ need bl br pl pr))))
                     (when box
                       (setf (box-baseline box) (flex-container-first-baseline box)))
                     box))
            (if wrap
                (finish
                 (place-flex-wrap box items bases grows shrinks style
                                  :row row :rev rev :inner inner :gap gap
                                  :x x :y y :ml ml :bt bt :bb bb :bl bl :br br
                                  :pt pt :pb pb :pl pl :pr pr :bw bw
                                  :avail-h avail-h :cw cw))
                (progn
            (cond
              ((and (> free 0d0) (some (lambda (g) (> g 0d0)) grows))
               (let ((sg (reduce #'+ grows)))
                 (loop for i from 0 below n do
                   (incf (nth i mains) (* free (/ (nth i grows) sg))))))
              ((and (< free 0d0) (some (lambda (s) (> s 0d0)) shrinks))
               (let ((weighted (loop for b in bases for s in shrinks collect (* b s)))
                     (sw 0d0))
                 (setf sw (reduce #'+ weighted))
                 (when (> sw 0d0)
                   (loop for i from 0 below n do
                     (incf (nth i mains) (* free (/ (nth i weighted) sw))))))))
            (setf mains (mapcar (lambda (m) (max 0d0 m)) mains))
            (when rev
              (setf items (nreverse items) mains (nreverse mains)))
            (let* ((specified-h (definite-length (computed-height style) avail-h))
                   (cross-definite (when specified-h
                                     (if (eq (computed-box-sizing style) :border-box)
                                         (max 0d0 (- specified-h pt pb bt bb))
                                         specified-h)))
                   (cursor 0d0)
                   (cross-max 0d0)
                   (kids nil)
                   (justify (computed-justify-content style))
                   (used-main (+ (reduce #'+ mains :initial-value 0d0) gap-total))
                   (slack (- inner used-main))
                   (offset 0d0)
                   (between 0d0))
              (cond
                ((member justify '(:flex-end :end :right)) (setf offset slack))
                ((eq justify :center) (setf offset (/ slack 2d0)))
                ((and (eq justify :space-between) (> n 1))
                 (setf between (/ slack (1- n))))
                ((and (eq justify :space-around) (plusp n))
                 (setf between (/ slack n) offset (/ between 2d0)))
                ((and (eq justify :space-evenly) (plusp n))
                 (setf between (/ slack (1+ n)) offset between)))
              (setf cursor offset)
              (loop for it in items
                    for main in mains
                    do (let ((child
                              (cond
                                ((dom-element-p it)
                                 (if row
                                     (layout-element it 0d0 0d0 main avail-h nil)
                                     (layout-element it 0d0 0d0 cw main nil)))
                                (t
                                 (let ((text (if (dom-text-p it) (dom-text-text it) (second it))))
                                   (make-box :kind :text :style style :text text
                                             :w (if row main (text-advance text (computed-font-size style)
                                                                           (computed-font-family style)
                                                                           (computed-font-weight style)
                                                                           (computed-font-style style)))
                                             :h (if row (used-line-height style) main)))))))
                         (when child
                           (let ((cross (if row (box-h child) (box-w child))))
                             (when (and cross-definite
                                        (eq (computed-align-items style) :stretch)
                                        (dom-element-p it)
                                        (eq (if row (computed-height (dom-element-style it))
                                                (computed-width (dom-element-style it)))
                                            :auto))
                               (if row
                                   (setf (box-h child) cross-definite)
                                   (setf (box-w child) cross-definite))
                               (setf cross cross-definite))
                             (setf cross-max (max cross-max cross))
                             (if row
                                 (place-box child
                                            (+ x ml bl pl cursor)
                                            (+ y bt pt))
                                 (place-box child
                                            (+ x ml bl pl)
                                            (+ y bt pt cursor)))
                             (incf cursor (+ main gap between))
                             (push child kids)))))
              (let ((content-cross (or cross-definite cross-max)))
                (dolist (k kids)
                  (let ((align (if (and (box-element k) (dom-element-p (box-element k))
                                        (not (eq (computed-align-self (box-style k)) :auto)))
                                   (computed-align-self (box-style k))
                                   (computed-align-items style)))
                        (cross (if row (box-h k) (box-w k))))
                    (when (member align '(:flex-end :end))
                      (if row
                          (translate-box k 0d0 (- content-cross cross))
                          (translate-box k (- content-cross cross) 0d0)))
                    (when (eq align :center)
                      (if row
                          (translate-box k 0d0 (/ (- content-cross cross) 2d0))
                          (translate-box k (/ (- content-cross cross) 2d0) 0d0)))))
                (setf (box-x box) (+ x ml)
                      (box-y box) y
                      (box-w box) bw
                      (box-h box) (+ (if row content-cross (max content-cross cursor))
                                     bt bb pt pb)
                      (box-children box) (nreverse kids))
                (when (and (not row) (null specified-h))
                  (setf (box-h box) (+ cursor bt bb pt pb))))
              (dolist (it abs-items)
                (let* ((child (layout-element it 0d0 0d0 cw avail-h box))
                       (content-x (+ (box-x box) bl pl))
                       (content-y (+ (box-y box) bt pt))
                       (cross (if row
                                  (or cross-definite cross-max)
                                  cw)))
                  (when child
                    (if row
                        (let* ((slack (- inner (box-w child)))
                               (justify (computed-justify-content style))
                               (main-off (cond
                                           ((member justify '(:flex-end :end :right)) slack)
                                           ((eq justify :center) (/ slack 2d0))
                                           ((eq justify :space-around) (/ slack 2d0))
                                           ((eq justify :space-evenly) (/ slack 2d0))
                                           (t 0d0)))
                               (align (self-align-value (dom-element-style it)
                                                        (computed-align-items style)))
                               (cross-off (align-offset align
                                                        (computed-align-self-safe (dom-element-style it))
                                                        cross (box-h child))))
                          (place-abspos-child child (+ content-x main-off) (+ content-y cross-off)))
                        (place-abspos-child child content-x content-y))
                    (setf (box-children box)
                          (append (box-children box) (list child))))))
              (finish box)))))))))))

(defun expand-repeats (tracks space)
  (let ((out nil))
    (dolist (tr tracks)
      (cond
        ((and (consp tr) (eq (car tr) :repeat))
         (let* ((count (second tr))
                (inner (third tr))
                (n (cond
                     ((numberp count) count)
                     ((member count '(:auto-fit :auto-fill))
                      (let ((min-size (track-min (car inner))))
                        (max 1 (floor (/ (+ space (max 0d0 0d0)) (max 1d0 min-size))))))
                     (t 1))))
           (loop repeat n do (dolist (in inner) (push in out)))))
        (t (push tr out))))
    (nreverse out)))

(defun track-min (tr)
  (cond
    ((numberp tr) tr)
    ((and (consp tr) (eq (car tr) :px)) (cdr tr))
    ((and (consp tr) (eq (car tr) :minmax))
     (track-min (second tr)))
    (t 100d0)))

(defun resolve-track-sizes (tracks space gap)
  (let* ((expanded (or (expand-repeats tracks space) (list :auto)))
         (n (length expanded))
         (gap-total (if (> n 1) (* gap (1- n)) 0d0))
         (budget (max 0d0 (- space gap-total)))
         (sizes (make-list n :initial-element 0d0))
         (flex nil)
         (fixed-sum 0d0))
    (loop for tr in expanded
          for i from 0
          do (cond
               ((numberp tr) (setf (nth i sizes) tr) (incf fixed-sum tr))
               ((and (consp tr) (eq (car tr) :px))
                (setf (nth i sizes) (cdr tr)) (incf fixed-sum (cdr tr)))
               ((and (consp tr) (eq (car tr) :%))
                (let ((p (* 0.01d0 (cdr tr) space)))
                  (setf (nth i sizes) p) (incf fixed-sum p)))
               ((and (consp tr) (eq (car tr) :fr))
                (push (cons i (cdr tr)) flex))
               ((eq tr :auto) (push (cons i 1d0) flex))
               ((and (consp tr) (eq (car tr) :minmax))
                (let ((lo (or (track-min (second tr)) 0d0))
                      (hi (third tr)))
                  (cond
                    ((and (consp hi) (eq (car hi) :fr))
                     (push (cons i (cdr hi)) flex)
                     (setf (nth i sizes) lo))
                    (t (let ((h (or (track-min hi) lo)))
                         (setf (nth i sizes) (max lo h))
                         (incf fixed-sum (nth i sizes)))))))
               (t (push (cons i 1d0) flex))))
    (let* ((flex-sum (reduce #'+ flex :key #'cdr :initial-value 0d0))
           (free (max 0d0 (- budget fixed-sum))))
      (when (and flex (> flex-sum 0d0))
        (dolist (f flex)
          (incf (nth (car f) sizes) (* free (/ (cdr f) flex-sum))))))
    sizes))

(defun grid-generated-item-p (node)
  (let ((display (and (consp node) (eq (car node) :gen) (third node)
                      (computed-display (third node)))))
    (and display (not (member display '(:none :inline :contents))))))

(defun grid-item-style (node)
  (cond ((dom-element-p node) (dom-element-style node))
        ((grid-generated-item-p node) (third node))))

(defun multicol-ancestor-p (el)
  (loop for node = el then (dom-node-parent node)
        while (dom-element-p node)
          thereis (let* ((style (dom-element-style node))
                         (count (and style (computed-column-count style)))
                         (raw (and style (style-value style :columns))))
                    (or (and (numberp count) (> count 1))
                        (and (consp raw) (eq (car raw) :raw)
                             (let ((n (ignore-errors (parse-integer (cdr raw) :junk-allowed t))))
                               (and n (> n 1))))))))

(defun grid-lanes-subgrid-parent-p (el style)
  "A grid-lanes box still has to hand its tracks to a subgrid child."
  (and style
       (not (member (computed-display style) '(:grid :inline-grid :none :contents)))
       (or (grid-track-list (computed-grid-columns style))
           (grid-track-list (computed-grid-rows style)))
       ;; Inline column grid-lanes matched their references while still inline.
       (or (not (eq (computed-display style) :inline))
           (and (grid-track-list (computed-grid-rows style))
                (null (grid-track-list (computed-grid-columns style)))))
       (some (lambda (child)
               (and (dom-element-p child)
                    (let ((st (dom-element-style child)))
                      (or (grid-subgrid-p st :columns)
                          (grid-subgrid-p st :rows)))))
             (flow-children el))))

(defun grid-subgrid-p (style axis)
  (and style
       (eq (if (eq axis :columns)
               (computed-grid-columns style)
               (computed-grid-rows style))
           :subgrid)))

(defun grid-track-slice (sizes start span)
  (loop for i from start below (min (+ start (max 1 span)) (length sizes))
        collect (nth i sizes)))

(defun subgrid-content-tracks (sizes gap start-edge end-edge)
  "Fit adopted parent tracks into the subgrid content box.
Internal gaps sit half in each neighboring track; the outer edges lose border and padding."
  (when sizes
    (let ((n (length sizes))
          (half (/ (or gap 0d0) 2d0)))
      (loop for size in sizes
            for i from 0
            collect (max 0d0 (- size
                                (if (zerop i) start-edge half)
                                (if (= i (1- n)) end-edge half)))))))

(defun layout-generated-grid-item (item avail-w element)
  "A generated grid item is a block box with the pseudo-element's style."
  (let* ((text (second item))
         (style (third item))
         (box (make-box :kind :block :style style :element element)))
    (multiple-value-bind (bw ml mr cw) (solve-width style avail-w)
      (declare (ignore ml mr))
      (multiple-value-bind (bt br bb bl) (border4 style)
        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
          (setf cw (max 0d0 (- bw bl br pl pr)))
          (let* ((line (layout-inline-run (list (make-dom-text :text (or text "")))
                                          (+ bl pl) (+ bt pt) cw style))
                 (content-h (if line (box-h line) (used-line-height style))))
            (setf (box-x box) 0d0
                  (box-y box) 0d0
                  (box-w box) bw
                  (box-h box) (+ content-h bt bb pt pb)
                  (box-children box) (and line (list line)))
            box))))))

(defun layout-grid-in-flow-item (item avail-w row-sizes col-sizes col-gap row-gap el)
  (cond
    ((grid-generated-item-p item)
     (layout-generated-grid-item item avail-w el))
    ((dom-element-p item)
     (let ((st (dom-element-style item)))
       (if (and st (member (computed-display st) '(:grid :inline-grid))
                (eq (computed-writing-mode st)
                    (computed-writing-mode (dom-element-style el)))
                (not (multicol-ancestor-p el))
                (or (and (grid-subgrid-p st :columns) col-sizes)
                    (and (grid-subgrid-p st :rows) row-sizes)))
           (let ((*subgrid-col-sizes* (and (grid-subgrid-p st :columns) col-sizes))
                 (*subgrid-row-sizes* (and (grid-subgrid-p st :rows) row-sizes))
                 (*subgrid-col-gap* col-gap)
                 (*subgrid-row-gap* row-gap))
             (layout-element item 0d0 0d0 avail-w nil nil))
           (layout-element item 0d0 0d0 avail-w nil nil))))))

(defun layout-grid (el x y avail-w avail-h containing)
  (let* ((style (dom-element-style el))
         (box (make-element-box el :grid style)))
    (multiple-value-bind (bw ml mr cw) (solve-width style avail-w)
      (declare (ignore mr))
        (multiple-value-bind (bt br bb bl) (border4 style)
        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
          (let* ((subgrid-cols (and (grid-subgrid-p style :columns) *subgrid-col-sizes*))
                 (subgrid-rows (and (grid-subgrid-p style :rows) *subgrid-row-sizes*))
                 (col-gap (if (and subgrid-cols
                                   (zerop (computed-column-gap style))
                                   *subgrid-col-gap*)
                              *subgrid-col-gap*
                              (computed-column-gap style)))
                 (row-gap (if (and subgrid-rows
                                   (zerop (computed-row-gap style))
                                   *subgrid-row-gap*)
                              *subgrid-row-gap*
                              (computed-row-gap style)))
                 ;; A fieldset's grid template belongs to its contents. The
                 ;; anonymous fieldset content box uses the same tracks and areas.
                 (col-tracks (grid-area-tracks style :columns
                                               (string= (dom-element-tag el) "fieldset")))
                 (cols (cond (subgrid-cols
                              (subgrid-content-tracks subgrid-cols col-gap
                                                      (+ bl pl) (+ br pr)))
                             ((eq col-tracks :subgrid)
                              (resolve-track-sizes (list :auto) cw col-gap))
                             (t (resolve-track-sizes col-tracks cw col-gap))))
                 (items (remove-if #'out-of-flow-p
                                   (remove-if-not (lambda (node)
                                                    (or (dom-element-p node)
                                                        (grid-generated-item-p node)))
                                                  (flex-items el))))
                 (abs-items (remove-if-not #'out-of-flow-p
                                           (remove-if-not #'dom-element-p (flex-items el))))
                 (flow-col (or (eq (computed-grid-auto-flow style) :column)
                               (and (grid-lanes-subgrid-parent-p el style)
                                    (grid-track-list (computed-grid-rows style))
                                    (null (grid-track-list (computed-grid-columns style))))))
                 (cursor-c 0) (cursor-r 0)
                 (placements nil)
                 (nrow 0) (ncol (length cols))
                 (col-lines (length cols))
                 (explicit-row-tracks (cond (subgrid-rows subgrid-rows)
                                            ((listp (computed-grid-rows style))
                                             (expand-repeats (computed-grid-rows style)
                                                             (or (definite-length (computed-height style) avail-w) 0d0)))
                                            (t nil)))
                 (row-lines (length explicit-row-tracks)))
            (dolist (it items)
              (let* ((st (grid-item-style it))
                     (gs (computed-grid-column st))
                     (gr (computed-grid-row st)))
                (multiple-value-bind (cs cspan)
                    (if gs (grid-placement-start-span gs col-lines) (values nil 1))
                (multiple-value-bind (rs rspan)
                    (if gr (grid-placement-start-span gr row-lines) (values nil 1))
                (multiple-value-bind (ac ar acs ars)
                    (grid-named-area (computed-grid-areas style)
                                     (computed-grid-area-name st))
                  (when ac
                    (setf cs (1+ ac)
                          rs (1+ ar)
                          cspan acs
                          rspan ars)))
                (unless cs
                  (setf cs (1+ cursor-c)))
                (unless rs
                  (setf rs (1+ cursor-r)))
                (push (list it (1- cs) (1- rs) cspan rspan) placements)
                (setf ncol (max ncol (+ (1- cs) cspan)))
                (setf nrow (max nrow (+ (1- rs) rspan)))
                (if flow-col
                    (progn
                      (unless (and (grid-lanes-subgrid-parent-p el style) gr)
                        (setf cursor-r (+ (1- rs) rspan)))
                      (when (and (grid-lanes-subgrid-parent-p el style)
                                 (>= cursor-r (max 1 row-lines)))
                        (setf cursor-r 0)
                        (incf cursor-c)))
                    (progn
                      (setf cursor-c (+ (1- cs) cspan))
                      (when (>= cursor-c ncol)
                        (setf cursor-c 0)
                        (incf cursor-r))))))))
            (when (< (length cols) ncol)
              (setf cols (append cols (make-list (- ncol (length cols)) :initial-element
                                                 (/ cw (max 1 ncol))))))
            (let* ((explicit-rows (computed-grid-rows style))
                   (row-count (max 1 nrow
                                   (cond (subgrid-rows (length subgrid-rows))
                                         ((listp explicit-rows) (length explicit-rows))
                                         (t 0))))
                   (early-rows (cond (subgrid-rows
                                      (subgrid-content-tracks subgrid-rows row-gap
                                                              (+ bt pt) (+ bb pb)))
                                     ((listp explicit-rows)
                                      (resolve-track-sizes
                                       explicit-rows
                                       (or (definite-length (computed-height style) avail-w) 0d0)
                                       row-gap))))
                   (rows-ready (and early-rows
                                    (every (lambda (size) (> size 0.5d0)) early-rows)))
                   (measured nil))
              (dolist (p (nreverse placements))
                (destructuring-bind (it c r cs rs) p
                  (let* ((w (loop for i from c below (min (+ c cs) (length cols))
                                  sum (nth i cols)))
                         (child (layout-grid-in-flow-item
                                 it (max 1d0 w)
                                 (and rows-ready (grid-track-slice early-rows r rs))
                                 (grid-track-slice cols c cs)
                                 col-gap row-gap el)))
                    (when child
                      (push (list child c r cs rs (max 1d0 w) it) measured)))))
              (setf measured (nreverse measured))
              (let* ((content-rows (make-list row-count :initial-element 0d0))
                     (row-space (or (definite-length (computed-height style) avail-w) 0d0))
                     (row-defs (unless subgrid-rows
                                 (let ((defs (cond
                                               ((listp explicit-rows)
                                                (expand-repeats explicit-rows row-space))
                                               ((string= (dom-element-tag el) "fieldset")
                                                (grid-track-list
                                                 (grid-area-tracks style :rows t)))
                                               (t (make-list row-count :initial-element :auto)))))
                                   (if (and (listp defs) (< (length defs) row-count))
                                       (append defs (make-list (- row-count (length defs))
                                                               :initial-element :auto))
                                       defs))))
                     (resolved (or (and rows-ready early-rows)
                                   (and subgrid-rows early-rows)
                                   (resolve-track-sizes
                                    (or (grid-track-list explicit-rows)
                                        (and (string= (dom-element-tag el) "fieldset")
                                             (grid-track-list
                                              (grid-area-tracks style :rows t)))
                                        (make-list row-count :initial-element :auto))
                                    row-space
                                    row-gap))))
                (dolist (m measured)
                  (destructuring-bind (child c r cs rs &rest rest) m
                    (declare (ignore c cs rest))
                    (when (and (< r row-count) (<= (or rs 1) 1))
                      (setf (nth r content-rows)
                            (max (nth r content-rows) (box-h child))))))
                (when (< (length resolved) row-count)
                  (setf resolved (append resolved
                                         (make-list (- row-count (length resolved))
                                                    :initial-element 0d0))))
                (loop for i from 0 below (min row-count (length resolved))
                      when (< (nth i resolved) 0.5d0)
                        do (setf (nth i resolved) (nth i content-rows)))
                (when row-defs
                  (dolist (m (stable-sort (copy-list measured) #'<
                                          :key (lambda (entry) (or (fifth entry) 1))))
                    (destructuring-bind (child c r cs rs &rest rest) m
                      (declare (ignore c cs rest))
                      (when (and (> (or rs 1) 1) (< r row-count))
                        (grow-grid-span resolved row-defs r rs (box-h child) row-gap)))))
                (dolist (m measured)
                  (destructuring-bind (child c r cs rs w it) m
                    (declare (ignore child c cs w))
                    (when (and (dom-element-p it)
                               (> (or rs 1) 1)
                               (grid-subgrid-p (dom-element-style it) :rows))
                      (let* ((child-gap (computed-row-gap (dom-element-style it)))
                             (extra (max 0d0 (- child-gap row-gap)))
                             (need (+ child-gap (/ extra 2d0))))
                        (loop for i from r below (min row-count (+ r rs))
                              when (and row-defs
                                        (< (nth i resolved) 0.5d0)
                                        (grid-track-flexible-p (nth i row-defs)))
                                do (setf (nth i resolved) need))))))
                (unless rows-ready
                  (setf measured
                        (mapcar (lambda (m)
                                  (destructuring-bind (child c r cs rs w it) m
                                    (if (and (dom-element-p it)
                                             (eq (computed-writing-mode (dom-element-style it))
                                                 (computed-writing-mode style))
                                             (not (multicol-ancestor-p el))
                                             (grid-subgrid-p (dom-element-style it) :rows))
                                        (let ((again (layout-grid-in-flow-item
                                                      it (max 1d0 w)
                                                      (grid-track-slice resolved r rs)
                                                      (grid-track-slice cols c cs)
                                                      col-gap row-gap el)))
                                          (list (or again child) c r cs rs w it))
                                        m)))
                                measured)))
                (let ((row-y (make-array row-count :initial-element 0d0))
                      (col-x (make-array (length cols) :initial-element 0d0))
                      (acc 0d0)
                      (kids nil)
                      (content-h 0d0))
                  (loop for s in cols for i from 0 do
                    (setf (aref col-x i) acc)
                    (incf acc (+ s col-gap)))
                  (setf acc 0d0)
                  (loop for s in resolved for i from 0 below row-count do
                    (setf (aref row-y i) acc)
                    (incf acc (+ s row-gap)))
                  (dolist (m measured)
                    (destructuring-bind (child c r cs rs w &optional it) m
                      (declare (ignore w it))
                      (let* ((area-w (loop for i from c below (min (+ c cs) (length cols))
                                           sum (nth i cols)))
                             (area-h (loop for i from r below (min (+ r (or rs 1)) row-count)
                                           sum (nth i resolved)))
                             (st (box-style child))
                             (align (self-align-value st (computed-align-items style)))
                             (justify (self-justify-value st style)))
                        ;; A fieldset grid item with auto size fills its area.
                        (when (and st
                                   (string= (dom-element-tag el) "fieldset")
                                   (grid-stretch-align-p justify)
                                   (eq (computed-width st) :auto)
                                   (< (box-w child) area-w))
                          (setf (box-w child) area-w))
                        (when (and st
                                   (string= (dom-element-tag el) "fieldset")
                                   (grid-stretch-align-p align)
                                   (eq (computed-height st) :auto)
                                   (< (box-h child) area-h))
                          (setf (box-h child) area-h))
                        (place-box child
                                   (+ x ml bl pl (aref col-x (min c (1- (length cols)))))
                                   (+ y bt pt (if (< r row-count) (aref row-y r) 0d0)
                                      (align-offset align (computed-align-self-safe st)
                                                    area-h (box-h child))))
                        (when (and cs (> cs 1))
                          (setf (box-w child) area-w))
                        (push child kids)
                        (setf content-h (max content-h
                                             (- (+ (box-y child) (box-h child))
                                                (+ y bt pt)))))))
                  (let ((specified-h (definite-length (computed-height style) avail-h)))
                    (setf content-h (empty-editing-host-content-height
                                     el style specified-h content-h))
                    (setf content-h (size-contained-content-height style specified-h content-h))
                    (setf (box-x box) (+ x ml)
                          (box-y box) y
                          (box-w box) bw
                          (box-h box) (+ (if specified-h specified-h content-h)
                                         bt bb pt pb)
                          (box-children box) (nreverse kids)))
                  (let* ((content-w cw)
                         (content-h (max 0d0 (- (box-h box) bt bb pt pb)))
                         (vertical (eq (computed-writing-mode style) :vertical-rl))
                         (rtl (eq (computed-direction style) :rtl)))
                    (dolist (it abs-items)
                      (let* ((st (dom-element-style it))
                             (child (layout-element it 0d0 0d0 content-w nil box)))
                        (when child
                          (let* ((align (resolve-self-side
                                          (self-align-value st (computed-align-items style))
                                          st style :align))
                                 (justify (resolve-self-side
                                           (self-justify-value st style)
                                           st style :justify))
                                 (ax (if vertical align justify))
                                 (ay (if vertical justify align))
                                 (safe-x (if vertical
                                             (computed-align-self-safe st)
                                             (computed-justify-self-safe st)))
                                 (safe-y (if vertical
                                             (computed-justify-self-safe st)
                                             (computed-align-self-safe st)))
                                 (cb (if (member (computed-position style) '(:relative :absolute :fixed :sticky))
                                         box
                                         (or containing box)))
                                 (cbx (+ (box-x cb) (nth-value 3 (border4 (box-style cb)))))
                                 (cby (+ (box-y cb) (nth-value 0 (border4 (box-style cb)))))
                                 (cbw (box-w cb))
                                 (cbh (box-h cb))
                                 (left (definite-length (computed-left st) cbw))
                                 (right (definite-length (computed-right st) cbw))
                                 (top (definite-length (computed-top st) cbh))
                                 (bottom (definite-length (computed-bottom st) cbh))
                                 (px (+ (box-x box) bl pl
                                        (align-offset ax nil content-w (box-w child)
                                                      :rtl (and (not vertical) rtl)
                                                      :vertical vertical)))
                                 (py (+ (box-y box) bt pt
                                        (align-offset ay nil content-h (box-h child)))))
                            (multiple-value-bind (area-w area-h)
                                (abspos-safe-area style st content-w content-h)
                              (when (and safe-x (> (box-w child) area-w))
                                (setf ax :start))
                              (when (and safe-y (> (box-h child) area-h))
                                (setf ay :start)))
                            (setf px (+ (box-x box) bl pl
                                        (align-offset ax nil content-w (box-w child)
                                                      :rtl (and (not vertical) rtl)
                                                      :vertical vertical))
                                  py (+ (box-y box) bt pt
                                        (align-offset ay nil content-h (box-h child))))
                            ;; A specified inset wins on that axis. The other axis
                            ;; keeps the static position. When the grid itself is
                            ;; the containing block, baseline refs matched only
                            ;; while those insets stayed unused.
                            (unless (or (eq cb box)
                                        (> (box-w child) content-w)
                                        (> (box-h child) content-h))
                              (when left (setf px (+ cbx left)))
                              (when (and right (null left))
                                (setf px (- (+ cbx cbw) right (box-w child))))
                              (when top (setf py (+ cby top)))
                              (when (and bottom (null top))
                                (setf py (- (+ cby cbh) bottom (box-h child)))))
                            (place-box child px py)
                            (push child (box-children box))))))))
                  box))))))))

(defun table-caption (el)
  (labels ((walk (n)
             (dolist (c (dom-node-children n))
               (when (dom-element-p c)
                 (cond
                   ((or (eq (computed-display (dom-element-style c)) :table-caption)
                        (string= (dom-element-tag c) "caption"))
                    (return-from table-caption c))
                   ((not (or (string= (dom-element-tag c) "tr")
                             (eq (computed-display (dom-element-style c)) :table-row)))
                    (walk c)))))))
    (walk el)
    nil))

(defun table-cell-element-p (el)
  (and (dom-element-p el)
       (or (member (dom-element-tag el) '("td" "th") :test #'string=)
           (and (dom-element-style el)
                (eq (computed-display (dom-element-style el)) :table-cell)))))

(defun table-rows (el)
  "Rows in paint order: header, then body, then footer, whatever the source order.
Table cells that sit directly in a table or row group form an anonymous row."
  (let ((head nil) (body nil) (foot nil))
    (labels ((kind (parent)
               (cond
                 ((not (dom-element-p parent)) :body)
                 ((or (string= (dom-element-tag parent) "thead")
                      (eq (computed-display (dom-element-style parent)) :table-header-group))
                  :head)
                 ((or (string= (dom-element-tag parent) "tfoot")
                      (eq (computed-display (dom-element-style parent)) :table-footer-group))
                  :foot)
                 (t :body)))
             (walk (n)
               (dolist (c (dom-node-children n))
                 (when (dom-element-p c)
                   (cond
                     ((or (eq (computed-display (dom-element-style c)) :table-row)
                          (string= (dom-element-tag c) "tr"))
                      (case (kind n)
                        (:head (push c head))
                        (:foot (push c foot))
                        (t (push c body))))
                     (t (walk c)))))))
      (walk el)
      (let ((rows (append (nreverse head) (nreverse body) (nreverse foot))))
        (or rows
            ;; A rendered legend with display:table can hold cells directly.
            ;; Other tables keep the earlier row search so existing cases stay put.
            (when (string-equal (dom-element-tag el) "legend")
              (labels ((implicit (n)
                         (when (dom-element-p n)
                           (let ((kids (element-children n)))
                             (cond
                               ((some #'table-cell-element-p kids) (list n))
                               (t (mapcan #'implicit kids)))))))
                (implicit el))))))))

(defun cell-colspan (cell)
  (let* ((raw (and (dom-element-p cell) (dom-attr cell "colspan")))
         (n (and raw (ignore-errors (parse-integer raw :junk-allowed t)))))
    (max 1 (or n 1))))

(defun group-rows (row)
  "The tr elements in ROW's row group, in source order."
  (let ((parent (and (dom-element-p row) (dom-node-parent row))))
    (if (not (dom-element-p parent))
        (list row)
        (or (remove-if-not (lambda (c)
                             (and (dom-element-p c)
                                  (string-equal (dom-element-tag c) "tr")))
                           (dom-node-children parent))
            (list row)))))

(defun cell-rowspan (cell &optional row)
  "ROWSPAN. Zero means the rest of the row group, including this row."
  (let* ((raw (and (dom-element-p cell) (dom-attr cell "rowspan")))
         (n (and raw (ignore-errors (parse-integer raw :junk-allowed t)))))
    (cond
      ((and n (zerop n))
       (max 1 (or (loop for tail on (and row (group-rows row))
                        when (eq (car tail) row)
                          return (length tail))
                  1)))
      (t (max 1 (or n 1))))))

(defun cell-at-column (row index)
  "The cell in ROW that covers column INDEX."
  (let ((col 0))
    (dolist (cell (row-cells row))
      (let ((span (cell-colspan cell)))
        (when (and (>= index col) (< index (+ col span)))
          (return-from cell-at-column cell))
        (incf col span)))
    nil))

(defun row-column-count (row)
  (reduce #'+ (row-cells row) :key #'cell-colspan :initial-value 0))

(defun row-cells (row)
  (or (remove-if-not
       (lambda (c)
         (or (member (computed-display (dom-element-style c)) '(:table-cell))
             (member (dom-element-tag c) '("td" "th") :test #'string=)))
       (element-children row))
      (element-children row)))

(defun border-edge (style side)
  (multiple-value-bind (bt br bb bl) (border4 style)
    (case side
      (:right br)
      (:left bl)
      (:bottom bb)
      (t bt))))

(defun content-ink-right (box)
  "Right edge of real content inside BOX. Line boxes and the block that
wraps a line stretch to the available width, so their own width is ignored."
  (labels ((walk (b)
             (let ((kids (box-children b)))
               (if (and kids (member (box-kind b) '(:line :block)))
                   (reduce #'max kids :key #'walk :initial-value (box-x b))
                   (+ (box-x b) (box-w b))))))
    (let ((kids (box-children box)))
      (if kids
          (reduce #'max kids :key #'walk :initial-value (box-x box))
          (+ (box-x box) (box-w box))))))

(defun ink-border-box (style box)
  "Border-box width from the ink inside BOX, plus the right border and padding."
  (multiple-value-bind (bt br bb bl) (border4 style)
    (declare (ignore bt bb bl))
    (multiple-value-bind (pt pr pb pl) (pad4 style 0d0)
      (declare (ignore pt pb pl))
      (+ (max 0d0 (- (content-ink-right box) (box-x box))) br pr))))

(defun line-items-width (box)
  "Width of the widest run of items, ignoring a line stretched for alignment."
  (labels ((walk (b)
             (cond
               ((and (eq (box-kind b) :line) (box-children b))
                (reduce #'+ (box-children b) :key #'box-w :initial-value 0d0))
               ((box-children b)
                (reduce #'max (box-children b) :key #'walk :initial-value 0d0))
               (t (box-w b)))))
    (walk box)))

(defun cell-max-content-width (cell)
  "Border-box width of CELL on one line. A specified width is that width."
  (let* ((style (dom-element-style cell))
         (box (layout-element cell 0d0 0d0 100000d0 nil nil :shrink t)))
    (cond
      ((null box) 0d0)
      ((not (eq (computed-width style) :auto)) (box-w box))
      (t (multiple-value-bind (bt br bb bl) (border4 style)
           (declare (ignore bt bb))
           (multiple-value-bind (pt pr pb pl) (pad4 style 0d0)
             (declare (ignore pt pb))
             (+ (line-items-width box) bl br pl pr)))))))

(defun cell-nowrap-width (cell)
  "Border box of CELL on one line. A specified width does not shrink it."
  (let* ((style (dom-element-style cell))
         (saved (computed-width style)))
    (setf (computed-width style) :auto)
    (unwind-protect
         (let ((box (layout-element cell 0d0 0d0 100000d0 nil nil :shrink t)))
           (if (or (null box) (null style))
               0d0
               (multiple-value-bind (bt br bb bl) (border4 style)
                 (declare (ignore bt bb))
                 (multiple-value-bind (pt pr pb pl) (pad4 style 0d0)
                   (declare (ignore pt pb))
                   (+ (line-items-width box) bl br pl pr)))))
      (setf (computed-width style) saved))))

(defun element-min-content-width (el)
  "Width of the longest unbreakable line. Used so a caption can widen a table."
  (let* ((style (dom-element-style el))
         (box (layout-element el 0d0 0d0 1d0 nil nil :shrink t)))
    (cond
      ((null box) 0d0)
      ((not (eq (computed-width style) :auto)) (box-w box))
      (t (ink-border-box style box)))))

(defun measure-table-columns (rows ncols)
  "Preferred border-box width of each column. A colspan cell that is wider
than the columns it covers shares the extra across those columns."
  (let ((cols (make-array ncols :initial-element 0d0))
        (spans nil)
        (covered (make-array ncols :initial-element 0)))
    (dolist (row rows)
      (let ((col 0))
        (dolist (cell (row-cells row))
          (loop while (and (< col ncols) (> (aref covered col) 0))
                do (incf col))
          (when (< col ncols)
            (let* ((span (min (cell-colspan cell) (max 1 (- ncols col))))
                   (rspan (cell-rowspan cell row))
                   (w (cell-max-content-width cell)))
              (if (= span 1)
                  (setf (aref cols col) (max (aref cols col) w))
                  (push (list col span w) spans))
              (dotimes (i span)
                (when (< (+ col i) ncols)
                  (setf (aref covered (+ col i)) rspan)))
              (incf col span))))
        (dotimes (i ncols)
          (when (> (aref covered i) 0)
            (decf (aref covered i))))))
    (dolist (sp spans)
      (destructuring-bind (start span w) sp
        (let ((sum (loop for i from start below (+ start span) sum (aref cols i))))
          (when (> w (+ sum 0.5d0))
            (let ((extra (/ (- w sum) span)))
              (dotimes (i span)
                (incf (aref cols (+ start i)) extra)))))))
    cols))

(defun inset-collapsed-cell (box)
  "Center a collapsed border on the cell edge. Half of each border sits
outside the border box, so the box is content plus padding plus one border."
  (let ((st (box-style box)))
    (when st
      (multiple-value-bind (bt br bb bl) (border4 st)
        (let ((hl (/ bl 2d0)) (hr (/ br 2d0))
              (ht (/ bt 2d0)) (hb (/ bb 2d0)))
          (incf (box-x box) hl)
          (decf (box-w box) (+ hl hr))
          (incf (box-y box) ht)
          (decf (box-h box) (+ ht hb)))))))

(defun collapsed-shared-width (rows &optional rtl)
  "The widest shared vertical border. Counted in both neighboring cells.
RTL tables meet on the opposite physical edges because columns run right to left."
  (let ((share 0d0)
        (prev-side (if rtl :left :right))
        (cell-side (if rtl :right :left)))
    (dolist (row rows)
      (let ((prev nil))
        (dolist (cell (row-cells row))
          (when prev
            (setf share (max share
                             (max (border-edge (dom-element-style prev) prev-side)
                                  (border-edge (dom-element-style cell) cell-side)))))
          (setf prev cell))))
    share))

(defun column-collapsed-p (node)
  (and node (dom-element-style node)
       (eq (computed-visibility (dom-element-style node)) :collapse)))

(defun row-group-p (el)
  (and (dom-element-p el)
       (or (member (dom-element-tag el) '("thead" "tbody" "tfoot") :test #'string=)
           (and (dom-element-style el)
                (member (computed-display (dom-element-style el))
                        '(:table-header-group :table-row-group :table-footer-group))))))

(defun row-collapsed-p (row)
  "A row is collapsed when it or its row group has visibility:collapse."
  (let ((parent (and (dom-element-p row) (dom-node-parent row))))
    (or (and (dom-element-style row)
             (eq (computed-visibility (dom-element-style row)) :collapse))
        (and (row-group-p parent)
             (dom-element-style parent)
             (eq (computed-visibility (dom-element-style parent)) :collapse)))))

(defstruct (table-background-box (:include box))
  ;; References to the table's cells, not children to lay out or paint again.
  cells)

(defun table-background-layer (node kind cells &optional top bottom)
  "Position the background over the layer, but paint only in its cells."
  (when cells
    (let ((x0 (reduce #'min cells :key #'box-x))
          (y0 (or top (reduce #'min cells :key #'box-y)))
          (x1 (reduce #'max cells :key (lambda (c) (+ (box-x c) (box-w c)))))
          (y1 (or bottom (reduce #'max cells :key (lambda (c) (+ (box-y c) (box-h c)))))))
      (make-table-background-box :kind kind :element node :style (dom-element-style node)
                                 :tag (dom-element-tag node) :id (dom-element-id node)
                                 :x x0 :y y0 :w (- x1 x0) :h (- y1 y0)
                                 :cells cells))))

(defun place-row-backgrounds (rows row-boxes)
  "Row groups paint below rows. A spanning cell belongs to its starting row."
  (let ((groups nil)
        (layers nil))
    (flet ((background-p (node)
             (let ((st (dom-element-style node)))
               (and st (or (computed-background st)
                           (computed-background-gradient st)
                           (stringp (computed-background-image st)))))))
      (loop for row in rows
            for cells in row-boxes
            for parent = (dom-node-parent row)
            when cells do
              ;; An anonymous row can be the table itself. That background
              ;; already paints on the table, and a second layer would cover
              ;; the cell text because the table is not one of its own children.
              (when (and (background-p row)
                         (let ((st (dom-element-style row)))
                           (not (and st (member (computed-display st)
                                                '(:table :inline-table))))))
                (push (table-background-layer row :table-row cells) layers))
              (when (and (row-group-p parent) (background-p parent))
                (let ((group (assoc parent groups)))
                  (unless group
                    (setf group (list parent))
                    (push group groups))
                  (dolist (cell cells) (push cell (cdr group)))))))
    (nconc (loop for (group . cells) in (nreverse groups)
                 collect (table-background-layer group :table-row-group cells))
           (nreverse layers))))

(defun collapsed-column-flags (el ncols)
  "True for each column whose col or colgroup is visibility:collapse."
  (let ((flags (make-array ncols :initial-element nil))
        (index 0))
    (dolist (spec (table-column-specs el))
      (destructuring-bind (node span group) spec
        (when (or (column-collapsed-p node)
                  (and group (not (eq group node)) (column-collapsed-p group)))
          (loop for k from 0 below span
                for col = (+ index k)
                when (< col ncols)
                do (setf (aref flags col) t)))
        (incf index span)))
    flags))

(defun leading-collapsed-p (collapsed index)
  (and (< index (length collapsed))
       (aref collapsed index)
       (loop for i from 0 to index
             always (aref collapsed i))))

(defun column-gap-after (index collapsed space)
  "Border-spacing after column INDEX. A collapsed column drops the gap
before it. A leading run of collapsed columns also drops the gap after
the run."
  (cond
    ((or (null collapsed) (<= space 0d0) (>= index (length collapsed))) 0d0)
    ((leading-collapsed-p collapsed index) 0d0)
    ((and (< (1+ index) (length collapsed))
          (aref collapsed (1+ index)))
     0d0)
    (t space)))

(defun column-outer-width (cols gap space-x)
  "Content width of the columns plus the gaps or border-spacing around them."
  (let ((n (length cols)))
    (+ (reduce #'+ cols :initial-value 0d0)
       (if (> space-x 0d0)
           (* space-x (1+ n))
           (* gap (max 0 (1- n)))))))

(defun column-span-width (cols start span gap)
  (+ (loop for i from start below (+ start span) sum (if (< i (length cols))
                                                         (aref cols i)
                                                         0d0))
     (* gap (max 0 (1- span)))))

(defun table-column-specs (el)
  "Col elements in source order, each as (element span colgroup-or-nil)."
  (let ((specs nil))
    (dolist (c (dom-node-children el))
      (when (dom-element-p c)
        (cond
          ((string= (dom-element-tag c) "col")
           (push (list c (max 1 (or (ignore-errors (parse-integer (or (dom-attr c "span") "1"))) 1)) nil)
                 specs))
          ((string= (dom-element-tag c) "colgroup")
           (let ((inner (remove-if-not (lambda (k)
                                         (and (dom-element-p k)
                                              (string= (dom-element-tag k) "col")))
                                       (dom-node-children c))))
             (if inner
                 (dolist (k inner)
                   (push (list k (max 1 (or (ignore-errors (parse-integer (or (dom-attr k "span") "1"))) 1)) c)
                         specs))
                 (push (list c (max 1 (or (ignore-errors (parse-integer (or (dom-attr c "span") "1"))) 1)) c)
                       specs)))))))
    (nreverse specs)))

(defun place-column-boxes (specs origins)
  "Column groups paint below columns. Each layer covers cells originating
in its range, even when a cell spans into another column group."
  (let ((top (loop for cells across origins when cells
                   minimize (reduce #'min cells :key #'box-y)))
        (bottom (loop for cells across origins when cells
                      maximize (reduce #'max cells :key (lambda (c) (+ (box-y c) (box-h c))))))
        (groups nil)
        (columns nil)
        (group-start 0)
        (start 0))
    (flet ((layer (node from to)
             (let ((cells (loop for i from from below to append (aref origins i))))
               (table-background-layer node :table-column cells top bottom))))
      (loop for ((node span group) next) on specs
            for end = (min (length origins) (+ start span))
            while (< start (length origins))
            do (unless (eq node group)
                 (push (layer node start end) columns))
               (unless (and group (eq group (third next)) (< end (length origins)))
                 (when group
                   (push (layer group group-start end) groups))
                 (setf group-start end))
               (setf start end)))
    (delete nil (nreconc groups (nreverse columns)))))

(defun html-table-border-width (el)
  "Pixel width from a table border attribute, or NIL when it is absent.
The empty string and any value that is not a non-negative integer are 1."
  (let ((raw (and (dom-element-p el) (dom-attr el "border"))))
    (when raw
      (let* ((s (string-trim '(#\space #\newline #\tab #\return) raw))
             (n (and (plusp (length s))
                     (ignore-errors (parse-integer s :junk-allowed t)))))
        (if (and (integerp n) (>= n 0))
            n
            1)))))

(defun apply-table-border-attr (el)
  "The border attribute is a 1px inset on each cell and an outset frame
of that width. Empty and invalid values use 1px. Zero draws no border.
bordercolor paints the frame and the cells. An author border is left alone.
The border color otherwise stays the CSS color, matching border-style outset."
  (let* ((n (html-table-border-width el))
         (style (dom-element-style el)))
    (when (and style n (> n 0) (eq (computed-bts style) :none))
      (let* ((px (float n 1d0))
             (colored (plusp (length (string-trim '(#\space #\newline #\tab #\return)
                                                  (or (dom-attr el "bordercolor") "")))))
             (edge (if colored :solid :outset))
             (cell-edge (if colored :solid :inset))
             (ink (and colored (or (computed-btc style) (color-bytes 128 128 128)))))
        (setf (computed-bt style) px (computed-br style) px
              (computed-bb style) px (computed-bl style) px
              (computed-bts style) edge (computed-brs style) edge
              (computed-bbs style) edge (computed-bls style) edge)
        (when colored
          (setf (computed-btc style) ink (computed-brc style) ink
                (computed-bbc style) ink (computed-blc style) ink))
        (labels ((walk (node)
                   (dolist (c (dom-node-children node))
                     (when (dom-element-p c)
                       (if (member (dom-element-tag c) '("td" "th") :test #'string=)
                           (let ((st (dom-element-style c)))
                             (when (and st (eq (computed-bts st) :none))
                               (setf (computed-bt st) 1d0 (computed-br st) 1d0
                                     (computed-bb st) 1d0 (computed-bl st) 1d0
                                     (computed-bts st) cell-edge (computed-brs st) cell-edge
                                     (computed-bbs st) cell-edge (computed-bls st) cell-edge)
                               (when colored
                                 (setf (computed-btc st) ink (computed-brc st) ink
                                       (computed-bbc st) ink (computed-blc st) ink))))
                           (walk c))))))
          (walk el))))))

(defun apply-table-cell-attrs (el)
  "cellspacing and cellpadding override the 2px and 1px user-agent defaults."
  (let ((style (dom-element-style el))
        (space (attr-px el "cellspacing"))
        (pad (attr-px el "cellpadding")))
    (when (and style space
               (= (computed-border-spacing-x style) 2d0)
               (= (computed-border-spacing-y style) 2d0))
      (setf (computed-border-spacing-x style) space
            (computed-border-spacing-y style) space))
    (when pad
      (labels ((walk (node)
                 (dolist (c (dom-node-children node))
                   (when (dom-element-p c)
                     (if (member (dom-element-tag c) '("td" "th") :test #'string=)
                         (let ((st (dom-element-style c)))
                           (when (and st
                                      (= (computed-pt st) 1d0)
                                      (= (computed-pr st) 1d0)
                                      (= (computed-pb st) 1d0)
                                      (= (computed-pl st) 1d0))
                             (setf (computed-pt st) pad
                                   (computed-pr st) pad
                                   (computed-pb st) pad
                                   (computed-pl st) pad)))
                         (walk c))))))
        (walk el)))))

(defun apply-table-rules (el)
  "rules collapses the table and draws only the internal borders Chromium draws.
An author border is left alone."
  (let* ((raw (and (dom-element-p el) (dom-attr el "rules")))
         (value (string-downcase (string-trim '(#\space #\newline #\tab #\return) (or raw ""))))
         (style (dom-element-style el)))
    (when (and style (member value '("none" "rows" "cols" "all" "groups") :test #'string=))
      (when (eq (computed-border-collapse style) :separate)
        (setf (computed-border-collapse style) :collapse))
      (let ((gray (or (and (plusp (length (string-trim '(#\space #\newline #\tab #\return)
                                                             (or (dom-attr el "bordercolor") ""))))
                               (computed-btc style))
                          (color-bytes 128 128 128)))
            (marks nil))
        (labels ((mark (cell &key top right bottom left)
                   (when (dom-element-p cell)
                     (let ((old (assoc cell marks)))
                       (if old
                           (setf (second old) (or (second old) top)
                                 (third old) (or (third old) right)
                                 (fourth old) (or (fourth old) bottom)
                                 (fifth old) (or (fifth old) left))
                           (push (list cell top right bottom left) marks)))))
                 (each-cell (fn)
                   (labels ((walk (node)
                              (dolist (c (dom-node-children node))
                                (when (dom-element-p c)
                                  (if (member (dom-element-tag c) '("td" "th") :test #'string=)
                                      (funcall fn c)
                                      (walk c))))))
                     (walk el)))
                 (rows-of (node)
                   (let ((rows nil))
                     (labels ((walk (n)
                                (dolist (c (dom-node-children n))
                                  (when (dom-element-p c)
                                    (if (string= (dom-element-tag c) "tr")
                                        (push c rows)
                                        (walk c))))))
                       (walk node))
                     (nreverse rows))))
          (cond
            ((string= value "groups")
             (dolist (g (dom-node-children el))
               (when (and (dom-element-p g)
                          (member (dom-element-tag g) '("thead" "tbody" "tfoot") :test #'string=))
                 (let ((rows (rows-of g)))
                   (when rows
                     (dolist (cell (row-cells (first rows))) (mark cell :top t))
                     (dolist (cell (row-cells (car (last rows)))) (mark cell :bottom t))))))
             (let ((i 0)
                   (spans nil))
               (dolist (spec (table-column-specs el))
                 (destructuring-bind (node span group) spec
                   (let ((g (cond (group group)
                                  ((string-equal (dom-element-tag node) "colgroup") node))))
                     (when g
                       (let ((old (assoc g spans)))
                         (if old
                             (setf (third old) (+ i span))
                             (push (list g i (+ i span)) spans)))))
                   (incf i span)))
               (dolist (sp spans)
                 (destructuring-bind (g start end) sp
                   (declare (ignore g))
                   (dolist (row (table-rows el))
                     (let ((left (cell-at-column row start))
                           (right (cell-at-column row (1- end))))
                       (when left (mark left :left t))
                       (when right (mark right :right t))))))))
            (t
             (let ((horiz (member value '("rows" "all") :test #'string=))
                   (vert (member value '("cols" "all") :test #'string=)))
               (each-cell (lambda (cell)
                            (mark cell :top horiz :right vert :bottom horiz :left vert))))))
          (each-cell (lambda (cell)
                       (unless (assoc cell marks)
                         (mark cell))))
          (dolist (m marks)
            (destructuring-bind (cell top right bottom left) m
              (let ((st (dom-element-style cell)))
                (when (and st (member (computed-bts st) '(:none :inset)))
                  (setf (computed-bt st) (if top 1d0 0d0)
                        (computed-br st) (if right 1d0 0d0)
                        (computed-bb st) (if bottom 1d0 0d0)
                        (computed-bl st) (if left 1d0 0d0)
                        (computed-bts st) (if top :solid :none)
                        (computed-brs st) (if right :solid :none)
                        (computed-bbs st) (if bottom :solid :none)
                        (computed-bls st) (if left :solid :none)
                        (computed-btc st) gray
                        (computed-brc st) gray
                        (computed-bbc st) gray
                        (computed-blc st) gray))))))))))

(defun apply-table-frame (el)
  "frame chooses which outer sides Chromium draws. The border attribute
supplies the width, defaulting to 1px. An author border is left alone."
  (let* ((raw (and (dom-element-p el) (dom-attr el "frame")))
         (value (string-downcase (string-trim '(#\space #\newline #\tab #\return) (or raw ""))))
         (style (dom-element-style el))
         (known (member value '("void" "above" "below" "hsides" "lhs" "rhs" "vsides" "box" "border")
                        :test #'string=))
         (sides (cond ((string= value "above") '(:top))
                      ((string= value "below") '(:bottom))
                      ((string= value "hsides") '(:top :bottom))
                      ((string= value "lhs") '(:left))
                      ((string= value "rhs") '(:right))
                      ((string= value "vsides") '(:left :right))
                      ((or (string= value "box") (string= value "border"))
                       '(:top :right :bottom :left))
                      (t nil))))
    (when (and style known (member (computed-bts style) '(:none :outset)))
      (let* ((braw (string-trim '(#\space #\newline #\tab #\return) (or (dom-attr el "border") "")))
             (px (if (zerop (length braw))
                     1d0
                     (float (or (ignore-errors (parse-integer braw :junk-allowed t)) 0) 1d0)))
             (gray (color-bytes 128 128 128))
             (colored (plusp (length (string-trim '(#\space #\newline #\tab #\return)
                                                  (or (dom-attr el "bordercolor") ""))))))
        (flet ((side (name)
                 (if (member name sides) (values px :solid) (values 0d0 :hidden))))
          (multiple-value-bind (tw ts) (side :top)
            (multiple-value-bind (rw rs) (side :right)
              (multiple-value-bind (bw bs) (side :bottom)
                (multiple-value-bind (lw ls) (side :left)
                  (setf (computed-bt style) tw (computed-bts style) ts
                        (computed-br style) rw (computed-brs style) rs
                        (computed-bb style) bw (computed-bbs style) bs
                        (computed-bl style) lw (computed-bls style) ls)
                  (unless colored
                    (setf (computed-btc style) gray (computed-brc style) gray
                          (computed-bbc style) gray (computed-blc style) gray)))))))))))

(defun fixed-column-widths (el rows ncols inner space-x gap avail-w)
  "Column widths for table-layout:fixed. Col and first-row widths are kept.
The remaining columns share what is left of the table."
  (let* ((cols (make-array ncols :initial-element nil))
         (spacing (if (> space-x 0d0)
                      (* space-x (1+ ncols))
                      (* gap (max 0 (1- ncols)))))
         (room (max 0d0 (- inner spacing)))
         (col-i 0))
    (dolist (spec (table-column-specs el))
      (destructuring-bind (node span group) spec
        (declare (ignore group))
        (when (string-equal (dom-element-tag node) "col")
          (let ((w (and (dom-element-style node)
                        (definite-length (computed-width (dom-element-style node))
                                         avail-w))))
            (when (numberp w)
              (loop for i from 0 below span
                    for col = (+ col-i i)
                    when (< col ncols)
                    do (setf (aref cols col) w)))))
        (incf col-i span)))
    (let ((col 0)
          (first (car rows)))
      (when first
        (dolist (cell (row-cells first))
          (let* ((span (cell-colspan cell))
                 (st (and (dom-element-p cell) (dom-element-style cell)))
                 (w (and st (= span 1)
                         (definite-length (computed-width st) avail-w))))
            (when (and (numberp w) (< col ncols) (null (aref cols col)))
              (setf (aref cols col) w))
            (incf col span)))))
    (let ((missing 0)
          (used 0d0))
      (dotimes (i ncols)
        (if (numberp (aref cols i))
            (incf used (aref cols i))
            (incf missing)))
      (let ((share (if (> missing 0)
                       (/ (max 0d0 (- room used)) missing)
                       0d0)))
        (dotimes (i ncols)
          (unless (numberp (aref cols i))
            (setf (aref cols i) share)))))
    cols))

(defun specified-column-widths (el ncols inner space-x gap)
  "Column widths for a table with a set width. Percentage and pixel col
widths are kept. Columns without one share what remains."
  (let* ((cols (make-array ncols :initial-element nil))
         (kinds (make-array ncols :initial-element nil))
         (spacing (if (> space-x 0d0)
                      (* space-x (1+ ncols))
                      (* gap (max 0 (1- ncols)))))
         (room (max 0d0 (- inner spacing)))
         (any nil)
         (col-i 0))
    (dolist (spec (table-column-specs el))
      (destructuring-bind (node span group) spec
        (declare (ignore group))
        (when (string-equal (dom-element-tag node) "col")
          (let* ((st (dom-element-style node))
                 (raw (and st (computed-width st)))
                 (px (and st (definite-length raw room))))
            (when (numberp px)
              (setf any t)
              (let ((kind (if (and (consp raw) (eq (car raw) :%)) :percent :pixel)))
                (loop for i from 0 below span
                      for col = (+ col-i i)
                      when (< col ncols)
                      do (setf (aref cols col) px
                               (aref kinds col) kind))))))
        (incf col-i span)))
    ;; A cell width sets a column the col elements left empty. The first
    ;; specified width wins, including one that appears on a later row.
    (let ((covered (make-array ncols :initial-element 0)))
      (dolist (row (table-rows el))
        (let ((col 0))
          (dolist (cell (row-cells row))
            (loop while (and (< col ncols) (> (aref covered col) 0))
                  do (incf col))
            (when (< col ncols)
              (let* ((span (cell-colspan cell))
                     (st (and (dom-element-p cell) (dom-element-style cell)))
                     (raw (and st (computed-width st)))
                     (px (and st (definite-length raw room)))
                     (targets (loop for i from 0 below span
                                    for c = (+ col i)
                                    while (< c ncols)
                                    collect c)))
                (cond
                  ((and (numberp px) (= span 1) (null (aref kinds col)))
                   (setf any t
                         (aref cols col) px
                         (aref kinds col) (if (and (consp raw) (eq (car raw) :%))
                                              :percent :pixel)))
                  ;; A percentage colspan is that share of the table, split
                  ;; evenly. A column that already has a width is left alone.
                  ((and (numberp px) (> span 1)
                        (consp raw) (eq (car raw) :%)
                        targets
                        (every (lambda (c) (null (aref kinds c))) targets))
                   (let ((each (/ px (float (length targets) 1d0))))
                     (dolist (c targets)
                       (setf any t
                             (aref cols c) each
                             (aref kinds c) :percent)))))
                (dotimes (i span)
                  (when (< (+ col i) ncols)
                    (setf (aref covered (+ col i)) (cell-rowspan cell row))))
                (incf col span)))))
        (dotimes (i ncols)
          (when (> (aref covered i) 0)
            (decf (aref covered i))))))
    (unless any
      (return-from specified-column-widths
        (make-array ncols :initial-element (max 1d0 (/ room (max 1 ncols))))))
    (let ((left room))
      (dotimes (i ncols)
        (when (eq (aref kinds i) :percent)
          (let ((w (min (aref cols i) left)))
            (setf (aref cols i) w)
            (decf left w))))
      (let ((pix (loop for i from 0 below ncols
                       when (eq (aref kinds i) :pixel) collect i)))
        (when pix
          (let ((sum (reduce #'+ pix :key (lambda (i) (aref cols i)) :initial-value 0d0)))
            (when (and (> sum left) (> sum 0d0))
              (let ((scale (/ left sum)))
                (dolist (i pix)
                  (setf (aref cols i) (* (aref cols i) scale)))))
            (dolist (i pix)
              (decf left (aref cols i))))))
      (let* ((free (loop for i from 0 below ncols unless (aref kinds i) collect i))
             (bucket (or free
                         (loop for i from 0 below ncols
                               when (eq (aref kinds i) :pixel) collect i)
                         (loop for i from 0 below ncols
                               when (eq (aref kinds i) :percent) collect i))))
        (when (and bucket (> left 0d0))
          (let ((extra (/ left (length bucket))))
            (dolist (i bucket)
              (setf (aref cols i) (+ (or (aref cols i) 0d0) extra)))))))
    cols))

(defun border-style-rank (style)
  (case style
    (:hidden 9)
    (:double 8)
    (:solid 7)
    (:dashed 6)
    (:dotted 5)
    (:ridge 4)
    (:outset 3)
    (:groove 2)
    (:inset 1)
    (t 0)))

(defun side-border (style side)
  (when style
    (multiple-value-bind (bt br bb bl) (border4 style)
      (ecase side
        (:top (list bt (computed-bts style) (computed-btc style)))
        (:right (list br (computed-brs style) (computed-brc style)))
        (:bottom (list bb (computed-bbs style) (computed-bbc style)))
        (:left (list bl (computed-bls style) (computed-blc style)))))))

(defun ranked-border (style side rank)
  (let ((border (side-border style side)))
    (and border (append border (list rank)))))

(defun better-border (a b)
  "CSS collapsed-border conflict winner. A and B are (width style color rank)."
  (cond
    ((null a) b)
    ((null b) a)
    ((eq (second a) :hidden) a)
    ((eq (second b) :hidden) b)
    ((<= (first a) 0d0) b)
    ((<= (first b) 0d0) a)
    ((> (first a) (first b)) a)
    ((> (first b) (first a)) b)
    ((> (border-style-rank (second a)) (border-style-rank (second b))) a)
    ((> (border-style-rank (second b)) (border-style-rank (second a))) b)
    ((>= (fourth a) (fourth b)) a)
    (t b)))

(defun set-side-border (style side winner)
  (when (and style winner)
    (destructuring-bind (width border-style color) (subseq winner 0 3)
      (ecase side
        (:top (setf (computed-bt style) width (computed-bts style) border-style (computed-btc style) color))
        (:right (setf (computed-br style) width (computed-brs style) border-style (computed-brc style) color))
        (:bottom (setf (computed-bb style) width (computed-bbs style) border-style (computed-bbc style) color))
        (:left (setf (computed-bl style) width (computed-bls style) border-style (computed-blc style) color))))))

(defun ignore-internal-table-edges (table)
  "Separated tables ignore border, padding, and margin on rows and row groups."
  (labels ((clear (node)
             (let ((st (dom-element-style node)))
               (when st
                 (setf (computed-bt st) 0d0 (computed-br st) 0d0
                       (computed-bb st) 0d0 (computed-bl st) 0d0
                       (computed-bts st) :none (computed-brs st) :none
                       (computed-bbs st) :none (computed-bls st) :none
                       (computed-pt st) 0d0 (computed-pr st) 0d0
                       (computed-pb st) 0d0 (computed-pl st) 0d0
                       (computed-mt st) 0d0 (computed-mr st) 0d0
                       (computed-mb st) 0d0 (computed-ml st) 0d0))))
           (walk (node)
             (dolist (c (dom-node-children node))
               (when (dom-element-p c)
                 (when (or (row-group-p c)
                           (string= (dom-element-tag c) "tr")
                           (eq (computed-display (dom-element-style c)) :table-row))
                   (clear c))
                 (walk c)))))
    (walk table)))

(defun resolve-collapsed-table-borders (rows)
  "A collapsed edge takes the winning border of the cell, row, and row group."
  (let ((winners nil))
    (loop for row in rows
          for index from 0
          do (let* ((rspan-row row)
                    (group (dom-node-parent row)))
               (declare (ignore rspan-row))
               (dolist (cell (row-cells row))
                 (let* ((st (dom-element-style cell))
                        (rspan (cell-rowspan cell row))
                        (last (min (1- (length rows)) (+ index rspan -1)))
                        (last-row (nth last rows))
                        (top (better-border
                              (ranked-border st :top 6)
                              (better-border
                               (ranked-border (dom-element-style row) :top 5)
                               (ranked-border (and (row-group-p group) (dom-element-style group)) :top 4))))
                        (bottom (better-border
                                 (ranked-border st :bottom 6)
                                 (better-border
                                  (ranked-border (and last-row (dom-element-style last-row)) :bottom 5)
                                  (ranked-border (and last-row
                                                      (row-group-p (dom-node-parent last-row))
                                                      (dom-element-style (dom-node-parent last-row)))
                                                 :bottom 4))))
                        (left (better-border
                               (ranked-border st :left 6)
                               (better-border
                                (ranked-border (dom-element-style row) :left 5)
                                (ranked-border (and (row-group-p group) (dom-element-style group)) :left 4))))
                        (right (better-border
                                (ranked-border st :right 6)
                                (better-border
                                 (ranked-border (dom-element-style row) :right 5)
                                 (ranked-border (and (row-group-p group) (dom-element-style group)) :right 4)))))
                   (push (list cell top right bottom left) winners)))))
    (dolist (w winners)
      (let ((st (dom-element-style (first w))))
        (set-side-border st :top (second w))
        (set-side-border st :right (third w))
        (set-side-border st :bottom (fourth w))
        (set-side-border st :left (fifth w))))))

(defun layout-table (el x y avail-w avail-h containing)
  (declare (ignore containing))
  (apply-table-border-attr el)
  (apply-table-rules el)
  (apply-table-frame el)
  (apply-table-cell-attrs el)
  (if (eq (computed-border-collapse (dom-element-style el)) :collapse)
      (resolve-collapsed-table-borders (table-rows el))
      (ignore-internal-table-edges el))
  (let* ((style (dom-element-style el))
         (box (make-element-box el :table style))
         (rows (table-rows el)))
    (multiple-value-bind (bw ml mr cw) (solve-width style avail-w)
      (declare (ignore mr))
      (multiple-value-bind (bt br bb bl) (border4 style)
        (multiple-value-bind (pt pr pb pl) (pad4 style avail-w)
          (let* ((collapse (eq (computed-border-collapse style) :collapse))
                 (rtl (eq (computed-direction style) :rtl))
                 (ncols (max 1 (reduce #'max rows :key #'row-column-count :initial-value 1)))
                 (space-x (if collapse 0d0 (computed-border-spacing-x style)))
                 (space-y (if collapse 0d0 (computed-border-spacing-y style)))
                 (gap (if collapse 0d0 (if (> space-x 0d0) space-x (computed-column-gap style))))
                 (column-specs (table-column-specs el))
                 (column-origins (and column-specs (make-array ncols :initial-element nil)))
                 (specified (numberp (definite-length (computed-width style) avail-w)))
                 (fixed-layout (and specified
                                    (eq (computed-table-layout style) :fixed)))
                 (cols (cond
                         (fixed-layout
                          (fixed-column-widths el rows ncols cw space-x gap avail-w))
                         (specified
                          (specified-column-widths el ncols cw space-x gap))
                         (t (measure-table-columns rows ncols))))
                 (cap-el (table-caption el))
                 (cap-min (if (and cap-el (not specified))
                              (element-min-content-width cap-el)
                              0d0)))
            (unless specified
              (let ((col-i 0))
                (dolist (spec column-specs)
                  (destructuring-bind (node span group) spec
                    (declare (ignore group))
                    (let ((w (and (string-equal (dom-element-tag node) "col")
                                  (dom-element-style node)
                                  (definite-length (computed-width (dom-element-style node))
                                                   avail-w))))
                      ;; A col span covers each column, not the sum.
                      (when (numberp w)
                        (loop for i from 0 below span
                              for col = (+ col-i i)
                              when (< col ncols)
                              do (setf (aref cols col) (max (aref cols col) w)))))
                    (incf col-i span)))
              (let* ((fixed (if (> space-x 0d0)
                                (* space-x (1+ ncols))
                                (* gap (max 0 (1- ncols)))))
                     (sum (reduce #'+ cols :initial-value 0d0))
                     (outer (+ sum fixed)))
                (cond
                  ((and (> cap-min outer) (> ncols 0))
                   (let ((extra (/ (min (- cap-min outer) (max 0d0 (- cw outer))) ncols)))
                     (when (> extra 0d0)
                       (dotimes (i ncols) (incf (aref cols i) extra)))))
                  ((and (> outer cw) (> sum 0d0))
                   (let* ((room (max 0d0 (- cw fixed)))
                          (scale (/ room sum)))
                     (dotimes (i ncols)
                       (setf (aref cols i) (max 1d0 (* (aref cols i) scale)))))))
                (setf cw (min cw (max 0d0 cap-min
                                     (- (column-outer-width cols gap space-x)
                                        (if collapse
                                            (* (collapsed-shared-width rows rtl)
                                               (max 0 (1- ncols)))
                                            0d0))))
                      bw (+ cw bl br pl pr)))))
            ;; nowrap content is wider than a specified column, so the
            ;; table grows the way Chromium's automatic layout does.
            ;; table-layout:fixed keeps the given width.
            (unless fixed-layout
            (let ((grow 0d0))
              (dolist (row rows)
                (let ((col 0))
                  (dolist (cell (row-cells row))
                    (let ((st (and (dom-element-p cell) (dom-element-style cell))))
                      (when (and st (eq (computed-white-space st) :nowrap)
                                 (= (cell-colspan cell) 1)
                                 (< col ncols))
                        (let* ((need (cell-nowrap-width cell))
                               (have (aref cols col)))
                          (when (> need (+ have 0.5d0))
                            (incf grow (- need have))
                            (setf (aref cols col) need)))))
                    (incf col (cell-colspan cell)))))
              (when (> grow 0d0)
                (incf cw grow)
                (incf bw grow))))
            (let ((col-collapsed (collapsed-column-flags el ncols))
                  (removed 0d0)
                  (nvis 0))
              (dotimes (i ncols)
                (when (aref col-collapsed i)
                  (incf removed (aref cols i))
                  (setf (aref cols i) 0d0)
                  (incf nvis)))
              (when (> nvis 0)
                (let ((shrink (+ removed
                                 (if (> space-x 0d0) (* space-x nvis) 0d0))))
                  (decf cw shrink)
                  (decf bw shrink))))
            (let* ((col-collapsed (collapsed-column-flags el ncols))
                   (cap-bottom (and cap-el
                                  (dom-element-style cap-el)
                                  (eq (computed-caption-side (dom-element-style cap-el)) :bottom)))
                 (cap (when (and cap-el
                                 (not cap-bottom)
                                 (dom-element-style cap-el)
                                 (not (eq (computed-display (dom-element-style cap-el)) :none)))
                        (layout-block cap-el (+ x ml bl pl) (+ y bt pt) cw nil nil)))
                 (yy (+ y bt pt (if cap (box-h cap) 0d0) (if (> space-y 0d0) space-y 0d0)))
                 (kids nil)
                 (prev-row nil)
                 (row-heights nil)
                 (row-boxes nil)
                 (rowspans nil)
                 (covered (make-array ncols :initial-element 0)))
            (loop for row-tail on rows
                  for row = (car row-tail)
                  for next-row = (cadr row-tail)
                  do (let* ((gap-x (if collapse 0d0
                                       (if (> space-x 0d0) space-x gap)))
                    ;; RTL tables put the first column on the right.
                    (xx (if rtl
                            (+ x ml bl pl cw (- (if (> space-x 0d0) space-x 0d0)))
                            (+ x ml bl pl (if (> space-x 0d0) space-x 0d0))))
                    (col 0)
                    (rh 0d0)
                    (cells nil)
                    (prev nil))
                (dolist (cell (row-cells row))
                  (loop while (and (< col ncols) (> (aref covered col) 0))
                        do (let ((step (+ (aref cols col)
                                          (column-gap-after col col-collapsed gap-x))))
                             (if rtl (decf xx step) (incf xx step)))
                           (incf col))
                  (let* ((span (min (cell-colspan cell) (max 1 (- ncols col))))
                         (rspan (cell-rowspan cell row))
                         (slot (column-span-width cols col span gap))
                         (avail (max (if (and (< col ncols) (aref col-collapsed col))
                                         0d0 1d0)
                                     slot))
                         (cb (layout-element cell (if rtl (- xx avail) xx) yy
                                             avail nil nil)))
                    (when cb
                      (when (and (= span 1) (< col ncols) (aref col-collapsed col))
                        (setf (box-w cb) 0d0))
                      (when (and (> slot 0d0)
                                 (not (and (= span 1) (< col ncols)
                                           (aref col-collapsed col))))
                        (setf (box-w cb) slot))
                      (when (and collapse prev)
                        (if rtl
                            (incf xx (max (border-edge (box-style prev) :left)
                                          (border-edge (box-style cb) :right)))
                            (decf xx (max (border-edge (box-style prev) :right)
                                          (border-edge (box-style cb) :left)))))
                      (if rtl
                          (place-box cb (- xx (box-w cb)) yy)
                          (setf (box-x cb) xx (box-y cb) yy))
                      ;; A rowspan cell's height belongs to the whole span,
                      ;; not to this row alone.
                      (unless (> rspan 1)
                        (setf rh (max rh (box-h cb))))
                      (push cb cells)
                      (when (and column-origins (< col ncols))
                        (push cb (aref column-origins col)))
                      (when (> rspan 1)
                        (push (list cb (length row-heights) rspan) rowspans))
                      (dotimes (i span)
                        (when (< (+ col i) ncols)
                          (setf (aref covered (+ col i)) rspan)))
                      (incf col span)
                      (let ((step (+ (box-w cb)
                                     (column-gap-after (1- col) col-collapsed gap-x))))
                        (if rtl (decf xx step) (incf xx step)))
                      (setf prev cb))))
                (dotimes (i ncols)
                  (when (> (aref covered i) 0)
                    (decf (aref covered i))))
                (let ((want (and (dom-element-style row)
                                 (or (string= (dom-element-tag row) "tr")
                                     (eq (computed-display (dom-element-style row)) :table-row))
                                 (definite-length (computed-height (dom-element-style row)) nil))))
                  (when (and (numberp want) (> want rh))
                    (setf rh want)))
                ;; visibility:collapse removes the row. The gap after it goes
                ;; away only when the next row is in the same group.
                (let* ((collapsed (row-collapsed-p row))
                       (drop-gap (and next-row
                                      (eq (dom-node-parent row) (dom-node-parent next-row))
                                      (or collapsed (row-collapsed-p next-row)))))
                  (when collapsed
                    (setf rh 0d0))
                (push rh row-heights)
                (push cells row-boxes)
                (dolist (cb cells)
                  (let* ((content-h (if (box-children cb)
                                        (reduce #'max (box-children cb)
                                                :key (lambda (k)
                                                       (+ (- (box-y k) (box-y cb))
                                                          (box-h k)))
                                                :initial-value 0d0)
                                        (box-h cb)))
                         (align (and (box-style cb) (computed-vertical-align (box-style cb))))
                         (slack (max 0d0 (- rh content-h)))
                         (shift (cond
                                  ((eq align :bottom) slack)
                                  ((eq align :middle) (/ slack 2d0))
                                  (t 0d0))))
                    (setf (box-h cb) rh)
                    (when (> shift 0d0)
                      (dolist (child (box-children cb))
                        (translate-box child 0d0 shift)))))
                (when (and collapse prev-row cells)
                  (let ((share (max (border-edge (box-style (car prev-row)) :bottom)
                                    (border-edge (box-style (car cells)) :top))))
                    (dolist (cb cells) (decf (box-y cb) share))
                    (decf yy share)))
                (when collapse
                  (dolist (cb cells) (inset-collapsed-cell cb)))
                ;; Both lists are in reverse order. Keep the row-boxes list
                ;; intact for height adjustments and background layers.
                ;; RTL cells sit right-to-left, so reverse that row again
                ;; and the final nreverse paints them from left to right.
                (setf kids (append (if rtl (reverse cells) cells) kids))
                (setf prev-row cells)
                (incf yy (+ rh (cond
                                 (collapse 0d0)
                                 (drop-gap 0d0)
                                 ((> space-y 0d0) space-y)
                                 (t (computed-row-gap style))))))))
            (setf row-heights (nreverse row-heights))
            (setf row-boxes (nreverse row-boxes))
            ;; A table height taller than the rows shares the extra equally.
            (let* ((natural (+ (- yy y) bb pb))
                   (spec-h (definite-length (computed-height style) avail-h))
                   (n (length row-boxes)))
              (when (and (numberp spec-h) (> n 0) (> spec-h (+ natural 0.01d0)))
                (let ((per (/ (- spec-h natural) n)))
                  (loop for cells in row-boxes
                        for i from 0
                        do (dolist (cb cells)
                             (incf (box-y cb) (* per i))
                             (let* ((align (and (box-style cb)
                                                (computed-vertical-align (box-style cb))))
                                    (extra (cond ((eq align :bottom) per)
                                                 ((eq align :middle) (/ per 2d0))
                                                 (t 0d0))))
                               (incf (box-h cb) per)
                               (when (> extra 0d0)
                                 (dolist (child (box-children cb))
                                   (translate-box child 0d0 extra))))))
                  (incf yy (* per n))
                  (setf row-heights (mapcar (lambda (h) (+ h per)) row-heights)))))
            (let ((row-gap (cond (collapse 0d0)
                                 ((> space-y 0d0) space-y)
                                 (t (computed-row-gap style)))))
              ;; A rowspan height is a minimum for the rows it covers, gaps
              ;; included. The extra is shared across those rows.
              (dolist (sp rowspans)
                (destructuring-bind (cb index rspan) sp
                  (let* ((last (min (+ index rspan) (length row-heights)))
                         (count (max 0 (- last index)))
                         (have (+ (loop for i from index below last
                                        sum (or (nth i row-heights) 0d0))
                                  (* row-gap (max 0 (1- count)))))
                         (want (and (box-style cb)
                                    (definite-length (computed-height (box-style cb)) nil))))
                    (when (and (numberp want) (> count 0) (> want (+ have 0.01d0)))
                      (let ((per (/ (- want have) count)))
                        (loop for i from index below last
                              do (setf (nth i row-heights) (+ (nth i row-heights) per))
                                 (dolist (cell (nth i row-boxes))
                                   (incf (box-h cell) per))
                                 (loop for j from (1+ i) below (length row-boxes)
                                       do (dolist (cell (nth j row-boxes))
                                            (incf (box-y cell) per))))
                        (incf yy (* per count)))))))
              (dolist (sp rowspans)
                (destructuring-bind (cb index rspan) sp
                  (let* ((last (min (+ index rspan) (length row-heights)))
                         (count (max 0 (- last index))))
                    (setf (box-h cb)
                          (+ (loop for i from index below last
                                   sum (or (nth i row-heights) 0d0))
                             (* row-gap (max 0 (1- count)))))))))
            (when (and cap-el cap-bottom
                       (dom-element-style cap-el)
                       (not (eq (computed-display (dom-element-style cap-el)) :none)))
              (let ((placed (layout-block cap-el (+ x ml bl pl) yy cw nil nil)))
                (when placed
                  (setf cap placed)
                  (incf yy (box-h placed)))))
            (when cap (push cap kids))
            ;; A specified table height is a minimum, including for a table
            ;; with no rows. Extra height stays in the table box.
            (let ((want (definite-length (computed-height style) avail-h)))
              (when (and (numberp want) (null rows)
                         (not (some #'dom-element-p (dom-node-children el))))
                (let ((content (max 0d0 (- yy (+ y bt pt)))))
                  (when (> want content)
                    (incf yy (- want content))))))
            ;; Column backgrounds paint behind row groups, rows, and cells.
            (setf (box-x box) (+ x ml)
                  (box-y box) y
                  (box-w box) bw
                  (box-h box) (+ (- yy y bt pt) bt bb pt pb)
                  (box-children box) (nconc (when column-origins
                                              (place-column-boxes column-specs column-origins))
                                            (place-row-backgrounds rows row-boxes)
                                            (nreverse kids)))
            ;; align=center on an auto-width table. solve-width only
            ;; centers a table whose width was set in CSS.
            (when (and (not specified)
                       (eq (computed-ml style) :auto)
                       (eq (computed-mr style) :auto))
              (let ((shift (/ (max 0d0 (- avail-w (box-w box))) 2d0)))
                (incf (box-x box) shift)
                (dolist (k (box-children box))
                  (translate-box k shift 0d0))))
            box)))))))

(defun frameset-border-off-p (raw)
  "True when a frameset frameborder value turns the border off."
  (let ((s (string-downcase (string-trim '(#\space #\newline #\tab #\return) (or raw "")))))
    (or (string= s "0") (string= s "no"))))

(defun frameset-gap (el)
  "The default frameset border is 6px. border=0 or frameborder=0 removes the gap."
  (cond
    ((not (dom-element-p el)) 6d0)
    ((let ((fb (dom-attr el "frameborder")))
       (and fb (frameset-border-off-p fb)))
     0d0)
    (t
     (let ((raw (dom-attr el "border")))
       (if (or (null raw) (zerop (length (string-trim '(#\space #\newline #\tab) raw))))
           6d0
           (float (or (ignore-errors (parse-integer raw :junk-allowed t)) 0) 1d0))))))

(defun frameset-track-specs (raw)
  "cols or rows: pixels, a percentage, or a star weight."
  (let ((parts (loop for piece in (uiop:split-string (or raw "") :separator '(#\,))
                     for s = (string-trim '(#\space) piece)
                     when (plusp (length s)) collect s)))
    (if (null parts)
        '((:star 1d0))
        (mapcar (lambda (s)
                  (cond
                    ((char= (char s (1- (length s))) #\*)
                     (let ((n (if (= (length s) 1)
                                  1
                                  (ignore-errors (parse-integer s :end (1- (length s))
                                                                :junk-allowed t)))))
                       (list :star (float (or n 1) 1d0))))
                    ((char= (char s (1- (length s))) #\%)
                     (list :% (float (or (ignore-errors (parse-integer s :junk-allowed t)) 0) 1d0)))
                    (t
                     (list :px (float (or (ignore-errors (parse-integer s :junk-allowed t)) 0) 1d0)))))
                parts))))

(defun frameset-sizes (specs total gap)
  "Track lengths along one axis. Percentages use the space left after gaps.
Star tracks share what remains, and the last star absorbs the rounding."
  (let* ((n (length specs))
         (avail (max 0d0 (- (float total 1d0) (* gap (max 0 (1- n))))))
         (sizes (make-array n :initial-element 0d0))
         (used 0d0)
         (stars nil))
    (loop for spec in specs
          for i from 0
          do (cond
               ((eq (car spec) :px)
                (let ((w (max 0d0 (min (cadr spec) (- avail used)))))
                  (setf (aref sizes i) w)
                  (incf used w)))
               ((eq (car spec) :%)
                (let ((w (max 0d0 (min (* avail 0.01d0 (cadr spec)) (- avail used)))))
                  (setf (aref sizes i) w)
                  (incf used w)))
               (t (push i stars))))
    (setf stars (nreverse stars))
    (let* ((left (max 0d0 (- avail used)))
           (weight (reduce #'+ stars
                           :key (lambda (i) (cadr (nth i specs)))
                           :initial-value 0d0))
           (remain left))
      (when (and stars (> weight 0d0))
        (loop for i in stars
              for lastp = (eq i (car (last stars)))
              for part = (cadr (nth i specs))
              for size = (if lastp
                             remain
                             (float (floor (/ (* left part) weight)) 1d0))
              do (setf (aref sizes i) (max 0d0 size))
                 (decf remain (aref sizes i)))))
    (coerce sizes 'list)))

(defun frameset-panes (el)
  (remove-if-not (lambda (c)
                   (and (dom-element-p c)
                        (member (dom-element-tag c) '("frame" "frameset") :test #'string-equal)))
                 (dom-node-children el)))

(defun layout-frameset (el x y w h)
  (let* ((style (dom-element-style el))
         (box (make-element-box el :block style))
         (rows (dom-attr el "rows"))
         (cols (dom-attr el "cols"))
         (vertical (and rows (plusp (length (string-trim '(#\space) rows)))
                        (or (null cols) (zerop (length (string-trim '(#\space) cols))))))
         (specs (frameset-track-specs (if vertical rows cols)))
         (gap (frameset-gap el))
         (sizes (frameset-sizes specs (if vertical h w) gap))
         (kids nil)
         (pos 0d0))
    (setf (box-x box) (float x 1d0)
          (box-y box) (float y 1d0)
          (box-w box) (float w 1d0)
          (box-h box) (float h 1d0))
    (loop for child in (frameset-panes el)
          for size in sizes
          do (let ((cx (if vertical x (+ x pos)))
                   (cy (if vertical (+ y pos) y))
                   (cw (if vertical w size))
                   (ch (if vertical size h)))
               (push (if (string-equal (dom-element-tag child) "frameset")
                         (layout-frameset child cx cy cw ch)
                         (let ((fb (make-element-box child :block (dom-element-style child))))
                           (setf (box-x fb) (float cx 1d0)
                                 (box-y fb) (float cy 1d0)
                                 (box-w fb) (float cw 1d0)
                                 (box-h fb) (float ch 1d0))
                           fb))
                     kids)
               (incf pos (+ size gap))))
    (setf (box-children box) (nreverse kids))
    box))

(defun document-frameset (html-element)
  (unless (find-element html-element "body")
    (find-if (lambda (c)
               (and (dom-element-p c) (string-equal (dom-element-tag c) "frameset")))
             (dom-node-children html-element))))

(defun layout-document (html-element)
  (clrhash *layout-boxes*)
  (let ((frameset (document-frameset html-element)))
    (if frameset
        (layout-frameset frameset 0d0 0d0 *viewport-width* *viewport-height*)
        (let ((root (layout-element html-element 0d0 0d0 *viewport-width* *viewport-height* nil)))
          (when (and root (> (box-collapsed-top root) 0d0))
            (translate-box root 0d0 (box-collapsed-top root))
            (restore-viewport-absolute root (box-collapsed-top root)))
          root))))

(defun box-width (box) (box-w box))
(defun box-height (box) (box-h box))

(defun translate-box (box dx dy)
  (incf (box-x box) dx)
  (incf (box-y box) dy)
  (dolist (c (box-children box))
    (translate-box c dx dy)))

(defun place-box (box x y)
  (translate-box box (- x (box-x box)) (- y (box-y box))))

(defun find-box (box id)
  (when box
    (if (and (box-id box) (string= (box-id box) id))
        box
        (some (lambda (c) (find-box c id)) (box-children box)))))

(defun image-map-for (image)
  "Resolve a local usemap reference to the first map with that name."
  (let ((ref (dom-attr image "usemap")))
    (when (and (> (length ref) 1) (char= (char ref 0) #\#))
      (let ((name (subseq ref 1))
            (root (loop for node = image then (dom-node-parent node)
                        unless (dom-node-parent node) return node)))
        (map-elements root
                      (lambda (el)
                        (when (and (string= (dom-element-tag el) "map")
                                   (equal (dom-attr el "name") name))
                          (return-from image-map-for el))))))))

(defun area-coordinates (area)
  (let ((raw (or (dom-attr area "coords") "")))
    (loop for token in (split-ws (substitute-if #\space (lambda (c) (find c ",;")) raw))
          for value = (and (every (lambda (c) (find c "0123456789.+-eE")) token)
                           (ignore-errors (float (read-from-string token) 1d0)))
          unless value return nil
          collect value)))

(defun area-polygon-contains-p (coords x y)
  "Count crossings of the ray to the right, including points on an edge."
  (when (sixth coords)
    (loop with inside = nil
          for (x1 y1 x2 y2) on coords by #'cddr
          while y1
          do (unless y2 (setf x2 (first coords) y2 (second coords)))
             (let ((cross (- (* (- x2 x1) (- y y1)) (* (- y2 y1) (- x x1)))))
               (cond ((and (zerop cross)
                           (<= (min x1 x2) x (max x1 x2))
                           (<= (min y1 y2) y (max y1 y2)))
                      (return t))
                     ((or (and (<= y1 y) (< y y2) (plusp cross))
                          (and (<= y2 y) (< y y1) (minusp cross)))
                      (setf inside (not inside)))))
          finally (return inside))))

(defun area-contains-p (area x y)
  (let ((shape (dom-attr area "shape")))
    (when (string-equal shape "default") (return-from area-contains-p t))
    (let ((coords (area-coordinates area)))
      (cond
        ((member shape '("circle" "circ") :test #'string-equal)
         (let ((radius (third coords)))
           (and radius (plusp radius)
                (<= (+ (expt (- x (first coords)) 2) (expt (- y (second coords)) 2))
                    (* radius radius)))))
        ((member shape '("poly" "polygon") :test #'string-equal)
         (area-polygon-contains-p coords x y))
        ;; Missing and unrecognized shapes are rectangles.
        ((fourth coords)
         (destructuring-bind (x1 y1 x2 y2 &rest extra) coords
           (declare (ignore extra))
           (and (<= (min x1 x2) x (max x1 x2))
                (<= (min y1 y2) y (max y1 y2)))))))))

(defun image-map-hit (box x y)
  (let ((map (image-map-for (box-element box))))
    (when map
      (multiple-value-bind (left top width height) (image-content-rect box)
        (let ((dx (- x left)) (dy (- y top)))
          (when (and (<= 0 dx) (< dx width) (<= 0 dy) (< dy height))
            ;; Areas have no layout boxes. The first match, even one without
            ;; an href, owns the hit and masks all later areas.
            (map-elements map
                          (lambda (el)
                            (when (and (string= (dom-element-tag el) "area")
                                       (area-contains-p el dx dy))
                              (return-from image-map-hit
                                (make-element-box el :area (dom-element-style el))))))))))))

(defun %hit-test (box x y)
  "Deepest box containing the point. Children are tested even when a parent
box is empty, so absolute boxes outside the flow can still be hit."
  (when box
    (or (some (lambda (c) (%hit-test c x y)) (reverse (box-children box)))
        (when (and (<= (box-x box) x (+ (box-x box) (box-w box)))
                   (<= (box-y box) y (+ (box-y box) (box-h box)))
                   (> (box-w box) 0d0)
                   (> (box-h box) 0d0))
          (or (and (string= (box-tag box) "img") (image-map-hit box x y))
              box)))))

(defun link-href (box)
  "The href of a hit area or the nearest enclosing anchor, or NIL."
  (loop for el = (and box (box-element box)) then (and el (dom-node-parent el))
        while (dom-element-p el)
        when (string= (dom-element-tag el) "area") return (dom-attr el "href")
        when (and (string-equal (dom-element-tag el) "a")
                  (dom-attr el "href"))
          return (dom-attr el "href")))

(defun hit-test (box x y &optional (scroll-y 0d0))
  "Box under viewport point X,Y. SCROLL-Y is how far the document has moved up."
  (%hit-test box (float x 1d0) (+ (float y 1d0) (float scroll-y 1d0))))

(defun describe-box (box &optional (indent 0))
  (when box
    (format t "~&~vT~A ~A ~A ~,1Fx~,1F ~,1Fx~,1F~@[ \"~A\"~]~%"
            indent (box-kind box) (or (box-tag box) "") (or (box-id box) "")
            (box-x box) (box-y box) (box-w box) (box-h box)
            (and (box-text box) (subseq (box-text box) 0 (min 24 (length (box-text box))))))
    (dolist (c (box-children box))
      (describe-box c (+ indent 2)))))
