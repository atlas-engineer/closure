;;; One CSS 2.1 case per section. run.lisp copies each case into tests/wpt.lisp
;;; after the previous one passes. The checks match the box geometry in
;;; WebKit's CSS 2.1 layout tests and Servo's web-platform-tests import.

;;; CASE test-absolute-padding-edge
;;; MESSAGE Place absolute boxes on the padding edge of the containing block.
;;; HINT CSS 2.1 section 10.1.4: the containing block of an absolutely positioned element is the padding edge of the positioned ancestor. layout-absolute currently uses the border box (box-x, box-y, box-w, box-h). After the fixed-position reset, inset the origin by the ancestor's border widths and shrink the containing-block width and height by those borders. A fixed box stays on the viewport, which has no border. Use border4 on the containing box's style.
(defun test-absolute-padding-edge ()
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
           (and a (~ (closure.engine:box-y a) 10d0)))))

;;; CASE test-absolute-right-offset
;;; MESSAGE Inset an absolute box from the right padding edge.
;;; HINT When left is auto and right is a length, the used x is cbx + cbw - right - border-box-width. The current subtraction adds right instead of subtracting it. cbw must be the padding-box width, not the border-box width.
(defun test-absolute-right-offset ()
  ;; CSS 2.1 section 10.3.7. WebKit's CSS2.1 absolute-right tests: right:10px
  ;; insets the margin edge from the right padding edge.
  (let ((a (closure.engine:find-box
            (lay "<div style='position:relative;width:200px;height:40px'><div id='a' style='position:absolute;right:10px;top:0;width:20px;height:10px'></div></div>")
            "a")))
    (check "right-offset box exists" a)
    (check "right:10px leaves the box 10px inside the right edge"
           (and a (~ (closure.engine:box-x a) 170d0)
                (~ (closure.engine:box-width a) 20d0)))))

;;; CASE test-absolute-percentage-padding-box
;;; MESSAGE Resolve absolute percentages against the padding box.
;;; HINT Percentage left and width refer to the padding-box width of the containing block (content width plus padding, excluding border). The left offset is then added to the padding edge, which already sits inside the border.
(defun test-absolute-percentage-padding-box ()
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
           (and a (~ (closure.engine:box-width a) 120d0)))))

;;; CASE test-absolute-top-bottom-stretch
;;; MESSAGE Stretch an absolute box between top and bottom.
;;; HINT CSS 2.1 section 10.6.4: if top and bottom are both specified and height is auto, the used border-box height is the padding-box height minus top minus bottom, then minus the element's own margins. Also set y to the padding edge plus top. An empty box must not stay at height 0.
(defun test-absolute-top-bottom-stretch ()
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
           (and a (~ (closure.engine:box-height a) 40d0)))))

;;; CASE test-inline-block-shrink-to-fit
;;; MESSAGE Shrink an auto-width inline-block to its contents.
;;; HINT CSS 2.1 section 10.3.9 shrink-to-fit. layout-block's shrink branch measures line boxes that were laid out at the full available width, so an inline-block stays as wide as its container. Measure the widest text, the way legend-fit-width walks text boxes, and set the border box to that width plus the inline-block's own padding and border. Do not change blocks whose width is a length.
(defun test-inline-block-shrink-to-fit ()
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
           (and a (< (closure.engine:box-width a) 120d0)))))
