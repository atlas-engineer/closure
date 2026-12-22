(defpackage :closure.engine.tests
  (:use :cl)
  (:export #:run-tests))

(in-package :closure.engine.tests)

(defun fixture-url (name)
  (format nil "file://~A"
          (namestring (asdf:system-relative-pathname :closure/engine
                                                     (concatenate 'string "screenshots/" name)))))

(defun ~ (a b &optional (eps 1.5d0))
  (<= (abs (- (float a 1d0) (float b 1d0))) eps))

(defun check (label ok)
  (format t "~&  ~A ~A~%" (if ok "ok" "FAIL") label)
  (unless ok
    (error "Engine test failed: ~A" label))
  ok)

(defun test-selectors-and-cascade ()
  (let* ((html "<style>
                  p { color: black; }
                  #a { color: red; margin-left: 10px; }
                  .n:nth-child(2n+1) { color: blue; }
                </style>
                <div id='a' class='n'>One</div>
                <div class='n'>Two</div>")
         (root (closure.engine:layout-html html :width 400 :height 200 :stylesheet "body{margin:0}")))
    (let ((a (closure.engine:find-box root "a")))
      (check "id box exists" a)
      (check "id specificity beats element color"
             (equalp '(1d0 0d0 0d0 1d0) (closure.engine:style-value a :color)))
      (check "margin from #a" (~ (closure.engine:box-x a) 10d0)))))

(defun test-flex ()
  (let* ((html "<div id='row' style='display:flex;width:300px;height:20px;justify-content:space-between'>
                  <div id='a' style='width:50px;height:20px;background:#c00'></div>
                  <div id='b' style='width:50px;height:20px;background:#0c0'></div>
                </div>")
         (root (closure.engine:layout-html html :width 400 :height 200 :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (check "flex row" (and row a b))
    (check "flex start" (~ (closure.engine:box-x a) (closure.engine:box-x row)))
    (check "flex end" (~ (closure.engine:box-x b)
                         (+ (closure.engine:box-x row) 250d0)))
    (check "flex width" (~ (closure.engine:box-width a) 50d0))))

(defun test-flex-wrap ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;width:100px;gap:10px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                  <div id='c' style='width:40px;height:10px'></div>
                  <div id='d' style='width:40px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d")))
    (format t "~&  flex wrap: a ~A b ~A c ~A d ~A row-h ~A~%"
            (and a (list (closure.engine:box-x a) (closure.engine:box-y a)))
            (and b (list (closure.engine:box-x b) (closure.engine:box-y b)))
            (and c (list (closure.engine:box-x c) (closure.engine:box-y c)))
            (and d (list (closure.engine:box-x d) (closure.engine:box-y d)))
            (and row (closure.engine:box-height row)))
    (check "wrapped flex boxes" (and row a b c d))
    (check "first item stays on the first line"
           (and row a (~ (closure.engine:box-x a) (closure.engine:box-x row))
                (~ (closure.engine:box-y a) (closure.engine:box-y row))))
    (check "second item wraps to the next line"
           (and a b (~ (closure.engine:box-x b) (closure.engine:box-x a))
                (~ (closure.engine:box-y b) (+ (closure.engine:box-y a) 20d0))))
    (check "later items share a line"
           (and c d (~ (closure.engine:box-y c) (closure.engine:box-y d))
                (~ (closure.engine:box-x d) (+ (closure.engine:box-x c) 50d0))))
    (check "wrapped row grows to fit the lines"
           (and row (~ (closure.engine:box-height row) 50d0)))))

(defun test-flex-wrap-reverse ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap-reverse;width:100px;height:40px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                </div>
                <div id='auto' style='display:flex;flex-wrap:wrap-reverse;width:100px'>
                  <div id='c' style='width:60px;height:10px'></div>
                  <div id='d' style='width:60px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (auto (closure.engine:find-box root "auto"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d")))
    (format t "~&  wrap-reverse: a ~A b ~A c ~A d ~A~%"
            (and a (closure.engine:box-y a))
            (and b (closure.engine:box-y b))
            (and c (closure.engine:box-y c))
            (and d (closure.engine:box-y d)))
    (check "wrap-reverse boxes" (and row a b auto c d))
    (check "first line sits at the bottom of the row"
           (and row a (~ (closure.engine:box-y a)
                         (+ (closure.engine:box-y row) 30d0))))
    (check "next line sits above the first"
           (and a b (~ (closure.engine:box-y b)
                       (- (closure.engine:box-y a) 10d0))))
    (check "auto-height first line stays at the cross end"
           (and auto c (~ (closure.engine:box-height auto) 20d0)
                (~ (closure.engine:box-y c)
                   (+ (closure.engine:box-y auto) 10d0))))
    (check "auto-height next line stays above it"
           (and c d (~ (closure.engine:box-y d) (closure.engine:box-y auto))))))

(defun test-flex-align-content ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;align-content:center;width:100px;height:40px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (format t "~&  align-content: a ~A b ~A row ~A~%"
            (and a (closure.engine:box-y a))
            (and b (closure.engine:box-y b))
            (and row (closure.engine:box-height row)))
    (check "centered flex lines" (and row a b))
    (check "the row keeps its height"
           (and row (~ (closure.engine:box-height row) 40d0)))
    (check "lines are centered in the extra space"
           (and row a b
                (~ (closure.engine:box-y a) (+ (closure.engine:box-y row) 10d0))
                (~ (closure.engine:box-y b) (+ (closure.engine:box-y a) 10d0))))
    (check "centered lines stay at the content edge"
           (and row a (~ (closure.engine:box-x a) (closure.engine:box-x row))))))

(defun test-flex-align-content-end ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;align-content:flex-end;width:100px;height:40px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (format t "~&  align-content end: a ~A b ~A row ~A~%"
            (and a (closure.engine:box-y a))
            (and b (closure.engine:box-y b))
            (and row (closure.engine:box-height row)))
    (check "end-aligned flex lines" (and row a b))
    (check "the end-aligned row keeps its height"
           (and row (~ (closure.engine:box-height row) 40d0)))
    (check "the last line sits on the cross end"
           (and row b (~ (closure.engine:box-y b)
                         (+ (closure.engine:box-y row) 30d0))))
    (check "the first line sits just above it"
           (and a b (~ (closure.engine:box-y a)
                       (- (closure.engine:box-y b) 10d0))))
    (check "end-aligned lines stay at the content edge"
           (and row a (~ (closure.engine:box-x a) (closure.engine:box-x row))))))

(defun test-flex-align-content-between ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;align-content:space-between;width:100px;height:50px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                  <div id='c' style='width:60px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c")))
    (format t "~&  align-content between: a ~A b ~A c ~A~%"
            (and a (closure.engine:box-y a))
            (and b (closure.engine:box-y b))
            (and c (closure.engine:box-y c)))
    (check "spaced flex lines" (and row a b c))
    (check "the first line stays at the start"
           (and row a (~ (closure.engine:box-y a) (closure.engine:box-y row))))
    (check "the spaced last line sits on the cross end"
           (and row c (~ (closure.engine:box-y c)
                         (+ (closure.engine:box-y row) 40d0))))
    (check "the extra space is split between the lines"
           (and a b c
                (~ (closure.engine:box-y b) (+ (closure.engine:box-y a) 20d0))
                (~ (closure.engine:box-y c) (+ (closure.engine:box-y b) 20d0))))))

(defun test-flex-align-content-around ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;align-content:space-around;width:100px;height:40px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (format t "~&  align-content around: a ~A b ~A~%"
            (and a (closure.engine:box-y a))
            (and b (closure.engine:box-y b)))
    (check "space-around flex lines" (and row a b))
    (check "each line has space above it"
           (and row a (~ (closure.engine:box-y a)
                         (+ (closure.engine:box-y row) 5d0))))
    (check "the gap between lines is twice the edge gap"
           (and a b
                (~ (- (closure.engine:box-y b)
                      (+ (closure.engine:box-y a) (closure.engine:box-height a)))
                   10d0)
                (~ (- (+ (closure.engine:box-y row) (closure.engine:box-height row))
                      (+ (closure.engine:box-y b) (closure.engine:box-height b)))
                   5d0)))))

(defun test-flex-align-content-evenly ()
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;align-content:space-evenly;width:100px;height:50px'>
                  <div id='a' style='width:60px;height:10px'></div>
                  <div id='b' style='width:60px;height:10px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (gap (and row a b
                   (- (closure.engine:box-y a) (closure.engine:box-y row)))))
    (format t "~&  align-content evenly: a ~A b ~A gap ~A~%"
            (and a (closure.engine:box-y a))
            (and b (closure.engine:box-y b))
            gap)
    (check "space-evenly flex lines" (and row a b gap))
    (check "the leading gap matches the gap between lines"
           (and a b gap
                (~ (- (closure.engine:box-y b)
                      (+ (closure.engine:box-y a) (closure.engine:box-height a)))
                   gap)))
    (check "the trailing gap matches the others"
           (and row b gap
                (~ (- (+ (closure.engine:box-y row) (closure.engine:box-height row))
                      (+ (closure.engine:box-y b) (closure.engine:box-height b)))
                   gap)))))

(defun test-grid-and-calc ()
  (let* ((html "<style>:root { --g: 10px; }</style>
                <div id='g' style='display:grid;width:200px;grid-template-columns:100px 100px'>
                  <div id='c1' style='height:12px;background:#111'></div>
                  <div id='c2' style='height:12px;background:#222'></div>
                  <div id='c3' style='height:12px;background:#333'></div>
                </div>
                <div id='calc' style='width:calc(100% - 40px);height:8px;margin-left:var(--g);background:#00c'></div>
                <div id='half' style='width:calc((160px / 2) - (20px / 2));height:8px'></div>")
         (root (closure.engine:layout-html html :width 200 :height 200 :stylesheet "body{margin:0}"))
         (g (closure.engine:find-box root "g"))
         (c1 (closure.engine:find-box root "c1"))
         (c2 (closure.engine:find-box root "c2"))
         (c3 (closure.engine:find-box root "c3"))
         (calc (closure.engine:find-box root "calc"))
         (half (closure.engine:find-box root "half")))
    (check "grid boxes" (and g c1 c2 c3 calc half))
    (check "grid col 1" (~ (closure.engine:box-x c1) (closure.engine:box-x g)))
    (check "grid col 2" (~ (closure.engine:box-x c2) (+ (closure.engine:box-x g) 100d0)))
    (check "grid row 2" (> (closure.engine:box-y c3) (closure.engine:box-y c1)))
    (check "calc width" (~ (closure.engine:box-width calc) 160d0))
    (check "calc division" (~ (closure.engine:box-width half) 70d0))
    (check "var margin" (~ (closure.engine:box-x calc) 10d0))))

(defun test-absolute-and-media ()
  (let* ((html "<style>
                  @media (min-width: 500px) { #abs { left: 20px; } }
                  @media (max-width: 100px) { #abs { left: 1px; } }
                </style>
                <div id='rel' style='position:relative;width:200px;height:80px'>
                  <div id='abs' style='position:absolute;top:10px;width:6px;height:6px;background:#f00'></div>
                </div>")
         (root (closure.engine:layout-html html :width 800 :height 200 :stylesheet "body{margin:0}"))
         (rel (closure.engine:find-box root "rel"))
         (abs (closure.engine:find-box root "abs")))
    (check "abs exists" (and rel abs))
    (check "media min-width overrides left"
           (~ (closure.engine:box-x abs) (+ (closure.engine:box-x rel) 20d0)))
    (check "abs top" (~ (closure.engine:box-y abs) (+ (closure.engine:box-y rel) 10d0)))))

(defun test-paint-and-speed ()
  (let* ((page "<header style='display:flex;justify-content:space-between;background:#123;color:#fff;padding:12px'>
                  <strong>Closure</strong><span>engine</span>
                </header>
                <main style='display:grid;grid-template-columns:1fr 1fr 1fr;gap:12px;padding:12px'>
                  <article style='background:#eef;padding:8px'><h2>One</h2><p>Modern layout.</p></article>
                  <article style='background:#efe;padding:8px'><h2>Two</h2><p>Flex and grid.</p></article>
                  <article style='background:#fee;padding:8px'><h2>Three</h2><p>Painted with Cairo.</p></article>
                </main>")
         (png "/tmp/closure-engine-demo.png")
         (root (closure.engine:render-html page :width 900 :height 500 :output png
                                           :stylesheet "body{margin:0;font-family:sans-serif}")))
    (check "demo root" root)
    (check "png written" (probe-file png))
    (let ((ink (closure.engine::count-ink png)))
      (format t "~&  ink pixels: ~D~%" ink)
      (check "png has painted pixels" (> ink 100)))
    (let* ((n 1500)
           (html (with-output-to-string (s)
                   (write-string "<div style='display:flex;flex-wrap:wrap;width:800px'>" s)
                   (dotimes (i n)
                     (format s "<div style='width:40px;height:18px;margin:2px;background:#~X~X~X'></div>"
                             (mod i 10) (mod i 8) (mod i 6)))
                   (write-string "</div>" s)))
           (t0 (get-internal-real-time))
           (laid (closure.engine:layout-html html :width 800 :height 600 :stylesheet "body{margin:0}"))
           (dt (/ (- (get-internal-real-time) t0) internal-time-units-per-second)))
      (format t "~&  layout ~D flex items in ~,3Fs~%" n dt)
      (check "perf layout finished" laid)
      (check "perf under 8s" (< dt 8d0)))))

(defun test-javascript ()
  (let* ((html "<h1 id='title'>Old</h1>
                <p id='out'></p>
                <script>
                  var n = 2 + 3 * 4;
                  function shout(x) { return x + '!'; }
                  var el = document.getElementById('title');
                  el.textContent = shout('JS');
                  document.getElementById('out').innerHTML = '<div id=\"b\">n=' + n + '</div>';
                  console.log('ran');
                </script>")
         (root (closure.engine:layout-html html :width 400 :height 200 :stylesheet "body{margin:0}"))
         (title (closure.engine:find-box root "title"))
         (b (closure.engine:find-box root "b")))
    (check "js title box" title)
    (check "js rewrote text" (and title (search "JS" (closure.engine::dom-text-content (closure.engine::box-element title)))))
    (check "js innerHTML element" b)
    (check "js innerHTML text"
           (and b (search "n=14" (closure.engine::dom-text-content (closure.engine::box-element b)))))))

(defun write-solid-png (path w h r g b)
  (closure.engine::ensure-cairo)
  (let* ((surface (closure.engine::cairo-image-surface-create 0 w h))
         (cr (closure.engine::cairo-create surface)))
    (unwind-protect
         (progn
           (closure.engine::cairo-set-source-rgba cr r g b 1d0)
           (closure.engine::cairo-paint cr)
           (closure.engine::cairo-surface-flush surface)
           (closure.engine::cairo-surface-write-to-png surface (namestring path)))
      (closure.engine::cairo-destroy cr)
      (closure.engine::cairo-surface-destroy surface))))

(defun test-png-image ()
  (let* ((swatch "/tmp/closure-engine-swatch.png")
         (out "/tmp/closure-engine-img.png"))
    (write-solid-png swatch 8 8 0.8d0 0.1d0 0.1d0)
    (let* ((html (format nil "<img id='pic' src='~A'>" swatch))
           (root (closure.engine:layout-html html :width 200 :height 100
                                            :stylesheet "body{margin:0}"))
           (pic (closure.engine:find-box root "pic")))
      (check "img box" pic)
      (check "intrinsic width" (and pic (~ (closure.engine:box-width pic) 8d0)))
      (check "intrinsic height" (and pic (~ (closure.engine:box-height pic) 8d0))))
    (let* ((html (format nil "<img id='attr' src='file://~A' width='30' height='12'>" swatch))
           (root (closure.engine:layout-html html :width 200 :height 100
                                            :stylesheet "body{margin:0}"))
           (attr (closure.engine:find-box root "attr")))
      (check "attr img" attr)
      (check "html width" (and attr (~ (closure.engine:box-width attr) 30d0)))
      (check "html height" (and attr (~ (closure.engine:box-height attr) 12d0))))
    (let* ((html (format nil "<img id='css' src='~A' style='width:40px;height:10px'>" swatch))
           (root (closure.engine:render-html html :width 200 :height 80 :output out
                                            :stylesheet "body{margin:0}"))
           (css (closure.engine:find-box root "css")))
      (check "css img" css)
      (check "css width" (and css (~ (closure.engine:box-width css) 40d0)))
      (check "css height" (and css (~ (closure.engine:box-height css) 10d0)))
      (let ((ink (closure.engine::count-ink out)))
        (format t "~&  img ink pixels: ~D~%" ink)
        (check "img painted" (> ink 20))))))

(defun write-solid-gif (path w h r g b)
  (let* ((table (skippy:make-color-table))
         (index (skippy:add-color (skippy:rgb-color r g b) table))
         (stream (skippy:make-data-stream :color-table table :width w :height h))
         (image (skippy:make-image :width w :height h :data-stream stream
                                   :image-data (skippy:make-image-data w h :initial-element index))))
    (skippy:add-image image stream)
    (skippy:output-data-stream stream path)))

(defun write-solid-jpeg (path w h r g b)
  "Mint a baseline JPEG with pnmtojpeg. The renderer decodes it in Lisp."
  (let* ((header (format nil "P6~%~D ~D~%255~%" w h))
         (ppm (make-array (+ (length header) (* w h 3)) :element-type '(unsigned-byte 8))))
    (loop for ch across header
          for i from 0
          do (setf (aref ppm i) (char-code ch)))
    (loop for i from 0 below (* w h)
          do (setf (aref ppm (+ (length header) (* i 3))) r
                   (aref ppm (+ (length header) (* i 3) 1)) g
                   (aref ppm (+ (length header) (* i 3) 2)) b))
    (uiop:with-temporary-file (:pathname ppm-path)
      (with-open-file (out ppm-path :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
        (write-sequence ppm out))
      (uiop:run-program (list "pnmtojpeg" (namestring ppm-path))
                        :output path
                        :if-output-exists :supersede))))

(defun png-rgb (path x y)
  (closure.engine::ensure-cairo)
  (let ((surface (closure.engine::cairo-image-surface-create-from-png (namestring path))))
    (unwind-protect
         (let* ((stride (closure.engine::cairo-image-surface-get-stride surface))
                (data (closure.engine::cairo-image-surface-get-data surface))
                (px (cffi:mem-ref data :uint32 (+ (* y stride) (* x 4)))))
           (values (ldb (byte 8 16) px)
                   (ldb (byte 8 8) px)
                   (ldb (byte 8 0) px)))
      (closure.engine::cairo-surface-destroy surface))))

(defun test-gif-and-jpeg ()
  (let ((gif "/tmp/closure-engine-green.gif")
        (jpg "/tmp/closure-engine-red.jpg")
        (gif-png "/tmp/closure-engine-gif.png"))
    (write-solid-gif gif 4 6 10 200 20)
    (write-solid-jpeg jpg 16 16 220 15 15)
    (let* ((html (format nil "<img id='g' src='~A'>" gif))
           (root (closure.engine:layout-html html :width 80 :height 40 :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "g")))
      (check "gif box" box)
      (check "gif width" (and box (~ (closure.engine:box-width box) 4d0)))
      (check "gif height" (and box (~ (closure.engine:box-height box) 6d0))))
    (let* ((html (format nil "<img id='j' src='~A'>" jpg))
           (root (closure.engine:layout-html html :width 80 :height 40 :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "j")))
      (check "jpeg box" box)
      (check "jpeg width" (and box (~ (closure.engine:box-width box) 16d0)))
      (check "jpeg height" (and box (~ (closure.engine:box-height box) 16d0))))
    (let* ((html (format nil "<img id='g' src='~A'><img id='j' src='~A'>" gif jpg))
           (root (closure.engine:render-html html :width 80 :height 40 :output gif-png
                                            :stylesheet "body{margin:0}"))
           (g (closure.engine:find-box root "g"))
           (j (closure.engine:find-box root "j")))
      (check "gif+jpeg laid out" (and g j))
      (multiple-value-bind (r g b)
          (png-rgb gif-png (round (closure.engine:box-x g)) (round (closure.engine:box-y g)))
        (format t "~&  gif pixel: ~D ~D ~D~%" r g b)
        (check "gif painted green" (and (> g 150) (< r 80) (< b 80))))
      (multiple-value-bind (r g b)
          (png-rgb gif-png
                   (+ (round (closure.engine:box-x j)) 4)
                   (+ (round (closure.engine:box-y j)) 4))
        (format t "~&  jpeg pixel: ~D ~D ~D~%" r g b)
        (check "jpeg painted red" (and (> r 150) (< g 80) (< b 80)))))))

(defun test-relative-and-http-image ()
  (let* ((dir "/tmp/closure-rel/")
         (png (concatenate 'string dir "dot.png")))
    (ensure-directories-exist dir)
    (write-solid-png png 5 7 0.1d0 0.2d0 0.9d0)
    (let* ((html "<img id='r' src='dot.png'>")
           (root (closure.engine:layout-html html :width 80 :height 40
                                            :stylesheet "body{margin:0}"
                                            :base "file:///tmp/closure-rel/index.html"))
           (box (closure.engine:find-box root "r")))
      (check "relative img" box)
      (check "relative width" (and box (~ (closure.engine:box-width box) 5d0)))
      (check "relative height" (and box (~ (closure.engine:box-height box) 7d0))))
    (let* ((html "<base href='file:///tmp/closure-rel/'><img id='b' src='dot.png'>")
           (root (closure.engine:layout-html html :width 80 :height 40
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "b")))
      (check "base href img" box)
      (check "base href width" (and box (~ (closure.engine:box-width box) 5d0))))
    (let* ((port 18765)
           (proc (uiop:launch-program
                  (list "python3" "-m" "http.server" (princ-to-string port) "--bind" "127.0.0.1")
                  :directory dir
                  :output #p"/tmp/closure-http.log"
                  :error-output :output)))
      (unwind-protect
           (progn
             (loop repeat 50
                   until (ignore-errors
                          (drakma:http-request (format nil "http://127.0.0.1:~D/dot.png" port)
                                               :force-binary t)
                          t)
                   do (sleep 0.05))
             (let* ((html "<img id='h' src='dot.png'>")
                    (root (closure.engine:render-html
                           html :width 80 :height 40 :stylesheet "body{margin:0}"
                           :base (format nil "http://127.0.0.1:~D/index.html" port)
                           :output "/tmp/closure-http-img.png"))
                    (box (closure.engine:find-box root "h")))
               (check "http img" box)
               (check "http width" (and box (~ (closure.engine:box-width box) 5d0)))
               (check "http height" (and box (~ (closure.engine:box-height box) 7d0)))
               (multiple-value-bind (r g b)
                   (png-rgb "/tmp/closure-http-img.png"
                            (round (+ (closure.engine:box-x box)
                                      (/ (closure.engine:box-width box) 2d0)))
                            (round (+ (closure.engine:box-y box)
                                      (/ (closure.engine:box-height box) 2d0))))
                 (format t "~&  http pixel: ~D ~D ~D~%" r g b)
                 (check "http painted blue" (and (> b 180) (< r 80) (< g 120))))))
        (uiop:terminate-process proc)
        (uiop:wait-process proc)))))

(defun write-split-png (path w h r1 g1 b1 r2 g2 b2)
  "Left half is the first color, right half the second. Channels are 0..1."
  (closure.engine::ensure-cairo)
  (let* ((surface (closure.engine::cairo-image-surface-create 0 w h))
         (cr (closure.engine::cairo-create surface))
         (mid (floor w 2)))
    (unwind-protect
         (progn
           (closure.engine::cairo-set-source-rgba cr r1 g1 b1 1d0)
           (closure.engine::cairo-rectangle cr 0d0 0d0 (float mid 1d0) (float h 1d0))
           (closure.engine::cairo-fill cr)
           (closure.engine::cairo-set-source-rgba cr r2 g2 b2 1d0)
           (closure.engine::cairo-rectangle cr (float mid 1d0) 0d0 (float (- w mid) 1d0) (float h 1d0))
           (closure.engine::cairo-fill cr)
           (closure.engine::cairo-surface-flush surface)
           (closure.engine::cairo-surface-write-to-png surface (namestring path)))
      (closure.engine::cairo-destroy cr)
      (closure.engine::cairo-surface-destroy surface))))

(defun test-background-no-repeat ()
  (let ((blue "/tmp/closure-engine-bg-once.png")
        (out "/tmp/closure-engine-bg-once-out.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='tile' style='width:20px;height:12px;background-image:url(\"~A\")'></div>
                            <div id='once' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat'></div>"
                         blue blue))
           (root (closure.engine:render-html html :width 40 :height 40 :output out
                                            :stylesheet "body{margin:0}"))
           (tile (closure.engine:find-box root "tile"))
           (once (closure.engine:find-box root "once")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "repeat boxes" (and tile once))
        (multiple-value-bind (r g b) (at tile 8 8)
          (format t "~&  tiled corner: ~D ~D ~D~%" r g b)
          (check "the default repeats the image" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at once 1 1)
          (format t "~&  once origin: ~D ~D ~D~%" r g b)
          (check "no-repeat still paints the image" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at once 8 8)
          (format t "~&  once corner: ~D ~D ~D~%" r g b)
          (check "no-repeat does not tile" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-background-position-right ()
  (let ((blue "/tmp/closure-engine-bg-right.png")
        (out "/tmp/closure-engine-bg-right-out.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='left' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat'></div>
                            <div id='right' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat;background-position:right'></div>"
                         blue blue))
           (root (closure.engine:render-html html :width 40 :height 40 :output out
                                            :stylesheet "body{margin:0}"))
           (left (closure.engine:find-box root "left"))
           (right (closure.engine:find-box root "right")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "position boxes" (and left right))
        (multiple-value-bind (r g b) (at left 1 1)
          (format t "~&  left origin: ~D ~D ~D~%" r g b)
          (check "the default sits on the left" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at right 1 1)
          (format t "~&  right origin: ~D ~D ~D~%" r g b)
          (check "right leaves the left edge empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at right 17 1)
          (format t "~&  right edge: ~D ~D ~D~%" r g b)
          (check "right places the image on the right" (and (> b 180) (< r 80))))))))

(defun test-background-position-center ()
  (let ((blue "/tmp/closure-engine-bg-center.png")
        (out "/tmp/closure-engine-bg-center-out.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='mid' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat;background-position:center'></div>"
                         blue))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "mid")))
      (labels ((at (dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "center box" box)
        (multiple-value-bind (r g b) (at 1 1)
          (format t "~&  center left: ~D ~D ~D~%" r g b)
          (check "center leaves the left edge empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 9 1)
          (format t "~&  center image: ~D ~D ~D~%" r g b)
          (check "center places the image in the middle" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at 17 1)
          (format t "~&  center right: ~D ~D ~D~%" r g b)
          (check "center leaves the right edge empty" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-background-position-bottom ()
  (let ((blue "/tmp/closure-engine-bg-bottom.png")
        (out "/tmp/closure-engine-bg-bottom-out.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='top' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat'></div>
                            <div id='low' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat;background-position:bottom'></div>"
                         blue blue))
           (root (closure.engine:render-html html :width 40 :height 40 :output out
                                            :stylesheet "body{margin:0}"))
           (top (closure.engine:find-box root "top"))
           (low (closure.engine:find-box root "low")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "bottom boxes" (and top low))
        (multiple-value-bind (r g b) (at top 1 1)
          (format t "~&  top origin: ~D ~D ~D~%" r g b)
          (check "the default sits on the top" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at low 1 1)
          (format t "~&  bottom top: ~D ~D ~D~%" r g b)
          (check "bottom leaves the top edge empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at low 1 9)
          (format t "~&  bottom edge: ~D ~D ~D~%" r g b)
          (check "bottom places the image along the bottom" (and (> b 180) (< r 80))))))))

(defun test-background-position-right-bottom ()
  (let ((blue "/tmp/closure-engine-bg-corner.png")
        (out "/tmp/closure-engine-bg-corner-out.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='corner' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat;background-position:right bottom'></div>"
                         blue))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "corner")))
      (labels ((at (dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "corner box" box)
        (multiple-value-bind (r g b) (at 1 1)
          (format t "~&  corner origin: ~D ~D ~D~%" r g b)
          (check "the top-left stays empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 17 1)
          (format t "~&  corner top-right: ~D ~D ~D~%" r g b)
          (check "the top-right stays empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 1 9)
          (format t "~&  corner bottom-left: ~D ~D ~D~%" r g b)
          (check "the bottom-left stays empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 17 9)
          (format t "~&  corner image: ~D ~D ~D~%" r g b)
          (check "right bottom places the image in the corner" (and (> b 180) (< r 80))))))))

(defun test-background-size-contain ()
  (let ((blue "/tmp/closure-engine-bg-contain.png")
        (out "/tmp/closure-engine-bg-contain-out.png"))
    (write-solid-png blue 8 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='auto' style='width:16px;height:16px;background-image:url(\"~A\");background-repeat:no-repeat'></div>
                            <div id='fit' style='width:16px;height:16px;background-image:url(\"~A\");background-repeat:no-repeat;background-size:contain'></div>"
                         blue blue))
           (root (closure.engine:render-html html :width 40 :height 50 :output out
                                            :stylesheet "body{margin:0}"))
           (auto (closure.engine:find-box root "auto"))
           (fit (closure.engine:find-box root "fit")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "contain boxes" (and auto fit))
        (multiple-value-bind (r g b) (at auto 12 1)
          (format t "~&  auto past width: ~D ~D ~D~%" r g b)
          (check "the intrinsic image stops at its own width" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at fit 12 1)
          (format t "~&  contain wide: ~D ~D ~D~%" r g b)
          (check "contain scales the image to the box width" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at fit 1 12)
          (format t "~&  contain below: ~D ~D ~D~%" r g b)
          (check "contain leaves the extra side empty" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-background-size-cover ()
  (let ((split "/tmp/closure-engine-bg-cover.png")
        (out "/tmp/closure-engine-bg-cover-out.png"))
    (write-split-png split 8 4 0.9d0 0.1d0 0.1d0 0.1d0 0.8d0 0.1d0)
    (let* ((html (format nil "<div id='cov' style='width:16px;height:16px;background-image:url(\"~A\");background-repeat:no-repeat;background-size:cover'></div>"
                         split))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "cov")))
      (labels ((at (dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "cover box" box)
        (multiple-value-bind (r g b) (at 1 14)
          (format t "~&  cover bottom: ~D ~D ~D~%" r g b)
          (check "cover fills the side that contain would leave empty"
                 (and (> r 180) (< g 80) (< b 80))))
        (multiple-value-bind (r g b) (at 12 1)
          (format t "~&  cover far side: ~D ~D ~D~%" r g b)
          (check "cover crops the part that does not fit"
                 (and (> r 180) (< g 80) (< b 80))))))))

(defun test-background-size-lengths ()
  (let ((blue "/tmp/closure-engine-bg-size.png")
        (out "/tmp/closure-engine-bg-size-out.png"))
    (write-solid-png blue 16 8 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='sized' style='width:24px;height:16px;background-image:url(\"~A\");background-repeat:no-repeat;background-size:8px 4px'></div>"
                         blue))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "sized")))
      (labels ((at (dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "sized box" box)
        (multiple-value-bind (r g b) (at 6 1)
          (format t "~&  sized inside: ~D ~D ~D~%" r g b)
          (check "the given size still paints the image" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at 10 1)
          (format t "~&  sized past width: ~D ~D ~D~%" r g b)
          (check "the image stops at the given width" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 1 6)
          (format t "~&  sized past height: ~D ~D ~D~%" r g b)
          (check "the image stops at the given height" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-background-size-percent ()
  (let ((blue "/tmp/closure-engine-bg-pct.png")
        (out "/tmp/closure-engine-bg-pct-out.png"))
    (write-solid-png blue 16 16 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='half' style='width:20px;height:20px;background-image:url(\"~A\");background-repeat:no-repeat;background-size:50%'></div>"
                         blue))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "half")))
      (labels ((at (dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "percent box" box)
        (multiple-value-bind (r g b) (at 8 1)
          (format t "~&  percent inside: ~D ~D ~D~%" r g b)
          (check "half the box still paints the image" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at 12 1)
          (format t "~&  percent past width: ~D ~D ~D~%" r g b)
          (check "the image stops at half the box width" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 1 12)
          (format t "~&  percent past height: ~D ~D ~D~%" r g b)
          (check "the image stops at half the box height" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-background-position-percent ()
  (let ((blue "/tmp/closure-engine-bg-pos-pct.png")
        (out "/tmp/closure-engine-bg-pos-pct-out.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='mid' style='width:20px;height:12px;background-image:url(\"~A\");background-repeat:no-repeat;background-position:50%'></div>"
                         blue))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "mid")))
      (labels ((at (dx dy)
                 (png-rgb out
                          (+ (round (closure.engine:box-x box)) dx)
                          (+ (round (closure.engine:box-y box)) dy))))
        (check "percent position box" box)
        (multiple-value-bind (r g b) (at 1 1)
          (format t "~&  percent left: ~D ~D ~D~%" r g b)
          (check "50% leaves the left edge empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at 9 1)
          (format t "~&  percent middle: ~D ~D ~D~%" r g b)
          (check "50% places the image halfway across" (and (> b 180) (< r 80))))
        (multiple-value-bind (r g b) (at 17 1)
          (format t "~&  percent right: ~D ~D ~D~%" r g b)
          (check "50% leaves the right edge empty" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-text-shadow ()
  (let* ((html "<span id='s' style='text-shadow:2px 2px #cc0000'>x</span>")
         (out "/tmp/closure-engine-text-shadow.png")
         (root (closure.engine:render-html html :width 80 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:24px}"))
         (box (closure.engine:find-box root "s"))
         (dark nil)
         (red nil))
    (check "shadow text box" box)
    (loop for y from 0 below 40 do
      (loop for x from 0 below 80 do
        (multiple-value-bind (r g b) (png-rgb out x y)
          (cond ((and (< r 40) (< g 40) (< b 40)) (push (cons x y) dark))
                ((and (> r 180) (< g 80) (< b 80)) (push (cons x y) red))))))
    (format t "~&  text shadow dark ~D red ~D~%" (length dark) (length red))
    (check "the glyph is painted" dark)
    (check "the shadow is painted" red)
    (when (and dark red)
      (let ((dark-x (reduce #'min dark :key #'car))
            (dark-y (reduce #'min dark :key #'cdr))
            (red-x (reduce #'min red :key #'car))
            (red-y (reduce #'min red :key #'cdr)))
        (format t "~&  glyph ~D,~D shadow ~D,~D~%" dark-x dark-y red-x red-y)
        (check "the shadow sits to the right" (> red-x dark-x))
        (check "the shadow sits below" (> red-y dark-y))))))

(defun test-text-shadow-two ()
  (let* ((html "<span id='s' style='text-shadow:2px 2px #cc0000, 6px 6px #0000cc'>x</span>")
         (out "/tmp/closure-engine-text-shadow-two.png")
         (root (closure.engine:render-html html :width 80 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:24px}"))
         (box (closure.engine:find-box root "s"))
         (red nil)
         (blue nil))
    (check "two-shadow text box" box)
    (loop for y from 0 below 40 do
      (loop for x from 0 below 80 do
        (multiple-value-bind (r g b) (png-rgb out x y)
          (cond ((and (> r 180) (< g 80) (< b 80)) (push (cons x y) red))
                ((and (< r 80) (< g 80) (> b 180)) (push (cons x y) blue))))))
    (format t "~&  two shadows red ~D blue ~D~%" (length red) (length blue))
    (check "the first shadow is painted" red)
    (check "the second shadow is painted" blue)
    (when (and red blue)
      (let ((red-x (reduce #'min red :key #'car))
            (red-y (reduce #'min red :key #'cdr))
            (blue-x (reduce #'min blue :key #'car))
            (blue-y (reduce #'min blue :key #'cdr)))
        (format t "~&  red ~D,~D blue ~D,~D~%" red-x red-y blue-x blue-y)
        (check "the second shadow sits further right" (> blue-x red-x))
        (check "the second shadow sits further down" (> blue-y red-y))))))

(defun test-linear-gradient ()
  (let* ((html "<div id='g' style='width:20px;height:20px;background:linear-gradient(#cc0000,#0000cc)'></div>")
         (out "/tmp/closure-engine-gradient.png")
         (root (closure.engine:render-html html :width 40 :height 30 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "gradient box" box)
      (multiple-value-bind (r g b) (at 4 1)
        (format t "~&  gradient top: ~D ~D ~D~%" r g b)
        (check "the gradient starts red" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 4 18)
        (format t "~&  gradient bottom: ~D ~D ~D~%" r g b)
        (check "the gradient ends blue" (and (< r 80) (< g 40) (> b 160))))
      (multiple-value-bind (r g b) (at 4 10)
        (format t "~&  gradient middle: ~D ~D ~D~%" r g b)
        (check "the middle mixes the two colors" (and (> r 40) (> b 40) (< g 40)))))))

(defun test-linear-gradient-right ()
  (let* ((html "<div id='g' style='width:20px;height:20px;background:linear-gradient(to right,#cc0000,#0000cc)'></div>")
         (out "/tmp/closure-engine-gradient-right.png")
         (root (closure.engine:render-html html :width 40 :height 30 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "horizontal gradient box" box)
      (multiple-value-bind (r g b) (at 1 10)
        (format t "~&  gradient left: ~D ~D ~D~%" r g b)
        (check "the gradient starts red on the left" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 18 10)
        (format t "~&  gradient right: ~D ~D ~D~%" r g b)
        (check "the gradient ends blue on the right" (and (< r 80) (< g 40) (> b 160))))
      (multiple-value-bind (r g b) (at 1 18)
        (format t "~&  gradient lower left: ~D ~D ~D~%" r g b)
        (check "the left edge stays red from top to bottom" (and (> r 160) (< g 40) (< b 80)))))))

(defun test-linear-gradient-angle ()
  (let* ((html "<div id='g' style='width:20px;height:20px;background:linear-gradient(45deg,#cc0000,#0000cc)'></div>")
         (out "/tmp/closure-engine-gradient-angle.png")
         (root (closure.engine:render-html html :width 40 :height 30 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "angled gradient box" box)
      (multiple-value-bind (r g b) (at 1 18)
        (format t "~&  gradient start: ~D ~D ~D~%" r g b)
        (check "45deg starts red at the bottom-left" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 18 1)
        (format t "~&  gradient end: ~D ~D ~D~%" r g b)
        (check "45deg ends blue at the top-right" (and (< r 80) (< g 40) (> b 160))))
      (multiple-value-bind (r g b) (at 1 1)
        (format t "~&  gradient corner: ~D ~D ~D~%" r g b)
        (check "the other corner mixes the colors" (and (> r 40) (> b 40) (< g 40)))))))

(defun test-linear-gradient-stop ()
  (let* ((html "<div id='g' style='width:20px;height:40px;background:linear-gradient(#cc0000 20%,#0000cc)'></div>")
         (out "/tmp/closure-engine-gradient-stop.png")
         (root (closure.engine:render-html html :width 40 :height 50 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "stopped gradient box" box)
      (multiple-value-bind (r g b) (at 4 6)
        (format t "~&  gradient hold: ~D ~D ~D~%" r g b)
        (check "the first color holds through the stop" (and (> r 180) (< g 30) (< b 20))))
      (multiple-value-bind (r g b) (at 4 24)
        (format t "~&  gradient after: ~D ~D ~D~%" r g b)
        (check "the blend is underway after the stop" (and (> r 40) (> b 40))))
      (multiple-value-bind (r g b) (at 4 38)
        (format t "~&  gradient end: ~D ~D ~D~%" r g b)
        (check "the gradient still ends on the last color" (and (< r 80) (< g 40) (> b 160)))))))

(defun test-radial-gradient ()
  (let* ((html "<div id='g' style='width:20px;height:20px;background:radial-gradient(#cc0000,#0000cc)'></div>")
         (out "/tmp/closure-engine-radial.png")
         (root (closure.engine:render-html html :width 40 :height 30 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "radial gradient box" box)
      (multiple-value-bind (r g b) (at 10 10)
        (format t "~&  radial center: ~D ~D ~D~%" r g b)
        (check "the center is the first color" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 1 1)
        (format t "~&  radial corner: ~D ~D ~D~%" r g b)
        (check "the corner is the last color" (and (< r 80) (< g 40) (> b 160))))
      (multiple-value-bind (r g b) (at 10 1)
        (format t "~&  radial edge: ~D ~D ~D~%" r g b)
        (check "the edge is farther along than the center" (and (> b r) (< g 40)))))))

(defun test-radial-gradient-closest-side ()
  (let* ((html "<div id='g' style='width:20px;height:20px;background:radial-gradient(circle closest-side,#cc0000,#0000cc)'></div>")
         (out "/tmp/closure-engine-radial-side.png")
         (root (closure.engine:render-html html :width 40 :height 30 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "closest-side box" box)
      (multiple-value-bind (r g b) (at 10 10)
        (format t "~&  closest center: ~D ~D ~D~%" r g b)
        (check "the center stays the first color" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 10 1)
        (format t "~&  closest edge: ~D ~D ~D~%" r g b)
        (check "the nearest edge is the last color" (and (< r 80) (< g 40) (> b 160)))))))

(defun test-radial-gradient-at-corner ()
  (let* ((html "<div id='g' style='width:20px;height:20px;background:radial-gradient(circle at 0 0,#cc0000,#0000cc)'></div>")
         (out "/tmp/closure-engine-radial-at.png")
         (root (closure.engine:render-html html :width 40 :height 30 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dx dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) dx)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "corner radial box" box)
      (multiple-value-bind (r g b) (at 1 1)
        (format t "~&  radial corner start: ~D ~D ~D~%" r g b)
        (check "the top-left is the first color" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 18 18)
        (format t "~&  radial far corner: ~D ~D ~D~%" r g b)
        (check "the opposite corner is the last color" (and (< r 80) (< g 40) (> b 160))))
      (multiple-value-bind (r g b) (at 10 10)
        (format t "~&  radial middle: ~D ~D ~D~%" r g b)
        (check "the middle of the box is along the blend" (and (> b 40) (< g 40)))))))

(defun test-repeating-linear-gradient ()
  (let* ((html "<div id='g' style='width:20px;height:40px;background:repeating-linear-gradient(#cc0000,#0000cc 50%)'></div>")
         (out "/tmp/closure-engine-repeat-gradient.png")
         (root (closure.engine:render-html html :width 40 :height 50 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (dy)
               (png-rgb out
                        (+ (round (closure.engine:box-x box)) 4)
                        (+ (round (closure.engine:box-y box)) dy))))
      (check "repeating gradient box" box)
      (multiple-value-bind (r g b) (at 1)
        (format t "~&  repeat start: ~D ~D ~D~%" r g b)
        (check "the first cycle starts red" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 18)
        (format t "~&  repeat middle: ~D ~D ~D~%" r g b)
        (check "the first cycle ends blue" (and (< r 80) (< g 40) (> b 160))))
      (multiple-value-bind (r g b) (at 22)
        (format t "~&  repeat again: ~D ~D ~D~%" r g b)
        (check "the second cycle starts red" (and (> r 160) (< g 40) (< b 80))))
      (multiple-value-bind (r g b) (at 38)
        (format t "~&  repeat end: ~D ~D ~D~%" r g b)
        (check "the second cycle ends blue" (and (< r 80) (< g 40) (> b 160)))))))

(defun test-background-and-object-fit ()
  (let ((blue "/tmp/closure-engine-bg.png")
        (split "/tmp/closure-engine-split.png")
        (out "/tmp/closure-engine-fit.png"))
    (write-solid-png blue 4 4 0.1d0 0.2d0 0.9d0)
    (write-split-png split 8 4 0.9d0 0.1d0 0.1d0 0.1d0 0.8d0 0.1d0)
    (let* ((html (format nil "<div id='bg' style='width:20px;height:12px;background-image:url(\"~A\")'></div>" blue))
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "bg")))
      (check "background box" box)
      (multiple-value-bind (r g b)
          (png-rgb out
                   (+ (round (closure.engine:box-x box)) 1)
                   (+ (round (closure.engine:box-y box)) 1))
        (format t "~&  background pixel: ~D ~D ~D~%" r g b)
        (check "background image painted" (and (> b 180) (< r 80)))))
    (let* ((html (format nil "<img id='c' src='~A' style='width:8px;height:8px;object-fit:contain'>" split))
           (root (closure.engine:render-html html :width 20 :height 20 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "c"))
           (x (round (closure.engine:box-x box)))
           (y (round (closure.engine:box-y box))))
      (check "contain box" box)
      (multiple-value-bind (r g b) (png-rgb out x y)
        (format t "~&  contain corner: ~D ~D ~D~%" r g b)
        (check "contain letterbox" (and (> r 240) (> g 240) (> b 240))))
      (multiple-value-bind (r g b) (png-rgb out x (+ y 3))
        (format t "~&  contain left: ~D ~D ~D~%" r g b)
        (check "contain shows image" (> r 180))))
    (let* ((html (format nil "<img id='v' src='~A' style='width:8px;height:8px;object-fit:cover'>" split))
           (root (closure.engine:render-html html :width 20 :height 20 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "v"))
           (x (round (closure.engine:box-x box)))
           (y (round (closure.engine:box-y box))))
      (multiple-value-bind (r g b) (png-rgb out x y)
        (format t "~&  cover corner: ~D ~D ~D~%" r g b)
        (check "cover fills corner" (> r 180))))))

(defun text-ys (box)
  (let ((out nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (closure.engine::box-text b))
                   (push (cons (closure.engine::box-text b) (closure.engine::box-y b)) out))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk box))
    out))

(defun test-dir-optgroup ()
  (let* ((root (closure.engine:layout-html
                "<dir id='d'><li id='i'>Item</li></dir>
                 <select id='s'><optgroup label='Group'><option>Blue</option></optgroup></select>
                 <p id='p' style='width:40px'>super<wbr>cali</p>
                 <noscript id='n'>No script</noscript>"
                :width 400 :height 160
                :stylesheet "body{margin:0} dir{margin:0}"))
         (dir (closure.engine:find-box root "d"))
         (item (closure.engine:find-box root "i"))
         (sel (closure.engine:find-box root "s"))
         (para (closure.engine:find-box root "p"))
         (noscript (closure.engine:find-box root "n")))
    (check "directory and optgroup" (and dir item sel para (not noscript)))
    (check "a directory indents its item by 40px"
           (and dir item (~ (- (closure.engine:box-x item) (closure.engine:box-x dir)) 40d0)))
    (check "a select grows to its bold group label"
           (and sel (~ (closure.engine:box-width sel) 65.22d0 0.5d0)
                (~ (closure.engine:box-height sel) 19d0)
                (> (closure.engine:box-width sel) 55d0)))
    (check "wbr wraps a narrow line into two"
           (and para (~ (closure.engine:box-height para) 36d0)))))

(defun test-tfoot-menu ()
  (let* ((root (closure.engine:layout-html
                "<table id='t'><tfoot><tr><td id='f'>Foot</td></tr></tfoot><tbody><tr><td id='b'>Body</td></tr></tbody></table>
                 <menu id='m'><li id='i'>Item</li></menu>
                 <hgroup id='g'><h2 id='h'>Title</h2><p>Sub</p></hgroup>"
                :width 400 :height 200
                :stylesheet "body{margin:0} menu{margin:0}"))
         (foot (closure.engine:find-box root "f"))
         (body (closure.engine:find-box root "b"))
         (item (closure.engine:find-box root "i"))
         (menu (closure.engine:find-box root "m"))
         (group (closure.engine:find-box root "g"))
         (heading (closure.engine:find-box root "h")))
    (check "footer, menu, and group" (and foot body item menu group heading))
    (check "a footer row is painted after the body"
           (and foot body (> (closure.engine:box-y foot) (closure.engine:box-y body))))
    (check "a menu indents its item by 40px"
           (and menu item (~ (- (closure.engine:box-x item) (closure.engine:box-x menu)) 40d0)))
    (check "a heading group contains its heading"
           (and group heading
                (~ (closure.engine:box-x heading) (closure.engine:box-x group))
                (>= (closure.engine:box-height group) (closure.engine:box-height heading))))))

(defun test-slot-columns ()
  (let* ((root (closure.engine:layout-html
                "<table id='t'><colgroup id='cg'><col id='c1'><col id='c2'></colgroup><tr><td id='a'>One</td><td id='b'>Two</td></tr></table>
                 <p>host <slot id='sl'>fallback</slot> end</p>
                 <datalist id='dl'><option>Rome</option></datalist>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (c1 (closure.engine:find-box root "c1"))
         (cg (closure.engine:find-box root "cg"))
         (dl (closure.engine:find-box root "dl"))
         (fallback nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (string= (or (closure.engine::box-text b) "") "fallback"))
                   (setf fallback b))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "columns and slot" (and a c1 cg fallback (not dl)))
    (check "a col covers its cell"
           (and a c1
                (~ (closure.engine:box-x c1) (closure.engine:box-x a))
                (~ (closure.engine:box-width c1) (closure.engine:box-width a))))
    (check "a colgroup covers every column"
           (and cg c1 (>= (closure.engine:box-width cg) (closure.engine:box-width c1))))
    (check "a slot's fallback is ordinary text"
           (and fallback (> (closure.engine:box-width fallback) 20d0)))))

(defun test-picture-map ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'><picture><img id='im' src='missing.png' alt='s' width='20' height='20'></picture> tail</p>
                 <p id='q'>go <map id='m'><area shape='rect' coords='0,0,10,10'></map>on</p>"
                :width 400 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (p (closure.engine:find-box root "p"))
         (im (closure.engine:find-box root "im"))
         (go nil)
         (on nil))
    (labels ((walk (b)
               (when b
                 (when (eq (closure.engine::box-kind b) :text)
                   (cond ((string= (or (closure.engine::box-text b) "") "go")
                          (setf go b))
                         ((string= (or (closure.engine::box-text b) "") "on")
                          (setf on b))))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "picture and map" (and p im go on))
    (check "the picture's image is 20 by 20 and the line is 24 tall"
           (and im p
                (~ (closure.engine:box-width im) 20d0)
                (~ (closure.engine:box-height im) 20d0)
                (~ (closure.engine:box-height p) 24d0)))
    (check "a map does not separate the words around it"
           (and go on
                (~ (closure.engine:box-x on)
                   (+ (closure.engine:box-x go) (closure.engine:box-width go) 4d0)
                   0.2d0)))))

(defun test-image-map-hit ()
  (let* ((html (format nil "<img id=pic src='~a' width=24 height=24 usemap='#zones'>
                            <map name=zones>
                              <area id=hole shape=circle coords='6,6,3'>
                              <area shape=poly coords='0,0 24,0 0,24' href='#triangle'>
                              <area shape=default href='#rest'>
                            </map>" (fixture-url "square.png")))
         (root (closure.engine:layout-html
                html :width 120 :height 50
                :stylesheet "body{margin:0;padding:30px 8px}
                             img{display:block;border:2px solid black;padding:3px}"))
         (pic (closure.engine:find-box root "pic")))
    (flet ((hit (x y)
             ;; Content starts five pixels inside the border box, scrolled by 20.
             (closure.engine:hit-test root (+ (closure.engine:box-x pic) 5 x)
                                      (- (+ (closure.engine:box-y pic) 5 y) 20) 20)))
      (let ((hole (hit 6 6)))
        (check "a non-link area masks overlapping links"
               (and hole (equal (closure.engine:box-id hole) "hole")
                    (null (closure.engine:link-href hole)))))
      (check "polygon coordinates are relative to the scrolled image content"
             (equal (closure.engine:link-href (hit 12 6)) "#triangle"))
      (check "a point outside the triangle hits the default area"
             (equal (closure.engine:link-href (hit 18 18)) "#rest"))
      (check "the default area excludes image padding" (eq (hit -1 6) pic)))))

(defun test-dialog-search ()
  (let* ((root (closure.engine:layout-html
                "<dialog id='c'>Dialog</dialog><p id='b'>Before</p><dialog id='d' open>Dialog</dialog><search id='s'>Search</search><p><output id='o'>42</output></p>"
                :width 400 :height 240
                :stylesheet "body{margin:0} p{margin:0}"))
         (closed (closure.engine:find-box root "c"))
         (before (closure.engine:find-box root "b"))
         (open (closure.engine:find-box root "d"))
         (search (closure.engine:find-box root "s"))
         (output (closure.engine:find-box root "o")))
    (check "dialog and search" (and (not closed) open search output before))
    (check "an open dialog sits at the static position and is centered"
           (and open search before
                (~ (closure.engine:box-y before) 0d0)
                (~ (closure.engine:box-height before) 18d0)
                (~ (closure.engine:box-y open) 18d0)
                (~ (closure.engine:box-y search) 18d0)
                (~ (closure.engine:box-height open) 56d0)
                (~ (closure.engine:box-x open)
                   (/ (- 400d0 (closure.engine:box-width open)) 2d0)
                   0.5d0)))
    (let ((word nil))
      (labels ((walk (b)
                 (when b
                   (when (and (eq (closure.engine::box-kind b) :text)
                              (string= (closure.engine::box-text b) "Dialog"))
                     (setf word b))
                   (dolist (c (closure.engine::box-children b)) (walk c)))))
        (walk root))
      (check "the dialog text moves into the centered box"
             (and open word
                  (>= (closure.engine:box-x word) (closure.engine:box-x open))
                  (<= (+ (closure.engine:box-x word) (closure.engine:box-width word))
                      (+ (closure.engine:box-x open) (closure.engine:box-width open))))))
    (check "search is a full-width block"
           (and search (~ (closure.engine:box-width search) 400d0)
                (~ (closure.engine:box-height search) 18d0)))
    (check "output is an inline word"
           (and output (~ (closure.engine:box-width output) 16d0 0.5d0)))))

(defun test-iframe-border ()
  (let ((path "/tmp/closure-engine-iframe.png"))
    (closure.engine:render-html
     "<iframe></iframe>"
     :width 320 :height 170
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 4 1)
      (check "an iframe border is gray"
             (and (< (abs (- r 154)) 40)
                  (< (abs (- g 154)) 40)
                  (< (abs (- b 154)) 40))))
    (multiple-value-bind (r g b) (png-rgb path 20 152)
      (check "the iframe bottom edge is the light inset gray"
             (and (< (abs (- r 238)) 20)
                  (< (abs (- g 238)) 20)
                  (< (abs (- b 238)) 20))))))

(defun test-solid-border-rows ()
  (let ((path "/tmp/closure-engine-solid-border.png"))
    (closure.engine:render-html
     "<div style='margin-top:0.2px;border:3px solid #000;width:40px;height:10px'></div>"
     :width 80 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 10 0)
      (declare (ignore g b))
      (check "a 3px border starts on a solid pixel" (< r 20)))
    (multiple-value-bind (r g b) (png-rgb path 10 2)
      (declare (ignore g b))
      (check "a 3px border fills its third pixel" (< r 20)))
    (multiple-value-bind (r g b) (png-rgb path 10 3)
      (declare (ignore g b))
      (check "a 3px border does not spill into the next row" (> r 250)))))

(defun test-iframe-object ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'><iframe id='f'></iframe> <object id='o'></object></p><p><bdi id='b'>bdi</bdi> <data id='d'>data</data></p>"
                :width 1024 :height 220
                :stylesheet "body{margin:0} p{margin:0}"))
         (frame (closure.engine:find-box root "f"))
         (object (closure.engine:find-box root "o"))
         (bdi (closure.engine:find-box root "b"))
         (data (closure.engine:find-box root "d")))
    (check "iframe and object" (and frame object bdi data))
    (check "an iframe is 300 by 150 inside a 2px border"
           (and frame
                (~ (closure.engine:box-width frame) 304d0)
                (~ (closure.engine:box-height frame) 154d0)))
    (check "an object is 300 by 150 and shares the iframe baseline"
           (and frame object
                (~ (closure.engine:box-width object) 300d0)
                (~ (closure.engine:box-height object) 150d0)
                (~ (closure.engine:box-x object) 308d0)
                (~ (- (closure.engine:box-y object) (closure.engine:box-y frame)) 4d0)))
    (check "bdi and data are ordinary inline words"
           (and bdi data
                (~ (closure.engine:box-width bdi) 20.45d0 0.2d0)
                (~ (closure.engine:box-width data) 26.66d0 0.2d0)))))

(defun test-form-metrics ()
  (let* ((root (closure.engine:layout-html
                "<button id='b'>OK</button><input id='n' value='Hi'><select id='s'><option selected>Blue</option></select><textarea id='t'>note</textarea>"
                :width 800 :height 80
                :stylesheet "body{margin:0}"))
         (b (closure.engine:find-box root "b"))
         (n (closure.engine:find-box root "n"))
         (s (closure.engine:find-box root "s"))
         (tt (closure.engine:find-box root "t")))
    (check "form metric boxes" (and b n s tt))
    (check "a button is about 35 by 21"
           (and b (~ (closure.engine:box-width b) 35.27d0 0.15d0)
                (~ (closure.engine:box-height b) 21d0)))
    (check "a text input is 177 by 21"
           (and n (~ (closure.engine:box-width n) 177d0)
                (~ (closure.engine:box-height n) 21d0)))
    (check "a select fits its label"
           (and s (~ (closure.engine:box-width s) 49d0 0.6d0)
                (~ (closure.engine:box-height s) 19d0)))
    (check "a textarea is 181 by 40"
           (and tt (~ (closure.engine:box-width tt) 181d0)
                (~ (closure.engine:box-height tt) 40d0)))))

(defun test-form-controls ()
  (let* ((html "<input id='n' value='old'>
                <button id='b'>OK</button>
                <select id='s'><option>Red</option><option selected>Blue</option></select>
                <textarea id='t'>note</textarea>
                <div id='out'></div>
                <script>
                  var n = document.getElementById('n');
                  n.value = 'Hi';
                  document.getElementById('out').textContent =
                    n.value + '/' + document.getElementById('s').value + '/' +
                    document.getElementById('t').value;
                  document.getElementById('t').value = 'next';
                </script>")
         (out "/tmp/closure-engine-form.png")
         (root (closure.engine:render-html html :width 400 :height 200 :output out
                                          :stylesheet "body{margin:0}"))
         (n (closure.engine:find-box root "n"))
         (b (closure.engine:find-box root "b"))
         (s (closure.engine:find-box root "s"))
         (tt (closure.engine:find-box root "t"))
         (shown (closure.engine:find-box root "out")))
    (check "input box" n)
    (check "input sized" (and n (> (closure.engine:box-width n) 100d0)
                              (< (closure.engine:box-width n) 180d0)
                              (> (closure.engine:box-height n) 18d0)
                              (< (closure.engine:box-height n) 40d0)))
    (check "button box" b)
    (check "button shrinks" (and b (< (closure.engine:box-width b) 80d0)
                                 (> (closure.engine:box-height b) 10d0)))
    (check "select box" s)
    (check "textarea box" (and tt (> (closure.engine:box-height tt) 30d0)))
    (check "script read values" (and shown (search "Hi/Blue/note"
                                                   (closure.engine::dom-text-content
                                                    (closure.engine::box-element shown)))))
    (let ((ink (closure.engine::count-ink out)))
      (format t "~&  form ink pixels: ~D~%" ink)
      (check "controls painted" (> ink 40)))))

(defun test-search-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=q type=Search placeholder=Find value='&#13;&#10;'>"
                :width 300 :height 80))
         (el (closure.engine::box-element (closure.engine:find-box root "q"))))
    (check "a search value containing only CRLF reveals the placeholder"
           (and (closure.engine::placeholder-shown-p el)
                (equal "Find" (closure.engine::control-label el))))
    (closure.engine::set-form-control-value el (format nil " a~Cb " #\return))
    (check "a search value drops a lone CR but keeps surrounding spaces"
           (and (equal " ab " (closure.engine::form-control-value el))
                (equal " ab " (closure.engine::control-label el))))))

(defun test-tel-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=phone type=TeL value=' +1 (20&#10;2) 555-&#13;&#10;0123 '>"
                :width 300 :height 80))
         (el (closure.engine::box-element (closure.engine:find-box root "phone"))))
    (check "a tel value drops LF and CRLF but preserves spaces and punctuation"
           (equal " +1 (202) 555-0123 " (closure.engine::control-label el)))))

(defun test-url-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=u type=UrL placeholder=Address value='&#9;https://ex&#13;&#10;ample.org/a b&#9;'>"
                :width 300 :height 80))
         (el (closure.engine::box-element (closure.engine:find-box root "u"))))
    (check "a URL value drops line breaks and outer tabs but keeps interior spaces"
           (equal "https://example.org/a b" (closure.engine::form-control-value el)))
    (closure.engine::set-form-control-value el (format nil " ~C~C" #\page #\tab))
    (check "an assigned URL containing only ASCII whitespace reveals the placeholder"
           (and (closure.engine::placeholder-shown-p el)
                (equal "Address" (closure.engine::control-label el))))))

(defun test-email-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=one type=EmAiL value='&#9;a&#13;&#10;@b.co , c@d.co '>
                 <input id=many type=email multiple>"
                :width 500 :height 80))
         (one (closure.engine::box-element (closure.engine:find-box root "one")))
         (many (closure.engine::box-element (closure.engine:find-box root "many"))))
    (check "single email strips newlines and outer whitespace but keeps spaces around commas"
           (equal "a@b.co , c@d.co" (closure.engine::form-control-value one)))
    (closure.engine::set-form-control-value many (format nil "a@b.co~C, ~C, c@d.co , " #\tab #\page))
    (check "multiple email trims each entry without dropping empty or trailing entries"
           (equal "a@b.co,,c@d.co," (closure.engine::control-label many)))))

(defun test-number-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=ok type=Number placeholder=Qty value='.5e+1'>
                 <input id=bad type=number placeholder=Qty value='+12'>
                 <input id=dot type=number placeholder=Qty value='1.'>
                 <input id=pad type=number placeholder=Qty value=' 3 '>"
                :width 500 :height 80))
         (ok (closure.engine::box-element (closure.engine:find-box root "ok")))
         (bad (closure.engine::box-element (closure.engine:find-box root "bad")))
         (dot (closure.engine::box-element (closure.engine:find-box root "dot")))
         (pad (closure.engine::box-element (closure.engine:find-box root "pad"))))
    (check "a number value keeps a leading decimal and signed exponent"
           (and (equal ".5e+1" (closure.engine::form-control-value ok))
                (equal ".5e+1" (closure.engine::control-label ok))))
    (check "a leading plus, a trailing point, or surrounding space empty the field"
           (and (equal "" (closure.engine::form-control-value bad))
                (equal "" (closure.engine::form-control-value dot))
                (equal "" (closure.engine::form-control-value pad))
                (closure.engine::placeholder-shown-p bad)
                (equal "Qty" (closure.engine::control-label bad))))
    (closure.engine::set-form-control-value ok "-0.25")
    (check "an assigned negative fraction stays visible"
           (equal "-0.25" (closure.engine::control-label ok)))
    (closure.engine::set-form-control-value ok "1e")
    (check "an assigned incomplete exponent clears the number field"
           (and (equal "" (closure.engine::form-control-value ok))
                (closure.engine::placeholder-shown-p ok)
                (equal "Qty" (closure.engine::control-label ok))))))

(defun test-date-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=leap type=Date value='2000-02-29'>
                 <input id=cent type=date value='1900-02-29'>
                 <input id=zero type=date value='0000-01-01'>
                 <input id=short type=date value='2024-2-29'>
                 <input id=april type=date value='2024-04-31'>
                 <input id=ok type=date value='2024-02-29'>"
                :width 700 :height 80))
         (leap (closure.engine::box-element (closure.engine:find-box root "leap")))
         (cent (closure.engine::box-element (closure.engine:find-box root "cent")))
         (zero (closure.engine::box-element (closure.engine:find-box root "zero")))
         (short (closure.engine::box-element (closure.engine:find-box root "short")))
         (april (closure.engine::box-element (closure.engine:find-box root "april")))
         (ok (closure.engine::box-element (closure.engine:find-box root "ok"))))
    (check "a century leap day stays in the date field"
           (and (equal "2000-02-29" (closure.engine::form-control-value leap))
                (equal "2000-02-29" (closure.engine::control-label leap))))
    (check "a century non-leap day, year zero, a short month, and April 31 empty the field"
           (and (equal "" (closure.engine::form-control-value cent))
                (equal "" (closure.engine::form-control-value zero))
                (equal "" (closure.engine::form-control-value short))
                (equal "" (closure.engine::form-control-value april))
                (equal "" (closure.engine::control-label cent))))
    (check "a leap day in a four-year cycle stays visible"
           (equal "2024-02-29" (closure.engine::control-label ok)))
    (closure.engine::set-form-control-value ok "2023-02-29")
    (check "an assigned non-leap February 29 clears the date field"
           (and (equal "" (closure.engine::form-control-value ok))
                (equal "" (closure.engine::control-label ok))))
    (closure.engine::set-form-control-value ok "2024-02-29")
    (check "an assigned valid leap day stays in the date field"
           (equal "2024-02-29" (closure.engine::form-control-value ok)))))

(defun test-month-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=wide type=Month value='10000-01'>
                 <input id=zero type=month value='0000-01'>
                 <input id=short type=month value='2024-8'>
                 <input id=none type=month value='2024-00'>
                 <input id=day type=month value='2024-08-01'>
                 <input id=ok type=month value='0001-12'>"
                :width 700 :height 80))
         (wide (closure.engine::box-element (closure.engine:find-box root "wide")))
         (zero (closure.engine::box-element (closure.engine:find-box root "zero")))
         (short (closure.engine::box-element (closure.engine:find-box root "short")))
         (none (closure.engine::box-element (closure.engine:find-box root "none")))
         (day (closure.engine::box-element (closure.engine:find-box root "day")))
         (ok (closure.engine::box-element (closure.engine:find-box root "ok"))))
    (check "a five-digit year stays in the month field"
           (and (equal "10000-01" (closure.engine::form-control-value wide))
                (equal "10000-01" (closure.engine::control-label wide))))
    (check "year zero, a short month, month 00, and a trailing day empty the field"
           (and (equal "" (closure.engine::form-control-value zero))
                (equal "" (closure.engine::form-control-value short))
                (equal "" (closure.engine::form-control-value none))
                (equal "" (closure.engine::form-control-value day))
                (equal "" (closure.engine::control-label zero))))
    (check "year 0001 and December stay visible"
           (equal "0001-12" (closure.engine::control-label ok)))
    (closure.engine::set-form-control-value ok "2024-13")
    (check "an assigned month 13 clears the month field"
           (and (equal "" (closure.engine::form-control-value ok))
                (equal "" (closure.engine::control-label ok))))
    (closure.engine::set-form-control-value ok "2024-08")
    (check "an assigned valid month stays in the month field"
           (equal "2024-08" (closure.engine::form-control-value ok)))))

(defun test-week-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=long type=Week value='2015-W53'>
                 <input id=leap type=week value='2020-W53'>
                 <input id=short type=week value='2024-W53'>
                 <input id=lower type=week value='2024-w02'>
                 <input id=zero type=week value='2024-W00'>
                 <input id=year type=week value='0000-W01'>
                 <input id=ok type=week value='10000-W01'>"
                :width 800 :height 80))
         (long (closure.engine::box-element (closure.engine:find-box root "long")))
         (leap (closure.engine::box-element (closure.engine:find-box root "leap")))
         (short (closure.engine::box-element (closure.engine:find-box root "short")))
         (lower (closure.engine::box-element (closure.engine:find-box root "lower")))
         (zero (closure.engine::box-element (closure.engine:find-box root "zero")))
         (year (closure.engine::box-element (closure.engine:find-box root "year")))
         (ok (closure.engine::box-element (closure.engine:find-box root "ok"))))
    (check "week 53 stays when the week-year has 53 weeks"
           (and (equal "2015-W53" (closure.engine::form-control-value long))
                (equal "2015-W53" (closure.engine::control-label long))
                (equal "2020-W53" (closure.engine::form-control-value leap))
                (equal "2020-W53" (closure.engine::control-label leap))))
    (check "week 53 in a 52-week year, a lowercase W, week 00, and year zero empty the field"
           (and (equal "" (closure.engine::form-control-value short))
                (equal "" (closure.engine::form-control-value lower))
                (equal "" (closure.engine::form-control-value zero))
                (equal "" (closure.engine::form-control-value year))
                (equal "" (closure.engine::control-label short))))
    (check "a five-digit year and week 01 stay visible"
           (equal "10000-W01" (closure.engine::control-label ok)))
    (closure.engine::set-form-control-value ok "2024-W2")
    (check "an assigned short week number clears the week field"
           (and (equal "" (closure.engine::form-control-value ok))
                (equal "" (closure.engine::control-label ok))))
    (closure.engine::set-form-control-value ok "2024-W02")
    (check "an assigned valid week stays in the week field"
           (equal "2024-W02" (closure.engine::form-control-value ok)))))

(defun test-time-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=mid type=Time value='00:00'>
                 <input id=frac type=time value='23:59:59.999'>
                 <input id=hour type=time value='24:00'>
                 <input id=min type=time value='23:60'>
                 <input id=sec type=time value='12:00:60'>
                 <input id=long type=time value='12:00:00.0000'>
                 <input id=short type=time value='1:45'>
                 <input id=space type=time value='11:45 '>
                 <input id=ok type=time value='12:00:00.12'>"
                :width 900 :height 80))
         (mid (closure.engine::box-element (closure.engine:find-box root "mid")))
         (frac (closure.engine::box-element (closure.engine:find-box root "frac")))
         (hour (closure.engine::box-element (closure.engine:find-box root "hour")))
         (min (closure.engine::box-element (closure.engine:find-box root "min")))
         (sec (closure.engine::box-element (closure.engine:find-box root "sec")))
         (long (closure.engine::box-element (closure.engine:find-box root "long")))
         (short (closure.engine::box-element (closure.engine:find-box root "short")))
         (space (closure.engine::box-element (closure.engine:find-box root "space")))
         (ok (closure.engine::box-element (closure.engine:find-box root "ok"))))
    (check "midnight and a millisecond before midnight stay in the time field"
           (and (equal "00:00" (closure.engine::form-control-value mid))
                (equal "00:00" (closure.engine::control-label mid))
                (equal "23:59:59.999" (closure.engine::form-control-value frac))
                (equal "23:59:59.999" (closure.engine::control-label frac))))
    (check "hour 24, minute 60, second 60, four fractional digits, a short hour, and a trailing space empty the field"
           (and (equal "" (closure.engine::form-control-value hour))
                (equal "" (closure.engine::form-control-value min))
                (equal "" (closure.engine::form-control-value sec))
                (equal "" (closure.engine::form-control-value long))
                (equal "" (closure.engine::form-control-value short))
                (equal "" (closure.engine::form-control-value space))
                (equal "" (closure.engine::control-label hour))))
    (check "two fractional digits stay visible"
           (equal "12:00:00.12" (closure.engine::control-label ok)))
    (closure.engine::set-form-control-value ok "12:00:0")
    (check "an assigned short second clears the time field"
           (and (equal "" (closure.engine::form-control-value ok))
                (equal "" (closure.engine::control-label ok))))
    (closure.engine::set-form-control-value ok "12:00:00.1")
    (check "an assigned valid time stays in the time field"
           (equal "12:00:00.1" (closure.engine::form-control-value ok)))))

(defun test-datetime-local-input-value ()
  (let* ((root (closure.engine:layout-html
                "<input id=space type=DateTime-Local value='2024-11-10 15:30'>
                 <input id=frac type=datetime-local value='2024-02-29T23:59:59.999'>
                 <input id=lower type=datetime-local value='2024-11-10t15:30'>
                 <input id=offset type=datetime-local value='2024-11-10T15:30+00:00'>
                 <input id=april type=datetime-local value='2024-04-31T12:00'>
                 <input id=hour type=datetime-local value='2024-11-10T24:00'>
                 <input id=date type=datetime-local value='2024-11-10'>
                 <input id=ok type=datetime-local value='10000-01-01T00:00:00.12'>"
                :width 900 :height 80))
         (space (closure.engine::box-element (closure.engine:find-box root "space")))
         (frac (closure.engine::box-element (closure.engine:find-box root "frac")))
         (lower (closure.engine::box-element (closure.engine:find-box root "lower")))
         (offset (closure.engine::box-element (closure.engine:find-box root "offset")))
         (april (closure.engine::box-element (closure.engine:find-box root "april")))
         (hour (closure.engine::box-element (closure.engine:find-box root "hour")))
         (date (closure.engine::box-element (closure.engine:find-box root "date")))
         (ok (closure.engine::box-element (closure.engine:find-box root "ok"))))
    (check "a space separator and a leap-day millisecond stay in the datetime-local field"
           (and (equal "2024-11-10 15:30" (closure.engine::form-control-value space))
                (equal "2024-11-10 15:30" (closure.engine::control-label space))
                (equal "2024-02-29T23:59:59.999" (closure.engine::form-control-value frac))
                (equal "2024-02-29T23:59:59.999" (closure.engine::control-label frac))))
    (check "a lowercase t, an offset, April 31, hour 24, and a date without a time empty the field"
           (and (equal "" (closure.engine::form-control-value lower))
                (equal "" (closure.engine::form-control-value offset))
                (equal "" (closure.engine::form-control-value april))
                (equal "" (closure.engine::form-control-value hour))
                (equal "" (closure.engine::form-control-value date))
                (equal "" (closure.engine::control-label lower))))
    (check "a five-digit year and two fractional digits stay visible"
           (equal "10000-01-01T00:00:00.12" (closure.engine::control-label ok)))
    (closure.engine::set-form-control-value ok "2023-02-29T12:00")
    (check "an assigned non-leap February 29 clears the datetime-local field"
           (and (equal "" (closure.engine::form-control-value ok))
                (equal "" (closure.engine::control-label ok))))
    (closure.engine::set-form-control-value ok "2024-11-10T15:30")
    (check "an assigned valid datetime-local stays in the field"
           (equal "2024-11-10T15:30" (closure.engine::form-control-value ok)))))

(defun test-color-input-value ()
  (flet ((png-bytes (html path)
           (closure.engine:render-html html
            :width 80 :height 40
            :stylesheet "body{margin:0} input{display:block}"
            :output path)
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (read-sequence bytes in)
               bytes))))
    (let* ((root (closure.engine:layout-html
                  "<input id=miss type=Color>
                   <input id=short type=color value='#f00'>
                   <input id=named type=color value=red>
                   <input id=alpha type=color value='#cc0000ff'>
                   <input id=bad type=color value='#gg0000'>
                   <input id=space type=color value=' #00cc00'>
                   <input id=upper type=color value='#CC00AA'>
                   <input id=ok type=color value='#00cc00'>"
                  :width 700 :height 80))
           (miss (closure.engine::box-element (closure.engine:find-box root "miss")))
           (short (closure.engine::box-element (closure.engine:find-box root "short")))
           (named (closure.engine::box-element (closure.engine:find-box root "named")))
           (alpha (closure.engine::box-element (closure.engine:find-box root "alpha")))
           (bad (closure.engine::box-element (closure.engine:find-box root "bad")))
           (space (closure.engine::box-element (closure.engine:find-box root "space")))
           (upper (closure.engine::box-element (closure.engine:find-box root "upper")))
           (ok (closure.engine::box-element (closure.engine:find-box root "ok")))
           (black (png-bytes "<input type='color' value='#000000'>"
                             "/tmp/closure-engine-color-black.png"))
           (shorthand (png-bytes "<input type='color' value='#f00'>"
                                 "/tmp/closure-engine-color-short.png"))
           (expanded (png-bytes "<input type='color' value='#ff0000'>"
                                "/tmp/closure-engine-color-red.png"))
           (lower (png-bytes "<input type='color' value='#cc00aa'>"
                             "/tmp/closure-engine-color-lower.png"))
           (cased (png-bytes "<input type='color' value='#CC00AA'>"
                             "/tmp/closure-engine-color-upper.png")))
      (check "a missing color value is black"
             (equal "#000000" (closure.engine::form-control-value miss)))
      (check "a three-digit hex, a named color, an eight-digit hex, a non-hex digit, and a leading space become black"
             (and (equal "#000000" (closure.engine::form-control-value short))
                  (equal "#000000" (closure.engine::form-control-value named))
                  (equal "#000000" (closure.engine::form-control-value alpha))
                  (equal "#000000" (closure.engine::form-control-value bad))
                  (equal "#000000" (closure.engine::form-control-value space))))
      (check "uppercase hex is stored in lowercase"
             (equal "#cc00aa" (closure.engine::form-control-value upper)))
      (check "a valid simple color stays in the field"
             (equal "#00cc00" (closure.engine::form-control-value ok)))
      (closure.engine::set-form-control-value ok "rgb(0,204,0)")
      (check "an assigned CSS color function becomes black"
             (equal "#000000" (closure.engine::form-control-value ok)))
      (closure.engine::set-form-control-value ok "#00CC00")
      (check "an assigned uppercase simple color stays lowercase"
             (equal "#00cc00" (closure.engine::form-control-value ok)))
      (check "a three-digit hex paints as black, not as expanded CSS red"
             (and (equalp black shorthand)
                  (not (equalp shorthand expanded))))
      (check "uppercase hex paints the same as lowercase"
             (equalp lower cased)))))

(defun test-required-state ()
  (flet ((next-height (markup)
           (let* ((html (format nil "~a<div id=x></div>" markup))
                  (root (closure.engine:layout-html
                         html :width 400
                         :stylesheet "body{margin:0}div{height:9px}:required + div{height:39px}")))
             (closure.engine:box-height (closure.engine:find-box root "x")))))
    (check "a required select matches :required"
           (~ (next-height "<select required></select>") 39d0))
    (check "a required textarea matches :required"
           (~ (next-height "<textarea required></textarea>") 39d0))
    (check "required='false' is still the boolean required state"
           (~ (next-height "<input required='false'>") 39d0))
    (check "a required checkbox matches :required"
           (~ (next-height "<input type=checkbox required>") 39d0))
    (check "a disabled required field still matches :required"
           (~ (next-height "<input required disabled>") 39d0))
    (check "an unknown input type is a text field and can be required"
           (~ (next-height "<input type=foo required>") 39d0))
    (check "hidden, submit, range, and color ignore the required attribute"
           (and (~ (next-height "<input type=hidden required>") 9d0)
                (~ (next-height "<input type=submit required>") 9d0)
                (~ (next-height "<input type=range required>") 9d0)
                (~ (next-height "<input type=color required>") 9d0)))
    (check "a required attribute on a non-control does not match :required"
           (~ (next-height "<div required></div>") 9d0))
    (check "an optional select does not match :required"
           (~ (next-height "<select></select>") 9d0))))

(defun test-read-only-state ()
  (flet ((next-height (markup)
           (let* ((html (format nil "~a<div id=x></div>" markup))
                  (root (closure.engine:layout-html
                         html :width 400
                         :stylesheet "body{margin:0}div{height:9px}:read-only + div{height:39px}")))
             (closure.engine:box-height (closure.engine:find-box root "x")))))
    (check "a textarea with readonly matches :read-only"
           (~ (next-height "<textarea readonly></textarea>") 39d0))
    (check "a mutable textarea does not match :read-only"
           (~ (next-height "<textarea></textarea>") 9d0))
    (check "readonly='false' is still the boolean readonly state"
           (~ (next-height "<input readonly='false'>") 39d0))
    (check "a disabled text field matches :read-only"
           (~ (next-height "<input disabled>") 39d0))
    (check "checkbox, range, and submit stay :read-only because readonly does not apply"
           (and (~ (next-height "<input type=checkbox>") 39d0)
                (~ (next-height "<input type=range>") 39d0)
                (~ (next-height "<input type=submit>") 39d0)))
    (check "number and email fields without readonly do not match :read-only"
           (and (~ (next-height "<input type=number>") 9d0)
                (~ (next-height "<input type=email>") 9d0)))
    (check "an unknown input type is a text field and is read-write unless readonly"
           (and (~ (next-height "<input type=foo>") 9d0)
                (~ (next-height "<input type=foo readonly>") 39d0)))
    (check "a fieldset disables a nested text field for :read-only"
           (~ (next-height "<fieldset disabled><input>") 39d0))
    (check "a text field in the first legend of a disabled fieldset stays read-write"
           (~ (next-height "<fieldset disabled><legend><input>") 9d0))
    (check "a plain div matches :read-only"
           (~ (next-height "<div></div>") 39d0))
    (check "a contenteditable host does not match :read-only"
           (~ (next-height "<div contenteditable></div>") 9d0))
    (check "contenteditable=false on a child of an editing host matches :read-only"
           (~ (next-height "<div contenteditable><span contenteditable=false></span>") 39d0))))

(defun test-fieldset-disabled-legend ()
  (flet ((control-width (markup id)
           (let* ((root (closure.engine:layout-html
                         markup :width 400
                         :stylesheet "body{margin:0}input{width:28px}input:disabled{width:52px}"))
                  (box (closure.engine:find-box root id)))
             (and box (closure.engine:box-width box)))))
    (check "a nested control in the first legend of a disabled fieldset stays enabled"
           (~ (control-width
               "<fieldset disabled><legend><span><input id=x></span></legend></fieldset>"
               "x")
              28d0))
    (check "a control that is itself disabled stays disabled inside the first legend"
           (~ (control-width
               "<fieldset disabled><legend><input id=x disabled></legend></fieldset>"
               "x")
              52d0))
    (check "a disabled fieldset with no legend disables its controls"
           (~ (control-width "<fieldset disabled><input id=x></fieldset>" "x")
              52d0))
    (let* ((root (closure.engine:layout-html
                  "<fieldset><legend id=l style='padding:0'><div style='width:40px;height:8px'></div></legend></fieldset>"
                  :width 400 :stylesheet "body{margin:0}"))
           (legend (closure.engine:find-box root "l")))
      (check "a legend grows to a nested block"
             (and legend (~ (closure.engine:box-width legend) 40d0))))
    (let* ((root (closure.engine:layout-html
                  "<fieldset><legend id=l style='padding:0;contain:inline-size'><div style='width:40px;height:8px'></div></legend></fieldset>"
                  :width 400 :stylesheet "body{margin:0}"))
           (legend (closure.engine:find-box root "l")))
      (check "contain:inline-size keeps a legend from growing to a nested block"
             (and legend (< (closure.engine:box-width legend) 40d0))))))

(defun test-template-inert ()
  (let* ((html "<div id=x>old</div>
                <template>
                  <style>#x{color:rgb(10,20,30)}</style>
                  hidden
                  <span id=inside>no</span>
                  <script>document.getElementById('x').textContent='new'</script>
                </template>")
         (root (closure.engine:layout-html html :width 400
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "x"))
         (doc (closure.engine::document-tree-root
               (closure.engine::box-element root))))
    (check "a template script does not change the document"
           (string= "old"
                    (closure.engine::dom-text-content
                     (closure.engine::find-element-by-id doc "x"))))
    (check "a template style does not color the document"
           (and box
                (equalp '(0d0 0d0 0d0 1d0)
                        (closure.engine::computed-color
                         (closure.engine::box-style box)))))
    (check "template contents are not laid out"
           (null (closure.engine:find-box root "inside")))
    (check "an id that lives only in a template is not found"
           (null (closure.engine::find-element-by-id doc "inside")))))

(defun test-slot-fallback-and-default ()
  (flet ((painted (html)
           (let ((root (closure.engine:layout-html html :width 400 :height 80
                                                   :stylesheet "body{margin:0}"))
                 (text nil))
             (labels ((walk (box)
                        (when box
                          (when (eq (closure.engine::box-kind box) :text)
                            (push (or (closure.engine::box-text box) "") text))
                          (dolist (child (closure.engine::box-children box))
                            (walk child)))))
               (walk root))
             (format nil "~{~A~^ ~}" (nreverse text)))))
    (let ((closed (painted "<div><template shadowrootmode=closed><slot name=x>missing</slot></template><span>loose</span></div>")))
      (check "a closed shadow root paints an unassigned slot's fallback"
             (search "missing" closed))
      (check "unassigned light content stays out of a closed shadow tree"
             (not (search "loose" closed))))
    (let ((named (painted "<div><template shadowrootmode=open><slot name=a>first</slot><slot name=a>second</slot></template><span slot=a>taken</span></div>")))
      (check "only the first slot of a name receives the assignment"
             (and (search "taken" named) (search "second" named)
                  (not (search "first" named)))))
    (let ((plain (painted "<div><template shadowrootmode=open>[<slot>empty</slot>]</template>hello<span slot=z>no</span></div>")))
      (check "the default slot paints unnamed text"
             (and (search "hello" plain) (not (search "empty" plain))))
      (check "a named child is not assigned to the default slot"
             (not (search "no" plain))))))

(defun test-placeholder-shown-state ()
  (flet ((next-height (markup)
           (let* ((html (format nil "~a<div id=x></div>" markup))
                  (root (closure.engine:layout-html
                         html :width 400
                         :stylesheet "body{margin:0}div{height:9px}:placeholder-shown + div{height:39px}")))
             (closure.engine:box-height (closure.engine:find-box root "x")))))
    (check "an empty textarea with a placeholder matches :placeholder-shown"
           (~ (next-height "<textarea placeholder=Note></textarea>") 39d0))
    (check "a textarea whose value is a single space does not match :placeholder-shown"
           (~ (next-height "<textarea placeholder=Note> </textarea>") 9d0))
    (check "password, number, and email fields match while empty"
           (and (~ (next-height "<input type=password placeholder=Secret>") 39d0)
                (~ (next-height "<input type=number placeholder=Qty>") 39d0)
                (~ (next-height "<input type=email placeholder=Mail>") 39d0)))
    (check "an empty placeholder attribute still matches :placeholder-shown"
           (~ (next-height "<input placeholder=''>") 39d0))
    (check "a field without a placeholder attribute does not match"
           (~ (next-height "<input>") 9d0))
    (check "an unknown input type is a text field and can show a placeholder"
           (~ (next-height "<input type=foo placeholder=Hint>") 39d0))
    (check "date, checkbox, and submit ignore the placeholder attribute"
           (and (~ (next-height "<input type=date placeholder=Day>") 9d0)
                (~ (next-height "<input type=checkbox placeholder=Tick>") 9d0)
                (~ (next-height "<input type=submit placeholder=Go>") 9d0)))
    (check "a disabled empty field still matches :placeholder-shown"
           (~ (next-height "<input placeholder=Hint disabled>") 39d0))
    (check "a placeholder attribute on a non-control does not match"
           (~ (next-height "<div placeholder=Hint></div>") 9d0))))

(defun test-out-of-range-state ()
  (flet ((next-height (markup)
           (let* ((html (format nil "~a<div id=x></div>" markup))
                  (root (closure.engine:layout-html
                         html :width 400
                         :stylesheet "body{margin:0}div{height:9px}:out-of-range + div{height:39px}")))
             (closure.engine:box-height (closure.engine:find-box root "x")))))
    (check "a number above max matches :out-of-range"
           (~ (next-height "<input type=number max=5 value=6>") 39d0))
    (check "a number equal to min or max stays in range"
           (and (~ (next-height "<input type=number min=2 max=5 value=2>") 9d0)
                (~ (next-height "<input type=number min=2 max=5 value=5>") 9d0)))
    (check "an empty number with min is not out of range"
           (~ (next-height "<input type=number min=2>") 9d0))
    (check "an invalid number value is empty and not out of range"
           (~ (next-height "<input type=number min=2 value=abc>") 9d0))
    (check "scientific notation compares against a numeric min"
           (~ (next-height "<input type=number min=1e1 value=9>") 39d0))
    (check "a number with min greater than max is out of range for any value"
           (~ (next-height "<input type=number min=10 max=5 value=7>") 39d0))
    (check "a number without min or max does not match :out-of-range"
           (~ (next-height "<input type=number value=1>") 9d0))
    (check "a disabled or readonly out-of-range number does not match"
           (and (~ (next-height "<input type=number min=2 value=1 disabled>") 9d0)
                (~ (next-height "<input type=number min=2 value=1 readonly>") 9d0)))
    (check "a text field ignores min and max for :out-of-range"
           (~ (next-height "<input min=2 value=1>") 9d0))
    (check "a range value below min is clamped and stays in range"
           (~ (next-height "<input type=range min=10 max=20 value=1>") 9d0))
    (check "a date before min matches :out-of-range"
           (~ (next-height "<input type=date min=2020-01-02 value=2020-01-01>") 39d0))
    (check "a five-digit year after a four-digit max matches :out-of-range"
           (~ (next-height "<input type=date max=9999-12-31 value=10000-01-01>") 39d0))
    (check "a reversed time range treats midday as out of range and evening as in range"
           (and (~ (next-height "<input type=time min=22:00 max=02:00 value=12:00>") 39d0)
                (~ (next-height "<input type=time min=22:00 max=02:00 value=23:30>") 9d0)))
    (check "a datetime-local with a space separator compares against min"
           (~ (next-height "<input type=datetime-local min='2020-01-02T00:00' value='2020-01-01 23:59'>") 39d0))
    (let* ((root (closure.engine:layout-html
                  "<datalist><input type=number min=2 value=1><div id=x></div></datalist>"
                  :width 400
                  :stylesheet "body{margin:0}datalist{display:block}div{height:9px}:out-of-range + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "a number inside a datalist does not match :out-of-range"
             (and box (~ (closure.engine:box-height box) 9d0))))))

(defun test-invalid-state ()
  (flet ((next-height (markup)
           (let* ((html (format nil "~a<div id=x></div>" markup))
                  (root (closure.engine:layout-html
                         html :width 400
                         :stylesheet "body{margin:0}div{height:9px}:invalid + div{height:39px}")))
             (closure.engine:box-height (closure.engine:find-box root "x")))))
    (check "an empty required text field matches :invalid"
           (~ (next-height "<input required>") 39d0))
    (check "a filled required text field does not match :invalid"
           (~ (next-height "<input required value=ok>") 9d0))
    (check "an empty patterned field is not invalid until it has a value"
           (~ (next-height "<input pattern='[0-9]+'>") 9d0))
    (check "a disabled pattern mismatch does not match :invalid"
           (~ (next-height "<input pattern='[0-9]+' value=abc disabled>") 9d0))
    (check "a malformed pattern is ignored"
           (~ (next-height "<input pattern='[' value=abc>") 9d0))
    (check "an invalid email address matches :invalid"
           (~ (next-height "<input type=email value=abc>") 39d0))
    (check "a valid email address does not match :invalid"
           (~ (next-height "<input type=email value=a@b.co>") 9d0))
    (check "an unchecked required checkbox matches :invalid"
           (~ (next-height "<input type=checkbox required>") 39d0))
    (check "a number outside min matches :invalid"
           (~ (next-height "<input type=number min=2 value=1>") 39d0))
    (check "a number off its step matches :invalid"
           (~ (next-height "<input type=number min=0 step=2 value=3>") 39d0))
    (let* ((root (closure.engine:layout-html
                  "<form id=f><input required></form><div id=x></div>"
                  :width 400
                  :stylesheet "body{margin:0}div{height:9px}form:invalid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "a form that owns an invalid field matches :invalid"
             (and box (~ (closure.engine:box-height box) 39d0))))))

(defun test-valid-state ()
  (flet ((next-height (markup)
           (let* ((html (format nil "~a<div id=x></div>" markup))
                  (root (closure.engine:layout-html
                         html :width 400
                         :stylesheet "body{margin:0}div{height:9px}:valid + div{height:39px}")))
             (closure.engine:box-height (closure.engine:find-box root "x")))))
    (check "an unconstrained empty text field matches :valid"
           (~ (next-height "<input>") 39d0))
    (check "an empty required text field does not match :valid"
           (~ (next-height "<input required>") 9d0))
    (check "a filled required text field matches :valid"
           (~ (next-height "<input required value=ok>") 39d0))
    (check "an empty patterned field matches :valid until it has a value"
           (~ (next-height "<input pattern='[0-9]+'>") 39d0))
    (check "a pattern mismatch does not match :valid"
           (~ (next-height "<input pattern='[0-9]+' value=abc>") 9d0))
    (check "a disabled pattern mismatch does not match :valid"
           (~ (next-height "<input pattern='[0-9]+' value=abc disabled>") 9d0))
    (check "a readonly pattern mismatch does not match :valid"
           (~ (next-height "<input pattern='[0-9]+' value=abc readonly>") 9d0))
    (check "a malformed pattern is ignored and the field stays :valid"
           (~ (next-height "<input pattern='[' value=abc>") 39d0))
    (check "a valid email address matches :valid"
           (~ (next-height "<input type=email value=a@b.co>") 39d0))
    (check "an invalid email address does not match :valid"
           (~ (next-height "<input type=email value=abc>") 9d0))
    (check "an unchecked optional checkbox matches :valid"
           (~ (next-height "<input type=checkbox>") 39d0))
    (check "an unchecked required checkbox does not match :valid"
           (~ (next-height "<input type=checkbox required>") 9d0))
    (check "a number inside min and max matches :valid"
           (~ (next-height "<input type=number min=2 max=5 value=3>") 39d0))
    (check "a number outside min does not match :valid"
           (~ (next-height "<input type=number min=2 value=1>") 9d0))
    (check "a number off its step does not match :valid"
           (~ (next-height "<input type=number min=0 step=2 value=3>") 9d0))
    (check "range, color, and submit stay :valid because they have no failing constraints"
           (and (~ (next-height "<input type=range>") 39d0)
                (~ (next-height "<input type=color>") 39d0)
                (~ (next-height "<input type=submit>") 39d0)))
    (check "hidden, reset, and button inputs are barred and do not match :valid"
           (and (~ (next-height "<input type=hidden>") 9d0)
                (~ (next-height "<input type=reset>") 9d0)
                (~ (next-height "<input type=button>") 9d0)))
    (check "a required empty textarea does not match :valid"
           (~ (next-height "<textarea required></textarea>") 9d0))
    (check "a required select whose first option is empty does not match :valid"
           (~ (next-height "<select required><option value=''></option><option>a</option></select>") 9d0))
    (check "an unknown input type is a text field and matches :valid when filled"
           (~ (next-height "<input type=foo value=ok>") 39d0))
    (check "a plain div does not match :valid"
           (~ (next-height "<div></div>") 9d0))
    (let* ((root (closure.engine:layout-html
                  "<form id=f></form><div id=x></div>"
                  :width 400
                  :stylesheet "body{margin:0}div{height:9px}form:valid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "an empty form matches :valid"
             (and box (~ (closure.engine:box-height box) 39d0))))
    (let* ((root (closure.engine:layout-html
                  "<form id=f><input required></form><div id=x></div>"
                  :width 400
                  :stylesheet "body{margin:0}div{height:9px}form:valid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "a form that owns an invalid field does not match :valid"
             (and box (~ (closure.engine:box-height box) 9d0))))
    (let* ((root (closure.engine:layout-html
                  "<form id=f></form><input required form=f><div id=x></div>"
                  :width 400
                  :stylesheet "body{margin:0}div{height:9px}form:valid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "a form associated by form= with an invalid field does not match :valid"
             (and box (~ (closure.engine:box-height box) 9d0))))
    (let* ((root (closure.engine:layout-html
                  "<fieldset><input required value=ok></fieldset><div id=x></div>"
                  :width 400
                  :stylesheet "body{margin:0}div{height:9px}fieldset:valid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "a fieldset whose descendants satisfy their constraints matches :valid"
             (and box (~ (closure.engine:box-height box) 39d0))))
    (let* ((root (closure.engine:layout-html
                  "<fieldset><input required></fieldset><div id=x></div>"
                  :width 400
                  :stylesheet "body{margin:0}div{height:9px}fieldset:valid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "a fieldset with an invalid descendant does not match :valid"
             (and box (~ (closure.engine:box-height box) 9d0))))
    (let* ((root (closure.engine:layout-html
                  "<datalist><input><div id=x></div></datalist>"
                  :width 400
                  :stylesheet "body{margin:0}datalist{display:block}div{height:9px}:valid + div{height:39px}"))
           (box (closure.engine:find-box root "x")))
      (check "an input inside a datalist does not match :valid"
             (and box (~ (closure.engine:box-height box) 9d0))))))

(defun test-successful-controls ()
  (let* ((root (closure.engine:layout-html
                "<input name='away' form='f' value='out'>
                 <form id='f' method='post' action='save'>
                   <input name='plain' value='kept'>
                   <input name='' value='blank'>
                   <fieldset disabled>
                     <legend><input name='legend' value='shown'></legend>
                     <input name='locked' value='no'>
                   </fieldset>
                   <input name='tone' type='radio' value='warm' checked>
                   <input name='flag' type='checkbox' checked>
                   <select name='pick' multiple>
                     <option value='a' selected>A</option>
                     <option value='b'>B</option>
                     <option value='c' selected>C</option>
                   </select>
                 </form>"
                :width 500 :height 240))
         (form (closure.engine::box-element (closure.engine:find-box root "f"))))
    (multiple-value-bind (method url body)
        (closure.engine::form-request form nil "file:///forms/page.html")
      (check "successful controls keep tree order and skip barred fields"
             (and form (eq method :post) (equal url "file:///forms/save")
                  (equal body "away=out&plain=kept&legend=shown&tone=warm&flag=on&pick=a&pick=c"))))))

(defun test-inline-image-baseline ()
  (let ((png "/tmp/closure-inline-img.png"))
    (write-solid-png png 8 8 0.8d0 0.1d0 0.1d0)
    (let* ((html (format nil "<p id='p'>Hi <img id='pic' src='~A' width='12' height='12'> there</p>" png))
           (root (closure.engine:layout-html html :width 300 :height 80
                                            :stylesheet "body{margin:0;font-size:16px}"))
           (pic (closure.engine:find-box root "pic"))
           (texts nil))
      (labels ((walk (b)
                 (when b
                   (when (and (eq (closure.engine::box-kind b) :text)
                              (closure.engine::box-text b)
                              (plusp (length (string-trim '(#\space) (closure.engine::box-text b)))))
                     (push b texts))
                   (dolist (c (closure.engine::box-children b)) (walk c)))))
        (walk root))
      (let ((hi (find "Hi" texts :key #'closure.engine::box-text :test #'string=))
            (there (find "there" texts :key #'closure.engine::box-text :test #'string=)))
        (check "inline image" (and pic hi there))
        (check "image sits between the words"
               (and pic hi there
                    (< (closure.engine:box-x hi) (closure.engine:box-x pic))
                    (< (closure.engine:box-x pic) (closure.engine:box-x there))))
        (check "image bottom meets the text baseline"
               (and pic hi
                    (~ (+ (closure.engine:box-y pic) (closure.engine:box-height pic))
                       (+ (closure.engine:box-y hi) (closure.engine::box-baseline hi)))))))))

(defun test-nested-inline ()
  (let* ((html "<p>Hello <span>kind <b id='b'>bold</b></span> world</p>")
         (out "/tmp/closure-engine-nested-inline.png")
         (root (closure.engine:render-html html :width 400 :height 40 :output out
                                          :stylesheet "body{margin:0} p{margin:0;font-size:16px}"))
         (hello nil) (kind nil) (world nil)
         (bold (closure.engine:find-box root "b"))
         (bold-adv (closure.engine::text-advance "bold" 16d0 "serif" :bold :normal))
         (norm-adv (closure.engine::text-advance "bold" 16d0 "serif" :normal :normal)))
    (labels ((walk (b)
               (when b
                 (when (eq (closure.engine::box-kind b) :text)
                   (cond
                     ((string= (or (closure.engine::box-text b) "") "Hello") (setf hello b))
                     ((string= (or (closure.engine::box-text b) "") "kind") (setf kind b))
                     ((string= (or (closure.engine::box-text b) "") "world") (setf world b))))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "nested words are present" (and hello kind bold world))
    (check "nested words stay in order"
           (and hello kind bold world
                (< (closure.engine:box-x hello) (closure.engine:box-x kind))
                (< (closure.engine:box-x kind) (closure.engine:box-x bold))
                (< (closure.engine:box-x bold) (closure.engine:box-x world))))
    (check "bold word uses a bold font"
           (and bold
                (eq (closure.engine::computed-font-weight (closure.engine::box-style bold)) :bold)
                (> bold-adv norm-adv)
                (~ (closure.engine:box-width bold) bold-adv)))
    (let ((ink (closure.engine::count-ink out)))
      (format t "~&  nested inline ink pixels: ~D~%" ink)
      (check "nested inline text is painted" (> ink 10)))))

(defun test-link-underline ()
  (let* ((html "<a id='go' href='next.html'>link</a><span id='plain'>link</span>")
         (out "/tmp/closure-engine-underline.png")
         (root (closure.engine:render-html html :width 240 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (link (closure.engine:find-box root "go"))
         (plain (closure.engine:find-box root "plain")))
    (check "link text box" link)
    (check "plain text box" plain)
    (labels ((blue-below (box)
               (when box
                 (let ((y0 (floor (+ (closure.engine:box-y box)
                                     (closure.engine::box-baseline box)
                                     1d0)))
                       (x (floor (+ (closure.engine:box-x box) 2d0))))
                   (loop for y from y0 to (+ y0 4)
                         thereis (and (< y 40)
                                      (multiple-value-bind (r g b) (png-rgb out x y)
                                        (and (> b 180) (> b r) (> b g)))))))))
      (format t "~&  link underline: ~A plain underline: ~A~%"
              (blue-below link) (blue-below plain))
      (check "link is underlined in its color" (blue-below link))
      (check "plain text is not underlined" (not (blue-below plain))))))

(defun test-link-underline-nested ()
  (let* ((html "<a href='next.html'>see <b id='b' style='color:#cc0000'>this</b></a>")
         (out "/tmp/closure-engine-underline-nested.png")
         (root (closure.engine:render-html html :width 240 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (bold (closure.engine:find-box root "b")))
    (check "nested link word" bold)
    (when bold
      (let ((top (floor (+ (closure.engine:box-y bold) 2d0)))
            (y0 (floor (+ (closure.engine:box-y bold)
                          (closure.engine::box-baseline bold)
                          1d0)))
            (x (floor (+ (closure.engine:box-x bold) 2d0))))
        (labels ((at (y)
                   (png-rgb out x y))
                 (red (y)
                   (multiple-value-bind (r g b) (at y)
                     (and (> r 150) (> r g) (> r b))))
                 (blue (y)
                   (multiple-value-bind (r g b) (at y)
                     (and (> b 180) (> b r) (> b g)))))
          (format t "~&  nested glyph red: ~A underline blue: ~A~%"
                  (loop for y from top below y0 thereis (red y))
                  (loop for y from y0 to (+ y0 4) thereis (and (< y 40) (blue y))))
          (check "nested word keeps its own color"
                 (loop for y from top below y0 thereis (red y)))
          (check "underline under the nested word stays the link color"
                 (loop for y from y0 to (+ y0 4) thereis (and (< y 40) (blue y)))))))))

(defun test-iframe-margin ()
  (let* ((out "/tmp/closure-engine-iframe-margin.png")
         (html "<iframe id='z' srcdoc='<div style=&quot;width:20px;height:10px;background:red&quot;></div>' marginwidth='0' marginheight='0' width='80' height='40'></iframe>
                <iframe id='m' srcdoc='<div style=&quot;width:20px;height:10px;background:red&quot;></div>' marginwidth='16' marginheight='6' width='80' height='40'></iframe>
                <iframe id='a' srcdoc='<body style=&quot;margin:20px&quot;><div style=&quot;width:10px;height:10px;background:red&quot;></div>' marginwidth='0' marginheight='0' width='80' height='60'></iframe>")
         (root (closure.engine:render-html html :width 120 :height 200 :output out
                                          :stylesheet "body{margin:0}"))
         (zero (closure.engine:find-box root "z"))
         (margin (closure.engine:find-box root "m"))
         (own (closure.engine:find-box root "a")))
    (labels ((red-p (box dx dy)
               (multiple-value-bind (r g b)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) dx))
                            (round (+ (closure.engine:box-y box) dy)))
                 (and (> r 180) (< g 40) (< b 40)))))
      (check "iframe margin boxes" (and zero margin own))
      (check "iframe margin 0 puts the document inside the border"
             (red-p zero 4 4))
      (check "iframe marginwidth and marginheight inset the document"
             (and (red-p margin 20 10) (not (red-p margin 4 4))))
      (check "an author margin wins over the iframe margin"
             (and (red-p own 24 24) (not (red-p own 4 4)))))))

(defun test-frame-margin ()
  (let* ((doc (fixture-url "frame.html"))
         (author "/tmp/closure-engine-frame-margin.html")
         (out "/tmp/closure-engine-frame-margin.png"))
    (with-open-file (s author :direction :output :if-exists :supersede :if-does-not-exist :create)
      (write-string "<body style=\"margin:30px\"><div style=\"width:10px;height:10px;background:red\"></div>" s))
    (let* ((html (format nil "<frameset cols='100,100,100' border='0'><frame id='z' src='~A' marginwidth='0' marginheight='0'></frame><frame id='m' src='~A' marginwidth='20' marginheight='4'></frame><frame id='a' src='file://~A' marginwidth='20' marginheight='4'></frame></frameset>"
                        doc doc author))
           (root (closure.engine:render-html html :width 300 :height 80 :output out))
           (zero (closure.engine:find-box root "z"))
           (margin (closure.engine:find-box root "m"))
           (own (closure.engine:find-box root "a")))
      (labels ((red-p (box dx dy)
                 (multiple-value-bind (r g b)
                     (png-rgb out
                              (round (+ (closure.engine:box-x box) dx))
                              (round (+ (closure.engine:box-y box) dy)))
                   (and (> r 180) (< g 40) (< b 40)))))
        (check "margin frames" (and zero margin own))
        (check "marginwidth 0 puts the document in the corner"
               (red-p zero 1 1))
        (check "marginwidth and marginheight inset the document"
               (and (red-p margin 22 6) (not (red-p margin 2 2))))
        (check "an author body margin wins over the frame margin"
               (and (red-p own 32 32) (not (red-p own 22 6))))))))

(defun test-frame-src ()
  (let* ((png (fixture-url "square.png"))
         (doc (fixture-url "frame.html"))
         (out "/tmp/closure-engine-frame-src.png")
         (html (format nil "<frameset cols='100,*'><frame id='a' src='~A'></frame><frame id='b' src='~A'></frame></frameset>"
                      png doc))
         (root (closure.engine:render-html html :width 300 :height 80 :output out))
         (image (closure.engine:find-box root "a"))
         (page (closure.engine:find-box root "b")))
    (check "frame boxes" (and image page))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x image) 4))
                 (round (+ (closure.engine:box-y image) 4)))
      (check "a frame src image paints at the top left"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x image) 40))
                 (round (+ (closure.engine:box-y image) 10)))
      (check "a frame image keeps its own size"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x page) 20))
                 (round (+ (closure.engine:box-y page) 20)))
      (check "a frame src document paints inside the frame"
             (and (> r 180) (< g 40) (< b 40))))))

(defun test-iframe-image ()
  (let* ((url (fixture-url "square.png"))
         (out "/tmp/closure-engine-iframe-image.png")
         (html (format nil "<iframe id='f' src='~A' width='80' height='40'></iframe>" url))
         (root (closure.engine:render-html html :width 200 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "f")))
    (check "image iframe" box)
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 4))
                 (round (+ (closure.engine:box-y box) 4)))
      (check "iframe src paints the image"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 60))
                 (round (+ (closure.engine:box-y box) 20)))
      (check "the image stays at its own size"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-object-html ()
  (let* ((url (fixture-url "frame.html"))
         (out "/tmp/closure-engine-object-html.png")
         (html (format nil "<object id='o' data='~A' width='80' height='40'></object>
                         <embed id='e' src='~A' width='80' height='40'>"
                      url url))
         (root (closure.engine:render-html html :width 400 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (obj (closure.engine:find-box root "o"))
         (emb (closure.engine:find-box root "e")))
    (labels ((red-p (box)
               (multiple-value-bind (r g b)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 20))
                            (round (+ (closure.engine:box-y box) 20)))
                 (and (> r 180) (< g 40) (< b 40)))))
      (check "html object and embed" (and obj emb))
      (check "object data paints the html document" (red-p obj))
      (check "embed src paints the html document" (red-p emb)))))

(defun test-iframe-src ()
  (let* ((dir (uiop:ensure-directory-pathname #P"/tmp/closure-cmp/"))
         (frame (merge-pathnames "frame-src.html" dir))
         (blue (merge-pathnames "frame-blue.html" dir))
         (out "/tmp/closure-engine-iframe-src.png"))
    (ensure-directories-exist dir)
    (with-open-file (s frame :direction :output :if-exists :supersede :if-does-not-exist :create)
      (write-string "<div style=\"width:40px;height:20px;background:red\"></div>" s))
    (with-open-file (s blue :direction :output :if-exists :supersede :if-does-not-exist :create)
      (write-string "<div style=\"width:40px;height:20px;background:blue\"></div>" s))
    (let* ((html (format nil "<iframe id='f' src='frame-src.html'></iframe>
                            <iframe id='d' src='frame-blue.html' srcdoc='<div style=&quot;width:40px;height:20px;background:red&quot;></div>'></iframe>"
                         ))
           (root (closure.engine:render-html html :width 700 :height 200 :output out
                                            :stylesheet "body{margin:0}"
                                            :base "file:///tmp/closure-cmp/page.html"))
           (box (closure.engine:find-box root "f"))
           (doc (closure.engine:find-box root "d")))
      (check "src iframe" (and box doc))
      (multiple-value-bind (r g b)
          (png-rgb out
                   (round (+ (closure.engine:box-x box) 20))
                   (round (+ (closure.engine:box-y box) 20)))
        (check "iframe src paints the document"
               (and (> r 180) (< g 40) (< b 40))))
      (multiple-value-bind (r g b)
          (png-rgb out
                   (round (+ (closure.engine:box-x doc) 20))
                   (round (+ (closure.engine:box-y doc) 20)))
        (check "srcdoc wins over src"
               (and (> r 180) (< g 40) (< b 40)))))))

(defun test-iframe-srcdoc ()
  (let* ((out "/tmp/closure-engine-srcdoc.png")
         (html "<iframe id='f' srcdoc='<div style=&quot;width:40px;height:20px;background:red&quot;></div>'></iframe>")
         (root (closure.engine:render-html html :width 400 :height 200 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "f")))
    (check "srcdoc iframe" (and box
                                (> (closure.engine:box-width box) 290)
                                (< (closure.engine:box-width box) 320)
                                (> (closure.engine:box-height box) 140)
                                (< (closure.engine:box-height box) 170)))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 20))
                 (round (+ (closure.engine:box-y box) 20)))
      (check "srcdoc paints inside the frame"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 4))
                 (round (+ (closure.engine:box-y box) 4)))
      (check "srcdoc keeps the body margin"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-srcset-density ()
  (let* ((png (fixture-url "square.png"))
         (out "/tmp/closure-engine-srcset-density.png")
         (html (format nil "<img id='a' srcset='/tmp/closure-does-not-exist.png 2x, ~A 1x' width='40' height='20'>
                         <img id='b' srcset='~A 2x, /tmp/closure-does-not-exist.png 1x' width='40' height='20'>"
                      png png))
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (one (closure.engine:find-box root "a"))
         (two (closure.engine:find-box root "b")))
    (labels ((red-p (box)
               (multiple-value-bind (r g b)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 8))
                            (round (+ (closure.engine:box-y box) 8)))
                 (and (> r 180) (< g 40) (< b 40)))))
      (check "density boxes" (and one two))
      (check "a 1x descriptor wins on this screen"
             (red-p one))
      (check "a 2x descriptor is skipped on this screen"
             (not (red-p two))))))

(defun test-srcset-density-correction ()
  (uiop:with-temporary-file (:pathname png :type "png")
    (write-solid-png png 30 15 1d0 0d0 0d0)
    (let* ((html (format nil "<picture><source srcset='~A 3x, ~A 1.5x'>
                               <img id='pic' srcset='~A 2x'></picture>
                             <img id='plain' src='~A'>
                             <img id='sized' srcset='~A 1.5x' style='width:42px'>"
                         png png png png png))
           (root (closure.engine:layout-html html :width 200 :height 100))
           (pic (closure.engine:find-box root "pic"))
           (plain (closure.engine:find-box root "plain"))
           (sized (closure.engine:find-box root "sized")))
      (check "picture uses the selected source's fractional density"
             (and pic (= 20 (closure.engine:box-width pic))
                  (= 10 (closure.engine:box-height pic))))
      (check "the same bitmap without a descriptor retains its pixel size"
             (and plain (= 30 (closure.engine:box-width plain))
                  (= 15 (closure.engine:box-height plain))))
      (check "density leaves a CSS width and the intrinsic ratio intact"
             (and sized (= 42 (closure.engine:box-width sized))
                  (= 21 (closure.engine:box-height sized)))))))

(defun test-srcset-sizes ()
  (let* ((png (fixture-url "square.png"))
         (html (format nil "<img id='a' srcset='~A 100w, /tmp/closure-does-not-exist.png 800w' sizes='(max-width: 200px) 50px, 900px' width='40' height='20'>"
                      png)))
    (labels ((red-p (viewport)
               (let* ((out "/tmp/closure-engine-srcset-sizes.png")
                      (root (closure.engine:render-html html :width viewport :height 40
                                                       :output out
                                                       :stylesheet "body{margin:0}"))
                      (box (closure.engine:find-box root "a")))
                 (multiple-value-bind (r g b)
                     (png-rgb out
                              (round (+ (closure.engine:box-x box) 8))
                              (round (+ (closure.engine:box-y box) 8)))
                   (and (> r 180) (< g 40) (< b 40))))))
      (check "a matching sizes condition keeps the smaller image"
             (red-p 120))
      (check "a later sizes length selects the wider image"
             (not (red-p 500))))))

(defun test-srcset-width-density ()
  (uiop:with-temporary-file (:pathname png :type "png")
    (write-solid-png png 100 40 1d0 0d0 0d0)
    (let* ((html (format nil "<picture>
                               <source sizes='(min-width: 200px) 25vw, 80px' srcset='~A 100w'>
                               <img id='pic' sizes='10px'>
                             </picture>
                             <img id='default' srcset='~A 100w'>"
                         png png))
           (root (closure.engine:layout-html html :width 200 :height 150))
           (pic (closure.engine:find-box root "pic"))
           (default (closure.engine:find-box root "default")))
      (check "picture uses the matching source size for both intrinsic dimensions"
             (and pic (= 50 (closure.engine:box-width pic))
                  (= 20 (closure.engine:box-height pic))))
      (check "a width descriptor without sizes uses the full viewport width"
             (and default (= 200 (closure.engine:box-width default))
                  (= 80 (closure.engine:box-height default)))))))

(defun test-srcset-width ()
  (let* ((png (fixture-url "square.png"))
         (html (format nil "<img id='a' srcset='~A 100w, /tmp/closure-does-not-exist.png 800w' width='40' height='20'>"
                      png)))
    (labels ((red-p (viewport)
               (let* ((out "/tmp/closure-engine-srcset-width.png")
                      (root (closure.engine:render-html html :width viewport :height 40
                                                       :output out
                                                       :stylesheet "body{margin:0}"))
                      (box (closure.engine:find-box root "a")))
                 (multiple-value-bind (r g b)
                     (png-rgb out
                              (round (+ (closure.engine:box-x box) 8))
                              (round (+ (closure.engine:box-y box) 8)))
                   (and (> r 180) (< g 40) (< b 40))))))
      (check "a narrow viewport uses the smaller srcset candidate"
             (red-p 50))
      (check "a wide viewport uses the larger srcset candidate"
             (not (red-p 500))))))

(defun test-img-srcset ()
  (let* ((png (fixture-url "square.png"))
         (out "/tmp/closure-engine-srcset.png")
         (html (format nil "<img id='a' src='/tmp/closure-does-not-exist.png' srcset='~A 100w' width='40' height='20'>
                         <img id='b' srcset='~A' width='40' height='20'>"
                      png png))
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (check "srcset boxes" (and a b))
    (multiple-value-bind (r g bcol)
        (png-rgb out
                 (round (+ (closure.engine:box-x a) 8))
                 (round (+ (closure.engine:box-y a) 8)))
      (check "srcset replaces a broken src"
             (and (> r 180) (< g 40) (< bcol 40))))
    (multiple-value-bind (r g bcol)
        (png-rgb out
                 (round (+ (closure.engine:box-x b) 8))
                 (round (+ (closure.engine:box-y b) 8)))
      (check "srcset alone still paints the image"
             (and (> r 180) (< g 40) (< bcol 40))))))

(defun test-picture-source ()
  (let* ((png (fixture-url "square.png"))
         (out "/tmp/closure-engine-picture.png")
         (html (format nil "<picture><source srcset='~A' media='(min-width:1px)'><img id='a' src='/tmp/closure-does-not-exist.png' width='40' height='20' alt='no'></picture>
                        <picture><source srcset='~A' type='image/avif'><img id='b' src='/tmp/closure-does-not-exist.png' width='40' height='20'></picture>"
                      png png))
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (hit (closure.engine:find-box root "a"))
         (miss (closure.engine:find-box root "b")))
    (check "picture boxes" (and hit miss))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x hit) 8))
                 (round (+ (closure.engine:box-y hit) 8)))
      (check "a matching source replaces the image"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x miss) 8))
                 (round (+ (closure.engine:box-y miss) 8)))
      (check "a source type we cannot decode is skipped"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-picture-source-type-parameters ()
  (let* ((html (format nil "<picture>
                              <source type='application/octet-stream; name=icon.gif' srcset='about:blank'>
                              <source type=' ImAgE/PNG ; name=icon.png' srcset='~A'>
                              <img id='pic' src='about:blank'>
                            </picture>" (fixture-url "square.png")))
         (root (closure.engine:layout-html html :width 200 :height 100))
         (pic (closure.engine:find-box root "pic")))
    (check "picture matches the MIME type case-insensitively and ignores format names in parameters"
           (and pic (plusp (closure.engine:box-width pic))))))

(defun test-video-poster ()
  (let* ((out "/tmp/closure-engine-video-poster.png")
         (root (closure.engine:render-html
                (format nil "<video id='v' poster='~A' width='40' height='20'></video>" (fixture-url "square.png"))
                :width 80 :height 40 :output out
                :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "v")))
    (check "video poster box" box)
    (check "a poster keeps the video size"
           (and box
                (~ (closure.engine:box-width box) 40d0)
                (~ (closure.engine:box-height box) 20d0)))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 20))
                 (round (+ (closure.engine:box-y box) 8)))
      (check "the poster is centered in the video"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 2))
                 (round (+ (closure.engine:box-y box) 8)))
      (check "object-fit contain leaves the sides empty"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-video-fallback ()
  (let ((root (closure.engine:layout-html
               "<video id='player' controls><button id='fallback'>Play</button></video>
                <video style='display:contents'><button id='flat'>Play</button></video>
                <button id='after'>Next</button>")))
    (check "an inline video with controls suppresses nested fallback boxes"
           (and (closure.engine:find-box root "player")
                (null (closure.engine:find-box root "fallback"))))
    (check "display:contents does not expose video fallback or hide following siblings"
           (and (null (closure.engine:find-box root "flat"))
                (closure.engine:find-box root "after")))))

(defun test-object-image ()
  (let* ((out "/tmp/closure-engine-object-image.png")
         (root (closure.engine:render-html
                (format nil "<object id='o' data='~A' width='40' height='20'>Z</object>" (fixture-url "square.png"))
                :width 80 :height 40 :output out
                :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "o")))
    (check "object image box" box)
    (check "an object data image keeps its width and height"
           (and box
                (~ (closure.engine:box-width box) 40d0)
                (~ (closure.engine:box-height box) 20d0)))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x box) 8))
                 (round (+ (closure.engine:box-y box) 8)))
      (check "an object paints its image data"
             (and (> r 180) (< g 40) (< b 40))))))

(defun test-nested-object-fallback ()
  (let ((root (closure.engine:layout-html
               "<object data='missing.png' type='image/png'>
                  <object id='inner' data='square.png'>
                    <div id='fallback'>No image</div>
                  </object>
                </object>"
               :base (fixture-url "page.html")
               :stylesheet "object{width:40px;height:40px}")))
    (check "a failed image load exposes the nested object"
           (closure.engine:find-box root "inner"))
    (check "the loaded inner image creates no fallback boxes"
           (null (closure.engine:find-box root "fallback")))))

(defun test-audio-control-parts ()
  (let ((path "/tmp/closure-engine-audio-parts.png"))
    (closure.engine:render-html "<audio controls></audio>"
                                :width 320 :height 70
                                :stylesheet "body{margin:0}"
                                :output path)
    (labels ((sum (x y)
               (multiple-value-bind (r g b) (png-rgb path x y)
                 (+ r g b))))
      (check "the audio play mark is painted" (< (sum 26 27) 400))
      (check "the audio play mark is a triangle" (> (sum 40 27) 680))
      (check "the audio time is painted" (< (sum 64 26) 500))
      (check "the audio track is painted"
             (let ((s (sum 170 27)))
               (and (> s 500) (< s 680))))
      (check "the audio menu is painted" (< (sum 272 27) 400)))))

(defun test-audio-controls ()
  (let* ((root (closure.engine:layout-html
                "<audio id='n'></audio>
                 <audio id='c' controls></audio>
                 <audio id='w' controls style='width:120px'></audio>
                 <p>A<audio id='h' controls></audio>B</p>"
                :width 500 :height 160
                :stylesheet "body{margin:0} p{margin:0}"))
         (plain (closure.engine:find-box root "n"))
         (bar (closure.engine:find-box root "c"))
         (narrow (closure.engine:find-box root "w"))
         (between (closure.engine:find-box root "h")))
    (labels ((text (word)
               (let ((found nil))
                 (labels ((walk (b)
                            (when b
                              (when (and (eq (closure.engine::box-kind b) :text)
                                         (string= (or (closure.engine::box-text b) "") word))
                                (setf found b))
                              (dolist (c (closure.engine::box-children b)) (walk c)))))
                   (walk root))
                 found)))
      (let ((a (text "A"))
            (b (text "B")))
        (check "audio boxes" (and (null plain) bar narrow between a b))
        (check "audio controls are 300 by 54"
               (and bar
                    (~ (closure.engine:box-width bar) 300d0)
                    (~ (closure.engine:box-height bar) 54d0)))
        (check "an author width wins on audio controls"
               (and narrow
                    (~ (closure.engine:box-width narrow) 120d0)
                    (~ (closure.engine:box-height narrow) 54d0)))
        (check "audio controls sit between the words"
               (and a b between
                    (> (closure.engine:box-x between) (closure.engine:box-x a))
                    (> (closure.engine:box-x b)
                       (+ (closure.engine:box-x between) 200d0))))))))

(defun test-audio-fallback ()
  (let ((root (closure.engine:layout-html
               "<audio id='bar' controls='false'><button id='fallback'>Play</button></audio>
                <audio controls style='display:contents'><button id='flat'>Play</button></audio>
                <button id='after'>Next</button>")))
    (check "controls is a boolean attribute even when its value is false"
           (closure.engine:find-box root "bar"))
    (check "audio controls suppress nested fallback boxes"
           (null (closure.engine:find-box root "fallback")))
    (check "display:contents does not expose audio fallback or hide following siblings"
           (and (null (closure.engine:find-box root "flat"))
                (closure.engine:find-box root "after")))))

(defun test-table-layout-fixed ()
  (let* ((root (closure.engine:layout-html
                "<table id='f' style='table-layout:fixed;width:80px'><tr><td id='a' style='white-space:nowrap'>VERYLONGWORD</td><td id='b'>B</td></tr></table>
                 <table id='u' style='width:80px'><tr><td id='c' style='white-space:nowrap'>VERYLONGWORD</td><td id='d'>B</td></tr></table>
                 <table id='w' style='table-layout:fixed;width:200px'><col style='width:40px'><tr><td id='e'>A</td><td id='g' style='width:80px'>B</td><td id='h'>C</td></tr></table>"
                :width 400 :height 120
                :stylesheet "body{margin:0} table{border-spacing:0} td{padding:0}"))
         (fixed (closure.engine:find-box root "f"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (auto (closure.engine:find-box root "u"))
         (c (closure.engine:find-box root "c"))
         (wide (closure.engine:find-box root "w"))
         (e (closure.engine:find-box root "e"))
         (g (closure.engine:find-box root "g"))
         (h (closure.engine:find-box root "h")))
    (check "fixed table boxes" (and fixed a b auto c wide e g h))
    (check "a fixed table keeps its width"
           (and fixed a b
                (~ (closure.engine:box-width fixed) 80d0 1d0)
                (~ (closure.engine:box-width a) 40d0 1d0)
                (~ (closure.engine:box-width b) 40d0 1d0)))
    (check "an automatic table grows for nowrap"
           (and auto c (> (closure.engine:box-width auto) 100d0)
                (> (closure.engine:box-width c) (closure.engine:box-width a))))
    (check "fixed columns use col and first-row widths"
           (and wide e g h
                (~ (closure.engine:box-width wide) 200d0 1d0)
                (~ (closure.engine:box-width e) 40d0 1d0)
                (~ (closure.engine:box-width g) 80d0 1d0)
                (~ (closure.engine:box-width h) 80d0 1d0)))))

(defun test-popover ()
  (labels ((text-box (root word)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") word))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((root (closure.engine:layout-html
                  "<p>A<span id='p' popover>Hi</span>B</p>
                   <span id='m' popover='manual'>No</span>
                   <span id='s' popover style='display:block'>See</span>"
                  :width 300 :height 80
                  :stylesheet "body{margin:0} p{margin:0}"))
           (a (text-box root "A"))
           (b (text-box root "B"))
           (see (text-box root "See")))
      (check "popover boxes" (and a b see))
      (check "a popover is not shown until opened"
             (and (null (closure.engine:find-box root "p"))
                  (null (closure.engine:find-box root "m"))
                  (null (text-box root "Hi"))
                  (null (text-box root "No"))))
      (check "the words around a popover stay together"
             (and a b
                  (~ (closure.engine:box-x b)
                     (+ (closure.engine:box-x a) (closure.engine:box-width a))
                     0.6d0)))
      (check "an author display shows a popover"
             (and see (string= (closure.engine::box-text see) "See"))))))

(defun test-details-no-summary ()
  (let* ((root (closure.engine:layout-html
                "<details id='e'></details>
                 <details id='c'><p id='b'>Body</p></details>
                 <details id='o' open><p id='s'>Shown</p></details>
                 <details id='n'><summary id='sum'>More</summary><p id='in'>In</p></details>"
                :width 400 :height 200
                :stylesheet "body{margin:0} p{margin:0}"))
         (empty (closure.engine:find-box root "e"))
         (closed (closure.engine:find-box root "c"))
         (body (closure.engine:find-box root "b"))
         (open (closure.engine:find-box root "o"))
         (shown (closure.engine:find-box root "s"))
         (named (closure.engine:find-box root "n"))
         (summary (closure.engine:find-box root "sum")))
    (labels ((marker (box)
               (some (lambda (k) (closure.engine::box-marker k))
                     (closure.engine::box-children box))))
      (check "details without summary boxes" (and empty closed open named summary))
      (check "an empty details is one disclosure line"
             (and empty (~ (closure.engine:box-height empty) 18d0 2d0)
                  (eq (marker empty) :disclosure-closed)))
      (check "a closed details hides its body"
             (and closed (null body)
                  (~ (closure.engine:box-height closed) 18d0 2d0)))
      (check "an open details shows the body under the marker"
             (and open shown
                  (eq (marker open) :disclosure-open)
                  (~ (- (closure.engine:box-y shown) (closure.engine:box-y open)) 18d0 2d0)))
      (check "a real summary is not given a second marker row"
             (and named summary
                  (~ (closure.engine:box-height named)
                     (closure.engine:box-height summary)
                     2d0))))))

(defun test-details-hidden-first-summary ()
  (let* ((root (closure.engine:layout-html
                "<details id='d'><summary style='display:none'>Hidden</summary>
                   <summary id='later'>Later</summary></details>"
                :width 400 :height 200))
         (details (closure.engine:find-box root "d")))
    (check "a hidden first summary does not promote a later summary or add a fallback row"
           (and details (null (closure.engine:find-box root "later"))
                (zerop (closure.engine:box-height details))))))

(defun test-details-direct-summary-marker ()
  (let* ((root (closure.engine:layout-html
                "<details open><div><summary id='nested'>Nested</summary></div>
                   <summary id='direct'>Direct</summary></details>"
                :width 400 :height 200))
         (nested (closure.engine:find-box root "nested"))
         (direct (closure.engine:find-box root "direct")))
    (check "a nested summary neither gets nor displaces the first direct summary's marker"
           (and nested direct
                (null (closure.engine::box-marker nested))
                (eq (closure.engine::box-marker direct) :disclosure-open)))))

(defun test-details-content-pseudo-attr ()
  (flet ((painted (box)
           (let ((text nil))
             (labels ((walk (node)
                        (when node
                          (when (eq (closure.engine::box-kind node) :text)
                            (push (or (closure.engine::box-text node) "") text))
                          (dolist (child (closure.engine::box-children node))
                            (walk child)))))
               (walk box))
             (format nil "~{~A~}" (nreverse text)))))
    (let* ((root (closure.engine:layout-html
                  "<style>
                     details::before { content: 'D'; }
                     ::details-content::before { content: attr(data-mark, 'miss'); }
                     ::details-content::after { content: attr(data-end); }
                   </style>
                   <details id='open' open data-mark='M' data-end='Z'><summary id='sum'>Sum</summary>Body</details>
                   <details id='fallback' open><summary>Ask</summary>More</details>
                   <details id='shut' data-mark='M' data-end='Z'><summary id='closed'>Shut</summary>Hidden</details>"
                  :width 400 :height 200
                  :stylesheet "body{margin:0}"))
           (open (closure.engine:find-box root "open"))
           (fallback (closure.engine:find-box root "fallback"))
           (shut (closure.engine:find-box root "shut")))
      (check "details-content attr() wraps the open body after the summary"
             (and open (string= (painted open) "DSumMBodyZ")))
      (check "a missing details-content attribute uses the attr() fallback"
             (and fallback (string= (painted fallback) "DAskmissMore")))
      (check "a closed details hides ::details-content generated text"
             (and shut (string= (painted shut) "DShut")))))
  (let* ((root (closure.engine:layout-html
                "<style>div::before { content: attr(data-mark) '. '; }</style>
                 <div id='mark' data-mark='3'>Three</div>"
                :width 200 :height 40
                :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "mark"))
         (text nil))
    (labels ((walk (node)
               (when node
                 (when (eq (closure.engine::box-kind node) :text)
                   (push (or (closure.engine::box-text node) "") text))
                 (dolist (child (closure.engine::box-children node))
                   (walk child)))))
      (walk box))
    (check "ordinary generated content still ignores attr()"
           (and box (string= (format nil "~{~A~}" (nreverse text)) ". Three")))))

(defun test-details-subgrid-display-contents ()
  (let* ((root (closure.engine:layout-html
                "<style>
                   .g { display:grid; grid: 20px 40px / 50px 80px; width:130px; }
                   details { display:grid; grid-template: subgrid / subgrid;
                             grid-area: 1 / 1 / 3 / 3; }
                   details[open]::details-content { display: contents; }
                   summary { display:block; grid-area: 1 / 1; }
                   .c { grid-area: 2 / 2; height: 10px; }
                 </style>
                 <div class='g' id='g'>
                   <details id='open' open>
                     <summary id='sum'>S</summary>
                     <div class='c' id='body'>C</div>
                   </details>
                 </div>
                 <div class='g' id='shutwrap'>
                   <details id='shut'>
                     <summary id='closed'>S</summary>
                     <div class='c' id='hidden'>C</div>
                   </details>
                 </div>"
                :width 200 :height 160
                :stylesheet "body{margin:0}"))
         (grid (closure.engine:find-box root "g"))
         (summary (closure.engine:find-box root "sum"))
         (body (closure.engine:find-box root "body"))
         (closed (closure.engine:find-box root "closed"))
         (hidden (closure.engine:find-box root "hidden")))
    (check "an open details subgrid places the summary on the first parent track"
           (and grid summary
                (~ (closure.engine:box-x summary) (closure.engine:box-x grid))
                (~ (closure.engine:box-y summary) (closure.engine:box-y grid))
                (~ (closure.engine:box-width summary) 50d0)))
    (check "display:contents lets the details body occupy the spanned parent track"
           (and grid body
                (~ (closure.engine:box-x body) (+ (closure.engine:box-x grid) 50d0))
                (~ (closure.engine:box-y body) (+ (closure.engine:box-y grid) 20d0))
                (~ (closure.engine:box-width body) 80d0)))
    (check "a closed details keeps the subgrid body out of layout"
           (and closed (null hidden))))
  (let* ((root (closure.engine:layout-html
                "<style>
                   html,body { margin:0; font:16px/1 monospace; }
                   .wrapper { display:grid; gap:0;
                              grid-template-columns: 150px 100px 150px 100px;
                              grid-template-rows: repeat(3,auto); }
                   .box { padding:20px; }
                   .a { grid-column: 1 / 3; }
                   .b { grid-column: 4; }
                   .c { grid-column: 1; grid-row: 2 / 4; }
                   .d { grid-column: 2 / 5; grid-row: 2 / 4;
                        display:grid; gap:20px; grid: subgrid / subgrid; }
                 </style>
                 <div class='wrapper'>
                   <div class='box a' id='a'>A</div>
                   <div class='box b'>B</div>
                   <div class='box c'>C</div>
                   <div class='box d' id='d'>
                     <div class='box' id='e'>E</div>
                     <div class='box'>F</div>
                     <div class='box'>G</div>
                     <div class='box' id='h'>H</div>
                     <div class='box'>I</div>
                   </div>
                 </div>"
                :width 800 :height 600
                :stylesheet "body{margin:0}"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (h (closure.engine:find-box root "h")))
    (check "a subgrid with a larger gap keeps the second row under the first"
           (and d e h
                (~ (closure.engine:box-height d) 172d0)
                (~ (closure.engine:box-y h)
                   (+ (closure.engine:box-y e) 76d0))))))

(defun test-details-flex-content-box ()
  (let* ((root (closure.engine:layout-html
                "<style>
                   details { display:flex; flex-direction:column; gap:20px; }
                   details::details-content { padding-top:8px; }
                 </style>
                 <details id='col' open>
                   <summary id='sum'>S</summary>
                   <div id='body'>C</div>
                 </details>
                 <details id='shut'>
                   <summary id='closed'>S</summary>
                   <div id='hidden'>C</div>
                 </details>"
                :width 400 :height 120
                :stylesheet "body{margin:0} div{margin:0}"))
         (summary (closure.engine:find-box root "sum"))
         (body (closure.engine:find-box root "body"))
         (closed (closure.engine:find-box root "closed"))
         (hidden (closure.engine:find-box root "hidden")))
    (check "a column flex details separates the summary from ::details-content by the gap"
           (and summary body
                (~ (closure.engine:box-y body)
                   (+ (closure.engine:box-y summary)
                      (closure.engine:box-height summary)
                      20d0 8d0)
                   2d0)))
    (check "a closed flex details keeps the content box out of layout"
           (and closed (null hidden))))
  (let* ((root (closure.engine:layout-html
                "<style>
                   details { display:flex; flex-direction:column; gap:12px; }
                   details::details-content { display:contents; }
                 </style>
                 <details id='flat' open>
                   <summary id='label'>S</summary>
                   <div id='item'>C</div>
                 </details>"
                :width 300 :height 80
                :stylesheet "body{margin:0} div{margin:0}"))
         (summary (closure.engine:find-box root "label"))
         (item (closure.engine:find-box root "item")))
    (check "display:contents lets the details body keep the column flex gap"
           (and summary item
                (~ (closure.engine:box-y item)
                   (+ (closure.engine:box-y summary)
                      (closure.engine:box-height summary)
                      12d0)
                   2d0)))))

(defun test-details-content-background ()
  (let* ((png "/tmp/closure-details-content-bg.png")
         (root (closure.engine:render-html
                "<style>
                   details::details-content { background: aqua; }
                 </style>
                 <details id='open' open>
                   <summary id='sum'>S</summary>
                   <div id='body'>C</div>
                 </details>
                 <details id='shut'>
                   <summary id='closed'>S</summary>
                   <div id='hidden'>C</div>
                 </details>"
                :width 200 :height 80
                :stylesheet "body{margin:0} div{margin:0}"
                :output png))
         (details (closure.engine:find-box root "open"))
         (body (closure.engine:find-box root "body"))
         (summary (closure.engine:find-box root "sum"))
         (closed (closure.engine:find-box root "closed"))
         (content (and details
                       (find "::details-content" (closure.engine::box-children details)
                             :key #'closure.engine::box-tag :test #'string=))))
    (check "an open details paints ::details-content behind its body"
           (and content body summary
                (equal (closure.engine:style-value content :background-color)
                       '(0d0 1d0 1d0 1d0))
                (~ (closure.engine:box-y body) (closure.engine:box-y content))))
    (multiple-value-bind (r g b)
        (png-rgb png
                 (round (+ (closure.engine:box-x body) 40d0))
                 (round (+ (closure.engine:box-y body) 4d0)))
      (check "the details content background is aqua"
             (and (< r 8) (> g 247) (> b 247))))
    (multiple-value-bind (r g b)
        (png-rgb png
                 (round (+ (closure.engine:box-x summary) 40d0))
                 (round (+ (closure.engine:box-y summary) 4d0)))
      (check "the summary row stays outside the details content background"
             (and (> r 247) (> g 247) (> b 247))))
    (when closed
      (multiple-value-bind (r g b)
          (png-rgb png
                   (round (+ (closure.engine:box-x closed) 40d0))
                   (round (+ (closure.engine:box-y closed)
                             (closure.engine:box-height closed)
                             4d0)))
        (check "a closed details does not paint a content background"
               (and (> r 247) (> g 247) (> b 247)))))))

(defun test-details-content-visibility ()
  (let* ((root (closure.engine:layout-html
                "<style>
                   details.reveal::details-content { content-visibility: visible; }
                   details.hide::details-content { content-visibility: hidden; }
                   details.own { content-visibility: visible; }
                 </style>
                 <details id='shown' class='reveal'>
                   <summary id='closed-sum'>S</summary>
                   <div id='shown-body'>C</div>
                 </details>
                 <details id='hidden' class='hide' open>
                   <summary id='open-sum'>S</summary>
                   <div id='hidden-body'>C</div>
                 </details>
                 <details id='own' class='own'>
                   <summary id='own-sum'>S</summary>
                   <div id='own-body'>C</div>
                 </details>"
                :width 400 :height 160
                :stylesheet "body{margin:0} div{margin:0}"))
         (shown (closure.engine:find-box root "shown"))
         (shown-body (closure.engine:find-box root "shown-body"))
         (closed-sum (closure.engine:find-box root "closed-sum"))
         (hidden (closure.engine:find-box root "hidden"))
         (hidden-body (closure.engine:find-box root "hidden-body"))
         (open-sum (closure.engine:find-box root "open-sum"))
         (own (closure.engine:find-box root "own"))
         (own-body (closure.engine:find-box root "own-body")))
    (check "content-visibility:visible reveals a closed details body"
           (and shown shown-body closed-sum
                (> (closure.engine:box-height shown)
                   (closure.engine:box-height closed-sum))))
    (check "a revealed closed details keeps the closed disclosure marker"
           (eq (closure.engine::box-marker closed-sum) :disclosure-closed))
    (check "content-visibility:hidden conceals an open details body"
           (and hidden open-sum (null hidden-body)
                (~ (closure.engine:box-height hidden)
                   (closure.engine:box-height open-sum)
                   2d0)))
    (check "content-visibility on the details element does not inherit into the body"
           (and own (null own-body)))))

(defun test-details-group-insertion ()
  (let ((root (closure.engine:layout-html
               "<div id=slot></div>
                <details name=faq open><summary id=current>Current</summary></details>
                <details name=FAQ open><summary id=other>Other</summary></details>
                <details name='' open><summary id=a>A</summary></details>
                <details name='' open><summary id=b>B</summary></details>
                <script>
                  document.getElementById('slot').innerHTML =
                    '<details name=faq open><summary id=added>Added</summary><div id=body>Body</div></details>';
                </script>"
               :width 400 :height 200)))
    (flet ((marker (id)
             (let ((box (closure.engine:find-box root id)))
               (and box (closure.engine::box-marker box)))))
      (check "inserting a group member earlier in the tree keeps the existing member open"
             (and (eq (marker "current") :disclosure-open)
                  (eq (marker "added") :disclosure-closed)
                  (null (closure.engine:find-box root "body"))))
      (check "details group names are case-sensitive and empty names do not group"
             (and (eq (marker "other") :disclosure-open)
                  (eq (marker "a") :disclosure-open)
                  (eq (marker "b") :disclosure-open))))))

(defun test-image-one-axis ()
  (let* ((png "/tmp/closure-one-axis.png")
         (html (format nil "<img id='badw' src='/tmp/closure-does-not-exist.png' width='40' alt='Hello'>
                         <img id='badh' src='/tmp/closure-does-not-exist.png' height='20' alt='Hello'>
                         <img id='ok' src='~A' width='40'>" png)))
    (write-solid-png png 20 10 0.2d0 0.4d0 0.8d0)
    (let* ((root (closure.engine:layout-html html :width 200 :height 40
                                            :stylesheet "body{margin:0}"))
           (badw (closure.engine:find-box root "badw"))
           (badh (closure.engine:find-box root "badh"))
           (ok (closure.engine:find-box root "ok")))
      (check "one-axis image boxes" (and badw badh ok))
      (check "a broken image with only a width has no height"
             (and badw (~ (closure.engine:box-width badw) 40d0)
                  (< (closure.engine:box-height badw) 1d0)))
      (check "a broken image with only a height has no width"
             (and badh (~ (closure.engine:box-height badh) 20d0)
                  (< (closure.engine:box-width badh) 1d0)))
      (check "a loaded image keeps its ratio"
             (and ok (~ (closure.engine:box-width ok) 40d0)
                  (~ (closure.engine:box-height ok) 20d0))))))

(defun test-image-alt ()
  (let* ((html "<img id='gone' src='/tmp/closure-does-not-exist.png' alt='missing'><img id='alt' alt='missing'>")
         (out "/tmp/closure-engine-alt.png")
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (gone (closure.engine:find-box root "gone"))
         (alt (closure.engine:find-box root "alt"))
         (adv (closure.engine::text-advance "missing" 16d0 "serif" :normal :normal)))
    (check "image alt boxes" (and gone alt))
    (check "a broken source collapses"
           (and gone
                (< (closure.engine:box-width gone) 1d0)
                (< (closure.engine:box-height gone) 1d0)))
    (check "an image with only alt leaves room for the broken-image icon"
           (and alt (~ (closure.engine:box-width alt) (+ adv 16d0) 1d0)
                (string= (closure.engine::box-text alt) "missing")))
    (let ((ink (closure.engine::count-ink out)))
      (format t "~&  alt ink pixels: ~D~%" ink)
      (check "alt text is painted" (> ink 10)))))

(defun test-image-alt-non-image-source ()
  (let* ((root (closure.engine:layout-html
                "<img id='label' src='data:text/plain,hello' alt='Map'>
                 <img id='empty' src='data:text/plain,hello' alt=''>"
                :width 300 :height 80
                :stylesheet "img{font-size:20px;line-height:28px} #label{padding:2px 3px}"))
         (label (closure.engine:find-box root "label"))
         (empty (closure.engine:find-box root "empty"))
         (adv (closure.engine::text-advance "Map" 20d0 "serif" :normal :normal)))
    (check "a non-image source sizes its alt using the styled font, line height and padding"
           (and label (~ (closure.engine:box-width label) (+ adv 6d0))
                (~ (closure.engine:box-height label) 32d0)))
    (check "empty alt reserves no text or icon space"
           (and empty (zerop (closure.engine:box-width empty))
                (zerop (closure.engine:box-height empty))))))

(defun test-br ()
  (let* ((html "<p id='p'>one<br>two</p>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0} p{margin:0}"))
         (one nil)
         (two nil))
    (labels ((walk (b)
               (when b
                 (when (eq (closure.engine::box-kind b) :text)
                   (cond
                     ((string= (or (closure.engine::box-text b) "") "one") (setf one b))
                     ((string= (or (closure.engine::box-text b) "") "two") (setf two b))))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "br splits the words" (and one two))
    (check "br puts the next word below"
           (and one two (> (closure.engine:box-y two) (+ (closure.engine:box-y one) 4d0))))
    (check "br starts the next line at the same edge"
           (and one two (~ (closure.engine:box-x two) (closure.engine:box-x one))))))

(defun test-br-tight-lines ()
  (let* ((root (closure.engine:layout-html
                "one<br><br>two" :width 200 :height 80
                :stylesheet "body{font-size:20px;line-height:12px}"))
         (ys (text-ys root))
         (one (cdr (assoc "one" ys :test #'string=)))
         (two (cdr (assoc "two" ys :test #'string=))))
    (check "consecutive br elements advance two line heights even when glyphs are taller"
           (and one two (= 24 (- two one))))))

(defun test-br-inline-block-alignment ()
  (let* ((root (closure.engine:layout-html
                "<span id=a>one<br>two</span><span id=b>three<br>four</span>"
                :width 200 :height 100
                :stylesheet "span{display:inline-block;width:80px;font-size:16px;line-height:30px}
                             #b{vertical-align:top}"))
         (ys (text-ys root)))
    (flet ((offset (word id)
             (- (cdr (assoc word ys :test #'string=))
                (closure.engine:box-y (closure.engine:find-box root id)))))
      (check "vertical-align positions the inline block, not the lines inside it"
             (and (= (offset "one" "a") (offset "three" "b"))
                  (= (offset "two" "a") (offset "four" "b"))
                  (= 30 (- (offset "four" "b") (offset "three" "b"))))))))

(defun test-image-alt-clip ()
  (let* ((html "<img id='gone' src='/tmp/closure-does-not-exist.png' alt='WWWWWWWWWWWW' width='24' height='16'>")
         (out "/tmp/closure-engine-alt-clip.png")
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (box (closure.engine:find-box root "gone")))
    (check "sized broken image" box)
    (check "html width keeps the box" (and box (~ (closure.engine:box-width box) 24d0)))
    (check "alt ink stays inside the box"
           (loop for y from 0 below 16
                 thereis (loop for x from 0 below 24
                               thereis (multiple-value-bind (r g b) (png-rgb out x y)
                                         (or (< r 250) (< g 250) (< b 250))))))
    (multiple-value-bind (r g b) (png-rgb out 40 8)
      (format t "~&  past alt pixel: ~D ~D ~D~%" r g b)
      (check "alt does not spill past the box" (and (> r 250) (> g 250) (> b 250))))))

(defun test-inline-image-middle ()
  (let ((png "/tmp/closure-inline-middle.png"))
    (write-solid-png png 8 8 0.1d0 0.2d0 0.8d0)
    (let* ((html (format nil "<p>Hi <img id='mid' src='~A' width='20' height='20' style='vertical-align:middle'> there</p>" png))
           (root (closure.engine:layout-html html :width 300 :height 80
                                            :stylesheet "body{margin:0;font-size:16px}"))
           (pic (closure.engine:find-box root "mid"))
           (hi nil))
      (labels ((walk (b)
                 (when b
                   (when (and (eq (closure.engine::box-kind b) :text)
                              (string= (or (closure.engine::box-text b) "") "Hi"))
                     (setf hi b))
                   (dolist (c (closure.engine::box-children b)) (walk c)))))
        (walk root))
      (check "middle image" (and pic hi))
      (when (and pic hi)
        (let* ((baseline (+ (closure.engine:box-y hi) (closure.engine::box-baseline hi)))
               (center (+ (closure.engine:box-y pic) (/ (closure.engine:box-height pic) 2d0))))
          (format t "~&  image center ~,1F baseline ~,1F~%" center baseline)
          (check "middle centers above the baseline"
                 (~ (- baseline center) 4d0)))))))

(defun test-inline-layout ()
  (let* ((wrap (closure.engine:layout-html
                "<div id='w' style='width:20px'>hello world</div>"
                :width 200 :height 80 :stylesheet "body{margin:0}"))
         (nowrap (closure.engine:layout-html
                  "<div id='n' style='width:20px;white-space:nowrap'>hello world</div>"
                  :width 200 :height 80 :stylesheet "body{margin:0}"))
         (pre (closure.engine:layout-html
               "<div id='p' style='white-space:pre'>a
b</div>"
               :width 200 :height 80 :stylesheet "body{margin:0}"))
         (super (closure.engine:layout-html
                 "<div id='s'>A<span style='vertical-align:super'>2</span></div>"
                 :width 200 :height 80 :stylesheet "body{margin:0}"))
         (w (closure.engine:find-box wrap "w"))
         (n (closure.engine:find-box nowrap "n"))
         (p (closure.engine:find-box pre "p"))
         (ys (text-ys super))
         (ay (cdr (assoc "A" ys :test #'string=)))
         (two (cdr (assoc "2" ys :test #'string=))))
    (check "wrap box" w)
    (check "words wrap" (and w (> (closure.engine:box-height w) 30d0)))
    (check "nowrap stays one line" (and n (< (closure.engine:box-height n) 28d0)))
    (check "pre keeps the newline" (and p (> (closure.engine:box-height p) 30d0)))
    (check "super is above the baseline"
           (and ay two (< two ay)))))

(defun test-sub-sup ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>A<sup id='up'>2</sup><sub id='down'>2</sub></p>"
                :width 200 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (p (closure.engine:find-box root "p"))
         (ay (cdr (assoc "A" (text-ys root) :test #'string=)))
         (up (closure.engine:find-box root "up"))
         (down (closure.engine:find-box root "down")))
    (format t "~&  sub offset ~A~%" (and p down (- (closure.engine:box-y down) (closure.engine:box-y p))))
    (check "sup and sub boxes" (and up down ay p))
    (check "sup sits above the baseline"
           (and up ay (< (closure.engine:box-y up) ay)))
    (check "sub sits below the baseline"
           (and down ay (> (closure.engine:box-y down) ay)))
    (check "the subscript is lowered by size/5 plus a pixel"
           (and p down (~ (- (closure.engine:box-y down) (closure.engine:box-y p)) 10.52d0 0.05d0)))
    (check "the subscript line matches a browser"
           (and p (~ (closure.engine:box-height p) 26.52d0 0.02d0)))))

(defun test-mark ()
  (let* ((html "<mark id='m'>O</mark><mark><b id='b'>O</b></mark><span id='p'>O</span>")
         (out "/tmp/closure-engine-mark.png")
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (marked (closure.engine:find-box root "m"))
         (nested (closure.engine:find-box root "b"))
         (plain (closure.engine:find-box root "p")))
    (labels ((yellow (box)
               (when box
                 (let ((x (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0))))
                       (y (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    -7))))
                   (multiple-value-bind (r g b) (png-rgb out x y)
                     (and (> r 220) (> g 220) (< b 40)))))))
      (check "mark boxes" (and marked nested plain))
      (format t "~&  mark: ~A nested: ~A plain: ~A~%"
              (yellow marked) (yellow nested) (yellow plain))
      (check "mark paints yellow behind the text" (yellow marked))
      (check "mark paints yellow behind nested text" (yellow nested))
      (check "plain text has no highlight" (not (yellow plain))))))

(defun test-line-through ()
  (let* ((html "<s id='s'>O</s><del id='d'>O</del><span id='p'>O</span>")
         (out "/tmp/closure-engine-strike.png")
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (struck (closure.engine:find-box root "s"))
         (deleted (closure.engine:find-box root "d"))
         (plain (closure.engine:find-box root "p")))
    (labels ((dark (box dy)
               (when box
                 (let ((x (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0))))
                       (y (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    dy))))
                   (and (<= 0 y 39)
                        (multiple-value-bind (r g b) (png-rgb out x y)
                          (< (+ r g b) 500)))))))
      (check "strike boxes" (and struck deleted plain))
      (format t "~&  strike s: ~A del: ~A plain: ~A~%"
              (dark struck -5) (dark deleted -5) (dark plain -5))
      (check "s draws a line through the text" (dark struck -5))
      (check "del draws a line through the text" (dark deleted -5))
      (check "plain letter is not struck" (not (dark plain -5))))))

(defun test-list-markers ()
  (let* ((html "<!DOCTYPE html><ol><li id='a'>One</li><li id='b'>Two</li></ol>
                <ul><li id='c'>Dot</li><li id='d'>Dot</li></ul>")
         (out "/tmp/closure-engine-lists.png")
         (root (closure.engine:render-html html :width 220 :height 160 :output out
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d")))
    (check "ordered markers" (and a b
                                  (string= (closure.engine::box-marker a) "1.")
                                  (string= (closure.engine::box-marker b) "2.")))
    (check "bullet marker" (and c d
                                (eq (closure.engine::box-marker c) :disc)
                                (eq (closure.engine::box-marker d) :disc)))
    (labels ((ink (box dx dy)
               (when box
                 (let ((x (floor (+ (closure.engine:box-x box) dx)))
                       (y (floor (+ (closure.engine:box-y box) dy))))
                   (and (<= 0 x 219) (<= 0 y 159)
                        (multiple-value-bind (r g b) (png-rgb out x y)
                          (< (+ r g b) 600))))))
             (mask (box)
               (loop for dy from 2 below 16
                     nconc (loop for dx from -22 below -4
                                 collect (if (ink box dx dy) 1 0)))))
      (let ((ma (mask a)) (mb (mask b)) (mc (mask c)) (md (mask d)))
        (format t "~&  list ink a ~D b ~D c ~D~%"
                (reduce #'+ ma) (reduce #'+ mb) (reduce #'+ mc))
        (check "ordered numbers are painted" (and (some #'plusp ma) (some #'plusp mb)))
        (check "item numbers differ" (not (equal ma mb)))
        (check "bullets are painted" (and (some #'plusp mc) (some #'plusp md)))
        (check "bullets match each other"
               (< (abs (- (reduce #'+ mc) (reduce #'+ md))) 12))
        (check "a number is not a bullet" (not (equal ma mc)))))))

(defun test-small ()
  (let* ((root (closure.engine:layout-html
                "<p>A<small id='s'>wide</small><span id='n'>wide</span></p>"
                :width 300 :height 40
                :stylesheet "body{margin:0} p{margin:0;font-size:16px}"))
         (small (closure.engine:find-box root "s"))
         (normal (closure.engine:find-box root "n")))
    (check "small and normal words" (and small normal))
    (check "small is narrower than the same word"
           (and small normal
                (< (closure.engine:box-width small) (closure.engine:box-width normal))))
    (check "small uses a smaller font"
           (and small
                (~ (closure.engine::computed-font-size (closure.engine::box-style small))
                   (/ 16d0 1.2d0))))
    (check "small text is 15px tall"
           (and small (~ (closure.engine:box-height small) 15d0)))))

(defun test-big ()
  (let* ((root (closure.engine:layout-html
                "<p>A<big id='b'>wide</big><span id='n'>wide</span></p>"
                :width 400 :height 40
                :stylesheet "body{margin:0} p{margin:0;font-size:16px}"))
         (big (closure.engine:find-box root "b"))
         (normal (closure.engine:find-box root "n")))
    (check "big and normal words" (and big normal))
    (check "big is wider than the same word"
           (and big normal
                (> (closure.engine:box-width big) (closure.engine:box-width normal))))
    (check "big uses a larger font"
           (and big
                (~ (closure.engine::computed-font-size (closure.engine::box-style big))
                   (* 16d0 1.2d0))))))

(defun test-u-ins ()
  (let* ((html "<u id='u'>O</u><ins id='i'>O</ins><span id='p'>O</span>")
         (out "/tmp/closure-engine-u.png")
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (under (closure.engine:find-box root "u"))
         (inserted (closure.engine:find-box root "i"))
         (plain (closure.engine:find-box root "p")))
    (labels ((dark (box dy)
               (when box
                 (let ((x (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0))))
                       (y (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    dy))))
                   (and (<= 0 y 39)
                        (multiple-value-bind (r g b) (png-rgb out x y)
                          (< (+ r g b) 500)))))))
      (check "underline boxes" (and under inserted plain))
      (format t "~&  underline u: ~A ins: ~A plain: ~A~%"
              (dark under 2) (dark inserted 2) (dark plain 2))
      (check "u underlines its text" (dark under 2))
      (check "ins underlines its text" (dark inserted 2))
      (check "plain text is not underlined" (not (dark plain 2))))))

(defun test-overline ()
  (let* ((html "<span id='o' style='text-decoration:overline'>x</span><span id='p'>x</span>")
         (out "/tmp/closure-engine-overline.png")
         (root (closure.engine:render-html html :width 120 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (over (closure.engine:find-box root "o"))
         (plain (closure.engine:find-box root "p")))
    (labels ((at (box dy)
               (when box
                 (png-rgb out
                          (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0)))
                          (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    dy))))))
      (check "overline boxes" (and over plain))
      (let* ((ascent (round (closure.engine::font-ascent
                             16d0
                             (closure.engine::computed-font-family
                              (closure.engine::box-style over))
                             :normal :normal)))
             (sample (- 1 ascent)))
          (multiple-value-bind (r g b) (at over sample)
            (format t "~&  overline: ~D ~D ~D at ~D~%" r g b sample)
            (check "overline draws above the text" (and (< r 80) (< g 80) (< b 80))))
          (multiple-value-bind (r g b) (at plain sample)
            (format t "~&  plain above: ~D ~D ~D~%" r g b)
            (check "plain text has no overline" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-underline-and-overline ()
  (let* ((html "<span id='b' style='text-decoration:underline overline'>x</span><span id='p'>x</span>")
         (out "/tmp/closure-engine-both-lines.png")
         (root (closure.engine:render-html html :width 120 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (both (closure.engine:find-box root "b"))
         (plain (closure.engine:find-box root "p")))
    (labels ((at (box dy)
               (when box
                 (png-rgb out
                          (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0)))
                          (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    dy))))))
      (check "both decoration boxes" (and both plain))
      (let* ((ascent (round (closure.engine::font-ascent
                             16d0
                             (closure.engine::computed-font-family
                              (closure.engine::box-style both))
                             :normal :normal)))
             (above (- 1 ascent)))
        (multiple-value-bind (r g b) (at both above)
          (format t "~&  both overline: ~D ~D ~D~%" r g b)
          (check "both decorations draw the overline" (and (< r 80) (< g 80) (< b 80))))
        (multiple-value-bind (r g b) (at both 2)
          (format t "~&  both underline: ~D ~D ~D~%" r g b)
          (check "both decorations draw the underline" (and (< r 80) (< g 80) (< b 80))))
        (multiple-value-bind (r g b) (at plain above)
          (format t "~&  plain above both: ~D ~D ~D~%" r g b)
          (check "plain text has neither line above" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at plain 2)
          (format t "~&  plain below both: ~D ~D ~D~%" r g b)
          (check "plain text has neither line below" (and (> r 240) (> g 240) (> b 240))))))))

(defun test-underline-and-line-through ()
  (let* ((html "<span id='b' style='text-decoration:underline line-through'>O</span><span id='p'>O</span>")
         (out "/tmp/closure-engine-under-strike.png")
         (root (closure.engine:render-html html :width 120 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (both (closure.engine:find-box root "b"))
         (plain (closure.engine:find-box root "p")))
    (labels ((dark (box dy)
               (when box
                 (let ((x (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0))))
                       (y (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    dy))))
                   (multiple-value-bind (r g b) (png-rgb out x y)
                     (and (< (+ r g b) 500)))))))
      (check "underline and strike boxes" (and both plain))
      (format t "~&  under+strike line ~A under ~A plain-line ~A plain-under ~A~%"
              (dark both -5) (dark both 2) (dark plain -5) (dark plain 2))
      (check "the line through the text is drawn" (dark both -5))
      (check "the underline is drawn" (dark both 2))
      (check "plain text is not struck" (not (dark plain -5)))
      (check "plain text is not underlined" (not (dark plain 2))))))

(defun test-text-decoration-color ()
  (let* ((html "<span id='u' style='text-decoration:underline;text-decoration-color:#cc0000'>O</span>")
         (out "/tmp/closure-engine-deco-color.png")
         (root (closure.engine:render-html html :width 80 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (box (closure.engine:find-box root "u"))
         (red nil)
         (black nil))
    (check "colored decoration box" box)
    (loop for y from 0 below 40 do
      (loop for x from 0 below 80 do
        (multiple-value-bind (r g b) (png-rgb out x y)
          (cond ((and (> r 180) (< g 80) (< b 80)) (push y red))
                ((and (< r 40) (< g 40) (< b 40)) (push y black))))))
    (format t "~&  decoration red ~D black ~D~%" (length red) (length black))
    (check "the decoration is red" red)
    (check "the glyph stays black" black)
    (when (and red black)
      (format t "~&  red y ~D black y ~D~%" (reduce #'min red) (reduce #'min black))
      (check "the red line sits below the glyph" (> (reduce #'min red) (reduce #'min black))))))

(defun test-text-underline-offset ()
  (let* ((html "<u id='a'>O</u><u id='b' style='text-underline-offset:6px'>O</u>")
         (out "/tmp/closure-engine-underline-offset.png")
         (root (closure.engine:render-html html :width 120 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (plain (closure.engine:find-box root "a"))
         (moved (closure.engine:find-box root "b")))
    (labels ((dark (box dy)
               (when box
                 (let ((x (floor (+ (closure.engine:box-x box)
                                    (/ (closure.engine:box-width box) 2d0))))
                       (y (floor (+ (closure.engine:box-y box)
                                    (closure.engine::box-baseline box)
                                    dy))))
                   (and (<= 0 y 39)
                        (multiple-value-bind (r g b) (png-rgb out x y)
                          (< (+ r g b) 500)))))))
      (check "offset underline boxes" (and plain moved))
      (format t "~&  default at 2 ~A at 8 ~A offset at 2 ~A at 8 ~A~%"
              (dark plain 2) (dark plain 8) (dark moved 2) (dark moved 8))
      (check "the default underline stays near the baseline" (dark plain 2))
      (check "the default underline is not far below" (not (dark plain 8)))
      (check "the offset underline leaves the default place" (not (dark moved 2)))
      (check "the offset underline sits further below" (dark moved 8)))))

(defun test-text-decoration-thickness ()
  (let* ((html "<u id='thin'>O</u><u id='thick' style='text-decoration-thickness:4px'>O</u>")
         (out "/tmp/closure-engine-deco-thick.png")
         (root (closure.engine:render-html html :width 120 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (thin (closure.engine:find-box root "thin"))
         (thick (closure.engine:find-box root "thick")))
    (labels ((rows (box)
               (loop for dy from 0 to 8
                     count (and box
                                (let ((x (floor (+ (closure.engine:box-x box)
                                                   (/ (closure.engine:box-width box) 2d0))))
                                      (y (floor (+ (closure.engine:box-y box)
                                                   (closure.engine::box-baseline box)
                                                   dy))))
                                  (and (<= 0 y 39)
                                       (multiple-value-bind (r g b) (png-rgb out x y)
                                         (< (+ r g b) 500))))))))
      (check "thickness boxes" (and thin thick))
      (let ((a (rows thin))
            (b (rows thick)))
        (format t "~&  thin rows ~D thick rows ~D~%" a b)
        (check "the default line is a hairline" (and (>= a 1) (<= a 2)))
        (check "a 4px decoration covers more rows" (> b a))))))

(defun test-text-decoration-dashed ()
  (let* ((html "<u id='solid'>MMMMMMMMMM</u><u id='dash' style='text-decoration-style:dashed'>MMMMMMMMMM</u>")
         (out "/tmp/closure-engine-deco-dash.png")
         (root (closure.engine:render-html html :width 400 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (solid (closure.engine:find-box root "solid"))
         (dash (closure.engine:find-box root "dash")))
    (labels ((along (box)
               (let ((dark 0) (light 0)
                     (y (floor (+ (closure.engine:box-y box)
                                  (closure.engine::box-baseline box) 2)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box) (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (if (< (+ r g b) 500) (incf dark) (incf light))))
                 (values dark light))))
      (check "dashed decoration boxes" (and solid dash))
      (multiple-value-bind (sd sl) (along solid)
        (multiple-value-bind (dd dl) (along dash)
          (format t "~&  solid dark ~D light ~D dash dark ~D light ~D~%" sd sl dd dl)
          (check "a solid underline is continuous" (and (> sd 8) (< sl 3)))
          (check "a dashed underline has gaps" (and (> dd 3) (> dl 3)))
          (check "a dashed underline has less ink than a solid one" (< dd sd)))))))

(defun test-text-decoration-wavy ()
  (let* ((html "<u id='solid'>MMMMMMMMMM</u><u id='wavy' style='text-decoration-style:wavy'>MMMMMMMMMM</u>")
         (out "/tmp/closure-engine-deco-wavy.png")
         (root (closure.engine:render-html html :width 400 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (solid (closure.engine:find-box root "solid"))
         (wavy (closure.engine:find-box root "wavy")))
    (labels ((row-dark (box dy)
               (let ((dark 0)
                     (y (floor (+ (closure.engine:box-y box)
                                  (closure.engine::box-baseline box) dy)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box)
                                   (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (when (< (+ r g b) 500) (incf dark))))
                 dark)))
      (check "wavy decoration boxes" (and solid wavy))
      (let ((solid-mid (row-dark solid 2))
            (solid-low (row-dark solid 6))
            (wavy-mid (row-dark wavy 2))
            (wavy-low (row-dark wavy 6)))
        (format t "~&  solid mid ~D low ~D wavy mid ~D low ~D~%"
                solid-mid solid-low wavy-mid wavy-low)
        (check "a solid underline stays on its row" (and (> solid-mid 8) (< solid-low 3)))
        (check "a wavy underline leaves the center row" (and (> wavy-mid 3) (< wavy-mid solid-mid)))
        (check "a wavy underline dips below the solid line" (> wavy-low 3))))))

(defun test-text-decoration-double ()
  (let* ((html "<u id='solid'>MMMMMMMMMM</u><u id='dbl' style='text-decoration-style:double'>MMMMMMMMMM</u>")
         (out "/tmp/closure-engine-deco-double.png")
         (root (closure.engine:render-html html :width 400 :height 48 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (solid (closure.engine:find-box root "solid"))
         (dbl (closure.engine:find-box root "dbl")))
    (labels ((row-dark (box dy)
               (let ((dark 0)
                     (y (floor (+ (closure.engine:box-y box)
                                  (closure.engine::box-baseline box) dy)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box)
                                   (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (when (< (+ r g b) 500) (incf dark))))
                 dark)))
      (check "double decoration boxes" (and solid dbl))
      (let ((solid-a (row-dark solid 2))
            (solid-b (row-dark solid 6))
            (double-a (row-dark dbl 2))
            (double-gap (row-dark dbl 4))
            (double-b (row-dark dbl 6)))
        (format t "~&  solid ~D/~D double ~D gap ~D second ~D~%"
                solid-a solid-b double-a double-gap double-b)
        (check "a solid underline is a single line" (and (> solid-a 8) (< solid-b 3)))
        (check "a double underline paints the first line" (> double-a 8))
        (check "a double underline paints a second line" (> double-b 8))
        (check "a gap separates the two underlines" (< double-gap 3))))))

(defun test-text-decoration-dotted ()
  (let* ((html "<u id='solid'>MMMMMMMMMM</u><u id='dot' style='text-decoration-style:dotted'>MMMMMMMMMM</u>")
         (out "/tmp/closure-engine-deco-dot.png")
         (root (closure.engine:render-html html :width 400 :height 40 :output out
                                          :stylesheet "body{margin:0;font-size:16px}"))
         (solid (closure.engine:find-box root "solid"))
         (dot (closure.engine:find-box root "dot")))
    (labels ((along (box)
               (let ((dark 0) (light 0)
                     (y (floor (+ (closure.engine:box-y box)
                                  (closure.engine::box-baseline box) 2)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box)
                                   (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (if (< (+ r g b) 500) (incf dark) (incf light))))
                 (values dark light))))
      (check "dotted decoration boxes" (and solid dot))
      (multiple-value-bind (sd sl) (along solid)
        (multiple-value-bind (dd dl) (along dot)
          (format t "~&  solid dark ~D light ~D dot dark ~D light ~D~%" sd sl dd dl)
          (check "a solid underline is continuous" (and (> sd 8) (< sl 3)))
          (check "a dotted underline has gaps" (and (> dd 3) (> dl 3)))
          (check "a dotted underline has less ink than a solid one" (< dd sd)))))))

(defun test-outline ()
  (let* ((html "<div id='a' style='margin-top:8px;width:40px;height:20px;outline:4px solid #cc0000'></div>
                <div id='b' style='width:40px;height:10px;background:#000'></div>")
         (out "/tmp/closure-engine-outline.png")
         (root (closure.engine:render-html html :width 80 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a"))
         (next (closure.engine:find-box root "b")))
    (check "outline box" (and box next))
    (check "outline does not change the width"
           (and box (~ (closure.engine:box-width box) 40d0)))
    (check "outline does not change the height"
           (and box (~ (closure.engine:box-height box) 20d0)))
    (check "outline does not push the next box"
           (and box next (~ (closure.engine:box-y next)
                            (+ (closure.engine:box-y box) (closure.engine:box-height box)))))
    (when box
      (multiple-value-bind (r g b)
          (png-rgb out 8 (floor (- (closure.engine:box-y box) 2d0)))
        (format t "~&  outline pixel: ~D ~D ~D~%" r g b)
        (check "outline is painted outside the box"
               (and (> r 180) (< g 40) (< b 40)))))))

(defun test-outline-dashed ()
  (let* ((html "<div id='solid' style='margin:8px;width:80px;height:20px;outline:4px solid #cc0000'></div>
                <div id='dash' style='margin:8px;width:80px;height:20px;outline:4px dashed #cc0000'></div>")
         (out "/tmp/closure-engine-outline-dash.png")
         (root (closure.engine:render-html html :width 120 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (solid (closure.engine:find-box root "solid"))
         (dash (closure.engine:find-box root "dash")))
    (labels ((along (box)
               (let ((red 0) (gap 0)
                     (y (floor (- (closure.engine:box-y box) 2d0)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box)
                                   (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (if (and (> r 180) (< g 80) (< b 80))
                                (incf red)
                                (incf gap))))
                 (values red gap))))
      (check "dashed outline boxes" (and solid dash))
      (check "a dashed outline does not change the width"
             (and dash (~ (closure.engine:box-width dash) 80d0)))
      (multiple-value-bind (sr sg) (along solid)
        (multiple-value-bind (dr dg) (along dash)
          (format t "~&  solid red ~D gap ~D dash red ~D gap ~D~%" sr sg dr dg)
          (check "a solid outline is continuous" (and (> sr 40) (< sg 3)))
          (check "a dashed outline has gaps" (and (> dr 8) (> dg 8)))
          (check "a dashed outline has less ink than a solid one" (< dr sr)))))))

(defun test-outline-dotted ()
  (let* ((html "<div id='solid' style='margin:8px;width:80px;height:20px;outline:4px solid #cc0000'></div>
                <div id='dot' style='margin:8px;width:80px;height:20px;outline:4px dotted #cc0000'></div>")
         (out "/tmp/closure-engine-outline-dot.png")
         (root (closure.engine:render-html html :width 120 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (solid (closure.engine:find-box root "solid"))
         (dot (closure.engine:find-box root "dot")))
    (labels ((along (box)
               (let ((red 0) (gap 0)
                     (y (floor (- (closure.engine:box-y box) 2d0)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box)
                                   (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (if (and (> r 180) (< g 80) (< b 80))
                                (incf red)
                                (incf gap))))
                 (values red gap))))
      (check "dotted outline boxes" (and solid dot))
      (check "a dotted outline does not change the width"
             (and dot (~ (closure.engine:box-width dot) 80d0)))
      (multiple-value-bind (sr sg) (along solid)
        (multiple-value-bind (dr dg) (along dot)
          (format t "~&  solid red ~D gap ~D dot red ~D gap ~D~%" sr sg dr dg)
          (check "a solid outline is continuous" (and (> sr 40) (< sg 3)))
          (check "a dotted outline has gaps" (and (> dr 8) (> dg 8)))
          (check "a dotted outline has less ink than a solid one" (< dr sr)))))))

(defun test-outline-double ()
  (let* ((html "<div id='solid' style='margin:16px;width:80px;height:20px;outline:6px solid #cc0000'></div>
                <div id='dbl' style='margin:16px;width:80px;height:20px;outline:6px double #cc0000'></div>")
         (out "/tmp/closure-engine-outline-double.png")
         (root (closure.engine:render-html html :width 120 :height 120 :output out
                                          :stylesheet "body{margin:0}"))
         (solid (closure.engine:find-box root "solid"))
         (dbl (closure.engine:find-box root "dbl")))
    (labels ((reds (box dy)
               (let ((red 0)
                     (y (floor (+ (closure.engine:box-y box) dy)))
                     (x0 (round (closure.engine:box-x box)))
                     (x1 (round (+ (closure.engine:box-x box)
                                   (closure.engine:box-width box)))))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (when (and (> r 180) (< g 80) (< b 80))
                              (incf red))))
                 red)))
      (check "double outline boxes" (and solid dbl))
      (check "a double outline does not change the width"
             (and dbl (~ (closure.engine:box-width dbl) 80d0)))
      (let ((solid-near (reds solid -1))
            (solid-mid (reds solid -3))
            (solid-far (reds solid -5))
            (dbl-near (reds dbl -1))
            (dbl-mid (reds dbl -3))
            (dbl-far (reds dbl -5)))
        (format t "~&  solid ~D/~D/~D double ~D gap ~D outer ~D~%"
                solid-near solid-mid solid-far dbl-near dbl-mid dbl-far)
        (check "a solid outline fills its band" (and (> solid-near 40) (> solid-mid 40) (> solid-far 40)))
        (check "a double outline paints the inner line" (> dbl-near 40))
        (check "a double outline paints the outer line" (> dbl-far 40))
        (check "a gap separates the two outlines" (< dbl-mid 8))))))

(defun test-border-double ()
  (let* ((html "<div id='solid' style='margin:8px;width:80px;height:20px;border:6px solid #cc0000'></div>
                <div id='dbl' style='margin:8px;width:80px;height:20px;border:6px double #cc0000'></div>")
         (out "/tmp/closure-engine-border-double.png")
         (root (closure.engine:render-html html :width 140 :height 120 :output out
                                          :stylesheet "body{margin:0}"))
         (solid (closure.engine:find-box root "solid"))
         (dbl (closure.engine:find-box root "dbl")))
    (labels ((reds (box dy)
               (let ((red 0)
                     (y (floor (+ (closure.engine:box-y box) dy)))
                     (x0 (+ (round (closure.engine:box-x box)) 12))
                     (x1 (- (round (+ (closure.engine:box-x box)
                                      (closure.engine:box-width box)))
                            12)))
                 (loop for x from x0 below x1
                       do (multiple-value-bind (r g b) (png-rgb out x y)
                            (when (and (> r 180) (< g 80) (< b 80))
                              (incf red))))
                 red)))
      (check "double border boxes" (and solid dbl))
      (check "a double border keeps the same box width"
             (and solid dbl
                  (~ (closure.engine:box-width solid) (closure.engine:box-width dbl))))
      (let ((solid-outer (reds solid 1))
            (solid-mid (reds solid 3))
            (solid-inner (reds solid 5))
            (dbl-outer (reds dbl 1))
            (dbl-mid (reds dbl 3))
            (dbl-inner (reds dbl 5)))
        (format t "~&  solid ~D/~D/~D double ~D gap ~D inner ~D~%"
                solid-outer solid-mid solid-inner dbl-outer dbl-mid dbl-inner)
        (check "a solid border fills its band" (and (> solid-outer 40) (> solid-mid 40) (> solid-inner 40)))
        (check "a double border paints the outer edge" (> dbl-outer 40))
        (check "a double border paints the inner edge" (> dbl-inner 40))
        (check "a gap separates the two border edges" (< dbl-mid 8))))))

(defun test-border-groove ()
  (let* ((html "<div id='g' style='margin:8px;width:40px;height:20px;border:6px groove #808080'></div>")
         (out "/tmp/closure-engine-border-groove.png")
         (root (closure.engine:render-html html :width 80 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "g")))
    (labels ((at (x y)
               (multiple-value-bind (r g b) (png-rgb out x y)
                 (format t "~&  ~D,~D ~D ~D ~D~%" x y r g b)
                 (+ r g b))))
      (check "groove border box" box)
      (when box
        (let* ((x (round (closure.engine:box-x box)))
               (y (round (closure.engine:box-y box)))
               (w (round (closure.engine:box-width box)))
               (h (round (closure.engine:box-height box)))
               (top (at (+ x (floor w 2)) (+ y 1)))
               (bottom (at (+ x (floor w 2)) (+ y h -2)))
               (left (at (+ x 1) (+ y (floor h 2))))
               (right (at (+ x w -2) (+ y (floor h 2)))))
          (format t "~&  groove top ~D bottom ~D left ~D right ~D~%" top bottom left right)
          (check "the top edge is darker than the bottom" (< top bottom))
          (check "the left edge is darker than the right" (< left right)))))))

(defun test-border-ridge ()
  (let* ((html "<div id='r' style='margin:8px;width:40px;height:20px;border:6px ridge #808080'></div>")
         (out "/tmp/closure-engine-border-ridge.png")
         (root (closure.engine:render-html html :width 80 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "r")))
    (labels ((at (x y)
               (multiple-value-bind (r g b) (png-rgb out x y)
                 (+ r g b))))
      (check "ridge border box" box)
      (when box
        (let* ((x (round (closure.engine:box-x box)))
               (y (round (closure.engine:box-y box)))
               (w (round (closure.engine:box-width box)))
               (h (round (closure.engine:box-height box)))
               (top (at (+ x (floor w 2)) (+ y 1)))
               (bottom (at (+ x (floor w 2)) (+ y h -2)))
               (left (at (+ x 1) (+ y (floor h 2))))
               (right (at (+ x w -2) (+ y (floor h 2)))))
          (format t "~&  ridge top ~D bottom ~D left ~D right ~D~%" top bottom left right)
          (check "the top edge is lighter than the bottom" (> top bottom))
          (check "the left edge is lighter than the right" (> left right)))))))

(defun test-border-inset ()
  (let* ((html "<div id='n' style='margin:8px;width:40px;height:20px;border:6px inset #808080'></div>")
         (out "/tmp/closure-engine-border-inset.png")
         (root (closure.engine:render-html html :width 80 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "n")))
    (labels ((at (x y)
               (multiple-value-bind (r g b) (png-rgb out x y)
                 (+ r g b))))
      (check "inset border box" box)
      (when box
        (let* ((x (round (closure.engine:box-x box)))
               (y (round (closure.engine:box-y box)))
               (w (round (closure.engine:box-width box)))
               (h (round (closure.engine:box-height box)))
               (top (at (+ x (floor w 2)) (+ y 1)))
               (bottom (at (+ x (floor w 2)) (+ y h -2)))
               (left (at (+ x 1) (+ y (floor h 2))))
               (right (at (+ x w -2) (+ y (floor h 2)))))
          (format t "~&  inset top ~D bottom ~D left ~D right ~D~%" top bottom left right)
          (check "the top edge is darker than the bottom" (< top bottom))
          (check "the left edge is darker than the right" (< left right)))))))

(defun test-border-outset ()
  (let* ((html "<div id='o' style='margin:8px;width:40px;height:20px;border:6px outset #808080'></div>")
         (out "/tmp/closure-engine-border-outset.png")
         (root (closure.engine:render-html html :width 80 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "o")))
    (labels ((at (x y)
               (multiple-value-bind (r g b) (png-rgb out x y)
                 (+ r g b))))
      (check "outset border box" box)
      (when box
        (let* ((x (round (closure.engine:box-x box)))
               (y (round (closure.engine:box-y box)))
               (w (round (closure.engine:box-width box)))
               (h (round (closure.engine:box-height box)))
               (top (at (+ x (floor w 2)) (+ y 1)))
               (bottom (at (+ x (floor w 2)) (+ y h -2)))
               (left (at (+ x 1) (+ y (floor h 2))))
               (right (at (+ x w -2) (+ y (floor h 2)))))
          (format t "~&  outset top ~D bottom ~D left ~D right ~D~%" top bottom left right)
          (check "the top edge is lighter than the bottom" (> top bottom))
          (check "the left edge is lighter than the right" (> left right)))))))

(defun test-float-left ()
  (let ((png "/tmp/closure-float-left.png"))
    (write-solid-png png 20 20 0.2d0 0.4d0 0.8d0)
    (let* ((html (format nil "<img id='pic' src='~A' style='float:left' width='20' height='20'>Hi" png))
           (root (closure.engine:layout-html html :width 200 :height 40
                                            :stylesheet "body{margin:0}"))
           (pic (closure.engine:find-box root "pic"))
           (hi nil))
      (labels ((walk (b)
                 (when b
                   (when (and (eq (closure.engine::box-kind b) :text)
                              (string= (or (closure.engine::box-text b) "") "Hi"))
                     (setf hi b))
                   (dolist (c (closure.engine::box-children b)) (walk c)))))
        (walk root))
      (check "floated image" (and pic hi))
      (check "float sits at the left"
             (and pic (~ (closure.engine:box-x pic) 0d0)))
      (check "text starts to the right of the float"
             (and pic hi (>= (closure.engine:box-x hi)
                             (+ (closure.engine:box-x pic) (closure.engine:box-width pic) -0.5d0))))
      (check "text stays beside the float"
             (and pic hi (< (closure.engine:box-y hi)
                            (+ (closure.engine:box-y pic) (closure.engine:box-height pic))))))))

(defun test-float-right ()
  (let ((png "/tmp/closure-float-right.png"))
    (write-solid-png png 40 20 0.8d0 0.2d0 0.2d0)
    (let* ((html (format nil "<div id='box' style='width:200px'><img id='pic' src='~A' style='float:right' width='40' height='20'>Hi</div>" png))
           (root (closure.engine:layout-html html :width 240 :height 40
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "box"))
           (pic (closure.engine:find-box root "pic"))
           (hi nil))
      (labels ((walk (b)
                 (when b
                   (when (and (eq (closure.engine::box-kind b) :text)
                              (string= (or (closure.engine::box-text b) "") "Hi"))
                     (setf hi b))
                   (dolist (c (closure.engine::box-children b)) (walk c)))))
        (walk root))
      (check "right float and text" (and pic hi box))
      (check "float sits at the right"
             (and pic box (~ (closure.engine:box-x pic)
                             (- (+ (closure.engine:box-x box) (closure.engine:box-width box))
                                (closure.engine:box-width pic)))))
      (check "text stays left of the float"
             (and pic hi (< (+ (closure.engine:box-x hi) (closure.engine:box-width hi))
                            (+ (closure.engine:box-x pic) 1d0))))
      (check "text stays beside the right float"
             (and pic hi (< (closure.engine:box-y hi)
                            (+ (closure.engine:box-y pic) (closure.engine:box-height pic))))))))

(defun test-clear-both ()
  (let ((png "/tmp/closure-clear-both.png"))
    (write-solid-png png 40 30 0.2d0 0.5d0 0.3d0)
    (let* ((html (format nil "<img id='pic' src='~A' style='float:left' width='40' height='30'><div id='c' style='clear:both'>After</div>" png))
           (root (closure.engine:layout-html html :width 200 :height 80
                                            :stylesheet "body{margin:0} div{margin:0}"))
           (pic (closure.engine:find-box root "pic"))
           (cleared (closure.engine:find-box root "c")))
      (check "clear and float" (and pic cleared))
      (check "cleared block starts below the float"
             (and pic cleared
                  (>= (closure.engine:box-y cleared)
                      (+ (closure.engine:box-y pic) (closure.engine:box-height pic) -0.5d0))))
      (check "cleared block uses the content edge"
             (and cleared (~ (closure.engine:box-x cleared) 0d0))))))

(defun test-relative-text ()
  (let* ((html "<div id='a' style='position:relative;left:12px;top:8px'>Hi</div>")
         (root (closure.engine:layout-html html :width 200 :height 40
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a"))
         (hi nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (string= (or (closure.engine::box-text b) "") "Hi"))
                   (setf hi b))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "relative text" (and box hi))
    (check "text moves with the box"
           (and box hi (~ (closure.engine:box-x hi) (closure.engine:box-x box))
                (~ (closure.engine:box-y hi) (closure.engine:box-y box))))
    (check "box and text share the relative shift"
           (and box (~ (closure.engine:box-x box) 12d0)
                (~ (closure.engine:box-y box) 8d0)))))

(defun test-parent-child-margin ()
  (let* ((html "<div id='p'><div id='c' style='margin-top:20px;height:10px'></div></div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (parent (closure.engine:find-box root "p"))
         (child (closure.engine:find-box root "c")))
    (check "parent and child" (and parent child))
    (check "child starts at the parent top"
           (and parent child (~ (closure.engine:box-y child) (closure.engine:box-y parent))))
    (check "collapsed margin is outside the parent"
           (and parent (~ (closure.engine:box-y parent) 20d0)))))

(defun test-parent-child-bottom-margin ()
  (labels ((measure (html)
             (let* ((root (closure.engine:layout-html html :width 200 :height 80
                                                     :stylesheet "body{margin:0}"))
                    (parent (closure.engine:find-box root "p"))
                    (next (closure.engine:find-box root "n")))
               (values (and parent (closure.engine:box-height parent))
                       (and parent next
                            (- (closure.engine:box-y next)
                               (+ (closure.engine:box-y parent)
                                  (closure.engine:box-height parent))))))))
    (multiple-value-bind (h gap)
        (measure "<div id='p'><div id='c' style='margin-bottom:20px;height:10px'></div></div><div id='n' style='height:10px'></div>")
      (format t "~&  parent bottom: height ~A gap ~A~%" h gap)
      (check "parent height is the child height" (and h (~ h 10d0)))
      (check "child bottom margin sits outside the parent" (and gap (~ gap 20d0))))
    (multiple-value-bind (h gap)
        (measure "<div id='p' style='margin-bottom:10px'><div id='c' style='margin-bottom:30px;height:10px'></div></div><div id='n' style='height:10px'></div>")
      (format t "~&  larger bottom: height ~A gap ~A~%" h gap)
      (check "parent height stays the child height" (and h (~ h 10d0)))
      (check "the larger bottom margin wins" (and gap (~ gap 30d0))))))

(defun test-margin-separation ()
  (labels ((place (html)
             (let* ((root (closure.engine:layout-html html :width 200 :height 80
                                                     :stylesheet "body{margin:0}"))
                    (parent (closure.engine:find-box root "p"))
                    (child (closure.engine:find-box root "c")))
               (values parent child))))
    (multiple-value-bind (parent child)
        (place "<div id='p' style='padding-top:8px'><div id='c' style='margin-top:20px;height:10px'></div></div>")
      (format t "~&  padding separation: parent ~A child ~A height ~A~%"
              (and parent (closure.engine:box-y parent))
              (and child (closure.engine:box-y child))
              (and parent (closure.engine:box-height parent)))
      (check "padding keeps the parent at the origin"
             (and parent (~ (closure.engine:box-y parent) 0d0)))
      (check "padding keeps the child margin inside"
             (and parent child
                  (~ (closure.engine:box-y child)
                     (+ (closure.engine:box-y parent) 28d0))))
      (check "padding height includes the child margin"
             (and parent (~ (closure.engine:box-height parent) 38d0))))
    (multiple-value-bind (parent child)
        (place "<div id='p' style='border-top:4px solid #000'><div id='c' style='margin-top:20px;height:10px'></div></div>")
      (format t "~&  border separation: parent ~A child ~A height ~A~%"
              (and parent (closure.engine:box-y parent))
              (and child (closure.engine:box-y child))
              (and parent (closure.engine:box-height parent)))
      (check "border keeps the parent at the origin"
             (and parent (~ (closure.engine:box-y parent) 0d0)))
      (check "border keeps the child margin inside"
             (and parent child
                  (~ (closure.engine:box-y child)
                     (+ (closure.engine:box-y parent) 24d0))))
      (check "border height includes the child margin"
             (and parent (~ (closure.engine:box-height parent) 34d0))))))

(defun test-margin-bottom-separation ()
  (labels ((measure (html)
             (let* ((root (closure.engine:layout-html html :width 200 :height 120
                                                     :stylesheet "body{margin:0}"))
                    (parent (closure.engine:find-box root "p"))
                    (next (closure.engine:find-box root "n")))
               (values (and parent (closure.engine:box-height parent))
                       (and parent next
                            (- (closure.engine:box-y next)
                               (+ (closure.engine:box-y parent)
                                  (closure.engine:box-height parent))))))))
    (multiple-value-bind (h gap)
        (measure "<div id='p' style='padding-bottom:8px'><div id='c' style='margin-bottom:20px;height:10px'></div></div><div id='n' style='height:10px'></div>")
      (format t "~&  padding bottom separation: height ~A gap ~A~%" h gap)
      (check "padding-bottom includes the child margin" (and h (~ h 38d0)))
      (check "padding-bottom leaves no extra gap" (and gap (~ gap 0d0))))
    (multiple-value-bind (h gap)
        (measure "<div id='p' style='border-bottom:4px solid #000'><div id='c' style='margin-bottom:20px;height:10px'></div></div><div id='n' style='height:10px'></div>")
      (format t "~&  border bottom separation: height ~A gap ~A~%" h gap)
      (check "border-bottom includes the child margin" (and h (~ h 34d0)))
      (check "border-bottom leaves no extra gap" (and gap (~ gap 0d0))))))

(defun test-margin-collapse ()
  (labels ((gap (html)
             (let* ((root (closure.engine:layout-html html :width 200 :height 80
                                                     :stylesheet "body{margin:0}"))
                    (a (closure.engine:find-box root "a"))
                    (b (closure.engine:find-box root "b")))
               (and a b (- (closure.engine:box-y b)
                           (+ (closure.engine:box-y a) (closure.engine:box-height a)))))))
    (let ((equal (gap "<div id='a' style='height:10px;margin-bottom:20px'></div><div id='b' style='height:10px;margin-top:20px'></div>"))
          (larger (gap "<div id='a' style='height:10px;margin-bottom:10px'></div><div id='b' style='height:10px;margin-top:30px'></div>")))
      (format t "~&  collapsed gaps: equal ~A larger ~A~%" equal larger)
      (check "equal margins collapse to 20" (and equal (~ equal 20d0)))
      (check "the larger margin wins" (and larger (~ larger 30d0))))))

(defun test-margin-left-auto ()
  (let* ((html "<div id='p' style='width:200px'><div id='c' style='width:40px;height:10px;margin-left:auto'></div></div>")
         (root (closure.engine:layout-html html :width 300 :height 40
                                          :stylesheet "body{margin:0}"))
         (parent (closure.engine:find-box root "p"))
         (child (closure.engine:find-box root "c")))
    (check "right-aligned boxes" (and parent child))
    (check "child keeps its width" (and child (~ (closure.engine:box-width child) 40d0)))
    (check "margin-left auto sits on the right"
           (and parent child
                (~ (+ (closure.engine:box-x child) (closure.engine:box-width child))
                   (+ (closure.engine:box-x parent) (closure.engine:box-width parent)))))))

(defun test-auto-margin ()
  (let* ((html "<div id='p' style='width:200px'><div id='c' style='width:40px;height:10px;margin-left:auto;margin-right:auto'></div></div>")
         (root (closure.engine:layout-html html :width 300 :height 40
                                          :stylesheet "body{margin:0}"))
         (parent (closure.engine:find-box root "p"))
         (child (closure.engine:find-box root "c")))
    (check "auto margin boxes" (and parent child))
    (check "child keeps its width" (and child (~ (closure.engine:box-width child) 40d0)))
    (check "auto margins center the child"
           (and parent child
                (~ (closure.engine:box-x child)
                   (+ (closure.engine:box-x parent)
                      (/ (- (closure.engine:box-width parent) (closure.engine:box-width child)) 2d0)))))))

(defun test-relative ()
  (let* ((html "<div id='a' style='position:relative;left:12px;top:8px;width:40px;height:20px'></div>
                <div id='b' style='width:40px;height:10px'></div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (check "relative boxes" (and a b))
    (check "relative shifts right" (and a (~ (closure.engine:box-x a) 12d0)))
    (check "relative shifts down" (and a (~ (closure.engine:box-y a) 8d0)))
    (check "next box keeps the static place"
           (and b (~ (closure.engine:box-x b) 0d0)
                (~ (closure.engine:box-y b) 20d0)))))

(defun test-float-both ()
  (let* ((root (closure.engine:layout-html
                "<div id='d' style='width:200px'><div id='l' style='float:left;width:40px;height:30px'></div><div id='r' style='float:right;width:40px;height:30px'></div><p id='p' style='margin:0'>Words wrap beside both floats and then continue.</p></div>"
                :width 300 :height 120
                :stylesheet "body{margin:0}"))
         (d (closure.engine:find-box root "d"))
         (p (closure.engine:find-box root "p"))
         (words nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (closure.engine::box-text b)
                            (not (string= (closure.engine::box-text b) " ")))
                   (push b words))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "both floats and the paragraph" (and d p words))
    (check "the paragraph starts beside the floats"
           (and p (~ (closure.engine:box-y p) 0d0)
                (~ (closure.engine:box-height p) 54d0 1d0)))
    (check "the container is the paragraph, not the floats stacked under it"
           (and d (~ (closure.engine:box-height d) 54d0 1d0)))
    (check "words beside the floats stay between them"
           (every (lambda (w)
                    (or (>= (closure.engine:box-y w) 30d0)
                        (and (>= (closure.engine:box-x w) 40d0)
                             (<= (+ (closure.engine:box-x w)
                                    (closure.engine:box-width w))
                                 160d0))))
                  words))
    (check "the line after the floats returns to the left"
           (some (lambda (w)
                   (and (>= (closure.engine:box-y w) 30d0)
                        (~ (closure.engine:box-x w) 0d0 1d0)))
                 words))))

(defun test-float-below ()
  (let ((png "/tmp/closure-float-below.png"))
    (write-solid-png png 40 10 0.2d0 0.4d0 0.8d0)
    (let* ((html (format nil "<img id='pic' src='~A' style='float:left' width='40' height='10'>One<br>Two" png))
           (root (closure.engine:layout-html html :width 200 :height 80
                                            :stylesheet "body{margin:0}"))
           (pic (closure.engine:find-box root "pic"))
           (one nil)
           (two nil))
      (labels ((walk (b)
                 (when b
                   (when (eq (closure.engine::box-kind b) :text)
                     (cond
                       ((string= (or (closure.engine::box-text b) "") "One") (setf one b))
                       ((string= (or (closure.engine::box-text b) "") "Two") (setf two b))))
                   (dolist (c (closure.engine::box-children b)) (walk c)))))
        (walk root))
      (check "float and both lines" (and pic one two))
      (check "first line stays beside the float"
             (and pic one (>= (closure.engine:box-x one)
                              (+ (closure.engine:box-x pic) (closure.engine:box-width pic) -0.5d0))))
      (check "next line is below the float"
             (and pic two (>= (closure.engine:box-y two)
                              (+ (closure.engine:box-y pic) (closure.engine:box-height pic) -0.5d0))))
      (check "next line returns to the content edge"
             (and two (~ (closure.engine:box-x two) 0d0))))))

(defun test-two-shadows ()
  (let* ((html "<div id='a' style='width:20px;height:12px;background:#fff;box-shadow:20px 0 #cc0000, 0 16px #0000cc'></div>")
         (out "/tmp/closure-engine-two-shadows.png")
         (root (closure.engine:render-html html :width 60 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a")))
    (check "two-shadow box" box)
    (check "two shadows do not change the box"
           (and box (~ (closure.engine:box-width box) 20d0)
                (~ (closure.engine:box-height box) 12d0)))
    (multiple-value-bind (r g b) (png-rgb out 24 4)
      (format t "~&  first shadow pixel: ~D ~D ~D~%" r g b)
      (check "first shadow is painted" (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb out 4 20)
      (format t "~&  second shadow pixel: ~D ~D ~D~%" r g b)
      (check "second shadow is painted" (and (< r 40) (< g 40) (> b 180))))))

(defun test-inset-shadow ()
  (let* ((html "<div id='a' style='width:40px;height:24px;background:#fff;box-shadow:inset 6px 4px #cc0000'></div>
                <div id='b' style='width:40px;height:10px;background:#000'></div>")
         (out "/tmp/closure-engine-inset.png")
         (root (closure.engine:render-html html :width 80 :height 50 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a"))
         (next (closure.engine:find-box root "b")))
    (check "inset box" (and box next))
    (check "inset shadow does not change the box"
           (and box (~ (closure.engine:box-width box) 40d0)
                (~ (closure.engine:box-height box) 24d0)))
    (check "inset shadow does not push the next box"
           (and box next (~ (closure.engine:box-y next)
                            (+ (closure.engine:box-y box) (closure.engine:box-height box)))))
    (multiple-value-bind (r g b) (png-rgb out 2 12)
      (format t "~&  inset edge pixel: ~D ~D ~D~%" r g b)
      (check "inset shadow paints inside the edge" (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb out 20 12)
      (format t "~&  inset center pixel: ~D ~D ~D~%" r g b)
      (check "inset shadow leaves the center" (and (> r 250) (> g 250) (> b 250))))))

(defun test-box-shadow ()
  (let* ((html "<div id='a' style='width:30px;height:20px;background:#fff;box-shadow:10px 8px #cc0000'></div>
                <div id='b' style='width:30px;height:10px;background:#000'></div>")
         (out "/tmp/closure-engine-shadow.png")
         (root (closure.engine:render-html html :width 80 :height 50 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a"))
         (next (closure.engine:find-box root "b")))
    (check "shadow box" (and box next))
    (check "shadow does not change the box"
           (and box (~ (closure.engine:box-width box) 30d0)
                (~ (closure.engine:box-height box) 20d0)))
    (check "shadow does not push the next box"
           (and box next (~ (closure.engine:box-y next)
                            (+ (closure.engine:box-y box) (closure.engine:box-height box)))))
    (multiple-value-bind (r g b) (png-rgb out 36 14)
      (format t "~&  shadow pixel: ~D ~D ~D~%" r g b)
      (check "shadow is painted at the offset" (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb out 4 4)
      (check "the box covers its own shadow" (and (> r 250) (> g 250) (> b 250))))))

(defun test-outline-offset ()
  (let* ((html "<div id='a' style='margin-top:16px;width:40px;height:20px;outline:4px solid #cc0000;outline-offset:6px'></div>
                <div id='b' style='width:40px;height:10px;background:#000'></div>")
         (out "/tmp/closure-engine-outline-offset.png")
         (root (closure.engine:render-html html :width 80 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a"))
         (next (closure.engine:find-box root "b")))
    (check "offset outline box" (and box next))
    (check "offset does not change the box"
           (and box (~ (closure.engine:box-width box) 40d0)
                (~ (closure.engine:box-height box) 20d0)))
    (check "offset does not push the next box"
           (and box next (~ (closure.engine:box-y next)
                            (+ (closure.engine:box-y box) (closure.engine:box-height box)))))
    (when box
      (let ((y (floor (closure.engine:box-y box))))
        (multiple-value-bind (r g b) (png-rgb out 8 (- y 8))
          (format t "~&  offset outline pixel: ~D ~D ~D~%" r g b)
          (check "outline sits outside the offset" (and (> r 180) (< g 40) (< b 40))))
        (multiple-value-bind (r g b) (png-rgb out 8 (- y 2))
          (format t "~&  offset gap pixel: ~D ~D ~D~%" r g b)
          (check "offset leaves a gap at the border" (and (> r 250) (> g 250) (> b 250))))))))

(defun test-visibility-hidden ()
  (let* ((html "<div id='h' style='visibility:hidden;background:#000;width:40px;height:20px'></div>
                <div id='v' style='background:#000;width:40px;height:20px'></div>")
         (out "/tmp/closure-engine-hidden.png")
         (root (closure.engine:render-html html :width 80 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (hidden (closure.engine:find-box root "h"))
         (visible (closure.engine:find-box root "v")))
    (check "hidden box keeps its size"
           (and hidden
                (~ (closure.engine:box-width hidden) 40d0)
                (~ (closure.engine:box-height hidden) 20d0)))
    (check "hidden box keeps its place"
           (and hidden visible (> (closure.engine:box-y visible) (closure.engine:box-y hidden))))
    (when hidden
      (multiple-value-bind (r g b) (png-rgb out 4 (floor (+ (closure.engine:box-y hidden) 4d0)))
        (format t "~&  hidden pixel: ~D ~D ~D~%" r g b)
        (check "hidden box paints nothing" (and (> r 250) (> g 250) (> b 250)))))
    (when visible
      (multiple-value-bind (r g b) (png-rgb out 4 (floor (+ (closure.engine:box-y visible) 4d0)))
        (format t "~&  visible pixel: ~D ~D ~D~%" r g b)
        (check "visible box still paints" (and (< r 20) (< g 20) (< b 20)))))))

(defun test-text-transform ()
  (let* ((root (closure.engine:layout-html
                "<span id='u' style='text-transform:uppercase'>ab</span><span id='l' style='text-transform:lowercase'>AB</span>"
                :width 200 :height 40
                :stylesheet "body{margin:0;font-size:16px}"))
         (up (closure.engine:find-box root "u"))
         (down (closure.engine:find-box root "l")))
    (check "transform boxes" (and up down))
    (check "uppercase draws capitals"
           (and up (string= (closure.engine::box-text up) "AB")))
    (check "lowercase draws small letters"
           (and down (string= (closure.engine::box-text down) "ab")))
    (check "uppercase is measured as capitals"
           (and up (~ (closure.engine:box-width up)
                      (closure.engine::text-advance "AB" 16d0 "serif" :normal :normal))))))

(defun test-form-control-text-transform ()
  (labels ((shown (box)
             (or (and (eq (closure.engine::box-kind box) :text)
                      (closure.engine::box-text box))
                 (loop for child in (closure.engine::box-children box)
                       for text = (shown child)
                       when (and text (plusp (length text)))
                         return text)))
           (laid (html)
             (closure.engine:layout-html html :width 480 :height 160
                                         :stylesheet "body{margin:0;font-size:16px}")))
    (let* ((plain (laid "<button id='b'>ab</button>
                         <select id='s'><option>ab</option></select>
                         <input id='i' value='ab'>
                         <textarea id='t'>ab</textarea>"))
           (inherited (laid "<div style='text-transform:uppercase'>
                               <button id='b'>ab</button>
                               <select id='s'><option>ab</option></select>
                               <input id='i' value='ab'>
                               <textarea id='t'>ab</textarea>
                             </div>"))
           (own (laid "<button id='b' style='text-transform:uppercase'>ab</button>
                       <select id='s' style='text-transform:uppercase'><option>ab</option></select>"))
           (caps (laid "<button id='b'>AB</button>
                        <select id='s'><option>AB</option></select>"))
           (plain-b (closure.engine:find-box plain "b"))
           (inherited-b (closure.engine:find-box inherited "b"))
           (own-b (closure.engine:find-box own "b"))
           (caps-b (closure.engine:find-box caps "b"))
           (plain-s (closure.engine:find-box plain "s"))
           (inherited-s (closure.engine:find-box inherited "s"))
           (own-s (closure.engine:find-box own "s"))
           (caps-s (closure.engine:find-box caps "s"))
           (inherited-i (closure.engine:find-box inherited "i"))
           (inherited-t (closure.engine:find-box inherited "t")))
      (check "form control transform boxes"
             (and plain-b inherited-b own-b caps-b plain-s inherited-s own-s caps-s
                  inherited-i inherited-t))
      (check "inherited uppercase leaves a button label as written"
             (string= (or (shown inherited-b) "") "ab"))
      (check "inherited uppercase leaves a button as wide as its letters"
             (and plain-b inherited-b
                  (~ (closure.engine:box-width inherited-b)
                     (closure.engine:box-width plain-b))))
      (check "a button can still uppercase its own label"
             (string= (or (shown own-b) "") "AB"))
      (check "an uppercase button is measured as capitals"
             (and own-b caps-b
                  (~ (closure.engine:box-width own-b)
                     (closure.engine:box-width caps-b))))
      (check "inherited uppercase leaves a select as wide as its option"
             (and plain-s inherited-s
                  (~ (closure.engine:box-width inherited-s)
                     (closure.engine:box-width plain-s))))
      (check "an uppercase select is measured as capitals"
             (and own-s caps-s
                  (~ (closure.engine:box-width own-s)
                     (closure.engine:box-width caps-s))))
      (let* ((plain-opt (laid "<select id='s'><option>ABCDEFGHIJK</option></select>"))
             (lower-opt (laid "<select id='s'><option style='text-transform:lowercase'>ABCDEFGHIJK</option></select>"))
             (plain-box (closure.engine:find-box plain-opt "s"))
             (lower-box (closure.engine:find-box lower-opt "s")))
        (check "an option text-transform does not change a closed select width"
               (and plain-box lower-box
                    (~ (closure.engine:box-width plain-box)
                       (closure.engine:box-width lower-box)))))
      (check "form controls reset inherited text-transform"
             (and inherited-i inherited-t inherited-s inherited-b
                  (eq (closure.engine::computed-text-transform
                       (closure.engine::box-style inherited-i))
                      :none)
                  (eq (closure.engine::computed-text-transform
                       (closure.engine::box-style inherited-t))
                      :none)
                  (eq (closure.engine::computed-text-transform
                       (closure.engine::box-style inherited-s))
                      :none)
                  (eq (closure.engine::computed-text-transform
                       (closure.engine::box-style inherited-b))
                      :none))))))

(defun test-word-spacing ()
  (let* ((root (closure.engine:layout-html
                "<p><span>AA BB</span> <span style='word-spacing:10px'>AA BB</span></p>"
                :width 500 :height 40
                :stylesheet "body{margin:0} p{margin:0;font-size:16px}"))
         (gaps nil)
         (words nil))
    (labels ((walk (b)
               (when b
                 (when (eq (closure.engine::box-kind b) :text)
                   (cond
                     ((string= (or (closure.engine::box-text b) "") "AA")
                      (push (closure.engine:box-width b) words))
                     ((string= (or (closure.engine::box-text b) "") " ")
                      (push (cons (or (closure.engine::computed-word-spacing
                                       (closure.engine::box-style b))
                                      0d0)
                                  (closure.engine:box-width b))
                            gaps))))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (let ((plain (find-if (lambda (g) (~ (car g) 0d0 0.1d0)) gaps))
          (wide (find-if (lambda (g) (~ (car g) 10d0)) gaps)))
      (check "word-spacing gaps" (and plain wide (cdr words)))
      (check "letters stay packed"
             (and (cdr words) (~ (first words) (second words))))
      (check "word-spacing widens the gap"
             (and plain wide (~ (- (cdr wide) (cdr plain)) 10d0))))))

(defun test-letter-spacing ()
  (let* ((root (closure.engine:layout-html
                "<span id='a'>MMMM</span><span id='b' style='letter-spacing:4px'>MMMM</span>"
                :width 400 :height 40
                :stylesheet "body{margin:0;font-size:16px}"))
         (plain (closure.engine:find-box root "a"))
         (spaced (closure.engine:find-box root "b")))
    (check "letter-spacing boxes" (and plain spaced))
    (check "letter-spacing widens the word"
           (and plain spaced
                (~ (- (closure.engine:box-width spaced) (closure.engine:box-width plain))
                   12d0)))))

(defun test-text-indent ()
  (let* ((root (closure.engine:layout-html
                "<div style='text-indent:24px'>One<br>Two</div>"
                :width 200 :height 80
                :stylesheet "body{margin:0}"))
         (one nil)
         (two nil))
    (labels ((walk (b)
               (when b
                 (when (eq (closure.engine::box-kind b) :text)
                   (cond
                     ((string= (or (closure.engine::box-text b) "") "One") (setf one b))
                     ((string= (or (closure.engine::box-text b) "") "Two") (setf two b))))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "indented lines" (and one two))
    (check "first line is indented"
           (and one (~ (closure.engine:box-x one) 24d0)))
    (check "following line stays at the content edge"
           (and two (~ (closure.engine:box-x two) 0d0)))
    (check "following line is below the first"
           (and one two (> (closure.engine:box-y two) (closure.engine:box-y one))))))

(defun test-address ()
  (let* ((root (closure.engine:layout-html
                "<address>Mail</address><p>Mail</p>"
                :width 200 :height 80
                :stylesheet "body{margin:0} address,p{margin:0;font-size:16px}"))
         (italic nil)
         (roman nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (string= (or (closure.engine::box-text b) "") "Mail"))
                   (if (eq (closure.engine::computed-font-style (closure.engine::box-style b)) :italic)
                       (setf italic b)
                       (setf roman b)))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "address and paragraph words" (and italic roman))
    (check "address is italic"
           (and italic roman
                (eq (closure.engine::computed-font-style (closure.engine::box-style roman)) :normal)
                (~ (closure.engine:box-width italic)
                   (closure.engine::text-advance "Mail" 16d0 "serif" :normal :italic))))
    (labels ((find-tag (b)
               (when b
                 (when (string= (or (closure.engine::box-tag b) "") "address")
                   (return-from find-tag b))
                 (dolist (c (closure.engine::box-children b))
                   (let ((hit (find-tag c)))
                     (when hit (return-from find-tag hit)))))))
      (let ((block (find-tag root)))
        (check "address spans the content width"
               (and block (~ (closure.engine:box-width block) 200d0)))
        (check "address has no extra indent"
               (and block (~ (closure.engine:box-x block) 0d0)))))))

(defun test-ruby-rtc ()
  (let* ((root (closure.engine:layout-html
                "<p>X<ruby id='r'>WWW<rtc id='c'><rt>note</rt></rtc></ruby>Y</p>"
                :width 800 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (ruby (closure.engine:find-box root "r"))
         (rtc (closure.engine:find-box root "c")))
    (check "an rtc follows the base at full size"
           (and ruby rtc
                (~ (closure.engine:box-x ruby) 11.56d0 0.2d0)
                (~ (closure.engine:box-y ruby) 0d0)
                (~ (closure.engine:box-width ruby) 72.86d0 0.4d0)
                (~ (closure.engine:box-height ruby) 17d0)
                (~ (closure.engine:box-x rtc) 56.88d0 0.3d0)
                (~ (closure.engine:box-y rtc) 0d0)
                (~ (closure.engine:box-width rtc) 27.55d0 0.3d0)
                (~ (closure.engine:box-height rtc) 17d0)
                (~ (closure.engine::computed-font-size (closure.engine::box-style rtc)) 16d0)))))

(defun test-ruby-rb ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>X<ruby id='r'><rb id='b'>WWW</rb><rt id='t'>note</rt></ruby>Y</p>"
                :width 800 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (rb (closure.engine:find-box root "b"))
         (ruby (closure.engine:find-box root "r")))
    (check "an rb box covers the ruby base"
           (and rb ruby
                (~ (closure.engine:box-x rb) 11.56d0 0.2d0)
                (~ (closure.engine:box-y rb) 8d0)
                (~ (closure.engine:box-width rb) 45.31d0 0.2d0)
                (~ (closure.engine:box-height rb) 17d0)
                (~ (closure.engine:box-x rb) (closure.engine:box-x ruby) 0.2d0)))))

(defun test-tab-size ()
  (labels ((pre-text (root id)
             (let ((host (closure.engine:find-box root id))
                   (found nil))
               (labels ((walk (b)
                          (when b
                            (when (eq (closure.engine::box-kind b) :text)
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk host))
               found)))
    (labels ((line-width (root id)
               (let ((host (closure.engine:find-box root id))
                     (found nil))
                 (labels ((walk (b)
                            (when b
                              (when (eq (closure.engine::box-kind b) :line)
                                (setf found b))
                              (dolist (c (closure.engine::box-children b)) (walk c)))))
                   (walk host))
                 (when found
                   (reduce #'+ (closure.engine::box-children found)
                           :key #'closure.engine:box-width
                           :initial-value 0d0)))))
    (let* ((html (format nil "<pre id='p'>A~AB</pre><pre id='q' style='tab-size:4'>A~AB</pre><p id='n'>A~AB</p>"
                         #\tab #\tab #\tab))
           (root (closure.engine:layout-html html :width 400 :height 80
                                            :stylesheet "body{margin:0} pre{margin:0} p{margin:0}"))
           (wide (line-width root "p"))
           (narrow (line-width root "q"))
           (plain (pre-text root "n"))
           (space (closure.engine::text-advance " " 13d0 "monospace" :normal :normal)))
      (check "tab boxes" (and wide narrow plain (> space 1d0)))
      (check "a tab stops every eight spaces"
             (and wide (~ wide (* 9d0 space) 1.5d0)))
      (check "tab-size 4 stops every four spaces"
             (and narrow (~ narrow (* 5d0 space) 1.5d0)))
      (check "a paragraph collapses a tab to one space"
             (and plain wide (< (closure.engine:box-width plain)
                                (/ wide 2d0))))))))

(defun test-hidden-input ()
  (labels ((text-box (root word)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") word))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((root (closure.engine:layout-html
                  "<p>A<input id='h' type='hidden' value='secret'>B</p>
                   <p>C<input id='u' type='Hidden' value='no'>D</p>
                   <input id='shown' type='hidden' style='display:inline-block' value='See'>"
                  :width 300 :height 80
                  :stylesheet "body{margin:0} p{margin:0}"))
           (a (text-box root "A"))
           (b (text-box root "B"))
           (c (text-box root "C"))
           (d (text-box root "D"))
           (shown (closure.engine:find-box root "shown")))
      (check "hidden input boxes" (and a b c d shown))
      (check "a hidden input is not shown"
             (and (null (closure.engine:find-box root "h"))
                  (null (closure.engine:find-box root "u"))
                  (null (text-box root "secret"))
                  (null (text-box root "no"))))
      (check "the words around a hidden input stay together"
             (and a b c d
                  (~ (closure.engine:box-x b)
                     (+ (closure.engine:box-x a) (closure.engine:box-width a))
                     0.6d0)
                  (~ (closure.engine:box-x d)
                     (+ (closure.engine:box-x c) (closure.engine:box-width c))
                     0.6d0)))
      (check "an author display shows a hidden input"
             (and shown (> (closure.engine:box-width shown) 20d0))))))

(defun test-object-fallback ()
  (labels ((text-box (root word)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") word))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((root (closure.engine:layout-html
                  "<p>X<object id='f'>Z</object>Y</p>
                   <object id='e'></object>
                   <object id='w' width='80' height='40'></object>"
                  :width 400 :height 220
                  :stylesheet "body{margin:0} p{margin:0}"))
           (fallback (closure.engine:find-box root "f"))
           (empty (closure.engine:find-box root "e"))
           (sized (closure.engine:find-box root "w"))
           (y (text-box root "Y")))
      (check "object fallback boxes" (and fallback empty sized y))
      (check "a fallback object is the size of its text"
             (and fallback
                  (< (closure.engine:box-width fallback) 30d0)
                  (< (closure.engine:box-height fallback) 24d0)))
      (check "the following word stays next to the fallback"
             (and fallback y
                  (~ (closure.engine:box-x y)
                     (+ (closure.engine:box-x fallback)
                        (closure.engine:box-width fallback))
                     1d0)))
      (check "an empty object stays 300 by 150"
             (and empty
                  (~ (closure.engine:box-width empty) 300d0)
                  (~ (closure.engine:box-height empty) 150d0)))
      (check "width and height size an empty object"
             (and sized
                  (~ (closure.engine:box-width sized) 80d0)
                  (~ (closure.engine:box-height sized) 40d0))))))

(defun test-noembed-param ()
  (labels ((text-box (root word)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") word))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((root (closure.engine:layout-html
                  "<p>X<noembed id='ne'>Hide</noembed>Y<param id='pa' name='a' value='1'></p>
                   <noembed id='shown' style='display:inline'>See</noembed>"
                  :width 200 :height 40
                  :stylesheet "body{margin:0} p{margin:0}"))
           (x (text-box root "X"))
           (y (text-box root "Y"))
           (see (text-box root "See")))
      (check "hidden fallback boxes" (and x y see))
      (check "noembed and param are not shown"
             (and (null (closure.engine:find-box root "ne"))
                  (null (closure.engine:find-box root "pa"))
                  (null (text-box root "Hide"))))
      (check "the words around a noembed stay together"
             (and x y (~ (closure.engine:box-x y)
                         (+ (closure.engine:box-x x) (closure.engine:box-width x))
                         0.6d0)))
      (check "an author display shows a noembed"
             (and see (string= (closure.engine::box-text see) "See"))))))

(defun test-bdo-rtl ()
  (labels ((texts (root id)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (closure.engine::box-element b)
                                       (string= (or (closure.engine::box-id b)
                                                    (closure.engine::dom-element-id
                                                     (closure.engine::box-element b)))
                                               id))
                              (push b found))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               (nreverse found))))
    (let* ((root (closure.engine:layout-html
                  "<p>X<bdo id='b' dir='rtl'>AB</bdo>Y</p>
                   <p>X<bdo id='c' dir='rtl'><b id='bold'>A</b>B</bdo>Y</p>
                   <p><bdo id='e'>AB</bdo></p>
                   <p dir='rtl' style='width:400px'><bdo id='d'>AB</bdo></p>"
                  :width 400 :height 120
                  :stylesheet "body{margin:0} p{margin:0}"))
           (plain (texts root "b"))
           (bold (closure.engine:find-box root "bold"))
           (rest (texts root "c"))
           (kept (texts root "e"))
           (inherited (texts root "d")))
      (check "bdo boxes" (and plain bold rest kept inherited))
      (check "a rtl bdo reverses its characters"
             (and plain (string= (closure.engine::box-text (first plain)) "BA")))
      (check "a ltr bdo keeps source order"
             (and kept (string= (closure.engine::box-text (first kept)) "AB")))
      (check "a bold letter stays bold and follows the reversed text"
             (and bold rest
                  (eq (closure.engine::computed-font-weight
                       (closure.engine::box-style bold))
                      :bold)
                  (> (closure.engine:box-x bold)
                     (closure.engine:box-x (first rest)))
                  (> (closure.engine:box-x (first inherited)) 200d0))))))

(defun test-ruby-annotation-box ()
  (let* ((root (closure.engine:layout-html
                "<p>X<ruby id='r'>WWW<rt id='t' style='background:#c00'>note</rt></ruby>Y</p>"
                :width 400 :height 40
                :stylesheet "body{margin:0} p{margin:0}"))
         (ruby (closure.engine:find-box root "r"))
         (rt (closure.engine:find-box root "t"))
         (glyph (and rt (find-if (lambda (c) (eq (closure.engine::box-kind c) :text))
                                 (closure.engine::box-children rt)))))
    (check "short annotation boxes" (and ruby rt glyph))
    (check "a short annotation stretches to the base"
           (and ruby rt
                (~ (closure.engine:box-x rt) (closure.engine:box-x ruby) 0.2d0)
                (~ (closure.engine:box-width rt) (closure.engine:box-width ruby) 0.3d0)))
    (check "the annotation glyphs stay centered in that box"
           (and rt glyph
                (> (closure.engine:box-x glyph) (closure.engine:box-x rt))
                (~ (- (closure.engine:box-x glyph) (closure.engine:box-x rt))
                   (/ (- (closure.engine:box-width rt) (closure.engine:box-width glyph)) 2d0)
                   0.2d0)))))

(defun test-ruby-spread ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><ruby id='r'>ab<rt id='t'>verylongnote</rt></ruby></p>"
                :width 200 :height 40
                :stylesheet "body{margin:0}"))
         (ruby (closure.engine:find-box root "r"))
         (rt (closure.engine:find-box root "t"))
         (letters nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (member (or (closure.engine::box-text b) "") '("a" "b")
                                    :test #'string=))
                   (push b letters))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (setf letters (sort letters #'< :key #'closure.engine:box-x))
    (check "spread ruby boxes" (and ruby rt (= (length letters) 2)))
    (check "a long annotation sets the ruby width"
           (and ruby rt
                (~ (closure.engine:box-width ruby) (closure.engine:box-width rt) 0.5d0)
                (~ (closure.engine:box-x rt) (closure.engine:box-x ruby) 0.5d0)))
    (let* ((a (first letters))
           (b (second letters))
           (lead (- (closure.engine:box-x a) (closure.engine:box-x ruby)))
           (trail (- (+ (closure.engine:box-x ruby) (closure.engine:box-width ruby))
                     (+ (closure.engine:box-x b) (closure.engine:box-width b))))
           (gap (- (closure.engine:box-x b)
                   (+ (closure.engine:box-x a) (closure.engine:box-width a)))))
      (check "base letters share the extra width"
             (and a b (> lead 1d0) (~ lead trail 0.6d0) (~ gap (* 2d0 lead) 1d0))))))

(defun test-ruby ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>X<ruby id='r'>字<rt id='t'>annotation</rt></ruby>Y</p>"
                :width 400 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (p (closure.engine:find-box root "p"))
         (ruby (closure.engine:find-box root "r"))
         (rt (closure.engine:find-box root "t"))
         (base nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (string= (or (closure.engine::box-text b) "") "字"))
                   (setf base b))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "ruby boxes" (and p ruby rt base))
    (check "the annotation is half the base size"
           (and rt (~ (closure.engine::computed-font-size (closure.engine::box-style rt)) 8d0 0.1d0)))
    (check "the annotation sits above the base"
           (and rt base (< (closure.engine:box-y rt) (closure.engine:box-y base))))
    (check "a ruby line is taller than a normal line"
           (and p (> (closure.engine:box-height p) 20d0)
                (~ (closure.engine:box-height p) 26d0 0.6d0)))
    (check "a long annotation widens the ruby"
           (and ruby rt
                (~ (closure.engine:box-width ruby) (closure.engine:box-width rt) 0.5d0)
                (~ (closure.engine:box-x rt) (closure.engine:box-x ruby) 0.5d0)))
    (check "a single base glyph is centered under a long annotation"
           (and base ruby
                (> (closure.engine:box-x base) (+ (closure.engine:box-x ruby) 1d0))
                (< (+ (closure.engine:box-x base) (closure.engine:box-width base))
                   (- (+ (closure.engine:box-x ruby) (closure.engine:box-width ruby)) 1d0))))))

(defun test-table-size-attr ()
  (let* ((html "<table id='wide' width='180'><tr><td id='wc'>A</td></tr></table>
                <table id='half' width='50%'><tr><td>B</td></tr></table>
                <table id='cell'><tr><td id='c' width='80'>C</td></tr></table>
                <table id='row'><tr height='40'><td id='r'>D</td></tr></table>
                <table id='grown' height='50'><tr><td id='g'>E</td></tr></table>
                <table id='cols'><col width='60'><tr><td id='k'>F</td></tr></table>
                <table id='css' width='180' style='width:90px'><tr><td>G</td></tr></table>
                <hr id='rule' width='120'>")
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0}"))
         (wide (closure.engine:find-box root "wide"))
         (cell (closure.engine:find-box root "wc"))
         (half (closure.engine:find-box root "half"))
         (c (closure.engine:find-box root "c"))
         (r (closure.engine:find-box root "r"))
         (grown (closure.engine:find-box root "grown"))
         (g (closure.engine:find-box root "g"))
         (k (closure.engine:find-box root "k"))
         (css (closure.engine:find-box root "css"))
         (rule (closure.engine:find-box root "rule")))
    (check "sized tables" (and wide cell half c r grown g k css rule))
    (check "table width is the attribute"
           (and wide (~ (closure.engine:box-width wide) 180d0)))
    (check "the cell inside that table keeps the spacing"
           (and cell (~ (closure.engine:box-width cell) 176d0)))
    (check "a percentage table width uses the viewport"
           (and half (~ (closure.engine:box-width half) 100d0)))
    (check "a cell width is the content width"
           (and c (~ (closure.engine:box-width c) 82d0)))
    (check "a row height is the attribute"
           (and r (~ (closure.engine:box-height r) 40d0)))
    (check "a table height stretches the row"
           (and grown g
                (~ (closure.engine:box-height grown) 50d0)
                (~ (closure.engine:box-height g) 46d0)))
    (check "a col width is the column"
           (and k (~ (closure.engine:box-width k) 60d0)))
    (check "an author width wins over the attribute"
           (and css (~ (closure.engine:box-width css) 90d0)))
    (check "an hr width is the attribute"
           (and rule (~ (closure.engine:box-width rule) 122d0)))))

(defun test-table-cell-zero-width ()
  (let* ((html "<table id='t' width='200' cellspacing='0' cellpadding='0'>
                  <tr><td id='z' width='0'>a</td><td id='a'>a</td></tr>
                </table>
                <table id='u' width='200' cellspacing='0' cellpadding='0'>
                  <tr><th id='h' width='0'>a</th><th id='b'>a</th></tr>
                </table>
                <table id='v' width='200' cellspacing='0' cellpadding='0'>
                  <tr><td id='late'>a</td><td id='z2' width='0'>a</td></tr>
                </table>
                <table id='w' width='200' cellspacing='0' cellpadding='0'>
                  <tr><td id='css' width='0' style='width:40px'>a</td><td id='c'>a</td></tr>
                </table>
                <table id='x' width='200' cellspacing='0' cellpadding='0'>
                  <tr><td id='one' width='100'>a</td><td id='d'>a</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 240
                                          :stylesheet "body{margin:0} td,th{padding:0}"))
         (z (closure.engine:find-box root "z"))
         (a (closure.engine:find-box root "a"))
         (h (closure.engine:find-box root "h"))
         (b (closure.engine:find-box root "b"))
         (late (closure.engine:find-box root "late"))
         (z2 (closure.engine:find-box root "z2"))
         (css (closure.engine:find-box root "css"))
         (c (closure.engine:find-box root "c"))
         (one (closure.engine:find-box root "one"))
         (d (closure.engine:find-box root "d")))
    (check "zero-width cells" (and z a h b late z2 css c one d))
    (check "a zero cell width shares the table"
           (and (~ (closure.engine:box-width z) 100d0)
                (~ (closure.engine:box-width a) 100d0)))
    (check "a zero header width shares the table"
           (and (~ (closure.engine:box-width h) 100d0)
                (~ (closure.engine:box-width b) 100d0)))
    (check "a trailing zero width still shares the table"
           (and (~ (closure.engine:box-width late) 100d0)
                (~ (closure.engine:box-width z2) 100d0)))
    (check "an author width wins over a zero width attribute"
           (and (~ (closure.engine:box-width css) 40d0)
                (~ (closure.engine:box-width c) 160d0)))
    (check "a positive cell width still sizes the column"
           (and (~ (closure.engine:box-width one) 100d0)
                (~ (closure.engine:box-width d) 100d0))))
  (let* ((html "<div id='row' style='display:flex;flex-wrap:wrap;width:70px;height:70px;overflow:hidden'>
                  <div id='small' style='width:50px;height:20px'></div>
                  <div id='big' style='width:50px;height:200px'></div>
                </div>
                <div class='row'><div id='left' style='float:left;width:40px;height:10px'></div>
                  <div id='next' style='float:left;width:40px;height:10px'></div></div>")
         (root (closure.engine:layout-html html :width 200 :height 120
                                          :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row"))
         (left (closure.engine:find-box root "left"))
         (next (closure.engine:find-box root "next")))
    (check "a wrapped flex container keeps its specified height"
           (and row (~ (closure.engine:box-height row) 70d0)))
    (check "a later left float sits beside the previous one"
           (and left next
                (~ (closure.engine:box-x next)
                   (+ (closure.engine:box-x left) (closure.engine:box-width left)))
                (~ (closure.engine:box-y next) (closure.engine:box-y left))))))

(defun test-table-zero-width ()
  (let* ((html "<table id='zero' width='0' cellspacing='0' cellpadding='0'>
                  <tr><td>hello world</td></tr>
                </table>
                <table id='auto' cellspacing='0' cellpadding='0'>
                  <tr><td>hello world</td></tr>
                </table>
                <table id='tiny' width='1' cellspacing='0' cellpadding='0'>
                  <tr><td>hello world</td></tr>
                </table>
                <table id='css' width='0' style='width:90px' cellspacing='0' cellpadding='0'>
                  <tr><td>hello world</td></tr>
                </table>
                <table id='pct' width='0%' cellspacing='0' cellpadding='0'>
                  <tr><td>hello world</td></tr>
                </table>
                <table id='zeros' width='00' cellspacing='0' cellpadding='0'>
                  <tr><td id='za'>aa</td><td id='zb'>bb</td></tr>
                </table>
                <table id='pair' cellspacing='0' cellpadding='0'>
                  <tr><td>aa</td><td>bb</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 240
                                          :stylesheet "body{margin:0} table{border-collapse:collapse} td{padding:0}"))
         (zero (closure.engine:find-box root "zero"))
         (auto (closure.engine:find-box root "auto"))
         (tiny (closure.engine:find-box root "tiny"))
         (css (closure.engine:find-box root "css"))
         (pct (closure.engine:find-box root "pct"))
         (zeros (closure.engine:find-box root "zeros"))
         (pair (closure.engine:find-box root "pair"))
         (za (closure.engine:find-box root "za"))
         (zb (closure.engine:find-box root "zb")))
    (check "zero-width tables" (and zero auto tiny css pct zeros pair za zb))
    (check "a zero table width shrinks to its content"
           (and (~ (closure.engine:box-width zero) (closure.engine:box-width auto))
                (~ (closure.engine:box-height zero) (closure.engine:box-height auto))
                (> (closure.engine:box-width zero) 40d0)))
    (check "a one-pixel table width still wraps the words"
           (and (< (closure.engine:box-width tiny) 8d0)
                (> (closure.engine:box-height tiny) (closure.engine:box-height zero))))
    (check "an author width wins over a zero table width"
           (and (~ (closure.engine:box-width css) 90d0)))
    (check "a zero percent table width still sizes the table"
           (and (< (closure.engine:box-width pct) 2d0)))
    (check "a zero table width with leading zeros still sizes to the cells"
           (and (~ (closure.engine:box-width zeros) (closure.engine:box-width pair))
                (> (closure.engine:box-x zb) (closure.engine:box-x za))))))

(defun test-valign-attr ()
  (let* (         (html "<table>
                  <tr><td id='top' valign='top' style='height:40px'>A</td></tr>
                  <tr><td id='mid' valign='middle' style='height:40px'>B</td></tr>
                  <tr valign='bottom'><td id='bot' style='height:40px'>C</td></tr>
                  <tr><td id='def' style='height:40px'>D</td></tr>
                  <tr><td id='css' style='height:40px;vertical-align:top'>E</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0}"))
         (top (closure.engine:find-box root "top"))
         (mid (closure.engine:find-box root "mid"))
         (bot (closure.engine:find-box root "bot"))
         (def (closure.engine:find-box root "def"))
         (css (closure.engine:find-box root "css")))
    (labels ((text-offset (cell)
               (labels ((find-text (b)
                          (when b
                            (if (eq (closure.engine::box-kind b) :text)
                                b
                                (some #'find-text (closure.engine::box-children b))))))
                 (let ((hit (find-text cell)))
                   (and hit (- (closure.engine:box-y hit) (closure.engine:box-y cell)))))))
      (let ((top-off (text-offset top))
            (mid-off (text-offset mid))
            (bot-off (text-offset bot))
            (def-off (text-offset def))
            (css-off (text-offset css)))
        (check "valign offsets" (and top-off mid-off bot-off def-off css-off))
        (check "valign=middle sits below the top"
               (and top-off mid-off (> mid-off (+ top-off 4d0))))
        (check "valign=bottom sits below the middle"
               (and mid-off bot-off (> bot-off (+ mid-off 4d0))))
        (check "a cell with no valign is centered"
               (and def-off mid-off (~ def-off mid-off 1d0)))
        (check "an author vertical-align wins"
               (and css-off top-off (~ css-off top-off 1d0)))))))

(defun test-align-attr ()
  (let* ((html (format nil "<div id='d' align='center' style='width:200px'><span id='w'>Hi</span></div>
                <table id='t' align='center'><tr><td id='c' align='right' style='width:80px'>X</td></tr></table>
                <img id='i' align='right' src='~A' width='20' height='20'>" (fixture-url "square.png")))
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0}"))
         (word (closure.engine:find-box root "w"))
         (table (closure.engine:find-box root "t"))
         (cell (closure.engine:find-box root "c"))
         (image (closure.engine:find-box root "i")))
    (check "align boxes" (and word table cell image))
    (check "align=center centers the line"
           (and word (> (closure.engine:box-x word) 60d0)))
    (check "align=center centers the table"
           (and table (> (closure.engine:box-x table) 20d0)
                (< (+ (closure.engine:box-x table) (closure.engine:box-width table)) 180d0)))
    (check "align=right puts the cell text on the right"
           (and cell
                (labels ((find-x (b)
                           (when b
                             (if (and (eq (closure.engine::box-kind b) :text)
                                      (string= (or (closure.engine::box-text b) "") "X"))
                                 b
                                 (some #'find-x (closure.engine::box-children b))))))
                  (let ((hit (find-x cell)))
                    (and hit (> (closure.engine:box-x hit)
                                (+ (closure.engine:box-x cell) 40d0)))))))
    (check "align=right floats an image"
           (and image (eq (closure.engine::computed-float
                           (closure.engine::box-style image))
                          :right)))))

(defun test-bgcolor ()
  (let* ((html "<table><tr><td id='c' bgcolor='#c00' style='width:40px;height:20px'>X</td>
                      <td id='s' bgcolor='#c00' style='width:40px;height:20px;background:#00c'>Y</td></tr></table>")
         (path "/tmp/closure-engine-bgcolor.png")
         (root (closure.engine:render-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (cell (closure.engine:find-box root "c"))
         (styled (closure.engine:find-box root "s")))
    (check "bgcolor boxes" (and cell styled))
    (multiple-value-bind (r g b)
        (png-rgb path
                 (round (+ (closure.engine:box-x cell) 30))
                 (round (+ (closure.engine:box-y cell) 8)))
      (check "a cell bgcolor paints the cell"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b)
        (png-rgb path
                 (round (+ (closure.engine:box-x styled) 30))
                 (round (+ (closure.engine:box-y styled) 8)))
      (check "an author background wins over bgcolor"
             (and (< r 40) (< g 40) (> b 180))))))

(defun test-table-cell-attrs ()
  (let* ((html "<table id='t' cellspacing='10' cellpadding='8'><tr><td id='a'>One</td></tr></table>")
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0}"))
         (table (closure.engine:find-box root "t"))
         (cell (closure.engine:find-box root "a")))
    (check "cellspacing and cellpadding match Chromium"
           (and table cell
                (~ (closure.engine:box-width table) 62.65625d0 1d0)
                (~ (closure.engine:box-height table) 54d0 1d0)
                (~ (closure.engine:box-x cell) 10d0)
                (~ (closure.engine:box-y cell) 10d0)
                (~ (closure.engine:box-width cell) 42.65625d0 1d0)
                (~ (closure.engine:box-height cell) 34d0 1d0)))))

(defun test-border-color-shorthand ()
  (let* ((root (closure.engine:layout-html
                "<div id='a' style='border-style:solid;border-color:lime;width:40px;height:20px'></div>
                 <div id='b' style='border-style:solid;border-color:transparent;width:40px;height:20px'></div>"
                :width 120 :height 80 :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (check "border-color shorthand paints every side"
           (and a
                (eq (closure.engine::computed-bts (closure.engine::box-style a)) :solid)
                (> (second (closure.engine::computed-btc (closure.engine::box-style a))) 0.9d0)
                (< (first (closure.engine::computed-btc (closure.engine::box-style a))) 0.1d0)))
    (check "border-color transparent keeps a zero alpha"
           (and b
                (< (fourth (closure.engine::computed-btc (closure.engine::box-style b))) 0.01d0)))))

(defun test-border-image-outset ()
  (let* ((html "<div id='a' style='margin:20px;width:40px;height:20px;border-width:10px;border-style:solid;border-image:linear-gradient(green,green);border-image-outset:10px;background:blue;background-clip:content-box'></div>")
         (path "/tmp/closure-engine-border-image.png")
         (root (closure.engine:render-html html :width 100 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (box (closure.engine:find-box root "a")))
    (check "border-image box keeps its border width" box)
    (multiple-value-bind (r g b) (png-rgb path 12 12)
      (check "border-image outset paints the green frame outside the border box"
             (and (< r 40) (> g 100) (< g 160) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb path 40 40)
      (check "border-image leaves the content box blue"
             (and (< r 40) (< g 40) (> b 180))))))

(defun test-table-bordercolor ()
  (let* ((html "<table id='t' border='1' bordercolor='#c00'><tr><td id='a'>A</td></tr></table>
                <table id='css' border='1' bordercolor='#c00' style='border-top-color:#00c;border-right-color:#00c;border-bottom-color:#00c;border-left-color:#00c'><tr><td id='e'>E</td></tr></table>
                <table id='plain' bordercolor='red'><tr><td id='f'>F</td></tr></table>")
         (path "/tmp/closure-engine-bordercolor.png")
         (root (closure.engine:render-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (table (closure.engine:find-box root "t"))
         (cell (closure.engine:find-box root "a"))
         (css (closure.engine:find-box root "css"))
         (authored (closure.engine:find-box root "e"))
         (plain (closure.engine:find-box root "plain")))
    (check "bordercolor tables" (and table cell css authored plain))
    (let ((st (closure.engine::box-style table))
          (cs (closure.engine::box-style cell)))
      (check "bordercolor makes the frame and the cell solid red"
             (and st cs
                  (eq (closure.engine::computed-bts st) :solid)
                  (eq (closure.engine::computed-bts cs) :solid)
                  (> (first (closure.engine::computed-btc st)) 0.7d0)
                  (< (second (closure.engine::computed-btc st)) 0.1d0)
                  (> (first (closure.engine::computed-btc cs)) 0.7d0)
                  (< (second (closure.engine::computed-btc cs)) 0.1d0))))
    (let ((st (closure.engine::box-style css))
          (cs (closure.engine::box-style authored)))
      (check "an author border color wins over bordercolor"
             (and st cs
                  (< (first (closure.engine::computed-btc st)) 0.1d0)
                  (> (third (closure.engine::computed-btc st)) 0.7d0)
                  (< (first (closure.engine::computed-btc cs)) 0.1d0)
                  (> (third (closure.engine::computed-btc cs)) 0.7d0))))
    (let ((st (closure.engine::box-style plain)))
      (check "bordercolor without a border draws no frame"
             (and st (eq (closure.engine::computed-bts st) :none))))
    (let ((x (round (+ (closure.engine:box-x table) 2d0)))
          (y (round (closure.engine:box-y table))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the bordercolor frame is painted red"
               (and (> r 180) (< g 40) (< b 40)))))))

(defun test-table-frame ()
  (let* ((html "<table id='above' frame='above' border='1'><tr><td id='a'>A</td></tr></table>
                <table id='sides' frame='hsides'><tr><td id='h'>H</td></tr></table>
                <table id='left' frame='lhs' border='1'><tr><td>L</td></tr></table>
                <table id='empty' frame='void' border='1'><tr><td id='v'>V</td></tr></table>
                <table id='vert' frame='vsides' border='2'><tr><td>S</td></tr></table>
                <table id='box' frame='box'><tr><td>B</td></tr></table>
                <table id='css' frame='above' style='border:2px solid #c00'><tr><td>C</td></tr></table>")
         (path "/tmp/closure-engine-table-frame.png")
         (root (closure.engine:render-html html :width 200 :height 200
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (above (closure.engine:find-box root "above"))
         (a (closure.engine:find-box root "a"))
         (sides (closure.engine:find-box root "sides"))
         (h (closure.engine:find-box root "h"))
         (left (closure.engine:find-box root "left"))
         (empty (closure.engine:find-box root "empty"))
         (v (closure.engine:find-box root "v"))
         (vert (closure.engine:find-box root "vert"))
         (box (closure.engine:find-box root "box"))
         (css (closure.engine:find-box root "css")))
    (check "frame tables" (and above a sides h left empty v vert box css))
    (let ((st (closure.engine::box-style above))
          (cell (closure.engine::box-style a)))
      (check "frame=above draws only the top"
             (and st (~ (closure.engine::computed-bt st) 1d0 0.01d0)
                  (eq (closure.engine::computed-bts st) :solid)
                  (~ (closure.engine::computed-br st) 0d0 0.01d0)
                  (eq (closure.engine::computed-brs st) :hidden)
                  cell (eq (closure.engine::computed-bts cell) :inset))))
    (let ((st (closure.engine::box-style sides))
          (cell (closure.engine::box-style h)))
      (check "frame=hsides draws the top and bottom"
             (and st (~ (closure.engine::computed-bt st) 1d0 0.01d0)
                  (~ (closure.engine::computed-bb st) 1d0 0.01d0)
                  (~ (closure.engine::computed-bl st) 0d0 0.01d0)
                  cell (eq (closure.engine::computed-bts cell) :none))))
    (let ((st (closure.engine::box-style left)))
      (check "frame=lhs draws only the left"
             (and st (~ (closure.engine::computed-bl st) 1d0 0.01d0)
                  (eq (closure.engine::computed-bls st) :solid)
                  (~ (closure.engine::computed-bt st) 0d0 0.01d0))))
    (let ((st (closure.engine::box-style empty))
          (cell (closure.engine::box-style v)))
      (check "frame=void hides the frame and keeps the cell borders"
             (and st (~ (closure.engine::computed-bt st) 0d0 0.01d0)
                  (eq (closure.engine::computed-bts st) :hidden)
                  cell (eq (closure.engine::computed-bts cell) :inset))))
    (let ((st (closure.engine::box-style vert)))
      (check "frame=vsides uses the border width"
             (and st (~ (closure.engine::computed-bl st) 2d0 0.01d0)
                  (~ (closure.engine::computed-br st) 2d0 0.01d0)
                  (~ (closure.engine::computed-bt st) 0d0 0.01d0))))
    (let ((st (closure.engine::box-style box)))
      (check "frame=box draws every side"
             (and st (~ (closure.engine::computed-bt st) 1d0 0.01d0)
                  (~ (closure.engine::computed-bl st) 1d0 0.01d0)
                  (eq (closure.engine::computed-bts st) :solid))))
    (let ((st (closure.engine::box-style css)))
      (check "an author border wins over frame"
             (and st (~ (closure.engine::computed-bt st) 2d0 0.01d0)
                  (~ (closure.engine::computed-br st) 2d0 0.01d0)
                  (> (first (closure.engine::computed-btc st)) 0.7d0))))
    (let ((x (round (+ (closure.engine:box-x above) 2d0)))
          (y (round (closure.engine:box-y above))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the top frame is painted" (and (< (abs (- r 128)) 40)
                                               (< (abs (- g 128)) 40)
                                               (< (abs (- b 128)) 40)))))))

(defun test-table-rules ()
  (let* ((html "<table id='rows' rules='rows' border='1'>
                  <tr><td id='a'>A</td><td id='b'>B</td></tr>
                  <tr><td id='c'>C</td></tr>
                </table>
                <table id='cols' rules='cols'><tr><td id='d'>D</td><td>E</td></tr></table>
                <table id='all' rules='all'><tr><td id='e'>F</td></tr></table>
                <table id='none' rules='none' border='1'><tr><td id='n'>N</td></tr></table>
                <table id='grp' rules='groups' border='1'>
                  <colgroup><col><col></colgroup>
                  <thead><tr><td id='h'>H</td><td id='i'>I</td></tr></thead>
                  <tbody><tr><td id='body'>B</td><td>C</td></tr></tbody>
                </table>
                <table id='css' rules='rows'><tr><td id='red' style='border:1px solid #c00'>R</td></tr></table>")
         (path "/tmp/closure-engine-table-rules.png")
         (root (closure.engine:render-html html :width 200 :height 160
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (rows (closure.engine:find-box root "rows"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (n (closure.engine:find-box root "n"))
         (none (closure.engine:find-box root "none"))
         (h (closure.engine:find-box root "h"))
         (i (closure.engine:find-box root "i"))
         (red (closure.engine:find-box root "red")))
    (check "rules tables" (and rows a b d e n none h i red))
    (check "rules collapses the table"
           (and rows (eq (closure.engine::computed-border-collapse (closure.engine::box-style rows))
                         :collapse)))
    (let ((st (closure.engine::box-style a)))
      (check "rules=rows draws the horizontal borders"
             (and st (~ (closure.engine::computed-bt st) 1d0 0.01d0)
                  (~ (closure.engine::computed-bb st) 1d0 0.01d0)
                  (eq (closure.engine::computed-bts st) :solid)))
      (check "rules=rows leaves the vertical borders off"
             (and st (~ (closure.engine::computed-bl st) 0d0 0.01d0)
                  (~ (closure.engine::computed-br st) 0d0 0.01d0)
                  (eq (closure.engine::computed-bls st) :none))))
    (let ((st (closure.engine::box-style d)))
      (check "rules=cols draws the vertical borders"
             (and st (~ (closure.engine::computed-bl st) 1d0 0.01d0)
                  (~ (closure.engine::computed-br st) 1d0 0.01d0)
                  (~ (closure.engine::computed-bt st) 0d0 0.01d0))))
    (let ((st (closure.engine::box-style e)))
      (check "rules=all draws every side"
             (and st (~ (closure.engine::computed-bt st) 1d0 0.01d0)
                  (~ (closure.engine::computed-bl st) 1d0 0.01d0))))
    (let ((st (closure.engine::box-style n))
          (frame (closure.engine::box-style none)))
      (check "rules=none clears the cell borders and keeps the frame"
             (and st frame
                  (~ (closure.engine::computed-bt st) 0d0 0.01d0)
                  (eq (closure.engine::computed-bts frame) :outset))))
    (let ((hs (closure.engine::box-style h))
          (is (closure.engine::box-style i)))
      (check "rules=groups lines the header and the column group"
             (and hs is
                  (~ (closure.engine::computed-bb hs) 1d0 0.01d0)
                  (~ (closure.engine::computed-br hs) 0d0 0.01d0)
                  (~ (closure.engine::computed-br is) 1d0 0.01d0))))
    (let ((st (closure.engine::box-style red)))
      (check "an author border wins over rules"
             (and st (eq (closure.engine::computed-bts st) :solid)
                  (> (first (closure.engine::computed-btc st)) 0.7d0)
                  (< (second (closure.engine::computed-btc st)) 0.2d0))))
    (let ((x (round (+ (closure.engine:box-x a) 4d0)))
          (y (round (+ (closure.engine:box-y a) (closure.engine:box-height a) -1d0)))
          (gap-x (round (+ (closure.engine:box-x a) (closure.engine:box-width a))))
          (gap-y (round (+ (closure.engine:box-y a) 4d0))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (format t "~&  row rule pixel ~A,~A ~A ~A ~A~%" x y r g b)
        (check "the row rule is painted" (and (< r 180) (< g 180) (< b 180))))
      (multiple-value-bind (r g b) (png-rgb path gap-x gap-y)
        (format t "~&  column gap pixel ~A,~A ~A ~A ~A~%" gap-x gap-y r g b)
        (check "rules=rows does not paint a column rule"
               (not (and (< (abs (- r 128)) 24)
                         (< (abs (- g 128)) 24)
                         (< (abs (- b 128)) 24))))))))

(defun test-table-border-attr ()
  (let* ((html "<table id='t' border='1'><tr><td id='a'>One</td><td>Two</td></tr></table>")
         (path "/tmp/closure-engine-table-border.png")
         (root (closure.engine:render-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (table (closure.engine:find-box root "t"))
         (cell (closure.engine:find-box root "a")))
    (check "a border attribute sizes the table like Chromium"
           (and table cell
                (~ (closure.engine:box-width table) 70.875d0 0.5d0)
                (~ (closure.engine:box-height table) 28d0)
                (~ (closure.engine:box-x cell) 3d0)
                (~ (closure.engine:box-y cell) 3d0)
                (~ (closure.engine:box-width cell) 30.65625d0 0.5d0)
                (~ (closure.engine:box-height cell) 22d0)))
    (multiple-value-bind (r g b) (png-rgb path 0 0)
      (check "the table frame is painted"
             (and (< r 230) (< g 230) (< b 230))))
    (multiple-value-bind (r g b) (png-rgb path 3 3)
      (check "the cell border is darker than the frame"
             (and (< r 80) (< g 80) (< b 80))))
    (multiple-value-bind (r g b) (png-rgb path 28 8)
      (check "the cell interior stays empty"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-table-border-invalid ()
  (flet ((measure (attr)
           (let* ((html (format nil "<table id='t'~A><tr><td id='a'>One</td><td>Two</td></tr></table>"
                                attr))
                  (root (closure.engine:layout-html html :width 200 :height 80
                                                   :stylesheet "body{margin:0}"))
                  (table (closure.engine:find-box root "t"))
                  (cell (closure.engine:find-box root "a")))
             (list table cell
                   (and table (closure.engine:box-width table))
                   (and table (closure.engine:box-height table))
                   (and cell (closure.engine:box-x cell))
                   (and cell (closure.engine:box-y cell))
                   (and cell (closure.engine::computed-bt (closure.engine::box-style cell)))
                   (and table (closure.engine::computed-bt (closure.engine::box-style table)))))))
    (let ((one (measure " border='1'"))
          (bare (measure " border"))
          (empty (measure " border=''"))
          (named (measure " border='foo'"))
          (negative (measure " border='-1'"))
          (thick (measure " border='2'"))
          (plain (measure "")))
      (check "border, empty, invalid, and negative border attributes match border=1"
             (and (first one) (second one)
                  (every (lambda (got)
                           (and (first got) (second got)
                                (~ (third got) (third one) 0.01d0)
                                (~ (fourth got) (fourth one) 0.01d0)
                                (~ (fifth got) (fifth one) 0.01d0)
                                (~ (sixth got) (sixth one) 0.01d0)
                                (~ (seventh got) 1d0 0.01d0)
                                (~ (eighth got) 1d0 0.01d0)))
                         (list bare empty named negative))))
      (check "border=2 thickens the frame and keeps a 1px cell border"
             (and (first thick) (second thick)
                  (~ (eighth thick) 2d0 0.01d0)
                  (~ (seventh thick) 1d0 0.01d0)
                  (~ (fifth thick) (+ (fifth one) 1d0) 0.01d0)
                  (~ (sixth thick) (+ (sixth one) 1d0) 0.01d0)))
      (check "a table without a border attribute draws no frame"
             (and (first plain) (second plain)
                  (~ (eighth plain) 3d0 0.01d0)
                  (eq (closure.engine::computed-bts (closure.engine::box-style (first plain)))
                      :none)
                  (< (fifth plain) (fifth one))))
      (let* ((root (closure.engine:layout-html
                    "<table id='t'><tr><td id='a'>One</td><td>Two</td></tr></table>"
                    :width 200 :height 80
                    :stylesheet "body{margin:0}
                                 table{border-width:1px;border-style:outset}
                                 td{border-width:1px;border-style:inset}"))
             (table (closure.engine:find-box root "t"))
             (cell (closure.engine:find-box root "a")))
        (check "an empty border attribute matches border-style outset and inset"
               (and table cell (first empty)
                    (~ (closure.engine:box-width table) (third empty) 0.01d0)
                    (~ (closure.engine:box-height table) (fourth empty) 0.01d0)
                    (~ (closure.engine:box-x cell) (fifth empty) 0.01d0)
                    (~ (closure.engine:box-y cell) (sixth empty) 0.01d0)
                    (eq (closure.engine::computed-bts (closure.engine::box-style table)) :outset)
                    (eq (closure.engine::computed-bts (closure.engine::box-style cell)) :inset)))))))

(defun test-frameset ()
  (let* ((root (closure.engine:layout-html
                "<frameset id='fs' cols='100,*'><frame id='a'></frame><frame id='b'></frame><noframes id='nf'>fallback</noframes></frameset>"
                :width 800 :height 400))
         (set (closure.engine:find-box root "fs"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (fallback (closure.engine:find-box root "nf"))
         (stars (closure.engine:layout-html
                 "<frameset cols='2*,*'><frame id='a'></frame><frame id='b'></frame></frameset>"
                 :width 800 :height 300))
         (sa (closure.engine:find-box stars "a"))
         (sb (closure.engine:find-box stars "b"))
         (nested (closure.engine:layout-html
                  "<frameset cols='100,*' border='0'><frame id='a'></frame><frameset rows='80,*' border='0'><frame id='r1'></frame><frame id='r2'></frame></frameset></frameset>"
                  :width 800 :height 400))
         (na (closure.engine:find-box nested "a"))
         (r1 (closure.engine:find-box nested "r1"))
         (r2 (closure.engine:find-box nested "r2")))
    (check "frameset, frames, and no fallback" (and set a b (not fallback) sa sb na r1 r2))
    (check "the default border leaves a 6px gap and the star takes the rest"
           (and set a b
                (~ (closure.engine:box-width set) 800d0)
                (~ (closure.engine:box-height set) 400d0)
                (~ (closure.engine:box-width a) 100d0)
                (~ (closure.engine:box-height a) 400d0)
                (~ (closure.engine:box-x b) 106d0)
                (~ (closure.engine:box-width b) 694d0)))
    (check "star columns split the space that remains after the gap"
           (and sa sb
                (~ (closure.engine:box-width sa) 529d0)
                (~ (closure.engine:box-x sb) 535d0)
                (~ (closure.engine:box-width sb) 265d0)))
    (let ((path "/tmp/closure-engine-frameset.png"))
      (closure.engine:render-html
       "<frameset cols='100,*'><frame></frame><frame></frame></frameset>"
       :width 200 :height 80
       :output path)
      (multiple-value-bind (r g b) (png-rgb path 100 20)
        (check "the frameset border starts dark gray"
               (and (< (abs (- r 170)) 12)
                    (< (abs (- g 170)) 12)
                    (< (abs (- b 170)) 12))))
      (multiple-value-bind (r g b) (png-rgb path 102 20)
        (check "the frameset border is gray"
               (and (< (abs (- r 208)) 12)
                    (< (abs (- g 208)) 12)
                    (< (abs (- b 208)) 12))))
      (multiple-value-bind (r g b) (png-rgb path 105 20)
        (check "the frameset border ends black"
               (and (< r 20) (< g 20) (< b 20))))
      (multiple-value-bind (r g b) (png-rgb path 90 20)
        (check "a frame stays empty beside the border"
               (and (> r 240) (> g 240) (> b 240)))))
    (let ((path "/tmp/closure-engine-frameset-hidden.png")
          (shown "/tmp/closure-engine-frameset-visible.png")
          (doc "/tmp/closure-engine-frameset-red.html"))
      (with-open-file (s doc :direction :output :if-exists :supersede :if-does-not-exist :create)
        (write-string "<div style='width:40px;height:20px;background:red'></div>" s))
      (closure.engine:render-html
       (format nil "<frameset cols='100%' style='visibility:hidden'><frame src='file://~A'></frame></frameset>" doc)
       :width 80 :height 40 :output path)
      (closure.engine:render-html
       (format nil "<frameset cols='100%'><frame src='file://~A'></frame></frameset>" doc)
       :width 80 :height 40 :output shown)
      (multiple-value-bind (r g b) (png-rgb path 8 8)
        (check "a hidden frameset paints nothing"
               (and (> r 240) (> g 240) (> b 240))))
      (multiple-value-bind (r g b) (png-rgb shown 8 8)
        (check "a visible frameset still paints its frame"
               (and (> r 180) (< g 40) (< b 40)))))
    (check "a nested frameset fills its cell, and border 0 has no gap"
           (and na r1 r2
                (~ (closure.engine:box-width na) 100d0)
                (~ (closure.engine:box-x r1) 100d0)
                (~ (closure.engine:box-width r1) 700d0)
                (~ (closure.engine:box-height r1) 80d0)
                (~ (closure.engine:box-y r2) 80d0)
                (~ (closure.engine:box-height r2) 320d0)))))

(defun test-frameset-large-cols ()
  (let ((green "/tmp/closure-engine-large-cols-green.html")
        (red "/tmp/closure-engine-large-cols-red.html")
        (page "/tmp/closure-engine-large-cols.html")
        (out "/tmp/closure-engine-large-cols.png")
        (canvas "/tmp/closure-engine-body-canvas.png"))
    (with-open-file (s green :direction :output :if-exists :supersede
                             :if-does-not-exist :create)
      (write-string "<style>body{background:green}</style>" s))
    (with-open-file (s red :direction :output :if-exists :supersede
                           :if-does-not-exist :create)
      (write-string "<style>body{background:red}</style>" s))
    (let* ((html "<frameset cols='4294967227%,*' frameborder='0'><frame id='a' src='closure-engine-large-cols-green.html'></frame><frame id='b' src='closure-engine-large-cols-red.html'></frame></frameset>")
           (root (closure.engine:layout-html html :width 800 :height 600))
           (a (closure.engine:find-box root "a"))
           (b (closure.engine:find-box root "b"))
           (rows (closure.engine:layout-html
                  "<frameset rows='4294967227%,*' frameborder='no'><frame id='a'></frame><frame id='b'></frame></frameset>"
                  :width 400 :height 300))
           (ra (closure.engine:find-box rows "a"))
           (rb (closure.engine:find-box rows "b")))
      (check "large frameset cols boxes" (and a b ra rb))
      (check "a huge percentage column fills the frameset and collapses the next column"
             (and a b
                  (~ (closure.engine:box-width a) 800d0)
                  (~ (closure.engine:box-height a) 600d0)
                  (~ (closure.engine:box-x b) 800d0)
                  (~ (closure.engine:box-width b) 0d0)))
      (check "a huge percentage row fills the frameset when frameborder is no"
             (and ra rb
                  (~ (closure.engine:box-height ra) 300d0)
                  (~ (closure.engine:box-y rb) 300d0)
                  (~ (closure.engine:box-height rb) 0d0))))
    (closure.engine:render-html
     "<style>body{background:green}</style>"
     :width 80 :height 40 :output canvas)
    (multiple-value-bind (r g b) (png-rgb canvas 70 30)
      (check "an empty body background fills the viewport"
             (and (< r 40) (> g 80) (< b 40))))
    (closure.engine:render-html
     "<style>html{contain:paint}body{background:green}</style><body>x</body>"
     :width 80 :height 40 :output canvas)
    (multiple-value-bind (r g b) (png-rgb canvas 70 30)
      (check "a contained root does not propagate the body background"
             (and (> r 240) (> g 240) (> b 240))))
    (with-open-file (s page :direction :output :if-exists :supersede
                            :if-does-not-exist :create)
      (write-string "<frameset cols='4294967227%,*' frameborder='0'><frame src='closure-engine-large-cols-green.html'></frame><frame src='closure-engine-large-cols-red.html'></frame></frameset>" s))
    (closure.engine:render-html
     (uiop:read-file-string page)
     :width 800 :height 600
     :base "file:///tmp/closure-engine-large-cols.html"
     :output out)
    (multiple-value-bind (r g b) (png-rgb out 790 20)
      (check "the overflowing first frame paints across the viewport"
             (and (< r 40) (> g 80) (< b 40))))))

(defun test-embed-paint ()
  (let ((path "/tmp/closure-engine-embed.png"))
    (closure.engine:render-html
     "<embed src='square.png' width='40' height='20'>"
     :width 80 :height 40
     :stylesheet "body{margin:0}"
     :base (fixture-url "page.html")
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 10 10)
      (check "an embed paints its image" (and (> r 180) (< g 40) (< b 40))))))

(defun test-embed-size ()
  (let* ((root (closure.engine:layout-html
                "<embed id='e0' width='40' height='20'><embed id='e2' src='square.png'><embed id='e3' src='square.png' width='40' height='20'><iframe id='f0'></iframe><iframe id='f1' width='80' height='40'></iframe><iframe id='f2' width='80' height='40'></iframe><object id='o1' width='70' height='25'></object>"
                :width 1024 :height 200
                :stylesheet "body{margin:0} iframe#f2{width:50px;height:30px}"
                :base (fixture-url "page.html")))
         (empty (closure.engine:find-box root "e0"))
         (intrinsic (closure.engine:find-box root "e2"))
         (sized (closure.engine:find-box root "e3"))
         (frame (closure.engine:find-box root "f1"))
         (styled (closure.engine:find-box root "f2"))
         (object (closure.engine:find-box root "o1")))
    (check "embed and sized frames" (and intrinsic sized frame styled object))
    (check "an embed without a resource takes no space"
           (not empty))
    (check "an embed uses its image, or the width and height attributes"
           (and intrinsic sized
                (~ (closure.engine:box-width intrinsic) 20d0)
                (~ (closure.engine:box-height intrinsic) 20d0)
                (~ (closure.engine:box-width sized) 40d0)
                (~ (closure.engine:box-height sized) 20d0)))
    (check "iframe and object attributes beat the default size, and author CSS wins"
           (and frame styled object
                (~ (closure.engine:box-width frame) 84d0)
                (~ (closure.engine:box-height frame) 44d0)
                (~ (closure.engine:box-width styled) 54d0)
                (~ (closure.engine:box-height styled) 34d0)
                (~ (closure.engine:box-width object) 70d0)
                (~ (closure.engine:box-height object) 25d0)))))

(defun test-obsolete-tail ()
  (let* ((root (closure.engine:layout-html
                "<p id='t'><tt id='tt'>tt</tt> <blink id='bl'>blink</blink></p><p id='g'><image id='im' src='square.png' width='20' height='20'></image></p><isindex id='is' prompt='Find'><p id='a'>after</p><plaintext id='pl'>one
two</plaintext></body></html>"
                :width 1024 :height 300
                :stylesheet "body{margin:0}"
                :base (fixture-url "page.html")))
         (tt (closure.engine:find-box root "tt"))
         (blink (closure.engine:find-box root "bl"))
         (image (closure.engine:find-box root "im"))
         (line (closure.engine:find-box root "g"))
         (index (closure.engine:find-box root "is"))
         (after (closure.engine:find-box root "a"))
         (plain (closure.engine:find-box root "pl")))
    (check "tt, blink, image, and plaintext" (and tt blink image line after plain))
    (check "tt is 13px monospace and blink is an ordinary word"
           (and tt blink
                (~ (closure.engine::computed-font-size (closure.engine::box-style tt)) 13d0)
                (~ (closure.engine:box-width tt) 15.61d0 0.1d0)
                (~ (closure.engine:box-y tt) 17d0)
                (~ (closure.engine:box-width blink) 32.89d0 0.1d0)
                (~ (closure.engine:box-x blink) 19.61d0 0.1d0)))
    (check "image is an img and the line is 24 tall"
           (and image line
                (string= (closure.engine::box-tag image) "img")
                (~ (closure.engine:box-width image) 20d0)
                (~ (closure.engine:box-height image) 20d0)
                (~ (closure.engine:box-height line) 24d0)))
    (check "isindex adds no search form, and plaintext is two preformatted lines"
           (and (not index) after plain
                (~ (closure.engine:box-y after) 90d0)
                (~ (closure.engine:box-height after) 18d0)
                (~ (closure.engine:box-y plain) 124d0)
                (~ (closure.engine:box-height plain) 34d0)))))

(defun test-listing-abbr ()
  (let* ((root (closure.engine:layout-html
                "<p><abbr id='a' title='B'>abbr</abbr> <acronym id='c' title='A'>acro</acronym> <abbr id='b'>no</abbr></p><listing id='ls'>one
two</listing><xmp id='xm'>one
two</xmp><p id='n' style='width:40px'><nobr id='nb'>nobr text</nobr></p>"
                :width 1024 :height 400
                :stylesheet "body{margin:0}"))
         (abbr (closure.engine:find-box root "a"))
         (acro (closure.engine:find-box root "c"))
         (bare (closure.engine:find-box root "b"))
         (listing (closure.engine:find-box root "ls"))
         (xmp (closure.engine:find-box root "xm"))
         (narrow (closure.engine:find-box root "n"))
         (nobr-right (labels ((edge (b)
                                (let ((here (if (and b
                                                     (string= (or (closure.engine::box-tag b) "") "nobr")
                                                     (closure.engine::box-text b))
                                                (+ (closure.engine:box-x b)
                                                   (closure.engine:box-width b))
                                                0d0)))
                                  (dolist (c (and b (closure.engine::box-children b)))
                                    (setf here (max here (edge c))))
                                  here)))
                       (edge root))))
    (check "listing, xmp, abbr, and nobr" (and abbr acro bare listing xmp narrow))
    (check "a titled abbr and acronym are dotted underlines"
           (and abbr acro bare
                (eq (closure.engine::computed-text-decoration (closure.engine::box-style abbr))
                    :underline)
                (eq (closure.engine::computed-text-decoration-style (closure.engine::box-style abbr))
                    :dotted)
                (eq (closure.engine::computed-text-decoration-style (closure.engine::box-style acro))
                    :dotted)
                (eq (closure.engine::computed-text-decoration (closure.engine::box-style bare))
                    :none)
                (~ (closure.engine:box-width abbr) 28.44d0 0.1d0)
                (~ (closure.engine:box-width acro) 27.53d0 0.1d0)))
    (check "listing and xmp are two monospace lines with a 13px margin"
           (and listing xmp
                (~ (closure.engine:box-y listing) 50d0)
                (~ (closure.engine:box-height listing) 34d0)
                (~ (closure.engine:box-y xmp) 97d0)
                (~ (closure.engine:box-height xmp) 34d0)
                (~ (closure.engine::computed-font-size (closure.engine::box-style listing)) 13d0)))
    (check "nobr stays on one line and overflows a narrow paragraph"
           (and narrow
                (~ (closure.engine:box-height narrow) 18d0)
                (~ nobr-right 57.33d0 0.1d0)))))

(defun test-font-marquee ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'><strike id='s'>strike</strike></p><p id='g'><font id='f' size='7' color='red'>font</font> <font id='r' size='+2'>plus</font> <font id='m' size='3' face='monospace'>mono</font></p><p id='q'><marquee id='mq'>scroll</marquee></p><p><font id='o' size='7' style='font-size:12px'>x</font></p>"
                :width 1024 :height 300
                :stylesheet "body{margin:0} p{margin:0}"))
         (strike (closure.engine:find-box root "s"))
         (para (closure.engine:find-box root "g"))
         (font (closure.engine:find-box root "f"))
         (plus (closure.engine:find-box root "r"))
         (mono (closure.engine:find-box root "m"))
         (line (closure.engine:find-box root "q"))
         (marquee (closure.engine:find-box root "mq"))
         (over (closure.engine:find-box root "o"))
         (color (and font (closure.engine::computed-color (closure.engine::box-style font)))))
    (check "font, strike, and marquee" (and strike para font plus mono line marquee over))
    (check "strike is struck through at the same width as a browser"
           (and strike
                (eq (closure.engine::computed-text-decoration (closure.engine::box-style strike))
                    :line-through)
                (~ (closure.engine:box-width strike) 35.55d0 0.1d0)
                (~ (closure.engine:box-height strike) 17d0)))
    (check "font size 7 is 48px red and the line is 55 tall"
           (and font para color
                (~ (closure.engine::computed-font-size (closure.engine::box-style font)) 48d0)
                (~ (first color) 1d0 0.01d0)
                (~ (second color) 0d0 0.01d0)
                (~ (closure.engine:box-width font) 77.33d0 0.1d0)
                (~ (closure.engine:box-height font) 53d0)
                (~ (closure.engine:box-y font) 19d0)
                (~ (closure.engine:box-height para) 55d0)))
    (check "a relative font size and a monospace face use the browser tables"
           (and plus mono
                (~ (closure.engine::computed-font-size (closure.engine::box-style plus)) 24d0)
                (~ (closure.engine:box-y plus) 41d0)
                (~ (closure.engine::computed-font-size (closure.engine::box-style mono)) 13d0)
                (~ (closure.engine:box-width mono) 31.2d0 0.1d0)))
    (check "an author font-size beats the size attribute"
           (and over (~ (closure.engine::computed-font-size (closure.engine::box-style over)) 12d0)))
    (check "a marquee fills the line and the line is 22 tall"
           (and marquee line
                (~ (closure.engine:box-width marquee) 1024d0)
                (~ (closure.engine:box-height marquee) 18d0)
                (~ (closure.engine:box-height line) 22d0)))))

(defun test-replaced-widgets ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'><video id='v'></video> <canvas id='c'></canvas> <progress id='g'></progress> <meter id='m'></meter></p><audio id='a'></audio>"
                :width 1024 :height 220
                :stylesheet "body{margin:0} p{margin:0}"))
         (video (closure.engine:find-box root "v"))
         (canvas (closure.engine:find-box root "c"))
         (progress (closure.engine:find-box root "g"))
         (meter (closure.engine:find-box root "m"))
         (audio (closure.engine:find-box root "a"))
         (para (closure.engine:find-box root "p")))
    (check "replaced widgets" (and video canvas progress meter para))
    (check "the video line is 154px, the progress line gap does not stretch it"
           (and para (~ (closure.engine:box-height para) 154d0 0.2d0)))
    (check "video and canvas are 300 by 150"
           (and video canvas
                (~ (closure.engine:box-width video) 300d0)
                (~ (closure.engine:box-height video) 150d0)
                (~ (closure.engine:box-width canvas) 300d0)
                (~ (closure.engine:box-height canvas) 150d0)
                (~ (closure.engine:box-x canvas) 304d0)))
    (check "progress is 160 by 16 and sits 0.2em below the video baseline"
           (and progress video
                (~ (closure.engine:box-width progress) 160d0)
                (~ (closure.engine:box-height progress) 16d0)
                (~ (- (closure.engine:box-y progress) (closure.engine:box-y video)) 137.2d0 0.2d0)))
    (check "meter is 80 by 16 on that same line"
           (and meter progress
                (~ (closure.engine:box-width meter) 80d0)
                (~ (closure.engine:box-height meter) 16d0)
                (~ (closure.engine:box-y meter) (closure.engine:box-y progress) 0.2d0)))
    (check "audio is not shown"
           (not audio))))

(defun test-check-line ()
  (let* ((root (closure.engine:layout-html
                "<p id='p' style='margin:0'><input id='c' type='checkbox'><input id='s' type='submit' value='Go'></p>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (para (closure.engine:find-box root "p"))
         (check (closure.engine:find-box root "c"))
         (submit (closure.engine:find-box root "s")))
    (check "checkbox line and controls" (and para check submit))
    (check "a checkbox margin stretches the line to 22px"
           (and para (~ (closure.engine:box-height para) 22d0)))
    (check "the checkbox sits 3px below the line"
           (and para check
                (~ (- (closure.engine:box-y check) (closure.engine:box-y para)) 3d0)))
    (check "the submit sits 1px below that line"
           (and para submit
                (~ (- (closure.engine:box-y submit) (closure.engine:box-y para)) 1d0 0.2d0)))))

(defun test-disabled-check ()
  (let ((path "/tmp/closure-engine-disabled-check.png"))
    (closure.engine:render-html
     "<input type='checkbox' checked disabled style='margin:0;display:block'>
      <input type='checkbox' disabled style='margin:0;display:block'>
      <input type='checkbox' checked style='margin:0;display:block'>"
     :width 40 :height 60
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 2 2)
      (check "a disabled checked box is gray"
             (and (> r 180) (< r 230)
                  (< (abs (- r g)) 8)
                  (< (abs (- r b)) 8))))
    (multiple-value-bind (r g b) (png-rgb path 6 19)
      (check "a disabled unchecked box is light"
             (and (> r 230) (> g 230) (> b 230))))
    (multiple-value-bind (r g b) (png-rgb path 6 28)
      (declare (ignore g))
      (check "an enabled checked box stays blue"
             (and (< r 40) (> b 200))))))

(defun test-checkbox-round ()
  (let ((path "/tmp/closure-engine-checkbox.png"))
    (closure.engine:render-html
     "<input type='checkbox' checked style='margin:0;display:block'>"
     :width 40 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 4 4)
      (declare (ignore g))
      (check "a checked checkbox is blue inside"
             (and (< r 40) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 0 0)
      (declare (ignore g))
      (check "a checkbox corner is rounded"
             (and (> r 140) (< r 220) (> b 200))))))

(defun test-radio-shape ()
  (let ((path "/tmp/closure-engine-radio.png"))
    (closure.engine:render-html
     "<p style='margin:0'><input type='radio' checked><input type='radio'></p>"
     :width 80 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 5 3)
      (check "a radio has no square border"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b) (png-rgb path 11 9)
      (declare (ignore g))
      (check "a checked radio is a blue disc"
             (and (< r 40) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 32 9)
      (check "an unchecked radio is white inside"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b) (png-rgb path 26 9)
      (check "an unchecked radio has a round edge"
             (and (< r 210) (< g 210) (< b 210))))))

(defun test-check-paint ()
  (let ((path "/tmp/closure-engine-checks.png"))
    (closure.engine:render-html
     "<input type='checkbox' checked><input type='checkbox'><input type='radio' checked>"
     :width 40 :height 50
     :stylesheet "body{margin:0} input{display:block}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 6 6)
      (declare (ignore g))
      (check "a checked checkbox is blue" (and (< r 40) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 10 22)
      (check "an unchecked checkbox is white inside" (and (> r 250) (> g 250) (> b 250))))
    (multiple-value-bind (r g b) (png-rgb path 11 38)
      (declare (ignore g))
      (check "a checked radio is blue" (and (< r 40) (> b 200))))))

(defun test-radio-group ()
  (flet ((checked-p (root id)
           (let ((box (closure.engine:find-box root id)))
             (and box
                  (closure.engine::dom-attr (closure.engine::box-element box) "checked")
                  t))))
    (let ((root (closure.engine:layout-html
                 "<input id=a type=radio name=team checked>
                  <input id=b type=Radio name=Team checked>
                  <input id=c type=radio name='' checked>
                  <input id=d type=radio name='' checked>
                  <input id=e type=radio checked>
                  <input id=f type=radio checked>
                  <form id=one><input id=g type=radio name=team checked></form>
                  <form id=two><input id=h type=radio name=team checked></form>
                  <input id=i type=radio name=team form=one checked>
                  <input id=j type=radio name=team form=two checked>
                  <div id=slot></div>
                  <input id=keep type=radio name=pick checked>
                  <div id=after></div>
                  <script>
                    document.getElementById('slot').innerHTML =
                      '<input id=early type=radio name=pick checked>';
                    document.getElementById('after').innerHTML =
                      '<input id=late type=radio name=pick checked>';
                  </script>"
                 :width 480 :height 240)))
      (check "radios with different or empty names stay independently checked"
             (and (checked-p root "a")
                  (checked-p root "b")
                  (checked-p root "c")
                  (checked-p root "d")
                  (checked-p root "e")
                  (checked-p root "f")))
      (check "a later radio associated by form wins inside that form only"
             (and (not (checked-p root "g"))
                  (not (checked-p root "h"))
                  (checked-p root "i")
                  (checked-p root "j")))
      (check "a checked radio already in the group stays checked when another is inserted"
             (and (checked-p root "keep")
                  (not (checked-p root "early"))
                  (not (checked-p root "late")))))))

(defun test-label-activation ()
  (flet ((checked-p (root id)
           (let ((box (closure.engine:find-box root id)))
             (and box
                  (closure.engine::dom-attr (closure.engine::box-element box) "checked")
                  t))))
    (let ((root (closure.engine:layout-html
                 "<label id=wrap>On <input id=nested type=checkbox></label>
                  <label id=off for=locked>Locked</label>
                  <input id=locked type=checkbox disabled>
                  <label id=pick for=b>B</label>
                  <input id=a type=radio name=g checked>
                  <input id=b type=radio name=g>
                  <label id=named for=target>Named <input id=inside type=checkbox></label>
                  <span id=target>no</span>
                  <script>
                    document.getElementById('wrap').click();
                    document.getElementById('off').click();
                    document.getElementById('pick').click();
                    document.getElementById('named').click();
                  </script>"
                 :width 400 :height 120)))
      (check "a wrapping label click checks its nested checkbox"
             (checked-p root "nested"))
      (check "a label does not toggle a disabled checkbox"
             (not (checked-p root "locked")))
      (check "a label click checks its radio and unchecks the group"
             (and (checked-p root "b")
                  (not (checked-p root "a"))))
      (check "for ignores a non-labelable id and does not fall back to a descendant"
             (not (checked-p root "inside"))))))

(defun test-select-arrow ()
  (let ((path "/tmp/closure-engine-select.png"))
    (closure.engine:render-html
     "<select><option>Blue</option></select>"
     :width 80 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 39 10)
      (check "the select paints a dark arrow" (and (< r 40) (< g 40) (< b 40))))))

(defun test-circle-marker ()
  (let ((path "/tmp/closure-engine-circle.png"))
    (closure.engine:render-html
     "<!DOCTYPE html><ul type='circle' style='margin:0;padding-left:40px'><li>Ring</li></ul>"
     :width 120 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 42 8)
      (declare (ignore g b))
      (check "a circle marker has a dark ring" (< r 80)))
    (multiple-value-bind (r g b) (png-rgb path 45 8)
      (declare (ignore g b))
      (check "a circle marker is hollow" (> r 140)))
    (multiple-value-bind (r g b) (png-rgb path 33 8)
      (check "a circle marker does not grow a line"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-disabled-button ()
  (let ((path "/tmp/closure-engine-disabled-button.png"))
    (closure.engine:render-html
     "<button disabled>OK</button>"
     :width 80 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 8 1)
      (check "a disabled button face is light"
             (and (< (abs (- r 238)) 12)
                  (< (abs (- g 238)) 12)
                  (< (abs (- b 238)) 12))))
    (multiple-value-bind (r g b) (png-rgb path 8 0)
      (check "a disabled button edge is a light gray"
             (and (> r 180) (< r 230)
                  (< (abs (- r g)) 8)
                  (< (abs (- r b)) 8))))))

(defun test-button-border ()
  (let ((path "/tmp/closure-engine-button-border.png"))
    (closure.engine:render-html
     "<button>OK</button>"
     :width 80 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 8 0)
      (check "a button edge is the gray hairline"
             (and (< (abs (- r 118)) 16)
                  (< (abs (- g 118)) 16)
                  (< (abs (- b 118)) 16))))
    (multiple-value-bind (r g b) (png-rgb path 8 1)
      (check "the button interior stays the button gray"
             (and (> r 220) (> g 220) (> b 220) (< r 250))))
    (multiple-value-bind (r g b) (png-rgb path 8 20)
      (check "the button bottom edge is the same hairline"
             (and (< (abs (- r 118)) 16)
                  (< (abs (- g 118)) 16)
                  (< (abs (- b 118)) 16))))
    (multiple-value-bind (r g b) (png-rgb path 0 0)
      (check "the button corner is rounded"
             (and (> r 200) (> g 200) (> b 200))))
    (closure.engine:render-html
     "<button>OK</button>"
     :width 200 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 120 8)
      (check "the button background stops at the button"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-textarea-grip ()
  (let ((path "/tmp/closure-engine-textarea-grip.png"))
    (closure.engine:render-html
     "<textarea>note</textarea>"
     :width 200 :height 80
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 178 31)
      (check "a textarea paints the upper grip mark"
             (and (< (abs (- r 102)) 12)
                  (< (abs (- g 102)) 12)
                  (< (abs (- b 102)) 12))))
    (multiple-value-bind (r g b) (png-rgb path 172 37)
      (check "a textarea paints the lower grip mark"
             (and (< (abs (- r 102)) 12)
                  (< (abs (- g 102)) 12)
                  (< (abs (- b 102)) 12))))
    (multiple-value-bind (r g b) (png-rgb path 176 37)
      (check "a textarea paints the second grip mark"
             (and (< (abs (- r 102)) 12)
                  (< (abs (- g 102)) 12)
                  (< (abs (- b 102)) 12))))
    (multiple-value-bind (r g b) (png-rgb path 170 30)
      (check "the grip leaves the field white beside it"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-password-paint ()
  (let ((path "/tmp/closure-engine-password.png"))
    (closure.engine:render-html
     "<input type='password' value='secret'>"
     :width 200 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 6 9)
      (check "a password paints a disc for each character"
             (and (< r 20) (< g 20) (< b 20))))
    (multiple-value-bind (r g b) (png-rgb path 11 9)
      (check "the next password disc is painted"
             (and (< r 20) (< g 20) (< b 20))))
    (multiple-value-bind (r g b) (png-rgb path 8 9)
      (check "password discs stay separate"
             (and (> r 240) (> g 240) (> b 240))))
    (closure.engine:render-html
     "<input type='password'>"
     :width 200 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 6 9)
      (check "an empty password stays blank"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-image-input ()
  (let* ((path "/tmp/closure-engine-image-input.png")
         (root (closure.engine:render-html
                (format nil "<input id='i' type='image' src='~A' alt='go'>" (fixture-url "square.png"))
                :width 80 :height 40
                :stylesheet "body{margin:0}"
                :output path))
         (box (closure.engine:find-box root "i")))
    (check "an image input is the image size"
           (and box
                (~ (closure.engine:box-width box) 20d0 1d0)
                (~ (closure.engine:box-height box) 20d0 1d0)))
    (multiple-value-bind (r g b) (png-rgb path 4 4)
      (check "an image input paints its image"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb path 30 4)
      (check "an image input does not draw a text field"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-select-list ()
  (let* ((path "/tmp/closure-engine-select-list.png")
         (root (closure.engine:render-html
                "<select id='s' size='4'><option>Red</option><option selected>Blue</option><option>Green</option><option>Gold</option></select>"
                :width 120 :height 100
                :stylesheet "body{margin:0}"
                :output path))
         (box (closure.engine:find-box root "s")))
    (check "a list select is four rows tall"
           (and box (~ (closure.engine:box-height box) 70d0 1d0)
                (< (closure.engine:box-width box) 80d0)))
    (multiple-value-bind (r g b) (png-rgb path 40 8)
      (check "an unselected option stays white"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b) (png-rgb path 40 22)
      (check "the selected option is gray"
             (and (< (abs (- r 206)) 16)
                  (< (abs (- g 206)) 16)
                  (< (abs (- b 206)) 16))))
    (multiple-value-bind (r g b) (png-rgb path 10 69)
      (check "a list select keeps its border"
             (and (< (abs (- r 118)) 16)
                  (< (abs (- g 118)) 16)
                  (< (abs (- b 118)) 16))))))

(defun test-select-empty-hidden-option ()
  (flet ((box-of (html id)
           (closure.engine:find-box
            (closure.engine:layout-html html :width 320 :height 120
                                       :stylesheet "body{margin:0}")
            id)))
    (let* ((empty-drop (box-of "<select id='s'></select>" "s"))
           (hidden-drop (box-of
                         "<select id='s'><option style='display:none'>very wide hidden label</option></select>"
                         "s"))
           (empty-list (box-of "<select id='s' size='3'></select>" "s"))
           (hidden-list (box-of
                         "<select id='s' size='3'><optgroup style='display:none' label='very wide hidden group'><option>very wide hidden label</option></optgroup></select>"
                         "s"))
           (visible-list (box-of
                          "<select id='s' size='3'><option style='display:none'>very wide hidden label</option><option>A</option></select>"
                          "s"))
           (plain-list (box-of
                        "<select id='s' size='3'><option>A</option></select>"
                        "s"))
           (hidden-el (closure.engine::box-element hidden-drop)))
      (check "a dropdown ignores a display:none option when choosing its width"
             (and empty-drop hidden-drop
                  (~ (closure.engine:box-width empty-drop)
                     (closure.engine:box-width hidden-drop) 0.5d0)))
      (check "a list select ignores a display:none optgroup when choosing its width"
             (and empty-list hidden-list
                  (~ (closure.engine:box-width empty-list)
                     (closure.engine:box-width hidden-list) 0.5d0)
                  (~ (closure.engine:box-height empty-list)
                     (closure.engine:box-height hidden-list) 0.5d0)))
      (check "a visible option still sizes a list after a hidden wider option"
             (and visible-list plain-list
                  (~ (closure.engine:box-width visible-list)
                     (closure.engine:box-width plain-list) 0.5d0)))
      (check "a hidden option remains the submitted value of an otherwise empty dropdown"
             (and hidden-el
                  (equal "very wide hidden label"
                         (closure.engine::form-control-value hidden-el))
                  (equal "" (closure.engine::control-label hidden-el)))))))

(defun test-select-sizing-blank-option ()
  (let* ((wide (closure.engine:layout-html
                "<select id='w'><option>some wide option</option></select>"
                :width 240 :height 40
                :stylesheet "body{margin:0}"))
         (blank (closure.engine:layout-html
                 "<select id='b'><option selected></option>
                  <option>some wide option</option></select>"
                 :width 240 :height 40
                 :stylesheet "body{margin:0}"))
         (wide-box (closure.engine:find-box wide "w"))
         (blank-box (closure.engine:find-box blank "b"))
         (path "/tmp/closure-engine-select-transparent.png")
         (dark nil))
    (check "a dropdown stays as wide as its widest option when a blank option is selected"
           (and wide-box blank-box
                (~ (closure.engine:box-width wide-box)
                   (closure.engine:box-width blank-box) 0.5d0)
                (> (closure.engine:box-width blank-box) 80d0)))
    (closure.engine:render-html
     "<select style='color:transparent'><option>some wide option</option></select>"
     :width 160 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (loop for x from 3 to 40 do
      (loop for y from 4 to 14 do
        (multiple-value-bind (r g b) (png-rgb path x y)
          (when (and (< r 80) (< g 80) (< b 80))
            (setf dark t)))))
    (check "transparent select text leaves the control background"
           (not dark))))

(defun test-select-line-height-block-size ()
  (let* ((root (closure.engine:layout-html
                "<select id='plain' style='width:80px;line-height:40px;border:0;padding:0'></select>
                 <select id='padded' style='width:80px;line-height:40px;border:2px solid black;padding:3px 0'></select>
                 <select id='fixed' style='width:80px;height:18px;line-height:40px;border:0;padding:0'></select>
                 <select id='list' size='3' style='width:80px;line-height:40px;border:0;padding:0'><option>A</option><option>B</option><option>C</option></select>"
                :width 320 :height 220
                :stylesheet "body{margin:0}"))
         (plain (closure.engine:find-box root "plain"))
         (padded (closure.engine:find-box root "padded"))
         (fixed (closure.engine:find-box root "fixed"))
         (list (closure.engine:find-box root "list")))
    (check "a specified-width dropdown uses its line-height as the block size"
           (and plain (~ (closure.engine:box-height plain) 40d0)))
    (check "padding and border add to a select line-height block size"
           (and padded (~ (closure.engine:box-height padded) 50d0)))
    (check "a specified select height wins over line-height"
           (and fixed (~ (closure.engine:box-height fixed) 18d0)))
    (check "a list select stays taller than one line-height row"
           (and list (> (closure.engine:box-height list) 40d0)))))

(defun test-select-button-min-height ()
  (flet ((used-height (html id)
           (closure.engine:box-height
            (closure.engine:find-box
             (closure.engine:layout-html html :width 320 :height 220
                                        :stylesheet "body{margin:0}")
             id))))
    (let* ((natural (used-height "<select id='s'><option>A</option></select>" "s"))
           (grown (used-height
                   "<select id='s' style='min-height:80px'><option>A</option></select>"
                   "s"))
           (fixed (used-height
                   "<select id='s' style='height:80px'><option>A</option></select>"
                   "s"))
           (small (used-height
                   "<select id='s' style='min-height:4px'><option>A</option></select>"
                   "s"))
           (padded-min (used-height
                        "<select id='s' style='min-height:80px;padding:6px 0;border:3px solid black'><option>A</option></select>"
                        "s"))
           (padded-h (used-height
                      "<select id='s' style='height:80px;padding:6px 0;border:3px solid black'><option>A</option></select>"
                      "s"))
           (btn-min (used-height "<button id='b' style='min-height:80px'>Go</button>" "b"))
           (btn-h (used-height "<button id='b' style='height:80px'>Go</button>" "b"))
           (inp-min (used-height
                     "<input id='i' type='button' value='Go' style='min-height:80px'>"
                     "i"))
           (inp-h (used-height
                   "<input id='i' type='button' value='Go' style='height:80px'>"
                   "i"))
           (list-nat (used-height
                      "<select id='s' size='3'><option>A</option><option>B</option><option>C</option></select>"
                      "s"))
           (list-min (used-height
                      "<select id='s' size='3' style='min-height:8px'><option>A</option><option>B</option><option>C</option></select>"
                      "s")))
      (check "min-height grows a closed select to the same used height as height"
             (and grown fixed (~ grown fixed) (> grown natural)))
      (check "a min-height below the closed select's auto height leaves that height"
             (and small natural (~ small natural)))
      (check "content-box min-height still adds a select's padding and border"
             (and padded-min padded-h (~ padded-min padded-h) (> padded-min grown)))
      (check "min-height grows a button to the same used height as height"
             (and btn-min btn-h (~ btn-min btn-h)))
      (check "min-height on a border-box button input matches height"
             (and inp-min inp-h (~ inp-min inp-h) (~ inp-min 80d0)))
      (check "a list select keeps its row height when min-height is smaller"
             (and list-min list-nat (~ list-min list-nat))))))

(defun test-select-display-inline ()
  (let* ((css "body{margin:0}")
         (inline (closure.engine:layout-html
                  "<div id='d'><select id='s' style='display:inline'><option>A</option><option>wider label</option></select> tail</div>"
                  :width 320 :height 80
                  :stylesheet css))
         (plain (closure.engine:layout-html
                 "<div id='d'><select id='s'><option>A</option><option>wider label</option></select> tail</div>"
                 :width 320 :height 80
                 :stylesheet css))
         (listed (closure.engine:layout-html
                  "<select id='s' size='3' style='display:inline'><option>A</option><option>B</option><option>C</option></select>"
                  :width 320 :height 120
                  :stylesheet css))
         (rtl (closure.engine:layout-html
               "<div id='d' dir='rtl'><select id='s' style='display:inline'><option>A</option><option>wider label</option></select></div>"
               :width 320 :height 80
               :stylesheet css))
         (closed (closure.engine:find-box inline "s"))
         (normal (closure.engine:find-box plain "s"))
         (row (closure.engine:find-box inline "d"))
         (plain-row (closure.engine:find-box plain "d"))
         (listbox (closure.engine:find-box listed "s"))
         (rtl-box (closure.engine:find-box rtl "s")))
    (check "a display:inline select keeps the closed widget size"
           (and closed normal
                (~ (closure.engine:box-width closed) (closure.engine:box-width normal))
                (~ (closure.engine:box-height closed) (closure.engine:box-height normal))
                (< (closure.engine:box-width closed) 200d0)))
    (check "a display:inline select stays on one line with neighboring text"
           (and row plain-row closed
                (~ (closure.engine:box-height row) (closure.engine:box-height plain-row))
                (~ (closure.engine:box-height row) (closure.engine:box-height closed) 4d0)))
    (check "a display:inline list select stays a multi-row widget"
           (and listbox closed
                (> (closure.engine:box-height listbox)
                   (+ (closure.engine:box-height closed) 8d0))))
    (check "an rtl display:inline select still generates a widget box"
           (and rtl-box closed
                (~ (closure.engine:box-width rtl-box) (closure.engine:box-width closed))
                (~ (closure.engine:box-height rtl-box) (closure.engine:box-height closed))))))

(defun test-select-text-decoration ()
  (labels ((marked-row (path box y)
             (let ((x0 (floor (+ (closure.engine:box-x box) 3d0)))
                   (x1 (floor (+ (closure.engine:box-x box)
                                 (min 28d0 (- (closure.engine:box-width box) 4d0))))))
               (loop for x from x0 to x1
                     count (multiple-value-bind (r g b) (png-rgb path x y)
                             (declare (ignore r))
                             ;; A 1px underline is split across two rows, and a
                             ;; red label paints a red line. Field gray stays
                             ;; above this, including a selected list row.
                             (or (< g 180) (< b 180))))))
           (underline-p (path box &optional (baseline (closure.engine::box-baseline box)))
             (let* ((y0 (floor (+ (closure.engine:box-y box) (or baseline 0d0) 1d0)))
                    ;; Stay above the bottom border. A 1px field edge is marked
                    ;; the same way as an underline.
                    (y1 (min (+ y0 3)
                             (floor (+ (closure.engine:box-y box)
                                       (closure.engine:box-height box)
                                       -2d0)))))
               (loop for y from y0 to y1
                     thereis (>= (marked-row path box y) 6))))
           (overline-p (path box)
             ;; Skip the top border. An overline sits on the first interior rows,
             ;; above the label glyphs.
             (let ((y0 (floor (+ (closure.engine:box-y box) 1d0)))
                   (y1 (floor (+ (closure.engine:box-y box) 2d0))))
               (loop for y from y0 to y1
                     thereis (>= (marked-row path box y) 6))))
           (red-label (path box)
             (loop for x from (floor (+ (closure.engine:box-x box) 3d0))
                     to (floor (+ (closure.engine:box-x box) 22d0))
                   thereis (loop for y from (floor (+ (closure.engine:box-y box) 3d0))
                                   to (floor (+ (closure.engine:box-y box)
                                                (- (closure.engine:box-height box) 3d0)))
                                 thereis (multiple-value-bind (r g b) (png-rgb path x y)
                                           (and (> r 160) (< g 80) (< b 80)))))))
    (let* ((plain-html "<select id='s'><option>Foobar</option></select>")
           (wrapped-html "<div style='color:red;text-decoration:underline overline'><select id='s'><option>Foobar</option></select></div>")
           (own-html "<select id='s' style='color:red;text-decoration:underline'><option>Foobar</option></select>")
           (list-plain-html "<select id='s' size='2'><option>Foobar</option><option>Other</option></select>")
           (list-html "<div style='text-decoration:underline'><select id='s' size='2'><option>Foobar</option><option>Other</option></select></div>")
           (plain-out "/tmp/closure-engine-select-plain.png")
           (wrapped-out "/tmp/closure-engine-select-wrapped.png")
           (own-out "/tmp/closure-engine-select-own-decoration.png")
           (list-plain-out "/tmp/closure-engine-select-list-plain.png")
           (list-out "/tmp/closure-engine-select-list-decoration.png")
           (plain (closure.engine:render-html plain-html :width 180 :height 40
                                             :output plain-out
                                             :stylesheet "body{margin:0}"))
           (wrapped (closure.engine:render-html wrapped-html :width 180 :height 40
                                               :output wrapped-out
                                               :stylesheet "body{margin:0}"))
           (own (closure.engine:render-html own-html :width 180 :height 40
                                           :output own-out
                                           :stylesheet "body{margin:0}"))
           (list-plain (closure.engine:render-html list-plain-html :width 180 :height 60
                                                  :output list-plain-out
                                                  :stylesheet "body{margin:0}"))
           (listed (closure.engine:render-html list-html :width 180 :height 60
                                              :output list-out
                                              :stylesheet "body{margin:0}"))
           (plain-box (closure.engine:find-box plain "s"))
           (wrapped-box (closure.engine:find-box wrapped "s"))
           (own-box (closure.engine:find-box own "s"))
           (list-plain-box (closure.engine:find-box list-plain "s"))
           (list-box (closure.engine:find-box listed "s")))
      (check "select decoration boxes"
             (and plain-box wrapped-box own-box list-plain-box list-box))
      (check "an ancestor color does not recolor a select label"
             (and wrapped-box (not (red-label wrapped-out wrapped-box))))
      (check "ancestor underline and overline do not decorate a closed select"
             (and plain-box wrapped-box
                  (not (underline-p wrapped-out wrapped-box))
                  (not (overline-p wrapped-out wrapped-box))
                  (not (underline-p plain-out plain-box))))
      (check "a select can still color and underline its own label"
             (and own-box
                  (red-label own-out own-box)
                  (underline-p own-out own-box)))
      (check "an ancestor underline does not decorate a list select"
             (and list-plain-box list-box
                  (not (underline-p list-out list-box 14d0))
                  (eq (underline-p list-out list-box 14d0)
                      (underline-p list-plain-out list-plain-box 14d0)))))))

(defun test-select-last-selected ()
  (let* ((root (closure.engine:layout-html
                "<select id='s'><option selected>Red</option>
                 <optgroup label='Group'><option selected>Green</option></optgroup>
                 <option>Gold</option></select>"
                :width 240 :height 40
                :stylesheet "body{margin:0}"))
         (el (closure.engine::box-element (closure.engine:find-box root "s"))))
    (check "a single select keeps the last selected option"
           (and el
                (equal "Green" (closure.engine::control-label el))
                (equal "Green" (closure.engine::form-control-value el))))))

(defun test-optgroup-disabled ()
  (flet ((select-of (html id)
           (closure.engine::box-element
            (closure.engine:find-box
             (closure.engine:layout-html html :width 240 :height 80
                                        :stylesheet "body{margin:0}")
             id))))
    (let* ((skipped (select-of
                     "<select id='s'><option disabled>Skip</option><option>Keep</option></select>"
                     "s"))
           (grouped (select-of
                     "<select id='g'><optgroup disabled label='G'><option>Skip</option></optgroup>
                      <option>Keep</option></select>"
                     "g"))
           (empty (select-of
                   "<select id='e'><optgroup disabled><option>Only</option></optgroup></select>"
                   "e"))
           (forced (select-of
                    "<select id='f'><optgroup disabled><option selected>Stay</option></optgroup>
                     <option>Other</option></select>"
                    "f"))
           (css-root (closure.engine:layout-html
                      "<style>option:disabled{color:rgb(10,20,30)}</style>
                       <select id='c'><optgroup disabled><option id='d'>X</option></optgroup>
                       <option id='n'>Y</option></select>"
                      :width 240 :height 80
                      :stylesheet "body{margin:0}"))
           (group (closure.engine::box-element (closure.engine:find-box css-root "c")))
           (opts (and group (closure.engine::form-options group))))
      (check "a disabled option is skipped for the default selection"
             (and skipped
                  (equal "Keep" (closure.engine::control-label skipped))
                  (equal "Keep" (closure.engine::form-control-value skipped))))
      (check "a disabled optgroup skips its options for the default selection"
             (and grouped
                  (equal "Keep" (closure.engine::control-label grouped))
                  (equal "Keep" (closure.engine::form-control-value grouped))))
      (check "a select with only disabled options shows nothing"
             (and empty
                  (equal "" (closure.engine::control-label empty))
                  (equal "" (closure.engine::form-control-value empty))))
      (check "an explicitly selected option in a disabled optgroup stays selected"
             (and forced
                  (equal "Stay" (closure.engine::control-label forced))
                  (equal "Stay" (closure.engine::form-control-value forced))))
      (check "an option in a disabled optgroup matches :disabled"
             (and opts
                  (closure.engine::control-disabled-p (first opts))
                  (not (closure.engine::control-disabled-p (second opts)))
                  (let ((color (closure.engine::computed-color
                                (closure.engine::dom-element-style (first opts)))))
                    (and (~ (* (first color) 255d0) 10d0 0.5d0)
                         (~ (* (second color) 255d0) 20d0 0.5d0)
                         (~ (* (third color) 255d0) 30d0 0.5d0))))))))

(defun test-selectedcontent ()
  (let* ((root (closure.engine:layout-html
                "<select id='s'><button><selectedcontent id='c'></selectedcontent></button>
                 <option>one</option><option selected><span>two</span></option></select>
                 <div id='out'></div>
                 <script>document.getElementById('out').textContent =
                   document.getElementById('c').textContent</script>"
                :width 320 :height 80
                :stylesheet "body{margin:0}select{appearance:base-select}"))
         (out (closure.engine::box-element (closure.engine:find-box root "out")))
         (select (closure.engine::box-element (closure.engine:find-box root "s")))
         (host (and select (closure.engine::select-selectedcontent select))))
    (check "selectedcontent clones the chosen option subtree"
           (and host (equal "two" (closure.engine::dom-text-content host))))
    (check "a script can read the cloned selectedcontent text"
           (and out (equal "two" (closure.engine::dom-text-content out))))
    (closure.engine::set-form-control-value select "one")
    (check "changing the select refreshes selectedcontent"
           (and host (equal "one" (closure.engine::dom-text-content host))))))

(defun test-base-select-min-size ()
  (let* ((root (closure.engine:layout-html
                "<select id='native' style='width:10px;height:10px'></select>
                 <select id='small' style='appearance:base-select;width:10px;height:10px'></select>
                 <select id='floor' style='appearance:base-select;width:24px;height:24px'></select>
                 <select id='wide' style='appearance:base-select;width:40px;height:40px'></select>
                 <select id='tallfont' style='appearance:base-select;width:10px;height:10px;font-size:32px;line-height:36px'></select>"
                :width 320 :height 160
                :stylesheet "body{margin:0}"))
         (native (closure.engine:find-box root "native"))
         (small (closure.engine:find-box root "small"))
         (floor (closure.engine:find-box root "floor"))
         (wide (closure.engine:find-box root "wide"))
         (tallfont (closure.engine:find-box root "tallfont")))
    (check "a native select can be narrower than the base-select minimum"
           (and native (< (closure.engine:box-width native) 24d0)))
    (check "an undersized base-select uses the empty minimum"
           (and small floor
                (~ (closure.engine:box-width small) (closure.engine:box-width floor) 0.1d0)
                (~ (closure.engine:box-height small) (closure.engine:box-height floor) 0.1d0)
                (>= (closure.engine:box-width small) 24d0)
                (>= (closure.engine:box-height small) 24d0)))
    (check "a base-select larger than the minimum keeps the specified size"
           (and wide
                (~ (closure.engine:box-width wide) 42d0 0.1d0)
                (~ (closure.engine:box-height wide) 42d0 0.1d0)))
    (check "a tall line-height raises the base-select minimum above 24px"
           (and tallfont
                (>= (closure.engine:box-height tallfont) 36d0)
                (>= (closure.engine:box-width tallfont) 24d0)))))

(defun test-output-value ()
  (flet ((painted (root word)
           (let ((found nil))
             (labels ((walk (b)
                        (when b
                          (when (and (eq (closure.engine::box-kind b) :text)
                                     (equal (closure.engine::box-text b) word))
                            (setf found b))
                          (dolist (c (closure.engine::box-children b)) (walk c)))))
               (walk root))
             found)))
    (let* ((nested (closure.engine:layout-html
                    "<output id='o'>ab<span>cd</span></output>
                     <div id='read'></div>
                     <script>document.getElementById('read').textContent =
                       document.getElementById('o').value</script>"
                    :width 240 :height 40
                    :stylesheet "body{margin:0}"))
           (cleared (closure.engine:layout-html
                     "<p>lead <output id='o'>keep<span>me</span></output> tail</p>
                      <script>document.getElementById('o').value = ''</script>"
                     :width 240 :height 40
                     :stylesheet "body{margin:0}"))
           (read (closure.engine::box-element (closure.engine:find-box nested "read")))
           (root-el (closure.engine::box-element cleared))
           (el (and root-el
                    (closure.engine::find-element-by-id
                     (closure.engine::document-tree-root root-el) "o"))))
      (check "output.value concatenates nested descendant text"
             (and read (equal "abcd" (closure.engine::dom-text-content read))))
      (check "an empty output.value assignment drops the previous nested text"
             (and el (equal "" (closure.engine::dom-text-content el))
                  (null (painted cleared "keep"))
                  (null (painted cleared "me"))))
      (check "text around a cleared output still paints"
             (and (painted cleared "lead") (painted cleared "tail"))))))

(defun test-option-label ()
  (let* ((labeled (closure.engine:layout-html
                   "<select id='s'><option value='v' label='Shown'>ignored</option></select>"
                   :width 240 :height 40
                   :stylesheet "body{margin:0}"))
         (empty (closure.engine:layout-html
                 "<select id='e'><option label=''>hidden</option></select>"
                 :width 240 :height 40
                 :stylesheet "body{margin:0}"))
         (wide (closure.engine:layout-html
                "<select id='w' size='2'><option label='Wide label'>x</option><option>y</option></select>"
                :width 240 :height 80
                :stylesheet "body{margin:0}"))
         (plain (closure.engine:layout-html
                 "<select id='p' size='2'><option>x</option><option>y</option></select>"
                 :width 240 :height 80
                 :stylesheet "body{margin:0}"))
         (s (closure.engine::box-element (closure.engine:find-box labeled "s")))
         (e (closure.engine::box-element (closure.engine:find-box empty "e"))))
    (check "a dropdown paints the option label and keeps the option value"
           (and s
                (equal "Shown" (closure.engine::control-label s))
                (equal "v" (closure.engine::form-control-value s))))
    (check "an empty option label falls back to the option text"
           (and e (equal "hidden" (closure.engine::control-label e))
                (equal "hidden" (closure.engine::form-control-value e))))
    (check "a list select widens to the option label"
           (> (closure.engine:box-width (closure.engine:find-box wide "w"))
              (closure.engine:box-width (closure.engine:find-box plain "p"))))))

(defun test-button-label ()
  (let* ((path "/tmp/closure-engine-button-label.png")
         (root (closure.engine:render-html
                "<input id='r' type='reset'>
                 <input id='s' type='submit'>
                 <input id='b' type='button'>
                 <input id='v' type='reset' value='Go'>
                 <input id='e' type='submit' value=''>"
                :width 400 :height 40
                :stylesheet "body{margin:0}"
                :output path))
         (reset (closure.engine:find-box root "r"))
         (submit (closure.engine:find-box root "s"))
         (blank (closure.engine:find-box root "b"))
         (named (closure.engine:find-box root "v"))
         (empty (closure.engine:find-box root "e")))
    (check "button label boxes" (and reset submit blank named empty))
    (check "a reset button is as wide as its Reset label"
           (and reset named (> (closure.engine:box-width reset)
                               (closure.engine:box-width blank))))
    (check "a submit button is wider than a reset button"
           (and submit reset (> (closure.engine:box-width submit)
                                (closure.engine:box-width reset))))
    (check "an author value replaces the default label"
           (and named reset (< (closure.engine:box-width named)
                               (closure.engine:box-width reset))))
    (check "an empty value stays empty"
           (and empty (~ (closure.engine:box-width empty)
                         (closure.engine:box-width blank) 1d0)))
    (let ((x (round (+ (closure.engine:box-x reset) 10d0)))
          (y (round (+ (closure.engine:box-y reset) 8d0))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the reset label is painted"
               (and (< (+ r g b) 400)))))
    (let ((x (round (+ (closure.engine:box-x blank) 6d0)))
          (y (round (+ (closure.engine:box-y blank) 8d0))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "a valueless button stays blank"
               (and (> r 200) (> g 200) (> b 200)))))))

(defun test-math-operator ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'>A<math><mi id='x'>x</mi><mo>+</mo><mi id='y'>y</mi></math>B</p>
                 <p style='margin:0'>A<math><mo>(</mo><mi id='i'>x</mi><mo>)</mo></math>B</p>
                 <p style='margin:0'>A<math><mo>-</mo><mi id='z'>z</mi></math>B</p>
                 <p style='margin:0'>A<math><mi id='u'>u</mi><mo>,</mo><mi id='v'>v</mi></math>B</p>"
                :width 400 :height 120
                :stylesheet "body{margin:0;font-size:16px}"))
         (texts nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (closure.engine::box-text b)
                            (plusp (length (closure.engine::box-text b))))
                   (push b texts))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (flet ((glyph (s)
             (find s texts :key #'closure.engine::box-text :test #'string= :from-end t)))
      (let ((x (glyph "x"))
            (plus (glyph "+"))
            (open (glyph "("))
            (inner (find "x" texts :key #'closure.engine::box-text :test #'string=))
            (minus (glyph "-"))
            (zee (glyph "z"))
            (comma (glyph ","))
            (vee (glyph "v")))
        (check "math glyphs" (and x plus open inner minus zee comma vee))
        (check "an identifier is italic"
               (and x (eq (closure.engine::computed-font-style
                           (closure.engine::box-style x))
                          :italic)))
        (check "an infix plus keeps a thick space"
               (and x plus
                    (~ (- (closure.engine:box-x plus)
                          (+ (closure.engine:box-x x)
                             (closure.engine:box-width x)))
                       (/ (* 5d0 16d0) 18d0)
                       0.2d0)))
        (check "a fence stays against its identifier"
               (and open inner
                    (~ (+ (closure.engine:box-x open)
                          (closure.engine:box-width open))
                       (closure.engine:box-x inner)
                       0.2d0)))
        (check "a prefix minus stays against its identifier"
               (and minus zee
                    (~ (+ (closure.engine:box-x minus)
                          (closure.engine:box-width minus))
                       (closure.engine:box-x zee)
                       0.2d0)))
        (check "a comma keeps a thin space after it"
               (and comma vee
                    (~ (- (closure.engine:box-x vee)
                          (+ (closure.engine:box-x comma)
                             (closure.engine:box-width comma)))
                       (/ (* 3d0 16d0) 18d0)
                       0.2d0)))))))

(defun test-math-script ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><msup><mi id='x'>x</mi><mn id='e'>2</mn></msup></math>
                 <math><msub><mi id='h'>H</mi><mn id='n'>2</mn></msub></math></p>"
                :width 300 :height 80
                :stylesheet "body{margin:0;font-size:16px}"))
         (base (closure.engine:find-box root "x"))
         (exp (closure.engine:find-box root "e"))
         (h (closure.engine:find-box root "h"))
         (sub (closure.engine:find-box root "n")))
    (check "script boxes" (and base exp h sub))
    (check "the superscript is the smaller script size"
           (and exp (~ (closure.engine::computed-font-size
                        (closure.engine::box-style exp))
                       (* 16d0 0.71d0) 0.2d0)))
    (check "the superscript sits above the base"
           (and base exp
                (~ (- (closure.engine:box-y base) (closure.engine:box-y exp))
                   (* 16d0 0.4d0) 0.3d0)
                (~ (closure.engine:box-x exp)
                   (+ (closure.engine:box-x base) (closure.engine:box-width base))
                   0.3d0)))
    (check "the subscript sits below the base"
           (and h sub
                (~ (- (closure.engine:box-y sub) (closure.engine:box-y h))
                   (* 16d0 0.48d0) 0.3d0)
                (~ (closure.engine:box-x sub)
                   (+ (closure.engine:box-x h) (closure.engine:box-width h))
                   0.3d0)))))

(defun test-math-fraction ()
  (let* ((path "/tmp/closure-engine-frac.png")
         (root (closure.engine:render-html
                "<p style='margin:0'><math><mfrac id='f'><mi id='n'>a</mi><mi id='d'>bb</mi></mfrac></math></p>"
                :width 120 :height 60
                :stylesheet "body{margin:0;font-size:16px}"
                :output path))
         (frac (closure.engine:find-box root "f"))
         (num (closure.engine:find-box root "n"))
         (den (closure.engine:find-box root "d")))
    (check "fraction boxes" (and frac num den))
    (check "the numerator is the smaller script size"
           (and num (~ (closure.engine::computed-font-size
                        (closure.engine::box-style num))
                       (* 16d0 0.71d0) 0.2d0)))
    (check "the numerator sits above the denominator"
           (and num den (< (closure.engine:box-y num) (closure.engine:box-y den))))
    (check "both parts are centered on the bar"
           (and frac num den
                (~ (+ (closure.engine:box-x num)
                      (/ (closure.engine:box-width num) 2d0))
                   (+ (closure.engine:box-x den)
                      (/ (closure.engine:box-width den) 2d0))
                   0.4d0)
                (~ (closure.engine:box-width frac)
                   (+ (max (closure.engine:box-width num)
                           (closure.engine:box-width den))
                      2d0)
                   0.4d0)))
    (let ((x (round (+ (closure.engine:box-x frac)
                       (/ (closure.engine:box-width frac) 2d0))))
          (y (floor (+ (closure.engine:box-y frac)
                       (closure.engine::box-baseline frac)))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the fraction bar is black"
               (and (< r 40) (< g 40) (< b 40))))
      (multiple-value-bind (r g b) (png-rgb path x (1- y))
        (check "the row above the bar stays empty"
               (and (> r 240) (> g 240) (> b 240)))))))

(defun test-math-sqrt ()
  (let* ((path "/tmp/closure-engine-sqrt.png")
         (root (closure.engine:render-html
                "<p style='margin:0'><math><msqrt id='r'><mi id='sx'>x</mi></msqrt></math></p>"
                :width 160 :height 50
                :stylesheet "body{margin:0;font-size:16px}"
                :output path))
         (radical (closure.engine:find-box root "r"))
         (x (closure.engine:find-box root "sx")))
    (check "square root boxes" (and radical x))
    (check "the radicand starts after the radical sign"
           (and radical x
                (~ (- (closure.engine:box-x x) (closure.engine:box-x radical))
                   (* 16d0 0.55d0) 0.3d0)
                (~ (- (closure.engine:box-width radical) (closure.engine:box-width x))
                   (* 16d0 0.55d0) 0.3d0)))
    (check "the radicand sits just under the bar"
           (and radical x
                (~ (- (closure.engine:box-y x) (closure.engine:box-y radical))
                   (* 16d0 0.16d0) 0.3d0)))
    (let ((px (round (+ (closure.engine:box-x radical) (* 16d0 0.55d0) 2d0)))
          (py (floor (+ (closure.engine:box-y radical)
                        (max 0d0 (- (* 16d0 0.16d0) 1d0))))))
      (multiple-value-bind (r g b) (png-rgb path px py)
        (check "the radical bar is black"
               (and (< r 40) (< g 40) (< b 40)))))))

(defun test-math-root ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><mroot id='r'><mi id='bx'>x</mi><mn id='ix'>3</mn></mroot></math></p>"
                :width 180 :height 50
                :stylesheet "body{margin:0;font-size:16px}"))
         (radical (closure.engine:find-box root "r"))
         (base (closure.engine:find-box root "bx"))
         (index (closure.engine:find-box root "ix")))
    (check "root boxes" (and radical base index))
    (check "the index is half size"
           (and index (~ (closure.engine::computed-font-size
                          (closure.engine::box-style index))
                         (* 16d0 0.5041d0) 0.15d0)))
    (check "the radicand starts after the indexed radical"
           (and radical base
                (~ (- (closure.engine:box-x base) (closure.engine:box-x radical))
                   (* 16d0 (+ 0.55d0 (/ 5d0 18d0))) 0.3d0)))
    (check "the index sits in the upper corner"
           (and radical index base
                (~ (- (closure.engine:box-x index) (closure.engine:box-x radical))
                   (* 16d0 (/ 5d0 18d0)) 0.3d0)
                (< (closure.engine:box-y index) (closure.engine:box-y base))))))

(defun test-math-display ()
  (let* ((root (closure.engine:layout-html
                "<math id='i'><mi id='z'>z</mi></math>
                 <math id='b' display='block'><mi id='x'>x</mi></math>
                 <math id='u' display='Block'><mi id='c'>x</mi></math>
                 <math id='a' display='block' style='text-align:left'><mi id='l'>x</mi></math>"
                :width 200 :height 120
                :stylesheet "body{margin:0}"))
         (inline (closure.engine:find-box root "z"))
         (centered (closure.engine:find-box root "b"))
         (x (closure.engine:find-box root "x"))
         (upper (closure.engine:find-box root "u"))
         (xu (closure.engine:find-box root "c"))
         (author (closure.engine:find-box root "a"))
         (left (closure.engine:find-box root "l")))
    (check "math display boxes" (and inline centered x upper xu author left))
    (check "inline math stays at the start"
           (and inline (< (closure.engine:box-x inline) 2d0)
                (< (closure.engine:box-width inline) 40d0)))
    (check "block math fills the line and centers its contents"
           (and centered x
                (~ (closure.engine:box-width centered) 200d0)
                (~ (closure.engine:box-x x)
                   (+ (closure.engine:box-x centered)
                      (/ (- (closure.engine:box-width centered)
                            (closure.engine:box-width x))
                         2d0))
                   1d0)))
    (check "display=Block is centered too"
           (and upper xu
                (~ (closure.engine:box-x xu)
                   (+ (closure.engine:box-x upper)
                      (/ (- (closure.engine:box-width upper)
                            (closure.engine:box-width xu))
                         2d0))
                   1d0)))
    (check "an author alignment wins"
           (and author left
                (~ (closure.engine:box-x left) (closure.engine:box-x author) 1d0)))))

(defun test-math-subsup ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><msubsup id='s'><mi id='b'>x</mi><mn id='lo'>2</mn><mn id='hi'>3</mn></msubsup></math></p>"
                :width 200 :height 60
                :stylesheet "body{margin:0;font-size:16px}"))
         (base (closure.engine:find-box root "b"))
         (sub (closure.engine:find-box root "lo"))
         (sup (closure.engine:find-box root "hi")))
    (check "subsup boxes" (and base sub sup))
    (check "both scripts are the smaller size"
           (and sub sup
                (~ (closure.engine::computed-font-size (closure.engine::box-style sub))
                   (* 16d0 0.71d0) 0.2d0)
                (~ (closure.engine::computed-font-size (closure.engine::box-style sup))
                   (* 16d0 0.71d0) 0.2d0)))
    (check "the scripts share a column beside the base"
           (and base sub sup
                (~ (closure.engine:box-x sub) (closure.engine:box-x sup) 0.3d0)
                (~ (closure.engine:box-x sub)
                   (+ (closure.engine:box-x base) (closure.engine:box-width base))
                   0.3d0)))
    (check "the superscript sits above the base"
           (and base sup
                (~ (- (closure.engine:box-y base) (closure.engine:box-y sup))
                   (* 16d0 0.4d0) 0.3d0)))
    (check "the subscript sits just below the base top"
           (and base sub
                (~ (- (closure.engine:box-y sub) (closure.engine:box-y base))
                   (* 16d0 0.29d0) 0.3d0)
                (< (closure.engine:box-y sup) (closure.engine:box-y sub))))))

(defun test-math-limit ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><mover id='o'><mi id='b'>x</mi><mo id='a'>^</mo></mover></math>
                 <math><munder id='u'><mi id='ub'>x</mi><mo id='ua'>~</mo></munder></math></p>"
                :width 220 :height 80
                :stylesheet "body{margin:0;font-size:16px}"))
         (base (closure.engine:find-box root "b"))
         (accent (closure.engine:find-box root "a"))
         (under-base (closure.engine:find-box root "ub"))
         (under (closure.engine:find-box root "ua")))
    (check "limit boxes" (and base accent under-base under))
    (check "the accent is the smaller script size"
           (and accent (~ (closure.engine::computed-font-size
                           (closure.engine::box-style accent))
                          (* 16d0 0.71d0) 0.2d0)))
    (check "the accent is centered above the base"
           (and base accent
                (~ (+ (closure.engine:box-x accent)
                      (/ (closure.engine:box-width accent) 2d0))
                   (+ (closure.engine:box-x base)
                      (/ (closure.engine:box-width base) 2d0))
                   0.4d0)
                (~ (- (closure.engine:box-y base)
                      (+ (closure.engine:box-y accent)
                         (closure.engine:box-height accent)))
                   (* 16d0 0.15d0) 0.3d0)))
    (check "the underscript is centered below the base"
           (and under-base under
                (~ (+ (closure.engine:box-x under)
                      (/ (closure.engine:box-width under) 2d0))
                   (+ (closure.engine:box-x under-base)
                      (/ (closure.engine:box-width under-base) 2d0))
                   0.4d0)
                (~ (- (closure.engine:box-y under)
                      (+ (closure.engine:box-y under-base)
                         (closure.engine:box-height under-base)))
                   (* 16d0 0.15d0) 0.3d0)))))

(defun test-math-underover ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><munderover id='s'><mo id='b'>+</mo><mi id='u'>i</mi><mi id='o'>n</mi></munderover></math></p>
                 <math id='d' display='block'><munderover id='m'><mo id='db'>+</mo><mi id='du'>i</mi><mi id='do'>n</mi></munderover></math>"
                :width 200 :height 100
                :stylesheet "body{margin:0;font-size:16px}"))
         (base (closure.engine:find-box root "b"))
         (under (closure.engine:find-box root "u"))
         (over (closure.engine:find-box root "o"))
         (dbase (closure.engine:find-box root "db"))
         (dunder (closure.engine:find-box root "du"))
         (dover (closure.engine:find-box root "do")))
    (check "underover boxes" (and base under over dbase dunder dover))
    (check "an inline limit sits beside the base"
           (and base under over
                (~ (closure.engine:box-x under) (closure.engine:box-x over) 0.3d0)
                (~ (closure.engine:box-x under)
                   (+ (closure.engine:box-x base) (closure.engine:box-width base))
                   0.3d0)
                (< (closure.engine:box-y over) (closure.engine:box-y under))))
    (check "a display limit stacks and stays centered"
           (and dbase dunder dover
                (< (closure.engine:box-y dover) (closure.engine:box-y dbase))
                (< (closure.engine:box-y dbase) (closure.engine:box-y dunder))
                (~ (+ (closure.engine:box-x dover)
                      (/ (closure.engine:box-width dover) 2d0))
                   (+ (closure.engine:box-x dbase)
                      (/ (closure.engine:box-width dbase) 2d0))
                   0.4d0)
                (~ (+ (closure.engine:box-x dunder)
                      (/ (closure.engine:box-width dunder) 2d0))
                   (+ (closure.engine:box-x dbase)
                      (/ (closure.engine:box-width dbase) 2d0))
                   0.4d0)
                (~ (- (closure.engine:box-y dbase)
                      (+ (closure.engine:box-y dover)
                         (closure.engine:box-height dover)))
                   (* 16d0 0.15d0) 0.3d0)))))

(defun test-math-enclose ()
  (let* ((path "/tmp/closure-engine-enclose.png")
         (root (closure.engine:render-html
                "<p style='margin:0'><math><menclose id='b' notation='box'><mi id='x'>x</mi></menclose></math>
                 <math><menclose id='s' notation='updiagonalstrike'><mi id='y'>y</mi></menclose></math></p>"
                :width 200 :height 40
                :stylesheet "body{margin:0;font-size:16px}"
                :output path))
         (box (closure.engine:find-box root "b"))
         (x (closure.engine:find-box root "x"))
         (strike (closure.engine:find-box root "s"))
         (y (closure.engine:find-box root "y")))
    (check "enclose boxes" (and box x strike y))
    (check "the enclosure is the size of its contents"
           (and box x strike y
                (~ (closure.engine:box-width box) (closure.engine:box-width x) 0.3d0)
                (~ (closure.engine:box-height box) (closure.engine:box-height x) 0.3d0)
                (~ (closure.engine:box-width strike) (closure.engine:box-width y) 0.3d0)))
    (let ((px (round (+ (closure.engine:box-x box)
                        (/ (closure.engine:box-width box) 2d0))))
          (py (round (closure.engine:box-y box))))
      (multiple-value-bind (r g b) (png-rgb path px py)
        (check "notation=box paints the top edge"
               (and (< r 40) (< g 40) (< b 40)))))
    (let ((cx (round (+ (closure.engine:box-x strike)
                        (/ (closure.engine:box-width strike) 2d0))))
          (cy (round (+ (closure.engine:box-y strike)
                        (/ (closure.engine:box-height strike) 2d0)))))
      (check "the diagonal strike crosses the box"
             (some (lambda (d)
                     (multiple-value-bind (r g b)
                         (png-rgb path (+ cx (car d)) (+ cy (cdr d)))
                       (< (+ r g b) 240)))
                   '((0 . 0) (-1 . 0) (1 . 0) (0 . -1) (0 . 1)))))))

(defun test-math-color ()
  (let* ((path "/tmp/closure-engine-mathcolor.png")
         (root (closure.engine:render-html
                "<p style='margin:0'><math><mi id='r' mathcolor='#cc0000'>x</mi><mi id='k'>y</mi></math>
                 <math mathcolor='#0000cc'><mi id='c'>z</mi></math>
                 <math><mi id='a' mathcolor='#cc0000' style='color:#00cc00'>x</mi></math></p>
                 <math id='bg' display='block' mathbackground='#cc0000'><mi>x</mi></math>"
                :width 200 :height 80
                :stylesheet "body{margin:0;font-size:16px}"
                :output path))
         (red (closure.engine:find-box root "r"))
         (plain (closure.engine:find-box root "k"))
         (child (closure.engine:find-box root "c"))
         (author (closure.engine:find-box root "a"))
         (bg (closure.engine:find-box root "bg")))
    (labels ((chan (box n)
               (nth n (closure.engine::computed-color (closure.engine::box-style box)))))
      (check "math color boxes" (and red plain child author bg))
      (check "mathcolor paints red"
             (and red (> (chan red 0) 0.7d0) (< (chan red 1) 0.1d0)))
      (check "a token without mathcolor stays dark"
             (and plain (< (chan plain 0) 0.1d0) (< (chan plain 2) 0.1d0)))
      (check "a child inherits mathcolor"
             (and child (> (chan child 2) 0.7d0) (< (chan child 0) 0.1d0)))
      (check "an author color wins"
             (and author (> (chan author 1) 0.7d0) (< (chan author 0) 0.1d0))))
    (let ((px (round (+ (closure.engine:box-x bg) 4d0)))
          (py (round (+ (closure.engine:box-y bg) 4d0))))
      (multiple-value-bind (r g b) (png-rgb path px py)
        (check "mathbackground fills the math block"
               (and (> r 150) (< g 80) (< b 80)))))))

(defun test-math-size ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math>
                 <mi id='px' mathsize='32px'>x</mi>
                 <mi id='em' mathsize='2em'>x</mi>
                 <mi id='pct' mathsize='50%'>x</mi>
                 <mi id='sm' mathsize='small'>x</mi>
                 <mi id='au' mathsize='32px' style='font-size:10px'>x</mi>
                 </math>
                 <math id='m' mathsize='50%'><mi id='ch'>x</mi></math></p>"
                :width 400 :height 60
                :stylesheet "body{margin:0;font-size:16px}"))
         (px (closure.engine:find-box root "px"))
         (em (closure.engine:find-box root "em"))
         (pct (closure.engine:find-box root "pct"))
         (small (closure.engine:find-box root "sm"))
         (author (closure.engine:find-box root "au"))
         (child (closure.engine:find-box root "ch")))
    (labels ((fs (box)
               (closure.engine::computed-font-size (closure.engine::box-style box))))
      (check "math size boxes" (and px em pct small author child))
      (check "a pixel mathsize is that size"
             (and px (~ (fs px) 32d0 0.1d0)))
      (check "an em mathsize uses the parent size"
             (and em (~ (fs em) 32d0 0.1d0)))
      (check "a percentage mathsize is a share of the parent"
             (and pct (~ (fs pct) 8d0 0.1d0)))
      (check "mathsize=small stays at the inherited size"
             (and small (~ (fs small) 16d0 0.1d0)))
      (check "an author font-size wins over mathsize"
             (and author (~ (fs author) 10d0 0.1d0)))
      (check "a child inherits a percentage mathsize"
             (and child (~ (fs child) 8d0 0.1d0))))))

(defun test-math-space ()
  (let* ((root (closure.engine:layout-html
                "<p id='p' style='margin:0'>A<math><mspace id='s' width='20px' height='10px'></mspace>B</p>
                 <p style='margin:0'>A<math><mspace id='d' width='1em' height='10px' depth='8px'></mspace>B</p>
                 <p style='margin:0'>A<math><mspace id='w' width='12px'></mspace>B</p>"
                :width 200 :height 80
                :stylesheet "body{margin:0;font-size:16px}"))
         (space (closure.engine:find-box root "s"))
         (deep (closure.engine:find-box root "d"))
         (wide (closure.engine:find-box root "w"))
         (texts nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (member (closure.engine::box-text b) '("A" "B") :test #'string=))
                   (push b texts))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (let ((a (find "A" texts :key #'closure.engine::box-text :test #'string= :from-end t))
          (b (find "B" texts :key #'closure.engine::box-text :test #'string= :from-end t)))
      (check "space boxes" (and space deep wide a b))
      (check "width and height leave a gap on the baseline"
             (and space
                  (~ (closure.engine:box-width space) 20d0 0.1d0)
                  (~ (closure.engine:box-height space) 10d0 0.1d0)
                  (~ (closure.engine::box-baseline space) 10d0 0.1d0)))
      (check "the following letter starts after the gap"
             (and a b space
                  (~ (closure.engine:box-x b)
                     (+ (closure.engine:box-x a) (closure.engine:box-width a) 20d0)
                     0.5d0)))
      (check "depth hangs below the baseline"
             (and deep
                  (~ (closure.engine:box-width deep) 16d0 0.1d0)
                  (~ (closure.engine:box-height deep) 18d0 0.1d0)
                  (~ (closure.engine::box-baseline deep) 10d0 0.1d0)))
      (check "width alone has no height"
             (and wide
                  (~ (closure.engine:box-width wide) 12d0 0.1d0)
                  (~ (closure.engine:box-height wide) 0d0 0.1d0))))))

(defun test-math-table ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><mtable id='t'>
                 <mtr id='r1'><mtd id='a'>a</mtd><mtd id='b'>bb</mtd></mtr>
                 <mtr id='r2'><mtd id='c'>ccc</mtd><mtd id='d'>d</mtd></mtr>
                 </mtable></math></p>"
                :width 300 :height 80
                :stylesheet "body{margin:0;font-size:16px}"))
         (table (closure.engine:find-box root "t"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (r2 (closure.engine:find-box root "r2"))
         (texts nil))
    (labels ((walk (box)
               (when box
                 (when (and (eq (closure.engine::box-kind box) :text)
                            (member (closure.engine::box-text box) '("a" "ccc") :test #'string=))
                   (push box texts))
                 (dolist (k (closure.engine::box-children box)) (walk k)))))
      (walk root))
    (let ((ae (find "a" texts :key #'closure.engine::box-text :test #'string=)))
      (check "table boxes" (and table a b c d r2 ae))
      (check "a column is as wide as its widest cell"
             (and a c b d
                  (~ (closure.engine:box-width a) (closure.engine:box-width c) 0.2d0)
                  (> (closure.engine:box-width a) (closure.engine:box-width ae))
                  (~ (closure.engine:box-x b)
                     (+ (closure.engine:box-x a) (closure.engine:box-width a))
                     0.2d0)))
      (check "the short entry is centered in the column"
             (and a ae
                  (~ (+ (closure.engine:box-x ae)
                        (/ (closure.engine:box-width ae) 2d0))
                     (+ (closure.engine:box-x a)
                        (/ (closure.engine:box-width a) 2d0))
                     0.6d0)))
      (check "rows stack and keep the math strut"
             (and a r2
                  (~ (closure.engine:box-height a) (* 16d0 (/ 25.34d0 16d0)) 0.4d0)
                  (~ (closure.engine:box-y r2)
                     (+ (closure.engine:box-y a) (closure.engine:box-height a))
                     0.2d0))))))

(defun test-math-multiscripts ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><math><mmultiscripts id='m'><mi id='b'>x</mi><mn id='s'>1</mn><mn id='u'>2</mn><mprescripts/><mn id='ps'>3</mn><mn id='pu'>4</mn></mmultiscripts></math></p>"
                :width 240 :height 50
                :stylesheet "body{margin:0;font-size:16px}"))
         (base (closure.engine:find-box root "b"))
         (sub (closure.engine:find-box root "s"))
         (sup (closure.engine:find-box root "u"))
         (psub (closure.engine:find-box root "ps"))
         (psup (closure.engine:find-box root "pu")))
    (check "multiscript boxes" (and base sub sup psub psup))
    (check "scripts are the smaller size"
           (and sub (~ (closure.engine::computed-font-size
                        (closure.engine::box-style sub))
                       (* 16d0 0.71d0) 0.2d0)))
    (check "postscripts share a column to the right"
           (and base sub sup
                (~ (closure.engine:box-x sub) (closure.engine:box-x sup) 0.3d0)
                (~ (closure.engine:box-x sub)
                   (+ (closure.engine:box-x base) (closure.engine:box-width base))
                   0.3d0)
                (< (closure.engine:box-y sup) (closure.engine:box-y sub))))
    (check "prescripts share a column to the left"
           (and base psub psup
                (~ (closure.engine:box-x psub) (closure.engine:box-x psup) 0.3d0)
                (~ (+ (closure.engine:box-x psub) (closure.engine:box-width psub))
                   (closure.engine:box-x base)
                   0.3d0)
                (< (closure.engine:box-y psup) (closure.engine:box-y psub))))))

(defun test-math-padded ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'><span id='a1'>A</span><math><mpadded id='w' width='30px'><mi id='x1'>x</mi></mpadded></math><span id='b1'>B</span></p>
                 <p style='margin:0'><span id='a2'>A</span><math><mpadded id='l' lspace='8px'><mi id='x2'>x</mi></mpadded></math><span id='b2'>B</span></p>
                 <p style='margin:0'><span id='a3'>A</span><math><mpadded id='v' voffset='6px'><mi id='x3'>x</mi></mpadded></math><span id='b3'>B</span></p>"
                :width 240 :height 80
                :stylesheet "body{margin:0;font-size:16px}"))
         (a1 (closure.engine:find-box root "a1"))
         (b1 (closure.engine:find-box root "b1"))
         (w (closure.engine:find-box root "w"))
         (x1 (closure.engine:find-box root "x1"))
         (a2 (closure.engine:find-box root "a2"))
         (b2 (closure.engine:find-box root "b2"))
         (l (closure.engine:find-box root "l"))
         (x2 (closure.engine:find-box root "x2"))
         (v (closure.engine:find-box root "v"))
         (x3 (closure.engine:find-box root "x3"))
         (b3 (closure.engine:find-box root "b3")))
    (check "padded boxes" (and a1 b1 w x1 a2 b2 l x2 v x3 b3))
    (check "width sets the advance"
           (and w x1 b1 a1
                (~ (closure.engine:box-width w) 30d0 0.2d0)
                (~ (closure.engine:box-x x1) (closure.engine:box-x w) 0.3d0)
                (~ (closure.engine:box-x b1)
                   (+ (closure.engine:box-x a1) (closure.engine:box-width a1) 30d0)
                   0.5d0)))
    (check "lspace shifts the contents without moving the next letter"
           (and l x2 a2 b2
                (~ (- (closure.engine:box-x x2) (closure.engine:box-x l)) 8d0 0.3d0)
                (~ (closure.engine:box-x b2)
                   (+ (closure.engine:box-x a2) (closure.engine:box-width a2)
                      (closure.engine:box-width x2))
                   0.5d0)))
    (check "voffset shifts the contents up"
           (and v x3 b3 a2
                (~ (- (closure.engine:box-y v) (closure.engine:box-y x3)) 6d0 0.3d0)
                (~ (closure.engine:box-x b3)
                   (+ (closure.engine:box-x a2) (closure.engine:box-width a2)
                      (closure.engine:box-width x3))
                   0.6d0)))))

(defun test-math-hidden ()
  (let* ((root (closure.engine:layout-html
                "<p style='margin:0'>A<math><semantics><mi id='z'>z</mi><annotation id='n'>NOTE</annotation></semantics></math>
                 <math><maction actiontype='toggle'><mi id='f'>first</mi><mi id='s'>second</mi></maction></math>B</p>"
                :width 300 :height 40
                :stylesheet "body{margin:0}"))
         (z (closure.engine:find-box root "z"))
         (note (closure.engine:find-box root "n"))
         (first (closure.engine:find-box root "f"))
         (second (closure.engine:find-box root "s"))
         (texts nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (closure.engine::box-text b))
                   (push (closure.engine::box-text b) texts))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "the visible math is shown"
           (and z first))
    (check "an annotation is not laid out"
           (and (null note)
                (not (member "NOTE" texts :test #'string=))))
    (check "a math action keeps only its first child"
           (and (null second)
                (not (member "second" texts :test #'string=))
                (member "first" texts :test #'string=)))))

(defun test-disclosure-marker ()
  (let ((path "/tmp/closure-engine-disclosure.png"))
    (closure.engine:render-html
     "<details><summary>Summary</summary>Hidden</details>"
     :width 200 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 1 8)
      (check "a closed summary triangle starts at the left"
             (and (< r 20) (< g 20) (< b 20))))
    (multiple-value-bind (r g b) (png-rgb path 7 8)
      (check "the summary triangle reaches Chromium's tip"
             (and (< r 40) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb path 12 8)
      (check "the summary triangle stops before the label"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-ordered-marker ()
  (let* ((path "/tmp/closure-engine-ol.png")
         (root (closure.engine:render-html
                "<!DOCTYPE html><ol><li id='a'>Alpha</li><li>Beta</li></ol>"
                :width 400 :height 80
                :stylesheet "body{margin:0;font-size:16px}"
                :output path))
         (item (closure.engine:find-box root "a")))
    (check "ordered item" item)
    (multiple-value-bind (r g b)
        (png-rgb path
                 (round (- (closure.engine:box-x item) 12))
                 (round (+ (closure.engine:box-y item) 6)))
      (check "the item number sits on Chromium's column"
             (< (+ r g b) 180)))
    (multiple-value-bind (r g b)
        (png-rgb path
                 (round (- (closure.engine:box-x item) 20))
                 (round (+ (closure.engine:box-y item) 6)))
      (check "the item number does not start early"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-file-input-paint ()
  (let ((path "/tmp/closure-engine-file.png"))
    (closure.engine:render-html
     "<div style='padding-top:0.1px'><input type='file' style='display:block'></div>"
     :width 280 :height 30
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 20 0)
      (check "the file button border uses the nearer pixel"
             (and (< (abs (- r 118)) 12)
                  (< (abs (- g 118)) 12)
                  (< (abs (- b 118)) 12))))
    (multiple-value-bind (r g b) (png-rgb path 20 6)
      (check "the file button is gray" (and (> r 200) (> g 200) (> b 200) (< r 250))))
    (multiple-value-bind (r g b) (png-rgb path 240 6)
      (check "the rest of the file input stays empty"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-file-input-filename-and-multiple ()
  (flet ((png-bytes (html path)
           (closure.engine:render-html html
            :width 280 :height 30
            :stylesheet "body{margin:0}"
            :output path)
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (read-sequence bytes in)
               bytes))))
    (let ((plain (png-bytes "<input type='file' style='display:block'>"
                            "/tmp/closure-engine-file-plain.png"))
          (valued (png-bytes "<input type='file' value='C:\\fakepath\\photo.png' style='display:block'>"
                             "/tmp/closure-engine-file-valued.png"))
          (multi (png-bytes "<input type='file' multiple style='display:block'>"
                            "/tmp/closure-engine-file-multi.png"))
          (multi-valued (png-bytes "<input type='file' multiple value='a.txt' style='display:block'>"
                                   "/tmp/closure-engine-file-multi-valued.png"))
          (upper (png-bytes "<input type='FILE' MULTIPLE style='display:block'>"
                            "/tmp/closure-engine-file-upper.png")))
      (check "a file input ignores a path in the value attribute"
             (equalp plain valued))
      (check "multiple changes the file input labels"
             (not (equalp plain multi)))
      (check "multiple still ignores the value attribute"
             (equalp multi multi-valued))
      (check "FILE and MULTIPLE match the lowercase file control"
             (equalp multi upper)))))

(defun test-range-color-paint ()
  (let ((path "/tmp/closure-engine-range.png"))
    (closure.engine:render-html
     "<input type='range' min='0' max='100' value='50'><input type='color' value='#ff0000'>"
     :width 200 :height 50
     :stylesheet "body{margin:0} input{display:block}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 20 2)
      (check "the range track is centered, not at the top"
             (and (> r 250) (> g 250) (> b 250))))
    (multiple-value-bind (r g b) (png-rgb path 0 5)
      (check "the range track has a rounded end"
             (and (> r 250) (> g 250) (> b 250))))
    (multiple-value-bind (r g b) (png-rgb path 20 8)
      (declare (ignore g))
      (check "the range fill is blue" (and (< r 40) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 20 4)
      (check "the range fill has a fringe"
             (and (< (abs (- r 59)) 30)
                  (< (abs (- g 117)) 30)
                  (< (abs (- b 186)) 30))))
    (multiple-value-bind (r g b) (png-rgb path 110 4)
      (check "the range track has a gray fringe"
             (and (< (abs (- r 178)) 30)
                  (< (abs (- g 178)) 30)
                  (< (abs (- b 178)) 30))))
    (multiple-value-bind (r g b) (png-rgb path 64 2)
      (declare (ignore g))
      (check "the range thumb is a blue disc" (and (< r 40) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 110 8)
      (check "the range track past the thumb is gray" (and (> r 200) (> g 200) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 10 26)
      (check "the color input shows its value" (and (> r 200) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb path 2 18)
      (check "the color swatch leaves a gray margin"
             (and (> r 220) (> g 220) (> b 220) (< r 250))))))

(defun test-range-step-alignment ()
  (flet ((png-bytes (html path)
           (closure.engine:render-html html
            :width 180 :height 24
            :stylesheet "body{margin:0} input{display:block}"
            :output path)
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (read-sequence bytes in)
               bytes))))
    (let* ((root (closure.engine:layout-html
                  "<input id=base type=range min=5 max=55 step=10 value=12>
                   <input id=cap type=range min=0 max=25 step=10 value=25>
                   <input id=half type=range min=0 max=100 step=20 value=''>
                   <input id=any type=range min=0 max=10 step=any value=3.5>
                   <input id=bad type=range min=0 max=5 value=' 4 ' step=xyz>"
                  :width 500 :height 80))
           (base (closure.engine::box-element (closure.engine:find-box root "base")))
           (cap (closure.engine::box-element (closure.engine:find-box root "cap")))
           (half (closure.engine::box-element (closure.engine:find-box root "half")))
           (any (closure.engine::box-element (closure.engine:find-box root "any")))
           (bad (closure.engine::box-element (closure.engine:find-box root "bad")))
           (aligned (png-bytes "<input type=range min=5 max=55 step=10 value=15>"
                               "/tmp/closure-engine-range-step-aligned.png"))
           (near (png-bytes "<input type=range min=5 max=55 step=10 value=12>"
                            "/tmp/closure-engine-range-step-near.png"))
           (low (png-bytes "<input type=range min=5 max=55 step=10 value=5>"
                           "/tmp/closure-engine-range-step-low.png"))
           (last (png-bytes "<input type=range min=0 max=25 step=10 value=20>"
                            "/tmp/closure-engine-range-step-last.png"))
           (over (png-bytes "<input type=range min=0 max=25 step=10 value=25>"
                            "/tmp/closure-engine-range-step-over.png")))
      (check "a range step is measured from the minimum"
             (equal "15" (closure.engine::form-control-value base)))
      (check "a range past the last fitting step falls back to that step"
             (equal "20" (closure.engine::form-control-value cap)))
      (check "an empty range value uses the default and rounds a halfway step upward"
             (equal "60" (closure.engine::form-control-value half)))
      (check "step any leaves a range between ticks"
             (equal "3.5" (closure.engine::form-control-value any)))
      (check "an invalid range value and step use the snapped default"
             (equal "3" (closure.engine::form-control-value bad)))
      (closure.engine::set-form-control-value base "8")
      (check "an assigned range value snaps from the minimum"
             (equal "5" (closure.engine::form-control-value base)))
      (check "a range value near a min-based step paints on that step"
             (equalp near aligned))
      (check "the min-based step is distinct from the minimum"
             (not (equalp aligned low)))
      (check "a range maximum that misses the step paints on the last fitting step"
             (equalp over last)))))

(defun test-gauge-paint ()
  (let ((path "/tmp/closure-engine-gauge.png"))
    (closure.engine:render-html
     "<progress value='0.5' max='1'></progress><meter value='0.5'></meter>"
     :width 200 :height 40
     :stylesheet "body{margin:0} progress,meter{display:block}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 10 8)
      (declare (ignore g))
      (check "the progress fill is blue" (and (< r 40) (> b 200))))
    (multiple-value-bind (r g b) (png-rgb path 0 5)
      (declare (ignore g b))
      (check "the progress track has a rounded end" (> r 200)))
    (multiple-value-bind (r g b) (png-rgb path 120 8)
      (check "the progress track is gray" (and (> r 200) (> g 200) (> b 200) (< r 250))))
    (multiple-value-bind (r g b) (png-rgb path 10 4)
      (check "the progress fill has a fringe"
             (and (< (abs (- r 59)) 30)
                  (< (abs (- g 117)) 30)
                  (< (abs (- b 186)) 30))))
    (multiple-value-bind (r g b) (png-rgb path 10 20)
      (check "the meter fringe is gray"
             (and (< (abs (- r 203)) 30)
                  (< (abs (- g 203)) 30)
                  (< (abs (- b 203)) 30))))
    (multiple-value-bind (r g b) (png-rgb path 10 24)
      (check "the meter fill is green" (and (< r 40) (> g 80) (< b 40))))))

(defun test-text-input-border ()
  (let ((path "/tmp/closure-engine-text-border.png"))
    (closure.engine:render-html
     "<input value='Hi'>"
     :width 200 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 20 0)
      (check "a text input's top edge is gray"
             (and (< (abs (- r 118)) 8) (< (abs (- g 118)) 8) (< (abs (- b 118)) 8))))
    (multiple-value-bind (r g b) (png-rgb path 20 1)
      (check "the inside of a text input stays white"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-time-paint ()
  (let ((path "/tmp/closure-engine-time.png"))
    (closure.engine:render-html
     "<input type='time'>"
     :width 120 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 4 0)
      (check "a time input has a gray border"
             (and (< (abs (- r 118)) 8) (< (abs (- g 118)) 8) (< (abs (- b 118)) 8))))
    (multiple-value-bind (r g b) (png-rgb path 8 12)
      (check "an empty time input shows a solid dash"
             (and (< (abs (- r 39)) 20)
                  (< (abs (- g 39)) 20)
                  (< (abs (- b 39)) 20))))
    (multiple-value-bind (r g b) (png-rgb path 90 6)
      (declare (ignore g b))
      (check "a time input paints a clock" (< r 80)))))

(defun test-date-input ()
  (let* ((root (closure.engine:layout-html
                "<input id='d' type='date'>"
                :width 400 :height 40
                :stylesheet "body{margin:0}"))
         (date (closure.engine:find-box root "d"))
         (path "/tmp/closure-engine-date.png"))
    (check "a date input is sized from its placeholder"
           (and date
                (~ (closure.engine:box-height date) 23d0)
                (> (closure.engine:box-width date) 90d0)
                (< (closure.engine:box-width date) 180d0)))
    (closure.engine:render-html
     "<input type='date'>"
     :width 200 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 6 12)
      (check "an empty date input shows its placeholder"
             (and (< r 120) (< g 120) (< b 160))))
    (let ((ix (- (round (closure.engine:box-width date)) 12)))
      (multiple-value-bind (r g b) (png-rgb path ix 7)
        (declare (ignore g b))
        (check "a date input paints a calendar" (< r 40)))
      (multiple-value-bind (r g b) (png-rgb path ix 11)
        (check "the calendar page is white"
               (and (> r 240) (> g 240) (> b 240)))))))

(defun test-month-week ()
  (let* ((root (closure.engine:layout-html
                "<input id='d' type='date'><input id='m' type='month'><input id='w' type='week'>"
                :width 500 :height 40
                :stylesheet "body{margin:0}"))
         (date (closure.engine:find-box root "d"))
         (month (closure.engine:find-box root "m"))
         (week (closure.engine:find-box root "w")))
    (check "month and week fields" (and date month week))
    (check "a month field is wider than a date field"
           (and month date
                (~ (closure.engine:box-height month) 23d0)
                (> (closure.engine:box-width month) (closure.engine:box-width date))))
    (check "a week field is taller than a text line"
           (and week (~ (closure.engine:box-height week) 23d0)))
    (let ((local (closure.engine:find-box
                  (closure.engine:layout-html
                   "<input id='l' type='datetime-local'>"
                   :width 500 :height 40
                   :stylesheet "body{margin:0}")
                  "l")))
      (check "a datetime-local field is wider than a month field"
             (and local month
                  (~ (closure.engine:box-height local) 23d0)
                  (> (closure.engine:box-width local) (closure.engine:box-width month)))))))

(defun test-time-input ()
  (let* ((root (closure.engine:layout-html
                "<input id='t' type='time'>"
                :width 400 :height 40
                :stylesheet "body{margin:0}"))
         (time (closure.engine:find-box root "t")))
    (check "a time input is 103 by 24"
           (and time
                (~ (closure.engine:box-width time) 103d0)
                (~ (closure.engine:box-height time) 24d0)))))

(defun test-control-baseline ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'><input id='f' type='file'> <input id='r' type='range'> <input id='c' type='color'> <input id='t' type='time'></p>"
                :width 1024 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (p (closure.engine:find-box root "p"))
         (file (closure.engine:find-box root "f"))
         (range (closure.engine:find-box root "r"))
         (color (closure.engine:find-box root "c"))
         (time (closure.engine:find-box root "t")))
    (check "control baselines" (and p file range color time))
    (check "the control line is 28.5 tall"
           (~ (closure.engine:box-height p) 28.5d0 0.2d0))
    (check "a file input sits 6px below the color input"
           (~ (- (closure.engine:box-y file) (closure.engine:box-y color)) 6d0 0.2d0))
    (check "a range sits 5px below the color input"
           (~ (- (closure.engine:box-y range) (closure.engine:box-y color)) 5d0 0.2d0))
    (check "a range keeps a 2px side margin"
           (~ (- (closure.engine:box-x range)
                 (+ (closure.engine:box-x file) (closure.engine:box-width file)))
              6d0 1d0))
    (check "a time input sits 4.5px below the color input"
           (~ (- (closure.engine:box-y time) (closure.engine:box-y color)) 4.5d0 0.2d0))))

(defun test-input-widgets ()
  (let* ((root (closure.engine:layout-html
                "<input id='f' type='file'><input id='g' type='range'><input id='c' type='color'>"
                :width 800 :height 40
                :stylesheet "body{margin:0}"))
         (file (closure.engine:find-box root "f"))
         (range (closure.engine:find-box root "g"))
         (color (closure.engine:find-box root "c")))
    (check "file, range, and color" (and file range color))
    (check "a file input is 253 by 21"
           (and file
                (~ (closure.engine:box-width file) 253d0)
                (~ (closure.engine:box-height file) 21d0)))
    (check "a range is 129 by 16"
           (and range
                (~ (closure.engine:box-width range) 129d0)
                (~ (closure.engine:box-height range) 16d0)))
    (check "a color input is 50 by 27"
           (and color
                (~ (closure.engine:box-width color) 50d0)
                (~ (closure.engine:box-height color) 27d0)))))

(defun test-check-submit ()
  (let* ((root (closure.engine:layout-html
                "<input id='c' type='checkbox'><input id='r' type='radio'><input id='s' type='submit' value='Go'><input id='z' type='reset' value='Reset'>"
                :width 400 :height 40
                :stylesheet "body{margin:0}"))
         (check (closure.engine:find-box root "c"))
         (radio (closure.engine:find-box root "r"))
         (submit (closure.engine:find-box root "s"))
         (reset (closure.engine:find-box root "z")))
    (check "checkbox, radio, and buttons" (and check radio submit reset))
    (check "a checkbox and a radio are 13 by 13"
           (and check radio
                (~ (closure.engine:box-width check) 13d0)
                (~ (closure.engine:box-height check) 13d0)
                (~ (closure.engine:box-width radio) 13d0)
                (~ (closure.engine:box-height radio) 13d0)))
    (check "submit and reset shrink to their labels"
           (and submit reset
                (~ (closure.engine:box-width submit) 34.48d0 0.15d0)
                (~ (closure.engine:box-height submit) 21d0)
                (~ (closure.engine:box-width reset) 53.25d0 0.15d0)
                (~ (closure.engine:box-height reset) 21d0)))))

(defun test-open-details ()
  (let* ((root (closure.engine:layout-html
                "<details id='d' open><summary id='s'>Summary</summary><p id='h'>Hidden</p></details>"
                :width 800 :height 120
                :stylesheet "body{margin:0}"))
         (details (closure.engine:find-box root "d"))
         (summary (closure.engine:find-box root "s"))
         (hidden (closure.engine:find-box root "h")))
    (check "an open details shows its body"
           (and details summary hidden
                (~ (closure.engine:box-height details) 52d0)
                (~ (closure.engine:box-height summary) 18d0)
                (~ (closure.engine:box-y hidden) 34d0)
                (~ (closure.engine:box-height hidden) 18d0)
                (eq (closure.engine::box-marker summary) :disclosure-open)))))

(defun test-fieldset-border ()
  (let ((path "/tmp/closure-engine-fieldset.png"))
    (closure.engine:render-html
     "<fieldset><legend>Legend</legend>Field</fieldset>"
     :width 400 :height 80
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 4 1)
      (check "the fieldset border is not at the top of the box"
             (and (> r 250) (> g 250) (> b 250))))
    (multiple-value-bind (r g b) (png-rgb path 4 8)
      (check "the fieldset border crosses the legend"
             (and (< r 180) (< g 180) (< b 180) (> r 140))))
    (multiple-value-bind (r g b) (png-rgb path 4 9)
      (check "the inner fieldset edge is the border color"
             (and (> r 220) (> g 220) (> b 220) (< r 250))))
    (multiple-value-bind (r g b) (png-rgb path 4 52)
      (declare (ignore b))
      (check "the fieldset bottom edge is the dark groove"
             (and (> r 140) (< r 180) (> g 140) (< g 180))))
    (multiple-value-bind (r g b) (png-rgb path 4 53)
      (check "the fieldset bottom edge is the border color"
             (and (> r 220) (> g 220) (> b 220) (< r 250))))
    (multiple-value-bind (r g b) (png-rgb path 17 8)
      (check "the legend leaves a gap in the top border"
             (and (> r 250) (> g 250) (> b 250))))
    (multiple-value-bind (r g b) (png-rgb path 100 24)
      (check "the field text does not repeat the fieldset border"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-fieldset-details ()
  (let* ((root (closure.engine:layout-html
                "<fieldset id='f'><legend id='l'>Legend</legend>Field</fieldset>
                 <details id='d'><summary id='s'>Summary</summary>Hidden</details>
                 <table id='t'><tr><th id='h'>Head</th></tr></table>"
                :width 400 :height 200
                :stylesheet "body{margin:0}"))
         (field (closure.engine:find-box root "f"))
         (legend (closure.engine:find-box root "l"))
         (details (closure.engine:find-box root "d"))
         (summary (closure.engine:find-box root "s"))
         (table (closure.engine:find-box root "t"))
         (head (closure.engine:find-box root "h"))
         (texts nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (member (closure.engine::box-text b) '("Summary" "Hidden" "Field")
                                    :test #'string=))
                   (push b texts))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (let ((sum (find "Summary" texts :key #'closure.engine::box-text :test #'string=))
          (hidden (find "Hidden" texts :key #'closure.engine::box-text :test #'string=))
          (field-text (find "Field" texts :key #'closure.engine::box-text :test #'string=)))
      (check "fieldset, details, and header cell" (and field legend details summary table head))
      (check "fieldset is inset 2px and the legend sits on its top edge"
             (and field legend
                  (~ (closure.engine:box-x field) 2d0)
                  (~ (closure.engine:box-y legend) (closure.engine:box-y field))))
      (check "the field text follows the legend and the top padding"
             (and field legend field-text
                  (> (closure.engine:box-y field-text)
                     (+ (closure.engine:box-y legend) (closure.engine:box-height legend)))))
      (check "a closed details hides everything but the summary"
             (and details summary (not hidden)
                  (~ (closure.engine:box-height details) (closure.engine:box-height summary))))
      (check "the summary marker indents its text"
             (and summary sum (> (closure.engine:box-x sum) (+ (closure.engine:box-x summary) 10d0))))
      (check "a header cell is centered and the table shrinks around it"
             (and head table
                  (eq (closure.engine::computed-text-align (closure.engine::box-style head)) :center)
                  (< (closure.engine:box-width table) 80d0)
                  (~ (- (closure.engine:box-width table) (closure.engine:box-width head)) 4d0 0.5d0)))
      (check "the legend shrinks to its text"
             (and legend (< (closure.engine:box-width legend) 80d0))))))

(defun test-legend-out-of-flow ()
  (let* ((html "<fieldset id='f' style='position:relative;margin:0;border:none;padding:0'>
                  <legend style='padding:0'>
                    <span id='a' style='display:block;position:absolute;left:0;width:40px;height:12px;background:#0f0'></span>
                  </legend>
                  <div style='width:40px;height:12px;background:#f00'></div>
                </fieldset>
                <fieldset id='g' style='contain:paint;margin:20px 0 0 24px;border:none;padding:0'>
                  <legend style='padding:0'>
                    <span id='b' style='display:block;position:fixed;left:0;width:40px;height:12px;background:#0f0'></span>
                  </legend>
                  <div style='width:40px;height:12px;background:#f00'></div>
                </fieldset>")
         (path "/tmp/closure-engine-legend-out-of-flow.png")
         (root (closure.engine:render-html html :width 120 :height 60
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (field (closure.engine:find-box root "f"))
         (contained (closure.engine:find-box root "g"))
         (abs (closure.engine:find-box root "a"))
         (fixed (closure.engine:find-box root "b")))
    (check "an absolute box in a legend uses the positioned fieldset"
           (and field abs
                (~ (closure.engine:box-x abs) (closure.engine:box-x field))))
    (check "a fixed box in a paint-contained legend uses the fieldset, not the viewport"
           (and contained fixed
                (~ (closure.engine:box-x contained) 24d0)
                (~ (closure.engine:box-x fixed) (closure.engine:box-x contained))))
    (multiple-value-bind (r g b) (png-rgb path 4 4)
      (check "the absolute legend box paints over the fieldset content"
             (and (< r 20) (> g 240) (< b 20))))
    (when contained
      (multiple-value-bind (r g b)
          (png-rgb path
                   (round (+ (closure.engine:box-x contained) 4d0))
                   (round (+ (closure.engine:box-y contained) 4d0)))
        (check "the fixed legend box paints over the contained fieldset content"
               (and (< r 20) (> g 240) (< b 20)))))))

(defun test-fieldset-border-gap-margin ()
  (let* ((html "<fieldset id='f' style='border:none;border-left:40px solid #f00;margin:0;padding:0;height:40px'>
                  <legend id='l' style='padding:0;margin-left:-16px;width:40px;height:40px'></legend>
                </fieldset>")
         (path "/tmp/closure-engine-fieldset-gap-margin.png")
         (root (closure.engine:render-html html :width 120 :height 60
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (field (closure.engine:find-box root "f"))
         (legend (closure.engine:find-box root "l")))
    (check "a specified legend width stays wider than its empty contents"
           (and legend (~ (closure.engine:box-width legend) 40d0)))
    (check "a negative legend margin shifts the legend over the left border"
           (and field legend
                (~ (closure.engine:box-x legend)
                   (- (+ (closure.engine:box-x field) 40d0) 16d0))))
    (multiple-value-bind (r g b) (png-rgb path 4 8)
      (check "the uncovered strip of the left border stays red"
             (and (> r 240) (< g 20) (< b 20))))
    (multiple-value-bind (r g b) (png-rgb path 30 8)
      (check "the legend gap hides the overlapped left border"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-fieldset-border-gap-relative ()
  (let* ((html "<fieldset id='f' style='border:none;border-top:40px solid #f00;margin:0;padding:0;width:80px'>
                  <legend id='l' style='padding:0;margin:0;width:40px;height:20px;background:#0f0;position:relative;left:8px;top:4px'></legend>
                </fieldset>")
         (path "/tmp/closure-engine-fieldset-gap-relative.png")
         (root (closure.engine:render-html html :width 120 :height 60
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (field (closure.engine:find-box root "f"))
         (legend (closure.engine:find-box root "l")))
    (check "a legend shorter than the top border is centered on that border, then relatively offset"
           (and field legend
                (~ (closure.engine:box-x legend)
                   (+ (closure.engine:box-x field) 8d0))
                (~ (closure.engine:box-y legend)
                   (+ (closure.engine:box-y field) 14d0))))
    (multiple-value-bind (r g b) (png-rgb path 50 20)
      (check "the thick top border stays red beside the static legend gap"
             (and (> r 240) (< g 20) (< b 20))))
    (multiple-value-bind (r g b) (png-rgb path 4 4)
      (check "the gap stays at the legend's static position through the border"
             (and (> r 250) (> g 250) (> b 250))))
    (multiple-value-bind (r g b) (png-rgb path 44 20)
      (check "the relatively shifted legend paints over the border"
             (and (< r 20) (> g 240) (< b 20))))))

(defun test-legend-position-relative ()
  (let* ((html "<p>There should be no red.</p>
                <div style='position:absolute;left:208px;width:100px;height:100px;background:red;z-index:-1'></div>
                <fieldset style='border:100px solid #0f0;width:200px;padding:0;margin:0'>
                  <legend style='position:relative;left:100px;width:100px;height:100px;padding:0'></legend>
                </fieldset>")
         (path "/tmp/closure-engine-legend-position-relative.png")
         (root (closure.engine:render-html html :width 800 :height 600
                                          :stylesheet "body{margin:0}"
                                          :output path)))
    (check "a relative legend fieldset still lays out"
           (not (null root)))
    (multiple-value-bind (r g b) (png-rgb path 220 80)
      (check "a relative legend leaves no red showing through the fieldset"
             (and (< r 20) (> g 240) (< b 20))))))

(defun test-legend-auto-margins ()
  (let* ((html "<fieldset id='f' style='margin:0;border:4px solid black;padding:0 10px 0 20px;width:200px'>
                  <legend id='a' style='margin:0;margin-left:auto;padding:0;width:40px;height:16px'></legend>
                </fieldset>
                <fieldset id='g' style='margin:0;border:4px solid black;padding:0 10px 0 20px;width:200px'>
                  <legend id='b' style='margin:0 auto;padding:0;width:40px;height:16px'></legend>
                </fieldset>
                <fieldset id='h' style='margin:0;border:4px solid black;padding:0 10px 0 20px;width:200px'>
                  <legend id='c' style='margin:0 auto 0 12px;padding:0;width:40px;height:16px'></legend>
                </fieldset>
                <fieldset id='i' style='margin:0;border:4px solid black;padding:0 10px 0 20px;width:200px'>
                  <legend id='d' style='margin:0;margin-left:auto;margin-right:10%;padding:0;height:16px'>
                    <span style='display:block;width:30px;height:16px'></span>
                  </legend>
                </fieldset>")
         (root (closure.engine:layout-html html :width 400 :height 200
                                          :stylesheet "body{margin:0}"))
         (field (closure.engine:find-box root "f"))
         (right (closure.engine:find-box root "a"))
         (center (closure.engine:find-box root "b"))
         (start (closure.engine:find-box root "c"))
         (fit-field (closure.engine:find-box root "i"))
         (fit (closure.engine:find-box root "d"))
         (content-x (and field (+ (closure.engine:box-x field) 4d0 20d0))))
    (check "legend auto-margin boxes" (and field right center start fit-field fit content-x))
    (check "margin-left:auto puts a specified-width legend at the content end"
           (and right (~ (closure.engine:box-x right) (+ content-x 160d0))))
    (check "two auto margins center a specified-width legend in the content box"
           (and center (~ (closure.engine:box-x center) (+ content-x 80d0))))
    (check "margin-right:auto keeps a specified left margin"
           (and start (~ (closure.engine:box-x start) (+ content-x 12d0))))
    (check "a shrink-to-fit legend uses its fit width when margin-left is auto"
           (and fit fit-field
                (~ (closure.engine:box-width fit) 30d0)
                (~ (closure.engine:box-x fit)
                   (+ (closure.engine:box-x fit-field) 4d0 20d0
                      (- 200d0 30d0 20d0)))))))

(defun test-legend-block-margins ()
  (let* ((html "<fieldset id='tall' style='margin:0;border:2px solid blue;border-top-width:12px;padding:4px;width:40px'>
                  <legend id='tl' style='margin:0;margin-top:-30px;padding:0;width:10px;height:20px'></legend>
                  <div id='tc' style='margin:0;height:10px'></div>
                </fieldset>
                <fieldset id='short' style='margin:0;border:2px solid blue;border-top-width:12px;padding:4px;width:40px'>
                  <legend id='sl' style='margin:0;margin-bottom:10px;padding:0;width:10px;height:6px'></legend>
                  <div id='sc' style='margin:0;height:10px'></div>
                </fieldset>")
         (root (closure.engine:layout-html html :width 200 :height 160
                                          :stylesheet "body{margin:0}"))
         (tall (closure.engine:find-box root "tall"))
         (tall-legend (closure.engine:find-box root "tl"))
         (tall-content (closure.engine:find-box root "tc"))
         (short (closure.engine:find-box root "short"))
         (short-legend (closure.engine:find-box root "sl"))
         (short-content (closure.engine:find-box root "sc")))
    (check "legend block-margin boxes" (and tall tall-legend tall-content short short-legend short-content))
    (check "a negative legend margin-top stops when the legend meets the border bottom"
           (and tall tall-legend
                (~ (closure.engine:box-y tall-legend)
                   (- (+ (closure.engine:box-y tall) 12d0) 20d0))))
    (check "content stays below the border after a clamped negative legend margin"
           (and tall tall-content
                (~ (closure.engine:box-y tall-content)
                   (+ (closure.engine:box-y tall) 12d0 4d0))))
    (check "a short legend margin-bottom lifts the legend to the top of the border"
           (and short short-legend
                (~ (closure.engine:box-y short-legend) (closure.engine:box-y short))))
    (check "a short legend margin-bottom pushes content below the margin box"
           (and short short-content
                (~ (closure.engine:box-y short-content)
                   (+ (closure.engine:box-y short) 6d0 10d0 4d0)))))
  (let* ((html "<div id='p' style='position:absolute;margin:0;padding:0;border:0;width:20px;height:12px'>
                  <div id='c' style='margin:0;margin-top:3px;height:6px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 80 :height 40
                                          :stylesheet "body{margin:0}"))
         (parent (closure.engine:find-box root "p"))
         (child (closure.engine:find-box root "c")))
    (check "an absolute box keeps a child's top margin"
           (and parent child
                (~ (closure.engine:box-y child)
                   (+ (closure.engine:box-y parent) 3d0)))))
  (let* ((html "<div id='box' style='margin:0;width:50px;height:50px;background:#0a0;transform:rotate(180deg);transform-origin:50% bottom'></div>")
         (root (closure.engine:layout-html html :width 80 :height 80
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "box"))
         (origin (and box (closure.engine:style-value box :transform-origin))))
    (check "transform-origin bottom resolves against the border box"
           (and box origin (eq (car origin) :origin)
                (~ (nth-value 1 (closure.engine::transform-origin-offset box))
                   (+ (closure.engine:box-y box) 50d0))))))

(defun test-legend-margin-content-edge ()
  (let* ((html "<fieldset id='f' style='margin:0;border:10px solid green;padding:0;width:80px'>
                  <legend id='l' style='margin:10px 0 20px;padding:0;width:20px;height:10px'></legend>
                  <div id='c' style='margin:10px 0;height:10px'></div>
                </fieldset>")
         (root (closure.engine:layout-html html :width 120 :height 120
                                          :stylesheet "body{margin:0}"))
         (field (closure.engine:find-box root "f"))
         (legend (closure.engine:find-box root "l"))
         (content (closure.engine:find-box root "c")))
    (check "legend margin content boxes" (and field legend content))
    (check "legend block margins drop the legend by its top margin"
           (and field legend
                (~ (closure.engine:box-y legend)
                   (+ (closure.engine:box-y field) 10d0))))
    (check "content keeps its top margin below the legend margin box"
           (and field content
                (~ (closure.engine:box-y content)
                   (+ (closure.engine:box-y field) 50d0))))
    (check "an auto fieldset includes the content margin below the legend"
           (and field (~ (closure.engine:box-height field) 80d0))))
  (let* ((html "<div style='position:absolute;left:0;top:0;width:40px;height:40px;background:#f00;z-index:-1'></div>
                <fieldset id='cover' style='margin:0;border:0;padding:0;width:40px;height:40px;background:#fff'>
                  <legend style='margin:0;padding:0;width:10px;height:10px'></legend>
                </fieldset>")
         (path "/tmp/closure-engine-legend-margin-content.png"))
    (closure.engine:render-html html :width 80 :height 60
                               :stylesheet "body{margin:0}"
                               :output path)
    (multiple-value-bind (r g b) (png-rgb path 20 20)
      (check "a negative z-index layer stays behind an opaque fieldset"
             (and (> r 250) (> g 250) (> b 250)))))
  (let* ((html "<div style='position:relative;width:200px;height:20px'>
                  <div id='a' style='position:absolute;background:#ccc'>X</div>
                </div>")
         (root (closure.engine:layout-html html :width 240 :height 40
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "a")))
    (check "an absolute text-only div shrinks to its text"
           (and box (< (closure.engine:box-width box) 40d0)
                (> (closure.engine:box-width box) 8d0)))))

(defun test-legend-display-blockify ()
  (let* ((html "<fieldset id='f' style='margin:0;border:0;padding:0'>
                  <legend id='skip' style='display:none'>Skip</legend>
                  <legend id='l' style='display:inline;width:80px;padding:0;margin:0'>Hi</legend>
                </fieldset>
                <fieldset id='g' style='margin:0;border:0;padding:0'>
                  <legend id='r' style='display:ruby;padding:0;margin:0;width:120px'>
                    <span id='rb' style='display:ruby-base'>Base</span>
                    <span id='rt' style='display:ruby-text'>Note</span>
                  </legend>
                </fieldset>
                <fieldset id='h' style='margin:0;border:0;padding:0'>
                  <legend id='t' style='display:table;padding:0;margin:0;width:120px;border-spacing:0'>
                    <span id='c1' style='display:table-cell'>A</span>
                    <span id='c2' style='display:table-cell'>B</span>
                  </legend>
                </fieldset>
                <legend id='out' style='display:inline;width:80px;padding:0'>Hi</legend>")
         (root (closure.engine:layout-html html :width 240 :height 160
                                          :stylesheet "body{margin:0}"))
         (legend (closure.engine:find-box root "l"))
         (base (closure.engine:find-box root "rb"))
         (note (closure.engine:find-box root "rt"))
         (left (closure.engine:find-box root "c1"))
         (right (closure.engine:find-box root "c2"))
         (outside (closure.engine:find-box root "out")))
    (check "a later legend is blockified when the first legend is not rendered"
           (and legend (~ (closure.engine:box-width legend) 80d0)))
    (check "ruby parts of a ruby legend stack as blocks"
           (and base note
                (> (closure.engine:box-y note) (closure.engine:box-y base))))
    (check "table-cell children of a table legend share one row"
           (and left right
                (> (closure.engine:box-x right) (closure.engine:box-x left))
                (~ (closure.engine:box-y right) (closure.engine:box-y left))))
    (check "a legend outside a fieldset keeps an inline width"
           (and outside (< (closure.engine:box-width outside) 80d0)))))

(defun test-legend-tall-fieldset ()
  (let* ((html "<fieldset id='short' style='margin:0;border:10px solid green;padding:0;height:8px;width:80px'>
                  <legend id='sl' style='margin:0;padding:0;width:12px;height:50px'></legend>
                  <div id='sc' style='margin:0;height:6px'></div>
                </fieldset>
                <fieldset id='roomy' style='margin:0;border:10px solid green;padding:4px;height:40px;width:80px'>
                  <legend id='rl' style='margin:0;padding:0;width:12px;height:16px'></legend>
                  <div id='rc' style='margin:0;height:6px'></div>
                </fieldset>
                <fieldset id='fit' style='margin:0;border:16px solid green;padding:0;height:0;width:32px'>
                  <legend id='fl' style='margin:0;padding:0;width:12px;height:32px'></legend>
                </fieldset>")
         (root (closure.engine:layout-html html :width 160 :height 220
                                          :stylesheet "body{margin:0}"))
         (short (closure.engine:find-box root "short"))
         (short-legend (closure.engine:find-box root "sl"))
         (short-content (closure.engine:find-box root "sc"))
         (roomy (closure.engine:find-box root "roomy"))
         (roomy-legend (closure.engine:find-box root "rl"))
         (roomy-content (closure.engine:find-box root "rc"))
         (fit (closure.engine:find-box root "fit"))
         (fit-legend (closure.engine:find-box root "fl")))
    (check "tall legend fieldset boxes"
           (and short short-legend short-content roomy roomy-legend roomy-content
                fit fit-legend))
    (check "a tall legend consumes a short specified height and leaves room for both borders"
           (and short short-legend
                (~ (closure.engine:box-height short) 40d0)
                (~ (closure.engine:box-y short-legend) (closure.engine:box-y short))))
    (check "content stays below a tall legend that overflowed the specified height"
           (and short short-content short-legend
                (~ (closure.engine:box-y short-content)
                   (+ (closure.engine:box-y short-legend) 50d0))))
    (check "a specified height that already fits the shifted frame stays"
           (and roomy (~ (closure.engine:box-height roomy) 68d0)))
    (check "content in a roomy fieldset still follows the legend"
           (and roomy roomy-content roomy-legend
                (>= (closure.engine:box-y roomy-content)
                    (+ (closure.engine:box-y roomy-legend)
                       (closure.engine:box-height roomy-legend)))))
    (check "a legend that fits a specified height does not grow the fieldset"
           (and fit fit-legend
                (~ (closure.engine:box-height fit) 32d0)
                (~ (closure.engine:box-height fit-legend) 32d0))))
  (let* ((html "<fieldset style='margin:0;border:10px solid green;padding:0;height:8px;width:80px;background:red'>
                  <legend style='margin:0;padding:0;width:12px;height:50px;background:lime'></legend>
                  HELLO
                </fieldset>")
         (path "/tmp/closure-engine-legend-tall.png")
         (root (closure.engine:render-html html :width 120 :height 90
                                          :stylesheet "body{margin:0;color:black}"
                                          :output path)))
    (let ((hello nil))
      (labels ((walk (b)
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (string= (or (closure.engine::box-text b) "") "HELLO"))
                   (setf hello b))
                 (dolist (c (closure.engine::box-children b)) (walk c))))
        (walk root))
      (check "tall legend overflow text"
             (and hello (>= (closure.engine:box-y hello) 50d0)))
      (when hello
        (let ((red nil)
              (x0 (floor (closure.engine:box-x hello)))
              (y0 (floor (closure.engine:box-y hello)))
              (x1 (ceiling (+ (closure.engine:box-x hello)
                              (closure.engine:box-width hello))))
              (y1 (ceiling (+ (closure.engine:box-y hello)
                              (closure.engine:box-height hello)))))
          (loop for y from y0 below y1 do
            (loop for x from x0 below x1 do
              (multiple-value-bind (r g b) (png-rgb path x y)
                (when (and (> r 200) (< g 40) (< b 40))
                  (setf red t)))))
          (check "overflowed fieldset text does not paint the fieldset background"
                 (not red)))))))

(defun test-fieldset-border-radius-alpha ()
  (let* ((html "<fieldset id='f' style='margin:0;padding:0;width:80px;height:40px;border:6px solid rgba(255,0,0,0.9);border-radius:12px;background:#008000'>
                  <legend id='l' style='margin:0;padding:0;width:24px;height:30px'></legend>
                </fieldset>")
         (path "/tmp/closure-engine-fieldset-radius-alpha.png")
         (root (closure.engine:render-html html :width 120 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (field (closure.engine:find-box root "f"))
         (legend (closure.engine:find-box root "l")))
    (check "a rounded fieldset keeps its legend on the top border"
           (and field legend
                (~ (closure.engine:box-y legend) (closure.engine:box-y field))))
    (let* ((fx (floor (closure.engine:box-x field)))
           (fy (floor (closure.engine:box-y field)))
           (fw (floor (closure.engine:box-width field)))
           (fh (floor (closure.engine:box-height field)))
           (lx (floor (+ (closure.engine:box-x legend) 8)))
           (ly (floor (+ (closure.engine:box-y legend) 14)))
           (mid-y (floor (+ fy (/ fh 2))))
           (bottom-y (1- (+ fy fh)))
           (bottom-x (floor (+ fx (/ fw 2)))))
      (multiple-value-bind (r g b) (png-rgb path (1+ fx) (+ fy 2))
        (check "the fieldset frame does not paint above the border through the legend"
               (and (> r 250) (> g 250) (> b 250))))
      (multiple-value-bind (r g b) (png-rgb path (+ fx 2) mid-y)
        (check "the straight left edge of a translucent rounded border stays red"
               (and (> r 180) (< g 90) (< b 40))))
      (multiple-value-bind (r g b) (png-rgb path lx ly)
        (check "the legend gap stays open on a rounded fieldset border"
               (and (< r 40) (> g 80) (< b 40))))
      (multiple-value-bind (r g b) (png-rgb path fx bottom-y)
        (check "a translucent rounded corner leaves the square corner empty"
               (and (> r 250) (> g 250) (> b 250))))
      (multiple-value-bind (r g b) (png-rgb path bottom-x bottom-y)
        (check "the straight bottom edge of the rounded border stays red"
               (and (> r 180) (< g 90) (< b 40))))))
  (let* ((html "<!DOCTYPE html><div style='position:absolute;top:20px;width:20px;height:20px;background:#0a0'></div>")
         (root (closure.engine:layout-html html :width 80 :height 60))
         (box nil))
    (labels ((walk (b)
               (when b
                 (when (and (closure.engine::box-style b)
                            (eq (closure.engine::computed-position (closure.engine::box-style b)) :absolute))
                   (setf box b))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (check "a viewport absolute box keeps its top after the root margin shift"
           (and box (~ (closure.engine:box-y box) 20d0)))))

(defun test-all-initial-fieldset ()
  (let* ((root (closure.engine:layout-html
                "<fieldset id='plain'><legend>Legend</legend>Field</fieldset>
                 <fieldset id='reset' style='all:initial;display:block;overflow:auto;width:64px;height:28px'></fieldset>
                 <div id='peer' style='all:initial;display:block;overflow:auto;width:64px;height:28px'></div>
                 <fieldset id='kept' style='width:48px;all:initial;display:block;width:72px;height:16px'></fieldset>"
                :width 240 :height 160
                :stylesheet "body{margin:0}"))
         (plain (closure.engine:find-box root "plain"))
         (reset (closure.engine:find-box root "reset"))
         (peer (closure.engine:find-box root "peer"))
         (kept (closure.engine:find-box root "kept")))
    (check "a fieldset keeps its user-agent margin and border"
           (and plain
                (> (closure.engine:box-x plain) 0d0)
                (> (closure.engine:box-height plain) 20d0)))
    (check "all:initial drops fieldset margin, border, and padding"
           (and reset peer
                (~ (closure.engine:box-x reset) 0d0)
                (~ (closure.engine:box-width reset) 64d0)
                (~ (closure.engine:box-height reset) 28d0)
                (~ (closure.engine:box-x reset) (closure.engine:box-x peer))
                (~ (closure.engine:box-width reset) (closure.engine:box-width peer))
                (~ (closure.engine:box-height reset) (closure.engine:box-height peer))))
    (check "a width after all:initial still sizes the fieldset"
           (and kept
                (~ (closure.engine:box-width kept) 72d0)
                (~ (closure.engine:box-height kept) 16d0)))))

(defun test-fieldset-containing-block ()
  (let* ((html "<div id='behind' style='position:absolute;top:0;left:0;width:40px;height:20px;background:#f00'></div>
                <fieldset id='f' style='position:relative;margin:0;border:none;padding:0;width:80px'>
                  <legend style='padding:0;width:40px;height:20px;background:#0f0'></legend>
                  <div id='a' style='position:absolute;top:0;left:0;width:40px;height:20px;background:#0f0'></div>
                </fieldset>
                <fieldset id='g' style='position:relative;filter:invert();overflow:hidden;margin:0;border:none;padding:0;width:60px;height:40px'>
                  <legend style='padding:0;width:0;height:0'></legend>
                  <div id='b' style='position:fixed;top:0;left:0;width:120px;height:16px;background:#f0f'></div>
                </fieldset>")
         (path "/tmp/closure-engine-fieldset-cb.png")
         (root (closure.engine:render-html html :width 120 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (field (closure.engine:find-box root "f"))
         (abs (closure.engine:find-box root "a"))
         (filtered (closure.engine:find-box root "g"))
         (fixed (closure.engine:find-box root "b")))
    (check "an absolute child stays at the fieldset top beside the legend"
           (and field abs
                (~ (closure.engine:box-y abs) (closure.engine:box-y field))
                (~ (closure.engine:box-x abs) (closure.engine:box-x field))))
    (check "an absolute child does not stretch the fieldset past its legend"
           (and field (~ (closure.engine:box-height field) 20d0)))
    (check "a filtered fieldset keeps its specified height"
           (and filtered (~ (closure.engine:box-height filtered) 40d0)))
    (check "a fixed child uses the filtered fieldset as its containing block"
           (and filtered fixed
                (~ (closure.engine:box-x fixed) (closure.engine:box-x filtered))
                (~ (closure.engine:box-y fixed) (closure.engine:box-y filtered))))
    (multiple-value-bind (r g b) (png-rgb path 4 4)
      (check "a later relative fieldset paints over an earlier absolute box"
             (and (< r 20) (> g 240) (< b 20))))
    (when filtered
      (multiple-value-bind (r g b)
          (png-rgb path
                   (round (+ (closure.engine:box-x filtered) 4d0))
                   (round (+ (closure.engine:box-y filtered) 4d0)))
        (check "invert turns the fixed magenta block green inside the fieldset"
               (and (< r 20) (> g 240) (< b 20))))
      (multiple-value-bind (r g b)
          (png-rgb path
                   (round (+ (closure.engine:box-x filtered) 70d0))
                   (round (+ (closure.engine:box-y filtered) 4d0)))
        (check "overflow clips the fixed block to the filtered fieldset"
               (and (> r 240) (> g 240) (> b 240)))))))

(defun test-fieldset-content-rtl ()
  (let ((field-path "/tmp/closure-engine-fieldset-nolegend.png")
        (div-path "/tmp/closure-engine-div-groove.png")
        (style "margin:0;width:80px;height:24px;border:2px groove #808080;padding:0"))
    (closure.engine:render-html
     (format nil "<fieldset style='~A'></fieldset>" style)
     :width 100 :height 40 :stylesheet "body{margin:0}" :output field-path)
    (closure.engine:render-html
     (format nil "<div style='~A'></div>" style)
     :width 100 :height 40 :stylesheet "body{margin:0}" :output div-path)
    (dolist (point '((4 0) (4 1) (4 25) (0 12) (81 12)))
      (multiple-value-bind (fr fg fb) (png-rgb field-path (first point) (second point))
        (multiple-value-bind (dr dg db) (png-rgb div-path (first point) (second point))
          (check "a legend-less fieldset groove matches a div"
                 (and (= fr dr) (= fg dg) (= fb db))))))))

(defun test-fieldset-list-item ()
  (let* ((root (closure.engine:layout-html
                "<fieldset id='plain'><div id='a'>Field</div></fieldset>
                 <fieldset id='item' style='display:list-item;list-style-type:square;list-style-position:inside'><div id='b'>Field</div></fieldset>
                 <div id='li' style='display:list-item'>Item</div>"
                :width 400 :height 200
                :stylesheet "body{margin:0}fieldset{margin:0 40px}"))
         (plain (closure.engine:find-box root "plain"))
         (item (closure.engine:find-box root "item"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (li (closure.engine:find-box root "li")))
    (check "a fieldset with display list-item has no marker"
           (and item (null (closure.engine::box-marker item))))
    (check "an inside list style does not indent fieldset content"
           (and a b plain item
                (~ (closure.engine:box-x a) (closure.engine:box-x b))
                (~ (closure.engine:box-x plain) (closure.engine:box-x item))))
    (check "a div with display list-item still has a marker"
           (and li (eq (closure.engine::box-marker li) :disc)))))

(defun test-legend-list-item-numbering ()
  (let* ((html "<fieldset id='f' style='margin:0;padding:0;border:0;list-style-type:decimal'>
                  <div id='a' style='display:list-item;margin:0 40px;padding:0'>A</div>
                  <div id='skip' style='display:none'>Skip</div>
                  <div id='plain' style='margin:0 40px;padding:0'>Plain</div>
                  <div id='c' style='display:list-item;margin:0 40px;padding:0'>C</div>
                  <legend id='b' style='display:list-item;margin:0 40px;padding:0'>B</legend>
                </fieldset>")
         (root (closure.engine:layout-html html :width 400 :height 200
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (plain (closure.engine:find-box root "plain")))
    (check "list-item siblings number in source order, including a trailing legend"
           (and a b c
                (string= (closure.engine::box-marker a) "1.")
                (string= (closure.engine::box-marker c) "2.")
                (string= (closure.engine::box-marker b) "3.")))
    (check "a hidden sibling and a block sibling do not take a list number"
           (and plain (null (closure.engine::box-marker plain))
                a c
                (string= (closure.engine::box-marker a) "1.")
                (string= (closure.engine::box-marker c) "2.")))
    (check "the legend is painted before earlier list items even when numbered last"
           (and a b (< (closure.engine:box-y b) (closure.engine:box-y a))))))

(defun test-fieldset-painting-order ()
  (let* ((html "<fieldset id='f' style='margin:0;padding:0;border:16px solid #f00;width:0;min-width:0;height:0'>
                  <legend id='l' style='margin:0;padding:0;margin-left:-16px;width:32px;height:32px;background:#008000'>
                    <span style='float:right;margin-top:16px;width:16px;height:16px;background:#f00'></span>
                  </legend>
                  <div id='c' style='margin:-16px 0 0;width:32px;height:32px;background:#00ff00'></div>
                </fieldset>")
         (path "/tmp/closure-engine-fieldset-painting-order.png")
         (root (closure.engine:render-html html :width 80 :height 60
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (field (closure.engine:find-box root "f"))
         (legend (closure.engine:find-box root "l"))
         (content (closure.engine:find-box root "c")))
    (check "a negative content margin pulls fieldset content over the legend"
           (and field legend content
                (~ (closure.engine:box-y content)
                   (+ (closure.engine:box-y legend) 16d0))
                (~ (closure.engine:box-x content)
                   (+ (closure.engine:box-x field) 16d0))))
    (multiple-value-bind (r g b) (png-rgb path 20 20)
      (check "fieldset content paints over a float in the legend"
             (and (< r 20) (> g 240) (< b 20))))
    (multiple-value-bind (r g b) (png-rgb path 2 2)
      (check "the legend stays green where the content does not cover it"
             (and (< r 20) (> g 100) (< g 160) (< b 20))))))

(defun test-fieldset-grid-template ()
  (let* ((root (closure.engine:layout-html
                "<fieldset id='f' style='display:grid;width:100px;height:60px;margin:0;border:0;padding:0;grid-template:20px 40px / 40px 60px;grid-template-areas:\"a b\" \"c d\"'>
                   <div id='x' style='grid-area:d'></div>
                 </fieldset>"
                :width 200 :height 120
                :stylesheet "body{margin:0}"))
         (field (closure.engine:find-box root "f"))
         (item (closure.engine:find-box root "x")))
    (check "a fieldset propagates its grid template to a named area"
           (and field item
                (~ (closure.engine:box-x item) (+ (closure.engine:box-x field) 40d0))
                (~ (closure.engine:box-y item) (+ (closure.engine:box-y field) 20d0))
                (~ (closure.engine:box-width item) 60d0)
                (~ (closure.engine:box-height item) 40d0)))))

(defun test-margin-unit ()
  (let* ((root (closure.engine:layout-html
                "<h2 id='h'>Heading</h2>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (h2 (closure.engine:find-box root "h")))
    (check "a used margin truncates to 1/64px"
           (and h2 (~ (closure.engine:box-y h2) 19.90625d0 0.001d0)))))

(defun test-smaller-headings ()
  (let* ((root (closure.engine:layout-html
                "<h4 id='h4'>Hi</h4><h5 id='h5'>Hi</h5><h6 id='h6'>Hi</h6>"
                :width 400 :height 240
                :stylesheet "body{margin:0}"))
         (h4 (closure.engine:find-box root "h4"))
         (h5 (closure.engine:find-box root "h5"))
         (h6 (closure.engine:find-box root "h6")))
    (check "smaller headings" (and h4 h5 h6))
    (check "h4 keeps the parent size and a 1.33em margin"
           (and h4 (~ (closure.engine:box-y h4) 21.28d0 0.05d0)
                (~ (closure.engine::computed-font-size (closure.engine::box-style h4)) 16d0 0.01d0)))
    (check "h5 is 0.83em with a 1.67em margin"
           (and h5 (~ (closure.engine::computed-font-size (closure.engine::box-style h5)) 13.28d0 0.02d0)))
    (check "h6 is 0.67em"
           (and h6 (~ (closure.engine::computed-font-size (closure.engine::box-style h6)) 10.72d0 0.02d0)))
    (check "a heading margin separates h5 from h4"
           (and h4 h5 (> (closure.engine:box-y h5)
                         (+ (closure.engine:box-y h4) (closure.engine:box-height h4)))))))

(defun test-br-and-center ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>one<br>two</p><center id='c'>Mid</center><article id='a'>Article</article>"
                :width 200 :height 120
                :stylesheet "body{margin:0} p{margin:0}"))
         (p (closure.engine:find-box root "p"))
         (center (closure.engine:find-box root "c"))
         (article (closure.engine:find-box root "a"))
         (lines nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (member (closure.engine::box-text b) '("one" "two" "Mid") :test #'string=))
                   (push b lines))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (let ((one (find "one" lines :key #'closure.engine::box-text :test #'string=))
          (two (find "two" lines :key #'closure.engine::box-text :test #'string=))
          (mid (find "Mid" lines :key #'closure.engine::box-text :test #'string=)))
      (check "br and center boxes" (and p center article one two mid))
      (check "br puts the next word on the following line"
             (and one two (> (closure.engine:box-y two) (closure.engine:box-y one))))
      (check "center puts the word in the middle of the line"
             (and center mid
                  (> (closure.engine:box-x mid) (+ (closure.engine:box-x center) 40d0))
                  (< (+ (closure.engine:box-x mid) (closure.engine:box-width mid))
                     (- (+ (closure.engine:box-x center) (closure.engine:box-width center)) 40d0))))
      (check "article is a full-width block"
             (and article (~ (closure.engine:box-width article) 200d0)
                  (~ (closure.engine:box-x article) 0d0)))
      (let* ((spaced (closure.engine:layout-html
                      "<p><b id='b'>bold</b> <i id='i'>italic</i></p>"
                      :width 300 :height 40
                      :stylesheet "body{margin:0} p{margin:0}"))
             (bold (closure.engine:find-box spaced "b"))
             (italic (closure.engine:find-box spaced "i")))
        (check "a space between two elements is kept"
               (and bold italic
                    (~ (- (closure.engine:box-x italic)
                          (+ (closure.engine:box-x bold) (closure.engine:box-width bold)))
                       4d0 0.2d0)))))))

(defun test-wbr ()
  (let* ((whole (closure.engine:layout-html
                 "<div id='w' style='width:40px'>Supercali</div>"
                 :width 200 :height 80 :stylesheet "body{margin:0}"))
         (split (closure.engine:layout-html
                 "<div id='b' style='width:40px'>Super<wbr>cali</div>"
                 :width 200 :height 80 :stylesheet "body{margin:0}"))
         (w (closure.engine:find-box whole "w"))
         (b (closure.engine:find-box split "b")))
    (check "unbroken word box" w)
    (check "wbr box" b)
    (check "a long word stays one line" (and w (< (closure.engine:box-height w) 28d0)))
    (check "wbr splits the word" (and b (> (closure.engine:box-height b) 30d0)))))

(defun test-nobr ()
  (let* ((wrap (closure.engine:layout-html
                "<div id='w' style='width:40px'>hello world</div>"
                :width 200 :height 80 :stylesheet "body{margin:0}"))
         (stuck (closure.engine:layout-html
                 "<div id='n' style='width:40px'><nobr>hello world</nobr></div>"
                 :width 200 :height 80 :stylesheet "body{margin:0}"))
         (w (closure.engine:find-box wrap "w"))
         (n (closure.engine:find-box stuck "n")))
    (check "wrapping box" w)
    (check "nobr box" n)
    (check "plain words wrap" (and w (> (closure.engine:box-height w) 30d0)))
    (check "nobr stays one line" (and n (< (closure.engine:box-height n) 28d0)))))

(defun test-text-overflow ()
  (labels ((text-of (root)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (eq (closure.engine::box-kind b) :text)
                              (push (or (closure.engine::box-text b) "") found))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               (apply #'concatenate 'string (nreverse found)))))
    (let* ((html "<div id='box' style='width:40px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis'>HelloWorld</div>")
           (out "/tmp/closure-ellipsis.png")
           (root (closure.engine:render-html html :width 80 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "box"))
           (shown (text-of root))
           (short (text-of (closure.engine:layout-html
                            "<div style='width:40px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis'>Hi</div>"
                            :width 80 :height 30 :stylesheet "body{margin:0}"))))
      (format t "~&  ellipsis text: ~S short: ~S~%" shown short)
      (check "ellipsis box" box)
      (check "the box stays the given width" (and box (~ (closure.engine:box-width box) 40d0)))
      (check "the overflowing word ends in an ellipsis"
             (and (search (string #\…) shown)
                  (not (search "HelloWorld" shown))))
      (check "a short word is left unchanged" (string= short "Hi"))
      (let ((ink nil))
        (loop for x from 2 to 36
              do (multiple-value-bind (r g b) (png-rgb out x 12)
                   (declare (ignore g b))
                   (when (< r 80) (setf ink t))))
        (check "the clipped line is painted" ink))
      (multiple-value-bind (r g b) (png-rgb out 55 12)
        (declare (ignore g b))
        (check "the line does not paint past the box" (> r 250))))))

(defun test-overflow-wrap ()
  (labels ((texts (root)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (eq (closure.engine::box-kind b) :text)
                              (push b found))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               (nreverse found))))
    (let* ((plain (closure.engine:layout-html
                   "<div id='p' style='width:40px'>HelloWorld</div>"
                   :width 120 :height 80 :stylesheet "body{margin:0}"))
           (broken (closure.engine:layout-html
                    "<div id='b' style='width:40px;overflow-wrap:break-word'>HelloWorld</div>"
                    :width 120 :height 80 :stylesheet "body{margin:0}"))
           (p (closure.engine:find-box plain "p"))
           (b (closure.engine:find-box broken "b"))
           (parts (texts broken))
           (joined (apply #'concatenate 'string
                          (mapcar (lambda (tb) (or (closure.engine::box-text tb) "")) parts))))
      (format t "~&  overflow-wrap pieces: ~S height ~A~%"
              joined (and b (closure.engine:box-height b)))
      (check "plain and broken boxes" (and p b parts))
      (check "a long word stays one line by default"
             (and p (< (closure.engine:box-height p) 28d0)))
      (check "break-word wraps the long word"
             (and b (> (closure.engine:box-height b) 30d0)))
      (check "the pieces still spell the word" (string= joined "HelloWorld"))
      (check "each piece fits in the box"
             (every (lambda (tb)
                      (and (<= (closure.engine:box-width tb)
                               (+ (closure.engine:box-width b) 0.5d0))
                           (>= (closure.engine:box-x tb) (- (closure.engine:box-x b) 0.5d0))
                           (<= (+ (closure.engine:box-x tb) (closure.engine:box-width tb))
                               (+ (closure.engine:box-x b) (closure.engine:box-width b) 0.5d0))))
                    parts)))))

(defun test-word-break ()
  (labels ((texts (root)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (eq (closure.engine::box-kind b) :text)
                              (push b found))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               (nreverse found))))
    (let* ((root (closure.engine:layout-html
                  "<div id='b' style='width:40px;word-break:break-all'>Hi World</div>"
                  :width 120 :height 80 :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "b"))
           (parts (texts root))
           (joined (apply #'concatenate 'string
                          (mapcar (lambda (tb) (or (closure.engine::box-text tb) "")) parts)))
           (top (and parts (reduce #'min parts :key #'closure.engine:box-y)))
           (first-line (apply #'concatenate 'string
                              (mapcar (lambda (tb) (or (closure.engine::box-text tb) ""))
                                      (remove-if-not (lambda (tb)
                                                       (and top (~ (closure.engine:box-y tb) top)))
                                                     parts)))))
      (format t "~&  word-break pieces: ~S first: ~S height ~A~%"
              (mapcar #'closure.engine::box-text parts)
              first-line
              (and box (closure.engine:box-height box)))
      (check "break-all box" (and box parts))
      (check "break-all wraps onto more than one line"
             (and box (> (closure.engine:box-height box) 30d0)))
      (check "the pieces still spell the words" (string= joined "Hi World"))
      (check "the first line breaks into the next word"
             (and first-line (search "W" first-line) (> (length first-line) 3)))
      (check "each break-all piece fits in the box"
             (every (lambda (tb)
                      (<= (+ (closure.engine:box-x tb) (closure.engine:box-width tb))
                          (+ (closure.engine:box-x box) (closure.engine:box-width box) 0.5d0)))
                    parts)))))

(defun test-caption-wraps ()
  (labels ((line-count (box)
             (let ((n 0))
               (labels ((walk (b)
                          (when b
                            (when (eq (closure.engine::box-kind b) :line) (incf n))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk box))
               n)))
    (let* ((html "<table id='t' style='border-collapse:collapse'>
                    <caption id='cap'>Top caption</caption>
                    <tr>
                      <td style='border:1px solid #000;padding:4px'>One</td>
                      <td style='border:1px solid #000;padding:4px'>Two</td>
                    </tr>
                  </table>")
           (root (closure.engine:layout-html html :width 400 :height 160
                                            :stylesheet "body{margin:0}"))
           (cap (closure.engine:find-box root "cap"))
           (lines (line-count cap)))
      (format t "~&  caption wrap: lines ~D height ~A width ~A~%"
              lines
              (and cap (closure.engine:box-height cap))
              (and cap (closure.engine:box-width cap)))
      (check "caption box" cap)
      (check "the caption wraps onto two lines above the cells"
             (= lines 2)))))

(defun test-pre-lines ()
  (let* ((html "<pre id='p'>mono one
mono two</pre>")
         (root (closure.engine:layout-html html :width 300 :height 80
                                          :stylesheet "body{margin:0} pre{margin:0}"))
         (pre (closure.engine:find-box root "p"))
         (lines nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (search "mono" (or (closure.engine::box-text b) "")))
                   (push b lines))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (setf lines (nreverse lines))
    (format t "~&  pre lines ~D~%" (length lines))
    (check "pre keeps both lines" (= (length lines) 2))
    (check "each pre line is 17px"
           (and pre (~ (closure.engine:box-height pre) 34d0)))
    (check "the second pre line starts at the same edge"
           (and (= (length lines) 2)
                (~ (closure.engine:box-x (first lines))
                   (closure.engine:box-x (second lines)))
                (> (closure.engine:box-y (second lines))
                   (closure.engine:box-y (first lines)))))))

(defun test-kerning ()
  (let* ((two (closure.engine::text-advance "Two" 16d0 "serif" :normal :normal))
         (parts (+ (closure.engine::text-advance "T" 16d0 "serif" :normal :normal)
                   (closure.engine::text-advance "w" 16d0 "serif" :normal :normal)
                   (closure.engine::text-advance "o" 16d0 "serif" :normal :normal))))
    (format t "~&  kern Two ~A parts ~A~%" two parts)
    (check "Two matches the browser advance"
           (~ two 28.21875d0 0.001d0))
    (check "Two is tucked tighter than its letters"
           (< two parts))))

(defun test-normal-line-height ()
  (let* ((html "<p id='p'>Hello</p><h1 id='h'>Hi</h1>")
         (root (closure.engine:layout-html html :width 240 :height 120
                                          :stylesheet "body{margin:0} p,h1{margin:0}"))
         (p (closure.engine:find-box root "p"))
         (h (closure.engine:find-box root "h")))
    (format t "~&  normal line: p ~A h1 ~A~%"
            (and p (closure.engine:box-height p))
            (and h (closure.engine:box-height h)))
    (check "a paragraph line is 18px"
           (and p (~ (closure.engine:box-height p) 18d0)))
    (check "a heading line is 37px"
           (and h (~ (closure.engine:box-height h) 37d0)))))

(defun test-default-serif ()
  (labels ((line-count (box)
             (let ((n 0))
               (labels ((walk (b)
                          (when b
                            (when (eq (closure.engine::box-kind b) :line) (incf n))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk box))
               n)))
    (let* ((html "<p id='p' style='width:220px'>Justified words wrap across the line and leave the last line packed at the start of the block.</p>")
           (root (closure.engine:layout-html html :width 400 :height 200
                                            :stylesheet "body{margin:0}"))
           (p (closure.engine:find-box root "p"))
           (lines (line-count p))
           (family (and p (closure.engine::computed-font-family
                           (closure.engine::box-style p)))))
      (format t "~&  default font: family ~A lines ~D~%" family lines)
      (check "the initial font is a serif" (equal '("serif") family))
      (check "the paragraph wraps onto three lines"
             (and p (= lines 3))))))

(defun test-justify ()
  (labels ((texts (root)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (plusp (length (or (closure.engine::box-text b) "")))
                                       (not (string= (closure.engine::box-text b) " ")))
                              (push b found))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               (nreverse found)))
           (lines-of (parts)
             (let ((groups nil))
               (dolist (tb parts)
                 (let ((group (find-if (lambda (g)
                                         (~ (closure.engine:box-y (car g))
                                            (closure.engine:box-y tb)))
                                       groups)))
                   (if group
                       (setf (cdr (last group)) (list tb))
                       (push (list tb) groups))))
               (nreverse groups)))
           (right-edge (group)
             (reduce #'max group
                     :key (lambda (tb)
                            (+ (closure.engine:box-x tb)
                               (closure.engine:box-width tb))))))
    (let* ((root (closure.engine:layout-html
                  "<div id='p' style='width:140px;text-align:justify'>alpha beta gamma delta epsilon zeta</div>"
                  :width 200 :height 80 :stylesheet "body{margin:0}"))
           (box (closure.engine:find-box root "p"))
           (groups (lines-of (texts root)))
           (first (car groups))
           (last-line (car (last groups)))
           (alone (closure.engine:layout-html
                   "<div id='s' style='width:300px;text-align:justify'>alpha beta</div>"
                   :width 320 :height 40 :stylesheet "body{margin:0}"))
           (single (closure.engine:find-box alone "s"))
           (single-words (texts alone)))
      (format t "~&  justify lines ~D first-right ~A last-right ~A box-right ~A~%"
              (length groups)
              (and first (right-edge first))
              (and last-line (right-edge last-line))
              (and box (+ (closure.engine:box-x box) (closure.engine:box-width box))))
      (check "justified lines" (and box first last-line (>= (length groups) 2)))
      (check "a wrapped line reaches the right edge"
             (and box first
                  (~ (right-edge first)
                     (+ (closure.engine:box-x box) (closure.engine:box-width box)))))
      (check "the last line stays packed at the start"
             (and box last-line
                  (~ (closure.engine:box-x (car last-line)) (closure.engine:box-x box))
                  (< (right-edge last-line)
                     (- (+ (closure.engine:box-x box) (closure.engine:box-width box)) 20d0))))
      (check "a single line is not stretched"
             (and single (>= (length single-words) 2)
                  (< (+ (closure.engine:box-x (second single-words))
                        (closure.engine:box-width (second single-words)))
                     (- (+ (closure.engine:box-x single) (closure.engine:box-width single)) 40d0)))))))

(defun test-collapsed-cell-half ()
  (let* ((html "<table id='t' style='border-collapse:collapse'>
                  <tr><td id='a' style='border:1px solid #000;padding:4px'>One</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 60
                                          :stylesheet "body{margin:0}"))
         (table (closure.engine:find-box root "t"))
         (a (closure.engine:find-box root "a"))
         (text (closure.engine::text-advance "One" 16d0 "serif" :normal :normal)))
    (format t "~&  half cell ~A,~A ~Ax~A table ~A text ~A~%"
            (and a (closure.engine:box-x a)) (and a (closure.engine:box-y a))
            (and a (closure.engine:box-width a)) (and a (closure.engine:box-height a))
            (and table (closure.engine:box-x table)) text)
    (check "collapsed half cell" (and table a))
    (check "the cell starts half a border inside the table"
           (and table a (~ (- (closure.engine:box-x a) (closure.engine:box-x table)) 0.5d0)
                (~ (- (closure.engine:box-y a) (closure.engine:box-y table)) 0.5d0)))
    (check "the cell is content, padding, and one border"
           (and a (~ (closure.engine:box-width a) (+ text 8d0 1d0))
                (~ (closure.engine:box-height a) 27d0)))))

(defun test-em ()
  (let* ((root (closure.engine:layout-html
                "<p><em id='e'>italic</em><span id='s'>italic</span></p>"
                :width 200 :height 40
                :stylesheet "body{margin:0} p{margin:0}"))
         (em (closure.engine:find-box root "e"))
         (plain (closure.engine:find-box root "s")))
    (check "em box" (and em plain))
    (check "em is italic"
           (and em (eq (closure.engine::computed-font-style (closure.engine::box-style em)) :italic)
                (~ (closure.engine:box-height em) 17d0)))
    (check "plain text stays roman"
           (and plain (eq (closure.engine::computed-font-style (closure.engine::box-style plain)) :normal)))))

(defun test-border-collapse ()
  (let* ((html "<table id='t' style='border-collapse:collapse'>
                  <tr>
                    <td id='a' style='border:4px solid #000;width:20px;height:10px'></td>
                    <td id='b' style='border:4px solid #000;width:20px;height:10px'></td>
                  </tr>
                  <tr>
                    <td id='c' style='border:4px solid #000;width:20px;height:10px'></td>
                    <td id='d' style='border:4px solid #000;width:20px;height:10px'></td>
                  </tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0} table{border-spacing:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c")))
    (format t "~&  collapse: a ~A,~A ~Ax~A b ~A c ~A~%"
            (and a (closure.engine:box-x a)) (and a (closure.engine:box-y a))
            (and a (closure.engine:box-width a)) (and a (closure.engine:box-height a))
            (and b (closure.engine:box-x b))
            (and c (closure.engine:box-y c)))
    (check "collapsed cells" (and a b c))
    (check "adjacent cells meet at the shared vertical border"
           (and a b
                (~ (closure.engine:box-x b)
                   (+ (closure.engine:box-x a) (closure.engine:box-width a)))))
    (check "adjacent cells meet at the shared horizontal border"
           (and a c
                (~ (closure.engine:box-y c)
                   (+ (closure.engine:box-y a) (closure.engine:box-height a)))))))

(defun test-border-spacing ()
  (let* ((html "<table style='border-collapse:separate;border-spacing:12px 8px'>
                  <tr>
                    <td id='a' style='border:1px solid #000;width:20px;height:10px'></td>
                    <td id='b' style='border:1px solid #000;width:20px;height:10px'></td>
                  </tr>
                  <tr>
                    <td id='c' style='border:1px solid #000;width:20px;height:10px'></td>
                    <td id='d' style='border:1px solid #000;width:20px;height:10px'></td>
                  </tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c")))
    (format t "~&  spacing: a ~A,~A b ~A c ~A~%"
            (and a (closure.engine:box-x a)) (and a (closure.engine:box-y a))
            (and b (closure.engine:box-x b))
            (and c (closure.engine:box-y c)))
    (check "spaced cells" (and a b c))
    (check "horizontal border-spacing separates the cells"
           (and a b
                (~ (- (closure.engine:box-x b)
                      (+ (closure.engine:box-x a) (closure.engine:box-width a)))
                   12d0)))
    (check "vertical border-spacing separates the rows"
           (and a c
                (~ (- (closure.engine:box-y c)
                      (+ (closure.engine:box-y a) (closure.engine:box-height a)))
                   8d0)))))

(defun test-colspan ()
  (let* ((html "<table id='t' style='width:90px;border-collapse:collapse'>
                  <tr>
                    <td id='span' colspan='2'></td>
                    <td id='after'></td>
                  </tr>
                  <tr>
                    <td id='a'></td>
                    <td id='b'></td>
                    <td id='c'></td>
                  </tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (span (closure.engine:find-box root "span"))
         (after (closure.engine:find-box root "after"))
         (a (closure.engine:find-box root "a"))
         (c (closure.engine:find-box root "c")))
    (format t "~&  colspan: span ~A,~A after ~A a ~A c ~A~%"
            (and span (closure.engine:box-width span))
            (and span (closure.engine:box-x span))
            (and after (closure.engine:box-x after))
            (and a (closure.engine:box-width a))
            (and c (closure.engine:box-x c)))
    (check "spanned cells" (and span after a c))
    (check "the span covers two columns"
           (and span a (~ (closure.engine:box-width span)
                          (* 2d0 (closure.engine:box-width a)))))
    (check "the cell beside the span starts after it"
           (and span after
                (~ (closure.engine:box-x after)
                   (+ (closure.engine:box-x span) (closure.engine:box-width span)))))
    (check "the third column lines up under that cell"
           (and after c (~ (closure.engine:box-x c) (closure.engine:box-x after))))))

(defun test-rowspan ()
  (let* ((html "<table id='t' style='width:60px;border-collapse:collapse'>
                  <tr>
                    <td id='span' rowspan='2'></td>
                    <td id='b'></td>
                  </tr>
                  <tr>
                    <td id='c'></td>
                  </tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (span (closure.engine:find-box root "span"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c")))
    (format t "~&  rowspan: span ~A,~A ~Ax~A b ~A c ~A,~A~%"
            (and span (closure.engine:box-x span)) (and span (closure.engine:box-y span))
            (and span (closure.engine:box-width span)) (and span (closure.engine:box-height span))
            (and b (closure.engine:box-x b))
            (and c (closure.engine:box-x c)) (and c (closure.engine:box-y c)))
    (check "rowspan cells" (and span b c))
    (check "the next row starts beside the span"
           (and b c (~ (closure.engine:box-x c) (closure.engine:box-x b))
                (> (closure.engine:box-y c) (closure.engine:box-y span))))
    (check "the span covers both rows"
           (and span c
                (~ (+ (closure.engine:box-y span) (closure.engine:box-height span))
                   (+ (closure.engine:box-y c) (closure.engine:box-height c)))))))

(defun test-table-valign ()
  (labels ((text-box (root word)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") word))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((html "<table style='border-collapse:collapse'>
                    <tr>
                      <td id='tall' style='height:40px'>A</td>
                      <td id='low' style='vertical-align:bottom'>B</td>
                    </tr>
                  </table>")
           (root (closure.engine:layout-html html :width 200 :height 80
                                            :stylesheet "body{margin:0}"))
           (tall (closure.engine:find-box root "tall"))
           (low (closure.engine:find-box root "low"))
           (a (text-box root "A"))
           (b (text-box root "B")))
      (format t "~&  valign: A ~A tall ~A B ~A low ~A~%"
              (and a (closure.engine:box-y a))
              (and tall (list (closure.engine:box-y tall) (closure.engine:box-height tall)))
              (and b (closure.engine:box-y b))
              (and low (list (closure.engine:box-y low) (closure.engine:box-height low))))
      (check "valign cells" (and tall low a b))
      (check "both cells share the row height"
             (and tall low (~ (closure.engine:box-height low) (closure.engine:box-height tall))
                  (> (closure.engine:box-height tall) 30d0)))
      (check "a default cell centers its text"
             (and tall a
                  (let ((cell-mid (+ (closure.engine:box-y tall)
                                     (/ (closure.engine:box-height tall) 2d0)))
                        (text-mid (+ (closure.engine:box-y a)
                                     (/ (closure.engine:box-height a) 2d0))))
                    (~ text-mid cell-mid 4d0))))
      (check "bottom alignment sits the text on the bottom"
             (and low b
                  (~ (+ (closure.engine:box-y b) (closure.engine:box-height b))
                     (+ (closure.engine:box-y low) (closure.engine:box-height low))
                     6d0))))))

(defun test-table-valign-middle ()
  (labels ((text-box (root word)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") word))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((html "<table style='border-collapse:collapse'>
                    <tr>
                      <td id='tall' style='height:40px'>A</td>
                      <td id='mid' style='vertical-align:middle'>B</td>
                    </tr>
                  </table>")
           (root (closure.engine:layout-html html :width 200 :height 80
                                            :stylesheet "body{margin:0}"))
           (tall (closure.engine:find-box root "tall"))
           (mid (closure.engine:find-box root "mid"))
           (a (text-box root "A"))
           (b (text-box root "B")))
      (format t "~&  valign middle: A ~A B ~A mid ~A~%"
              (and a (closure.engine:box-y a))
              (and b (closure.engine:box-y b))
              (and mid (list (closure.engine:box-y mid) (closure.engine:box-height mid))))
      (check "middle valign cells" (and tall mid a b))
      (check "a default cell centers its text"
             (and tall a
                  (let ((cell-mid (+ (closure.engine:box-y tall)
                                     (/ (closure.engine:box-height tall) 2d0)))
                        (text-mid (+ (closure.engine:box-y a)
                                     (/ (closure.engine:box-height a) 2d0))))
                    (~ text-mid cell-mid 4d0))))
      (check "middle alignment centers the text"
             (and mid b
                  (let ((cell-mid (+ (closure.engine:box-y mid)
                                     (/ (closure.engine:box-height mid) 2d0)))
                        (text-mid (+ (closure.engine:box-y b)
                                     (/ (closure.engine:box-height b) 2d0))))
                    (~ text-mid cell-mid 4d0)))))))

(defun test-table-auto-width ()
  (let* ((html "<table id='t' style='border-collapse:collapse'>
                  <caption id='cap'>Top caption</caption>
                  <tr>
                    <td id='a' style='border:1px solid #000;padding:4px'>One</td>
                    <td id='b' style='border:1px solid #000;padding:4px'>Two</td>
                  </tr>
                </table>
                <table id='word'>
                  <caption id='long'>Supercalifragilistic</caption>
                  <tr><td id='tiny'>I</td></tr>
                </table>
                <table id='bot' style='border-collapse:collapse'>
                  <caption id='bc' style='caption-side:bottom'>Bottom caption</caption>
                  <tr><td style='border:1px solid #000;padding:4px'>Cell</td></tr>
                </table>
                <table id='wide' style='width:180px'>
                  <tr><td id='c'>One</td><td id='d'>Two</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 400 :height 240
                                          :stylesheet "body{margin:0}"))
         (table (closure.engine:find-box root "t"))
         (cap (closure.engine:find-box root "cap"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (word (closure.engine:find-box root "word"))
         (long (closure.engine:find-box root "long"))
         (tiny (closure.engine:find-box root "tiny"))
         (bc (closure.engine:find-box root "bc"))
         (wide (closure.engine:find-box root "wide")))
    (format t "~&  auto table: table ~A cap ~Ax~A a ~A b ~A word ~A tiny ~A wide ~A~%"
            (and table (closure.engine:box-width table))
            (and cap (closure.engine:box-width cap))
            (and cap (closure.engine:box-height cap))
            (and a (closure.engine:box-width a))
            (and b (closure.engine:box-x b))
            (and word (closure.engine:box-width word))
            (and tiny (closure.engine:box-width tiny))
            (and wide (closure.engine:box-width wide)))
    (check "auto-width table" (and table cap a b word long tiny wide))
    (check "an auto table stays as wide as its cells"
           (and table (~ (closure.engine:box-width table) 73.875d0 0.001d0)))
    (check "the cells sit side by side inside that table"
           (and a b table
                (> (closure.engine:box-x b) (closure.engine:box-x a))
                (<= (+ (closure.engine:box-x b) (closure.engine:box-width b))
                    (+ (closure.engine:box-x table) (closure.engine:box-width table) 1d0))))
    (check "the caption is only as wide as the table"
           (and cap table (~ (closure.engine:box-width cap)
                             (closure.engine:box-width table) 4d0)))
    (check "a long caption word widens the table"
           (and word tiny long
                (> (closure.engine:box-width word) 80d0)
                (~ (closure.engine:box-width tiny) (closure.engine:box-width word) 4d0)
                (~ (closure.engine:box-width long) (closure.engine:box-width word) 4d0)))
    (check "a wrapped caption does not give a trailing space its own line"
           (and bc (> (closure.engine:box-height bc) 30d0)
                (< (closure.engine:box-height bc) 50d0)))
    (check "a specified table width still fills that width"
           (and wide (~ (closure.engine:box-width wide) 180d0)))))

(defun test-caption ()
  (let* ((html "<table id='t'>
                  <caption id='cap'>Title</caption>
                  <tr><td id='cell'>Cell</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (table (closure.engine:find-box root "t"))
         (cap (closure.engine:find-box root "cap"))
         (cell (closure.engine:find-box root "cell")))
    (format t "~&  caption: cap ~A,~A cell ~A table ~A~%"
            (and cap (closure.engine:box-y cap))
            (and cap (closure.engine:box-height cap))
            (and cell (closure.engine:box-y cell))
            (and table (closure.engine:box-y table)))
    (check "caption and table" (and table cap cell))
    (check "the caption sits at the top of the table"
           (and table cap (~ (closure.engine:box-y cap) (closure.engine:box-y table))))
    (check "the table starts below the caption"
           (and cap cell
                (>= (closure.engine:box-y cell)
                    (- (+ (closure.engine:box-y cap) (closure.engine:box-height cap)) 0.5d0))))))

(defun test-caption-bottom ()
  (let* ((html "<table id='t'>
                  <caption id='cap' style='caption-side:bottom'>Title</caption>
                  <tr><td id='cell'>Cell</td></tr>
                </table>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (table (closure.engine:find-box root "t"))
         (cap (closure.engine:find-box root "cap"))
         (cell (closure.engine:find-box root "cell")))
    (format t "~&  caption bottom: cell ~A cap ~A table ~A~%"
            (and cell (closure.engine:box-y cell))
            (and cap (closure.engine:box-y cap))
            (and table (closure.engine:box-y table)))
    (check "bottom caption and table" (and table cap cell))
    (check "the first row starts after the default border spacing"
           (and table cell (~ (- (closure.engine:box-y cell) (closure.engine:box-y table)) 2d0)))
    (check "the caption sits below the row"
           (and cap cell
                (>= (closure.engine:box-y cap)
                    (- (+ (closure.engine:box-y cell) (closure.engine:box-height cell)) 0.5d0))))))

(defun test-empty-cells ()
  (let* ((html "<table style='border-spacing:8px;empty-cells:hide'>
                  <tr>
                    <td id='empty' style='background:#cc0000;border:4px solid #000;width:20px;height:16px'></td>
                    <td id='full' style='background:#cc0000;border:4px solid #000;width:20px;height:16px'>X</td>
                  </tr>
                </table>")
         (out "/tmp/closure-empty-cells.png")
         (root (closure.engine:render-html html :width 160 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (empty (closure.engine:find-box root "empty"))
         (full (closure.engine:find-box root "full")))
    (format t "~&  empty-cells: empty ~A,~A ~Ax~A full ~A~%"
            (and empty (closure.engine:box-x empty))
            (and empty (closure.engine:box-y empty))
            (and empty (closure.engine:box-width empty))
            (and empty (closure.engine:box-height empty))
            (and full (closure.engine:box-x full)))
    (check "empty and filled cells" (and empty full))
    (check "the empty cell keeps its place"
           (and empty full (> (closure.engine:box-x full) (closure.engine:box-x empty))
                (> (closure.engine:box-width empty) 20d0)))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x empty) 6))
                 (round (+ (closure.engine:box-y empty) 8)))
      (format t "~&  empty cell pixel: ~D ~D ~D~%" r g b)
      (check "the empty cell paints no border or background"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b)
        (png-rgb out
                 (round (+ (closure.engine:box-x full) 4))
                 (round (+ (closure.engine:box-y full) 8)))
      (format t "~&  filled cell pixel: ~D ~D ~D~%" r g b)
      (check "the filled cell still paints its background"
             (and (> r 180) (< g 40) (< b 40))))))

(defun test-list-style-inside ()
  (labels ((word (root text)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") text))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               found)))
    (let* ((html "<!DOCTYPE html><ul>
                    <li id='out'>Outside</li>
                    <li id='in' style='list-style-position:inside'>Inside</li>
                  </ul>")
           (outpng "/tmp/closure-list-inside.png")
           (root (closure.engine:render-html html :width 240 :height 80 :output outpng
                                            :stylesheet "body{margin:0}"))
           (outside (closure.engine:find-box root "out"))
           (inside (closure.engine:find-box root "in"))
           (out-word (word root "Outside"))
           (in-word (word root "Inside")))
      (format t "~&  list inside: out-text ~A in-text ~A item ~A~%"
              (and out-word (closure.engine:box-x out-word))
              (and in-word (closure.engine:box-x in-word))
              (and inside (closure.engine:box-x inside)))
      (check "inside and outside items" (and outside inside out-word in-word))
      (check "the inside marker pushes the text in"
             (and out-word in-word
                  (> (closure.engine:box-x in-word)
                     (+ (closure.engine:box-x out-word) 8d0))))
      (multiple-value-bind (r g b)
          (png-rgb outpng
                   (round (- (closure.engine:box-x outside) 14))
                   (round (+ (closure.engine:box-y outside) 10)))
        (format t "~&  outside marker pixel: ~D ~D ~D~%" r g b)
        (check "the outside marker hangs left of the item"
               (and (< r 200) (< g 200) (< b 200))))
      (multiple-value-bind (r g b)
          (png-rgb outpng
                   (round (- (closure.engine:box-x inside) 8))
                   (round (+ (closure.engine:box-y inside) 8)))
        (format t "~&  left of inside item: ~D ~D ~D~%" r g b)
        (check "the inside marker does not hang outside"
               (and (> r 240) (> g 240) (> b 240)))))))

(defun test-list-style-square ()
  (let* ((html "<!DOCTYPE html><ul>
                  <li id='disc'>Disc</li>
                  <li id='sq' style='list-style-type:square'>Square</li>
                </ul>")
         (out "/tmp/closure-list-square.png")
         (root (closure.engine:render-html html :width 200 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (disc (closure.engine:find-box root "disc"))
         (square (closure.engine:find-box root "sq")))
    (labels ((corner (item)
               (png-rgb out
                        (round (- (closure.engine:box-x item) 16))
                        (round (+ (closure.engine:box-y item) 7)))))
      (check "disc and square items" (and disc square))
      (multiple-value-bind (r g b) (corner disc)
        (format t "~&  disc corner: ~D ~D ~D~%" r g b)
        (check "a disc leaves its corner empty" (and (> r 200) (> g 200) (> b 200))))
      (multiple-value-bind (r g b) (corner square)
        (format t "~&  square corner: ~D ~D ~D~%" r g b)
        (check "a square fills its corner" (and (< r 160) (< g 160) (< b 160)))))))

(defun test-list-style-circle ()
  (let* ((html "<!DOCTYPE html><ul>
                  <li id='disc'>Disc</li>
                  <li id='ring' style='list-style-type:circle'>Circle</li>
                </ul>")
         (out "/tmp/closure-list-circle.png")
         (root (closure.engine:render-html html :width 200 :height 80 :output out
                                          :stylesheet "body{margin:0}"))
         (disc (closure.engine:find-box root "disc"))
         (ring (closure.engine:find-box root "ring")))
    (labels ((at (item dx dy)
               (png-rgb out
                        (round (+ (closure.engine:box-x item) dx))
                        (round (+ (closure.engine:box-y item) dy)))))
      (check "disc and circle items" (and disc ring))
      (multiple-value-bind (r g b) (at disc -14 10)
        (format t "~&  disc center: ~D ~D ~D~%" r g b)
        (check "a disc is filled" (and (< r 40) (< g 40) (< b 40))))
      (multiple-value-bind (r g b) (at ring -14 10)
        (format t "~&  circle center: ~D ~D ~D~%" r g b)
        (check "a circle leaves its center empty" (and (> r 240) (> g 240) (> b 240))))
      (multiple-value-bind (r g b) (at ring -14 7)
        (format t "~&  circle edge: ~D ~D ~D~%" r g b)
        (check "a circle draws a ring" (and (< r 220) (< g 220) (< b 220)))))))

(defun test-list-style-image ()
  (let ((png "/tmp/closure-list-marker.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<!DOCTYPE html><ul>
                  <li id='disc'>Disc</li>
                  <li id='pic' style='list-style-image:url(\"~A\")'>Picture</li>
                </ul>" png))
           (out "/tmp/closure-list-image.png")
           (root (closure.engine:render-html html :width 200 :height 80 :output out
                                            :stylesheet "body{margin:0}"))
           (disc (closure.engine:find-box root "disc"))
           (pic (closure.engine:find-box root "pic")))
      (labels ((at (item dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x item) dx))
                          (round (+ (closure.engine:box-y item) dy)))))
        (check "image marker boxes" (and disc pic))
        (multiple-value-bind (r g b) (at pic -14 10)
          (format t "~&  image center: ~D ~D ~D~%" r g b)
          (check "the image replaces the disc" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at pic -16 10)
          (format t "~&  image beside the disc: ~D ~D ~D~%" r g b)
          (check "the image is wider than a disc" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at disc -16 10)
          (format t "~&  disc beside its center: ~D ~D ~D~%" r g b)
          (check "a disc does not use the image" (not (and (< r 80) (< g 80) (> b 180)))))))))

(defun test-list-style-image-none ()
  (let ((png "/tmp/closure-list-marker.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<!DOCTYPE html><ul style='list-style-image:url(\"~A\")'>
                  <li id='pic'>Picture</li>
                  <li id='off' style='list-style-image:none'>Off</li>
                </ul>" png))
           (out "/tmp/closure-list-image-none.png")
           (root (closure.engine:render-html html :width 200 :height 80 :output out
                                            :stylesheet "body{margin:0}"))
           (pic (closure.engine:find-box root "pic"))
           (off (closure.engine:find-box root "off")))
      (labels ((at (item dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x item) dx))
                          (round (+ (closure.engine:box-y item) dy)))))
        (check "none marker boxes" (and pic off))
        (multiple-value-bind (r g b) (at pic -14 10)
          (format t "~&  inherited image: ~D ~D ~D~%" r g b)
          (check "the inherited image still paints" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at off -14 10)
          (format t "~&  none center: ~D ~D ~D~%" r g b)
          (check "none keeps a disc" (and (< r 40) (< g 40) (< b 40))))))))

(defun test-background-clip-last-layer ()
  (let* ((html "<div id='multi' style='width:40px;height:20px;border:10px solid transparent;background:green;background-image:none,none;background-clip:border-box,content-box,border-box'></div>
                <div id='single' style='width:40px;height:20px;border:10px solid transparent;background:green;background-clip:content-box'></div>")
         (path "/tmp/closure-engine-clip-layer.png")
         (root (closure.engine:render-html html :width 80 :height 100
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (multi (closure.engine:find-box root "multi"))
         (single (closure.engine:find-box root "single")))
    (check "layered clip boxes" (and multi single))
    (multiple-value-bind (r g b) (png-rgb path 2 2)
      (check "a multi-layer clip leaves the transparent border empty"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b) (png-rgb path 20 20)
      (check "the bottom image layer clips the color to the content box"
             (and (< r 40) (> g 100) (< g 160) (< b 40))))))

(defun test-background-clip-content ()
  (let* ((html "<div id='pad' style='width:20px;height:20px;padding:8px;background:#cc0000'></div>
                <div id='clip' style='width:20px;height:20px;padding:8px;background:#cc0000;background-clip:content-box'></div>")
         (out "/tmp/closure-engine-bg-clip.png")
         (root (closure.engine:render-html html :width 80 :height 100 :output out
                                          :stylesheet "body{margin:0}"))
         (pad (closure.engine:find-box root "pad"))
         (clip (closure.engine:find-box root "clip")))
    (labels ((at (box dx dy)
               (png-rgb out
                        (round (+ (closure.engine:box-x box) dx))
                        (round (+ (closure.engine:box-y box) dy)))))
      (check "clip boxes" (and pad clip))
      (multiple-value-bind (r g b) (at pad 1 1)
        (format t "~&  padding edge: ~D ~D ~D~%" r g b)
        (check "the default background fills the padding" (and (> r 180) (< g 40) (< b 40))))
      (multiple-value-bind (r g b) (at clip 1 1)
        (format t "~&  clipped padding: ~D ~D ~D~%" r g b)
        (check "content-box leaves the padding empty" (and (> r 240) (> g 240) (> b 240))))
      (multiple-value-bind (r g b) (at clip 10 10)
        (format t "~&  clipped content: ~D ~D ~D~%" r g b)
        (check "content-box still paints the content box" (and (> r 180) (< g 40) (< b 40)))))))

(defun test-background-clip-padding ()
  (let* ((html "<div id='edge' style='width:40px;height:16px;padding:8px;border:6px dashed #000;background:#cc0000'></div>
                <div id='clip' style='width:40px;height:16px;padding:8px;border:6px dashed #000;background:#cc0000;background-clip:padding-box'></div>")
         (out "/tmp/closure-engine-bg-clip-pad.png")
         (root (closure.engine:render-html html :width 120 :height 140 :output out
                                          :stylesheet "body{margin:0}"))
         (edge (closure.engine:find-box root "edge"))
         (clip (closure.engine:find-box root "clip")))
    (labels ((at (box dx dy)
               (png-rgb out
                        (round (+ (closure.engine:box-x box) dx))
                        (round (+ (closure.engine:box-y box) dy)))))
      (check "padding-box clip boxes" (and edge clip))
      (multiple-value-bind (r g b) (at edge 1 1)
        (format t "~&  default border corner: ~D ~D ~D~%" r g b)
        (check "the default background shows in the border area" (and (> r 180) (< g 40) (< b 40))))
      (multiple-value-bind (r g b) (at clip 1 1)
        (format t "~&  padding-box border corner: ~D ~D ~D~%" r g b)
        (check "padding-box leaves the border area empty" (and (> r 240) (> g 240) (> b 240))))
      (multiple-value-bind (r g b) (at clip 10 10)
        (format t "~&  padding-box padding: ~D ~D ~D~%" r g b)
        (check "padding-box still paints the padding" (and (> r 180) (< g 40) (< b 40)))))))

(defun test-background-image-clip-content ()
  (let ((png "/tmp/closure-bg-clip-image.png"))
    (write-solid-png png 40 40 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='full' style='width:20px;height:20px;padding:8px;background-image:url(\"~A\");background-repeat:no-repeat'></div>
                <div id='clip' style='width:20px;height:20px;padding:8px;background-image:url(\"~A\");background-repeat:no-repeat;background-clip:content-box'></div>"
                         png png))
           (out "/tmp/closure-engine-bg-image-clip.png")
           (root (closure.engine:render-html html :width 80 :height 100 :output out
                                            :stylesheet "body{margin:0}"))
           (full (closure.engine:find-box root "full"))
           (clip (closure.engine:find-box root "clip")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "image clip boxes" (and full clip))
        (multiple-value-bind (r g b) (at full 1 1)
          (format t "~&  image padding: ~D ~D ~D~%" r g b)
          (check "the default image paints in the padding" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at clip 1 1)
          (format t "~&  clipped image padding: ~D ~D ~D~%" r g b)
          (check "content-box keeps the image out of the padding" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at clip 10 10)
          (format t "~&  clipped image content: ~D ~D ~D~%" r g b)
          (check "content-box still paints the image in the content box" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-background-origin-content ()
  (let ((png "/tmp/closure-bg-origin.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='pad' style='width:20px;height:20px;padding:8px;background-image:url(\"~A\");background-repeat:no-repeat'></div>
                <div id='content' style='width:20px;height:20px;padding:8px;background-image:url(\"~A\");background-repeat:no-repeat;background-origin:content-box'></div>"
                         png png))
           (out "/tmp/closure-engine-bg-origin.png")
           (root (closure.engine:render-html html :width 80 :height 100 :output out
                                            :stylesheet "body{margin:0}"))
           (pad (closure.engine:find-box root "pad"))
           (content (closure.engine:find-box root "content")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "origin boxes" (and pad content))
        (multiple-value-bind (r g b) (at pad 1 1)
          (format t "~&  default origin: ~D ~D ~D~%" r g b)
          (check "the default image starts in the padding" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at content 1 1)
          (format t "~&  content origin padding: ~D ~D ~D~%" r g b)
          (check "content-box origin leaves the padding empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at content 9 9)
          (format t "~&  content origin image: ~D ~D ~D~%" r g b)
          (check "content-box origin starts the image at the content edge" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-background-origin-border ()
  (let ((png "/tmp/closure-bg-origin-border.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='pad' style='width:20px;height:20px;border:8px solid rgba(0,0,0,0);background-image:url(\"~A\");background-repeat:no-repeat'></div>
                <div id='edge' style='width:20px;height:20px;border:8px solid rgba(0,0,0,0);background-image:url(\"~A\");background-repeat:no-repeat;background-origin:border-box'></div>"
                         png png))
           (out "/tmp/closure-engine-bg-origin-border.png")
           (root (closure.engine:render-html html :width 80 :height 120 :output out
                                            :stylesheet "body{margin:0}"))
           (pad (closure.engine:find-box root "pad"))
           (edge (closure.engine:find-box root "edge")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "border origin boxes" (and pad edge))
        (multiple-value-bind (r g b) (at pad 1 1)
          (format t "~&  default border corner: ~D ~D ~D~%" r g b)
          (check "the default image starts inside the border" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at edge 1 1)
          (format t "~&  border origin corner: ~D ~D ~D~%" r g b)
          (check "border-box origin starts the image at the outer edge" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at pad 9 9)
          (format t "~&  default inside the border: ~D ~D ~D~%" r g b)
          (check "the default image still paints inside the border" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-background-image-clip-padding ()
  (let ((png "/tmp/closure-bg-clip-pad-image.png"))
    (write-solid-png png 20 20 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='full' style='width:20px;height:20px;border:8px solid rgba(0,0,0,0);background-image:url(\"~A\");background-repeat:no-repeat;background-origin:border-box'></div>
                <div id='clip' style='width:20px;height:20px;border:8px solid rgba(0,0,0,0);background-image:url(\"~A\");background-repeat:no-repeat;background-origin:border-box;background-clip:padding-box'></div>"
                         png png))
           (out "/tmp/closure-engine-bg-image-clip-pad.png")
           (root (closure.engine:render-html html :width 80 :height 120 :output out
                                            :stylesheet "body{margin:0}"))
           (full (closure.engine:find-box root "full"))
           (clip (closure.engine:find-box root "clip")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "padding image clip boxes" (and full clip))
        (multiple-value-bind (r g b) (at full 1 1)
          (format t "~&  image under the border: ~D ~D ~D~%" r g b)
          (check "the default image paints under the border" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at clip 1 1)
          (format t "~&  clipped border: ~D ~D ~D~%" r g b)
          (check "padding-box keeps the image out of the border" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at clip 10 10)
          (format t "~&  clipped inside: ~D ~D ~D~%" r g b)
          (check "padding-box still paints the image inside the border" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-background-repeat-space ()
  (let ((png "/tmp/closure-bg-space.png"))
    (write-solid-png png 6 6 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='tile' style='width:20px;height:8px;background-image:url(\"~A\")'></div>
                <div id='gap' style='width:20px;height:8px;background-image:url(\"~A\");background-repeat:space'></div>"
                         png png))
           (out "/tmp/closure-engine-bg-space.png")
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (tile (closure.engine:find-box root "tile"))
           (gap (closure.engine:find-box root "gap")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "space boxes" (and tile gap))
        (multiple-value-bind (r g b) (at tile 6 1)
          (format t "~&  flush tile: ~D ~D ~D~%" r g b)
          (check "the default tiles the image flush" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at gap 6 1)
          (format t "~&  space gap: ~D ~D ~D~%" r g b)
          (check "space leaves a gap between images" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at gap 8 1)
          (format t "~&  space next image: ~D ~D ~D~%" r g b)
          (check "space still paints the next image" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-background-repeat-round ()
  (let ((png "/tmp/closure-bg-round.png"))
    (write-split-png png 8 8 0.8d0 0d0 0d0 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<div id='tile' style='width:12px;height:8px;background-image:url(\"~A\");background-repeat:repeat'></div>
                <div id='round' style='width:12px;height:8px;background-image:url(\"~A\");background-repeat:round'></div>"
                         png png))
           (out "/tmp/closure-engine-bg-round.png")
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (tile (closure.engine:find-box root "tile"))
           (round (closure.engine:find-box root "round")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "round boxes" (and tile round))
        (multiple-value-bind (r g b) (at tile 3 1)
          (format t "~&  unscaled: ~D ~D ~D~%" r g b)
          (check "an unscaled tile keeps the first color there" (and (> r 180) (< g 80) (< b 80))))
        (multiple-value-bind (r g b) (at round 3 1)
          (format t "~&  rounded: ~D ~D ~D~%" r g b)
          (check "round scales the tile so the second color arrives sooner" (and (< r 80) (> b 180))))
        (multiple-value-bind (r g b) (at round 1 1)
          (format t "~&  rounded start: ~D ~D ~D~%" r g b)
          (check "round still starts with the first color" (and (> r 180) (< g 80) (< b 80))))))))

(defun test-object-position-right ()
  (let ((png "/tmp/closure-object-pos.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<img id='mid' src='~A' width='20' height='8' style='display:block;object-fit:none'>
                <img id='right' src='~A' width='20' height='8' style='display:block;object-fit:none;object-position:right'>"
                         png png))
           (out "/tmp/closure-engine-object-pos.png")
           (root (closure.engine:render-html html :width 40 :height 30 :output out
                                            :stylesheet "body{margin:0}"))
           (mid (closure.engine:find-box root "mid"))
           (right (closure.engine:find-box root "right")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "object position boxes" (and mid right))
        (multiple-value-bind (r g b) (at mid 9 3)
          (format t "~&  centered: ~D ~D ~D~%" r g b)
          (check "the default image sits in the middle" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at right 9 3)
          (format t "~&  right middle: ~D ~D ~D~%" r g b)
          (check "right leaves the middle empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at right 17 3)
          (format t "~&  right edge: ~D ~D ~D~%" r g b)
          (check "right places the image against the right side" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-object-position-bottom ()
  (let ((png "/tmp/closure-object-pos-bottom.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<img id='mid' src='~A' width='8' height='20' style='display:block;object-fit:none'>
                <img id='low' src='~A' width='8' height='20' style='display:block;object-fit:none;object-position:bottom'>"
                         png png))
           (out "/tmp/closure-engine-object-pos-bottom.png")
           (root (closure.engine:render-html html :width 20 :height 50 :output out
                                            :stylesheet "body{margin:0}"))
           (mid (closure.engine:find-box root "mid"))
           (low (closure.engine:find-box root "low")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "bottom position boxes" (and mid low))
        (multiple-value-bind (r g b) (at mid 3 9)
          (format t "~&  centered: ~D ~D ~D~%" r g b)
          (check "the default image sits in the middle" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at low 3 9)
          (format t "~&  bottom middle: ~D ~D ~D~%" r g b)
          (check "bottom leaves the middle empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at low 3 17)
          (format t "~&  bottom edge: ~D ~D ~D~%" r g b)
          (check "bottom places the image against the bottom" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-object-position-left-bottom ()
  (let ((png "/tmp/closure-object-pos-corner.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<img id='mid' src='~A' width='20' height='20' style='display:block;object-fit:none'>
                <img id='corner' src='~A' width='20' height='20' style='display:block;object-fit:none;object-position:left bottom'>"
                         png png))
           (out "/tmp/closure-engine-object-pos-corner.png")
           (root (closure.engine:render-html html :width 40 :height 50 :output out
                                            :stylesheet "body{margin:0}"))
           (mid (closure.engine:find-box root "mid"))
           (corner (closure.engine:find-box root "corner")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "corner position boxes" (and mid corner))
        (multiple-value-bind (r g b) (at mid 9 9)
          (format t "~&  centered: ~D ~D ~D~%" r g b)
          (check "the default image sits in the middle" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at corner 9 9)
          (format t "~&  corner middle: ~D ~D ~D~%" r g b)
          (check "left bottom leaves the middle empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at corner 1 17)
          (format t "~&  corner: ~D ~D ~D~%" r g b)
          (check "left bottom places the image in the bottom-left corner" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-object-position-percent ()
  (let ((png "/tmp/closure-object-pos-percent.png"))
    (write-solid-png png 4 4 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<img id='mid' src='~A' width='20' height='20' style='display:block;object-fit:none'>
                <img id='corner' src='~A' width='20' height='20' style='display:block;object-fit:none;object-position:100% 0'>"
                         png png))
           (out "/tmp/closure-engine-object-pos-percent.png")
           (root (closure.engine:render-html html :width 40 :height 50 :output out
                                            :stylesheet "body{margin:0}"))
           (mid (closure.engine:find-box root "mid"))
           (corner (closure.engine:find-box root "corner")))
      (labels ((at (box dx dy)
                 (png-rgb out
                          (round (+ (closure.engine:box-x box) dx))
                          (round (+ (closure.engine:box-y box) dy)))))
        (check "percent position boxes" (and mid corner))
        (multiple-value-bind (r g b) (at mid 9 9)
          (format t "~&  centered: ~D ~D ~D~%" r g b)
          (check "the default image sits in the middle" (and (< r 80) (< g 80) (> b 180))))
        (multiple-value-bind (r g b) (at corner 9 9)
          (format t "~&  percent middle: ~D ~D ~D~%" r g b)
          (check "100% 0 leaves the middle empty" (and (> r 240) (> g 240) (> b 240))))
        (multiple-value-bind (r g b) (at corner 17 1)
          (format t "~&  percent corner: ~D ~D ~D~%" r g b)
          (check "100% 0 places the image in the top-right corner" (and (< r 80) (< g 80) (> b 180))))))))

(defun test-aspect-ratio ()
  (let* ((html "<div id='plain' style='width:40px'></div>
                <div id='box' style='width:40px;aspect-ratio:2 / 1'></div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (plain (closure.engine:find-box root "plain"))
         (box (closure.engine:find-box root "box")))
    (check "aspect-ratio boxes" (and plain box))
    (format t "~&  plain ~S ratio ~Sx~S~%"
            (and plain (closure.engine:box-height plain))
            (and box (closure.engine:box-width box))
            (and box (closure.engine:box-height box)))
    (check "an empty box stays flat" (and plain (~ (closure.engine:box-height plain) 0d0)))
    (check "the ratio box keeps its width" (and box (~ (closure.engine:box-width box) 40d0)))
    (check "2 / 1 makes the box half as tall as it is wide"
           (and box (~ (closure.engine:box-height box) 20d0)))))

(defun test-aspect-ratio-width ()
  (let* ((html "<div id='stretch' style='height:20px'></div>
                <div id='box' style='height:20px;width:auto;aspect-ratio:2 / 1'></div>")
         (root (closure.engine:layout-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"))
         (stretch (closure.engine:find-box root "stretch"))
         (box (closure.engine:find-box root "box")))
    (check "aspect width boxes" (and stretch box))
    (format t "~&  stretch ~S ratio ~Sx~S~%"
            (and stretch (closure.engine:box-width stretch))
            (and box (closure.engine:box-width box))
            (and box (closure.engine:box-height box)))
    (check "a height alone still stretches" (and stretch (~ (closure.engine:box-width stretch) 200d0)))
    (check "the ratio keeps the height" (and box (~ (closure.engine:box-height box) 20d0)))
    (check "2 / 1 makes the auto width twice the height"
           (and box (~ (closure.engine:box-width box) 40d0)))))

(defun test-aspect-ratio-content ()
  (let* ((html "<div id='flat' style='width:40px;aspect-ratio:2 / 1'></div>
                <div id='box' style='width:40px;aspect-ratio:2 / 1'><div style='height:40px;margin:0'></div></div>")
         (root (closure.engine:layout-html html :width 200 :height 120
                                          :stylesheet "body{margin:0}"))
         (flat (closure.engine:find-box root "flat"))
         (box (closure.engine:find-box root "box")))
    (check "aspect content boxes" (and flat box))
    (format t "~&  flat ~S grown ~Sx~S~%"
            (and flat (closure.engine:box-height flat))
            (and box (closure.engine:box-width box))
            (and box (closure.engine:box-height box)))
    (check "an empty ratio box stays at the ratio" (and flat (~ (closure.engine:box-height flat) 20d0)))
    (check "the grown box keeps its width" (and box (~ (closure.engine:box-width box) 40d0)))
    (check "taller content grows the box past the ratio"
           (and box (~ (closure.engine:box-height box) 40d0)))))

(defun test-aspect-ratio-image ()
  (let* ((png "/tmp/closure-aspect-square.png"))
    (write-solid-png png 20 20 0.1d0 0.2d0 0.9d0)
    (let* ((html (format nil "<img id='plain' src='~A' style='width:40px'>
                          <img id='box' src='~A' style='width:40px;aspect-ratio:2 / 1'>"
                         png png))
           (root (closure.engine:layout-html html :width 200 :height 80
                                            :stylesheet "body{margin:0}"))
           (plain (closure.engine:find-box root "plain"))
           (box (closure.engine:find-box root "box")))
      (check "aspect image boxes" (and plain box))
      (format t "~&  square ~Sx~S ratio ~Sx~S~%"
              (and plain (closure.engine:box-width plain))
              (and plain (closure.engine:box-height plain))
              (and box (closure.engine:box-width box))
              (and box (closure.engine:box-height box)))
      (check "a square file stays square" (and plain (~ (closure.engine:box-height plain) 40d0)))
      (check "the ratio image keeps its width" (and box (~ (closure.engine:box-width box) 40d0)))
      (check "2 / 1 makes the square image 20px tall"
             (and box (~ (closure.engine:box-height box) 20d0))))))

(defun test-aspect-ratio-image-height ()
  (let* ((png "/tmp/closure-aspect-square.png"))
    (write-solid-png png 20 20 0.8d0 0.1d0 0.1d0)
    (let* ((html (format nil "<img id='plain' src='~A' style='height:20px'>
                          <img id='box' src='~A' style='height:20px;aspect-ratio:2 / 1'>"
                         png png))
           (root (closure.engine:layout-html html :width 200 :height 80
                                            :stylesheet "body{margin:0}"))
           (plain (closure.engine:find-box root "plain"))
           (box (closure.engine:find-box root "box")))
      (format t "~&  square-h ~Sx~S ratio ~Sx~S~%"
              (and plain (closure.engine:box-width plain))
              (and plain (closure.engine:box-height plain))
              (and box (closure.engine:box-width box))
              (and box (closure.engine:box-height box)))
      (check "height aspect boxes" (and plain box))
      (check "a square file with only a height stays square"
             (and plain (~ (closure.engine:box-width plain) 20d0)
                  (~ (closure.engine:box-height plain) 20d0)))
      (check "the ratio image keeps its height"
             (and box (~ (closure.engine:box-height box) 20d0)))
      (check "2 / 1 makes the square image 40px wide"
             (and box (~ (closure.engine:box-width box) 40d0))))))

(defun test-code-font ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>Use <code id='c'>code</code> now</p>"
                :width 300 :height 40
                :stylesheet "body{margin:0} p{margin:0}"))
         (code (closure.engine:find-box root "c")))
    (format t "~&  code ~A,~A ~Ax~A~%"
            (and code (closure.engine:box-x code))
            (and code (closure.engine:box-y code))
            (and code (closure.engine:box-width code))
            (and code (closure.engine:box-height code)))
    (check "code box" code)
    (check "code is 13px monospace"
           (and code
                (~ (closure.engine::computed-font-size (closure.engine::box-style code)) 13d0)
                (member "monospace"
                        (closure.engine::computed-font-family (closure.engine::box-style code))
                        :test #'string=)))
    (check "code is as wide as the word at 13px"
           (and code
                (~ (closure.engine:box-width code)
                   (closure.engine::text-advance "code" 13d0 "monospace" :normal :normal))))))

(defun test-tt ()
  (let* ((root (closure.engine:layout-html
                "<p><tt id='w'>WWWW</tt><tt id='i'>iiii</tt><span id='s'>WWWW</span><span id='n'>iiii</span></p>"
                :width 500 :height 40
                :stylesheet "body{margin:0} p{margin:0;font-size:16px}"))
         (wide (closure.engine:find-box root "w"))
         (narrow (closure.engine:find-box root "i"))
         (prop-w (closure.engine:find-box root "s"))
         (prop-n (closure.engine:find-box root "n")))
    (check "tt boxes" (and wide narrow prop-w prop-n))
    (check "tt is monospace"
           (and wide
                (member "monospace"
                        (closure.engine::computed-font-family (closure.engine::box-style wide))
                        :test #'string=)))
    (check "tt gives wide and narrow letters the same advance"
           (and wide narrow
                (~ (closure.engine:box-width wide) (closure.engine:box-width narrow) 3d0)))
    (check "proportional letters keep different advances"
           (and prop-w prop-n
                (> (closure.engine:box-width prop-w)
                   (+ (closure.engine:box-width prop-n) 4d0))))))

(defun test-nested-q ()
  (let* ((root (closure.engine:layout-html
                "<p><q>outer <q>inner</q> end</q></p>"
                :width 400 :height 40
                :stylesheet "body{margin:0} p{margin:0}"))
         (texts nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (closure.engine::box-text b)
                            (not (string= (closure.engine::box-text b) " ")))
                   (push (closure.engine::box-text b) texts))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (setf texts (nreverse texts))
    (format t "~&  nested q texts: ~S~%" texts)
    (check "nested q uses single quotes inside double quotes"
           (equal texts (list (string (code-char #x201C))
                              "outer"
                              (string (code-char #x2018))
                              "inner"
                              (string (code-char #x2019))
                              "end"
                              (string (code-char #x201D)))))))

(defun test-blockquote ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>Plain</p><blockquote id='q'>Quoted</blockquote>"
                :width 300 :height 80
                :stylesheet "body{margin:0} p{margin:0} blockquote{margin-top:0;margin-bottom:0}"))
         (plain (closure.engine:find-box root "p"))
         (quote (closure.engine:find-box root "q")))
    (check "blockquote box" (and plain quote))
    (check "blockquote is indented"
           (and plain quote (> (closure.engine:box-x quote)
                               (+ (closure.engine:box-x plain) 20d0))))
    (check "blockquote indent is 40px"
           (and quote (~ (closure.engine:box-x quote) 40d0)))))

(defun test-q ()
  (let* ((root (closure.engine:layout-html
                "<p>Say <q>hello</q> now</p>"
                :width 300 :height 40
                :stylesheet "body{margin:0} p{margin:0}"))
         (texts nil))
    (labels ((walk (b)
               (when b
                 (when (and (eq (closure.engine::box-kind b) :text)
                            (closure.engine::box-text b)
                            (not (string= (closure.engine::box-text b) " ")))
                   (push (closure.engine::box-text b) texts))
                 (dolist (c (closure.engine::box-children b)) (walk c)))))
      (walk root))
    (setf texts (nreverse texts))
    (format t "~&  q texts: ~S~%" texts)
    (check "q keeps the surrounding words"
           (and (member "Say" texts :test #'string=)
                (member "now" texts :test #'string=)))
    (check "q wraps the word in quotes"
           (loop for rest on texts
                 thereis (and (cdr rest) (cddr rest)
                              (string= (first rest) (string (code-char #x201C)))
                              (string= (second rest) "hello")
                              (string= (third rest) (string (code-char #x201D))))))
    (let ((open nil)
          (mark (string (code-char #x201C))))
      (labels ((find-open (b)
                 (when b
                   (when (and (eq (closure.engine::box-kind b) :text)
                              (string= (or (closure.engine::box-text b) "") mark))
                     (setf open b))
                   (dolist (c (closure.engine::box-children b)) (find-open c)))))
        (find-open root))
      (check "open quote is the wide curly mark"
             (and open (~ (closure.engine:box-width open) 7.1d0 0.15d0))))))

(defun test-figure ()
  (let* ((root (closure.engine:layout-html
                "<figure id='f'><figcaption id='c'>Figure</figcaption></figure>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (fig (closure.engine:find-box root "f"))
         (cap (closure.engine:find-box root "c")))
    (check "figure box" (and fig cap))
    (check "figure is indented 40px"
           (and fig (~ (closure.engine:box-x fig) 40d0)))
    (check "figure leaves 40px on the right"
           (and fig (~ (closure.engine:box-width fig) 320d0)))
    (check "figcaption fills the figure"
           (and fig cap (~ (closure.engine:box-x cap) (closure.engine:box-x fig))
                (~ (closure.engine:box-width cap) (closure.engine:box-width fig))))))

(defun test-dl ()
  (let* ((root (closure.engine:layout-html
                "<dl><dt id='t'>Term</dt><dd id='d'>Definition</dd></dl>"
                :width 400 :height 120
                :stylesheet "body{margin:0}"))
         (term (closure.engine:find-box root "t"))
         (def (closure.engine:find-box root "d")))
    (check "definition list boxes" (and term def))
    (check "definition is indented 40px"
           (and term def (~ (closure.engine:box-x def)
                            (+ (closure.engine:box-x term) 40d0))))
    (check "definition sits on the next line"
           (and term def (> (closure.engine:box-y def) (closure.engine:box-y term))))))

(defun test-hr ()
  (let* ((html "<hr id='r'>")
         (out "/tmp/closure-engine-hr.png")
         (root (closure.engine:render-html html :width 200 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "r")))
    (check "hr box" box)
    (check "hr spans the content width"
           (and box (~ (closure.engine:box-width box) 200d0)))
    (check "hr is the two borders of an inset rule"
           (and box (~ (closure.engine:box-height box) 2d0)))
    (labels ((rgb (x y)
               (and (<= 0 y 39) (multiple-value-list (png-rgb out x y))))
             (ink (pixel)
               (and pixel (< (first pixel) 250))))
      (let* ((y (floor (closure.engine:box-y box)))
             (top (rgb 100 y))
             (bot (rgb 100 (1+ y))))
        (format t "~&  hr y ~D top ~A bottom ~A~%" y top bot)
        (check "hr paints the left of the rule" (ink (rgb 4 y)))
        (check "hr paints the middle of the rule" (ink top))
        (check "hr paints the right of the rule" (ink (rgb 196 y)))
        (check "the inset top edge is darker than the bottom"
               (and top bot (< (first top) (first bot))))
        (check "the default rule matches Chromium gray"
               (and top bot
                    (< (abs (- (first top) 154)) 20)
                    (< (abs (- (first bot) 238)) 20)))
        (check "the rule does not paint past its borders"
               (and (not (ink (rgb 100 (1- y))))
                    (not (ink (rgb 100 (+ y 2))))))))))

(defun test-row-group-collapse ()
  (let* ((root (closure.engine:layout-html
                "<table id='g'><thead style='visibility:collapse'><tr style='visibility:visible'><td id='a'>A</td></tr></thead><tbody><tr><td id='b'>B</td></tr></tbody></table>
                 <table id='m'><tbody style='visibility:collapse'><tr><td id='c'>C</td></tr><tr><td id='d'>D</td></tr></tbody><tbody><tr><td id='e'>E</td></tr></tbody></table>
                 <table id='s'><tr><td id='p'>P</td></tr><tr style='visibility:collapse'><td id='q'>Q</td></tr></table>"
                :width 300 :height 160
                :stylesheet "body{margin:0} td{border:1px solid #000;padding:0;height:18px}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (p (closure.engine:find-box root "p"))
         (q (closure.engine:find-box root "q"))
         (group (closure.engine:find-box root "g"))
         (multi (closure.engine:find-box root "m"))
         (same (closure.engine:find-box root "s")))
    (check "row group collapse boxes" (and a b c d e p q group multi same))
    (check "a collapsed row group removes its rows"
           (and a b (< (closure.engine:box-height a) 1d0)
                (~ (- (closure.engine:box-y b) (closure.engine:box-y a)) 2d0 0.6d0)
                (~ (closure.engine:box-height group) 26d0 1d0)))
    (check "collapsed rows in one group share a position"
           (and c d e
                (< (closure.engine:box-height c) 1d0)
                (< (closure.engine:box-height d) 1d0)
                (~ (closure.engine:box-y d) (closure.engine:box-y c) 0.6d0)
                (~ (- (closure.engine:box-y e) (closure.engine:box-y c)) 2d0 0.6d0)
                (~ (closure.engine:box-height multi) 26d0 1d0)))
    (check "a collapsed row drops the gap before it"
           (and p q
                (< (closure.engine:box-height q) 1d0)
                (~ (- (closure.engine:box-y q) (closure.engine:box-y p))
                   (closure.engine:box-height p) 0.6d0)
                (~ (closure.engine:box-height same) 24d0 1d0)))))

(defun test-colgroup-collapse ()
  (let* ((root (closure.engine:layout-html
                "<table id='t'><colgroup span='2' style='visibility:collapse'></colgroup><col><tr><td id='a'>A</td><td id='b'>B</td><td id='c'>C</td></tr></table>"
                :width 300 :height 60
                :stylesheet "body{margin:0} table{border-spacing:2px} td{padding:0;border:1px solid #000}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (table (closure.engine:find-box root "t")))
    (check "colgroup collapse boxes" (and a b c table))
    (check "a collapsed colgroup removes each of its columns"
           (and a b
                (< (closure.engine:box-width a) 0.5d0)
                (< (closure.engine:box-width b) 0.5d0)
                (~ (closure.engine:box-x c) (closure.engine:box-x a) 0.5d0)))
    (check "the table keeps only the visible column"
           (and table (~ (closure.engine:box-width table) 16.7d0 0.6d0)))))

(defun test-col-collapse ()
  (let* ((root (closure.engine:layout-html
                "<table id='t'><col style='visibility:collapse'><col><tr><td id='a'>A</td><td id='b'>B</td><td id='c'>C</td></tr></table>
                 <table><col><col style='visibility:collapse'><col><tr><td id='d'>AA</td><td id='e'>BB</td><td id='f'>CC</td></tr></table>"
                :width 400 :height 80
                :stylesheet "body{margin:0} table{border-spacing:2px} td{padding:0;border:1px solid #000}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f"))
         (table (closure.engine:find-box root "t")))
    (check "collapsed column boxes" (and a b c d e f table))
    (check "a collapsed first column takes no width"
           (and a (< (closure.engine:box-width a) 0.5d0)
                (~ (closure.engine:box-x b) (closure.engine:box-x a) 0.5d0)
                (~ (closure.engine:box-width table) 31.3d0 0.6d0)))
    (check "a collapsed middle column keeps the following gap"
           (and e d f
                (< (closure.engine:box-width e) 0.5d0)
                (~ (closure.engine:box-x e)
                   (+ (closure.engine:box-x d) (closure.engine:box-width d))
                   0.6d0)
                (~ (- (closure.engine:box-x f) (closure.engine:box-x e)) 2d0 0.6d0)))))

(defun test-row-collapse ()
  (let* ((root (closure.engine:layout-html
                "<table id='v'><tr style='visibility:collapse'><td id='e'>E</td></tr><tr><td id='f'>F</td></tr></table>"
                :width 200 :height 80
                :stylesheet "body{margin:0} td{border:1px solid #000;padding:0;width:30px;height:18px}"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f"))
         (table (closure.engine:find-box root "v")))
    (check "collapsed row boxes" (and e f table))
    (check "a collapsed row takes no height"
           (and e (< (closure.engine:box-height e) 1d0)))
    (check "the next row starts where the collapsed row was"
           (and e f (~ (closure.engine:box-y f) (closure.engine:box-y e) 1d0)
                (~ (closure.engine:box-height f) 20d0 1d0)))
    (check "the table is only as tall as the visible row"
           (and table (~ (closure.engine:box-height table) 24d0 1d0)))))

(defun test-rowspan-height ()
  (let* ((root (closure.engine:layout-html
                "<table><tr><td id='r' rowspan='2' height='50'>R</td><td id='t'>T</td></tr><tr><td id='u'>U</td></tr></table>"
                :width 200 :height 80
                :stylesheet "body{margin:0} td{padding:0}"))
         (r (closure.engine:find-box root "r"))
         (top (closure.engine:find-box root "t"))
         (u (closure.engine:find-box root "u")))
    (check "rowspan boxes" (and r top u))
    (check "a rowspan height covers both rows and the gap"
           (and r (~ (closure.engine:box-height r) 50d0 1d0)))
    (check "the spanned rows share that height"
           (and top u
                (~ (closure.engine:box-height top) 24d0 1d0)
                (~ (closure.engine:box-height u) 24d0 1d0)
                (~ (- (closure.engine:box-y u) (closure.engine:box-y top)) 26d0 1d0)))))

(defun test-col-span-width ()
  (let* ((root (closure.engine:layout-html
                "<table><col id='c' span='2' width='40'><tr><td id='a'>A</td><td id='b'>B</td><td id='d'>C</td></tr></table>
                 <table><col id='u' span='2' width='40' style='width:10px'><tr><td id='e'>A</td><td id='f'>B</td></tr></table>"
                :width 300 :height 80
                :stylesheet "body{margin:0} td{padding:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f")))
    (check "col span boxes" (and a b d e f))
    (check "a col span gives each column that width"
           (and a b (~ (closure.engine:box-width a) 40d0 1d0)
                (~ (closure.engine:box-width b) 40d0 1d0)
                (< (closure.engine:box-width d) 25d0)))
    (check "an author width wins over the col span"
           (and e f (< (closure.engine:box-width e) 20d0)
                (< (closure.engine:box-width f) 20d0)))))

(defun test-table-align-float ()
  (let* ((root (closure.engine:layout-html
                "<table id='l' align='left'><tr><td>Left</td></tr></table>
                 <table id='r' align='right'><tr><td>Right</td></tr></table>
                 <table id='c' align='center'><tr><td>Center</td></tr></table>
                 <table id='a' align='right' style='float:none'><tr><td>Auth</td></tr></table>"
                :width 400 :height 160
                :stylesheet "body{margin:0}"))
         (left (closure.engine:find-box root "l"))
         (right (closure.engine:find-box root "r"))
         (center (closure.engine:find-box root "c"))
         (author (closure.engine:find-box root "a")))
    (check "table align boxes" (and left right center author))
    (check "align=left floats the table to the left"
           (and left (< (closure.engine:box-x left) 2d0)
                (eq (closure.engine::computed-float (closure.engine::box-style left))
                    :left)))
    (check "align=right floats the table to the right"
           (and right (> (+ (closure.engine:box-x right)
                            (closure.engine:box-width right))
                         390d0)
                (eq (closure.engine::computed-float (closure.engine::box-style right))
                    :right)))
    (check "align=center still centers the table"
           (and center (> (closure.engine:box-x center) 100d0)
                (< (closure.engine:box-x center) 250d0)))
    (check "an author float wins over table align"
           (and author (< (closure.engine:box-x author) 2d0)))))

(defun test-caption-align ()
  (let* ((root (closure.engine:layout-html
                "<table><caption id='b' align='bottom'>Bottom</caption><tr><td id='bc'>A</td></tr></table>
                 <table><caption id='t' align='top'>Top</caption><tr><td id='tc'>A</td></tr></table>
                 <table><caption id='l' align='left'>Left</caption><tr><td>A</td></tr></table>
                 <table><caption id='a' align='bottom' style='caption-side:top'>Auth</caption><tr><td id='ac'>A</td></tr></table>"
                :width 300 :height 200
                :stylesheet "body{margin:0} table{margin:0}"))
         (b (closure.engine:find-box root "b"))
         (bc (closure.engine:find-box root "bc"))
         (top (closure.engine:find-box root "t"))
         (tc (closure.engine:find-box root "tc"))
         (left (closure.engine:find-box root "l"))
         (a (closure.engine:find-box root "a"))
         (ac (closure.engine:find-box root "ac")))
    (check "caption align boxes" (and b bc top tc left a ac))
    (check "align=bottom puts the caption under the cells"
           (and b bc (> (closure.engine:box-y b) (closure.engine:box-y bc))
                (eq (closure.engine::computed-caption-side (closure.engine::box-style b))
                    :bottom)))
    (check "align=top keeps the caption above the cells"
           (and top tc (< (closure.engine:box-y top) (closure.engine:box-y tc))))
    (check "align=left leaves the caption centered"
           (and left
                (eq (closure.engine::computed-text-align (closure.engine::box-style left))
                    :center)))
    (check "an author caption-side wins over align=bottom"
           (and a ac (< (closure.engine:box-y a) (closure.engine:box-y ac))
                (eq (closure.engine::computed-caption-side (closure.engine::box-style a))
                    :top)))))

(defun test-marquee-presentational ()
  (let* ((root (closure.engine:layout-html
                "<marquee id='m' width='120' height='30' bgcolor='#c00'>scroll</marquee>
                 <marquee id='a' width='120' height='30' style='width:40px;background:#0a0'>x</marquee>
                 <div id='d' bgcolor='#c00'>no</div>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (m (closure.engine:find-box root "m"))
         (a (closure.engine:find-box root "a"))
         (d (closure.engine:find-box root "d"))
         (ms (and m (closure.engine::box-style m)))
         (as (and a (closure.engine::box-style a)))
         (ds (and d (closure.engine::box-style d))))
    (check "marquee boxes" (and m a d ms as))
    (check "width and height size a marquee"
           (and m (~ (closure.engine:box-width m) 120d0)
                (~ (closure.engine:box-height m) 30d0)))
    (check "bgcolor paints a marquee"
           (and ms
                (~ (* (first (closure.engine::computed-background ms)) 255d0) 204d0 2d0)
                (< (* (second (closure.engine::computed-background ms)) 255d0) 20d0)))
    (check "an author size and background win"
           (and a as (~ (closure.engine:box-width a) 40d0)
                (> (* (second (closure.engine::computed-background as)) 255d0) 150d0)))
    (check "a div ignores bgcolor"
           (or (null ds)
               (null (closure.engine::computed-background ds))))))

(defun test-colspan-percent ()
  (let* ((root (closure.engine:layout-html
                "<table id='t1' width='200' cellspacing='0' cellpadding='0'><tr><td colspan='2' width='50%'>A</td><td width='25%'>B</td></tr><tr><td id='a'>x</td><td id='b'>y</td><td id='c'>z</td></tr></table>
                 <table id='t2' width='200' cellspacing='0' cellpadding='0'><tr><td colspan='2' width='80%'>A</td><td width='50%'>B</td></tr><tr><td id='d'>x</td><td id='e'>y</td><td id='f'>z</td></tr></table>
                 <table id='t7' width='100' cellspacing='2' cellpadding='0'><tr><td colspan='2' width='50%'>A</td><td width='50%'>B</td></tr><tr><td id='g'>x</td><td id='h'>y</td><td id='i'>z</td></tr></table>
                 <table id='px' width='200' cellspacing='0' cellpadding='0'><tr><td colspan='2' width='100'>A</td><td>B</td></tr><tr><td id='p'>x</td><td id='q'>y</td><td id='r'>z</td></tr></table>
                 <table id='col' width='200' cellspacing='0' cellpadding='0'><col width='40'><tr><td colspan='2' width='50%'>A</td><td>B</td></tr><tr><td id='u'>x</td><td id='v'>y</td><td id='w'>z</td></tr></table>"
                :width 400 :height 300
                :stylesheet "body{margin:0} table{border-collapse:collapse} td{padding:0} #t7{border-collapse:separate}"))
         (w (lambda (id) (closure.engine:box-width (closure.engine:find-box root id)))))
    (check "colspan percentage boxes"
           (every (lambda (id) (closure.engine:find-box root id))
                  '("a" "b" "c" "d" "e" "f" "g" "h" "i" "p" "q" "r" "u" "v" "w")))
    (check "a colspan percentage splits across its columns"
           (and (~ (funcall w "a") (/ 200d0 3d0))
                (~ (funcall w "b") (/ 200d0 3d0))
                (~ (funcall w "c") (/ 200d0 3d0))))
    (check "a wide colspan percentage keeps its share"
           (and (~ (funcall w "d") 80d0)
                (~ (funcall w "e") 80d0)
                (~ (funcall w "f") 40d0)))
    (check "a colspan percentage uses the room inside the spacing"
           (and (~ (funcall w "g") 23d0)
                (~ (funcall w "h") 23d0)
                (~ (funcall w "i") 46d0)))
    (check "a pixel colspan does not set the columns"
           (and (~ (funcall w "p") (/ 200d0 3d0))
                (~ (funcall w "q") (/ 200d0 3d0))
                (~ (funcall w "r") (/ 200d0 3d0))))
    (check "a column width wins over a colspan percentage"
           (and (~ (funcall w "u") 40d0)
                (~ (funcall w "v") 80d0)
                (~ (funcall w "w") 80d0)))))

(defun test-input-image-percent ()
  (let* ((src (fixture-url "square.png"))
         (root (closure.engine:layout-html
                (format nil "<div style='width:200px;height:80px'>
                   <input id='both' type='image' src='~A' width='50%' height='25%'>
                   <input id='w' type='image' src='~A' width='50%'>
                   <input id='px' type='image' src='~A' width='40' height='10'>
                   <input id='own' type='image' src='~A' width='50%' height='25%' style='width:30px;height:8px'>
                   <input id='text' width='50%' value='Hi'>
                 </div>" src src src src)
                :width 400 :height 200
                :stylesheet "body{margin:0}"))
         (both (closure.engine:find-box root "both"))
         (w (closure.engine:find-box root "w"))
         (px (closure.engine:find-box root "px"))
         (own (closure.engine:find-box root "own"))
         (text (closure.engine:find-box root "text")))
    (check "image button percentage boxes" (and both w px own text))
    (check "an image button percentage is a share of its container"
           (and (~ (closure.engine:box-width both) 100d0)
                (~ (closure.engine:box-height both) 20d0)))
    (check "an image button width percentage keeps the image ratio"
           (and (~ (closure.engine:box-width w) 100d0)
                (~ (closure.engine:box-height w) 100d0)))
    (check "an image button pixel size stays in pixels"
           (and (~ (closure.engine:box-width px) 40d0)
                (~ (closure.engine:box-height px) 10d0)))
    (check "an author size wins over an image button percentage"
           (and (~ (closure.engine:box-width own) 30d0)
                (~ (closure.engine:box-height own) 8d0)))
    (check "a text field ignores a width percentage"
           (~ (closure.engine:box-width text) 177d0))))

(defun test-svg-percent ()
  (let* ((root (closure.engine:layout-html
                "<div style='width:200px;height:40px'>
                   <svg id='s' width='50%' height='50%'></svg>
                   <svg id='px' width='40' height='10'></svg>
                   <svg id='own' width='50%' height='50%' style='width:30px;height:8px'></svg>
                   <svg id='vb' viewBox='0 0 20 10' width='50%'></svg>
                 </div>
                 <p style='width:200px;margin:0'><svg id='auto' width='50%' height='50%'></svg></p>"
                :width 400 :height 240
                :stylesheet "body{margin:0}"))
         (s (closure.engine:find-box root "s"))
         (px (closure.engine:find-box root "px"))
         (own (closure.engine:find-box root "own"))
         (vb (closure.engine:find-box root "vb"))
         (auto (closure.engine:find-box root "auto")))
    (check "svg percentage boxes" (and s px own vb auto))
    (check "an svg percentage is a share of its container"
           (and (~ (closure.engine:box-width s) 100d0)
                (~ (closure.engine:box-height s) 20d0)))
    (check "an svg pixel size stays in pixels"
           (and (~ (closure.engine:box-width px) 40d0)
                (~ (closure.engine:box-height px) 10d0)))
    (check "an author size wins over an svg percentage"
           (and (~ (closure.engine:box-width own) 30d0)
                (~ (closure.engine:box-height own) 8d0)))
    (check "a viewBox keeps its ratio when only the width is a percentage"
           (and (~ (closure.engine:box-width vb) 100d0)
                (~ (closure.engine:box-height vb) 50d0)))
    (check "an svg percentage height is the default when the container height is auto"
           (and (~ (closure.engine:box-width auto) 100d0)
                (~ (closure.engine:box-height auto) 150d0)))))

(defun test-canvas-percent ()
  (let* ((root (closure.engine:layout-html
                "<canvas id='c' width='50%' height='50%'></canvas>
                 <canvas id='n' width='40' height='20'></canvas>
                 <canvas id='own' width='50%' height='50%' style='width:80px;height:12px'></canvas>"
                :width 200 :height 80
                :stylesheet "body{margin:0}"))
         (c (closure.engine:find-box root "c"))
         (n (closure.engine:find-box root "n"))
         (own (closure.engine:find-box root "own")))
    (check "canvas size boxes" (and c n own))
    (check "a canvas percentage is a pixel count"
           (and (~ (closure.engine:box-width c) 50d0)
                (~ (closure.engine:box-height c) 50d0)))
    (check "a canvas pixel size stays in pixels"
           (and (~ (closure.engine:box-width n) 40d0)
                (~ (closure.engine:box-height n) 20d0)))
    (check "an author size wins over a canvas percentage"
           (and (~ (closure.engine:box-width own) 80d0)
                (~ (closure.engine:box-height own) 12d0)))))

(defun test-img-percent-height ()
  (let* ((png (fixture-url "square.png"))
         (root (closure.engine:layout-html
                (format nil "<div style='height:40px'><img id='i' src='~A' width='10' height='50%'><img id='own' src='~A' width='10' height='50%' style='height:8px'></div>"
                       png png)
                :width 200 :height 80
                :stylesheet "body{margin:0}"))
         (i (closure.engine:find-box root "i"))
         (own (closure.engine:find-box root "own")))
    (check "percent height image boxes" (and i own))
    (check "an image height percentage is of its container"
           (and (~ (closure.engine:box-width i) 10d0)
                (~ (closure.engine:box-height i) 20d0)))
    (check "an author height wins over an image percentage"
           (~ (closure.engine:box-height own) 8d0))))

(defun test-img-percent ()
  (let* ((png (fixture-url "square.png"))
         (root (closure.engine:layout-html
                (format nil "<div style='width:200px'><img id='i' src='~A' width='50%' height='10'><img id='own' src='~A' width='50%' style='width:40px' height='10'></div>"
                       png png)
                :width 400 :height 40
                :stylesheet "body{margin:0}"))
         (i (closure.engine:find-box root "i"))
         (own (closure.engine:find-box root "own")))
    (check "percent image boxes" (and i own))
    (check "an image percentage is of its container"
           (and i (~ (closure.engine:box-width i) 100d0)
                (~ (closure.engine:box-height i) 10d0)))
    (check "an author width wins over an image percentage"
           (and own (~ (closure.engine:box-width own) 40d0)))))

(defun test-cell-percent ()
  (let* ((root (closure.engine:layout-html
                "<table width='100' cellspacing='0'><tr><td id='a' width='25%'>A</td><td id='b' width='75%'>B</td></tr></table>
                 <table width='100' cellspacing='0'><tr><td id='c' width='40'>A</td><td id='d'>B</td></tr></table>
                 <table width='100' cellspacing='0'><tr><td id='e'>A</td><td id='f'>B</td></tr><tr><td id='g' width='25%'>C</td><td id='h' width='75%'>D</td></tr></table>"
                :width 200 :height 80
                :stylesheet "body{margin:0} td{padding:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (g (closure.engine:find-box root "g"))
         (h (closure.engine:find-box root "h")))
    (check "cell percent boxes" (and a b c d g h))
    (check "a cell percentage is a share of the table"
           (and (~ (closure.engine:box-width a) 25d0)
                (~ (closure.engine:box-width b) 75d0)))
    (check "a cell pixel width keeps its size"
           (and (~ (closure.engine:box-width c) 40d0)
                (~ (closure.engine:box-width d) 60d0)))
    (check "a later row's percentages set the columns"
           (and (~ (closure.engine:box-width g) 25d0)
                (~ (closure.engine:box-width h) 75d0)))))

(defun test-col-percent ()
  (let* ((root (closure.engine:layout-html
                "<table width='100' cellspacing='0'><col width='25%'><col width='75%'><tr><td id='a'>A</td><td id='b'>B</td></tr></table>
                 <table width='100' cellspacing='0'><col width='40'><col><tr><td id='c'>A</td><td id='d'>B</td></tr></table>
                 <table width='100' cellspacing='0'><tr><td id='e'>A</td><td id='f'>B</td></tr></table>"
                :width 200 :height 120
                :stylesheet "body{margin:0} td{padding:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f")))
    (check "percent column boxes" (and a b c d e f))
    (check "percentage columns follow the table width"
           (and (~ (closure.engine:box-width a) 25d0)
                (~ (closure.engine:box-width b) 75d0)))
    (check "a pixel column keeps its width and the rest is shared"
           (and (~ (closure.engine:box-width c) 40d0)
                (~ (closure.engine:box-width d) 60d0)))
    (check "a table without column widths still splits evenly"
           (and (~ (closure.engine:box-width e) 50d0)
                (~ (closure.engine:box-width f) 50d0)))))

(defun test-align-middle ()
  (let* ((root (closure.engine:layout-html
                "<p id='m' align='middle' style='width:80px'>Hi</p>
                 <p id='own' align='middle' style='text-align:left;width:80px'>Hi</p>
                 <hr id='hm' align='middle' width='40'>
                 <hr id='hc' align='center' width='40'>
                 <table><thead align='middle'><tr><td id='c' width='80'>Hi</td></tr></thead></table>
                 <table id='tb' align='middle'><tr><td>A</td></tr></table>"
                :width 400 :height 240
                :stylesheet "body{margin:0}"))
         (m (closure.engine::box-style (closure.engine:find-box root "m")))
         (own (closure.engine::box-style (closure.engine:find-box root "own")))
         (hm (closure.engine:find-box root "hm"))
         (hc (closure.engine:find-box root "hc"))
         (c (closure.engine::box-style (closure.engine:find-box root "c")))
         (tb (closure.engine:find-box root "tb")))
    (check "align middle boxes" (and m own hm hc c tb))
    (check "align=middle centers a paragraph"
           (eq (closure.engine::computed-text-align m) :center))
    (check "an author text-align wins over align=middle"
           (eq (closure.engine::computed-text-align own) :left))
    (check "align=middle centers a rule"
           (and hm hc (~ (closure.engine:box-x hm) (closure.engine:box-x hc) 1d0)))
    (check "align=middle centers a row group"
           (eq (closure.engine::computed-text-align c) :center))
    (check "align=middle does not center a table"
           (< (closure.engine:box-x tb) 20d0))))

(defun test-div-align-blocks ()
  (let* ((html "<div id='right' align='right' style='width:200px'>
                  <div><div id='nested' style='width:40px;height:8px'></div></div>
                  <div id='gap' align='right' style='width:40px;height:8px;margin-right:16px'></div>
                </div>
                <div id='css' style='width:200px;text-align:right'>
                  <div id='plain' style='width:40px;height:8px'></div>
                </div>
                <div id='rtl' align='left' dir='rtl' style='width:200px'>
                  <div id='rtl-child' style='width:40px;height:8px'></div>
                </div>
                <div id='center' align='center' style='width:200px'>
                  <div id='own' align='left' style='width:40px;height:8px;text-align:left'>t</div>
                </div>")
         (root (closure.engine:layout-html html :width 240 :height 160
                                          :stylesheet "body{margin:0}"))
         (right (closure.engine:find-box root "right"))
         (nested (closure.engine:find-box root "nested"))
         (gap (closure.engine:find-box root "gap"))
         (css (closure.engine:find-box root "css"))
         (plain (closure.engine:find-box root "plain"))
         (rtl (closure.engine:find-box root "rtl"))
         (rtl-child (closure.engine:find-box root "rtl-child"))
         (center (closure.engine:find-box root "center"))
         (own (closure.engine:find-box root "own")))
    (check "div align boxes" (and right nested gap css plain rtl rtl-child center own))
    (check "align=right reaches a nested fixed-width block"
           (and right nested
                (~ (closure.engine:box-x nested)
                   (+ (closure.engine:box-x right)
                      (- (closure.engine:box-width right)
                         (closure.engine:box-width nested))))))
    (check "align=right keeps a specified right margin"
           (and right gap
                (~ (+ (closure.engine:box-x gap) (closure.engine:box-width gap) 16d0)
                   (+ (closure.engine:box-x right) (closure.engine:box-width right)))))
    (check "css text-align right does not move a block"
           (and css plain
                (~ (closure.engine:box-x plain) (closure.engine:box-x css))))
    (check "align=left keeps an rtl block on the physical left"
           (and rtl rtl-child
                (~ (closure.engine:box-x rtl-child) (closure.engine:box-x rtl))))
    (check "a child align does not undo the parent's block alignment"
           (and center own
                (~ (closure.engine:box-x own)
                   (+ (closure.engine:box-x center)
                      (/ (- (closure.engine:box-width center)
                            (closure.engine:box-width own))
                         2d0)))))))

(defun test-rowspan-zero ()
  (let* ((root (closure.engine:layout-html
                "<table cellspacing='0'><tbody><tr><td id='d' rowspan='0'>Tall</td><td id='r'>R</td></tr><tr><td id='e'>E</td></tr></tbody><tfoot><tr><td id='f'>F</td><td>G</td></tr></tfoot></table>
                 <table cellspacing='0'><tr><td id='z' rowspan='2'>Two</td><td>R</td></tr><tr><td id='n'>N</td></tr></table>"
                :width 300 :height 160
                :stylesheet "body{margin:0} td{padding:0}"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f"))
         (z (closure.engine:find-box root "z"))
         (n (closure.engine:find-box root "n")))
    (check "rowspan boxes" (and d e f z n))
    (check "rowspan zero covers the rest of the group"
           (and d e (> (closure.engine:box-height d) (+ (closure.engine:box-height e) 4))
                (> (closure.engine:box-x e) (+ (closure.engine:box-x d) 4))))
    (check "rowspan zero stops at the next group"
           (and d f (~ (closure.engine:box-x f) (closure.engine:box-x d) 1d0)
                (>= (closure.engine:box-y f)
                    (+ (closure.engine:box-y d) (closure.engine:box-height d) -1))))
    (check "an explicit rowspan of two still covers two rows"
           (and z n (> (closure.engine:box-height z) (+ (closure.engine:box-height n) 4))))))

(defun test-marquee-spacing ()
  (let* ((root (closure.engine:layout-html
                "<marquee id='h' hspace='12' width='80'>Hi</marquee>
                 <marquee id='v' vspace='6' width='80'>Hi</marquee>
                 <marquee id='a' hspace='12' style='margin-left:2px' width='80'>Hi</marquee>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (h (closure.engine::box-style (closure.engine:find-box root "h")))
         (v (closure.engine::box-style (closure.engine:find-box root "v")))
         (a (closure.engine::box-style (closure.engine:find-box root "a"))))
    (check "marquee spacing boxes" (and h v a))
    (check "hspace sets both horizontal margins"
           (and (~ (closure.engine::computed-ml h) 12d0)
                (~ (closure.engine::computed-mr h) 12d0)
                (~ (closure.engine::computed-mt h) 0d0)))
    (check "vspace sets both vertical margins"
           (and (~ (closure.engine::computed-mt v) 6d0)
                (~ (closure.engine::computed-mb v) 6d0)
                (~ (closure.engine::computed-ml v) 0d0)))
    (check "an author margin wins on one side"
           (and (~ (closure.engine::computed-ml a) 2d0)
                (~ (closure.engine::computed-mr a) 12d0)))))

(defun test-marquee-used-spacing ()
  (let* ((root (closure.engine:layout-html
                "<div><marquee id='h' hspace='12' vspace='6' width='80' height='20'>Hi</marquee><span id='t'>x</span></div>
                 <div><marquee id='a' hspace='12' style='margin-left:2px' width='80'>Hi</marquee></div>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (h (closure.engine:find-box root "h"))
         (tail (closure.engine:find-box root "t"))
         (a (closure.engine:find-box root "a")))
    (check "used marquee spacing boxes" (and h tail a))
    (check "hspace and vspace place a marquee"
           (and (~ (closure.engine:box-x h) 12d0)
                (~ (closure.engine:box-y h) 6d0)
                (~ (closure.engine:box-width h) 80d0)
                (~ (closure.engine:box-height h) 20d0)))
    (check "the following word starts after the marquee right space"
           (and h tail
                (> (closure.engine:box-x tail)
                   (+ (closure.engine:box-x h) (closure.engine:box-width h) 8d0))))
    (check "an author margin wins on the used left edge"
           (and a (~ (closure.engine:box-x a) 2d0)))))

(defun test-marquee-min-intrinsic-size ()
  (flet ((outer-height (html)
           (let* ((root (closure.engine:layout-html
                         html :width 400 :height 80
                         :stylesheet "body{margin:0}"))
                  (box (closure.engine:find-box root "outer")))
             (and box (closure.engine:box-height box)))))
    (let ((text "Lorem ipsum dolor sit amet consectetur adipisicing elit."))
      (check "an inline-block around a marquee keeps the marquee line height"
             (~ (outer-height
                 (format nil "<div id=outer style='width:200px'><div style='display:inline-block'><marquee>~A</marquee></div></div>"
                         text))
                (outer-height
                 (format nil "<div id=outer style='width:200px'><marquee>~A</marquee></div>"
                         text)))))))

(defun test-row-group-background ()
  (let* ((png (fixture-url "square.png"))
         (out "/tmp/closure-engine-rowgroup-bg.png")
         (html (format nil "<table cellspacing='0'><thead bgcolor='#c00'><tr><td id='a' width='40'>A</td></tr></thead><tbody background='~A'><tr><td id='b' width='40'>B</td></tr></tbody><tfoot bgcolor='#00c'><tr><td id='c' width='40'>C</td></tr></tfoot></table>
                         <table cellspacing='0'><tbody bgcolor='#c00'><tr><td id='own' bgcolor='#0a0' width='40'>D</td></tr></tbody></table>"
                      png))
         (root (closure.engine:render-html html :width 120 :height 100 :output out
                                          :stylesheet "body{margin:0} td{padding:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (own (closure.engine:find-box root "own")))
    (labels ((sample (box)
               (png-rgb out
                        (round (+ (closure.engine:box-x box) 28))
                        (round (+ (closure.engine:box-y box) 4))))
             (red-p (box)
               (multiple-value-bind (r g bcol) (sample box)
                 (and (> r 150) (< g 80) (< bcol 80))))
             (blue-p (box)
               (multiple-value-bind (r g bcol) (sample box)
                 (and (< r 80) (< g 80) (> bcol 120))))
             (green-p (box)
               (multiple-value-bind (r g bcol) (sample box)
                 (and (< r 80) (> g 120) (< bcol 80)))))
      (check "row group background boxes" (and a b c own))
      (check "a thead bgcolor paints behind its cells" (red-p a))
      (check "a tbody background image paints behind its cells" (red-p b))
      (check "a tfoot bgcolor paints behind its cells" (blue-p c))
      (check "a cell background covers the row group" (green-p own)))))

(defun test-row-background ()
  (let* ((out "/tmp/closure-engine-row-bg.png")
         (root (closure.engine:render-html
                "<table><tr bgcolor='red'><td id='tall' rowspan='2'></td><td id='top'></td></tr>
                        <tr style='background:blue'><td id='bottom'></td></tr></table>"
                :width 100 :height 60 :output out
                :stylesheet "body{margin:0} table{border-spacing:6px}
                             td{width:24px;height:16px;padding:0}"))
         (tall (closure.engine:find-box root "tall"))
         (top (closure.engine:find-box root "top"))
         (bottom (closure.engine:find-box root "bottom")))
    (flet ((sample (column row &optional (dx 4) (dy 4))
             (multiple-value-list
              (png-rgb out (round (+ (closure.engine:box-x column) dx))
                           (round (+ (closure.engine:box-y row) dy))))))
      (check "a spanning cell keeps its starting row's background"
             (and (equal (sample tall bottom) '(255 0 0))
                  (equal (sample top top) '(255 0 0))
                  (equal (sample bottom bottom) '(0 0 255))))
      (check "row backgrounds leave horizontal and vertical border spacing clear"
             (and (equal (sample top top -3) '(255 255 255))
                  (equal (sample bottom bottom 4 -3) '(255 255 255)))))))

(defun test-colgroup-background ()
  (let* ((out "/tmp/closure-engine-colgroup-bg.png")
         (root (closure.engine:render-html
                "<table><colgroup bgcolor='red'><col><col bgcolor='blue'></colgroup>
                   <tr><td id='wide' colspan='2'></td><td></td></tr>
                   <tr><td id='first'></td><td id='second'></td><td id='last'></td></tr>
                 </table>"
                :width 120 :height 60 :output out
                :stylesheet "body{margin:0} table{border-spacing:6px}
                             td{width:24px;height:16px;padding:0}"))
         (wide (closure.engine:find-box root "wide"))
         (first (closure.engine:find-box root "first"))
         (second (closure.engine:find-box root "second"))
         (last (closure.engine:find-box root "last")))
    (flet ((sample (column row &optional (dx 4))
             (multiple-value-list
              (png-rgb out (round (+ (closure.engine:box-x column) dx))
                           (round (+ (closure.engine:box-y row) 4))))))
      (check "a spanning cell uses the background of its starting column"
             (equal (sample second wide) '(255 0 0)))
      (check "a child column paints above its group"
             (and (equal (sample first first) '(255 0 0))
                  (equal (sample second second) '(0 0 255))))
      (check "the group leaves border spacing and later columns clear"
             (and (equal (sample second second -3) '(255 255 255))
                  (equal (sample last last) '(255 255 255)))))))

(defun test-col-background ()
  (let* ((png (fixture-url "square.png"))
         (out "/tmp/closure-engine-col-bgimg.png")
         (html (format nil "<table cellspacing='0'><col background='~A' width='40'><tr><td id='a'>Hi</td><td id='b'>No</td></tr></table>
                         <table cellspacing='0'><col background='~A' width='40'><tr><td id='own' style='background:#0a0'>Hi</td></tr></table>"
                      png png))
         (root (closure.engine:render-html html :width 200 :height 80 :output out
                                          :stylesheet "body{margin:0} td{padding:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (own (closure.engine:find-box root "own")))
    (labels ((red-p (box)
               (multiple-value-bind (r g bcol)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 28))
                            (round (+ (closure.engine:box-y box) 4)))
                 (and (> r 150) (< g 80) (< bcol 80))))
             (green-p (box)
               (multiple-value-bind (r g bcol)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 28))
                            (round (+ (closure.engine:box-y box) 4)))
                 (and (< r 80) (> g 120) (< bcol 80)))))
      (check "column image boxes" (and a b own))
      (check "a column background image paints in its cells"
             (and (red-p a) (not (red-p b))))
      (check "a cell background covers the column image"
             (green-p own)))))

(defun test-col-bgcolor ()
  (let* ((out "/tmp/closure-engine-col-bg.png")
         (html "<table cellspacing='0'><col id='c' bgcolor='#c00' width='40'><tr><td id='a'>Hi</td><td id='b'>No</td></tr><tr><td id='d'>Yo</td></tr></table>
                <table cellspacing='0'><col bgcolor='#c00' width='40'><tr><td id='own' bgcolor='#0a0'>Hi</td></tr></table>
                <table cellspacing='0'><col bgcolor='#c00' width='40'><tr bgcolor='#00c'><td id='row'>Hi</td></tr></table>")
         (root (closure.engine:render-html html :width 200 :height 120 :output out
                                          :stylesheet "body{margin:0} td{padding:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (d (closure.engine:find-box root "d"))
         (own (closure.engine:find-box root "own"))
         (row (closure.engine:find-box root "row")))
    (labels ((red-p (box)
               (multiple-value-bind (r g bcol)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 4))
                            (round (+ (closure.engine:box-y box) 4)))
                 (and (> r 150) (< g 80) (< bcol 80))))
             (green-p (box)
               (multiple-value-bind (r g bcol)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 4))
                            (round (+ (closure.engine:box-y box) 4)))
                 (and (< r 80) (> g 120) (< bcol 80))))
             (blue-p (box)
               (multiple-value-bind (r g bcol)
                   (png-rgb out
                            (round (+ (closure.engine:box-x box) 4))
                            (round (+ (closure.engine:box-y box) 4)))
                 (and (< r 80) (< g 80) (> bcol 120)))))
      (check "column color boxes" (and a b d own row))
      (check "a column bgcolor paints every cell in the column"
             (and (red-p a) (red-p d) (not (red-p b))))
      (check "a cell bgcolor covers the column"
             (green-p own))
      (check "a row bgcolor covers the column"
             (blue-p row)))))

(defun test-row-group-valign ()
  (let* ((root (closure.engine:layout-html
                "<table><tbody valign='bottom'><tr><td id='b' style='height:40px'>Hi</td></tr></tbody></table>
                 <table><thead valign='top'><tr><td id='t' style='height:40px'>Hi</td></tr></thead></table>
                 <table><tbody valign='bottom'><tr><td id='own' valign='top' style='height:40px'>Hi</td></tr></tbody></table>"
                :width 200 :height 200
                :stylesheet "body{margin:0} td{padding:0}"))
         (b (closure.engine:find-box root "b"))
         (top (closure.engine:find-box root "t"))
         (own (closure.engine:find-box root "own")))
    (labels ((glyph-y (box)
               (dolist (child (closure.engine::box-children box))
                 (if (eq (closure.engine::box-kind child) :text)
                     (return-from glyph-y (closure.engine:box-y child))
                     (let ((y (glyph-y child)))
                       (when y (return-from glyph-y y)))))))
      (check "row group valign boxes" (and b top own))
      (check "tbody valign=bottom sits below thead valign=top"
             (and b top
                  (> (- (glyph-y b) (closure.engine:box-y b))
                     (+ (- (glyph-y top) (closure.engine:box-y top)) 8))))
      (check "a cell valign wins over the row group"
             (and own top
                  (~ (- (glyph-y own) (closure.engine:box-y own))
                     (- (glyph-y top) (closure.engine:box-y top))
                     2d0))))))

(defun test-row-group-align ()
  (let* ((root (closure.engine:layout-html
                "<table><tbody align='center'><tr><td id='c' width='80'>Hi</td></tr></tbody></table>
                 <table><thead align='right'><tr><td id='h' width='80'>Hi</td></tr></thead></table>
                 <table><tfoot align='center'><tr><td id='own' align='left' width='80'>Hi</td></tr></tfoot></table>
                 <table><tr><td id='l' width='80'>Hi</td></tr></table>"
                :width 200 :height 200
                :stylesheet "body{margin:0} table{border-spacing:0} td{padding:0}"))
         (c (closure.engine:find-box root "c"))
         (h (closure.engine:find-box root "h"))
         (own (closure.engine:find-box root "own"))
         (l (closure.engine:find-box root "l")))
    (labels ((glyph-x (box)
               (let ((text (find-if (lambda (b) (eq (closure.engine::box-kind b) :text))
                                    (closure.engine::box-children box))))
                 (if text
                     (closure.engine:box-x text)
                     (glyph-x-deep box))))
             (glyph-x-deep (box)
               (dolist (child (closure.engine::box-children box))
                 (if (eq (closure.engine::box-kind child) :text)
                     (return-from glyph-x-deep (closure.engine:box-x child))
                     (let ((x (glyph-x-deep child)))
                       (when x (return-from glyph-x-deep x)))))))
      (check "row group boxes" (and c h own l))
      (check "tbody align=center centers the cell text"
             (and c l (> (glyph-x c) (+ (glyph-x l) 8))))
      (check "thead align=right packs the cell text to the right"
             (and h l (> (glyph-x h) (glyph-x c))))
      (check "a cell align wins over the row group"
             (and own l (~ (glyph-x own) (glyph-x l) 1d0))))))

(defun test-input-image-align ()
  (let* ((png (fixture-url "square.png"))
         (root (closure.engine:layout-html
                (format nil "<p>X<input id='mid' type='image' align='middle' src='~A' width='20' height='20'><img id='im' align='middle' src='~A' width='20' height='20'><input id='left' type='image' align='left' src='~A' width='20' height='20'><input id='top' type='image' align='top' src='~A' width='20' height='20'><input id='own' type='image' align='left' style='float:none' src='~A' width='20' height='20'><input id='va' type='image' align='middle' style='vertical-align:top' src='~A' width='20' height='20'></p>"
                       png png png png png png)
                :width 700 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (mid (closure.engine:find-box root "mid"))
         (im (closure.engine:find-box root "im"))
         (left (closure.engine:find-box root "left"))
         (top (closure.engine:find-box root "top"))
         (own (closure.engine:find-box root "own"))
         (va (closure.engine:find-box root "va")))
    (check "image button align boxes" (and mid im left top own va))
    (check "an image button align=middle matches an image"
           (and mid im (~ (closure.engine:box-y mid) (closure.engine:box-y im) 1d0)))
    (check "an image button align=left floats"
           (and left (eq (closure.engine::computed-float (closure.engine::box-style left)) :left)))
    (check "align=left still sits at the top when float is cleared"
           (and own top (~ (closure.engine:box-y own) (closure.engine:box-y top) 1d0)))
    (check "an author vertical-align wins on an image button"
           (and va top (~ (closure.engine:box-y va) (closure.engine:box-y top) 1d0)))))

(defun test-input-image-align-right ()
  (let* ((root (closure.engine:layout-html
                "<input id='right' type='image' align='right'>
                 <input id='plain' type='image'>
                 <input id='text' type='text' align='right'>
                 <input id='own' type='image' align='right' style='float:none'>"
                :width 200 :height 80
                :stylesheet "body{margin:0}"))
         (right (closure.engine:find-box root "right"))
         (plain (closure.engine:find-box root "plain"))
         (text (closure.engine:find-box root "text"))
         (own (closure.engine:find-box root "own")))
    (check "missing image button align boxes" (and right plain text own))
    (check "a missing image button keeps the broken-image size"
           (and plain
                (~ (closure.engine:box-width plain) 16d0 1d0)
                (~ (closure.engine:box-height plain) 16d0 1d0)))
    (check "align=right floats a missing image button to the right"
           (and right plain
                (eq (closure.engine::computed-float (closure.engine::box-style right)) :right)
                (> (closure.engine:box-x right) 150d0)
                (< (closure.engine:box-x plain) 20d0)))
    (check "align=right does not float a text field"
           (and text
                (eq (closure.engine::computed-float (closure.engine::box-style text)) :none)
                (< (closure.engine:box-x text) 20d0)))
    (check "an author float wins over image-button align=right"
           (and own
                (eq (closure.engine::computed-float (closure.engine::box-style own)) :none)))))

(defun test-input-image-inline-alt ()
  (flet ((text-box (root word)
           (let ((found nil))
             (labels ((walk (b)
                        (when b
                          (when (and (eq (closure.engine::box-kind b) :text)
                                     (string= (or (closure.engine::box-text b) "") word))
                            (setf found b)
                            (return-from walk))
                          (dolist (c (closure.engine::box-children b))
                            (unless found (walk c))))))
               (walk root))
             found)))
    (let* ((css "body{margin:0} div{width:72px;font:16px monospace;line-height:16px}
                 input{font:16px monospace;line-height:16px;margin:0}")
           (inline (closure.engine:layout-html
                    "<div id='d'><input id='i' type='image' alt='Go' style='display:inline'> now</div>"
                    :width 200 :height 60 :stylesheet css))
           (wrapped (closure.engine:layout-html
                     "<div id='d'><input id='i' type='image' alt='alpha beta gamma' style='display:inline'> tail</div>"
                     :width 200 :height 80 :stylesheet css))
           (atomic (closure.engine:layout-html
                    "<div id='d'><input id='i' type='image' alt='alpha beta gamma delta'></div>"
                    :width 200 :height 80 :stylesheet css))
           (sized (closure.engine:layout-html
                   "<input id='i' type='image' alt='alpha beta' width='40' height='18'>"
                   :width 200 :height 40 :stylesheet "body{margin:0}"))
           (go (text-box inline "Go"))
           (now (text-box inline "now"))
           (alpha (text-box wrapped "alpha"))
           (tail (text-box wrapped "tail"))
           (box (closure.engine:find-box atomic "i"))
           (sized-box (closure.engine:find-box sized "i")))
      (check "inline image-button alt boxes" (and go now alpha tail box sized-box))
      (check "display:inline lets image-button alt share a line with the following text"
             (and go now
                  (~ (closure.engine:box-y go) (closure.engine:box-y now) 1d0)
                  (> (closure.engine:box-x now) (closure.engine:box-x go))))
      (check "long inline image-button alt wraps and the following text continues after it"
             (and alpha tail
                  (> (closure.engine:box-y tail) (+ (closure.engine:box-y alpha) 8d0))))
      (check "a default image button wraps fallback alt inside its own box"
             (and box (> (closure.engine:box-height box) 24d0)))
      (check "a sized missing image button keeps its replaced box"
             (and sized-box
                  (~ (closure.engine:box-width sized-box) 40d0 1d0)
                  (~ (closure.engine:box-height sized-box) 18d0 1d0))))))

(defun test-input-border-radius ()
  (let* ((html "<input id='round' style='margin:0;width:80px;height:40px;padding:0;border:8px solid #000;border-radius:40px;background:#fff'>
                <input id='square' style='margin:0;width:80px;height:40px;padding:0;border:8px solid #000;background:#fff'>")
         (path "/tmp/closure-engine-input-border-radius.png")
         (root (closure.engine:render-html html :width 120 :height 100
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (round (closure.engine:find-box root "round"))
         (square (closure.engine:find-box root "square")))
    (check "rounded and square inputs keep the same used size"
           (and round square
                (~ (closure.engine:box-width round) (closure.engine:box-width square))
                (~ (closure.engine:box-height round) (closure.engine:box-height square))
                (~ (closure.engine:box-width round) 80d0)
                (~ (closure.engine:box-height round) 40d0)))
    (let* ((rx (floor (closure.engine:box-x round)))
           (ry (floor (closure.engine:box-y round)))
           (rw (floor (closure.engine:box-width round)))
           (rh (floor (closure.engine:box-height round)))
           (sx (floor (closure.engine:box-x square)))
           (sy (floor (closure.engine:box-y square))))
      (multiple-value-bind (r g b) (png-rgb path rx ry)
        (check "a large radius clamps and leaves the input corner empty"
               (and (> r 250) (> g 250) (> b 250))))
      (multiple-value-bind (r g b) (png-rgb path (+ rx (floor rw 2)) ry)
        (check "the straight top edge of a rounded input stays black"
               (and (< r 40) (< g 40) (< b 40))))
      (multiple-value-bind (r g b) (png-rgb path (+ rx (floor rw 2)) (+ ry (floor rh 2)))
        (check "the rounded input still fills its interior"
               (and (> r 250) (> g 250) (> b 250))))
      (multiple-value-bind (r g b) (png-rgb path sx sy)
        (check "an input without radius keeps a square black corner"
               (and (< r 40) (< g 40) (< b 40)))))))

(defun test-replaced-align ()
  (let* ((png (fixture-url "square.png"))
         (root (closure.engine:layout-html
                (format nil "<p>X<object id='om' align='middle' width='20' height='20'></object><img id='im' align='middle' src='~A' width='20' height='20'><embed id='et' align='top' src='~A' width='20' height='20'><iframe id='ib' align='bottom' width='40' height='20'></iframe><iframe id='iab' align='absbottom' width='40' height='20'></iframe><object id='own' align='middle' style='vertical-align:top' width='20' height='20'></object></p>"
                       png png)
                :width 700 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (om (closure.engine:find-box root "om"))
         (im (closure.engine:find-box root "im"))
         (et (closure.engine:find-box root "et"))
         (ib (closure.engine:find-box root "ib"))
         (iab (closure.engine:find-box root "iab"))
         (own (closure.engine:find-box root "own")))
    (check "replaced align boxes" (and om im et ib iab own))
    (check "object align=middle matches an image"
           (and om im (~ (closure.engine:box-y om) (closure.engine:box-y im) 1d0)))
    (check "embed align=top sits at the top of the line"
           (and et (~ (closure.engine:box-y et) 0d0 1d0)))
    (check "iframe align=absbottom sits lower than align=bottom"
           (and ib iab (> (+ (closure.engine:box-y iab) (closure.engine:box-height iab))
                          (+ (closure.engine:box-y ib) (closure.engine:box-height ib)))))
    (check "an author vertical-align wins on an object"
           (and own et (~ (closure.engine:box-y own) (closure.engine:box-y et) 1d0)))))

(defun test-img-align ()
  (let* ((root (closure.engine:layout-html
                "<p id='p'>X<img id='top' align='top' src='square.png' width='20' height='20'><img id='mid' align='middle' src='square.png' width='20' height='20'><img id='abs' align='absmiddle' src='square.png' width='20' height='20'><img id='bot' align='absbottom' src='square.png' width='20' height='20'><img id='base' align='bottom' src='square.png' width='20' height='20'><img id='own' align='middle' style='vertical-align:top' src='square.png' width='20' height='20'></p>"
                :width 500 :height 80
                :stylesheet "body{margin:0} p{margin:0}"))
         (top (closure.engine:find-box root "top"))
         (mid (closure.engine:find-box root "mid"))
         (abs (closure.engine:find-box root "abs"))
         (bot (closure.engine:find-box root "bot"))
         (base (closure.engine:find-box root "base"))
         (own (closure.engine:find-box root "own")))
    (check "image align boxes" (and top mid abs bot base own))
    (check "align=top sits at the top of the line"
           (and top (~ (closure.engine:box-y top) 0d0 1d0)))
    (check "align=middle centers the image on the baseline"
           (and mid abs top
                (> (closure.engine:box-y mid) (closure.engine:box-y top))
                (~ (- (closure.engine:box-y mid) (closure.engine:box-y abs)) 4d0 1d0)))
    (check "align=absmiddle sits higher than align=middle"
           (and abs mid (< (closure.engine:box-y abs) (closure.engine:box-y mid))))
    (check "align=absbottom sits lower than align=bottom"
           (and bot base (> (+ (closure.engine:box-y bot) (closure.engine:box-height bot))
                            (+ (closure.engine:box-y base) (closure.engine:box-height base)))))
    (check "an author vertical-align wins over align"
           (and own (~ (closure.engine:box-y own) (closure.engine:box-y top) 1d0)))))

(defun test-frameborder ()
  (let* ((root (closure.engine:layout-html
                "<iframe id='z' frameborder='0'></iframe>
                 <iframe id='n' frameborder='no'></iframe>
                 <iframe id='o' frameborder='1'></iframe>
                 <iframe id='d'></iframe>
                 <iframe id='a' frameborder='0' style='border:3px solid red'></iframe>"
                :width 800 :height 200
                :stylesheet "body{margin:0}"))
         (z (closure.engine:find-box root "z"))
         (n (closure.engine:find-box root "n"))
         (o (closure.engine:find-box root "o"))
         (d (closure.engine:find-box root "d"))
         (a (closure.engine:find-box root "a")))
    (check "frameborder boxes" (and z n o d a))
    (check "frameborder=0 drops the border"
           (and z (~ (closure.engine:box-width z) 300d0)
                (~ (closure.engine:box-height z) 150d0)))
    (check "frameborder=no drops the border"
           (and n (~ (closure.engine:box-width n) 300d0)
                (~ (closure.engine:box-height n) 150d0)))
    (check "frameborder=1 keeps the 2px border"
           (and o (~ (closure.engine:box-width o) 304d0)
                (~ (closure.engine:box-height o) 154d0)))
    (check "an iframe without frameborder keeps the 2px border"
           (and d (~ (closure.engine:box-width d) 304d0)
                (~ (closure.engine:box-height d) 154d0)))
    (check "an author border wins over frameborder"
           (and a (~ (closure.engine:box-width a) 306d0)
                (~ (closure.engine:box-height a) 156d0)))))

(defun test-align-hr-legend ()
  (let* ((root (closure.engine:layout-html
                "<hr id='r' align='right' width='80'>
                 <hr id='c' align='center' width='80'>
                 <hr id='l' align='left' width='80'>
                 <hr id='a' align='right' width='80' style='margin-left:10px'>
                 <fieldset id='fr'><legend id='lr' align='right'>Legend</legend>Field</fieldset>
                 <fieldset id='fc'><legend id='lc' align='center'>Legend</legend>Field</fieldset>
                 <fieldset id='fl'><legend id='ll' align='left'>Legend</legend>Field</fieldset>
                 <fieldset><legend id='la' align='right' style='text-align:left'>Legend</legend>Field</fieldset>"
                :width 400 :height 300
                :stylesheet "body{margin:0}"))
         (right (closure.engine:find-box root "r"))
         (center (closure.engine:find-box root "c"))
         (left (closure.engine:find-box root "l"))
         (author (closure.engine:find-box root "a"))
         (lr (closure.engine:find-box root "lr"))
         (lc (closure.engine:find-box root "lc"))
         (ll (closure.engine:find-box root "ll"))
         (la (closure.engine:find-box root "la"))
         (fr (closure.engine:find-box root "fr")))
    (check "hr and legend align boxes" (and right center left author lr lc ll la fr))
    (check "hr align=right sits on the right"
           (and right (> (closure.engine:box-x right) 250d0)))
    (check "hr align=center sits in the middle"
           (and center (> (closure.engine:box-x center) 100d0)
                (< (closure.engine:box-x center) 220d0)))
    (check "hr align=left stays at the start"
           (and left (< (closure.engine:box-x left) 4d0)))
    (check "an author margin wins over hr align"
           (and author (~ (closure.engine:box-x author) 10d0 1d0)))
    (check "legend align=right sits on the right of the fieldset"
           (and lr fr (> (closure.engine:box-x lr)
                         (+ (closure.engine:box-x fr)
                            (/ (closure.engine:box-width fr) 2d0)))))
    (check "legend align=center sits in the middle"
           (and lc (> (closure.engine:box-x lc) 120d0)
                (< (closure.engine:box-x lc) 260d0)))
    (check "legend align=left stays at the start"
           (and ll (< (closure.engine:box-x ll) 30d0)))
    (check "an author text-align wins over legend align"
           (and la (< (closure.engine:box-x la) 30d0)))))

(defun test-body-margin ()
  (labels ((margins (html)
             (let* ((root (closure.engine:layout-html html :width 400 :height 80
                                                     :stylesheet "p{margin:0}"))
                    (box (closure.engine:find-box root "b"))
                    (st (and box (closure.engine::box-style box))))
               (and st
                    (list (closure.engine::computed-mt st)
                          (closure.engine::computed-mr st)
                          (closure.engine::computed-mb st)
                          (closure.engine::computed-ml st))))))
    (let ((sides (margins "<body id='b' leftmargin='30' topmargin='12'><p>Hi</p></body>"))
          (frame (margins "<body id='b' marginwidth='40' marginheight='18'><p>Hi</p></body>"))
          (both (margins "<body id='b' leftmargin='30' topmargin='12' marginwidth='10' marginheight='4'><p>Hi</p></body>"))
          (author (margins "<body id='b' leftmargin='30' style='margin-left:2px'><p>Hi</p></body>")))
      (check "body margin boxes" (and sides frame both author))
      (check "leftmargin and topmargin set both sides"
             (and (~ (fourth sides) 30d0) (~ (second sides) 30d0)
                  (~ (first sides) 12d0) (~ (third sides) 12d0)))
      (check "marginwidth and marginheight set both sides"
             (and (~ (fourth frame) 40d0) (~ (second frame) 40d0)
                  (~ (first frame) 18d0) (~ (third frame) 18d0)))
      (check "marginwidth wins over leftmargin"
             (and (~ (fourth both) 10d0) (~ (first both) 4d0)))
      (check "an author margin wins on that side"
             (and (~ (fourth author) 2d0) (~ (second author) 30d0))))))

(defun test-table-background ()
  (let* ((html "<table id='t' background='square.png'>
                  <tr id='r' background='square.png'>
                    <td id='c' background='square.png'>A</td>
                    <th id='h' background='square.png'>H</th>
                    <td id='a' background='square.png' style='background-image:none'>x</td>
                  </tr>
                </table>
                <div id='d' background='square.png'>no</div>")
         (root (closure.engine:layout-html html :width 300 :height 80
                                          :stylesheet "body{margin:0}"))
         (names '("t" "r" "c" "h")))
    (labels ((image (id)
               (let ((box (closure.engine:find-box root id)))
                 (and box (closure.engine::computed-background-image
                           (closure.engine::box-style box))))))
      (check "table background boxes"
             (every (lambda (id) (closure.engine:find-box root id))
                    (append names '("a" "d"))))
      (check "background tiles a table, row, cell, and header"
             (every (lambda (id)
                      (let ((img (image id)))
                        (and (stringp img)
                             (search "square.png" img :test #'char-equal))))
                    names))
      (check "a div ignores background"
             (let ((img (image "d")))
               (or (null img) (eq img :none))))
      (check "an author image wins over the background attribute"
             (eq (image "a") :none)))))

(defun test-body-presentational ()
  (let* ((html "<body id='bd' text='red' link='#0a0' background='square.png' bgcolor='#eee'>
                  <p id='p'>Hello <a id='a' href='#'>link</a><a id='n'>x</a></p>
                  <p id='c' style='color:blue'>Blue</p>
                </body>")
         (root (closure.engine:layout-html html :width 300 :height 80
                                          :stylesheet "body{margin:0} a.win{color:blue}"))
         (styled (closure.engine:layout-html
                  "<body text='red'><a id='w' class='win' href='#'>x</a></body>"
                  :width 200 :height 40
                  :stylesheet "body{margin:0} a.win{color:blue}"))
         (body (closure.engine:find-box root "bd"))
         (p (closure.engine:find-box root "p"))
         (a (closure.engine:find-box root "a"))
         (n (closure.engine:find-box root "n"))
         (c (closure.engine:find-box root "c"))
         (w (closure.engine:find-box styled "w"))
         (bs (and body (closure.engine::box-style body)))
         (ps (and p (closure.engine::box-style p)))
         (as (and a (closure.engine::box-style a)))
         (ns (and n (closure.engine::box-style n)))
         (cs (and c (closure.engine::box-style c)))
         (ws (and w (closure.engine::box-style w))))
    (check "body presentational boxes" (and body p a n c w))
    (check "text sets the body color and it inherits"
           (and ps
                (~ (* (first (closure.engine::computed-color ps)) 255d0) 255d0 2d0)
                (~ (* (second (closure.engine::computed-color ps)) 255d0) 0d0 2d0)))
    (check "link colors an anchor with an href"
           (and as
                (~ (* (second (closure.engine::computed-color as)) 255d0) 170d0 2d0)
                (< (* (first (closure.engine::computed-color as)) 255d0) 20d0)))
    (check "an anchor without an href keeps the text color"
           (and ns
                (~ (* (first (closure.engine::computed-color ns)) 255d0) 255d0 2d0)))
    (check "background tiles the named image"
           (and bs
                (search "square.png"
                        (or (closure.engine::computed-background-image bs) "")
                        :test #'char-equal)))
    (check "bgcolor still paints the body"
           (and bs
                (~ (* (first (closure.engine::computed-background bs)) 255d0) 238d0 2d0)))
    (check "an author color wins over text and link"
           (and cs ws
                (> (* (third (closure.engine::computed-color cs)) 255d0) 200d0)
                (> (* (third (closure.engine::computed-color ws)) 255d0) 200d0)))))

(defun test-disclosure-open ()
  (let ((path "/tmp/closure-engine-disclosure-open.png"))
    (closure.engine:render-html
     "<details open><summary>Open</summary>Shown</details>"
     :width 200 :height 40
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 9 4)
      (check "an open triangle reaches Chromium's right edge"
             (and (< r 40) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb path 5 12)
      (check "the open triangle tip sits on Chromium's row"
             (and (< r 160) (< g 160) (< b 160))))
    (multiple-value-bind (r g b) (png-rgb path 14 4)
      (check "the open triangle stops before the label"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-dotted-underline ()
  (let* ((path "/tmp/closure-engine-dotted.png")
         (root (closure.engine:render-html
                "<abbr id='a' title='abbreviation'>abcd</abbr>"
                :width 120 :height 40
                :stylesheet "body{margin:0}"
                :output path))
         (box (closure.engine:find-box root "a"))
         (hit nil))
    (check "dotted abbr" box)
    (when box
      (loop for y from (round (closure.engine:box-y box))
              to (round (+ (closure.engine:box-y box)
                           (closure.engine:box-height box)
                           4d0))
            do (let ((bits (loop for x from (round (closure.engine:box-x box))
                                 below (round (+ (closure.engine:box-x box) 16d0))
                                 collect (multiple-value-bind (r g b) (png-rgb path x y)
                                           (< (+ r g b) 200)))))
                 (when (and (nth 0 bits) (nth 1 bits)
                            (not (nth 2 bits)) (not (nth 3 bits))
                            (nth 4 bits) (nth 5 bits))
                   (setf hit t)))))
    (check "an abbr title is a 2px dotted underline" hit)))

(defun test-optgroup-list ()
  (let* ((path "/tmp/closure-engine-optgroup.png")
         (root (closure.engine:render-html
                "<select id='s' size='6'><option>One</option><optgroup label='Group'><option>Blue</option><option selected>Red</option></optgroup><optgroup label='More' disabled><option>Gold</option></optgroup></select>"
                :width 160 :height 140
                :stylesheet "body{margin:0}"
                :output path))
         (box (closure.engine:find-box root "s")))
    (check "optgroup list" box)
    (labels ((dark (x0 x1 y0 y1)
               (loop for y from y0 to y1
                     thereis (loop for x from x0 to x1
                                   thereis (multiple-value-bind (r g b) (png-rgb path x y)
                                             (< (+ r g b) 180)))))
             (faded (x0 x1 y0 y1)
               (loop for y from y0 to y1
                     thereis (loop for x from x0 to x1
                                   thereis (multiple-value-bind (r g b) (png-rgb path x y)
                                             (and (< (abs (- r 118)) 24)
                                                  (< (abs (- g 118)) 24)
                                                  (< (abs (- b 118)) 24)))))))
      (let* ((x (round (closure.engine:box-x box)))
             (y (round (closure.engine:box-y box))))
        (check "a group label sits on the left"
               (dark (+ x 4) (+ x 16) (+ y 20) (+ y 32)))
        (check "an option inside a group is indented"
               (and (not (dark (+ x 4) (+ x 16) (+ y 36) (+ y 48)))
                    (dark (+ x 20) (+ x 50) (+ y 36) (+ y 48))))
        (check "a disabled group label is gray"
               (faded (+ x 4) (+ x 40) (+ y 70) (+ y 82)))
        (multiple-value-bind (r g b)
            (png-rgb path (+ x 8) (+ y 60))
          (check "the selected option in a group is gray"
                 (and (< (abs (- r 206)) 16)
                      (< (abs (- g 206)) 16)
                      (< (abs (- b 206)) 16))))))))

(defun test-fieldset-disabled ()
  (let* ((html "<fieldset disabled>
                  <legend><button id='lb'>OK</button></legend>
                  <button id='b'>OK</button>
                  <input id='i' value='Hi'>
                  <input id='a' value='Hi' style='color:#c00'>
                </fieldset>
                <fieldset><input id='n' value='Hi'></fieldset>")
         (root (closure.engine:layout-html html :width 400 :height 160
                                          :stylesheet "body{margin:0}"))
         (lb (closure.engine:find-box root "lb"))
         (b (closure.engine:find-box root "b"))
         (i (closure.engine:find-box root "i"))
         (a (closure.engine:find-box root "a"))
         (n (closure.engine:find-box root "n")))
    (check "fieldset disabled boxes" (and lb b i a n))
    (check "a control in a disabled fieldset fades like a disabled field"
           (and i
                (~ (* (first (closure.engine::computed-color
                              (closure.engine::box-style i)))
                      255d0)
                   84d0 2d0)
                (< (fourth (closure.engine::computed-background
                            (closure.engine::box-style i)))
                   0.5d0)))
    (check "a button in a disabled fieldset fades"
           (and b
                (< (fourth (closure.engine::computed-color
                            (closure.engine::box-style b)))
                   0.5d0)))
    (check "a button in the legend stays enabled"
           (and lb
                (> (fourth (closure.engine::computed-color
                            (closure.engine::box-style lb)))
                   0.9d0)))
    (check "a field outside the disabled fieldset stays dark"
           (and n
                (< (* (first (closure.engine::computed-color
                              (closure.engine::box-style n)))
                      255d0)
                   20d0)))
    (check "an author color wins inside a disabled fieldset"
           (and a
                (> (first (closure.engine::computed-color
                           (closure.engine::box-style a)))
                   0.7d0)))))

(defun test-progress-indeterminate ()
  (let* ((html "<progress id='i'></progress>
                <progress id='z' value='0'></progress>
                <progress id='h' value='0.5'></progress>")
         (path "/tmp/closure-engine-indet.png")
         (root (closure.engine:render-html html :width 200 :height 80
                                          :stylesheet "body{margin:0} progress{display:block}"
                                          :output path)))
    (labels ((at (id dx)
               (let ((box (closure.engine:find-box root id)))
                 (and box
                      (multiple-value-list
                       (png-rgb path
                                (round (+ (closure.engine:box-x box) dx))
                                (round (+ (closure.engine:box-y box) 8d0))))))))
      (destructuring-bind (ir ig ib) (at "i" 16d0)
        (declare (ignore ig))
        (destructuring-bind (er eg eb) (at "i" 80d0)
          (destructuring-bind (zr zg zb) (at "z" 16d0)
            (destructuring-bind (hr hg hb) (at "h" 16d0)
              (declare (ignore hg))
              (check "progress states" (and ir er zr hr))
              (check "an indeterminate progress paints a short blue bar"
                     (and (< ir 40) (> ib 200)))
              (check "the rest of an indeterminate progress stays gray"
                     (and (> er 200) (> eg 200) (> eb 200) (< er 250)))
              (check "a progress at zero stays empty"
                     (and (> zr 200) (> zg 200) (> zb 200)))
              (check "a progress with a value still fills from the left"
                     (and (< hr 40) (> hb 200))))))))))

(defun test-progress-fallback ()
  (let* ((html "<progress id='p' value='0'><span id='f'>secret</span></progress>
                <progress id='over' value='5' max='2'></progress>
                <progress id='full' value='1'></progress>
                <progress id='bad' value='0.5' max='0'></progress>
                <progress id='half' value='0.5'></progress>")
         (path "/tmp/closure-engine-progress-fallback.png")
         (root (closure.engine:render-html html :width 200 :height 100
                                          :stylesheet "body{margin:0} progress{display:block}"
                                          :output path)))
    (check "progress fallback stays in the DOM without creating a box"
           (and (closure.engine:find-box root "p")
                (null (closure.engine:find-box root "f"))
                (equal "secret" (closure.engine::dom-text-content
                                 (closure.engine::box-element
                                  (closure.engine:find-box root "p"))))))
    (labels ((at (id dx)
               (let ((box (closure.engine:find-box root id)))
                 (and box
                      (multiple-value-list
                       (png-rgb path
                                (round (+ (closure.engine:box-x box) dx))
                                (round (+ (closure.engine:box-y box) 8d0))))))))
      (destructuring-bind (or og ob) (at "over" 80d0)
        (declare (ignore og))
        (destructuring-bind (fr fg fb) (at "full" 80d0)
          (declare (ignore fg))
          (destructuring-bind (br bg bb) (at "bad" 16d0)
            (declare (ignore bg))
            (destructuring-bind (hr hg hb) (at "half" 16d0)
              (declare (ignore hg))
              (destructuring-bind (er eg eb) (at "bad" 120d0)
                (check "progress clamp states" (and or fr br hr er))
                (check "a progress value above max fills the track"
                       (and (< or 40) (> ob 200) (< fr 40) (> fb 200)))
                (check "a progress max of zero uses the default maximum"
                       (and (< br 40) (> bb 200) (< hr 40) (> hb 200)
                            (> er 200) (> eg 200) (> eb 200) (< er 250)))))))))))

(defun test-canvas-fallback ()
  (let* ((root (closure.engine:layout-html
                "<canvas id='chart'><button id='fallback'>Data</button></canvas>
                 <canvas style='display:contents'><button id='flat'>Data</button></canvas>
                 <button id='after'>Next</button>"))
         (chart (closure.engine:find-box root "chart")))
    (check "inline canvas fallback remains in the DOM without creating a box"
           (and chart
                (equal "Data" (closure.engine::dom-text-content (closure.engine::box-element chart)))
                (null (closure.engine:find-box root "fallback"))))
    (check "display:contents does not expose canvas fallback or hide following siblings"
           (and (null (closure.engine:find-box root "flat"))
                (closure.engine:find-box root "after")))))

(defun test-canvas-size ()
  (let* ((root (closure.engine:layout-html
                "<canvas id='c' width='40' height='20'></canvas>
                 <video id='v' width='80' height='30'></video>
                 <canvas id='d'></canvas>
                 <canvas id='a' width='40' height='20' style='width:10px;height:12px'></canvas>"
                :width 400 :height 500
                :stylesheet "body{margin:0} canvas,video{display:block}"))
         (c (closure.engine:find-box root "c"))
         (v (closure.engine:find-box root "v"))
         (d (closure.engine:find-box root "d"))
         (a (closure.engine:find-box root "a")))
    (check "canvas and video sizes" (and c v d a))
    (check "a canvas width and height are its border box"
           (and c (~ (closure.engine:box-width c) 40d0)
                (~ (closure.engine:box-height c) 20d0)))
    (check "a video width and height are its border box"
           (and v (~ (closure.engine:box-width v) 80d0)
                (~ (closure.engine:box-height v) 30d0)))
    (check "a canvas with no size stays 300 by 150"
           (and d (~ (closure.engine:box-width d) 300d0)
                (~ (closure.engine:box-height d) 150d0)))
    (check "an author size wins over the canvas attribute"
           (and a (~ (closure.engine:box-width a) 10d0)
                (~ (closure.engine:box-height a) 12d0)))))

(defun test-meter-color ()
  (let* ((html "<meter id='g' value='0.8' low='0.2' high='0.8' optimum='0.9'></meter>
                <meter id='y' value='0.5' low='0.2' high='0.8' optimum='0.9'></meter>
                <meter id='r' value='0.1' low='0.2' high='0.8' optimum='0.9'></meter>
                <meter id='p' value='0.5'></meter>")
         (path "/tmp/closure-engine-meter.png")
         (root (closure.engine:render-html html :width 120 :height 120
                                          :stylesheet "body{margin:0} meter{display:block}"
                                          :output path)))
    (labels ((at (id)
               (let ((box (closure.engine:find-box root id)))
                 (and box
                      (multiple-value-list
                       (png-rgb path
                                (round (+ (closure.engine:box-x box) 4d0))
                                (round (+ (closure.engine:box-y box)
                                          (/ (closure.engine:box-height box) 2d0)))))))))
      (destructuring-bind (gr gg gb) (at "g")
        (destructuring-bind (yr yg yb) (at "y")
          (destructuring-bind (rr rg rb) (at "r")
            (destructuring-bind (pr pg pb) (at "p")
              (check "meter colors" (and gr yr rr pr))
              (check "a value on the optimum side is green"
                     (and (< gr 40) (> gg 100) (< gb 40)))
              (check "a value between low and high is yellow"
                     (and (> yr 200) (> yg 150) (< yb 40)))
              (check "a value on the far side is red"
                     (and (> rr 180) (< rg 80) (< rb 40)))
              (check "a meter without bounds stays green"
                     (and (< pr 40) (> pg 100) (< pb 40))))))))))

(defun test-meter-fallback ()
  (let* ((html "<meter id='m' min='10' max='20' value='15'><span id='f'>secret</span></meter>
                <meter id='half' value='0.5'></meter>
                <meter id='under' min='10' max='20' value='0'></meter>
                <meter id='empty' min='10' max='20' value='10'></meter>
                <meter id='over' min='10' max='20' value='30'></meter>
                <meter id='full' min='10' max='20' value='20'></meter>
                <meter id='lowopt' value='0.1' low='0.2' high='0.8' optimum='0.1'></meter>
                <meter id='midopt' value='0.5' low='0.2' high='0.8' optimum='0.1'></meter>
                <meter id='faropt' value='0.9' low='0.2' high='0.8' optimum='0.1'></meter>")
         (path "/tmp/closure-engine-meter-fallback.png")
         (root (closure.engine:render-html html :width 120 :height 180
                                          :stylesheet "body{margin:0} meter{display:block}"
                                          :output path)))
    (check "meter fallback stays in the DOM without creating a box"
           (and (closure.engine:find-box root "m")
                (null (closure.engine:find-box root "f"))
                (equal "secret" (closure.engine::dom-text-content
                                 (closure.engine::box-element
                                  (closure.engine:find-box root "m"))))))
    (labels ((at (id dx)
               (let ((box (closure.engine:find-box root id)))
                 (and box
                      (multiple-value-list
                       (png-rgb path
                                (round (+ (closure.engine:box-x box) dx))
                                (round (+ (closure.engine:box-y box)
                                          (/ (closure.engine:box-height box) 2d0)))))))))
      (destructuring-bind (mr mg mb) (at "m" 16d0)
        (destructuring-bind (hr hg hb) (at "half" 16d0)
          (destructuring-bind (ur ug ub) (at "under" 16d0)
            (destructuring-bind (er eg eb) (at "empty" 16d0)
              (destructuring-bind (or og ob) (at "over" 60d0)
                (destructuring-bind (fr fg fb) (at "full" 60d0)
                  (destructuring-bind (lr lg lb) (at "lowopt" 4d0)
                    (destructuring-bind (yr yg yb) (at "midopt" 16d0)
                      (destructuring-bind (ar ag ab) (at "faropt" 16d0)
                        (check "meter clamp and fallback paints" (and mr hr ur er or fr lr yr ar))
                        (check "a ranged meter fills the same half as value 0.5"
                               (and (< mr 40) (> mg 80) (< mb 40)
                                    (< hr 40) (> hg 80) (< hb 40)))
                        (check "a meter value below min stays empty"
                               (and (> ur 200) (> ug 200) (> ub 200)
                                    (> er 200) (> eg 200) (> eb 200)))
                        (check "a meter value above max fills the track"
                               (and (< or 40) (> og 80) (< ob 40)
                                    (< fr 40) (> fg 80) (< fb 40)))
                        (check "an optimum below low is green, yellow, then red"
                               (and (< lr 40) (> lg 80) (< lb 40)
                                    (> yr 200) (> yg 150) (< yb 40)
                                    (> ar 180) (< ag 80) (< ab 40)))))))))))))))

(defun test-textarea-wrap ()
  (let* ((html "<textarea id='off' wrap='off' cols='8'>one two three</textarea>
                <textarea id='soft' wrap='soft' cols='8'>one two three</textarea>
                <textarea id='css' wrap='off' style='white-space:pre-wrap' cols='8'>one two three</textarea>")
         (path "/tmp/closure-engine-textarea-wrap.png")
         (root (closure.engine:render-html html :width 400 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (off (closure.engine:find-box root "off"))
         (soft (closure.engine:find-box root "soft"))
         (css (closure.engine:find-box root "css")))
    (labels ((ink-low (box)
               (when box
                 (let ((x0 (round (+ (closure.engine:box-x box) 6d0)))
                       (y0 (round (+ (closure.engine:box-y box)
                                     (* (closure.engine:box-height box) 0.55d0))))
                       (y1 (round (+ (closure.engine:box-y box)
                                     (closure.engine:box-height box) -8d0))))
                   (loop for y from y0 to y1
                         thereis (loop for x from x0 to (+ x0 30)
                                       thereis (multiple-value-bind (r g b)
                                                   (png-rgb path x y)
                                                 (< (+ r g b) 200))))))))
      (check "wrap boxes" (and off soft css))
      (check "wrap=off keeps the text on one line"
             (and off
                  (eq (closure.engine::computed-white-space (closure.engine::box-style off)) :pre)
                  (not (ink-low off))))
      (check "wrap=soft breaks onto the next line"
             (and soft
                  (eq (closure.engine::computed-white-space (closure.engine::box-style soft)) :pre-wrap)
                  (ink-low soft)))
      (check "an author white-space wins over wrap"
             (and css
                  (eq (closure.engine::computed-white-space (closure.engine::box-style css)) :pre-wrap))))))

(defun test-input-size ()
  (let* ((html "<input id='d' value='Hi'>
                <input id='a' size='10' value='Hi'>
                <input id='b' size='40' value='Hi'>
                <input id='c' size='10' style='width:80px' value='Hi'>
                <input id='s' type='submit' size='10' value='Go'>")
         (root (closure.engine:layout-html html :width 800 :stylesheet "body{margin:0}"))
         (d (closure.engine:find-box root "d"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (s (closure.engine:find-box root "s")))
    (check "sized inputs" (and d a b c s))
    (check "the default field stays 177 wide"
           (and d (~ (closure.engine:box-width d) 177d0)))
    (check "size sets the field width in characters"
           (and a b
                (~ (closure.engine:box-width a) 97d0 6d0)
                (> (closure.engine:box-width b) (+ (closure.engine:box-width a) 150d0))
                (~ (closure.engine:box-height a) 21d0)))
    (check "an author width wins over size"
           (and c (~ (closure.engine:box-width c) 80d0)))
    (check "size does not widen a submit button"
           (and s (< (closure.engine:box-width s) 80d0)))))

(defun test-textarea-size ()
  (let* ((html "<textarea id='d'></textarea>
                <textarea id='a' cols='40' rows='4'></textarea>
                <textarea id='b' cols='10' rows='2'></textarea>
                <textarea id='c' cols='40' rows='4' style='width:80px;height:30px'></textarea>")
         (root (closure.engine:layout-html html :width 600 :stylesheet "body{margin:0}"))
         (d (closure.engine:find-box root "d"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c")))
    (check "sized textareas" (and d a b c))
    (check "the default textarea is 181 by 40"
           (and d (~ (closure.engine:box-width d) 181d0)
                (~ (closure.engine:box-height d) 40d0)))
    (check "cols and rows grow the textarea"
           (and a b
                (> (closure.engine:box-width a) (+ (closure.engine:box-width b) 100d0))
                (> (closure.engine:box-height a) (+ (closure.engine:box-height b) 20d0))
                (~ (closure.engine:box-width b) 101d0 4d0)
                (~ (closure.engine:box-height a) 74d0 4d0)))
    (check "an author size wins over cols and rows"
           (and c (~ (closure.engine:box-width c) 86d0)
                (~ (closure.engine:box-height c) 36d0)))))

(defun test-placeholder ()
  (let* ((html "<input id='a' placeholder='Name'><input id='b' placeholder='Name' value='Hi'><textarea id='c' placeholder='Note'></textarea>")
         (path "/tmp/closure-engine-placeholder.png")
         (root (closure.engine:render-html html :width 500 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path)))
    (labels ((gray-ink (box)
               (when box
                 (loop for y from (round (+ (closure.engine:box-y box) 2d0))
                         below (round (+ (closure.engine:box-y box)
                                         (closure.engine:box-height box) -2d0))
                       thereis
                       (loop for x from (round (+ (closure.engine:box-x box) 2d0))
                               below (round (+ (closure.engine:box-x box) 50d0))
                             thereis
                             (multiple-value-bind (r g b)
                                 (png-rgb path x y)
                               (and (< (abs (- r 117)) 25)
                                    (< (abs (- g 117)) 25)
                                    (< (abs (- b 117)) 25)))))))
             (dark-ink (box)
               (when box
                 (loop for y from (round (+ (closure.engine:box-y box) 2d0))
                         below (round (+ (closure.engine:box-y box)
                                         (closure.engine:box-height box) -2d0))
                       thereis
                       (loop for x from (round (+ (closure.engine:box-x box) 2d0))
                               below (round (+ (closure.engine:box-x box) 40d0))
                             thereis
                             (multiple-value-bind (r g b)
                                 (png-rgb path x y)
                               (< (+ r g b) 80)))))))
      (let ((a (closure.engine:find-box root "a"))
            (b (closure.engine:find-box root "b"))
            (c (closure.engine:find-box root "c")))
        (check "placeholder fields" (and a b c))
        (check "an empty field paints its placeholder gray"
               (gray-ink a))
        (check "a value stays darker than the placeholder"
               (dark-ink b))
        (check "an empty textarea paints its placeholder gray"
               (gray-ink c))))))

(defun test-number-placeholder-align ()
  (let* ((html "<input id='n' type='number' placeholder='0' style='color:black;text-align:right'>
                <style>input::placeholder{color:inherit;opacity:1}</style>
                <input id='v' type='number' value='0' style='color:black;text-align:right'>
                <input id='l' type='number' placeholder='0' style='color:black'>
                <input id='c' placeholder='Hi' style='color:black;text-align:center;width:160px'>
                <input id='r' placeholder='Hint' style='color:black'>
                <style>#r::placeholder{color:#c00;opacity:1}</style>")
         (path "/tmp/closure-engine-number-placeholder-align.png")
         (root (closure.engine:render-html html :width 220 :height 160
                                          :stylesheet "body{margin:0}"
                                          :output path)))
    (labels ((ink-span (box pred)
               (when box
                 (let ((minx nil) (maxx nil))
                   (loop for y from (round (+ (closure.engine:box-y box) 2d0))
                           below (round (+ (closure.engine:box-y box)
                                           (closure.engine:box-height box) -2d0))
                         do (loop for x from (round (+ (closure.engine:box-x box) 2d0))
                                    below (round (+ (closure.engine:box-x box)
                                                    (closure.engine:box-width box) -2d0))
                                  do (multiple-value-bind (r g b)
                                         (png-rgb path x y)
                                       (when (funcall pred r g b)
                                         (setf minx (if minx (min minx x) x)
                                               maxx (if maxx (max maxx x) x))))))
                   (when minx (list minx maxx)))))
             (dark (r g b) (< (+ r g b) 80))
             (ink (r g b) (< (+ r g b) 700))
             (red (r g b) (and (> r 160) (< g 80) (< b 80))))
      (let* ((n (closure.engine:find-box root "n"))
             (v (closure.engine:find-box root "v"))
             (l (closure.engine:find-box root "l"))
             (c (closure.engine:find-box root "c"))
             (r (closure.engine:find-box root "r"))
             (ns (ink-span n #'dark))
             (vs (ink-span v #'dark))
             (ls (ink-span l #'dark))
             (cs (ink-span c #'ink))
             (rs (ink-span r #'red))
             (mid (lambda (box) (+ (closure.engine:box-x box)
                                   (/ (closure.engine:box-width box) 2d0)))))
        (check "aligned number fields" (and n v l c r ns vs ls cs rs))
        (check "a right-aligned number placeholder sits on the right"
               (and ns (> (first ns) (funcall mid n))))
        (check "a right-aligned number value sits on the right"
               (and vs (> (first vs) (funcall mid v))))
        (check "a start-aligned number placeholder stays on the left"
               (and ls (< (second ls) (funcall mid l))))
        (check "a centered text placeholder sits near the middle"
               (and cs
                    (< (first cs) (funcall mid c))
                    (> (second cs) (funcall mid c))))
        (check "an author ::placeholder color paints the hint"
               (and rs (< (second rs) (funcall mid r)))))))
  (let* ((root (closure.engine:layout-html
                "<input id='auto' dir='auto' value='אבג'><style>#ph::placeholder{direction:rtl}</style><input id='ph' placeholder='Hint'>"
                :width 200 :height 40))
         (auto (closure.engine:find-box root "auto"))
         (ph (closure.engine:find-box root "ph")))
    (check "dir=auto on an input follows the first strong character of its value"
           (and auto
                (eq (closure.engine::computed-direction (closure.engine::box-style auto)) :rtl)))
    (check "::placeholder cannot change the field direction"
           (and ph
                (eq (closure.engine::computed-direction
                     (closure.engine::dom-element-placeholder-style
                      (closure.engine::box-element ph)))
                    :ltr)))))

(defun test-disabled ()
  (let* ((html "<button id='a' disabled>OK</button><button id='b'>OK</button><input id='c' disabled value='Hi'><input id='d' disabled value='Hi' style='color:#c00'>")
         (path "/tmp/closure-engine-disabled.png")
         (root (closure.engine:render-html html :width 400 :height 40
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (as (and a (closure.engine::box-style a)))
         (cs (and c (closure.engine::box-style c)))
         (ds (and d (closure.engine::box-style d))))
    (check "disabled controls" (and a b c d as cs ds))
    (check "a disabled button fades its text and face"
           (and as
                (< (fourth (closure.engine::computed-color as)) 0.5d0)
                (< (fourth (closure.engine::computed-background as)) 0.5d0)))
    (check "a disabled field uses gray text and a faded background"
           (and cs
                (~ (* (first (closure.engine::computed-color cs)) 255d0) 84d0 2d0)
                (< (fourth (closure.engine::computed-background cs)) 0.5d0)))
    (check "an author color wins on a disabled field"
           (and ds (> (first (closure.engine::computed-color ds)) 0.7d0)))
    (let ((x (round (+ (closure.engine:box-x c) 60d0)))
          (y (round (+ (closure.engine:box-y c) 10d0))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the disabled field is the faded gray"
               (and (< r 254) (> r 240)
                    (< g 254) (> g 240)
                    (< b 254) (> b 240)))))))

(defun test-dir-attr ()
  (let* ((html "<div id='box' dir='rtl' style='width:200px'><span id='a'>One</span> <span id='b'>Two</span></div>
                <div dir='ltr' style='width:200px'><span id='c'>One</span></div>
                <div dir='rtl' style='direction:ltr;width:200px'><span id='e'>One</span></div>")
         (root (closure.engine:layout-html html :width 300 :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "box"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (e (closure.engine:find-box root "e")))
    (check "direction boxes" (and box a b c e))
    (check "dir=rtl places the line on the right, still in source order"
           (and a b
                (eq (closure.engine::computed-direction (closure.engine::box-style box)) :rtl)
                (> (closure.engine:box-x a) 100d0)
                (> (closure.engine:box-x b) (closure.engine:box-x a))
                (> (+ (closure.engine:box-x b) (closure.engine:box-width b)) 180d0)))
    (check "dir=ltr stays on the left"
           (and c (< (closure.engine:box-x c) 5d0)))
    (check "an author direction wins over dir"
           (and e (< (closure.engine:box-x e) 5d0)
                (eq (closure.engine::computed-direction (closure.engine::box-style e)) :ltr)))))

(defun test-bdi-direction ()
  (let* ((root (closure.engine:layout-html
                "<bdi id='outer'><bdi>A</bdi><span dir='ltr'>B</span><em>١٢ س</em> C</bdi>
                 <bdi id='fixed' dir='ltr'>س</bdi>"
                :width 300 :stylesheet "body > bdi { display:block }"))
         (outer (closure.engine:find-box root "outer"))
         (fixed (closure.engine:find-box root "fixed")))
    (check "bdi skips isolated text and finds the first strong letter inside em"
           (and outer (eq (closure.engine::computed-direction (closure.engine::box-style outer)) :rtl)))
    (check "an explicit dir overrides bdi's automatic direction"
           (and fixed (eq (closure.engine::computed-direction (closure.engine::box-style fixed)) :ltr))))
  (let* ((html "<div id='box' style='position:relative;width:100px;height:40px;background:red'>
                  <bdi id='auto' dir='foo' style='display:block;width:100px;height:40px'>
                    <span id='left' style='position:absolute;left:0;top:0;width:50px;height:40px;background:green'></span>
                    <span id='run' style='display:inline-block;width:50px;height:40px;background:green;color:green'>&#x05EA;</span>
                  </bdi>
                </div>")
         (out "/tmp/closure-engine-bdi-invalid.png")
         (root (closure.engine:render-html html :width 160 :height 60 :output out
                                          :stylesheet "body{margin:0}"))
         (auto (closure.engine:find-box root "auto"))
         (run (closure.engine:find-box root "run"))
         (text (labels ((walk (box)
                          (when box
                            (or (and (eq (closure.engine::box-kind box) :text)
                                     (string= (closure.engine::box-text box) "ת")
                                     box)
                                (some #'walk (closure.engine::box-children box))))))
                 (walk run))))
    (check "an invalid bdi dir follows the first strong character"
           (and auto run text
                (eq (closure.engine::computed-direction (closure.engine::box-style auto)) :rtl)
                (> (closure.engine:box-x run) 40d0)))
    (check "the rtl text run stays inside its span"
           (and text run
                (<= (+ (closure.engine:box-x text) (closure.engine:box-width text))
                    (+ (closure.engine:box-x run) (closure.engine:box-width run)))))
    (multiple-value-bind (r g b) (png-rgb out 100 8)
      (format t "~&  bdi edge pixel: ~D ~D ~D~%" r g b)
      (check "rtl text paint stays inside the bdi square"
             (and (> r 250) (> g 250) (> b 250))))))

(defun test-dir-auto-neutral ()
  (let* ((html "<div id='wrap' dir='rtl' style='width:200px'>
                  <p id='plain' dir='auto'>12.5%</p>
                  <p id='indic' dir='auto'>١٢٣</p>
                  <p id='empty' dir='auto'></p>
                </div>")
         (root (closure.engine:layout-html html :width 300
                                          :stylesheet "body,p{margin:0}"))
         (wrap (closure.engine:find-box root "wrap"))
         (plain (closure.engine:find-box root "plain"))
         (indic (closure.engine:find-box root "indic"))
         (empty (closure.engine:find-box root "empty"))
         (text-of (lambda (box)
                    (labels ((walk (node)
                               (when node
                                 (or (and (eq (closure.engine::box-kind node) :text)
                                          node)
                                     (some #'walk (closure.engine::box-children node))))))
                      (walk box))))
         (plain-text (and plain (funcall text-of plain)))
         (indic-text (and indic (funcall text-of indic))))
    (check "dir=auto boxes" (and wrap plain indic empty plain-text indic-text))
    (check "an rtl parent keeps its own direction"
           (eq (closure.engine::computed-direction (closure.engine::box-style wrap)) :rtl))
    (check "dir=auto with only digits and neutrals defaults to ltr"
           (and (eq (closure.engine::computed-direction (closure.engine::box-style plain)) :ltr)
                (< (closure.engine:box-x plain-text) 5d0)))
    (check "arabic-indic digits are not strong characters for dir=auto"
           (and (eq (closure.engine::computed-direction (closure.engine::box-style indic)) :ltr)
                (< (closure.engine:box-x indic-text) 5d0)))
    (check "an empty dir=auto element defaults to ltr"
           (eq (closure.engine::computed-direction (closure.engine::box-style empty)) :ltr))))

(defun test-dir-auto-isolate ()
  (labels ((line-text (box)
             (let ((parts nil))
               (labels ((walk (node)
                          (when node
                            (when (and (eq (closure.engine::box-kind node) :text)
                                       (plusp (length (or (closure.engine::box-text node) ""))))
                              (push (cons (closure.engine:box-x node)
                                          (closure.engine::box-text node))
                                    parts))
                            (dolist (child (closure.engine::box-children node))
                              (walk child)))))
                 (walk box))
               (apply #'concatenate 'string
                      (mapcar #'cdr (sort parts #'< :key #'car))))))
    (let* ((html "<div id='plain' style='width:400px'>&#x05D0; <span id='raw'>cd!</span> 4</div>
                  <div id='wrap' style='width:400px'>&#x05D0; <span id='auto' dir='auto'>cd!</span> 4</div>
                  <div id='rtl' dir='rtl' style='width:400px'>e <span id='heb' dir='auto'>&#x05D1;!</span> 5</div>")
           (root (closure.engine:layout-html html :width 480
                                            :stylesheet "body,div{margin:0}"))
           (doc (closure.engine::document-tree-root
                 (closure.engine::box-element root)))
           (plain (line-text (closure.engine:find-box root "plain")))
           (wrap (line-text (closure.engine:find-box root "wrap")))
           (rtl (line-text (closure.engine:find-box root "rtl")))
           (iso (closure.engine::find-element-by-id doc "auto"))
           (heb (closure.engine::find-element-by-id doc "heb"))
           (alef (code-char #x05d0))
           (bet (code-char #x05d1)))
      (check "dir=auto isolate boxes" (and (plusp (length plain))
                                          (plusp (length wrap))
                                          (plusp (length rtl))
                                          iso heb))
      (check "without isolation a latin run keeps the following number on the right"
             (< (position alef plain) (position #\4 plain)))
      (check "an isolated dir=auto span lets the number join the preceding rtl run"
             (and iso
                  (eq (closure.engine::computed-direction
                       (closure.engine::dom-element-style iso))
                      :ltr)
                  (< (position #\4 wrap) (position alef wrap))))
      (check "an rtl isolate stays a neutral between latin text and a number"
             (and heb
                  (eq (closure.engine::computed-direction
                       (closure.engine::dom-element-style heb))
                      :rtl)
                  (< (position #\e rtl) (position bet rtl))
                  (< (position bet rtl) (position #\5 rtl)))))))

(defun test-dir-isolate ()
  (labels ((line-text (box)
             (let ((parts nil))
               (labels ((walk (node)
                          (when node
                            (when (and (eq (closure.engine::box-kind node) :text)
                                       (plusp (length (or (closure.engine::box-text node) ""))))
                              (push (cons (closure.engine:box-x node)
                                          (closure.engine::box-text node))
                                    parts))
                            (dolist (child (closure.engine::box-children node))
                              (walk child)))))
                 (walk box))
               (apply #'concatenate 'string
                      (mapcar #'cdr (sort parts #'< :key #'car))))))
    (let* ((html "<div id='plain' style='width:400px'>&#x05D0; <span>cd</span> 4</div>
                  <div id='wrap' style='width:400px'>&#x05D0; <span id='rtl' dir='rtl'>cd</span> 4</div>
                  <div id='keep' dir='ltr' style='width:400px'><span id='heb' dir='rtl'>&#x05D0;</span> 3</div>
                  <div id='bad' style='width:400px'>&#x05D0; <span id='invalid' dir='sideways'>cd</span> 4</div>
                  <div id='over' style='width:400px'>&#x05D0; <span id='normal' dir='rtl' style='unicode-bidi:normal'>cd</span> 4</div>")
           (root (closure.engine:layout-html html :width 480
                                            :stylesheet "body,div{margin:0}"))
           (doc (closure.engine::document-tree-root
                 (closure.engine::box-element root)))
           (plain (line-text (closure.engine:find-box root "plain")))
           (wrap (line-text (closure.engine:find-box root "wrap")))
           (keep (line-text (closure.engine:find-box root "keep")))
           (bad (line-text (closure.engine:find-box root "bad")))
           (over (line-text (closure.engine:find-box root "over")))
           (rtl (closure.engine::find-element-by-id doc "rtl"))
           (heb (closure.engine::find-element-by-id doc "heb"))
           (invalid (closure.engine::find-element-by-id doc "invalid"))
           (normal (closure.engine::find-element-by-id doc "normal"))
           (alef (code-char #x05d0)))
      (check "dir isolate boxes" (and (plusp (length plain))
                                     (plusp (length wrap))
                                     (plusp (length keep))
                                     (plusp (length bad))
                                     (plusp (length over))
                                     rtl heb invalid normal))
      (check "without isolation a latin run keeps the following number after hebrew"
             (< (position alef plain) (position #\4 plain)))
      (check "an isolated dir=rtl span lets the number join the preceding rtl run"
             (and rtl
                  (eq (closure.engine::computed-unicode-bidi
                       (closure.engine::dom-element-style rtl))
                      :isolate)
                  (< (position #\4 wrap) (position alef wrap))))
      (check "an opposite-direction dir span stays isolated from a following number"
             (and heb
                  (eq (closure.engine::computed-direction
                       (closure.engine::dom-element-style heb))
                      :rtl)
                  (< (position alef keep) (position #\3 keep))))
      (check "an invalid dir value does not isolate"
             (and invalid
                  (not (eq (closure.engine::computed-unicode-bidi
                            (closure.engine::dom-element-style invalid))
                           :isolate))
                  (< (position alef bad) (position #\4 bad))))
      (check "author unicode-bidi normal wins over dir isolation"
             (and normal
                  (eq (closure.engine::computed-unicode-bidi
                       (closure.engine::dom-element-style normal))
                      :normal)
                  (< (position alef over) (position #\4 over)))))))

(defun test-dir-auto-pre-paragraph ()
  (labels ((line-pieces (pre)
             (let ((lines nil))
               (labels ((collect (node)
                          (when node
                            (if (eq (closure.engine::box-kind node) :line)
                                (push node lines)
                                (dolist (child (closure.engine::box-children node))
                                  (collect child))))))
                 (collect pre))
               (mapcar (lambda (line)
                         (let ((parts nil))
                           (labels ((walk (node)
                                      (when node
                                        (when (and (eq (closure.engine::box-kind node) :text)
                                                   (plusp (length (or (closure.engine::box-text node) ""))))
                                          (push (list (closure.engine:box-x node)
                                                      (closure.engine::box-text node)
                                                      (or (closure.engine::box-bidi-level node) 0))
                                                parts))
                                        (dolist (child (closure.engine::box-children node))
                                          (walk child)))))
                             (walk line))
                           (sort parts #'< :key #'car)))
                       (nreverse lines))))
           (line-with (lines text)
             (find-if (lambda (pieces)
                        (find text pieces :key #'cadr :test #'string=))
                      lines))
           (piece-level (pieces text)
             (third (find text pieces :key #'cadr :test #'string=))))
    (let* ((html "<pre id='auto' dir='auto' style='margin:0;text-align:left'>
&#x05D0;
...!
&#x05D0;
</pre>
                  <pre id='fixed' dir='rtl' style='margin:0;text-align:left'>
&#x05D0;
...!
&#x05D0;
</pre>
                  <pre id='later' dir='auto' style='margin:0;text-align:left'>abc
&#x05D1;&#x05D2;!
...!
</pre>")
           (root (closure.engine:layout-html html :width 400
                                            :stylesheet "body,pre{margin:0}"))
           (auto (closure.engine:find-box root "auto"))
           (fixed (closure.engine:find-box root "fixed"))
           (later (closure.engine:find-box root "later"))
           (auto-lines (and auto (line-pieces auto)))
           (fixed-lines (and fixed (line-pieces fixed)))
           (later-lines (and later (line-pieces later)))
           (auto-neutral (line-with auto-lines "...!"))
           (fixed-neutral (line-with fixed-lines "...!"))
           (later-neutral (line-with later-lines "...!"))
           (later-latin (line-with later-lines "abc"))
           (later-rtl (find-if (lambda (pieces)
                                 (find-if (lambda (piece)
                                            (find (code-char #x05d1) (cadr piece)))
                                          pieces))
                               later-lines)))
      (check "dir=auto pre boxes" (and auto fixed later auto-neutral fixed-neutral
                                      later-neutral later-latin later-rtl))
      (check "pre dir=auto uses plaintext and takes direction from the first strong letter"
             (and (eq (closure.engine::computed-unicode-bidi (closure.engine::box-style auto))
                      :plaintext)
                  (eq (closure.engine::computed-direction (closure.engine::box-style auto))
                      :rtl)))
      (check "a neutral paragraph between rtl lines stays ltr under dir=auto"
             (evenp (piece-level auto-neutral "...!")))
      (check "the same neutral line is rtl when the pre itself is rtl"
             (oddp (piece-level fixed-neutral "...!")))
      (check "a later rtl paragraph keeps its own direction when the pre is ltr"
             (and (eq (closure.engine::computed-direction (closure.engine::box-style later))
                      :ltr)
                  (evenp (piece-level later-latin "abc"))
                  (evenp (piece-level later-neutral "...!"))
                  (every (lambda (piece) (oddp (third piece))) later-rtl))))))

(defun test-dir-auto-textarea-paragraph ()
  (let* ((html "<textarea id='auto' dir='auto' wrap='off' rows='3' style='text-align:left;font:18px monospace;width:180px;height:70px'>abc
&#x05D0;&#x05D1;&#x05D2;!</textarea>
                <textarea id='rtl' dir='rtl' wrap='off' rows='3' style='text-align:left;font:18px monospace;width:180px;height:70px'>abc
&#x05D0;&#x05D1;&#x05D2;!</textarea>
                <textarea id='ltr' dir='ltr' wrap='off' rows='3' style='text-align:left;font:18px monospace;width:180px;height:70px'>abc
&#x05D0;&#x05D1;&#x05D2;!</textarea>")
         (path "/tmp/closure-engine-dir-auto-textarea.png")
         (root (closure.engine:render-html html :width 220 :height 260
                                          :stylesheet "body{margin:0;background:#fff} textarea{display:block}"
                                          :output path))
         (auto (closure.engine:find-box root "auto"))
         (rtl (closure.engine:find-box root "rtl"))
         (ltr (closure.engine:find-box root "ltr")))
    (labels ((ink-bits (box)
               (when box
                 (loop for y from (round (+ (closure.engine:box-y box) 3d0))
                         below (round (+ (closure.engine:box-y box)
                                         (closure.engine:box-height box) -3d0))
                       append (loop for x from (round (+ (closure.engine:box-x box) 3d0))
                                      below (round (+ (closure.engine:box-x box)
                                                      (closure.engine:box-width box) -3d0))
                                    collect (multiple-value-bind (r g b)
                                                (png-rgb path x y)
                                              (< (+ r g b) 400)))))))
      (check "dir=auto textarea boxes" (and auto rtl ltr))
      (check "a latin-first dir=auto textarea stays ltr plaintext"
             (and auto
                  (eq (closure.engine::computed-direction (closure.engine::box-style auto))
                      :ltr)
                  (eq (closure.engine::computed-unicode-bidi (closure.engine::box-style auto))
                      :plaintext)))
      (check "a later rtl paragraph in that textarea paints like dir=rtl"
             (equal (ink-bits auto) (ink-bits rtl)))
      (check "the same later paragraph is not painted as ltr"
             (not (equal (ink-bits auto) (ink-bits ltr)))))))

(defun test-hidden-attr ()
  (let* ((html "<p id='a' hidden>secret</p><p id='b'>shown</p><span id='d' hidden>xxxx</span><span id='e'>y</span><p id='c' hidden style='display:block'>forced</p><p id='u' hidden='until-found'>later</p>")
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0} p{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (c (closure.engine:find-box root "c"))
         (u (closure.engine:find-box root "u")))
    (check "hidden leaves no box" (and (null a) (null d) b e c u))
    (check "the next block starts where the hidden one would have"
           (and b (< (closure.engine:box-y b) 4d0)))
    (check "a hidden span does not push the next word"
           (and e (< (closure.engine:box-x e) 4d0)))
    (check "an author display wins over hidden"
           (and c (> (closure.engine:box-width c) 20d0)
                (eq (closure.engine::computed-display (closure.engine::box-style c)) :block)))
    (check "hidden=until-found keeps its block box without sizing it from the text"
           (and u (= (closure.engine:box-width u) 200d0)
                (zerop (closure.engine:box-height u))
                (null (closure.engine::box-children u))))))

(defun test-hidden-until-found ()
  (let* ((root (closure.engine:layout-html
                "<section id=closed hidden=Until-Found><div id=child>Secret</div></section>
                 <section id=shown hidden=until-found><div id=visible>Shown</div></section>
                 <details id=fold hidden=until-found></details>
                 <div id=invalid hidden=' until-found '>Hidden</div>"
                :width 200
                :stylesheet "section{display:block;padding:3px}
                             #closed:before{content:'Prefix'}
                             #closed{content-visibility:visible invalid}
                             #shown{content-visibility:visible}"))
         (closed (closure.engine:find-box root "closed"))
         (shown (closure.engine:find-box root "shown"))
         (fold (closure.engine:find-box root "fold")))
    (check "until-found keeps padding but skips generated content and descendants"
           (and closed shown (= (closure.engine:box-height closed) 6d0)
                (= (- (closure.engine:box-y shown) (closure.engine:box-y closed)) 6d0)
                (null (closure.engine:find-box root "child"))))
    (check "author content-visibility can reveal until-found content"
           (closure.engine:find-box root "visible"))
    (check "until-found also suppresses the implicit details summary"
           (and fold (null (closure.engine::box-children fold))))
    (check "whitespace around until-found gives the ordinary hidden state"
           (null (closure.engine:find-box root "invalid")))))

(defun test-hidden-until-found-named-background ()
  (let* ((path "/tmp/closure-engine-until-found-named.png")
         (root (closure.engine:render-html
                "<div id=box hidden=until-found>
                   <div id=kid></div>
                 </div>
                 <div id=shown hidden=until-found>
                   <div id=open></div>
                 </div>"
                :width 80 :height 80
                :stylesheet "body{margin:0}
                             #box{width:40px;height:40px;background:LightBlue}
                             #kid{width:20px;height:20px;background:lightgreen}
                             #shown{width:40px;height:20px;background:lightblue;content-visibility:visible}
                             #open{width:20px;height:20px;background:LightGreen}"
                :output path))
         (box (closure.engine:find-box root "box"))
         (shown (closure.engine:find-box root "shown")))
    (check "until-found keeps a named-color background box"
           (and box shown
                (= (closure.engine:box-width box) 40d0)
                (= (closure.engine:box-height box) 40d0)
                (null (closure.engine:find-box root "kid"))))
    (multiple-value-bind (r g b)
        (png-rgb path
                 (round (+ (closure.engine:box-x box) 8d0))
                 (round (+ (closure.engine:box-y box) 8d0)))
      (check "until-found paints lightblue and skips the lightgreen child"
             (and (< (abs (- r 173)) 8)
                  (< (abs (- g 216)) 8)
                  (< (abs (- b 230)) 8))))
    (multiple-value-bind (r g b)
        (png-rgb path
                 (round (+ (closure.engine:box-x shown) 8d0))
                 (round (+ (closure.engine:box-y shown) 8d0)))
      (check "author content-visibility reveals a LightGreen descendant"
             (and (closure.engine:find-box root "open")
                  (< (abs (- r 144)) 8)
                  (< (abs (- g 238)) 8)
                  (< (abs (- b 144)) 8)))))
  (let* ((root (closure.engine:layout-html
                "<div id=x style='contain:size;contain-intrinsic-size:5px 6px'>Lorem ipsum</div>"
                :width 400 :height 200 :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "x")))
    (check "contain:size uses contain-intrinsic-size for auto height"
           (and box (= (closure.engine:box-height box) 6d0)))))

(defun test-reversed-list ()
  (let* ((html "<ol reversed><li id='a'>A</li><li id='b'>B</li><li id='c'>C</li></ol>
                <ol reversed start='5'><li id='d'>A</li><li id='e'>B</li></ol>
                <ol reversed type='a'><li id='f'>A</li><li id='g'>B</li></ol>
                <ol><li id='h'>A</li><li id='i'>B</li></ol>")
         (root (closure.engine:layout-html html :width 200 :stylesheet "body{margin:0}"))
         (marker (lambda (id)
                   (let ((box (closure.engine:find-box root id)))
                     (and box (closure.engine::box-marker box))))))
    (check "reversed markers"
           (and (funcall marker "a") (funcall marker "h")))
    (check "reversed counts down from the length"
           (and (string= (funcall marker "a") "3.")
                (string= (funcall marker "b") "2.")
                (string= (funcall marker "c") "1.")))
    (check "reversed start counts down from that number"
           (and (string= (funcall marker "d") "5.")
                (string= (funcall marker "e") "4.")))
    (check "reversed letters count down too"
           (and (string= (funcall marker "f") "b.")
                (string= (funcall marker "g") "a.")))
    (check "a forward list still starts at one"
           (and (string= (funcall marker "h") "1.")
                (string= (funcall marker "i") "2.")))))

(defun test-hr-color ()
  (let* ((html "<hr id='a' color='#c00'><hr id='b' color='blue' size='6'><hr id='c' color='#c00' style='border-top-color:#0a0;border-right-color:#0a0;border-bottom-color:#0a0;border-left-color:#0a0'>")
         (path "/tmp/closure-engine-hr-color.png")
         (root (closure.engine:render-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (as (and a (closure.engine::box-style a)))
         (bs (and b (closure.engine::box-style b)))
         (cs (and c (closure.engine::box-style c))))
    (check "colored rules" (and a b c as bs cs))
    (check "hr color makes a solid rule in that color"
           (and as
                (eq (closure.engine::computed-bts as) :solid)
                (> (first (closure.engine::computed-btc as)) 0.7d0)
                (< (second (closure.engine::computed-btc as)) 0.1d0)
                (> (first (closure.engine::computed-background as)) 0.7d0)))
    (check "a sized colored rule keeps the size and the color"
           (and b bs
                (~ (closure.engine:box-height b) 6d0)
                (> (third (closure.engine::computed-background bs)) 0.7d0)))
    (check "an author border color wins and the rule background stays"
           (and cs
                (> (second (closure.engine::computed-btc cs)) 0.5d0)
                (> (first (closure.engine::computed-background cs)) 0.7d0)))
    (let ((x (round (+ (closure.engine:box-x a) 4d0)))
          (y (round (closure.engine:box-y a))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the colored rule is painted red"
               (and (> r 180) (< g 40) (< b 40)))))))

(defun test-hr-color-fallback ()
  (let* ((html "<hr id='e' color=''><hr id='t' color='TRANSPARENT'><hr id='g' color=' Green '>")
         (path "/tmp/closure-engine-hr-color-fallback.png")
         (root (closure.engine:render-html html :width 200 :height 80
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (empty (closure.engine:find-box root "e"))
         (transparent (closure.engine:find-box root "t"))
         (green (closure.engine:find-box root "g"))
         (es (and empty (closure.engine::box-style empty)))
         (ts (and transparent (closure.engine::box-style transparent)))
         (gs (and green (closure.engine::box-style green))))
    (check "fallback rules" (and empty transparent green es ts gs))
    (check "an empty hr color is a solid gray rule"
           (and es
                (eq (closure.engine::computed-bts es) :solid)
                (< (abs (- (first (closure.engine::computed-btc es)) (/ 128d0 255d0))) 0.02d0)))
    (check "hr color transparent stays the gray fallback"
           (and ts
                (eq (closure.engine::computed-bts ts) :solid)
                (< (abs (- (first (closure.engine::computed-btc ts)) (/ 128d0 255d0))) 0.02d0)
                (> (or (fourth (closure.engine::computed-btc ts)) 1d0) 0.9d0)))
    (check "a padded legacy color name still paints the rule"
           (and gs
                (eq (closure.engine::computed-bts gs) :solid)
                (< (first (closure.engine::computed-btc gs)) 0.1d0)
                (> (second (closure.engine::computed-btc gs)) 0.4d0)))
    (let ((x 100)
          (ey (round (closure.engine:box-y empty)))
          (ty (round (closure.engine:box-y transparent)))
          (gy (round (closure.engine:box-y green))))
      (multiple-value-bind (r g b) (png-rgb path x ey)
        (check "the empty color rule is painted gray"
               (and (< (abs (- r 128)) 20) (< (abs (- g 128)) 20) (< (abs (- b 128)) 20))))
      (multiple-value-bind (r g b) (png-rgb path x ty)
        (check "the transparent color rule is painted gray"
               (and (< (abs (- r 128)) 20) (< (abs (- g 128)) 20) (< (abs (- b 128)) 20))))
      (multiple-value-bind (r g b) (png-rgb path x gy)
        (check "the padded green rule is painted green"
               (and (< r 40) (> g 80) (< g 180) (< b 40)))))))

(defun test-image-border ()
  (let* ((png (fixture-url "square.png"))
         (html (format nil "<img id='a' border='2' width='20' height='20' src='~A'><img id='b' border='0' width='20' height='20' src='~A'><img id='c' border='4' style='border:1px solid #0a0' width='20' height='20' src='~A'>"
                       png png png))
         (path "/tmp/closure-engine-image-border.png")
         (root (closure.engine:render-html html :width 200 :height 40
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (as (and a (closure.engine::box-style a)))
         (bs (and b (closure.engine::box-style b)))
         (cs (and c (closure.engine::box-style c))))
    (check "bordered images" (and a b c as bs cs))
    (check "an image border is a solid frame around the content"
           (and a as
                (~ (closure.engine:box-width a) 24d0)
                (~ (closure.engine:box-height a) 24d0)
                (~ (closure.engine::computed-bt as) 2d0 0.01d0)
                (eq (closure.engine::computed-bts as) :solid)))
    (check "border=0 leaves the image its content size"
           (and b bs
                (~ (closure.engine:box-width b) 20d0)
                (~ (closure.engine::computed-bt bs) 0d0 0.01d0)))
    (check "an author border wins over the image attribute"
           (and c cs
                (~ (closure.engine:box-width c) 22d0)
                (~ (closure.engine::computed-bt cs) 1d0 0.01d0)
                (> (second (closure.engine::computed-btc cs)) 0.5d0)))
    (let ((x (round (closure.engine:box-x a)))
          (y (round (closure.engine:box-y a))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "the image border is painted black"
               (and (< r 40) (< g 40) (< b 40)))))))

(defun test-hspace ()
  (let* ((png (fixture-url "square.png"))
         (html (format nil "<img id='a' hspace='10' vspace='6' width='20' height='20' src='~A'><span id='t'>x</span><img id='b' hspace='10' style='margin-left:2px' width='20' height='20' src='~A'>" png png))
         (root (closure.engine:layout-html html :width 200 :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (tail (closure.engine:find-box root "t"))
         (b (closure.engine:find-box root "b"))
         (as (and a (closure.engine::box-style a)))
         (bs (and b (closure.engine::box-style b))))
    (check "spaced images" (and a tail b as bs))
    (check "hspace and vspace are the image margins"
           (and as
                (~ (closure.engine::computed-ml as) 10d0 0.01d0)
                (~ (closure.engine::computed-mr as) 10d0 0.01d0)
                (~ (closure.engine::computed-mt as) 6d0 0.01d0)
                (~ (closure.engine::computed-mb as) 6d0 0.01d0)
                (~ (closure.engine:box-x a) 10d0)
                (~ (closure.engine:box-y a) 6d0)))
    (check "the following word starts after the right space"
           (and a tail
                (> (closure.engine:box-x tail)
                   (+ (closure.engine:box-x a) (closure.engine:box-width a) 8d0))))
    (check "an author margin wins on that side only"
           (and bs
                (~ (closure.engine::computed-ml bs) 2d0 0.01d0)
                (~ (closure.engine::computed-mr bs) 10d0 0.01d0)))))

(defun test-br-clear ()
  (labels ((at (html id)
             (closure.engine:find-box
              (closure.engine:layout-html html :width 200 :stylesheet "body{margin:0}")
              id)))
    (let ((cleared (at "<div style='float:left;width:40px;height:40px'></div>before<br clear='left'><span id='a'>after</span>" "a"))
          (beside (at "<div style='float:left;width:40px;height:40px'></div>before<br><span id='b'>beside</span>" "b"))
          (right (at "<div style='float:right;width:40px;height:40px'></div>side<br clear='right'><span id='c'>below</span>" "c"))
          (authored (at "<div style='float:left;width:40px;height:40px'></div>z<br clear='left' style='clear:none'><span id='d'>stay</span>" "d")))
      (check "cleared lines" (and cleared beside right authored))
      (check "br clear=left starts the next line below the float"
             (and cleared
                  (>= (closure.engine:box-y cleared) 38d0)
                  (< (closure.engine:box-x cleared) 8d0)))
      (check "a plain br stays beside the float"
             (and beside
                  (< (closure.engine:box-y beside) 20d0)
                  (> (closure.engine:box-x beside) 30d0)))
      (check "br clear=right starts below a right float"
             (and right (>= (closure.engine:box-y right) 38d0)))
      (check "an author clear wins over the br attribute"
             (and authored
                  (< (closure.engine:box-y authored) 20d0)
                  (> (closure.engine:box-x authored) 30d0))))))

(defun test-br-clear-following-block ()
  (labels ((at (html id)
             (closure.engine:find-box
              (closure.engine:layout-html html :width 200
                                         :stylesheet "body{margin:0;line-height:0}")
              id)))
    (let ((below (at "<div style='float:right;width:40px;height:40px'></div><br clear='all'><div id='a' style='width:40px;height:10px'></div>" "a"))
          (both (at "<div style='float:left;width:40px;height:40px'></div><br clear='both'><div id='b' style='width:40px;height:10px'></div>" "b"))
          (plain (at "<div style='float:right;width:40px;height:40px'></div><br><div id='c' style='width:40px;height:10px'></div>" "c"))
          (left-only (at "<div style='float:right;width:40px;height:40px'></div><br clear='left'><div id='d' style='width:40px;height:10px'></div>" "d")))
      (check "cleared following blocks" (and below both plain left-only))
      (check "br clear=all starts a following block below a right float"
             (and below (>= (closure.engine:box-y below) 38d0)))
      (check "br clear=both starts a following block below a left float"
             (and both (>= (closure.engine:box-y both) 38d0)))
      (check "a plain br leaves the following block at the float top"
             (and plain (< (closure.engine:box-y plain) 20d0)))
      (check "br clear=left leaves a block beside a right float"
             (and left-only (< (closure.engine:box-y left-only) 20d0)))))
  (let* ((html "<div id='row' style='display:flex;max-width:100px;height:20px'>
                  <div id='kid' style='width:25px;height:20px'></div>
                </div>")
         (root (closure.engine:layout-html html :width 240 :stylesheet "body{margin:0}"))
         (row (closure.engine:find-box root "row")))
    (check "a flex container honors a pixel max-width"
           (and row (~ (closure.engine:box-width row) 100d0)))))

(defun test-list-type-attr ()
  (let* ((html "<ol type='a' start='3'><li id='a'>One</li><li id='b'>Two</li></ol>
                <ol type='I'><li id='r' value='4'>Four</li><li id='s'>Five</li></ol>
                <ul type='square'><li id='q'>Item</li></ul>
                <ol type='a'><li id='css' style='list-style-type:decimal'>X</li></ol>")
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (r (closure.engine:find-box root "r"))
         (s (closure.engine:find-box root "s"))
         (q (closure.engine:find-box root "q"))
         (css (closure.engine:find-box root "css")))
    (check "typed lists" (and a b r s q css))
    (check "type=a with start counts letters"
           (and a b
                (string= (closure.engine::box-marker a) "c.")
                (string= (closure.engine::box-marker b) "d.")))
    (check "type=I and value use roman numerals"
           (and r s
                (string= (closure.engine::box-marker r) "IV.")
                (string= (closure.engine::box-marker s) "V.")))
    (check "ul type=square uses a square marker"
           (and q (eq (closure.engine::box-marker q) :square)))
    (check "an author list-style-type wins over type"
           (and css (string= (closure.engine::box-marker css) "1.")))))

(defun test-li-type-attr ()
  (let* ((html "<ol>
                  <li id='keep'>Keep</li>
                  <li id='hide' type='none'>Hide</li>
                  <li id='letter' type='A'>Letter</li>
                </ol>
                <ul>
                  <li id='num' type='1'>Num</li>
                  <li id='css' type='square' style='list-style-type:circle'>Css</li>
                </ul>
                <li id='bare' type='i'>Bare</li>")
         (root (closure.engine:layout-html html :width 240
                                          :stylesheet "body{margin:0}"))
         (keep (closure.engine:find-box root "keep"))
         (hide (closure.engine:find-box root "hide"))
         (letter (closure.engine:find-box root "letter"))
         (num (closure.engine:find-box root "num"))
         (css (closure.engine:find-box root "css"))
         (bare (closure.engine:find-box root "bare")))
    (check "li type items" (and keep hide letter num css bare))
    (check "an ordered item keeps its decimal marker"
           (and keep (string= (closure.engine::box-marker keep) "1.")))
    (check "li type=none hides the marker"
           (and hide (eq (closure.engine::box-marker hide) :none)))
    (check "li type=A uses an uppercase letter"
           (and letter (string= (closure.engine::box-marker letter) "C.")))
    (check "li type=1 on an unordered item uses a decimal marker"
           (and num (string= (closure.engine::box-marker num) "1.")))
    (check "an author list-style-type wins over li type"
           (and css (eq (closure.engine::box-marker css) :circle)))
    (check "an orphan li type=i uses a roman marker"
           (and bare (string= (closure.engine::box-marker bare) "i.")))
    (let* ((ordered (closure.engine:layout-html
                     "<ol type='none'><li id='n'>One</li></ol>"
                     :width 200 :stylesheet "body{margin:0}"))
           (item (closure.engine:find-box ordered "n")))
      (check "ol type=none keeps a decimal marker"
             (and item (string= (closure.engine::box-marker item) "1."))))))

(defun test-ol-circle-type-ignored ()
  (let* ((html "<ol type='circle'><li id='a'>One</li><li id='b'>Two</li></ol>
                <ol type='CIRCLE'><li id='c'>Three</li></ol>
                <ol><li id='d' type='circle'>Four</li></ol>
                <ul type='CIRCLE'><li id='e'>Five</li></ul>
                <ol type='circle' style='list-style-type:circle'><li id='f'>Six</li></ol>
                <ol type='circle'><li id='g' type='A'>Seven</li></ol>")
         (root (closure.engine:layout-html html :width 240
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f"))
         (g (closure.engine:find-box root "g")))
    (check "ol circle type items" (and a b c d e f g))
    (check "ol type=circle keeps decimal markers"
           (and a b
                (string= (closure.engine::box-marker a) "1.")
                (string= (closure.engine::box-marker b) "2.")))
    (check "ol type=CIRCLE keeps a decimal marker"
           (and c (string= (closure.engine::box-marker c) "1.")))
    (check "li type=circle inside an ordered list uses a circle marker"
           (and d (eq (closure.engine::box-marker d) :circle)))
    (check "ul type=CIRCLE still uses a circle marker"
           (and e (eq (closure.engine::box-marker e) :circle)))
    (check "an author circle style still applies on ol type=circle"
           (and f (eq (closure.engine::box-marker f) :circle)))
    (check "li type=A still applies when ol type=circle is ignored"
           (and g (string= (closure.engine::box-marker g) "A.")))))

(defun test-ul-none-type ()
  (let* ((html "<ul type='NONE'><li id='a'>Hidden</li></ul>
                <ul type='disc'>
                  <li id='b'>Outer
                    <ul type=' none '><li id='c'>Inner</li></ul>
                  </li>
                </ul>
                <ul type='none'><li id='d' type='disc'>Restored</li></ul>
                <ul type='none' style='list-style-type:square'><li id='e'>Css</li></ul>
                <ol type='none'><li id='f'>Ordered</li></ol>
                <ul type='none'><li id='g'>Still hidden</li></ul>
                <ul><li id='h'>Default</li></ul>")
         (root (closure.engine:layout-html html :width 280
                                          :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b"))
         (c (closure.engine:find-box root "c"))
         (d (closure.engine:find-box root "d"))
         (e (closure.engine:find-box root "e"))
         (f (closure.engine:find-box root "f"))
         (g (closure.engine:find-box root "g"))
         (h (closure.engine:find-box root "h")))
    (check "ul none type items" (and a b c d e f g h))
    (check "ul type=NONE hides the marker"
           (and a (eq (closure.engine::box-marker a) :none)))
    (check "an outer disc item keeps its marker"
           (and b (eq (closure.engine::box-marker b) :disc)))
    (check "a nested ul type=none hides the inner marker"
           (and c (eq (closure.engine::box-marker c) :none)))
    (check "li type=disc restores a marker inside ul type=none"
           (and d (eq (closure.engine::box-marker d) :disc)))
    (check "an author list-style-type wins over ul type=none"
           (and e (eq (closure.engine::box-marker e) :square)))
    (check "ol type=none still keeps a decimal marker"
           (and f (string= (closure.engine::box-marker f) "1.")))
    (check "ul type=none does not hide a later default disc"
           (and g (eq (closure.engine::box-marker g) :none)
                h (eq (closure.engine::box-marker h) :disc)))))

(defun test-list-style-position-quirks ()
  (labels ((word-x (root text)
             (let ((found nil))
               (labels ((walk (b)
                          (when b
                            (when (and (eq (closure.engine::box-kind b) :text)
                                       (string= (or (closure.engine::box-text b) "") text))
                              (setf found b))
                            (dolist (c (closure.engine::box-children b)) (walk c)))))
                 (walk root))
               (and found (closure.engine:box-x found)))))
    (let* ((quirks (closure.engine:layout-html
                    "<li id='q'>quirks</li>" :width 240 :stylesheet "body{margin:0}"))
           (standards (closure.engine:layout-html
                       "<!DOCTYPE html><li id='s'>standards</li>"
                       :width 240 :stylesheet "body{margin:0}"))
           (outside (closure.engine:layout-html
                     "<li id='o' style='list-style-position:outside'>outside</li>"
                     :width 240 :stylesheet "body{margin:0}"))
           (initial (closure.engine:layout-html
                     "<li id='i' style='list-style-position:initial'>initial</li>"
                     :width 240 :stylesheet "body{margin:0}"))
           (q (closure.engine:find-box quirks "q"))
           (s (closure.engine:find-box standards "s"))
           (o (closure.engine:find-box outside "o"))
           (i (closure.engine:find-box initial "i")))
      (check "quirks and standards list items" (and q s o i))
      (check "quirks mode puts an unspecified marker inside"
             (closure.engine::box-marker-inside q))
      (check "standards mode keeps an unspecified marker outside"
             (not (closure.engine::box-marker-inside s)))
      (check "quirks outside and initial keep the marker outside"
             (and (not (closure.engine::box-marker-inside o))
                  (not (closure.engine::box-marker-inside i))))
      (check "a quirks inside marker pushes the item text in"
             (> (word-x quirks "quirks") (word-x standards "standards"))))))

(defun test-nowrap-attr ()
  (let* ((html "<table id='wide' style='width:40px'><tr><td id='a' nowrap>one two three</td></tr></table>
                <table id='wrap' style='width:40px'><tr><td id='b'>one two three</td></tr></table>
                <table id='css' style='width:40px'><tr><td id='c' nowrap style='white-space:normal'>one two three</td></tr></table>")
         (root (closure.engine:layout-html html :width 200
                                          :stylesheet "body{margin:0}"))
         (wide (closure.engine:find-box root "wide"))
         (a (closure.engine:find-box root "a"))
         (wrap (closure.engine:find-box root "wrap"))
         (b (closure.engine:find-box root "b"))
         (css (closure.engine:find-box root "css"))
         (c (closure.engine:find-box root "c")))
    (check "nowrap cells" (and wide a wrap b css c))
    (check "nowrap keeps the cell on one line and widens the table"
           (and wide a wrap b
                (> (closure.engine:box-width wide) 70d0)
                (> (closure.engine:box-width wide) (+ (closure.engine:box-width wrap) 20d0))
                (< (closure.engine:box-height a) 30d0)
                (> (closure.engine:box-height b) 40d0)))
    (check "an author white-space wins over nowrap"
           (and css c
                (< (closure.engine:box-width css) 60d0)
                (> (closure.engine:box-height c) 40d0)
                (eq (closure.engine::computed-white-space (closure.engine::box-style c))
                    :normal)))))

(defun test-hr-size ()
  (let* ((html "<hr id='s' size='8'>
                <hr id='n' noshade size='6' width='80'>
                <hr id='one' size='1'>
                <hr id='css' size='10' style='height:4px'>")
         (path "/tmp/closure-engine-hr-size.png")
         (root (closure.engine:render-html html :width 200 :height 120
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (sized (closure.engine:find-box root "s"))
         (flat (closure.engine:find-box root "n"))
         (one (closure.engine:find-box root "one"))
         (css (closure.engine:find-box root "css")))
    (check "sized rules" (and sized flat one css))
    (check "hr size is the border box"
           (and sized (~ (closure.engine:box-height sized) 8d0)))
    (let ((st (closure.engine::box-style flat)))
      (check "noshade is a solid gray bar of the given size"
             (and flat st
                  (~ (closure.engine:box-height flat) 6d0)
                  (~ (closure.engine:box-width flat) 82d0)
                  (eq (closure.engine::computed-bts st) :solid)
                  st (consp (closure.engine::computed-background st))
                  (> (first (closure.engine::computed-background st)) 0.4d0))))
    (let ((st (closure.engine::box-style one)))
      (check "hr size=1 keeps a single edge"
             (and one st
                  (~ (closure.engine:box-height one) 1d0)
                  (~ (closure.engine::computed-bb st) 0d0 0.01d0))))
    (check "an author height wins over hr size"
           (and css (~ (closure.engine:box-height css) 6d0)))
    (let ((x (round (+ (closure.engine:box-x sized) 8d0)))
          (top (round (closure.engine:box-y sized)))
          (mid (round (+ (closure.engine:box-y sized) 4d0)))
          (bot (round (+ (closure.engine:box-y sized) (closure.engine:box-height sized) -1d0))))
      (multiple-value-bind (r g b) (png-rgb path x top)
        (check "a sized rule's top edge is the dark gray"
               (and (< (abs (- r 154)) 20) (< (abs (- g 154)) 20) (< (abs (- b 154)) 20))))
      (multiple-value-bind (r g b) (png-rgb path x mid)
        (check "a sized rule leaves the middle empty"
               (and (> r 240) (> g 240) (> b 240))))
      (multiple-value-bind (r g b) (png-rgb path x bot)
        (check "a sized rule's bottom edge is the light gray"
               (and (< (abs (- r 238)) 20) (< (abs (- g 238)) 20) (< (abs (- b 238)) 20)))))
    (let ((x (round (+ (closure.engine:box-x flat) 8d0)))
          (y (round (+ (closure.engine:box-y flat) 3d0))))
      (multiple-value-bind (r g b) (png-rgb path x y)
        (check "noshade fills the bar gray"
               (and (< (abs (- r 128)) 30) (< (abs (- g 128)) 30) (< (abs (- b 128)) 30)))))))

(defun test-hr-width-center ()
  (let* ((root (closure.engine:layout-html
                "<hr id='w' width='80'>
                 <hr id='p' width='50%'>
                 <hr id='a' width='80' style='margin-left:0'>"
                :width 400 :height 80
                :stylesheet "body{margin:0}"))
         (narrow (closure.engine:find-box root "w"))
         (pct (closure.engine:find-box root "p"))
         (author (closure.engine:find-box root "a")))
    (check "width rules" (and narrow pct author))
    (check "a width attribute centers the rule"
           (and narrow
                (~ (closure.engine:box-width narrow) 82d0)
                (~ (closure.engine:box-x narrow) 159d0)))
    (check "a percentage width is centered too"
           (and pct
                (~ (closure.engine:box-width pct) 202d0)
                (~ (closure.engine:box-x pct) 99d0)))
    (check "an author margin wins over the centered rule"
           (and author (~ (closure.engine:box-x author) 0d0)))))

(defun test-hr-width-dimension ()
  (let* ((root (closure.engine:layout-html
                "<hr id='f' width='80.5'>
                 <hr id='q' width='10.5%'>
                 <hr id='z' width='0.0'>
                 <hr id='p' width='+80'>
                 <hr id='j' width='80.5foo'>"
                :width 400 :height 120
                :stylesheet "body{margin:0}"))
         (frac (closure.engine:find-box root "f"))
         (pct (closure.engine:find-box root "q"))
         (zero (closure.engine:find-box root "z"))
         (plus (closure.engine:find-box root "p"))
         (junk (closure.engine:find-box root "j")))
    (check "dimension rules" (and frac pct zero plus junk))
    (check "a fractional hr width keeps the fraction"
           (and frac
                (~ (closure.engine:box-width frac) 82.5d0 0.05d0)
                (~ (closure.engine:box-x frac) 158.75d0 0.05d0)))
    (check "a fractional percentage hr width keeps the fraction"
           (and pct
                (~ (closure.engine:box-width pct) 44d0 0.05d0)
                (~ (closure.engine:box-x pct) 178d0 0.05d0)))
    (check "a fractional zero hr width is a percentage zero"
           (and zero (~ (closure.engine:box-width zero) 2d0 0.05d0)))
    (check "a leading plus is not an hr width"
           (and plus (~ (closure.engine:box-width plus) 400d0 0.05d0)))
    (check "junk after a fractional hr width is ignored"
           (and junk (~ (closure.engine:box-width junk) 82.5d0 0.05d0)))))

(defun test-svg-text ()
  (let ((path "/tmp/closure-engine-svg-text.png"))
    (closure.engine:render-html
     "<svg width='200' height='40'><text x='8' y='28' fill='red' font-size='20'>Hi</text></svg>"
     :width 200 :height 60
     :stylesheet "body{margin:0}"
     :output path)
    (multiple-value-bind (r g b) (png-rgb path 10 15)
      (check "svg text is painted in its fill"
             (and (> r 200) (< g 50) (< b 50))))
    (multiple-value-bind (r g b) (png-rgb path 4 4)
      (check "svg text does not fill the viewport"
             (and (> r 240) (> g 240) (> b 240))))))

(defun test-svg-default ()
  (let* ((html "<svg id='plain'><rect width='100' height='50' fill='red'/></svg>
                <svg id='box' viewBox='0 0 100 50'><rect width='100' height='50' fill='green'/></svg>")
         (path "/tmp/closure-engine-svg-default.png")
         (root (closure.engine:render-html html :width 200 :height 400
                                          :stylesheet "body{margin:0}"
                                          :output path))
         (plain (closure.engine:find-box root "plain"))
         (boxed (closure.engine:find-box root "box")))
    (check "an svg without a size is 300 by 150"
           (and plain
                (~ (closure.engine:box-width plain) 300d0)
                (~ (closure.engine:box-height plain) 150d0)))
    (check "a viewBox svg fills the line and keeps its ratio"
           (and boxed
                (~ (closure.engine:box-width boxed) 200d0)
                (~ (closure.engine:box-height boxed) 100d0)))
    (multiple-value-bind (r g b) (png-rgb path 10 10)
      (check "the unsized svg paints its rect"
             (and (> r 180) (< g 40) (< b 40))))
    (multiple-value-bind (r g b) (png-rgb path 180 10)
      (check "the unsized svg leaves the rest of the viewport empty"
             (and (> r 240) (> g 240) (> b 240))))
    (multiple-value-bind (r g b)
        (png-rgb path 10 (round (+ (closure.engine:box-y boxed) 10)))
      (check "the viewBox svg paints its rect across the box"
             (and (< r 40) (> g 100) (< b 40))))))

(defun test-svg ()
  (let* ((html "<svg id='s' width='40' height='20' viewBox='0 0 40 20'>
                  <rect x='0' y='0' width='20' height='20' fill='#cc0000'/>
                  <path d='M20 0 H40 V20 H20 Z' fill='#00aa00'/>
                  <circle cx='10' cy='10' r='4' fill='#0000cc'/>
                </svg>")
         (out "/tmp/closure-engine-svg.png")
         (root (closure.engine:render-html html :width 80 :height 40 :output out
                                          :stylesheet "body{margin:0}"))
         (box (closure.engine:find-box root "s")))
    (check "svg box" box)
    (check "svg width" (and box (~ (closure.engine:box-width box) 40d0)))
    (check "svg height" (and box (~ (closure.engine:box-height box) 20d0)))
    (let ((x (round (closure.engine:box-x box)))
          (y (round (closure.engine:box-y box))))
      (multiple-value-bind (r g b) (png-rgb out (+ x 30) (+ y 4))
        (format t "~&  svg path pixel: ~D ~D ~D~%" r g b)
        (check "svg path painted green" (and (> g 120) (< r 80))))
      (multiple-value-bind (r g b) (png-rgb out (+ x 10) (+ y 10))
        (format t "~&  svg circle pixel: ~D ~D ~D~%" r g b)
        (check "svg circle painted blue" (and (> b 150) (< r 80) (< g 80)))))))

(defun test-location-history ()
  (let ((dir "/tmp/closure-loc/"))
    (ensure-directories-exist dir)
    (with-open-file (out (concatenate 'string dir "next.html")
                         :direction :output :if-exists :supersede)
      (write-string "<h1 id='there'>Arrived</h1>" out))
    (let ((base "file:///tmp/closure-loc/page.html"))
      (multiple-value-bind (root final departed)
          (closure.engine:layout-html
           "<p id='stay'>no</p><script>location.href = 'next.html';</script>"
           :width 200 :height 40 :stylesheet "body{margin:0}" :base base)
        (declare (ignore final))
        (check "redirect landed" (closure.engine:find-box root "there"))
        (check "departed page was kept" departed)
        (let* ((from (first departed))
               (history (closure.engine::browse-history-go
                         (closure.engine::browse-history-start (first from) (second from))
                         root base 0d0))
               (back (closure.engine::browse-history-back history))
               (previous (closure.engine::browse-history-current back)))
          (check "back is the page that assigned location.href"
                 (closure.engine:find-box (first previous) "stay")))))))

(defun test-location-href ()
  (let ((dir "/tmp/closure-loc/"))
    (ensure-directories-exist dir)
    (with-open-file (out (concatenate 'string dir "next.html")
                         :direction :output :if-exists :supersede)
      (write-string "<h1 id='there'>Arrived</h1>" out))
    (let* ((base "file:///tmp/closure-loc/page.html")
           (read-root (closure.engine:layout-html
                       "<div id='out'></div><script>document.getElementById('out').textContent = location.href;</script>"
                       :width 200 :height 40 :stylesheet "body{margin:0}" :base base))
           (out (closure.engine:find-box read-root "out"))
           (gone (closure.engine:layout-html
                  "<p id='stay'>no</p><script>location.href = 'next.html';</script>"
                  :width 200 :height 40 :stylesheet "body{margin:0}" :base base)))
      (check "script read location.href"
             (and out (search "page.html" (closure.engine::dom-text-content
                                           (closure.engine::box-element out)))))
      (check "location.href left the old page" (null (closure.engine:find-box gone "stay")))
      (check "location.href loaded the target" (closure.engine:find-box gone "there")))))

(defun test-document-title ()
  (let* ((html "<title>Old</title>
                <div id='out'></div>
                <script>
                  document.getElementById('out').textContent = document.title;
                  document.title = 'New';
                </script>")
         (root (closure.engine:layout-html html :width 200 :height 40
                                          :stylesheet "body{margin:0}"))
         (out (closure.engine:find-box root "out")))
    (check "script read the old title"
           (and out (search "Old" (closure.engine::dom-text-content
                                   (closure.engine::box-element out)))))
    (check "script title reaches the window"
           (search "New" (closure.engine::window-title root "file:///x")))))

(defun test-document-title-whitespace ()
  (let* ((root (closure.engine:layout-html
                "<title>  Part&#9;&#10;  One&#160;Two  </title>
                 <div id='out'></div>
                 <script>document.getElementById('out').textContent = document.title;</script>"
                :width 200 :height 40))
         (out (closure.engine:find-box root "out"))
         (expected (format nil "Part One~cTwo" (code-char 160))))
    (check "window title collapses ASCII whitespace but preserves nonbreaking spaces"
           (equal expected (closure.engine::document-title root)))
    (check "document.title exposes the same normalized text to scripts"
           (and out (equal expected (closure.engine::dom-text-content
                                     (closure.engine::box-element out)))))))

(defun test-post-form ()
  (let* ((port 18766)
         (script "/tmp/closure-post-server.py")
         (body-file "/tmp/closure-post-body"))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (write-string "from http.server import BaseHTTPRequestHandler, HTTPServer
class H(BaseHTTPRequestHandler):
    def do_POST(self):
        n = int(self.headers.get('Content-Length', '0'))
        open('/tmp/closure-post-body', 'wb').write(self.rfile.read(n))
        data = b\"<p id='posted'>ok</p>\"
        self.send_response(200)
        self.send_header('Content-Type', 'text/html')
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data)
    def log_message(self, fmt, *args):
        pass
HTTPServer(('127.0.0.1', 18766), H).serve_forever()
" out))
    (let ((proc (uiop:launch-program (list "python3" script)
                                     :output "/tmp/closure-post.log"
                                     :error-output :output)))
      (unwind-protect
           (progn
             (loop repeat 50
                   until (ignore-errors
                          (drakma:http-request (format nil "http://127.0.0.1:~D/" port)
                                               :method :post :content "ping=1")
                          t)
                   do (sleep 0.05))
             (let* ((base "http://127.0.0.1:18766/")
                    (html "<form method='post' action='/take'>
                             <input name='q' value='hello world'>
                             <input type='submit' id='send' value='Go'>
                           </form>")
                    (root (closure.engine:layout-html html :width 300 :height 80
                                                     :stylesheet "body{margin:0}" :base base))
                    (send (closure.engine:find-box root "send")))
               (check "post button" send)
               (multiple-value-bind (next url)
                   (closure.engine:submit-form root
                                               (+ (closure.engine:box-x send) 1d0)
                                               (+ (closure.engine:box-y send) 1d0)
                                               0 base 300 80)
                 (check "post painted the response"
                        (and next (closure.engine:find-box next "posted")))
                 (check "post url has no query" (and url (not (search "q=" url))))
                 (let ((sent (ignore-errors (uiop:read-file-string body-file))))
                   (check "post body reached the server"
                          (and sent (search "q=hello+world" sent)))))))
        (uiop:terminate-process proc)
        (ignore-errors (uiop:wait-process proc))))))

(defun test-history ()
  (let* ((start (closure.engine::browse-history-start :page-a "file:///a"))
         (gone (closure.engine::browse-history-go start :page-b "file:///b" 12d0))
         (back (closure.engine::browse-history-back gone))
         (fwd (closure.engine::browse-history-forward back)))
    (check "history opens the new page"
           (eq (first (closure.engine::browse-history-current gone)) :page-b))
    (check "back returns to the first page"
           (eq (first (closure.engine::browse-history-current back)) :page-a))
    (check "back restores the scroll offset"
           (~ (third (closure.engine::browse-history-current back)) 12d0))
    (check "back at the start stays put"
           (eq (closure.engine::browse-history-back back) back))
    (check "forward returns to the new page"
           (eq (first (closure.engine::browse-history-current fwd)) :page-b))
    (check "forward at the end stays put"
           (eq (closure.engine::browse-history-forward gone) gone))
    (check "backspace is back" (eq (closure.engine::event-scroll-command :key #xff08) :back))
    (check "shift-backspace is forward"
           (eq (closure.engine::event-scroll-command :key #xff08 1) :forward))
    (check "window title carries the url"
           (search "file:///b" (closure.engine::window-title nil "file:///b")))
    (let ((rooted (closure.engine:layout-html
                   "<title>Hello</title><p id='p'>x</p>"
                   :width 80 :height 40 :stylesheet "body{margin:0}")))
      (check "document title wins"
             (search "Hello" (closure.engine::window-title rooted "file:///x"))))))

(defun test-submit-form ()
  (let ((dir "/tmp/closure-form/"))
    (ensure-directories-exist dir)
    (with-open-file (out (concatenate 'string dir "result.html")
                         :direction :output :if-exists :supersede)
      (write-string "<p id='done'>ok</p>" out))
    (let* ((base "file:///tmp/closure-form/page.html")
           (html "<form action='result.html'>
                    <input name='q' value='hello world'>
                    <input type='checkbox' name='extra'>
                    <input type='submit' id='send' value='Go'>
                  </form>")
           (root (closure.engine:layout-html html :width 300 :height 80
                                            :stylesheet "body{margin:0}" :base base))
           (send (closure.engine:find-box root "send")))
      (check "submit button" send)
      (multiple-value-bind (next url)
          (closure.engine:submit-form root
                                      (+ (closure.engine:box-x send) 1d0)
                                      (+ (closure.engine:box-y send) 1d0)
                                      0 base 300 80)
        (check "get reached the action" (and next (closure.engine:find-box next "done")))
        (check "query encodes the text field" (and url (search "q=hello+world" url)))
        (check "unchecked box is omitted" (and url (not (search "extra=" url))))))))

(defun test-follow-link ()
  (let ((dir "/tmp/closure-nav/"))
    (ensure-directories-exist dir)
    (with-open-file (out (concatenate 'string dir "next.html")
                         :direction :output :if-exists :supersede)
      (write-string "<h1 id='there'>Arrived</h1>" out))
    (let* ((base "file:///tmp/closure-nav/page.html")
           (root (closure.engine:layout-html
                  "<a id='go' href='next.html'>Go</a>"
                  :width 200 :height 40 :stylesheet "body{margin:0}" :base base))
           (go (closure.engine:find-box root "go")))
      (check "link box" go)
      (check "link href" (and go (equal (closure.engine:link-href go) "next.html")))
      (multiple-value-bind (next new-base)
          (closure.engine:follow-link root
                                      (+ (closure.engine:box-x go) 1d0)
                                      (+ (closure.engine:box-y go) 1d0)
                                      0 base 200 40)
        (check "followed to next page" (and next (closure.engine:find-box next "there")))
        (check "base is the target" (and new-base (search "next.html" new-base)))))))

(defun test-window-scroll ()
  (check "wheel down" (~ (closure.engine::scroll-step 0 :wheel-down 100 500) 48d0))
  (check "scroll clamps" (~ (closure.engine::scroll-step 380 :wheel-down 100 500) 400d0))
  (check "page down" (~ (closure.engine::scroll-step 0 :page-down 100 500) 100d0))
  (check "home" (~ (closure.engine::scroll-step 40 :home 100 500) 0d0))
  (check "button 4 is wheel up" (eq (closure.engine::event-scroll-command :button 4) :wheel-up))
  (check "escape quits" (eq (closure.engine::event-scroll-command :key #xff1b) :quit))
  (let ((root (closure.engine:layout-html "<p>Hi</p>" :width 80 :height 40
                                         :stylesheet "body{margin:0}")))
    (check "run-window without a display" (null (closure.engine:run-window root :width 80 :height 40)))))

(defun test-scroll-and-hit ()
  (let* ((html "<div id='a' style='position:absolute;top:0;left:0;width:20px;height:20px;background:#c00'></div>
                <div id='b' style='position:absolute;top:100px;left:0;width:20px;height:20px;background:#0c0'></div>")
         (out "/tmp/closure-engine-scroll.png")
         (root (closure.engine:render-html html :width 80 :height 30 :scroll-y 100
                                          :output out :stylesheet "body{margin:0}"))
         (a (closure.engine:find-box root "a"))
         (b (closure.engine:find-box root "b")))
    (check "scroll boxes" (and a b))
    (check "hit at top is a" (eq (closure.engine:hit-test root 5 5) a))
    (check "scrolled hit is b" (eq (closure.engine:hit-test root 5 5 100) b))
    (multiple-value-bind (r g bch) (png-rgb out 4 4)
      (format t "~&  scrolled pixel: ~D ~D ~D~%" r g bch)
      (check "viewport shows the lower box" (and (> g 150) (< r 80))))
    (check "no display means no window" (null (closure.engine:paint-window root :width 80 :height 30)))))

(defun test-lisp-script ()
  (let ((dir "/tmp/closure-js/"))
    (ensure-directories-exist dir)
    (with-open-file (out (concatenate 'string dir "set.js")
                         :direction :output :if-exists :supersede)
      (write-string "document.getElementById('from').textContent = 'from-file';" out))
    (let* ((html "<h1 id='from'>no</h1><script src='set.js'></script>")
           (root (closure.engine:layout-html html :width 200 :height 40
                                            :stylesheet "body{margin:0}"
                                            :base "file:///tmp/closure-js/page.html"))
           (box (closure.engine:find-box root "from")))
      (check "external script box" box)
      (check "lisp ran the external script"
             (and box (search "from-file"
                              (closure.engine::dom-text-content
                               (closure.engine::box-element box))))))))

(defun test-external-css ()
  (let ((dir "/tmp/closure-css/"))
    (ensure-directories-exist dir)
    (with-open-file (out (concatenate 'string dir "b.css")
                         :direction :output :if-exists :supersede)
      (write-string "#ext { width: 70px; height: 12px; background: #00aa00; }" out))
    (with-open-file (out (concatenate 'string dir "a.css")
                         :direction :output :if-exists :supersede)
      (write-string "@import \"b.css\"; #ext { margin-left: 4px; }" out))
    (let* ((html "<link rel='stylesheet' href='a.css'><div id='ext'>x</div>")
           (root (closure.engine:layout-html html :width 200 :height 40
                                            :stylesheet "body{margin:0}"
                                            :base "file:///tmp/closure-css/page.html"))
           (box (closure.engine:find-box root "ext")))
      (check "linked sheet box" box)
      (check "imported width" (and box (~ (closure.engine:box-width box) 70d0)))
      (check "sheet margin" (and box (~ (closure.engine:box-x box) 4d0))))))

(defun test-link-rel-whitespace ()
  (uiop:with-temporary-file (:pathname path :stream out :type "css")
    (write-string "#target { width: 60px }" out)
    (finish-output out)
    (flet ((width (rel)
             (let* ((html (format nil "<link rel='~a' href='file://~a'><div id=target>x</div>"
                                  rel (namestring path)))
                    (root (closure.engine:layout-html html :width 200 :stylesheet "body{margin:0}")))
               (closure.engine:box-width (closure.engine:find-box root "target")))))
      (check "form feed and carriage return separate link rel tokens"
             (~ (width "author&#12;stylesheet&#13;help") 60d0))
      (check "non-breaking space does not separate link rel tokens"
             (~ (width "author&#160;stylesheet") 200d0)))))

(defun test-link-media ()
  (uiop:with-temporary-file (:pathname path :stream out :type "css")
    (write-string "#target { width: 60px }" out)
    (finish-output out)
    (flet ((target-width (media width)
             (let* ((html (format nil "<link rel=stylesheet media='~a' href='file://~a'><div id=target>x</div>"
                                  media (namestring path)))
                    (root (closure.engine:layout-html html :width width :stylesheet "body{margin:0}")))
               (closure.engine:box-width (closure.engine:find-box root "target")))))
      (let ((media "print, screen and (min-width: 240px)"))
        (check "link media list matches at the minimum viewport width"
               (~ (target-width media 240) 60d0))
        (check "link media list excludes narrower viewports"
               (~ (target-width media 239) 239d0)))
      (check "blank link media applies at any width"
             (~ (target-width " &#9; " 180) 60d0)))))

(defun test-link-disabled ()
  (uiop:with-temporary-file (:pathname path :stream out :type "css")
    (write-string "#target { width: 60px }" out)
    (finish-output out)
    (flet ((width (attrs)
             (let* ((html (format nil "<style>#target { width: 90px }</style>
                                       <link rel=stylesheet ~a href='file://~a'><div id=target>x</div>"
                                  attrs (namestring path)))
                    (root (closure.engine:layout-html html :width 200)))
               (closure.engine:box-width (closure.engine:find-box root "target")))))
      (check "data-disabled leaves the linked stylesheet enabled"
             (~ (width "data-disabled='true'") 60d0))
      (check "disabled='false' still disables the link and preserves earlier rules"
             (~ (width "disabled='false'") 90d0)))))

(defun test-style-media ()
  (let ((html "<style media=' &#9; '>#target { width: 90px }</style>
               <style media='print, screen and (max-height: 200px)'>#target { width: 60px }</style>
               <div id=target>x</div>"))
    (flet ((target-width (height)
             (let ((root (closure.engine:layout-html html :width 400 :height height)))
               (closure.engine:box-width (closure.engine:find-box root "target")))))
      (check "style media list matches at the maximum viewport height"
             (~ (target-width 200) 60d0))
      (check "above the maximum height the earlier blank-media style still applies"
             (~ (target-width 201) 90d0)))))

(defun test-style-type ()
  (flet ((width (type)
           (let* ((html (format nil "<style type='~a'>#target { width: 60px }</style>
                                     <div id=target>x</div>" type))
                  (root (closure.engine:layout-html html :width 200 :stylesheet "body{margin:0}")))
             (closure.engine:box-width (closure.engine:find-box root "target")))))
    (check "empty style type defaults to CSS" (~ (width "") 60d0))
    (check "style type matches text/css case-insensitively" (~ (width "TeXt/CsS") 60d0))
    (check "style type must match the entire string" (~ (width "text/css; charset=utf-8") 200d0))))

(defun test-style-attribute-syntax ()
  (flet ((box (html)
           (closure.engine:find-box
            (closure.engine:layout-html html :width 200 :stylesheet "body{margin:0}")
            "x"))
         (rgb (box)
           (closure.engine:style-value box :background-color)))
    (let ((commented (box "<div id=x style='width:/**/48px; background/**/:/**/navy'>x</div>")))
      (check "comments around a style attribute property and value still apply"
             (and (~ (closure.engine:box-width commented) 48d0)
                  (let ((c (rgb commented)))
                    (and (consp c)
                         (~ (* (first c) 255d0) 0d0 1d0)
                         (~ (* (second c) 255d0) 0d0 1d0)
                         (~ (* (third c) 255d0) 128d0 1d0))))))
    (let ((split (box "<div id=x style='background:tomato; background:re/**/d'>x</div>")))
      (check "a comment cannot glue a style attribute color name back together"
             (let ((c (rgb split)))
               (and (consp c)
                    (~ (* (first c) 255d0) 255d0 1d0)
                    (~ (* (second c) 255d0) 99d0 1d0)
                    (~ (* (third c) 255d0) 71d0 1d0)))))
    (let ((recovered (box "<div id=x style='} background:limegreen; {background:red}'>x</div>")))
      (check "a style attribute skips stray braces and nested blocks"
             (let ((c (rgb recovered)))
               (and (consp c)
                    (~ (* (first c) 255d0) 50d0 1d0)
                    (~ (* (second c) 255d0) 205d0 1d0)
                    (~ (* (third c) 255d0) 50d0 1d0)))))
    (let ((important (box "<style>#x { background: navy !important }</style>
                           <div id=x style='background: tomato !important; background: gold'>x</div>")))
      (check "an important inline background beats stylesheet important and a later normal value"
             (let ((c (rgb important)))
               (and (consp c)
                    (~ (* (first c) 255d0) 255d0 1d0)
                    (~ (* (second c) 255d0) 99d0 1d0)
                    (~ (* (third c) 255d0) 71d0 1d0)))))
    (let* ((root (closure.engine:layout-html
                  "<style>#box p { background: navy }</style>
                   <div id=box><p id=x>x</p></div><p id=y>y</p>"
                  :width 200 :stylesheet "body{margin:0}"))
           (inside (rgb (closure.engine:find-box root "x")))
           (outside (rgb (closure.engine:find-box root "y"))))
      (check "a descendant selector paints only the nested paragraph"
             (and (consp inside)
                  (~ (* (first inside) 255d0) 0d0 1d0)
                  (~ (* (second inside) 255d0) 0d0 1d0)
                  (~ (* (third inside) 255d0) 128d0 1d0)
                  (null outside))))))

(defun test-style-recovery-layout ()
  (flet ((box (html id)
           (closure.engine:find-box
            (closure.engine:layout-html html :width 400 :stylesheet "body{margin:0}")
            id)))
    (let* ((root (closure.engine:layout-html
                  "<div id=c style='display:flex;width:4px;height:2px;padding:1px 2px;border:1px solid;justify-content:space-around'><div id=k style='position:absolute;width:8px;height:6px'></div></div>"
                  :width 200 :stylesheet "body{margin:0}"))
           (kid (closure.engine:find-box root "k")))
      (check "overflowing flex space-around shifts an abspos child left"
             (and kid (~ (closure.engine:box-x kid) 1d0))))
    (let ((kid (box "<div style='display:grid;width:30px;height:30px'><div id=k style='position:absolute;width:10px;height:10px'></div></div>" "k")))
      (check "an absolute grid child still occupies its grid area"
             (and kid (~ (closure.engine:box-width kid) 10d0)
                  (~ (closure.engine:box-height kid) 10d0))))
    (let* ((root (closure.engine:layout-html
                  "<style>p{margin:0;color:black} p::first-letter{color:green}</style><p id=x lang=nl>IJsselmeer</p>"
                  :width 400 :stylesheet "body{margin:0}"))
           (p (closure.engine:find-box root "x"))
           (line (first (closure.engine::box-children (first (closure.engine::box-children p)))))
           (first (first (closure.engine::box-children line))))
      (check "Dutch first-letter keeps the IJ digraph together"
             (and first (string= (closure.engine::box-text first) "IJ"))))
    (let ((cell (box "<style>table{border-collapse:collapse} td{border:1px solid black} tr:nth-child(3){border-bottom:5px solid red}</style><table><tr><td id=k rowspan=3>a</td><td>b</td></tr><tr><td>c</td></tr><tr><td>d</td></tr></table>" "k")))
      (check "a rowspan cell uses the last row bottom border"
             (and cell (~ (closure.engine::computed-bb (closure.engine::box-style cell)) 5d0))))))

(defun test-base-first-href ()
  (flet ((page-base (html)
           (nth-value 1 (closure.engine:layout-html html :base "file:///docs/page.html"))))
    (check "a target-only base leaves the first relative href to resolve against the document"
           (equal (page-base "<base target=_blank><base href='assets/'><base href='later/'>")
                  "file:///docs/assets/"))
    (check "an empty base href keeps the document URL and blocks later bases"
           (equal (page-base "<base href=''><base href='later/'>")
                  "file:///docs/page.html"))))

(defun test-contenteditable-overflow-height ()
  (flet ((box-h (html id)
           (let* ((root (closure.engine:layout-html
                         html :width 400 :height 200
                         :stylesheet "body{margin:0}"))
                  (box (closure.engine:find-box root id)))
             (and box (closure.engine:box-height box)))))
    (check "an empty overflow:clip editing host keeps one line of height"
           (~ (box-h "<div id=x contenteditable style='overflow:clip;line-height:20px'></div>"
                     "x")
              20d0))
    (check "an empty overflow:auto plaintext-only host keeps one line of height"
           (~ (box-h "<div id=x contenteditable=plaintext-only style='overflow:auto;line-height:18px'></div>"
                     "x")
              18d0))
    (check "an empty overflow hidden block that is not editable stays collapsed"
           (~ (box-h "<div id=x style='overflow:hidden;line-height:20px'></div>" "x")
              0d0))
    (check "contenteditable=false does not give an empty overflow host a line"
           (~ (box-h "<div id=x contenteditable=false style='overflow:hidden;line-height:20px'></div>"
                     "x")
              0d0))
    (check "a specified height still wins on an empty overflow editing host"
           (~ (box-h "<div id=x contenteditable style='overflow:hidden;height:7px;line-height:20px'></div>"
                     "x")
              7d0))
    (check "an empty overflow visible editing host keeps one line of height"
           (~ (box-h "<div id=x contenteditable style='line-height:20px'></div>" "x")
              20d0))
    (check "an inner empty block inside an editing host stays collapsed"
           (~ (box-h "<div contenteditable>Foo<div id=x></div>Bar</div>" "x")
              0d0))
    (check "an empty grid editing host keeps one line of height"
           (~ (box-h "<div id=x contenteditable style='display:grid;line-height:20px'></div>"
                     "x")
              20d0))))

(defun test-table-direction ()
  ;; HTML dir=rtl reverses columns. Unequal widths make the order visible.
  ;; A cell's own direction does not change the table's column order.
  ;; A rowspan stays in its logical column, which is the right edge in RTL.
  (let* ((html "<table id='rtl' dir='rtl' style='border-collapse:separate;border-spacing:0'>
                  <tr>
                    <td id='wide' style='width:40px;height:10px;padding:0;border:0'></td>
                    <td id='narrow' style='width:10px;height:10px;padding:0;border:0;direction:ltr'></td>
                  </tr>
                </table>
                <table id='span' dir='rtl' style='border-collapse:separate;border-spacing:0'>
                  <tr>
                    <td id='hold' rowspan='2' style='width:30px;height:10px;padding:0;border:0'></td>
                    <td id='side' style='width:12px;height:10px;padding:0;border:0'></td>
                  </tr>
                  <tr>
                    <td id='under' style='width:12px;height:10px;padding:0;border:0'></td>
                  </tr>
                </table>
                <table id='collapse' style='direction:rtl;border-collapse:collapse'>
                  <tr>
                    <td id='plain' style='width:20px;height:10px;padding:0;border:2px solid black'></td>
                    <td id='edge' style='width:20px;height:10px;padding:0;border:2px solid black;border-left:5px solid green;border-right:5px solid blue'></td>
                  </tr>
                </table>
                <table id='ltr' style='border-collapse:separate;border-spacing:0'>
                  <tr>
                    <td id='left' style='width:40px;height:10px;padding:0;border:0'></td>
                    <td id='right' style='width:10px;height:10px;padding:0;border:0'></td>
                  </tr>
                </table>")
         (root (closure.engine:layout-html html :width 240 :height 200
                                          :stylesheet "body{margin:0}"))
         (wide (closure.engine:find-box root "wide"))
         (narrow (closure.engine:find-box root "narrow"))
         (hold (closure.engine:find-box root "hold"))
         (side (closure.engine:find-box root "side"))
         (under (closure.engine:find-box root "under"))
         (plain (closure.engine:find-box root "plain"))
         (edge (closure.engine:find-box root "edge"))
         (left (closure.engine:find-box root "left"))
         (right (closure.engine:find-box root "right")))
    (check "rtl table cells" (and wide narrow hold side under plain edge left right))
    (check "dir=rtl puts the first column on the right"
           (and wide narrow
                (> (closure.engine:box-x wide) (closure.engine:box-x narrow))
                (~ (closure.engine:box-width wide) 40d0)
                (~ (closure.engine:box-width narrow) 10d0)))
    (check "a cell direction does not restore ltr column order"
           (and narrow wide
                (< (closure.engine:box-x narrow) (closure.engine:box-x wide))))
    (check "an rtl rowspan stays on the right"
           (and hold side under
                (> (closure.engine:box-x hold) (closure.engine:box-x side))
                (~ (closure.engine:box-x under) (closure.engine:box-x side))))
    (check "css direction rtl reverses collapsed columns"
           (and plain edge
                (> (closure.engine:box-x plain) (closure.engine:box-x edge))))
    (check "rtl keeps a cell's physical left and right borders"
           (and edge
                (~ (closure.engine::computed-bl (closure.engine::box-style edge)) 5d0)
                (~ (closure.engine::computed-br (closure.engine::box-style edge)) 5d0)))
    (check "an ltr table still starts with the first column on the left"
           (and left right
                (< (closure.engine:box-x left) (closure.engine:box-x right))))))

(defun test-table-block-row-height ()
  ;; A table row's height is a minimum, so height=0 still grows with the cell.
  ;; The same attribute on a display:block row is a specified block height.
  ;; A block row also keeps its border, which a table row ignores.
  (let* ((html "<table id='real'><tr height='0'><td id='cell'>Hey</td></tr></table>
                <table id='block' style='display:block'>
                  <tbody style='display:block'>
                    <tr id='short' style='display:block;border:1px solid green' height='0'>
                      <td id='inner'>Hey</td>
                    </tr>
                  </tbody>
                </table>
                <table style='display:block'>
                  <tr id='tall' style='display:block' height='40'><td>Hey</td></tr>
                </table>
                <table id='inline' style='display:inline-table'><tr><td id='kept'>Z</td></tr></table>")
         (root (closure.engine:layout-html html :width 240 :height 200
                                          :stylesheet "body{margin:0}"))
         (real (closure.engine:find-box root "real"))
         (cell (closure.engine:find-box root "cell"))
         (block (closure.engine:find-box root "block"))
         (short (closure.engine:find-box root "short"))
         (inner (closure.engine:find-box root "inner"))
         (tall (closure.engine:find-box root "tall"))
         (inline (closure.engine:find-box root "inline"))
         (kept (closure.engine:find-box root "kept")))
    (check "block row height boxes" (and real cell block short inner tall inline kept))
    (check "a table row height of zero still fits the cell"
           (and real cell
                (> (closure.engine:box-height cell) 8d0)
                (> (closure.engine:box-height real) 8d0)))
    (check "a display:block row uses height zero as the used height"
           (and short inner
                (~ (closure.engine:box-height short) 2d0)
                (> (closure.engine:box-height inner) (closure.engine:box-height short))))
    (check "a display:block table fills the containing width"
           (and block (~ (closure.engine:box-width block) 240d0)))
    (check "a display:block row keeps a specified height taller than the cell"
           (and tall (~ (closure.engine:box-height tall) 40d0)))
    (check "display:inline-table still lays out as a table"
           (and inline kept
                (< (closure.engine:box-width inline) 240d0)
                (> (closure.engine:box-height kept) 8d0)))))

(defun test-headingoffset-headingreset ()
  (flet ((painted (box)
           (let ((text nil))
             (labels ((walk (node)
                        (when node
                          (when (eq (closure.engine::box-kind node) :text)
                            (push (or (closure.engine::box-text node) "") text))
                          (dolist (child (closure.engine::box-children node))
                            (walk child)))))
               (walk box))
             (format nil "~{~A~}" (nreverse text)))))
    (let* ((html "<style>
                    :heading(1)::after { content: 'L1' }
                    :heading(2)::after { content: 'L2' }
                    :heading(3)::after { content: 'L3' }
                    :heading(4)::after { content: 'L4' }
                    :heading(5)::after { content: 'L5' }
                    :heading(6)::after { content: 'L6' }
                    :heading(7)::after { content: 'L7' }
                    :heading(8)::after { content: 'L8' }
                    :heading(9)::after { content: 'L9' }
                  </style>
                  <h5 id='plain'></h5>
                  <h6 id='six'></h6>
                  <div headingoffset='8'>
                    <div headingoffset='2' headingreset>
                      <div headingoffset='2'>
                        <h1 id='nested'></h1>
                        <h1 id='reset' headingoffset='2' headingreset></h1>
                      </div>
                    </div>
                  </div>
                  <div headingoffset='-4'>
                    <h2 id='neg'></h2>
                  </div>
                  <h6 id='clamp' headingoffset='20'></h6>")
           (root (closure.engine:layout-html html :width 400 :height 400
                                            :stylesheet "body{margin:0}"))
           (plain (closure.engine:find-box root "plain"))
           (six (closure.engine:find-box root "six"))
           (nested (closure.engine:find-box root "nested"))
           (reset (closure.engine:find-box root "reset"))
           (neg (closure.engine:find-box root "neg"))
           (clamp (closure.engine:find-box root "clamp")))
      (check "headingoffset boxes exist" (and plain six nested reset neg clamp))
      (check "headingreset keeps its own headingoffset and those below it"
             (string= (painted nested) "L5"))
      (check "headingreset on the heading ignores ancestor offsets"
             (string= (painted reset) "L3"))
      (check "a negative headingoffset is treated as zero"
             (string= (painted neg) "L2"))
      (check "heading levels above six clamp at nine and keep h6 metrics"
             (and (string= (painted clamp) "L9")
                  (~ (closure.engine:style-value clamp :font-size)
                     (closure.engine:style-value six :font-size))))
      (check "an offset heading uses the default size of its computed level"
             (~ (closure.engine:style-value nested :font-size)
                (closure.engine:style-value plain :font-size))))))

(defun run-tests ()
  (format t "~&Closure engine tests~%")
  (test-javascript)
  (test-png-image)
  (test-gif-and-jpeg)
  (test-relative-and-http-image)
  (test-background-and-object-fit)
  (test-background-no-repeat)
  (test-background-position-right)
  (test-background-position-center)
  (test-background-position-bottom)
  (test-background-position-right-bottom)
  (test-background-size-contain)
  (test-background-size-cover)
  (test-background-size-lengths)
  (test-background-size-percent)
  (test-background-position-percent)
  (test-dir-optgroup)
  (test-tfoot-menu)
  (test-slot-columns)
  (test-picture-map)
  (test-image-map-hit)
  (test-dialog-search)
  (test-iframe-border)
  (test-iframe-object)
  (test-form-metrics)
  (test-form-controls)
  (test-search-input-value)
  (test-tel-input-value)
  (test-url-input-value)
  (test-email-input-value)
  (test-number-input-value)
  (test-date-input-value)
  (test-month-input-value)
  (test-week-input-value)
  (test-time-input-value)
  (test-datetime-local-input-value)
  (test-color-input-value)
  (test-required-state)
  (test-read-only-state)
  (test-contenteditable-overflow-height)
  (test-fieldset-disabled-legend)
  (test-template-inert)
  (test-slot-fallback-and-default)
  (test-placeholder-shown-state)
  (test-out-of-range-state)
  (test-invalid-state)
  (test-valid-state)
  (test-successful-controls)
  (test-external-css)
  (test-link-rel-whitespace)
  (test-link-media)
  (test-link-disabled)
  (test-style-media)
  (test-style-type)
  (test-style-attribute-syntax)
  (test-style-recovery-layout)
  (test-base-first-href)
  (test-lisp-script)
  (test-scroll-and-hit)
  (test-window-scroll)
  (test-follow-link)
  (test-submit-form)
  (test-history)
  (test-post-form)
  (test-document-title)
  (test-document-title-whitespace)
  (test-location-href)
  (test-location-history)
  (test-inline-layout)
  (test-sub-sup)
  (test-mark)
  (test-line-through)
  (test-list-markers)
  (test-hr)
  (test-row-group-collapse)
  (test-colgroup-collapse)
  (test-col-collapse)
  (test-row-collapse)
  (test-rowspan-height)
  (test-col-span-width)
  (test-table-align-float)
  (test-caption-align)
  (test-marquee-presentational)
  (test-img-align)
  (test-frameborder)
  (test-align-hr-legend)
  (test-body-margin)
  (test-table-background)
  (test-body-presentational)
  (test-disclosure-open)
  (test-dotted-underline)
  (test-optgroup-list)
  (test-fieldset-disabled)
  (test-progress-indeterminate)
  (test-progress-fallback)
  (test-canvas-fallback)
  (test-canvas-size)
  (test-meter-color)
  (test-meter-fallback)
  (test-textarea-wrap)
  (test-input-size)
  (test-textarea-size)
  (test-placeholder)
  (test-number-placeholder-align)
  (test-disabled)
  (test-dir-attr)
  (test-bdi-direction)
  (test-dir-auto-neutral)
  (test-dir-auto-isolate)
  (test-dir-isolate)
  (test-dir-auto-pre-paragraph)
  (test-dir-auto-textarea-paragraph)
  (test-hidden-attr)
  (test-hidden-until-found)
  (test-hidden-until-found-named-background)
  (test-reversed-list)
  (test-hr-color)
  (test-hr-color-fallback)
  (test-image-border)
  (test-hspace)
  (test-br-clear)
  (test-br-clear-following-block)
  (test-list-type-attr)
  (test-li-type-attr)
  (test-ol-circle-type-ignored)
  (test-ul-none-type)
  (test-list-style-position-quirks)
  (test-nowrap-attr)
  (test-hr-size)
  (test-hr-width-center)
  (test-hr-width-dimension)
  (test-q)
  (test-blockquote)
  (test-nested-q)
  (test-dl)
  (test-figure)
  (test-small)
  (test-big)
  (test-u-ins)
  (test-overline)
  (test-underline-and-overline)
  (test-underline-and-line-through)
  (test-text-decoration-color)
  (test-text-underline-offset)
  (test-text-decoration-thickness)
  (test-text-decoration-dashed)
  (test-text-decoration-wavy)
  (test-text-decoration-double)
  (test-text-decoration-dotted)
  (test-text-shadow)
  (test-text-shadow-two)
  (test-linear-gradient)
  (test-linear-gradient-right)
  (test-linear-gradient-angle)
  (test-linear-gradient-stop)
  (test-radial-gradient)
  (test-radial-gradient-closest-side)
  (test-radial-gradient-at-corner)
  (test-repeating-linear-gradient)
  (test-code-font)
  (test-tt)
  (test-nobr)
  (test-text-overflow)
  (test-overflow-wrap)
  (test-word-break)
  (test-caption-wraps)
  (test-kerning)
  (test-pre-lines)
  (test-normal-line-height)
  (test-default-serif)
  (test-justify)
  (test-collapsed-cell-half)
  (test-em)
  (test-border-collapse)
  (test-border-spacing)
  (test-colspan)
  (test-rowspan)
  (test-table-valign)
  (test-table-valign-middle)
  (test-table-auto-width)
  (test-caption)
  (test-caption-bottom)
  (test-empty-cells)
  (test-list-style-inside)
  (test-list-style-square)
  (test-list-style-circle)
  (test-list-style-image)
  (test-list-style-image-none)
  (test-background-clip-last-layer)
  (test-background-clip-content)
  (test-background-clip-padding)
  (test-background-image-clip-content)
  (test-background-origin-content)
  (test-background-origin-border)
  (test-background-image-clip-padding)
  (test-background-repeat-space)
  (test-background-repeat-round)
  (test-object-position-right)
  (test-object-position-bottom)
  (test-object-position-left-bottom)
  (test-object-position-percent)
  (test-aspect-ratio)
  (test-aspect-ratio-width)
  (test-aspect-ratio-content)
  (test-aspect-ratio-image)
  (test-aspect-ratio-image-height)
  (test-wbr)
  (test-address)
  (test-tab-size)
  (test-hidden-input)
  (test-object-fallback)
  (test-noembed-param)
  (test-bdo-rtl)
  (test-ruby-annotation-box)
  (test-ruby-rtc)
  (test-ruby-rb)
  (test-ruby-spread)
  (test-ruby)
  (test-table-size-attr)
  (test-table-cell-zero-width)
  (test-table-zero-width)
  (test-valign-attr)
  (test-align-attr)
  (test-bgcolor)
  (test-table-cell-attrs)
  (test-border-color-shorthand)
  (test-border-image-outset)
  (test-table-bordercolor)
  (test-table-frame)
  (test-table-rules)
  (test-table-border-attr)
  (test-table-border-invalid)
  (test-table-direction)
  (test-table-block-row-height)
  (test-frameset)
  (test-frameset-large-cols)
  (test-embed-paint)
  (test-embed-size)
  (test-obsolete-tail)
  (test-listing-abbr)
  (test-font-marquee)
  (test-replaced-widgets)
  (test-check-line)
  (test-disabled-check)
  (test-checkbox-round)
  (test-radio-shape)
  (test-radio-group)
  (test-label-activation)
  (test-check-paint)
  (test-select-arrow)
  (test-circle-marker)
  (test-disabled-button)
  (test-button-border)
  (test-textarea-grip)
  (test-password-paint)
  (test-image-input)
  (test-select-list)
  (test-select-empty-hidden-option)
  (test-select-sizing-blank-option)
  (test-select-line-height-block-size)
  (test-select-button-min-height)
  (test-select-display-inline)
  (test-select-text-decoration)
  (test-select-last-selected)
  (test-optgroup-disabled)
  (test-selectedcontent)
  (test-base-select-min-size)
  (test-output-value)
  (test-option-label)
  (test-button-label)
  (test-math-operator)
  (test-math-script)
  (test-math-fraction)
  (test-math-sqrt)
  (test-math-root)
  (test-math-display)
  (test-math-subsup)
  (test-math-limit)
  (test-math-underover)
  (test-math-enclose)
  (test-math-color)
  (test-math-size)
  (test-math-space)
  (test-math-table)
  (test-math-multiscripts)
  (test-math-padded)
  (test-math-hidden)
  (test-disclosure-marker)
  (test-ordered-marker)
  (test-file-input-paint)
  (test-file-input-filename-and-multiple)
  (test-range-color-paint)
  (test-range-step-alignment)
  (test-gauge-paint)
  (test-text-input-border)
  (test-time-paint)
  (test-date-input)
  (test-month-week)
  (test-time-input)
  (test-control-baseline)
  (test-input-widgets)
  (test-check-submit)
  (test-open-details)
  (test-fieldset-border)
  (test-fieldset-details)
  (test-legend-out-of-flow)
  (test-fieldset-border-gap-margin)
  (test-fieldset-border-gap-relative)
  (test-legend-position-relative)
  (test-legend-auto-margins)
  (test-legend-block-margins)
  (test-legend-margin-content-edge)
  (test-legend-display-blockify)
  (test-legend-tall-fieldset)
  (test-fieldset-border-radius-alpha)
  (test-all-initial-fieldset)
  (test-fieldset-containing-block)
  (test-fieldset-content-rtl)
  (test-fieldset-list-item)
  (test-legend-list-item-numbering)
  (test-fieldset-painting-order)
  (test-fieldset-grid-template)
  (test-margin-unit)
  (test-smaller-headings)
  (test-br-and-center)
  (test-text-indent)
  (test-letter-spacing)
  (test-word-spacing)
  (test-text-transform)
  (test-form-control-text-transform)
  (test-visibility-hidden)
  (test-outline)
  (test-outline-dashed)
  (test-outline-dotted)
  (test-outline-double)
  (test-border-double)
  (test-border-groove)
  (test-border-ridge)
  (test-border-inset)
  (test-border-outset)
  (test-solid-border-rows)
  (test-outline-offset)
  (test-box-shadow)
  (test-inset-shadow)
  (test-two-shadows)
  (test-float-left)
  (test-float-right)
  (test-clear-both)
  (test-relative)
  (test-relative-text)
  (test-auto-margin)
  (test-margin-left-auto)
  (test-margin-collapse)
  (test-parent-child-margin)
  (test-parent-child-bottom-margin)
  (test-margin-separation)
  (test-margin-bottom-separation)
  (test-float-both)
  (test-float-below)
  (test-br)
  (test-br-tight-lines)
  (test-br-inline-block-alignment)
  (test-nested-inline)
  (test-link-underline)
  (test-link-underline-nested)
  (test-inline-image-baseline)
  (test-inline-image-middle)
  (test-colspan-percent)
  (test-input-image-percent)
  (test-svg-percent)
  (test-canvas-percent)
  (test-img-percent-height)
  (test-img-percent)
  (test-cell-percent)
  (test-col-percent)
  (test-align-middle)
  (test-div-align-blocks)
  (test-rowspan-zero)
  (test-marquee-spacing)
  (test-marquee-used-spacing)
  (test-marquee-min-intrinsic-size)
  (test-row-group-background)
  (test-row-background)
  (test-colgroup-background)
  (test-col-background)
  (test-col-bgcolor)
  (test-row-group-valign)
  (test-row-group-align)
  (test-input-image-align)
  (test-input-image-align-right)
  (test-input-image-inline-alt)
  (test-input-border-radius)
  (test-replaced-align)
  (test-iframe-margin)
  (test-frame-margin)
  (test-frame-src)
  (test-iframe-image)
  (test-object-html)
  (test-iframe-src)
  (test-iframe-srcdoc)
  (test-srcset-density)
  (test-srcset-density-correction)
  (test-srcset-sizes)
  (test-srcset-width-density)
  (test-srcset-width)
  (test-img-srcset)
  (test-picture-source)
  (test-picture-source-type-parameters)
  (test-video-poster)
  (test-video-fallback)
  (test-object-image)
  (test-nested-object-fallback)
  (test-audio-control-parts)
  (test-audio-controls)
  (test-audio-fallback)
  (test-table-layout-fixed)
  (test-popover)
  (test-details-no-summary)
  (test-details-content-pseudo-attr)
  (test-details-subgrid-display-contents)
  (test-details-flex-content-box)
  (test-details-content-background)
  (test-details-content-visibility)
  (test-details-hidden-first-summary)
  (test-details-direct-summary-marker)
  (test-details-group-insertion)
  (test-image-one-axis)
  (test-image-alt)
  (test-image-alt-non-image-source)
  (test-image-alt-clip)
  (test-svg-text)
  (test-svg-default)
  (test-svg)
  (test-selectors-and-cascade)
  (test-headingoffset-headingreset)
  (test-flex)
  (test-flex-wrap)
  (test-flex-wrap-reverse)
  (test-flex-align-content)
  (test-flex-align-content-end)
  (test-flex-align-content-between)
  (test-flex-align-content-around)
  (test-flex-align-content-evenly)
  (test-grid-and-calc)
  (test-absolute-and-media)
  (test-paint-and-speed)
  (format t "~&All engine tests passed.~%")
  t)
