;;; HTML rendering. Each generated case closes over its own arguments.
(in-package :closure.engine)

(defun html-by-tag (tags check &optional (prefix "html/"))
  (dolist (name tags)
    (let ((tag name))
      (add-case (concatenate 'string prefix tag) (lambda () (funcall check tag))))))

(defun html-reftests (cases)
  ;; Keep the reference independent of the HTML feature being exercised.
  (dolist (row cases)
    (destructuring-bind (id actual reference &optional (css "")) row
      (add-case (concatenate 'string "html/" id)
                (lambda () (same-paint actual reference css))))))

(defun html-word (root word)
  (when root
    (if (and (eq (box-kind root) :text) (equal (box-text root) word))
        root
        (some (lambda (child) (html-word child word)) (box-children root)))))

(defun html-size-p (box width height)
  (and box (= (box-w box) width) (= (box-h box) height)))

(defun html-center (box)
  (+ (box-x box) (/ (box-w box) 2)))

(defun html-baseline (box)
  (+ (box-y box) (box-baseline box)))

;;; Disclosure widgets

(deftest "html/details/first-summary"
  (let* ((root (test-layout "<details id=x>before<div>secret</div><summary>first</summary>
                             <summary>second</summary>after</details><div>outside</div>"))
         (details (find-box root "x")))
    (and (html-word details "first") (html-word root "outside")
         (notany (lambda (word) (html-word root word)) '("before" "secret" "second" "after"))
         ;; A hidden second summary must not even reserve a line.
         (= (box-h details) (box-h (test-box "<details id=x><summary>first</summary></details>"))))))

(deftest "html/summary/marker"
  (flet ((row (attrs)
           (test-box (format nil "<details ~a><summary id=x>Info</summary></details>" attrs))))
    (let ((closed (row "")) (open (row "open")))
      (and (eq (box-marker closed) :disclosure-closed)
           (eq (box-marker open) :disclosure-open)
           (> (box-x (html-word closed "Info")) (box-x closed))))))

(deftest "html/summary/only-first-has-marker"
  (let* ((root (test-layout "<details open><summary>first</summary><div>body</div>
                             <summary id=x>second</summary></details>"))
         (second (find-box root "x")))
    (and (< (box-y (html-word root "first")) (box-y (html-word root "body"))
            (box-y (html-word second "second")))
         (member (box-marker second) '(nil :none)))))

(deftest "html/details/exclusive-group"
  (let ((root (test-layout "<details name=g open><summary>A</summary>one</details>
                            <details name=g open><summary>B</summary>two</details>")))
    (and (html-word root "one") (html-word root "B") (not (html-word root "two")))))

;;; Metadata and author styles. Use a real, ephemeral local resource. A missing
;;; stylesheet must not make the negative rel/media cases pass.

(defmacro with-html-resource ((url extension source) &body body)
  (let ((path (gensym)) (stream (gensym)))
    `(uiop:with-temporary-file (:pathname ,path :stream ,stream :type ,extension)
       (write-string ,source ,stream)
       (finish-output ,stream)
       (let ((,url (concatenate 'string "file://" (namestring ,path))))
         ,@body))))

(defun html-link-width (url attrs)
  (box-w (test-box (format nil "<link ~a href='~a'><div id=x>target</div>" attrs url))))

(deftest "html/link/rel-token"
  (with-html-resource (url "css" "#x { width: 47px }")
    (and (= 47 (html-link-width url "rel='author&#9;StYlEsHeEt help'"))
         (= 320 (html-link-width url "rel='notstylesheet stylesheet-extra'")))))

(deftest "html/link/media"
  (with-html-resource (url "css" "#x { width: 47px }")
    (and (= 47 (html-link-width url "rel=stylesheet media=screen"))
         (= 320 (html-link-width url "rel=stylesheet media=print")))))

(deftest "html/link/disabled"
  (with-html-resource (url "css" "#x { width: 47px }")
    (and (= 47 (html-link-width url "rel=stylesheet"))
         (= 320 (html-link-width url "rel=stylesheet disabled")))))

(deftest "html/style/media"
  (flet ((width (media)
           (box-w (test-box (format nil "<style media='~a'>#x{width:43px}</style><div id=x>target</div>"
                                    media)))))
    (and (= (width "screen and (min-width: 320px)") 43)
         (= (width "(min-width: 321px)") 320)
         (= (width "print") 320))))

(deftest "html/style/non-css"
  (= 37 (box-w (test-box "<style>#x{width:37px}</style>
                          <style type='text/plain'>#x{width:71px}</style><div id=x>target</div>"))))

(deftest "html/base/first-href"
  (with-html-resource (url "css" "#x{width:58px}")
    (let ((end (1+ (position #\/ url :from-end t))))
      (= 58 (box-w (test-box
                    (format nil "<base target=_self><base href='~a'><base href='file:///unused/'>
                                 <link rel=stylesheet href='~a'><div id=x>target</div>"
                            (subseq url 0 end) (subseq url end))))))))

(deftest "html/title"
  (let ((root (test-layout "<title> A   &amp;   B </title><div>visible</div>")))
    (and (equal (document-title root) "A & B")
         (html-word root "visible") (not (html-word root "A")))))

(deftest "html/html"
  (let* ((root (test-layout "<html lang=en-US><body><div id=x>child</div></body></html>"
                            "html{padding:12px} div:lang(en){height:25px}"))
         (child (find-box root "x")))
    (and (= (box-x child) 12) (= (box-y child) 12) (html-size-p child 296 25))))

(html-reftests
 '(("head" "<head><title>hidden</title><style>p{color:red}</style></head><body><p>shown</p>"
           "<p style='color:red'>shown</p>")
   ("meta" "<meta name=description content='secret'><body>shown" "shown"
           "meta{width:45px;height:20px;background:red}")
   ("body" "<body text=red>red <span style='color:blue'>blue</span></body>"
           "<div style='color:red'>red <span style='color:blue'>blue</span></div>")
   ("div/hidden" "<div hidden=false>hidden</div><div>visible</div>" "<div>visible</div>")
   ("div/hidden-until-found" "<div hidden=until-found>hidden</div><div>visible</div>"
                            "<div></div><div>visible</div>" "div{border:2px solid blue}")
   ("div/popover" "<div popover>closed</div>shown" "shown")
   ("div/inert" "<div inert>still rendered</div>" "<div>still rendered</div>")))

;;; Sections and flow content

(html-by-tag
 '("article" "section" "nav" "aside" "header" "footer" "main" "search" "div" "form")
 (lambda (tag)
   (let* ((root (test-layout (format nil "before<~a id=x>inside</~a>after" tag tag)))
          (box (find-box root "x")))
     (and (= (box-w box) 320) (plusp (box-h box))
          (< (box-y (html-word root "before")) (box-y (html-word box "inside"))
             (box-y (html-word root "after")))))))

(html-by-tag
 '("h1" "h2" "h3" "h4" "h5" "h6")
 (lambda (tag)
   (let* ((level (digit-char-p (char tag 1)))
          (box (test-box (format nil "<~a id=x>Title</~a>" tag tag)))
          (word (html-word box "Title"))
          (size (* 16 (nth (1- level) '(2 1.5d0 1.17d0 1 0.83d0 0.67d0)))))
     (and (= (box-w box) 320) (plusp (box-y box))
          (< (abs (- (computed-font-size (box-style word)) size)) 0.1d0)
          (eq :bold (computed-font-weight (box-style word)))))))

(html-reftests
 '(("hgroup" "<hgroup><h2>Title</h2><p>Subtitle</p></hgroup>next"
             "<div><h2>Title</h2><p>Subtitle</p></div>next"
             "hgroup,div{border:2px solid red}")
   ("address" "<address>Contact</address>after" "<div style='font-style:italic'>Contact</div>after")
   ("p" "before<p>paragraph</p>after" "before<div style='margin:1em 0'>paragraph</div>after")
   ("blockquote" "<blockquote>quoted</blockquote>after" "<div style='margin:1em 40px'>quoted</div>after")
   ("figure" "<figure>figure</figure>after" "<div style='margin:1em 40px'>figure</div>after")
   ("figcaption" "<figure>image<figcaption>caption</figcaption></figure>"
                 "<figure>image<div>caption</div></figure>")
   ("dl" "before<dl><dt>term</dt><dd>meaning</dd></dl>after"
         "before<div style='margin:1em 0'><dt>term</dt><dd>meaning</dd></div>after")
   ("dt" "<dl><dt>first<dt>second<dd>definition</dl>"
         "<dl><div>first</div><div>second</div><dd>definition</dd></dl>")))

(deftest "html/dd"
  (let ((root (test-layout "<dl><dt>term<dd>definition</dl>")))
    (and (= 40 (- (box-x (html-word root "definition")) (box-x (html-word root "term"))))
         (> (box-y (html-word root "definition")) (box-y (html-word root "term"))))))

(deftest "html/hr"
  (let* ((root (test-layout "<hr width=80 id=x><hr width=80 align=right id=y>"))
         (center (find-box root "x")) (right (find-box root "y")))
    (and (= 160 (html-center center)) (plusp (box-h center))
         (= 320 (+ (box-x right) (box-w right))) (< (box-y center) (box-y right)))))

(html-by-tag
 '("pre" "listing")
 (lambda (tag)
   (same-paint (format nil "<~a>~%one  two~%three</~a>" tag tag)
               (format nil "<div>one  two~%three</div>")
               "div,pre,listing{font-size:16px}div{white-space:pre;margin:1em 0;font-family:monospace}")))

(html-by-tag
 '("ul" "menu" "dir")
 (lambda (tag)
   (let ((item (test-box (format nil "<!DOCTYPE html><~a><li id=x>item</li></~a>" tag tag))))
     (and (eq (box-marker item) :disc) (= (box-x (html-word item "item")) 40)))))

(deftest "html/ol/reversed"
  (let ((root (test-layout "<ol reversed type=A start=27><li id=x>one<li id=y>two</ol>")))
    (and (equal "AA." (box-marker (find-box root "x")))
         (equal "Z." (box-marker (find-box root "y"))))))

(deftest "html/li/value"
  (let ((root (test-layout "<ol><li>first<li id=x value=9>nine<li id=y>ten</ol>")))
    (and (equal "9." (box-marker (find-box root "x")))
         (equal "10." (box-marker (find-box root "y"))))))

;;; Inline semantics and line breaking

(deftest "html/a/hit"
  (let* ((root (test-layout "<a href='#dest'><b>hit</b></a> <a>plain</a>"))
         (hit (html-word root "hit")) (plain (html-word root "plain")))
    (and (equal "#dest" (link-href (hit-test root (html-center hit) (+ (box-y hit) 2))))
         (not (link-href (hit-test root (html-center plain) (+ (box-y plain) 2)))))))

(dolist (group '(("font-style:italic" "em" "i" "cite" "dfn" "var")
                 ("font-weight:bold" "b" "strong")
                 ("text-decoration:line-through" "s" "del" "strike")
                 ("text-decoration:underline" "u" "ins")
                 ("font-family:monospace" "code" "samp" "kbd" "tt")
                 ("background:yellow;color:black" "mark")))
  (let ((reference (format nil "A <span style='~a'>Sample</span> Z" (first group)))
        (css "span,code,samp,kbd,tt{font-size:16px}"))
    (html-by-tag
     (rest group)
     (lambda (tag)
       (let ((actual (format nil "A <~a>Sample</~a> Z" tag tag)))
         (and (same-paint actual reference css)
              (not (same-paint actual "A Sample Z" css))))))))

(html-by-tag
 '("abbr" "acronym")
 (lambda (tag)
   (let ((actual (format nil "<~a title='World Wide Web'>WWW</~a>" tag tag)))
     (and (same-paint actual "<span style='text-decoration:underline dotted'>WWW</span>")
          (not (same-paint actual "WWW"))))))

(html-by-tag
 '("small" "big" "sub" "sup")
 (lambda (tag)
   (let* ((root (test-layout (format nil "normal <~a>other</~a>" tag tag)))
          (a (html-word root "normal")) (b (html-word root "other")))
     (and (if (equal tag "big") (> (box-h b) (box-h a)) (< (box-h b) (box-h a)))
          (cond ((equal tag "sub") (> (html-baseline b) (html-baseline a)))
                ((equal tag "sup") (< (html-baseline b) (html-baseline a)))
                (t (= (html-baseline a) (html-baseline b))))))))

(html-reftests
 '(("a/link" "<a>plain</a> <a href='#x'>link</a>"
            "plain <span style='text-decoration:underline;color:#0000ee'>link</span>")
   ("q" "<div lang=en><q>outer <q>inner</q></q></div>" "<div>“outer ‘inner’”</div>")
   ("span" "one <span>two</span> three" "one two three")
   ("data" "A <data value=42>forty-two</data> B" "A forty-two B")
   ("time" "A <time datetime='2026-12-21'>today</time> B" "A today B")
   ("bdo" "A <bdo dir=rtl>abc</bdo> Z" "A cba Z")
   ("rp" "<ruby>base<rp>(</rp><rt>rt</rt><rp>)</rp></ruby>" "<ruby>base<rt>rt</rt></ruby>")
   ("rb" "<ruby><rb>base</rb><rt>rt</rt></ruby>" "<ruby>base<rt>rt</rt></ruby>")))

(deftest "html/bdi"
  ;; With no explicit dir, bdi derives its direction from the first strong character.
  (let ((root (test-layout "<bdi>123 אב</bdi><bdi>123 AB</bdi>" "bdi{display:block}")))
    (and (> (box-x (html-word root "אב")) 240)
         (< (box-x (html-word root "AB")) 80))))

(deftest "html/ruby"
  (let ((ruby (test-box "<ruby id=x>base<rt>rt</rt></ruby>")))
    (and (> (box-h ruby) (box-h (html-word ruby "base")))
         (< (abs (- (html-center (html-word ruby "base")) (html-center (html-word ruby "rt")))) 1))))

(deftest "html/rt"
  (let* ((root (test-layout "<ruby>base<rt>rt</rt></ruby>"))
         (base (html-word root "base")) (rt (html-word root "rt")))
    (and (< (box-y rt) (box-y base)) (< (box-h rt) (box-h base)))))

(deftest "html/rtc"
  (let ((root (test-layout "<ruby><rb>base</rb><rtc><rt>reading</rt></rtc></ruby>")))
    (and (plusp (box-w (html-word root "base"))) (plusp (box-w (html-word root "reading"))))))

(deftest "html/br"
  (let ((root (test-layout "first<br>second" "body{line-height:25px}")))
    (= 25 (- (box-y (html-word root "second")) (box-y (html-word root "first"))))))

(deftest "html/wbr"
  (let ((css "div{width:45px;font-family:monospace;font-size:16px}"))
    (and (> (box-h (test-box "<div id=x>abcd<wbr>efgh</div>" "x" css))
            (box-h (test-box "<div id=x>abcdefgh</div>" "x" css)))
         (same-paint "abcd<wbr>efgh" "abcdefgh"))))

(deftest "html/nobr"
  (let ((css "div{width:45px}"))
    (< (box-h (test-box "<div id=x><nobr>word word</nobr></div>" "x" css))
       (box-h (test-box "<div id=x>word word</div>" "x" css)))))

;;; Replaced content. A local PNG of known dimensions and color lets us test
;;; resource selection against CSS pixels, without a browser or a network.

(defun call-with-html-image (test)
  (uiop:with-temporary-file (:pathname path :type "png")
    (ensure-cairo)
    (let* ((*png-surfaces* (make-hash-table :test #'equal))
           (surface (cairo-image-surface-create 0 24 12))
           (cr (cairo-create surface)))
      (unwind-protect
           (progn
             (cairo-set-source-rgba cr 1d0 0d0 0d0 1d0)
             (cairo-paint cr)
             (cairo-surface-write-to-png surface (namestring path))
             (funcall test (concatenate 'string "file://" (namestring path))))
        (cairo-destroy cr)
        (cairo-surface-destroy surface)
        (loop for cached being the hash-values of *png-surfaces*
              do (cairo-surface-destroy cached))))))

(dolist (row '(("img" "<img src='~a'>")
               ("picture" "<picture><source media='(min-width:321px)' srcset='about:blank'>
                           <source media='(max-width:320px)' srcset='~a'><img alt='fallback'></picture>")
               ("source" "<picture><source type='image/not-png' srcset='about:blank'>
                          <source type='image/png' srcset='~a'><img alt='fallback'></picture>")
               ("img/srcset" "<img srcset='about:blank 2x, ~a 1x' alt='fallback'>")
               ("embed" "<embed src='~a' type='image/png' width=24 height=12>")
               ("object" "<object data='~a' type='image/png' width=24 height=12>fallback</object>")
               ("video/poster" "<video width=24 height=12 poster='~a'></video>")
               ("input/image" "<input type=image src='~a' alt='fallback'>")))
  (destructuring-bind (id markup) row
    (add-case (concatenate 'string "html/" id)
              (lambda ()
                (call-with-html-image
                 (lambda (url)
                   (same-paint (format nil markup url)
                               "<div style='width:24px;height:12px;background:red'></div>"
                               "img,picture,embed,object,video,input{display:block}")))))))

(deftest "html/img/intrinsic-ratio"
  (call-with-html-image
   (lambda (url)
     (html-size-p (test-box (format nil "<img id=x width=72 src='~a'>" url) "x" "img{width:48px}")
                  48 24))))

(deftest "html/img/density-correction"
  (call-with-html-image
   (lambda (url)
     (html-size-p (test-box (format nil "<img id=x srcset='~a 2x'>" url)) 12 6))))

(deftest "html/img/sizes"
  (call-with-html-image
   (lambda (url)
     (html-size-p
      (test-box (format nil "<img id=x sizes='(min-width:400px) 60px, 36px' srcset='~a 24w'>" url))
      36 18))))

(deftest "html/img/broken-alt"
  (flet ((image (alt)
           (test-box (format nil "<img id=x src='about:blank' alt='~a'>" alt))))
    (> (box-w (image "descriptive")) (box-w (image "a")) 0)))

(deftest "html/area/hit"
  (call-with-html-image
   (lambda (url)
     (let ((root (test-layout
                  (format nil "<img src='~a' usemap='#m'><map name=m>
                               <area shape=rect coords='0,0,10,10' href='#left'>
                               <area shape=default href='#right'></map>" url)
                  "img{display:block}")))
       (and (equal "#left" (link-href (hit-test root 5 5)))
            (equal "#right" (link-href (hit-test root 19 5))))))))

(deftest "html/iframe/srcdoc"
  (with-html-resource (url "html" "<body style='margin:0'><div style='height:30px;background:red'></div>")
    (let ((css "iframe{display:block;width:40px;height:20px;border:0}")
          (actual (format nil "<iframe src='~a' srcdoc='<body style=margin:0><div style=height:30px;background:blue></div>'></iframe>" url)))
      (and (same-paint actual "<div style='width:40px;height:20px;background:blue'></div>" css)
           (same-paint (format nil "<iframe src='~a'></iframe>" url)
                       "<div style='width:40px;height:20px;background:red'></div>" css)))))

(deftest "html/audio/controls"
  (let ((root (test-layout "<audio id=a>fallback</audio><audio controls id=b>fallback</audio>")))
    (and (not (find-box root "a")) (not (html-word root "fallback"))
         (plusp (box-w (find-box root "b"))) (plusp (box-h (find-box root "b")))
         (same-paint "<audio controls></audio>" "<audio controls>fallback</audio>"))))

(html-reftests
 '(("map" "A <map name=m><area shape=default href='#x' alt='secret'>visible</map> B" "A visible B")
   ("object/fallback" "<object><strong>fallback</strong></object>" "<strong>fallback</strong>")
   ("object/unsupported" "<object type='application/x-no-handler' data='about:blank'>fallback</object>"
                         "fallback")
   ("video" "<video width=40 height=20>fallback</video>after"
            "<div style='width:40px;height:20px;background:blue'></div>after"
            "video{display:block;background:blue}")
   ("track" "<video><track default kind=captions src='about:blank'></video>after"
            "<video></video>after"
            "video{width:80px;height:40px;background:blue}track{display:block;width:10px;height:10px;background:red}")
   ("canvas" "<canvas width=40 height=20>fallback</canvas>after"
             "<div style='width:40px;height:20px;background:blue'></div>after"
             "canvas{display:block;background:blue}")))

(deftest "html/canvas/default-size"
  (and (html-size-p (test-box "<canvas id=x></canvas>") 300 150)
       (html-size-p (test-box "<canvas id=x width=80 height=40 style='width:60px;height:20px'></canvas>")
                    60 20)))

;;; Tables

(deftest "html/table"
  (let* ((root (test-layout "<table width=200 cellspacing=6 cellpadding=4>
                             <tr><td id=a>left<td id=b>right</table>"))
         (a (find-box root "a")) (b (find-box root "b")))
    (and (= 6 (box-x a) (- (box-x b) (box-x a) (box-w a)))
         (= 4 (- (box-x (html-word a "left")) (box-x a)))
         (= 200 (+ (box-x b) (box-w b) 6)))))

(deftest "html/caption"
  (let* ((root (test-layout "<table width=200><caption>Title</caption><tr><td>body</table>"))
         (title (html-word root "Title")))
    (and (< (abs (- 100 (html-center title))) 1)
         (< (box-y title) (box-y (html-word root "body"))))))

(deftest "html/col"
  (let ((root (test-layout "<table width=200 cellspacing=0><col width='30%'><col>
                            <tr><td id=a>A<td id=b>B</table>")))
    (and (= 60 (box-w (find-box root "a"))) (= 140 (box-w (find-box root "b"))))))

(html-reftests
 '(("colgroup" "<table><colgroup span=2 bgcolor=red></colgroup><tr><td>A<td>B<td>C</table>"
               "<table><tr><td style='background:red'>A<td style='background:red'>B<td>C</table>"
               "table{border-spacing:0}")
   ("tbody" "<table><tbody align=right><tr><td>A<tr><td align=left>B</tbody></table>"
            "<table><tr><td style='text-align:right'>A<tr><td>B</table>" "table{width:160px}")
   ("tr" "<table><tr bgcolor=red><td>A<td bgcolor=blue>B</table>"
         "<table><tr><td style='background:red'>A<td style='background:blue'>B</table>"
         "table{border-spacing:0}")))

(deftest "html/thead"
  (let ((root (test-layout "<table><tbody><tr><td>body</tbody><thead><tr><th>head</thead></table>")))
    (< (box-y (html-word root "head")) (box-y (html-word root "body")))))

(deftest "html/tfoot"
  (let ((root (test-layout "<table><tfoot><tr><td>foot</tfoot><tbody><tr><td>body</table>")))
    (> (box-y (html-word root "foot")) (box-y (html-word root "body")))))

(deftest "html/td/colspan"
  (let* ((root (test-layout "<table><tr><td id=x colspan=2>both<tr><td id=a>A<td id=b>B</table>"))
         (both (find-box root "x")) (a (find-box root "a")) (b (find-box root "b")))
    (and (= (box-x both) (box-x a)) (< (box-x a) (box-x b))
         (= (+ (box-x both) (box-w both)) (+ (box-x b) (box-w b))))))

(deftest "html/td/rowspan-zero"
  (let* ((root (test-layout "<table><tbody><tr><td id=x rowspan=0>A<td>B<tr><td id=y>C
                             <tbody><tr><td id=z>D</table>"))
         (a (find-box root "x")) (c (find-box root "y")) (d (find-box root "z")))
    (and (= (box-x a) (box-x d)) (< (box-x a) (box-x c))
         (= (+ (box-y a) (box-h a)) (+ (box-y c) (box-h c))))))

(deftest "html/th"
  (let* ((cell (test-box "<table width=180><tr><th id=x>Title</table>"))
         (title (html-word cell "Title")))
    (and (< (abs (- (html-center cell) (html-center title))) 1)
         (eq :bold (computed-font-weight (box-style title))))))

;;; Input states. The fixed prefix keeps a pair of blank controls from being
;;; mistaken for a paint difference (same-paint rejects blank references).

(defun html-paint-changes (a b)
  (not (same-paint (concatenate 'string "<div>.</div>" a)
                   (concatenate 'string "<div>.</div>" b))))

(defun html-input (type attrs)
  (format nil "<input type='~a' ~a>" type attrs))

(html-reftests
 '(("input/hidden" "A<input type=hidden value=secret>B" "AB")
   ("input/unknown-type" "<input type=unknown value=hello>" "<input type=text value=hello>")
   ("input/text" "<input type=text placeholder=hint value=hello>" "<input value=hello>")
   ("input/search" "<input type=search value='one&#10;two'>" "<input type=search value=onetwo>")
   ("input/tel" "<input type=tel value='12&#13;34'>" "<input type=tel value=1234>")
   ("input/url" "<input type=url value='  about:blank  '>" "<input type=url value='about:blank'>")
   ("input/email" "<input type=email multiple value=' a@b.co , c@d.co '>"
                  "<input type=email multiple value='a@b.co,c@d.co'>")
   ("input/submit" "<input type=submit>" "<input type=submit value=Submit>")
   ("input/reset" "<input type=reset>" "<input type=reset value=Reset>")
   ("input/radio-group" "<input type=radio name=g checked><input type=radio name=g checked>"
                        "<input type=radio name=g><input type=radio name=g checked>")))

(html-by-tag
 '("text" "search" "tel" "url" "email")
 (lambda (type)
   (and (html-paint-changes (html-input type "placeholder=hint") (html-input type ""))
        (html-paint-changes (html-input type "value=one") (html-input type "value=two"))
        (> (box-w (test-box (html-input type "id=x size=16")))
           (box-w (test-box (html-input type "id=x size=4"))))))
 "html/input/value-and-size-")

(dolist (row '(("number" "12" "12px")
               ("date" "2024-02-29" "2023-02-29")
               ("month" "2024-08" "2024-13")
               ("week" "2024-W02" "2024-W54")
               ("time" "11:45" "24:01")
               ("datetime-local" "2024-11-10T15:30" "2024-11-10T15:30Z")))
  (destructuring-bind (type valid invalid) row
    (add-case (concatenate 'string "html/input/" type)
              (lambda ()
                (flet ((field (value) (html-input type (format nil "value='~a'" value))))
                  (and (html-paint-changes (field valid) (field ""))
                       (same-paint (field invalid) (field ""))))))))

(deftest "html/input/password"
  (and (same-paint "<input type=password value=iiii>" "<input type=password value=WWWW>")
       (html-paint-changes "<input type=password value=iiii>" "<input type=password value=ii>")))

(deftest "html/input/button"
  (> (box-w (test-box "<input id=x type=button value='longer label'>"))
     (box-w (test-box "<input id=x type=button value=go>")) 0))

(html-by-tag
 '("checkbox" "radio")
 (lambda (type)
   (and (html-paint-changes (html-input type "checked") (html-input type ""))
        (html-paint-changes (html-input type "checked") (html-input type "checked disabled"))
        (same-paint (html-input type "checked=false") (html-input type "checked"))))
 "html/input/")

(deftest "html/input/file"
  (and (same-paint "<input type=file value='example.txt'>" "<input type=file>")
       (html-paint-changes "<input type=file>" "<input type=file multiple>")))

(deftest "html/input/range"
  (and (same-paint "<input type=range min=10 max=20>" "<input type=range min=10 max=20 value=15>")
       (same-paint "<input type=range value=105>" "<input type=range value=100>")
       (html-paint-changes "<input type=range value=10>" "<input type=range value=90>")))

(deftest "html/input/range-step"
  (and (same-paint "<input type=range step=10 value=35>" "<input type=range step=10 value=40>")
       (html-paint-changes "<input type=range step=10 value=30>" "<input type=range step=10 value=40>")))

(deftest "html/input/color"
  (and (same-paint "<input type=color value=invalid>" "<input type=color value='#000000'>")
       (html-paint-changes "<input type=color value='#cc0000'>" "<input type=color value='#00cc00'>")))

;; A selector matching everything is not evidence that the control state works.
(dolist (row '(("required" "required" "")
               ("disabled" "disabled" "readonly")
               ("read-only" "readonly" "")
               ("checked" "type=checkbox checked" "type=checkbox")
               ("placeholder-shown" "placeholder=hint" "placeholder=hint value=content")
               ("out-of-range" "type=number min=2 value=1" "type=number min=2 value=3")
               ("invalid" "pattern='[0-9]+' value=abc" "pattern='[0-9]+' value=345")
               ("valid" "type=email required value=a@b.co" "type=email required value=abc")))
  (destructuring-bind (state match miss) row
    (add-case
     (concatenate 'string "html/input/state-" state)
     (lambda ()
       (let ((root (test-layout
                    (format nil "<input ~a><div id=x></div><input ~a><div id=y></div>" match miss)
                    (format nil "div{height:9px}input:~a + div{height:39px}" state))))
         (and (= 39 (box-h (find-box root "x"))) (= 9 (box-h (find-box root "y")))))))))

;;; Forms and their other controls

(deftest "html/form/successful-controls"
  ;; Observe the encoded result without sending the request.
  (let* ((form (test-box "<form id=x method=post action=save>
                          <input name=q value='two words'><input name=skip disabled value=no>
                          <input name=pick type=checkbox checked value=yes>
                          <input name=other type=checkbox><button name=go value=ok>Go</button></form>"))
         (element (box-element form)))
    (multiple-value-bind (method url body)
        (form-request element (find-element element "button") "file:///forms/page.html")
      (and (eq method :post) (equal url "file:///forms/save")
           (equal body "q=two+words&pick=yes&go=ok")))))

(deftest "html/label/activation"
  (let ((actual "<label id=l for=c>Enable</label><input id=c type=checkbox>
                 <script>document.getElementById('l').click()</script>"))
    (and (same-paint actual "<label for=c>Enable</label><input id=c type=checkbox checked>")
         (html-paint-changes actual "<label for=c>Enable</label><input id=c type=checkbox>"))))

(deftest "html/button"
  (and (> (box-w (test-box "<button id=x>Longer label</button>"))
          (box-w (test-box "<button id=x>Go</button>")) 0)
       (html-paint-changes "<button>Go</button>" "<button disabled>Go</button>")))

(deftest "html/select/size"
  (flet ((height (attrs)
           (box-h (test-box (format nil "<select id=x ~a><option>one<option>two</select>" attrs)))))
    (and (> (height "size=4") (height "size=2") (height ""))
         (> (height "multiple") (height "")))))

(deftest "html/select/selection"
  (let ((first "<select><option>red<option>blue</select>")
        (second "<select><option>red<option selected>blue</select>"))
    (and (html-paint-changes first second)
         (same-paint second "<select><option selected>red<option selected>blue</select>"))))

(deftest "html/option/label"
  (let ((css "select{width:160px}"))
    (and (same-paint "<select><option value='v' label='shown'>ignored</select>"
                     "<select><option>shown</select>" css)
         (not (same-paint "<select><option>shown</select>" "<select><option>v</select>" css)))))

(deftest "html/optgroup"
  (> (box-w (test-box "<select id=x><optgroup label='Longer group'><option>one</optgroup></select>"))
     (box-w (test-box "<select id=x><option>one</select>")) 0))

(deftest "html/optgroup/disabled"
  (let ((actual "<select><optgroup disabled label=g><option>one</optgroup><option>two</select>"))
    (and (same-paint actual "<select><optgroup disabled label=g><option>one</optgroup>
                             <option selected>two</select>")
         (html-paint-changes actual "<select><optgroup label=g><option>one</optgroup><option>two</select>"))))

(deftest "html/selectedcontent"
  ;; A customizable select clones the chosen option's subtree into its button.
  (let ((root (test-layout "<select><button><selectedcontent id=c></selectedcontent></button>
                            <option>one</option><option selected><span>two</span></option></select>
                            <div id=out></div><script>document.getElementById('out').textContent =
                            document.getElementById('c').textContent</script>"
                           "select{appearance:base-select}")))
    (html-word (find-box root "out") "two")))

(deftest "html/textarea/rows-cols"
  (let ((small (test-box "<textarea id=x rows=2 cols=5></textarea>"))
        (large (test-box "<textarea id=x rows=4 cols=15></textarea>")))
    (and (> (box-w large) (box-w small) 0) (> (box-h large) (box-h small) 0))))

(deftest "html/textarea/value"
  (and (same-paint "<textarea placeholder=hint>&#10;value</textarea>" "<textarea>value</textarea>")
       (html-paint-changes "<textarea placeholder=hint></textarea>" "<textarea placeholder=hint> </textarea>")))

(html-reftests
 '(("datalist" "A<datalist id=d><option>secret</option></datalist>B" "AB")
   ("output" "total <output id=x>old</output><script>document.getElementById('x').value='42'</script>"
             "total 42")
   ("select/value" "<select><option value=42>answer</select>" "<select><option>answer</select>")
   ("input/value-update" "<input id=x value=old><script>document.getElementById('x').value='new'</script>"
                         "<input value=new>")))

(deftest "html/progress"
  (and (same-paint "<progress value=12 max=10>fallback</progress>" "<progress value=1></progress>")
       (html-paint-changes "<progress value=0></progress>" "<progress value=1></progress>")
       (html-paint-changes "<progress></progress>" "<progress value=0></progress>")))

(deftest "html/meter"
  (and (same-paint "<meter min=10 max=20 value=15>fallback</meter>" "<meter value=0.5></meter>")
       (html-paint-changes "<meter value=0.8 low=0.2 high=0.6 optimum=0.9></meter>"
                           "<meter value=0.8 low=0.2 high=0.6 optimum=0.1></meter>")))

(deftest "html/fieldset/disabled"
  (let ((root (test-layout "<fieldset disabled><legend><input id=a></legend>
                            <input id=b><legend><input id=c></legend></fieldset>"
                           "input{width:32px}input:disabled{width:64px}")))
    (and (= 32 (box-w (find-box root "a")))
         (= 64 (box-w (find-box root "b")) (box-w (find-box root "c"))))))

(deftest "html/legend"
  (let* ((field (test-box "<fieldset id=x><legend id=l>Title</legend><div>body</div></fieldset>"))
         (legend (find-box field "l")))
    (and (< (box-w legend) (box-w field))
         (<= (box-y legend) (box-y field))
         (< (box-y legend) (box-y (html-word field "body"))))))

;;; Scripting, inert content, and shadow trees

(deftest "html/dialog"
  (let* ((root (test-layout "<dialog>closed</dialog><dialog id=x open>open</dialog><div id=y>after</div>"))
         (dialog (find-box root "x")))
    (and (not (html-word root "closed")) (html-word dialog "open")
         (= 160 (html-center dialog))
         (= (box-y dialog) (box-y (find-box root "y"))))))

(html-reftests
 '(("script" "<div id=x>old</div><script>document.getElementById('x').textContent='new'</script>"
             "<div>new</div>")
   ("script/data-block" "<div id=x>old</div><script type='text/plain'>document.getElementById('x').textContent='new'</script>"
                        "<div>old</div>")
   ("noscript" "<div>before</div><noscript><div>fallback</div></noscript>after" "<div>before</div>after")
   ("template" "<div id=x>old</div><template><style>#x{color:red}</style>hidden
                 <script>document.getElementById('x').textContent='new'</script></template>"
               "<div>old</div>")
   ("slot" "A <slot>fallback</slot> B" "A fallback B" "slot{padding:20px;background:red}")
   ("slot/assignment" "<div><template shadowrootmode=open>before <slot name=a>fallback</slot> after</template><span slot=a>chosen</span><span>unassigned</span></div>"
                      "<div>before <span>chosen</span> after</div>")))

;;; Obsolete features. Distinguish legacy presentation, ordinary inline
;;; fallback, and elements that must not contribute to rendering at all.

(deftest "html/frameset"
  (let* ((root (test-layout "<frameset border=0 cols='25%,*'><frame id=a>
                             <frameset border=0 rows='60,*'><frame id=b><frame id=c></frameset>
                             </frameset>"))
         (a (find-box root "a")) (b (find-box root "b")) (c (find-box root "c")))
    (and (html-size-p a 80 240) (html-size-p b 240 60) (html-size-p c 240 180)
         (= 80 (box-x b) (box-x c)) (= 60 (box-y c)))))

(deftest "html/frame"
  (with-html-resource (url "html" "<body style='margin:0'><div style='height:10px;background:red'></div>")
    (same-paint (format nil "<frameset cols='80,*' border=0><frame src='~a'><frame></frameset>" url)
                "<div style='height:10px;width:80px;background:red'></div>")))

(deftest "html/marquee"
  (let ((box (test-box "<marquee id=x width=90 height=30 hspace=12>some long scrolling text</marquee>")))
    (and (html-size-p box 90 30) (= 12 (box-x box))
         (= (box-y (html-word box "some")) (box-y (html-word box "text"))))))

(html-reftests
 '(("applet" "A <applet>fallback</applet> B" "A fallback B")
   ("bgsound" "A<bgsound src='about:blank'>B" "AB")
   ("noframes" "A<noframes><div>fallback</div></noframes>B" "AB")
   ("isindex" "A<isindex prompt='Search'>B" "AB")
   ("keygen" "A<keygen name=k>B" "AB")
   ("menuitem" "A <menuitem label='not-the-text'>item</menuitem> B" "A item B")
   ("nextid" "A<nextid n=12>B" "AB")
   ("noembed" "A<noembed>fallback</noembed>B" "AB")
   ("param" "<object><param name=k value=secret>fallback</object>" "fallback"
            "param{width:40px;height:20px;background:red}")
   ("plaintext" "<plaintext><b>one</b>  &amp;" "<pre>&lt;b&gt;one&lt;/b&gt;  &amp;amp;</pre>")
   ("xmp" "<xmp><i>one</i>  two</xmp>after" "<pre>&lt;i&gt;one&lt;/i&gt;  two</pre>after")
   ("basefont" "<basefont size=7 color=red>unchanged" "unchanged")
   ("blink" "A <blink>steady</blink> B" "A steady B")
   ("center" "<center>centered</center>left" "<div style='text-align:center'>centered</div>left")
   ("font" "<font color=red size=5>large</font> <font face=monospace style='font-size:16px'>fixed</font>"
           "<span style='color:red;font-size:24px'>large</span> <span style='font-family:monospace;font-size:16px'>fixed</span>")
   ("multicol" "A <multicol cols=2>one two</multicol> B" "A one two B")
   ("spacer" "A<spacer type=horizontal size=40>B" "AB")))
