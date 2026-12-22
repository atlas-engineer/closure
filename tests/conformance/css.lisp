;;; Small, independent CSS behavior tests. Check used geometry or pixels, not
;;; whether the parser retained the declaration. All sizes are CSS pixels.
(in-package :closure.engine)

(defun css-near-p (expected actual)
  (and (numberp actual) (< (abs (- expected actual)) 0.025d0)))

(defun css-geometry (id css &key x y w h (html "<main><div id=x></div></main>"))
  ;; Coordinates and dimensions refer to the border box.
  (add-case id
    (lambda ()
      (let ((box (test-box html "x" css)))
        (and box
             (or (null x) (css-near-p x (box-x box)))
             (or (null y) (css-near-p y (box-y box)))
             (or (null w) (css-near-p w (box-width box)))
             (or (null h) (css-near-p h (box-height box))))))))

(defun css-reftest (id actual reference &optional (css ""))
  (add-case id (lambda () (same-paint actual reference css))))

;;; Selectors. Each fixture has both a match and a near miss. Use a
;;; non-inherited property and normalize form controls and inline elements.
(defun css-selector-case (id selector html)
  (add-case id
    (lambda ()
      (let* ((css (format nil "#x,#y{display:block;padding:0;border:0;width:43px}
                               ~A{width:91px!important}" selector))
             (root (test-layout html css))
             (x (find-box root "x"))
             (y (find-box root "y")))
        (and x y (= 91 (box-width x)) (= 43 (box-width y)))))))

(css-selector-case "css/selectors/descendant" "main .item"
  "<main><section><div id=x class=item></div></section></main><div id=y class=item></div>")
(css-selector-case "css/selectors/child" "main > div"
  "<main><div id=x><div id=y></div></div></main>")
(css-selector-case "css/selectors/adjacent-ignores-text" "hr + div"
  "<hr>text<!-- gap --><div id=x></div><div id=y></div>")
(css-selector-case "css/selectors/subsequent-sibling" "hr ~ div"
  "<div id=y></div><hr><aside></aside><div id=x></div>")
(css-selector-case "css/selectors/escaped-class" ".item\\:new"
  "<div id=x class='item:new'></div><div id=y class=item></div>")
(css-selector-case "css/selectors/class-case" ".Card"
  "<!doctype html><div id=x class=Card></div><div id=y class=card></div>")
(css-selector-case "css/selectors/token" "[data-tag~=hot]"
  "<div id=x data-tag='hot new'></div><div id=y data-tag=hotter></div>")
(css-selector-case "css/selectors/dash-prefix" "[lang|=es]"
  "<div id=x lang=es-MX></div><div id=y lang=est></div>")
(css-selector-case "css/selectors/substrings" "[data-k^=ab][data-k*=cd][data-k$=ef]"
  "<div id=x data-k=abcdef></div><div id=y data-k=abcdefg></div>")
(css-selector-case "css/selectors/ascii-insensitive" "[data-k='Open' i]"
  "<div id=x data-k=OPEN></div><div id=y data-k=opened></div>")
(css-selector-case "css/selectors/negation-list" "div:not(.old, .used)"
  "<div id=x></div><div id=y class=used></div>")
(css-selector-case "css/selectors/forgiving-is" ":is(:unknown-pseudo, .new)"
  "<div id=x class=new></div><div id=y></div>")
(css-selector-case "css/selectors/has-child" "section:has(> img)"
  "<section id=x><img alt=''></section><section id=y><div><img alt=''></div></section>")
(css-selector-case "css/selectors/has-next" "div:has(+ hr)"
  "<div id=y></div><div id=x></div><hr>")
(css-selector-case "css/selectors/root" ":root > body > div"
  "<div id=x><div id=y></div></div>")
(css-selector-case "css/selectors/empty" "div:empty"
  "<div id=x><!-- ignored --></div><div id=y>text</div>")
(css-selector-case "css/selectors/only-of-type" "div:only-of-type"
  "<section><hr><div id=x></div></section><div id=y></div><div></div>")
(css-selector-case "css/selectors/nth-negative-step" "div:nth-child(-2n + 3)"
  "<hr><div id=y></div><div id=x></div>")
(css-selector-case "css/selectors/nth-last" "div:nth-last-child(2)"
  "<div id=y></div><div id=x></div><hr>")
(css-selector-case "css/selectors/nth-of-type" "div:nth-of-type(2)"
  "<div id=y></div><hr><div id=x></div>")
(css-selector-case "css/selectors/nth-filtered" ":nth-child(2 of .visible)"
  "<div class=visible></div><div id=y></div><div class=visible id=x></div>")
(css-selector-case "css/selectors/language-inheritance" ":lang(fr)"
  "<main lang=fr-CA><div id=x></div><div id=y lang=en></div></main>")
(css-selector-case "css/selectors/direction" ":dir(rtl)"
  "<main dir=rtl><div id=x></div><div id=y dir=ltr></div></main>")
(css-selector-case "css/selectors/any-link" ":any-link"
  "<a id=x href='#target'>A</a><a id=y>B</a>")
(css-selector-case "css/selectors/checked" ":checked"
  "<input type=checkbox id=x checked><input type=checkbox id=y>")
(css-selector-case "css/selectors/required" ":required"
  "<input id=x required><input id=y>")
(css-selector-case "css/selectors/placeholder-shown" ":placeholder-shown"
  "<input id=x placeholder=A><input id=y placeholder=B value=C>")
(css-selector-case "css/selectors/out-of-range" ":out-of-range"
  "<input type=number id=x min=5 value=4><input type=number id=y min=5 value=5>")

;;; Syntax and cascade. A rejected declaration leaves its predecessor intact.
(css-geometry "css/syntax/recover-declaration"
  "div{width:37px; broken declaration; height:29px}" :w 37 :h 29)
(css-geometry "css/syntax/comments-between-tokens"
  "div{width:/**/37px; height:29px/**/!IMPORTANT; height:50px}" :w 37 :h 29)
(css-geometry "css/syntax/escaped-property" "div{w\\69 dth:37px}" :w 37)
(css-geometry "css/syntax/invalid-selector-list"
  "div{width:37px} div,:unknown-pseudo{width:99px}" :w 37)
(css-geometry "css/syntax/trailing-garbage" "div{width:37px;width:99px bogus}" :w 37)
(css-geometry "css/syntax/unitless-nonzero" "div{width:37px;width:99}"
  :html "<!doctype html><div id=x></div>" :w 37)
(css-geometry "css/syntax/negative-width" "div{width:37px;width:-5px}" :w 37)
(css-geometry "css/syntax/invalid-shorthand-is-atomic"
  "div{width:20px;height:10px;padding:3px;padding:6px -2px 8px}" :w 26 :h 16)
(css-geometry "css/cascade/source-order" "div{width:99px} div{width:37px}" :w 37)
(css-geometry "css/cascade/inline-important"
  "#x{width:99px!important}" :html "<div id=x style='width:37px!important'></div>" :w 37)
(css-geometry "css/cascade/important-over-inline"
  "div{width:37px!important}" :html "<div id=x style='width:99px'></div>" :w 37)
(css-geometry "css/cascade/where-zero-specificity"
  "div{width:37px} :where(#x){width:99px}" :w 37)
(css-geometry "css/cascade/is-max-specificity"
  ":is(#absent,div){width:37px} main > div{width:99px}" :w 37)
(css-geometry "css/cascade/matching-list-branch"
  "main > div{width:37px} #absent,div{width:99px}" :w 37)
(css-geometry "css/cascade/shorthand-longhand-order"
  "div{width:20px;padding:4px!important;padding-left:20px}" :w 28)
(css-geometry "css/cascade/explicit-inherit"
  "main{width:77px} div{padding:3px;width:inherit}" :w 83)
(css-geometry "css/cascade/unset"
  "main{font-size:23px;width:77px} div{font-size:unset;width:50px;width:unset;height:2em}"
  :w 77 :h 46)
(css-geometry "css/cascade/initial-shorthand"
  "div{width:37px;padding:11px;padding:initial}" :w 37)
(css-geometry "css/cascade/all-reset"
  "div{width:12px;padding:8px;all:initial;display:block;height:13px}" :w 320 :h 13)
(css-geometry "css/cascade/revert-ua"
  "div{display:none;display:revert;width:37px}" :w 37)
(css-geometry "css/cascade/layer-order"
  "@layer base,theme; @layer theme{div{width:37px}} @layer base{#x{width:99px}}" :w 37)
(css-geometry "css/cascade/important-layer-order"
  "@layer base{div{width:37px!important}} @layer theme{#x{width:99px!important}}" :w 37)
(css-geometry "css/cascade/revert-layer"
  "@layer a{div{width:37px}} @layer b{div{width:99px}#x{width:revert-layer}}" :w 37)

;;; At-rules and conditionals.
(css-geometry "css/at-rules/unknown-block"
  "div{width:37px} @unknown foo{div{width:99px}} div{height:17px}" :w 37 :h 17)
(css-geometry "css/at-rules/import-data"
  "" :html "<style>@import 'data:text/css,div%7Bwidth%3A37px%7D';</style><div id=x></div>" :w 37)
(css-geometry "css/at-rules/nesting" "main{& > div{width:37px}}" :w 37)
(css-geometry "css/at-rules/scope-proximity"
  "@scope (main){div{width:37px}} @scope (body){div{width:99px}}" :w 37)
(css-geometry "css/at-rules/supports-declaration"
  "@supports (display:grid){div{width:37px}} @supports (display:bogus){div{width:99px}}" :w 37)
(css-geometry "css/at-rules/supports-not"
  "@supports not (unknown-property:test){div{width:37px}}" :w 37)
(css-geometry "css/at-rules/supports-selector"
  "@supports selector(:is(div)){div{width:37px}} @supports selector(:unknown){div{width:99px}}" :w 37)
(css-geometry "css/containment/named-container"
  "main{container:card / inline-size;width:160px}
   @container card (min-width:150px){div{width:37px}}
   @container card (min-width:170px){div{width:99px}}" :w 37)
(css-geometry "css/containment/size"
  "main{contain:size} div{height:45px}"
  :html "<main id=x><div></div></main>" :h 0)
(css-geometry "css/containment/inline-units"
  "main{container-type:inline-size;width:160px} div{width:25cqi}" :w 40)
(css-geometry "css/media/screen-not-print"
  "@media screen{div{width:37px}} @media print{div{width:99px}}" :w 37)
(css-geometry "css/media/negation"
  "@media not print{div{width:37px}} @media not screen{div{width:99px}}" :w 37)
(css-geometry "css/media/or-list"
  "@media print, (min-height:240px){div{width:37px}}" :w 37)
(css-geometry "css/media/unknown-feature"
  "div{width:37px} @media (unknown-feature:1){div{width:99px}}" :w 37)
(css-geometry "css/media/aspect-ratio"
  "@media (aspect-ratio:4/3){div{width:37px}} @media (min-aspect-ratio:2/1){div{width:99px}}" :w 37)
(css-geometry "css/media/range"
  "@media (300px < width <= 320px){div{width:37px}} @media (width > 320px){div{width:99px}}" :w 37)
(css-geometry "css/media/initial-font-relative"
  "html{font-size:32px} @media (min-width:20em){div{width:37px}}" :w 37)
(deftest "css/media/orientation-change"
  (flet ((measure (w h)
           (box-width (find-box (test-layout "<div id=x></div>"
                      "div{width:41px}@media (orientation:portrait){div{width:91px}}" w h) "x"))))
    (and (= 91 (measure 240 320)) (= 91 (measure 240 240)) (= 41 (measure 320 240)))))

;;; Custom properties: substitution happens before grammar checking, but
;;; invalid-at-computed-value time does not revive a lower-priority width.
(css-geometry "css/variables/inherited"
  "main{--size:37px} div{width:var(--size)}" :w 37)
(css-geometry "css/variables/inline-override"
  "div{--size:99px;width:var(--size)}" :html "<div id=x style='--size:37px'></div>" :w 37)
(css-geometry "css/variables/case-sensitive"
  "div{--Size:37px;--size:99px;width:var(--Size)}" :w 37)
(css-geometry "css/variables/important"
  "div{--s:37px!important;--s:99px;width:var(--s)}" :w 37)
(css-geometry "css/variables/nested-fallback"
  "div{--s:37px;width:var(--absent,var(--s,99px))}" :w 37)
(css-geometry "css/variables/cyclic-fallback"
  "div{--a:var(--b);--b:var(--a);width:var(--a,37px)}" :w 37)
(css-geometry "css/variables/forward-reference"
  "div{--a:var(--b);--b:37px;width:var(--a)}" :w 37)
(css-geometry "css/variables/inherit-computed"
  "main{--a:37px;--b:var(--a)} div{--a:99px;width:var(--b)}" :w 37)
(css-geometry "css/variables/invalid-after-substitution"
  "main{width:110px} div{--s:red;width:99px;width:var(--s,37px)}" :w 110)
(css-geometry "css/variables/shorthand"
  "div{--p:4px 7px;width:20px;height:20px;padding:var(--p)}" :w 34 :h 28)
(css-geometry "css/variables/registered-no-inherit"
  "@property --s{syntax:'<length>';inherits:false;initial-value:37px}
   main{--s:99px} div{width:var(--s)}" :w 37)

;;; Values and units.
(css-geometry "css/values/physical-units" "div{width:2.54cm;height:72pt}" :w 96 :h 96)
(css-geometry "css/values/exponent" "div{width:1.25e2px}" :w 125)
(css-geometry "css/values/fractional-pixels" "div{width:25.75px;height:.5px}" :w 25.75 :h 0.5)
(css-geometry "css/values/font-relative"
  "html{font-size:20px} div{font-size:12px;width:3rem;height:3em}" :w 60 :h 36)
(css-geometry "css/values/line-relative"
  "html{line-height:25px} div{line-height:18px;width:3lh;height:2rlh}" :w 54 :h 50)
(css-geometry "css/values/viewport-extrema" "div{width:25vmax;height:25vmin}" :w 80 :h 60)
(css-geometry "css/values/dynamic-viewport" "div{width:50dvw;height:50dvh}" :w 160 :h 120)
(css-geometry "css/values/calc-precedence"
  "main{width:200px} div{width:calc(50% - 3 * 7px + 8px / 2)}" :w 83)
(css-geometry "css/values/calc-parentheses"
  "div{width:calc((100% - 20px) / 3)}" :w 100)
(css-geometry "css/values/calc-incompatible"
  "div{width:37px;width:calc(1s + 40px)}" :w 37)
(css-geometry "css/values/calc-negative-clamped" "div{width:37px;width:calc(2px - 5px)}" :w 0)
(css-geometry "css/values/min-max"
  "div{width:min(25%, 90px);height:max(20px,10vh)}" :w 80 :h 24)
(css-geometry "css/values/clamp"
  "div{width:clamp(10px, 50vw, 120px);height:clamp(30px, 5vh, 50px)}" :w 120 :h 30)
(css-geometry "css/values/round" "div{width:round(up, 37px, 10px)}" :w 40)
(css-geometry "css/values/trigonometry" "div{width:calc(sin(30deg) * 100px)}" :w 50)
(css-geometry "css/values/env-fallback" "div{width:env(unknown-inset, 37px)}" :w 37)

;;; Sizing, box model, normal flow and positioned layout.
(css-geometry "css/box/content-box"
  "div{width:40px;height:20px;padding:2px 4px 6px 8px;border:3px solid}" :w 58 :h 34)
(css-geometry "css/box/border-box"
  "div{box-sizing:border-box;width:40px;height:20px;padding:4px;border:2px solid}" :w 40 :h 20)
(css-geometry "css/box/nonnegative-content"
  "div{box-sizing:border-box;width:5px;height:5px;padding:8px;border:2px solid}" :w 20 :h 20)
(css-geometry "css/box/percentage-padding"
  "main{width:180px;height:60px} div{width:30px;height:10px;padding:10%}" :w 66 :h 46)
(css-geometry "css/box/hidden-border"
  "div{width:37px;border:8px solid;border-left-style:hidden}" :w 45)
(css-geometry "css/sizing/min-over-max"
  "div{width:80px;max-width:60px;min-width:100px}" :w 100)
(css-geometry "css/sizing/center-after-max"
  "div{max-width:200px;margin:0 auto}" :x 60 :w 200)
(css-geometry "css/sizing/definite-percentage-height"
  "main{height:120px;padding:4px} div{height:75%}" :h 90)
(css-geometry "css/sizing/indefinite-percentage-height"
  "div{height:75%} section{height:20px}" :html "<div id=x><section></section></div>" :h 20)
(css-geometry "css/sizing/aspect-border-box"
  "div{width:100px;aspect-ratio:2;box-sizing:border-box;padding:10px}" :w 100 :h 50)
(css-geometry "css/sizing/max-content"
  "main{width:40px} div{width:max-content} section{width:95px}"
  :html "<main><div id=x><section></section></div></main>" :w 95)
(css-geometry "css/display/contents"
  "main{display:contents;padding:20px;width:80px;font-size:21px} div{height:2em}" :x 0 :w 320 :h 42)
(css-geometry "css/display/none-subtree"
  "section{display:none} aside{height:40px} div{height:20px}"
  :html "<section><aside></aside></section><div id=x></div>" :y 0 :h 20)
(css-geometry "css/flow/negative-margin-collapse"
  "aside{height:30px;margin-bottom:20px} div{margin-top:-8px;height:5px}"
  :html "<aside></aside><div id=x></div>" :y 42)
(css-geometry "css/flow/flow-root-encloses-float"
  "main{display:flow-root} div{float:left;width:20px;height:37px}"
  :html "<main id=x><div></div></main>" :h 37)
(css-geometry "css/flow/float-avoidance"
  "aside{float:left;width:60px;height:30px} div{overflow:hidden;height:10px}"
  :html "<aside></aside><div id=x></div>" :x 60 :w 260)
(css-geometry "css/position/absolute-insets"
  "main{position:relative;width:180px;height:90px} div{position:absolute;inset:10px 20px 30px 40px}"
  :x 40 :y 10 :w 120 :h 50)
(css-geometry "css/position/absolute-padding-box"
  "main{position:relative;width:150px;padding:10px;border:4px solid}
   div{position:absolute;top:0;left:50%;width:50%}" :x 89 :y 4 :w 85)
(css-geometry "css/position/fixed-viewport"
  "main{position:relative;width:180px;height:90px} div{position:fixed;right:8px;bottom:9px;width:42px;height:21px}"
  :x 270 :y 210)
(css-geometry "css/position/transformed-containing-block"
  "main{transform:translateX(0);width:180px;height:90px} div{position:fixed;right:8px;bottom:9px;width:42px;height:21px}"
  :x 130 :y 60)

;;; Logical axes are resolved using the element's writing mode and direction.
(css-geometry "css/logical/sizes"
  "div{inline-size:80px;block-size:40px;max-inline-size:60px;min-block-size:50px}" :w 60 :h 50)
(css-geometry "css/logical/edges"
  "div{width:80px;height:20px;margin-inline:11px 7px;padding-block:4px 6px;border-inline-start:3px solid}"
  :x 11 :w 83 :h 30)
(css-geometry "css/logical/physical-order"
  "div{margin-left:5px;margin-inline-start:13px;padding-inline-start:11px;padding-left:7px;width:30px}"
  :x 13 :w 37)
(css-geometry "css/logical/rtl-inset"
  "div{direction:rtl;position:absolute;inset-inline-start:13px;inset-block-start:7px;width:40px}" :x 267 :y 7)
(css-geometry "css/writing/vertical-sizes"
  "div{writing-mode:vertical-rl;inline-size:80px;block-size:35px}" :w 35 :h 80)
(css-geometry "css/writing/vertical-rl-flow"
  "main{writing-mode:vertical-rl;width:180px;height:80px} div{width:40px} aside{width:30px}"
  :html "<main><aside></aside><div id=x></div></main>" :x 110 :h 80)
(css-geometry "css/writing/vertical-lr-flow"
  "main{writing-mode:vertical-lr;width:180px;height:80px} div{width:40px} aside{width:30px}"
  :html "<main><aside></aside><div id=x></div></main>" :x 30 :h 80)
(css-geometry "css/writing/rtl-block-alignment"
  "main{direction:rtl;width:200px} div{width:70px;margin-right:9px}" :x 121)

;;; Unless overridden, #x is the second item, after an empty aside.
(flet ((items (id css &rest expected)
         (apply #'css-geometry id css :html "<main><aside></aside><div id=x></div></main>" expected)))
  (items "css/flex/grow-from-basis"
    "main{display:flex;width:220px;gap:10px} aside{flex:1 1 30px} div{flex:2 1 30px}" :x 90 :w 130)
  (items "css/flex/scaled-shrink"
    "main{display:flex;width:150px} aside{width:120px} div{width:80px}" :x 90 :w 60)
  (items "css/flex/freeze-max"
    "main{display:flex;width:200px} aside,div{flex:1} aside{max-width:60px}" :x 60 :w 140)
  (items "css/flex/order"
    "main{display:flex} aside,div{width:60px} div{order:-1}" :x 0 :w 60)
  (items "css/flex/auto-margin"
    "main{display:flex;width:200px} aside,div{width:40px} div{margin-left:auto}" :x 160)
  (items "css/flex/row-reverse"
    "main{display:flex;flex-direction:row-reverse;width:200px;gap:10px} aside,div{width:40px}" :x 110)
  (items "css/flex/column-reverse"
    "main{display:flex;flex-direction:column-reverse;height:160px;gap:10px} aside,div{height:30px}" :y 90)
  (items "css/flex/align-self"
    "main{display:flex;align-items:center;height:80px} div{height:20px;align-self:flex-end}" :y 60)
  (items "css/flex/percentage-gap"
    "main{display:flex;width:200px;column-gap:10%} aside,div{width:40px}" :x 60)
  (items "css/grid/unequal-fractions"
    "main{display:grid;width:220px;grid-template-columns:1fr 2fr;gap:10px}" :x 80 :w 140)
  (items "css/grid/minmax-floor"
    "main{display:grid;width:200px;grid-template-columns:minmax(130px,1fr) 1fr}" :x 130 :w 70)
  (items "css/grid/negative-lines"
    "main{display:grid;grid-template-columns:repeat(3,50px)} div{grid-column:-2 / -1}" :x 100 :w 50)
  (items "css/grid/area"
    "main{display:grid;grid-template-columns:70px 100px;grid-template-areas:'right left'}
     div{grid-area:right}" :x 0 :w 70)
  (items "css/grid/span-includes-gap"
    "main{display:grid;grid-template-columns:repeat(3,50px);gap:10px} div{grid-column:span 2}" :x 60 :w 110)
  (items "css/grid/implicit-row"
    "main{display:grid;grid-template-rows:20px;grid-auto-rows:35px;gap:7px}" :y 27 :h 35)
  (items "css/grid/place-items"
    "main{display:grid;grid-template-columns:80px 100px;grid-template-rows:60px;place-items:center}
     div{width:20px;height:10px}" :x 120 :y 25)
  (items "css/grid/auto-fit-collapse"
    "main{display:grid;width:300px;grid-template-columns:repeat(auto-fit,minmax(60px,1fr))}" :x 150 :w 150)
  (items "css/grid/flow-column"
    "main{display:grid;grid-auto-flow:column;grid-template-rows:30px 40px;grid-auto-columns:70px}"
    :x 0 :y 30 :w 70 :h 40)
  (items "css/multicol/forced-break"
    "main{width:210px;columns:2;column-gap:10px;height:80px} aside,div{height:20px} div{break-before:column}"
    :x 110 :y 0 :w 100))

;;; Tables, counters and lists.
(css-geometry "css/tables/css-table"
  "main{display:table;border-spacing:0} section{display:table-row}
   aside,div{display:table-cell} aside{width:45px} div{width:70px}"
  :html "<main><section><aside></aside><div id=x></div></section></main>" :x 45 :w 70)
(css-geometry "css/tables/fixed-column-precedence"
  "table{table-layout:fixed;width:200px;border-spacing:0} col{width:60px} td{padding:0} #x{width:90px}"
  :html "<table><col><tr><td id=x></td><td></td></tr></table>" :w 60)
(css-geometry "css/tables/rtl-columns"
  "table{direction:rtl;table-layout:fixed;width:200px;border-spacing:0} td{padding:0}"
  :html "<table><tr><td id=x></td><td></td></tr></table>" :x 100 :w 100)
(css-geometry "css/tables/outer-spacing"
  "table{border-spacing:8px 4px;padding:5px;border:2px solid} td{padding:0}"
  :html "<table><tr><td id=x>A</td></tr></table>" :x 15 :y 11)
(deftest "css/lists/alphabetic-rollover"
  (equal "aa." (box-marker (test-box "<ol start=27><li id=x>Item</li></ol>" "x"
                                     "ol{list-style-type:lower-alpha}"))))
(deftest "css/lists/roman-out-of-range"
  (equal "0." (box-marker (test-box "<ol start=0><li id=x>Item</li></ol>" "x"
                                    "ol{list-style-type:upper-roman}"))))
(css-reftest "css/lists/marker-content"
  "<div id=x>Item</div>" "<div>+Item</div>"
  "#x{display:list-item;list-style-position:inside} #x::marker{content:'+'}")
(css-reftest "css/counters/reset-increment"
  "<main><div></div><div></div></main>" "<div>5</div><div>7</div>"
  "main{counter-reset:step 3} main > div{counter-increment:step 2}
   main > div::before{content:counter(step)}")
(css-reftest "css/counters/custom-style"
  "<main></main>" "<main class=ref>B</main>"
  "@counter-style letters{system:cyclic;symbols:'A' 'B'}
   main:not(.ref){counter-reset:s 4} main:not(.ref)::before{content:counter(s, letters)}")

;;; Pseudo-elements, fonts and text. Keep controls on the same machine and
;;; font, so expectations do not depend on a particular glyph rasterizer.
(css-reftest "css/pseudo/before-attr"
  "<div id=x data-label='Hello'></div>" "<div>Hello</div>" "#x::before{content:attr(data-label)}")
(css-reftest "css/pseudo/after-string"
  "<div id=x>Item</div>" "<div>Item<span>;</span></div>" "#x::after{content:';'}")
(css-reftest "css/pseudo/first-letter"
  "<div id=x>ABC</div>" "<div><span style='color:red'>A</span>BC</div>" "#x::first-letter{color:red}")
(css-reftest "css/pseudo/first-line"
  "<div id=x>A<br>B</div>" "<div><span style='color:red'>A</span><br>B</div>" "#x::first-line{color:red}")
(css-geometry "css/pseudo/empty-generated-box"
  "div::before{display:block;content:'';height:17px}" :h 17)
(css-reftest "css/content/quotes"
  "<div id=x>Word</div>" "<div>[Word]</div>"
  "#x{quotes:'[' ']'} #x::before{content:open-quote} #x::after{content:close-quote}")
(css-geometry "css/fonts/percentage-size" "main{font-size:20px} div{font-size:125%;width:4em}" :w 100)
(css-geometry "css/fonts/unitless-leading"
  "main{font-size:20px;line-height:2} div{font-size:12px}"
  :html "<main><div id=x>Line</div></main>" :h 24)
(css-geometry "css/fonts/percentage-leading"
  "main{font-size:20px;line-height:200%} div{font-size:12px}"
  :html "<main><div id=x>Line</div></main>" :h 40)
(deftest "css/fonts/shorthand"
  (let ((s (box-style (test-box "<div id=x>Sample</div>" "x"
                                "div{font:italic 700 20px/1.5 monospace}"))))
    (and (eq :italic (computed-font-style s))
         (= 700 (computed-font-weight s))
         (= 20 (computed-font-size s))
         (= 30 (used-line-height s))
         (string-equal "monospace" (first (computed-font-family s))))))
(deftest "css/fonts/shorthand-resets-omitted"
  (let ((s (box-style (test-box "<div id=x>Sample</div>" "x"
                                "div{font-style:italic;font-weight:bold;font:20px serif}"))))
    (and (= 20 (computed-font-size s))
         (eq :normal (computed-font-style s))
         (member (computed-font-weight s) '(:normal 400) :test #'equalp))))
(css-reftest "css/text/whitespace-collapse"
  "<div>   one    two   </div>" "<div>one two</div>")
(css-reftest "css/text/capitalize-preserves-case"
  "<div id=x>hello wORLD</div>" "<div>Hello WORLD</div>" "#x{text-transform:capitalize}")
(css-reftest "css/text/language-sensitive-uppercase"
  "<div id=x lang=tr>istanbul</div>" "<div>İSTANBUL</div>" "#x{text-transform:uppercase}")
(css-reftest "css/text/align-last"
  "<div id=x>Last</div>" "<div style='text-align:right'>Last</div>" "#x{text-align-last:right}")
(css-reftest "css/text/decoration-shorthand-color"
  "<div id=x>Line</div>" "<div style='text-decoration:underline;text-decoration-color:red'>Line</div>"
  "#x{text-decoration:underline solid red}")
(css-geometry "css/text/soft-wrap"
  "div{width:1px;line-height:24px}" :html "<div id=x>A B C</div>" :h 72)
(css-geometry "css/text/nowrap"
  "div{width:1px;line-height:24px;white-space:nowrap}" :html "<div id=x>A B C</div>" :h 24)
(css-geometry "css/text/pre-line-preserves-breaks"
  "div{line-height:24px;white-space:pre-line}" :html "<div id=x>A&#10;B&#10;C</div>" :h 72)

;;; Color and drawing. References use solid rectangles or literal text;
;;; no network requests, font downloads or generated image fixtures.
(defun css-swatch (id actual reference)
  (css-reftest id (format nil "<div style='~A'></div>" actual)
               (format nil "<div style='~A'></div>" reference)
               "div{width:40px;height:40px}"))

(css-swatch "css/color/currentcolor"
  "background-color:currentColor;color:#123456" "background-color:#123456")
(css-swatch "css/color/short-alpha-hex"
  "background:#f008" "background:rgba(255,0,0,0.5333333333)")
(css-swatch "css/color/modern-rgb" "background:rgb(100% 0% 0% / 100%)" "background:red")
(css-swatch "css/color/hsl-turn" "background:hsl(.5turn 100% 50%)" "background:#00ffff")
(css-swatch "css/color/hwb" "background:hwb(120 0% 0%)" "background:#00ff00")
(css-swatch "css/color/srgb" "background:color(srgb 1 0 0)" "background:red")
(css-swatch "css/color/mix" "background:color-mix(in srgb, red 40%, blue)" "background:#660099")
(css-swatch "css/color/out-of-range" "background:rgb(300,-10,0)" "background:red")
(css-swatch "css/color/invalid-function"
  "background:red;background:rgb(0, 255 0)" "background:#ff0000")
(css-reftest "css/backgrounds/shorthand-resets-image"
  "<div></div><div id=x></div>" "<section></section><aside></aside>"
  "div,section,aside{width:40px;height:40px} div{background-image:linear-gradient(blue,blue)}
   #x{background:red} section{background:blue} aside{background:red}")
(css-reftest "css/backgrounds/layer-order"
  "<main></main>" "<div><section></section></div>"
  "main,div{width:80px;height:40px} div{background:blue} section{width:40px;height:40px;background:red}
   main{background:linear-gradient(red,red) left top / 40px 100% no-repeat,linear-gradient(blue,blue)}")
(css-reftest "css/backgrounds/size-position"
  "<div></div>" "<div><section></section></div>"
  "div{width:80px;height:40px} div:empty{background:linear-gradient(red,red) right top / 20px 100% no-repeat}
   section{width:20px;margin-left:60px;height:40px;background:red}")
(css-reftest "css/images/hard-stop"
  "<div id=x></div>" "<div><section></section></div>"
  "div{width:80px;height:40px;background:blue} #x{background:linear-gradient(to right,red 50%,blue 50%)}
   section{width:40px;height:40px;background:red}")
(css-swatch "css/images/conic-gradient" "background:conic-gradient(red,red)" "background:red")
(css-swatch "css/images/image-set"
  "background-image:image-set(linear-gradient(red,red) 1x)" "background:red")
(css-reftest "css/images/object-fit-none"
  "<img src='data:image/svg+xml,%3Csvg%20xmlns=%22http://www.w3.org/2000/svg%22%20width=%2220%22%20height=%2210%22%3E%3Crect%20width=%2220%22%20height=%2210%22%20fill=%22red%22/%3E%3C/svg%3E'>"
  "<div></div>"
  "img{display:block;width:80px;height:40px;object-fit:none;object-position:right top}
   div{width:20px;height:10px;margin-left:60px;background:red}")
(css-reftest "css/paint/overflow-clip"
  "<main><div></div></main>" "<section></section>"
  "main{overflow:clip;width:40px;height:20px} div{width:100px;height:60px;background:red}
   section{width:40px;height:20px;background:red}")
;; Compare each mechanism to simple rectangles. Comparing content-visibility
;; to contain:paint alone also succeeds if both fail to clip the same pixels.
(css-reftest "css/paint/content-visibility-hidden"
  "<main><div></div></main><aside></aside>" "<section></section><aside></aside>"
  "main{content-visibility:hidden} main,section{width:40px;border:2px solid blue}
   div{width:80px;height:30px;background:red} aside{width:40px;height:10px;background:green}")
(css-reftest "css/paint/contain-padding-edge"
  "<main><div></div></main>" "<section></section>"
  "main{contain:layout paint style} main,section{width:40px;height:20px;border:2px solid blue}
   div{width:100px;height:60px;background:red} section{background:red}")
(css-reftest "css/paint/content-visibility-auto"
  "<main><div></div></main>" "<section></section>"
  "main{content-visibility:auto;width:40px;height:20px} div{width:100px;height:60px;background:red}
   section{width:40px;height:20px;background:red}")
(css-reftest "css/paint/visible-child"
  "<main><div></div></main>" "<div></div>"
  "main{visibility:hidden;background:blue;padding-bottom:20px} div{visibility:visible;width:40px;height:20px;background:red}")
(css-reftest "css/paint/group-opacity"
  "<main><div></div></main>" "<section></section>"
  "main,div,section{width:40px;height:40px} main{background:blue;opacity:.5} div{background:red}
   section{background:rgba(255,0,0,.5)}")
(css-reftest "css/paint/stacking-context"
  "<aside></aside><main><div></div></main>" "<section></section>"
  "main,div,aside,section{position:absolute;top:0;left:0;width:40px;height:40px}
   main{z-index:1} div{z-index:10;background:blue} aside,section{z-index:2;background:red}")
(css-swatch "css/paint/clip-path-inset"
  "background:red;clip-path:inset(0 20px 0 0)" "width:20px;background:red")
(css-swatch "css/paint/filter-invert" "background:red;filter:invert(100%)" "background:cyan")
(css-swatch "css/paint/background-blend"
  "background:linear-gradient(red,red) blue;background-blend-mode:multiply" "background:black")

;;; Transforms change paint, not normal-flow geometry. Keep all transformed
;;; edges on pixel boundaries for exact comparisons.
(css-swatch "css/transforms/percentage-translation"
  "background:red;transform:translate(50%,25%)" "background:red;margin-left:20px;position:relative;top:10px")
(css-swatch "css/transforms/origin"
  "background:red;transform-origin:0 0;transform:scale(2)" "background:red;width:80px;height:80px")
(css-swatch "css/transforms/default-center"
  "background:red;transform:scale(.5)" "background:red;width:20px;height:20px;margin-left:10px;position:relative;top:10px")
(css-swatch "css/transforms/function-order"
  "background:red;transform-origin:0 0;transform:translateX(30px) scaleX(2)"
  "background:red;width:80px;margin-left:30px")
(css-swatch "css/transforms/quarter-turn"
  "background:red;width:60px;height:20px;transform-origin:0 0;transform:translateX(20px) rotate(90deg)"
  "background:red;width:20px;height:60px")
(css-swatch "css/transforms/matrix"
  "background:red;transform:matrix(1,0,0,1,30,0)" "background:red;margin-left:30px")
(css-swatch "css/transforms/individual-translate"
  "background:red;translate:30px 0" "background:red;margin-left:30px")

;;; Sample the document timeline explicitly in seconds. Compare opacity
;;; before rasterization to avoid quantizing fractional keyframe values.
(defun css-animation-case (id animation samples)
  (add-case id
    (lambda ()
      (let ((css (format nil "@keyframes fade{from{opacity:0}to{opacity:1}}
                              div{opacity:.125;animation:~A}" animation)))
        (loop for (time value) in samples
              for root = (layout-html "<div id=x></div>" :stylesheet css :time time)
              for x = (find-box root "x")
              always (and x (css-near-p value (computed-opacity (box-style x)))))))))

(css-animation-case "css/animation/linear" "fade 2s linear" '((0 0) (0.5 0.25) (1 0.5)))
(css-animation-case "css/animation/iteration" "fade 2000ms linear infinite" '((1 0.5) (2 0) (3.5 0.75)))
(css-animation-case "css/animation/fill-none" "fade 2s linear" '((1 0.5) (3 0.125)))
(css-animation-case "css/animation/delay" "fade 2s linear 1s both" '((0 0) (2 0.5) (4 1)))
(css-animation-case "css/animation/reverse" "fade 2s linear reverse" '((0 1) (0.5 0.75)))
(css-animation-case "css/animation/alternate" "fade 2s linear 2 alternate" '((0.5 0.25) (2.5 0.75)))
(css-animation-case "css/animation/steps" "fade 2s steps(4,end)" '((0.25 0) (0.75 0.25)))
(deftest "css/animation/layout-property"
  (let ((root (layout-html "<div id=x></div>" :time 1
              :stylesheet "@keyframes grow{from{width:20px}to{width:80px}}
                           div{animation:grow 2s linear}")))
    (= 50 (box-width (find-box root "x")))))
(deftest "css/transitions/starting-style"
  (let ((root (layout-html "<div id=x></div>" :time 1
              :stylesheet "div{width:80px;transition:width 2s linear}
                           @starting-style{div{width:20px}}")))
    (= 50 (box-width (find-box root "x")))))
