# Closure renderer

Goal: a modern web renderer that can display any page. Parsing, style, layout,
paint decisions, and script stay in Common Lisp. Cairo only rasterizes pixels
and, later, an OS window. Do not move those layers into C, C++, Rust, Node, or
an existing browser engine. Page scripts run in the Lisp interpreter.
Do not add Chromium, WebKit, Gecko, or a Node replay path.

Use `scripts/closure-loop.sh` for fresh, single-feature sessions. The next
failing case comes from `python3 tests/conformance/check.py --next`: all HTML
before CSS, including the local Web Platform Tests when configured. The
driver handles validation, screenshots, updating these notes and local commits.

Each pass:

1. Read this file.
2. Implement the single highest item under Next that is not done.
3. Add or extend a test in `tests/engine.lisp`.
4. Turn the named case from failing to passing. Run the whole validation
   gate, including `(asdf:test-system :closure/engine)`, without regressions.
5. Render `screenshots/page.html` to a new timestamped PNG in `screenshots/`
   and keep the older shots.
6. Move the finished item to Done with one line on what landed.
7. Leave the next unfinished item at the top of Next.
8. Commit the pass.

Pause if Cursor model usage is at 95%, usage resets, usage is unavailable, validation fails,
or the worktree needs review. Passing the configured cases is a checkpoint,
not proof of complete standards coverage.

Done when a real document — HTML, CSS, images, and script — paints correctly
from the Lisp engine without calling Node or another browser engine.

## Done

- Local PNG `<img>` elements: the Lisp layout sizes them from CSS, HTML
  width/height, then the PNG's intrinsic pixels, and Cairo paints the pixels
  into the content box. `file://` and absolute paths work.
- Local GIF and baseline JPEG `<img>` elements. GIF uses the same Lisp reader
  as `src/imagelib/gif.lisp`. JPEG is decoded in Lisp (`src/engine/image.lisp`);
  the imagelib JPEG path shells out to `djpeg` and is not used. Cairo only
  receives the finished pixels.
- Relative `img` `src` resolves against the document URL or `<base href>`.
  `http` and `https` images are fetched in Lisp with Drakma and then decoded
  by the same PNG, GIF, and JPEG path.
- CSS `background-image` tiles a URL across the padding box. `object-fit`
  (`fill`, `contain`, `cover`, `none`, `scale-down`) sizes replaced images
  inside the content box.
- Inline SVG is parsed in Lisp. `rect`, `circle`, `ellipse`, `line`,
  `polyline`, `polygon`, and `path` (move, line, horizontal, vertical, cubic,
  quadratic, close) are painted with Cairo. `viewBox` maps user units onto
  the content box.
- Inline text wraps on spaces, keeps newlines for `pre` and `pre-line`, and
  stays on one line for `nowrap`. Each run uses its own font. `vertical-align`
  (`baseline`, `top`, `middle`, `bottom`, `sub`, `super`, `text-top`,
  `text-bottom`) shifts glyphs against the line's baseline.
- Form controls paint and are scriptable. `input`, `select`, and `textarea`
  draw their value; `button` sizes to its label. The Lisp interpreter reads
  and writes `value`, including the selected option and a checkbox's checked
  state.
- External stylesheets load in Lisp. A `link rel=stylesheet` is fetched from
  a file or from `http`/`https`, and `@import` resolves against that sheet's
  own URL.
- Page scripts run in the Lisp interpreter inside `layout-html`. Node replay
  is gone. External `script src` files load through the same Lisp fetch as
  stylesheets.
- Scrolling and hit testing share one paint path. `paint-cr` draws a viewport
  for both PNG output and an X11 window. `hit-test` takes the scroll offset.
  With no display, `paint-window` returns nil instead of opening a window.
- `run-window` keeps an X11 window open. The wheel and arrow keys scroll, and
  each frame is painted with `paint-cr`. q or Escape closes it. With no
  display the function returns nil.
- A click on `<a href>` hit-tests the anchor, fetches the target in Lisp, and
  lays it out against the new base. The window repaints that page with
  `paint-cr`.
- A submit button sends the form with GET. Named fields are encoded in the
  action URL, unchecked boxes are left out, and the response is laid out and
  painted with `paint-cr`.
- Page history records each visit and its scroll offset. Backspace goes back
  and repaints the previous page with `paint-cr`. At the start of history,
  back does nothing.
- Forward history is kept after going back. Shift+Backspace or Alt+Right
  moves forward and repaints with `paint-cr`. The window title shows the
  current URL.
- A form with `method=post` sends the encoded fields in the body, not the
  URL. The response is laid out and painted with `paint-cr`.
- The window title uses the document `<title>` when that element has text,
  and falls back to the URL. Painting still goes through `paint-cr`.
- A script can read and assign `document.title`. The assignment updates the
  `<title>` element, so the window title follows. Painting still goes through
  `paint-cr`.
- Assigning `location.href` loads that URL in Lisp and lays out the target,
  the same path a link click uses. The window paints the result with
  `paint-cr`.
- A `location.href` navigation keeps the page that assigned it. Backspace
  returns to that page and repaints it with `paint-cr`, without following
  the redirect again.
- An inline image sits on the same baseline as the surrounding words, with
  the space before it preserved. Painting is unchanged.
- `vertical-align: middle` on an inline image centers the image slightly
  above the surrounding text baseline, about half an x-height.
- A missing image paints its alt text. With no width or height, the box is
  the size of that text.
- Alt text on a sized missing image is clipped to the content box, so a long
  alt does not paint into the following content.
- A `<br>` ends the current line. The text after it starts on the next line
  at the same left edge.
- Text inside a nested inline element keeps that element's font. A bold word
  inside a span is laid out and painted in a bold face.
- An `<a href>` is underlined in its link color. Text that is not a link is
  left plain.
- A link's underline continues under nested text. A red bold word inside the
  link keeps its own color, and the line under it stays the link color.
- `<sup>` sits above the baseline and `<sub>` sits below it, at a smaller size.
- `<s>` and `<del>` draw a line through the text. A plain letter is left open.
- A `<mark>` paints a yellow background behind its text, including text nested
  inside it. Plain text is left unhighlighted.
- An ordered list paints each item's number. A bullet list still paints a bullet.
- An `<hr>` paints a one-pixel horizontal rule across the content width.
- A `<q>` wraps its text in quotation marks. The words around the quote stay put.
- A `<blockquote>` is indented 40px from the surrounding text.
- A nested `<q>` uses single quotation marks inside the outer double quotes.
- `<small>` is drawn smaller than the surrounding text.
- `<big>` is drawn larger than the surrounding text.
- `<u>` and `<ins>` underline their text. Plain text is left without a line.
- A `<tt>` element is drawn in a monospace font. Wide and narrow letters take
  the same advance.
- A `<nobr>` stays on one line inside a box that would otherwise wrap the
  same words.
- A `<wbr>` is a line-break opportunity. A long word stays on one line, and
  the same word with a `<wbr>` splits.
- An `<address>` is drawn in italics. A paragraph beside it stays roman.
- `text-indent` shifts the first line of a block. The following line stays at
  the content edge.
- Positive `letter-spacing` puts extra space between characters, so the word
  is wider by that amount for each gap.
- Positive `word-spacing` adds space between words. The letters inside each
  word stay the same width.
- `text-transform: uppercase` draws capitals and `lowercase` draws small
  letters. The uppercase word is measured as capitals.
- `visibility: hidden` keeps the element's box and the place of what follows
  it, and paints none of that box.
- An `outline` is drawn outside the border. The box keeps its size, and the
  next box is not pushed down.
- `outline-offset` moves the outline farther from the border and leaves a gap.
  The box size stays the same.
- A `box-shadow` with no blur paints a solid shadow offset from the box. The
  box covers the part of the shadow underneath it, and its size stays the same.
- An inset `box-shadow` paints inside the box edge. The center stays the
  background color, and the box size stays the same.
- Two comma-separated `box-shadow`s both paint. One can sit to the right of
  the box and the other below it.
- A left-floated image sits at the left, and the following text starts to
  its right on the same line.
- Text that continues past a left float returns to the content edge on the
  next line below the float.
- A right-floated image sits at the right, and the following text stays to
  its left on the same line.
- A block with `clear: both` starts below a float, at the content edge.
- A `position: relative` box is shifted by `top` and `left`. The next box
  stays in the static place.
- Text inside a relatively positioned box moves with that box.
- A fixed-width block with `margin-left: auto` and `margin-right: auto` is
  centered in its parent.
- A fixed-width block with only `margin-left: auto` sits against the right
  edge of its parent.
- Adjacent block margins collapse. Two 20px margins leave 20px of space, and
  a 10px margin beside a 30px margin leaves 30px.
- A parent with no padding or border collapses its top margin with its first
  child's top margin. The child's box starts at the parent's top, and the
  collapsed margin sits outside the parent.
- A parent with no padding or border collapses its bottom margin with its
  last child's bottom margin. The parent's height stays the child's height,
  and the larger of the two margins sits outside the parent.
- A parent with padding-top or border-top keeps its first child's top margin
  inside. The parent stays at the origin, and its height includes that margin.
- A parent with padding-bottom or border-bottom keeps its last child's
  bottom margin inside. The parent's height includes that margin, and the
  next sibling starts at the parent's bottom edge.

- `flex-wrap: wrap` moves flex items that do not fit onto the next line.
  A gap separates the lines, and the row grows to fit them.
- `flex-wrap: wrap-reverse` places the first flex line at the cross end.
  In a taller row the first line sits on the bottom, and the next line sits
  above it.
- `align-content: center` centers wrapped flex lines in the extra cross
  space. The row keeps its height, and the lines stay at the content edge.
- `align-content: flex-end` packs wrapped flex lines against the cross end.
  The last line sits on the bottom of a taller row, and the line above it
  stays just above that.
- `align-content: space-between` puts the first wrapped flex line at the
  start and the last at the cross end. The extra space is split evenly
  between the lines.
- `align-content: space-around` puts equal space around each wrapped flex
  line. The gap between lines is twice the gap at each edge.
- `align-content: space-evenly` puts the same gap before, between, and after
  wrapped flex lines.

- `text-overflow: ellipsis` clips a single nowrap line that does not fit
  and paints an ellipsis at the end of the visible text. A short word is
  left unchanged.
- `overflow-wrap: break-word` wraps a long word that does not fit onto the
  next line inside the box. The pieces still spell the word, and a long word
  stays one line when the property is left off.
- `word-break: break-all` breaks a line between any two characters. The first
  line of a narrow box takes letters from the next word, and each piece stays
  inside the box.
- `text-align: justify` spreads the extra space between words on a wrapped
  line. The last word on that line reaches the right edge, and the last line
  stays packed at the start.
- `border-collapse: collapse` makes adjacent table cells share one border.
  The next cell overlaps the previous cell by that border's width, across
  and down.
- `border-spacing` separates table cells when borders are not collapsed.
  A spacing of `12px 8px` leaves 12px between columns and 8px between rows.
- A table cell with `colspan` spans that many columns. The cell beside it
  starts after the span, and the column under that cell lines up with it.
- A table cell with `rowspan` spans that many rows. The cell in the next row
  starts beside the span, and the span's height covers both rows.
- `vertical-align: bottom` in a table cell puts that cell's content at the
  bottom of the row when the row is taller. The other cell's text stays at
  the top.
- `vertical-align: middle` in a table cell centers that cell's content in
  the row when the row is taller. The other cell's text stays at the top.
- A `caption` is placed above its table, and the first row starts below the
  caption.
- `caption-side: bottom` places the caption below the table. The first row
  stays at the top of the table.
- `empty-cells: hide` leaves an empty table cell without a border or
  background. The cell keeps its place, and a cell with text still paints.
- `list-style-position: inside` puts the marker inside the list item. The
  item text starts to the right of that marker, and nothing hangs outside
  the item.
- `list-style-type: square` paints a square marker. Its corner is filled,
  while a disc leaves that corner empty.
- `list-style-type: circle` paints a hollow circle. The center stays empty,
  and the ring is drawn around it.
- `text-decoration: overline` draws a line above the text. Plain text at
  the same place stays empty.
- `background-repeat: no-repeat` paints a background image once. The default
  still tiles that image across the box.
- `background-position: right` places a background image on the right. The
  left edge of that box stays empty.
- `background-position: center` places a background image in the middle. Both
  side edges of that box stay empty.
- `background-position: bottom` places a background image along the bottom.
  The top edge of that box stays empty.
- `background-position: right bottom` places a background image in the
  bottom-right corner. The other three corners stay empty.
- `background-size: contain` scales a background image so the whole image
  fits inside the box. The extra side of the box stays empty.
- `background-size: cover` scales a background image until it covers the
  box. The part that does not fit is cropped.
- `background-size: 8px 4px` paints a background image at that size. The
  image stops at those edges instead of its intrinsic size.
- `background-size: 50%` paints a background image at half the box size. The
  image stops halfway across the box.
- `background-position: 50%` places a background image halfway across its
  box. Both side edges of that box stay empty.
- `text-shadow: 2px 2px #cc0000` paints a shadow offset from the text. The
  glyph stays dark, and the shadow sits down and to the right.
- `text-shadow: 2px 2px #cc0000, 6px 6px #0000cc` paints both shadows. The
  second offset sits further down and to the right.
- `background: linear-gradient(#cc0000, #0000cc)` paints a vertical blend.
  The top of the box is red, the bottom is blue, and the middle mixes them.
- `linear-gradient(to right, #cc0000, #0000cc)` paints a horizontal blend.
  The left edge is red from top to bottom, and the right edge is blue.
- `linear-gradient(45deg, #cc0000, #0000cc)` paints the blend on a diagonal.
  The bottom-left is red, the top-right is blue, and the other corner mixes
  them.
- `linear-gradient(#cc0000 20%, #0000cc)` keeps the first color across the
  first fifth of the box, then blends to the last color.
- `radial-gradient(#cc0000, #0000cc)` paints a red center fading to blue.
  The center is red, and the corners are blue.
- `radial-gradient(circle closest-side, #cc0000, #0000cc)` ends the blend at
  the nearest edge. That edge is the last color, while the center stays the
  first.
- `radial-gradient(circle at 0 0, #cc0000, #0000cc)` puts the first color at
  the top-left corner. The opposite corner is the last color.
- `repeating-linear-gradient(#cc0000, #0000cc 50%)` paints the blend twice
  down the box. The second half starts red again and ends blue.
- `text-decoration: underline overline` draws both a line under the text and
  a line above it. Plain text has neither line.
- `text-decoration: underline line-through` draws both a line under the text
  and a line through it. Plain text has neither line.
- `text-decoration-color: #cc0000` paints the decoration red. The glyphs stay
  black, and the red line sits below them.
- `text-underline-offset: 6px` moves the underline further below the
  baseline. The default line stays near the text.
- `text-decoration-thickness: 4px` paints a thicker decoration line. A 4px
  line covers more rows than the default hairline.
- `text-decoration-style: dashed` draws a dashed underline. The solid line
  stays continuous, and the dashed line leaves gaps.
- `text-decoration-style: wavy` draws a wavy underline. The wave leaves gaps
  on the solid line's row and dips below it.
- `text-decoration-style: double` draws two parallel underlines. A gap
  separates the lines, and a solid underline stays a single line.
- `text-decoration-style: dotted` draws a dotted underline. The solid line
  stays continuous, and the dotted line leaves gaps.
- `outline-style: dashed` draws a dashed outline. The solid outline stays
  continuous, and the dashed outline leaves gaps. The box width is unchanged.
- `outline-style: dotted` draws a dotted outline. The solid outline stays
  continuous, and the dotted outline leaves gaps. The box width is unchanged.
- `outline-style: double` draws two parallel outlines. A gap separates the
  lines, and a solid outline of the same width fills the band. The box width
  is unchanged.
- `border-style: double` draws two parallel border edges. A gap separates
  them, and a solid border of the same width fills the band. Both boxes keep
  the same width.
- `border-style: groove` paints the top and left edges darker than the
  bottom and right. A gray groove is dark on the top and left and light on
  the bottom and right.
- `border-style: ridge` paints the top and left edges lighter than the
  bottom and right. A gray ridge is light on the top and left and dark on
  the bottom and right.
- `border-style: inset` paints the top and left edges darker than the
  bottom and right. A gray inset is dark on the top and left and light on
  the bottom and right.
- `border-style: outset` paints the top and left edges lighter than the
  bottom and right. A gray outset is light on the top and left and dark on
  the bottom and right.
- `list-style-image` paints that image as the list marker. The marker is
  the image color, and it covers a spot a disc leaves empty.
- `list-style-image: none` keeps the disc. An inherited image still paints
  on the other item, and the item set to none is a black disc.
- `background-clip: content-box` paints the background inside the content
  box. The padding stays empty, and the content area stays filled. The
  default still fills the padding.
- `background-clip: padding-box` paints the padding and leaves the border
  area empty. The default still shows the background in the border area.
- A `background-image` with `background-clip: content-box` stays inside
  the content box. The padding stays empty, and the content area still
  shows the image. The default image still paints in the padding.
- `background-origin: content-box` positions a background image from the
  content edge. The padding stays empty, and the image starts where the
  content starts. The default still starts in the padding.
- `background-origin: border-box` positions a background image from the
  outer border edge. The corner is the image, and the default still starts
  inside the border.
- A `background-image` with `background-clip: padding-box` does not paint
  under the border. The border area stays empty, and the image still paints
  inside it. The default image still paints under the border.
- `background-repeat: space` spreads the image with even gaps. A flush tile
  is continuous, and space leaves a gap before the next image.
- `background-repeat: round` scales the image so a whole number of tiles
  fill the box. The second color of a split image arrives sooner than it
  does in an unscaled tile, and the tile still starts with the first color.
- `object-position: right` places a replaced image against the right side
  of its box. The default stays in the middle, and the right-aligned image
  leaves that middle empty.
- `object-position: bottom` places a replaced image against the bottom of
  its box. The default stays in the middle, and the bottom-aligned image
  leaves that middle empty.
- `object-position: left bottom` places a replaced image in the bottom-left
  corner. The middle stays empty, and the corner is the image.
- `object-position: 100% 0` places a replaced image in the top-right
  corner. The middle stays empty, and that corner is the image.
- `aspect-ratio: 2 / 1` sets an auto height from the width. An empty 40px
  box stays flat, and the ratio box is 40 by 20.
- `aspect-ratio: 2 / 1` with `height: 20px` and `width: auto` makes the box
  40px wide. A height alone still stretches to the container.
- An `aspect-ratio: 2 / 1` box grows taller than the ratio when its content
  is taller. An empty 40px box stays 20px tall, and a 40px child makes it 40.
- An image with `width: 40px` and `aspect-ratio: 2 / 1` is 20px tall even
  when the file is square. The same square file with only the width stays 40.
- A table with `width: auto` is as wide as its cells, and a caption wraps
  inside that width. A long caption word widens the table. A specified
  table width still fills that width. A space that does not fit at the end
  of a line is dropped, so it does not become a blank line.
- The initial font is a Times-like serif. A 220px paragraph wraps onto
  three lines with the same breaks a browser uses. The sample page also
  has a bullet list; the items are indented and stacked.
- Text is measured without hinting, so a caption above the cells "One"
  and "Two" wraps onto two lines. An `<hr>` is a two-pixel inset gray rule
  across the content width.
- Normal line height adds the font's ascent, descent, and line gap after
  each is rounded to a pixel. A paragraph line is 18px, a heading is 37px,
  and a 13px preformatted line is 17px. The sample page also has a
  blockquote indented 40px on each side.
- Kerning tucks pairs such as "Tw" together, and a collapsed table does
  not count the shared border twice. The sample page shows H<sub>2</sub>O
  and a superscript.
- `vertical-align: sub` lowers the baseline by 0.3em. A subscript sits
  about 10px below the line top. `<code>` is 13px monospace.
- An image with `height: 20px` and `aspect-ratio: 2 / 1` is 40px wide even
  when the file is square. The same square file with only the height stays
  20px wide.

- A collapsed table cell's border box is the content, the padding, and
  one border. The cell starts half a pixel inside the table, and the next
  cell starts where the previous one ends. The sample page also has an
  italic word.
- Inline boxes use a pixel ascent and descent. A word is 17px tall and
  `<small>` is 15px. A subscript and a superscript are 15px.

- A line with a subscript includes the subscript's line gap, so the
  line is 26.4px and the next line starts with Chromium. An image on the
  baseline makes its line 24px. `<big>` is 21px tall.

- Kerning uses the unfitted pair adjustment, including between a word
  and the space after it. The link in the sample page starts at the same
  place as in a browser. A `<q>` wraps its words in quotes.
- A `<q>` uses the English quotation marks, so the quoted word is the
  same width as in a browser. A definition list indents the definition
  40px under the term.
- A subscript drops by the parent size divided by five, plus one pixel,
  and a superscript rises by the size divided by three, plus one pixel.
  The subscript line is 26.52px. A figure is indented 40px on each side.
- A word's advance rounds to the nearest 1/64px after kerning in font
  units. The sample tables are 73.875px and 48.016px wide. An address is
  an italic line across the content width.
- h4, h5, and h6 use the browser's size and margin. A space between two
  elements is kept. The sample page also has the smaller headings, the
  common phrasing elements, center, and the sectioning elements.
- A fieldset has a 2px groove border and its legend sits on the top edge.
  A closed details shows only the summary. A header cell is centered, and
  a separate table keeps 2px of border spacing.
- A video and a canvas are 300 by 150. Progress is 160 by 16 and meter is
  80 by 16, both 0.2em below the baseline. Audio is not shown.
- A ruby annotation is half size and sits above its base. A longer
  annotation overhangs by half its font size on each side, and the line
  grows to 26px.
- A button is 35 by 21, a text field is 177 by 21, a select fits its
  label at 49 by 19, and a textarea is 181 by 40.
- An iframe is 300 by 150 inside a 2px border, and an object is 300 by
  150 on the same baseline. bdi, bdo, and data are ordinary inline words.
- A closed dialog is hidden. An open dialog is a centered white box with
  a 3px border and 1em of padding, 13px from the top. search is a block
  and output is an inline word.
- A picture shows its image at the given size, and the line grows to fit
  it. A map and its areas take no space between the words around them.
- A col covers its cell and a colgroup covers the row. A slot's fallback
  is ordinary text. A datalist is not shown.
- A footer row is painted after the body even when it comes first in the
  source. A menu indents its item by 40px. A heading group holds its
  heading.
- A directory list indents like a menu. A select grows to its longest
  option or group label. wbr wraps a narrow line, and noscript is not shown.
- An optgroup label is bold, so a select is as wide as that label. The
  sample control is 65px wide and 19px tall.
- An open dialog stays where it would have sat in the flow, centered on
  that line. The block after it starts in the same place.
- A video line is 154px. Progress and meter sit on it without adding their
  font's line gap.
- A font element uses the size, color, and face attributes. strike is
  struck through. A marquee fills its line, and that line is 22px.
- listing and xmp are preformatted monospace blocks. An abbr or acronym
  with a title is underlined with dots. nobr does not wrap.
- tt is monospace, blink is an ordinary word, and image is an img.
  isindex adds no search form. plaintext is preformatted.
- An embed with a resource uses its image or its width and height. Those
  attributes also size an iframe and an object, unless author CSS sets them.
- A frameset fills the viewport. Columns and rows use pixels, percentages,
  or stars, and the default border leaves a 6px gap. noframes is hidden.
- An rb element is the ruby base. For WWW with the annotation note, that
  box is 45.31 by 17 at the same x as the ruby.
- An rt inside rtc stays full size and follows the base on the line. The
  ruby is 72.86 by 17, and the container starts where the base ends.
- An open details shows its body and the summary marker points down. The
  box is 52px tall, and the paragraph starts 34px down.
- A checkbox and a radio are 13px. Submit and reset use the button border
  and shrink to the label instead of the text-field width.
- A file input is 253 by 21, a range is 129 by 16, and a color input is
  50 by 27.
- A time input is 103 by 24: 98px of content, 1px of left padding, and a
  2px inset border.
- Progress paints a blue bar and meter a green bar, each across half the
  track when the value is half of the range.
- A range draws a blue track up to its thumb. A color input fills with
  its value.
- A file input paints a Choose File button and the label No file chosen.
- A select paints a downward triangle in the gutter at its right edge.
- A checked checkbox and radio are blue. An empty checkbox is a gray box.
- An open dialog's text moves with the centered box instead of staying at the static x.
- A fieldset border crosses the middle of the legend and leaves a gap behind it.
- That border is not painted again across the fieldset's text line.
- File, range, color, and time share Chromium's baselines. The line is 28.5px.
- A fieldset groove is a dark pixel beside the border color, not one dark stroke.
- An empty time input shows --:-- -- and a clock inside a gray border.
- A color input keeps its swatch inside a gray frame instead of filling the control.
- An iframe border is gray, matching Chromium's inset frame instead of black.
- The default hr is Chromium's two grays, 154 over 238.
- A range has Chromium's 2px side margin, so the controls after it sit 4px farther right.
- A 1px border fills one pixel instead of a stroke that spills into the next row.
- A fieldset's bottom groove uses the last pixel whose center is inside the box.
- A text input's border is a one-pixel gray line, the same edge Chromium paints.
- A range track is 6px and centered in the control, matching Chromium's bar.
- An embed with a source paints that image, the same as an img.
- The range track is a rounded bar, so the ends are not square.
- A progress or meter track is a 6px rounded bar centered in the control.
- An iframe border is Chromium's inset gray, 154 on the top and left and 238 on the bottom and right.
- A solid border fills its own pixels, so a 3px dialog edge does not fringe into the next row.
- A checkbox margin is 3px and a radio margin matches Chromium, so the line is 22px tall.
- The range thumb is a blue disc, painted after the track clip is restored.
- A file button border uses the nearer pixel, so a box at 2922.09 does not paint one row low.
- A button paints Chromium's 1px gray rounded edge instead of a 2px outset bevel.
- An empty time field's placeholder is Chromium's dark gray, not the border gray.
- A used margin truncates to 1/64px, so 0.83em of 24px is 19.90625 and the time field shares Chromium's pixel.
- A range track has Chromium's one-pixel fringe, blue beside the fill and gray beside the rest.
- Progress and meter bars use that same fringe, and a meter's fringe stays gray.
- An empty date field is sized from mm/dd/yyyy and paints that placeholder with a calendar.
- The date field leaves room for Chromium's calendar, a gray frame with a black header.
- Month and week fields use the same calendar and their own placeholders.
- A datetime-local field shows mm/dd/yyyy, --:-- -- and the same calendar.
- Placeholder hyphens are solid dark bars, the dash Chromium paints.
- Those dashes sit on Chromium's row for both the time field and the date line.
- Each placeholder dash is five pixels wide, the bar Chromium paints.
- A button's background stays on the button. The anonymous line behind the label no longer paints that gray across the rest of the line.
- A textarea paints Chromium's resize grip, two gray diagonal marks in the bottom-right corner.
- A password field masks each character with a disc, 0.35em apart, instead of the typed text.
- An image input is the image's own size and paints that image, with no text-field border.
- A select with a size shows each option on a 17px row, and the selected row is gray.
- A summary's disclosure triangle sits on the left and is about 8px across, the mark Chromium paints.
- A list bullet is the small disc Chromium paints, 14px left of the item.
- An ordered-list number sits on Chromium's column, four pixels before the item.
- An svg with no size is 300 by 150. A viewBox stretches it to the line and keeps the ratio.
- SVG text is drawn at its x and y in the fill color.
- A frameset border is Chromium's gray bar, dark on the leading edge and black on the trailing edge.
- A table border attribute draws an outset frame and an inset edge on each cell, at Chromium's size.
- cellspacing and cellpadding set the gap and the cell padding Chromium uses.
- bgcolor on a body, table, row, or cell paints that background. An author background wins.
- align centers a line or a table, moves cell text, and floats a replaced element.
- valign on a cell or its row raises the text to the middle or drops it to the bottom.
- width and height on a table, row, cell, column, or rule set the size Chromium uses.
- rules collapses a table and draws only the row, column, or group lines Chromium draws.
- frame draws only the outer sides Chromium draws, at the border attribute's width.
- bordercolor paints the table and its cells in that color. An author border color wins.
- hr size sets the rule's height, and noshade paints it as a solid gray bar.
- nowrap keeps a cell on one line and widens the table. An author white-space wins.
- type on a list or item sets the marker: letters, roman numerals, or a square. An author list style wins.
- br clear drops the next line below the float. An author clear wins.
- hspace and vspace put margin around an image. An author margin wins on that side.
- border on an image draws a solid black frame. An author border wins.
- color on a rule paints it solid in that color. An author border color wins.
- reversed counts an ordered list down from its length, or from start.
- hidden removes an element. An author display wins, and until-found stays visible.
- dir=rtl aligns the line to the right and keeps source order. An author direction wins.
- disabled fades a button and grays a field. An author color wins.
- A placeholder is gray, and a typed value stays the field's own color.
- cols and rows size a textarea from the character cell. An author size wins.
- size on a text field sets its width in characters. An author width wins.
- textarea wrap=off stays on one line, and soft wraps. An author white-space wins.
- A meter is green in the optimum region, yellow beside it, and red on the far side.
- width and height on a canvas or video set the size Chromium uses. An author size wins.
- An indeterminate progress paints a short blue bar. A value of zero stays empty.
- A disabled fieldset fades its controls. A control in the first legend stays enabled.
- A list select shows an optgroup label in bold, indents its options, and grays a disabled group.
- A dotted underline is Chromium's 2px squares with a 2px gap.
- An open disclosure triangle reaches Chromium's right edge, and its tip sits on Chromium's row.
- body text, link, and background set the color and tiled image Chromium uses. An author rule wins.
- background on a table, row, or cell tiles that image. A div ignores it, and an author image wins.
- leftmargin and topmargin set the body margin. marginwidth and marginheight win when both are set.
- align on a rule moves it to the center or the right. align on a legend does the same. An author margin or text-align wins.
- frameborder=0 removes an iframe's border. A non-zero integer keeps it, and an author border wins.
- align on an image sets top, middle, absmiddle, bottom, or absbottom. An author vertical-align wins.
- width, height, and bgcolor on a marquee set the size and color Chromium uses. An author rule wins.
- caption align=bottom puts the caption under the table. Left and right stay centered. An author caption-side wins.
- table align=left or right floats the table. align=center still centers it. An author float wins.
- A col with a span gives each of those columns its width. An author width wins.
- A rowspan height covers every spanned row and the gap between them. The extra is shared.
- visibility:collapse removes a table row and its gap. The next row moves up.
- visibility:collapse on a col removes that column and one gap. The later columns move over.
- visibility:collapse on a colgroup removes every column in the group.
- visibility:collapse on a row group removes those rows. The gap between groups stays.
- A short ruby annotation stretches to the base. The glyphs stay centered.
- A table cell centers its text. valign and an author vertical-align still win.
- A right-to-left bdo reverses its characters. A left-to-right bdo does not.
- noembed and param are hidden. An author display still shows a noembed.
- An object with fallback content shrinks to that content. An empty object stays 300 by 150.
- A hidden input is not shown. An author display still shows it.
- A tab in pre advances to the next tab stop. tab-size changes the stop.
- A broken image with no size collapses. An image with only alt shows that text.
- A broken image with only a width or a height leaves the other side empty. A loaded image keeps its ratio.
- A details element with no summary still shows Chromium's disclosure row.
- An image with only alt leaves 16px for Chromium's broken-image icon.
- A popover stays hidden. An author display still shows it.
- table-layout:fixed keeps the table width. Automatic layout still grows for nowrap.
- Audio with controls is Chromium's 300 by 54 bar. Without controls it stays hidden.
- An object with image data paints that image.
- A video poster is drawn with object-fit contain.
- A picture source that matches replaces the img. One that does not is skipped.
- An img srcset replaces a broken src, including a width descriptor.
- A srcset width descriptor follows the viewport. A narrow window keeps the smaller image.
- A srcset density descriptor picks 1x on this screen. 2x is left for a denser display.
- An iframe srcdoc paints that document inside the frame.
- An iframe src paints that document. srcdoc still wins when both are set.
- An object or embed whose resource is an HTML document paints that document.
- A sizes list picks the first source size whose media condition matches.
- An iframe whose src is an image paints that image at the top left.
- A frame src paints its image or document inside the frame.
- A frame marginwidth and marginheight replace the body margin. An author margin still wins.
- An iframe marginwidth and marginheight inset the document the same way. An author margin still wins.
- align on an object, embed, or iframe moves it the way it moves an image.
- align on an image button floats or shifts it, and left also sits at the top of the line.
- align on a row group centers or shifts the cells. A cell's own align still wins.
- valign on a row group raises or lowers the cells. A cell's own valign still wins.
- A column bgcolor paints behind its cells. A cell or row background still covers it.
- A column background image paints behind its cells. A cell background still covers it.
- A row group bgcolor or background paints behind its rows. A cell background still covers it.
- hspace and vspace on a marquee set both sides. An author margin on one side still wins.
- rowspan zero covers the rest of the row group and stops at the next group.
- align=middle centers text and a rule the way align=center does. A table stays put.
- A percentage or pixel column width is kept when the table width is set.
- A first-row cell percentage or pixel width sets that column the same way.
- A later row's percentage widths set the columns when earlier rows do not.
- An image width percentage is a share of its container. An author width still wins.
- An image height percentage is a share of its container. An author height still wins.
- A canvas width or height percentage is that many pixels. An author size still wins.
- An svg width or height percentage is a share of its container. An author size still wins.
- An image button percentage is a share of its container. A text field ignores it.
- A colspan percentage splits across its columns. A column width still wins.
- An audio control shows the time, track, and volume beside the play mark.
- A radio is a disc. A checked one is blue, and an unchecked one keeps a round edge.
- A checkbox corner is rounded. The inside of a checked box stays blue.
- A disabled checkbox is gray. An enabled one stays blue.
- A disabled button is a light gray face. An enabled button keeps its darker edge.
- A circle list marker is a hollow ring. It does not grow a line to the text.
- A long ruby annotation widens the base. Each character takes an equal share.
- Text stays between a left float and a right float. It continues underneath them.
- An hr with a width is centered. align=left keeps it at the start, and an author margin still wins.
- A reset button paints Reset and a submit button paints Submit when they have no value. An author value still wins.
- A math identifier is italic, and an infix operator keeps space on each side. A fence and a prefix operator stay tight.
- A math superscript sits above the base and a subscript sits below it. The script is about 71% of the base.
- A math fraction stacks a smaller numerator over a bar and a denominator. Both are centered.
- A square root draws a radical beside the expression and a bar over it.
- An nth root puts a half-size index in the radical's upper corner. The radicand still starts after the sign.
- display=block makes math a block and centers it. An author alignment still wins.
- A combined subscript and superscript stack in one column beside the base. The subscript sits higher than it would alone.
- An accent sits above its base, and an underscript sits below it. The narrower one is centered.
- An under-over limit stacks in display math and sits beside the base when the math is inline. The limits are centered on the base.
- menclose notation=box draws a rectangle around its contents, and updiagonalstrike draws a line from the lower left to the upper right. The box stays the size of the contents.
- mathcolor sets the text color and mathbackground sets the background. An author color still wins, and a child inherits the color.
- mathsize sets the font size from a length or a percentage. small, normal, and big stay at the inherited size, and an author font-size still wins.
- mspace width is a gap. height sits above the baseline and depth sits below it.
- A math table sizes each column to its widest cell and centers the cell contents. A row is at least the math strut.
- Postscripts sit to the right of a multiscript base and prescripts sit to the left. Each pair shares a column.
- mpadded width sets the advance. lspace shifts the contents right and voffset shifts them up. A leading plus is ignored.
- An annotation is hidden. A math action shows its first child and hides the rest.
- `html/details/first-summary`: Render only the first direct summary in closed details elements
- `html/summary/only-first-has-marker`: Show disclosure markers only on the first direct summary of each details element
- `html/details/exclusive-group`: Keep only the first open details element in each named group
- `html/link/rel-token`: Match stylesheet as a complete case-insensitive link rel token
- `html/link/media`: Honor media queries on linked stylesheets
- `html/link/disabled`: Skip loading linked stylesheets when the disabled attribute is present
- `html/style/media`: Honor media queries on HTML style elements
- `html/style/non-css`: Ignore HTML style elements with non-CSS types
- `html/base/first-href`: Use the first base element with an href to resolve document URLs
- `html/title`: Collapse ASCII whitespace in HTML document titles
- `html/div/hidden-until-found`: Keep the box and padding, suppress its contents, and honor author content-visibility overrides.
- `html/bdi`: Derive bdi direction from the first strong Unicode character
- `html/br`: Respect line-height across breaks without applying an inline block's vertical alignment to its text.
- `html/source`: Match picture source MIME types exactly and ignore parameters
- `html/object`: Suppress object fallback content when its image loads successfully
- `html/img/density-correction`: Apply selected srcset density to intrinsic image sizing and painting
- `html/img/sizes`: Derive intrinsic image dimensions from srcset width descriptors and sizes
- `html/img/broken-alt`: Size images with unresolved sources from their alt text
- `html/area/hit`: Hit-test image map areas in document order using image-relative coordinates
- `html/audio/controls`: Exclude audio fallback content from layout
- `html/video`: Suppress video fallback content during layout
- `html/canvas`: Suppress canvas fallback content during layout
- `html/colgroup`: Paint column group backgrounds per originating cell beneath child columns
- `html/tr`: Paint table row backgrounds per cell while preserving cell overrides and border spacing
- `html/input/search`: Strip carriage returns and line feeds from search input values
- `html/input/tel`: Strip carriage returns and newlines from telephone input values
- `html/input/url`: Strip line breaks and trim surrounding ASCII whitespace from URL input values
- `html/input/email`: Sanitize email input values and trim individual addresses in multiple fields
- `html/input/radio-group`: Keep only the last checked radio in each name and form group.
- `html/input/number`: Sanitize number input values to valid floating-point numbers
- `html/input/date`: Keep a valid date string and treat an invalid date as empty.
- `html/input/month`: Keep a valid month string and treat an invalid month as empty.
- `html/input/week`: Keep a valid week string and treat an invalid week as empty
- `html/input/time`: Sanitize time input values to valid HTML time strings
- `html/input/datetime-local`: Keep a valid datetime-local string and treat an invalid value as empty
- `html/input/file`: Ignore file input values and pluralize labels when multiple is set
- `html/input/range-step`: Snap range input values to the nearest step before painting.
- `html/input/color`: Sanitize color input values to a simple hex color
- `html/input/state-required`: Match :required on supported form controls
- `html/input/state-read-only`: Match :read-only on immutable form controls and other non-editable elements
- `html/input/state-placeholder-shown`: Match :placeholder-shown on empty fields with a placeholder
- `html/input/state-out-of-range`: Match :out-of-range on inputs outside min and max
- `html/input/state-invalid`: Match :invalid on controls that fail constraint validation.
- `html/input/state-valid`: Match :valid on constraint-satisfying controls, forms, and fieldsets
- `html/form/successful-controls`: Encode successful form controls with their submitted values
- `html/label/activation`: Activate a label's control when the label is clicked
- `html/select/selection`: Show the last selected option in a single select
- `html/option/label`: Paint an option's label attribute instead of its value or text
- `html/optgroup/disabled`: Skip disabled optgroup options in select default selection
- `html/selectedcontent`: Clone the selected option into selectedcontent
- `html/output`: Paint an output element's scripted value as its text content
- `html/progress`: Hide progress fallback and clamp the painted value to max
- `html/meter`: Hide meter fallback so the ranged gauge value paints alone.
- `html/fieldset/disabled`: Keep first-legend controls enabled in a disabled fieldset.
- `html/template`: Keep template contents inert so their styles and scripts stay unused.
- `html/slot/assignment`: Assign named slot content from a declarative shadow root
- `html/marquee`: Place a marquee using its hspace and vspace margins.
- `html/wpt/dom/directionality/bdi-element-invalid-dir.html`: Keep an RTL text run inside its line when the painted advance exceeds the cursor step.
- `html/wpt/dom/elements/global-attributes/dir_auto-N-EN.html`: Default dir=auto to LTR when no strong character is found
- `html/wpt/dom/elements/global-attributes/dir_auto-isolate.html`: Isolate dir=auto so surrounding text can reorder
- `html/wpt/dom/elements/global-attributes/dir_auto-pre-N-between-Rs.html`: Resolve pre dir=auto direction separately in each paragraph
- `html/wpt/dom/elements/global-attributes/dir_auto-textarea-N-between-Rs.html`: Paint textarea dir=auto paragraphs with independent bidi direction
- `html/wpt/dom/elements/global-attributes/style-01.html`: Apply style attribute rules and descendant selectors
- `html/wpt/dom/elements/requirements-relating-to-bidirectional-algorithm-formatting-characters/dir-isolation-001a.html`: Isolate dir=ltr and dir=rtl from surrounding bidi text
- `html/wpt/editing/editing-0/contenteditable/contenteditable-overflow-height.html`: Keep an empty editing host one line tall when overflow clips
- `html/wpt/editing/the-hidden-attribute/hidden-until-found-004.html`: Paint lightblue until-found backgrounds and keep contained sizes matched
- `html/wpt/obsolete/requirements-for-implementations/the-marquee-element-0/marquee-min-intrinsic-size.html`: Align an inline-block around a marquee on the marquee line baseline
- `html/wpt/rendering/non-replaced-elements/flow-content-0/div-align.html`: Align block descendants for HTML align left, center, and right
- `html/wpt/rendering/non-replaced-elements/form-controls/select-sizing-001.html`: Honor CSS transparent so hidden select labels do not paint
- `html/wpt/rendering/non-replaced-elements/form-controls/text-transform.html`: Reset form-control text-transform unless the control sets it
- `html/wpt/rendering/non-replaced-elements/lists/li-type-supported.html`: Honor li type=none as list-style-type none
- `html/wpt/rendering/non-replaced-elements/lists/list-style-position-quirks-mode.html`: Put list markers inside the item in quirks mode
- `html/wpt/rendering/non-replaced-elements/lists/ol-type-unsupported-circle.html`: Ignore unsupported circle type on ordered lists
- `html/wpt/rendering/non-replaced-elements/lists/ul-type-supported.html`: Honor ul type=none as list-style-type none
- `html/wpt/rendering/non-replaced-elements/tables/table-border-1.html`: Treat empty and invalid table border attributes as a 1px frame
- `html/wpt/rendering/non-replaced-elements/tables/table-cell-width-s.html`: Treat zero table-cell widths as auto and place adjacent floats side by side
- `html/wpt/rendering/non-replaced-elements/tables/table-direction.html`: Reverse table columns when direction is rtl
- `html/wpt/rendering/non-replaced-elements/tables/table-row-height.html`: Honor table display so block rows use the height attribute
- `html/wpt/rendering/non-replaced-elements/tables/table-width-s.html`: Treat a zero table width attribute as auto
- `html/wpt/rendering/non-replaced-elements/the-br-element/br-clear-presentational-hints.html`: Clear following blocks after br clear and clamp flex max-width
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/absolute-fixed-in-legend.html`: Paint legend abspos and fixed boxes over fieldset content
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/empty-scrollable.html`: Reset cascaded styles with CSS all so empty scrollable fieldsets match blocks
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-border-gap-negative-margin.html`: Gap fieldset borders where a negatively margined legend overlaps them
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-border-gap-position-relative.html`: Center a short legend on a thick fieldset border and keep the gap
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-border-radius-with-alpha.html`: Paint a rounded translucent fieldset border on the legend frame
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-containing-block.html`: Use a filtered fieldset as the containing block for fixed children
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-content-rtl.html`: Paint a legend-less fieldset groove like a div
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-list-item.html`: Suppress list markers on fieldsets with display list-item
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/fieldset-painting-order.html`: Preserve fieldset content margins below the legend
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/grid-template-propagation.html`: Propagate a fieldset grid template so named areas size their items
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-auto-margins.html`: Place legends with auto inline margins in the fieldset content box
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-block-margins-2.html`: Honor legend block margins and rotate around transform-origin
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-block-margins.html`: Keep legend content margins and paint a negative z-index layer behind the fieldset
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-display-rendering.html`: Blockify rendered legends and keep table-cell children in one row
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-list-item-numbering.html`: Number list-item legends in source order and close the gap they leave
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-position-relative.html`: Keep the fieldset border gap at a relative legend's static position
- `html/wpt/rendering/non-replaced-elements/the-fieldset-and-legend-elements/legend-tall.html`: Grow a specified fieldset when a tall legend overflows it
- `html/wpt/rendering/non-replaced-elements/the-frameset-and-frame-elements/frameset-visibility-hidden.html`: Match an intentionally blank reference when a hidden frameset paints nothing
- `html/wpt/rendering/non-replaced-elements/the-frameset-and-frame-elements/large-cols-abssize.html`: Fill a frameset from a huge column and paint the frame document canvas
- `html/wpt/rendering/non-replaced-elements/the-hr-element-0/color.html`: Paint hr color attributes as solid rules with a gray fallback
- `html/wpt/rendering/non-replaced-elements/the-hr-element-0/width.html`: Parse hr width attributes as HTML dimensions and map zero to 0%
- `html/wpt/rendering/replaced-elements/attributes-for-embedded-content-and-images/input-align-right-1.html`: Give a missing image button a broken-image box and float align=right
- `html/wpt/rendering/replaced-elements/attributes-for-embedded-content-and-images/input-border-radius.html`: Round uniform solid borders on inputs with border-radius
- `html/wpt/rendering/replaced-elements/attributes-for-embedded-content-and-images/input-image-inline-alt.html`: Flow missing image-button alt text with the inline display
- `html/wpt/rendering/replaced-elements/attributes-for-embedded-content-and-images/number-placeholder-right-aligned.html`: Right-align number input placeholders with text-align
- `html/wpt/rendering/replaced-elements/the-select-element/customizable-select/min-size-empty-001-ref.html`: Clamp empty base-select size to 24px by max(1lh, 24px)
- `html/wpt/rendering/replaced-elements/the-select-element/select-1-block-size-001.html`: Size a closed select from line-height even when width is specified
- `html/wpt/rendering/replaced-elements/the-select-element/select-button-min-height-001.html`: Honor min-height on selects and buttons after auto sizing
- `html/wpt/rendering/replaced-elements/the-select-element/select-display-inline.html`: Keep a display:inline select atomic so transforms apply
- `html/wpt/rendering/replaced-elements/the-select-element/select-empty.html`: Ignore display:none options when sizing and painting a select
- `html/wpt/rendering/replaced-elements/the-select-element/select-text-decoration.html`: Keep ancestor text-decoration and color from painting inside a select
- `html/wpt/rendering/sections/headingoffset-and-headingreset.html`: Apply headingoffset levels to :heading styles and labels
- `html/wpt/rendering/the-details-element/details-content-pseudo-attr.html`: Generate ::details-content ::before and ::after from attr()
- `html/wpt/rendering/the-details-element/details-display-type-001.html`: Place an open details subgrid and its generated grid items on the parent tracks
- `html/wpt/rendering/the-details-element/details-display-type-002.html`: Wrap open details content in a ::details-content box
- `html/wpt/rendering/the-details-element/details-pseudo-elements-001.html`: Paint ::details-content backgrounds behind the open body
- `html/wpt/rendering/the-details-element/details-pseudo-elements-002.html`: Reveal closed details content when ::details-content is visible

## Next

1. `html/wpt/rendering/the-details-element/details-pseudo-elements-004.html`
