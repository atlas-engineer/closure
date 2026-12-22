"""Refresh the offline standards fixtures. Never execute downloaded code."""

import argparse
import hashlib
import io
import json
from pathlib import Path
import re
import tarfile
from urllib.request import urlopen

HERE = Path(__file__).resolve().parent


def webref(name, version, filename):
    url = f"https://registry.npmjs.org/@webref/{name}/-/{name}-{version}.tgz"
    with urlopen(url, timeout=30) as response:
        with tarfile.open(fileobj=io.BytesIO(response.read())) as archive:
            return json.load(archive.extractfile("package/" + filename))


def import_standards():
    html = webref("elements", "2.9.2", "html.json")["elements"]
    css = webref("css", "8.8.4", "css.json")["properties"]
    # A concrete example for shorthands and other non-literal initial values.
    examples = {
        "-webkit-text-stroke": "1px red", "all": "revert", "animation": "spin 1s",
        "animation-delay": "1s", "animation-range": "normal", "background": "red",
        "block-step": "10px", "color-adjust": "exact", "columns": "2",
        "column-width": "20px", "contain-intrinsic-size": "10px", "container": "box",
        "cue": "none", "flex-flow": "column wrap", "font": "12px serif",
        "font-family": "serif", "font-stretch": "condensed", "gap": "10px",
        "glyph-orientation-vertical": "auto", "grid-gap": "10px", "grid-column-gap": "10px",
        "grid-row-gap": "10px", "interest-delay": "1s", "list-style": "square",
        "marker": "none", "mask": "none", "mask-border": "none", "offset": "none",
        "outline": "1px solid red", "pause": "1s", "place-items": "center",
        "position-try": "none", "rest": "1s", "scroll-timeline": "none",
        "stop-color": "red", "stop-opacity": "0.5", "text-decoration": "underline",
        "text-decoration-skip": "none", "text-emphasis": "filled circle",
        "text-spacing": "auto", "transition": "color 1s", "view-timeline": "none",
        "voice-family": "male", "word-wrap": "break-word",
        "border-radius": "5px", "border-image": "none", "color": "red",
        "width": "10px", "height": "10px", "display": "grid", "position": "relative",
        "transform": "scale(2)", "opacity": "0.5", "box-shadow": "1px 2px red",
        "-webkit-box-align": "center", "-webkit-box-flex": "1",
        "-webkit-box-ordinal-group": "2", "-webkit-box-orient": "horizontal",
        "-webkit-box-pack": "center", "-webkit-user-select": "none",
        "environment": "auto", "front-limit": "max", "pointer-timeline": "none",
        "rule-break": "intersection", "rule-color": "red", "rule-style": "solid",
        "rule-visibility-items": "all", "rule-width": "2px", "timeline-trigger": "none",
        "timeline-trigger-activation-range": "normal", "timeline-trigger-active-range": "auto",
    }
    initials = {prop["name"]: prop.get("initial") for prop in css}

    def example(prop):
        name = prop.get("legacyAliasOf", prop["name"])
        if name in examples:
            return examples[name]
        initial = initials.get(name)
        if initial and initial.lower() not in {
            "see individual properties", "depends on user agent", "tbd", "n/a",
            "implementation-dependent", "not defined for shorthand properties",
        }:
            return initial
        if name.startswith(("inset-", "padding-", "margin-")) or "-inset" in name:
            return "2px"
        if name.startswith("corner-"):
            return "round"
        if name.startswith("border") or name.endswith("rule"):
            return {"color": "red", "style": "solid", "width": "2px",
                    "clip": "none"}.get(name.split("-")[-1], "2px solid red")
        # Every CSS property admits revert, even experimental shorthands
        # without a single specified initial value.
        return "revert"

    (HERE / "elements.txt").write_text(" ".join(el["name"] for el in html) + "\n")
    (HERE / "properties.tsv").write_text("".join(
        f'{p["name"]}\t{example(p)}\n' for p in css
    ))
    print(f"{len(html)} HTML elements, {len(css)} CSS properties")


# Restrict this adapter to literal calls, not interpolations, loops, computed
# expectations, or JS string escapes. Keep the original WPT path for diagnosis.
VALUE = re.compile(
    r"""^\s*test_(valid|invalid)_value\(\s*['"]([a-zA-Z-]+)['"]\s*,\s*"""
    r"""(['"])((?:(?!\3)[^\\\t\r\n])*)\3\s*[,)]""", re.M)
REF = re.compile(r"<link\b[^>]*>", re.I)
ATTR = re.compile(r"""(rel|href)\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]+))""", re.I)
# No scripting, network, other resources, special fonts, print, fuzzy
# matching or asynchronous test machinery in this static viewport adapter.
EXTERNAL = re.compile(
    r"<(?:script|base|iframe|embed|object|img|audio|video|canvas|svg)\b|"
    r"@import|url\s*\(|@font-face|ahem|reftest-wait|fuzzy|\.sub\.|"
    r"rel\s*=\s*['\"]?stylesheet|http-equiv|<\?xml", re.I)


def references(text):
    for tag in REF.findall(text):
        attrs = {key.lower(): a or b or c for key, a, b, c in ATTR.findall(tag)}
        rel = attrs.get("rel", "").lower()
        if rel in ("match", "mismatch"):
            yield rel, attrs.get("href", "")


def import_wpt(root, output):
    root = root.resolve()
    rows = {}
    for phase in ("html", "css"):
        if not (root / phase).is_dir():
            raise SystemExit(f"Missing {root / phase}")
        for path in sorted((root / phase).rglob("*.html")):
            relative = path.relative_to(root).as_posix()
            if not re.fullmatch(r"[\w./-]+", relative) or path.is_symlink():
                continue
            try:
                text = path.read_text(encoding="utf-8")
            except UnicodeDecodeError:
                continue
            if phase == "css" and "parsing-testcommon.js" in text:
                for kind, name, _, value in VALUE.findall(text):
                    key = f"{kind}\t{name.lower()}\t{value}"
                    digest = hashlib.sha256(key.encode()).hexdigest()[:12]
                    rows.setdefault(f"css/wpt/{name.lower()}/{kind}-{digest}",
                                    f"{key}\t{relative}")
            if "match" not in text or EXTERNAL.search(text) or "-print" in relative:
                continue
            refs = list(references(text))
            if len(refs) != 1:
                continue
            rel, href = refs[0]
            if not re.fullmatch(r"[\w./-]+\.html", href):
                continue
            ref = ((root if href.startswith("/") else path.parent) / href.lstrip("/")).resolve()
            if not ref.is_relative_to(root) or not ref.is_file() or ref == path:
                continue
            try:
                reference = ref.read_text(encoding="utf-8")
            except UnicodeDecodeError:
                continue
            if EXTERNAL.search(reference) or text == reference:
                continue
            key = f"{phase}/wpt/{relative.split('/', 1)[1]}"
            rows[key] = f"{rel}\t{relative}\t{ref.relative_to(root).as_posix()}"
    if not rows:
        raise SystemExit("No WPT cases found")
    with output.open("x") as stream:
        print(root, file=stream)
        for key, data in rows.items():
            print(key, data, sep="\t", file=stream)
    for kind in ("match", "mismatch", "valid", "invalid"):
        print(kind, sum(row.startswith(kind + "\t") for row in rows.values()))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--wpt", type=Path, help="local web-platform-tests tree")
    parser.add_argument("--output", type=Path, help="new local WPT manifest file")
    args = parser.parse_args()
    if args.wpt and args.output:
        import_wpt(args.wpt, args.output)
    elif not args.wpt and not args.output:
        import_standards()
    else:
        parser.error("--wpt and --output go together")
