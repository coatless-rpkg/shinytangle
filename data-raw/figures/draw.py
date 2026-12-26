"""A small drawing kit for the figures: text as outlines, threads, and notes.

Every letter becomes a path, so a figure looks the same everywhere and loads nothing.
Needs fonttools, brotli and uharfbuzz. See README.md for the fonts.
"""

from __future__ import annotations

import io
import math
from pathlib import Path

import uharfbuzz as hb
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.ttLib import TTFont

HERE = Path(__file__).resolve().parent
KATEX = HERE.parents[1] / "inst" / "www" / "katex" / "fonts"

PALETTES = {
    "light": dict(ink="#22304A", soft="#5B6B84", line="#C9D5E6", panel="#F3F6FB", page="#FFFFFF",
                  blue="#1D5FC4", tint="#E3ECFA", coral="#C93B25", hot="#E8503A", glow="#FBE4DF",
                  a="#0072B2", b="#A46313", c="#900562"),
    "dark": dict(ink="#E6ECF7", soft="#A9B7CF", line="#36486D", panel="#17233D", page="#1D2B49",
                 blue="#7DB0FF", tint="#24395F", coral="#FF9380", hot="#FF7E67", glow="#4A2F38",
                 a="#6CB8EE", b="#C7A01E", c="#F66AA1"),
}

FACES = {
    "text": "figtree-latin-500-normal", "bold": "figtree-latin-700-normal",
    "code": "jetbrains-mono-latin-500-normal",
    "math": "KaTeX_Main-Regular", "var": "KaTeX_Math-Italic",
}


def num(v: float) -> str:
    return f"{v:.1f}".rstrip("0").rstrip(".") or "0"


class Face:
    def __init__(self, path: Path):
        font = TTFont(path)
        font.flavor = None
        raw = io.BytesIO()
        font.save(raw)
        self.glyphs, self.order = font.getGlyphSet(), font.getGlyphOrder()
        self.em = font["head"].unitsPerEm
        self.hb = hb.Font(hb.Face(raw.getvalue()))
        self.known = font.getBestCmap()

    def shape(self, text):
        missing = [ch for ch in text if ord(ch) not in self.known]
        if missing:
            raise ValueError(f"no glyph for {missing} in {text!r}")
        buf = hb.Buffer()
        buf.add_str(text)
        buf.guess_segment_properties()
        hb.shape(self.hb, buf, {"liga": False, "calt": False})
        return [(self.order[i.codepoint], p.x_advance, p.x_offset) for i, p in
                zip(buf.glyph_infos, buf.glyph_positions)]


class Fonts:
    def __init__(self, folder: Path):
        self.folder, self.faces = folder, {}

    def __getitem__(self, name) -> Face:
        if name not in self.faces:
            file = FACES[name]
            self.faces[name] = Face((KATEX if file.startswith("KaTeX") else self.folder) / f"{file}.woff2")
        return self.faces[name]


class Box:
    """Where a piece of text ended up."""

    def __init__(self, x, base, width, size):
        self.left, self.right, self.base, self.size = x, x + width, base, size
        self.x = x + width / 2
        self.top, self.under = base - size * 0.78, base + size * 0.36
        self.middle = base - size * 0.32


class Figure:
    def __init__(self, fonts, mode, width, height, label):
        self.fonts, self.c, self.width, self.height, self.label = fonts, PALETTES[mode], width, height, label
        self.defs, self.back, self.body, self.front = {}, [], [], []

    # -- text ---------------------------------------------------------------
    def measure(self, text, size, face="text"):
        f = self.fonts[face]
        return sum(a for _, a, _ in f.shape(text)) * size / f.em

    def text(self, x, base, text, size=18, face="text", fill="ink", anchor="start"):
        f, width = self.fonts[face], self.measure(text, size, face)
        x -= {"start": 0, "middle": width / 2, "end": width}[anchor]
        pen_x, scale, uses = 0, size / f.em, []
        for name, advance, offset in f.shape(text):
            key = (face, name)
            if key not in self.defs:
                pen = SVGPathPen(f.glyphs, ntos=lambda v: f"{v:.0f}")
                f.glyphs[name].draw(pen)
                self.defs[key] = (f"g{len(self.defs)}", pen.getCommands())
            ident, outline = self.defs[key]
            if outline:
                uses.append(f'<use href="#{ident}" x="{num(pen_x + offset)}"/>')
            pen_x += advance
        self.body.append(f'<g transform="translate({num(x)} {num(base)}) scale({scale:.5f} {-scale:.5f})" '
                         f'fill="{self.c.get(fill, fill)}">{"".join(uses)}</g>')
        return Box(x, base, width, size)

    def run(self, x, base, pieces, size=18, face="text", anchor="start"):
        """Pieces of text in a row. A piece is text, or (text, kind) with kind:
        'input' for something to change, 'result', or the name of a color."""
        pieces = [p if isinstance(p, tuple) else (p, "ink") for p in pieces]
        total = sum(self.measure(t, size, face) for t, _ in pieces)
        x -= {"start": 0, "middle": total / 2, "end": total}[anchor]
        boxes = []
        for t, kind in pieces:
            if kind == "input":
                w = self.measure(t, size, face)
                self.underline(x, x + w, base + size * 0.25, max(1.4, size / 18))
            box = self.text(x, base, t, size, "bold" if kind == "result" and face == "text" else face,
                            {"input": "blue", "result": "ink"}.get(kind, kind))
            boxes.append(box)
            x = box.right
        return boxes

    def underline(self, x0, x1, y, width, stroke="blue"):
        n = max(2, round((x1 - x0) / (width * 4.2)))
        dash = (x1 - x0) / (n + (n - 1) * 0.7)
        self.body.append(f'<path d="M{num(x0)} {num(y)}H{num(x1)}" stroke="{self.c[stroke]}" stroke-width="{num(width)}" '
                         f'stroke-dasharray="{dash:.2f} {dash * .7:.2f}"/>')

    # -- shapes -------------------------------------------------------------
    def add(self, svg, layer="body"):
        getattr(self, layer).append(svg)

    def rect(self, x, y, w, h, fill="panel", stroke=None, r=12, width=1.5, layer="back"):
        edge = f' stroke="{self.c[stroke]}" stroke-width="{num(width)}"' if stroke else ""
        self.add(f'<rect x="{num(x)}" y="{num(y)}" width="{num(w)}" height="{num(h)}" rx="{num(r)}" '
                 f'fill="{self.c.get(fill, fill)}"{edge}/>', layer)

    def line(self, d, stroke="ink", width=2.0, dash=None, layer="body", cap="round"):
        extra = f' stroke-dasharray="{dash}"' if dash else ""
        self.add(f'<path d="{d}" fill="none" stroke="{self.c.get(stroke, stroke)}" stroke-width="{num(width)}" '
                 f'stroke-linecap="{cap}" stroke-linejoin="round"{extra}/>', layer)

    def dot(self, x, y, r=4, fill="blue", stroke=None, width=2, layer="body"):
        edge = f' stroke="{self.c[stroke]}" stroke-width="{num(width)}"' if stroke else ""
        self.add(f'<circle cx="{num(x)}" cy="{num(y)}" r="{num(r)}" fill="{self.c.get(fill, fill)}"{edge}/>', layer)

    def handle(self, x, y, r=9):
        self.dot(x, y, r * 1.9, "glow")
        self.dot(x, y, r, "hot", "page", 3)

    def tip(self, x, y, angle, fill="blue", size=8, layer="body"):
        """An arrowhead with its point at x, y."""
        a = math.radians(angle)
        pts = []
        for px, py in ((0, 0), (-size * 1.15, -size * 0.6), (-size * 1.15, size * 0.6)):
            pts.append(f"{num(x + px * math.cos(a) - py * math.sin(a))} {num(y + px * math.sin(a) + py * math.cos(a))}")
        self.add(f'<path d="M{"L".join(pts)}z" fill="{self.c.get(fill, fill)}"/>', layer)

    def thread(self, x0, y0, x1, y1, stroke="blue", width=2.6, bend=0.5, arrow=True, layer="body"):
        """A thread that leaves and arrives upright."""
        down = 1 if y1 > y0 else -1
        end = y1 - down * (8 if arrow else 0)
        k = abs(end - y0) * bend
        self.line(f"M{num(x0)} {num(y0)}C{num(x0)} {num(y0 + down * k)} {num(x1)} {num(end - down * k)} {num(x1)} {num(end)}",
                  stroke, width, layer=layer)
        if arrow:
            self.tip(x1, y1, 90 * down, stroke, layer=layer)
        else:
            self.dot(x1, y1, 3.4, stroke, layer=layer)

    def drag_arrows(self, box, size=None):
        """The pair of arrows that shows under a number."""
        s, y = size or box.size * 0.3, box.base + box.size * 0.62
        self.tip(box.x - s * 1.6, y, 180, "blue", s)
        self.tip(box.x + s * 1.6, y, 0, "blue", s)

    def note(self, x, y, lines, to=None, anchor="start", size=16, start=None, bend=(0, 0)):
        """A remark in coral, with a line to what it is about."""
        for i, t in enumerate(lines):
            self.text(x, y + i * size * 1.32, t, size, "text", "coral", anchor)
        if to:
            sx, sy = start or (x, y - size * 1.1)
            mx, my = (sx + to[0]) / 2 + bend[0], (sy + to[1]) / 2 + bend[1]
            self.line(f"M{num(sx)} {num(sy)}Q{num(mx)} {num(my)} {num(to[0])} {num(to[1])}", "coral", 1.6)
            self.dot(to[0], to[1], 3.2, "coral")

    def label_(self, x, y, text, anchor="start", size=14.5):
        """A quiet name for a panel or an axis."""
        return self.text(x, y, text, size, "bold", "soft", anchor)

    def svg(self):
        defs = "".join(f'<path id="{i}" d="{d}"/>' for i, d in self.defs.values() if d)
        return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {self.width} {self.height}" '
                f'width="{self.width}" height="{self.height}" role="img" aria-label="{self.label}"><defs>{defs}</defs>'
                f'{"".join(self.back)}{"".join(self.body)}{"".join(self.front)}</svg>\n')
