"""Draw the shinytangle hex logo: light and dark, static and animated, and the site's icon.

    python3 src/gen-logos.py

Seven strands come in tangled from the left, and one of them is coral. They settle into a
single curve with a handle on it, above the name. Only the standard library is needed.
"""

from __future__ import annotations

import json
import math
from dataclasses import dataclass
from pathlib import Path

HERE = Path(__file__).resolve().parent
LETTERS = json.loads((HERE / "letters.json").read_text("utf-8"))

CORNERS = [(300, 8), (592.7, 177), (592.7, 515), (300, 684), (7.3, 515), (7.3, 177)]
RIM = 9

PALETTES = {
    "light": dict(paper="#FFFDF8", rim="#22304A", ink="#22304A", blue="#1D5FC4", coral="#E8503A", shade=0.16),
    "dark": dict(paper="#111A2E", rim="#7DB0FF", ink="#F4EFE4", blue="#7DB0FF", coral="#FF7E67", shade=0.20),
}

STRANDS, PULLED = 7, 2            # how many, and which one is coral
THIN, BOLD = 3.2, 8.0
TOP, FLOOR, MIDDLE, SPREAD = 137.0, 343.0, 246.0, 54.0  # of the curve, and where the strands run
SIZE, BASE = 88.0, 500.0          # of the name
SECONDS = 6


@dataclass(frozen=True)
class Pose:
    """Where the handle is, and how the strands lie when it is there."""

    peak: float
    twists: float
    height: float
    turn: float = 0.0

    @property
    def meet(self):
        return 350 + (self.peak - 404) / 2


REST = Pose(404, 1.5, 100)
RIGHT = Pose(438, 1.1, 56, 0.9)   # pulled to the right, the tangle comes loose
LEFT = Pose(372, 1.75, 106, -0.7)


def fmt(v: float) -> str:
    s = f"{v:.1f}".rstrip("0").rstrip(".").replace("-0.", "-.")
    return {"-0": "0", "": "0"}.get(s, s[1:] if s.startswith("0.") else s)


def ease(a, b, x):
    t = min(max((x - a) / (b - a), 0), 1)
    return t * t * (3 - 2 * t)


def bell(p: Pose, x):
    return FLOOR - (FLOOR - TOP) * math.exp(-(((x - p.peak) / SPREAD) ** 2) / 2)


def line(p: Pose, x):
    """The line that the strands turn around, and that they become."""
    k = ease(p.meet - 190, p.meet + 10, x)
    return MIDDLE * (1 - k) + bell(p, x) * k


def strand(p: Pose, i, x):
    u = min(max((p.meet - x) / (p.meet + 8), 0), 1)
    reach = p.height * math.sin(math.pi / 2 * min(u * 1.12, 1) ** 1.35)
    return line(p, x) + reach * math.sin(2 * math.pi * (p.twists * u + (i + p.turn) / STRANDS))


def spread(a, b, n):
    return [a + (b - a) * i / (n - 1) for i in range(n)]


def trace(f, xs, start="M"):
    """The function f as cubic Beziers through the x values, in short relative coordinates."""
    slope = lambda x: f(x + 0.5) - f(x - 0.5)
    at = [round(xs[0], 1), round(f(xs[0]), 1)]
    d = f"{start}{fmt(at[0])} {fmt(at[1])}c"
    parts = []
    for a, b in zip(xs, xs[1:]):
        h = (b - a) / 3
        points = [(a + h, f(a) + slope(a) * h), (b - h, f(b) - slope(b) * h), (b, f(b))]
        parts.append(" ".join(f"{fmt(x - at[0])} {fmt(y - at[1])}" for x, y in points))
        at = [round(at[0] + round(b - at[0], 1), 1), round(at[1] + round(f(b) - at[1], 1), 1)]
    return d + " ".join(parts).replace(" -", "-")


def strand_path(p: Pose, i):
    return trace(lambda x: strand(p, i, x), spread(-8, p.meet - 4, 17))


def curve_path(p: Pose):
    """The curve as a shape, because it grows out of the strands from thin to bold."""
    first = p.meet - 44

    def edge(side):
        def f(x):
            half = (1.4 + (BOLD - 1.4) * ease(first, p.meet + 40, x)) / 2
            return line(p, x) + side * half * math.hypot(1, line(p, x + 0.5) - line(p, x - 0.5))
        return f
    xs = spread(first, 612, 19)
    return trace(edge(-1), xs) + trace(edge(1), xs[::-1], "L") + "z"


def shade_path(p: Pose):
    return trace(lambda x: bell(p, x), spread(p.peak - 3.3 * SPREAD, p.peak + 3.3 * SPREAD, 15)) + "z"


def hexagon(inset=0.0):
    k = 1 - inset / 292.7
    return "M" + "L".join(f"{fmt(300 + (x - 300) * k)} {fmt(346 + (y - 346) * k)}" for x, y in CORNERS) + "z"


def name(c):
    """shiny in roman and tangle in italics, with the dashed underline of a number to drag."""
    k = SIZE / LETTERS["unitsPerEm"]
    widths = [LETTERS["words"][w]["width"] * k for w in ("shiny", "tangle")]
    x, out = 300 - sum(widths) / 2, ""
    for word, width, fill in zip(("shiny", "tangle"), widths, (c["ink"], c["blue"])):
        shapes = "".join(f'<path transform="translate({fmt(at)} 0)" d="{d}"/>' for at, d in LETTERS["words"][word]["letters"])
        out += f'<g transform="translate({fmt(x)} {fmt(BASE)}) scale({k:.4f} {-k:.4f})" fill="{fill}">{shapes}</g>'
        x += width
    a, b, n, gap = x - widths[1] + 2, x - 5, 11, 0.8
    dash = (b - a) / (n + (n - 1) * gap)
    return out + (f'<path d="M{fmt(a)} {fmt(BASE + 26.4)}H{fmt(b)}" stroke="{c["blue"]}" stroke-width="3.8" '
                  f'stroke-dasharray="{dash:.2f} {dash * gap:.2f}"/>')


TIMES, STEPS = "0;.37;.51;.72;.88;1", [REST, REST, RIGHT, LEFT, REST, REST]
EASE = ";".join([".45 0 .25 1"] * 5)


def move(attribute, value, tag="animate", extra=""):
    values = ";".join(value(p) for p in STEPS)
    return (f'<{tag} attributeName="{attribute}"{extra} dur="{SECONDS}s" repeatCount="indefinite" calcMode="spline" '
            f'keyTimes="{TIMES}" keySplines="{EASE}" values="{values}"/>')


def picture(c, p, *, live: bool) -> str:
    """The strands, the curve and the handle. The live one follows the handle."""
    order = [i for i in range(STRANDS) if i != PULLED] + [PULLED]
    slide = move("transform", lambda q: f"{fmt(q.peak - REST.peak)} 0", "animateTransform", ' type="translate"') if live else ""

    def shape(d, look):
        return f'<path d="{d(REST)}" {look}>{move("d", d)}</path>' if live else f'<path d="{d(REST)}" {look}/>'

    out = f'<g>{slide}<path d="{shade_path(REST)}" fill="url(#{p}shade)"/></g>' if live else \
        f'<path d="{shade_path(REST)}" fill="url(#{p}shade)"/>'
    if live:  # what the reader sees in the package: a dashed line where the curve was
        out += (f'<path d="{trace(lambda x: line(REST, x), spread(REST.meet - 30, 612, 14))}" fill="none" stroke="{c["blue"]}" '
                f'stroke-width="3" stroke-dasharray="8 7" opacity="0"><animate attributeName="opacity" dur="{SECONDS}s" '
                f'repeatCount="indefinite" keyTimes="0;.38;.43;.82;.88;1" values="0;0;.65;.65;0;0"/></path>')
    out += f'<g fill="none" stroke="url(#{p}strand)" stroke-width="{THIN}">'
    for i in order:
        look = f'stroke="{c["coral"]}"' if i == PULLED else ""
        out += shape(lambda q, i=i: strand_path(q, i), look).replace(" >", ">").replace(" />", "/>")
    out += "</g>" + shape(curve_path, f'fill="{c["blue"]}"')
    if live:  # a bead runs along the coral strand to the handle
        way = strand_path(REST, PULLED) + trace(lambda x: line(REST, x), spread(REST.meet - 4, REST.peak, 7), "L")
        out += (f'<path d="{way}" pathLength="1000" fill="none" stroke="{c["coral"]}" stroke-width="8.5" stroke-linecap="round" '
                f'stroke-dasharray="26 1100" stroke-dashoffset="40"><animate attributeName="stroke-dashoffset" dur="{SECONDS}s" '
                f'repeatCount="indefinite" calcMode="spline" keyTimes="0;.04;.35;1" keySplines="0 0 1 1;.4 0 .5 1;0 0 1 1" '
                f'values="40;40;-975;-975"/><animate attributeName="opacity" dur="{SECONDS}s" repeatCount="indefinite" '
                f'keyTimes="0;.04;.07;.34;.36;1" values="0;0;1;1;0;0"/></path>')
    halo = (f'<circle r="21" fill="{c["coral"]}" opacity="0"><animate attributeName="r" dur="{SECONDS}s" repeatCount="indefinite" '
            f'keyTimes="0;.34;.39;.86;.91;1" values="21;21;31;31;21;21"/><animate attributeName="opacity" dur="{SECONDS}s" '
            f'repeatCount="indefinite" keyTimes="0;.34;.39;.86;.91;1" values="0;0;.24;.24;0;0"/></circle>') if live else ""
    dot = f'{halo}<circle r="20" fill="{c["paper"]}"/><circle r="14" fill="{c["coral"]}"/>'
    out += f'<g transform="translate({fmt(REST.peak)} {fmt(TOP)})"><g>{slide}{dot}</g></g>'
    return out


def logo(mode: str, *, animated: bool) -> str:
    c, p = PALETTES[mode], f"st-{mode[0]}{'a' if animated else 's'}-"
    label = ("The shinytangle logo. Seven tangled strands, one of them coral, settle into a single curve with a "
             "handle to drag at its top. Below it is the name, with the word tangle underlined in dashes.")
    grade = 'gradientUnits="userSpaceOnUse"'
    still = picture(c, p, live=False)
    if animated:
        still = (f"<style>.{p}live{{display:none}}@media (prefers-reduced-motion:no-preference)"
                 f"{{.{p}live{{display:inline}}.{p}still{{display:none}}}}</style>"
                 f'<g class="{p}still">{still}</g><g class="{p}live">{picture(c, p, live=True)}</g>')
    return (
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 600 692" width="600" height="692" role="img" aria-label="{label}">'
        f'<defs><clipPath id="{p}hex"><path d="{hexagon(RIM)}"/></clipPath>'
        f'<linearGradient id="{p}strand" {grade} x1="10" y1="0" x2="300" y2="0"><stop stop-color="{c["blue"]}" stop-opacity=".45"/>'
        f'<stop offset="1" stop-color="{c["blue"]}"/></linearGradient>'
        f'<linearGradient id="{p}shade" {grade} x1="0" y1="{fmt(TOP)}" x2="0" y2="{fmt(FLOOR)}"><stop stop-color="{c["blue"]}" '
        f'stop-opacity="{c["shade"]}"/><stop offset="1" stop-color="{c["blue"]}" stop-opacity="0"/></linearGradient></defs>'
        f'<path d="{hexagon()}" fill="{c["rim"]}" stroke="{c["rim"]}" stroke-width="8" stroke-linejoin="round"/>'
        f'<path d="{hexagon(RIM)}" fill="{c["paper"]}"/>'
        f'<g clip-path="url(#{p}hex)">{still}</g>{name(c)}</svg>\n')


def icon(*, square=False) -> str:
    """The mark without the name, for tabs and home screens: five strands and the curve."""
    c = PALETTES["light"]
    peak, meet, top, floor, wide = 62.0, 47.0, 27.0, 68.0, 10.5

    def axis(x):
        k = ease(meet - 30, meet + 2, x)
        return 50 * (1 - k) + (floor - (floor - top) * math.exp(-(((x - peak) / wide) ** 2) / 2)) * k

    def thread(i):
        def f(x):
            u = min(max((meet - x) / meet, 0), 1)
            return axis(x) + 21 * math.sin(math.pi / 2 * u ** 1.25) * math.sin(2 * math.pi * (0.9 * u + i / 5))
        return trace(f, spread(-2, meet, 9))

    def edge(side):
        def f(x):
            half = (1.6 + 4.2 * ease(meet - 8, meet + 9, x)) / 2
            return axis(x) + side * half * math.hypot(1, axis(x + 0.5) - axis(x - 0.5))
        return f

    shape = "M0 0H96V96H0z" if square else "M48 1.5 89.5 25.4V70.6L48 94.5 6.5 70.6V25.4z"
    xs = spread(meet - 8, 98, 13)
    strands = "".join(f'<path d="{thread(i)}"/>' for i in range(5))
    curve = trace(edge(-1), xs) + trace(edge(1), xs[::-1], "L") + "z"
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 96 96"><clipPath id="h"><path d="{shape}"/></clipPath>'
            f'<g clip-path="url(#h)"><path d="M0 0H96V96H0z" fill="{c["blue"]}"/>'
            f'<g fill="none" stroke="#fff" stroke-width="2" opacity=".72">{strands}</g><path d="{curve}" fill="#fff"/></g>'
            f'<circle cx="{fmt(peak)}" cy="{fmt(top)}" r="11" fill="{c["blue"]}"/>'
            f'<circle cx="{fmt(peak)}" cy="{fmt(top)}" r="8" fill="{PALETTES["dark"]["coral"]}"/></svg>\n')


def main() -> None:
    for f, text in (("shinytangle-icon.svg", icon()), ("shinytangle-icon-square.svg", icon(square=True))):
        (HERE.parent / f).write_text(text, "utf-8")
        print("wrote", f)
    for mode in PALETTES:
        for animated in (True, False):
            f = HERE.parent / f"shinytangle-logo-{mode}-{'animated' if animated else 'static'}.svg"
            f.write_text(logo(mode, animated=animated), "utf-8")
            print("wrote", f.name, f"{f.stat().st_size / 1000:.0f} kB")


if __name__ == "__main__":
    main()
