"""Draw the shinytangle hex logo: light and dark, static and animated.

    python3 src/gen-logos.py

One thread runs through the whole mark. It starts as a loose knot, straightens into the
dashed underline that marks a number the reader can drag, and rises into a curve with a
handle on it. Only the standard library is needed.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

HERE = Path(__file__).resolve().parent
LETTERS = json.loads((HERE / "letters.json").read_text("utf-8"))

HEX_OUTER = "M300 8L592.7 177V515L300 684L7.3 515V177z"
HEX_INNER = "M300 28.3L575.1 187.1V504.9L300 663.7L24.9 504.9V187.1z"

PALETTES = {
    "light": dict(paper="#FFFDF8", rim="#1D5FC4", ink="#22304A", word="#1D5FC4", knot="#E8503A",
                  fill="0.14", handle="#FFFFFF", pulse="#FFFFFF"),
    "dark": dict(paper="#111A2E", rim="#7DB0FF", ink="#F4EFE4", word="#7DB0FF", knot="#FF7E67",
                 fill="0.16", handle="#111A2E", pulse="#FFFFFF"),
}

WIDTH = 9.5                       # of the thread
SIZE, LEFT, BASE = 76.0, 58.0, 384.0  # of the wordmark
UNDER = 418.0                     # the underline
FLOOR, PEAK = 268.0, 118.0        # the curve
KNOT = (300.0, 541.0)     
SECONDS = 6


def fmt(v: float) -> str:
    return f"{v:.1f}".rstrip("0").rstrip(".")


def controls(points, i):
    """The Bezier handles between points i and i + 1 of a Catmull-Rom curve."""
    p0, p1 = points[max(i - 1, 0)], points[i]
    p2, p3 = points[i + 1], points[min(i + 2, len(points) - 1)]
    return (p1, [p1[k] + (p2[k] - p0[k]) / 6 for k in (0, 1)],
            [p2[k] - (p3[k] - p1[k]) / 6 for k in (0, 1)], p2)


def smooth(points):
    """A curve through the points, as path data without its start."""
    return "".join("C" + " ".join(fmt(v) for v in (*a, *b, *end))
                   for _, a, b, end in (controls(points, i) for i in range(len(points) - 1)))


def sample(points, n=14):
    """The same curve as a dense line, to look for crossings."""
    line = []
    for i in range(len(points) - 1):
        a, b, c, d = controls(points, i)
        for step in range(n):
            t = step / n
            line.append(tuple((1 - t) ** 3 * a[k] + 3 * (1 - t) ** 2 * t * b[k]
                              + 3 * (1 - t) * t * t * c[k] + t ** 3 * d[k] for k in (0, 1)))
    return line + [points[-1]]


def word_edges():
    scale = SIZE / LETTERS["unitsPerEm"]
    split = LEFT + LETTERS["words"]["shiny"]["width"] * scale
    return scale, split, split + LETTERS["words"]["tangle"]["width"] * scale


def knot(start):
    """An overhand knot: from the loose end, through three crossings, to the underline."""
    cx, cy = KNOT
    half = [(50, -20), (22, 14), (-10, 45), (-50, 60), (-88, 44), (-102, 6), (-80, -28), (-40, -39), (0, -34)]
    ends = [(170, -40), (146, -34), (118, -50), (88, -74), (66, -66), (59, -44)]
    rise = [(-59, -46), (-63, -74), (-54, -104), (start[0] - cx, start[1] - cy)]
    mirrored = [(-x, y) for x, y in half[-2::-1]]
    return [(cx + x, cy + y) for x, y in ends + half + mirrored + rise]


def upper_strands(line):
    """Where the thread passes over itself. Going along it, over and under take turns."""
    passes = []
    for i in range(len(line) - 1):
        for j in range(i + 3, len(line) - 1):
            (ax, ay), (bx, by), (cx, cy), (dx, dy) = line[i], line[i + 1], line[j], line[j + 1]
            d = (bx - ax) * (dy - cy) - (by - ay) * (dx - cx)
            if not d:
                continue
            u = ((cx - ax) * (dy - cy) - (cy - ay) * (dx - cx)) / d
            v = ((cx - ax) * (by - ay) - (cy - ay) * (bx - ax)) / d
            if 0 <= u < 1 and 0 <= v < 1:
                passes += [i, j]
    return sorted(passes)[::2]


def logo(mode: str, *, animated: bool) -> str:
    c = PALETTES[mode]
    p = f"st-{mode[0]}{'a' if animated else 's'}-"
    scale, split, end = word_edges()
    loop = knot((split + 4, UNDER))
    line = sample(loop)
    thread_knot = f"M{fmt(loop[0][0])} {fmt(loop[0][1])}" + smooth(loop)
    under = f"M{fmt(split + 4)} {fmt(UNDER)}H{fmt(end - 4)}"
    swoop = f"M{fmt(end - 4)} {fmt(UNDER)}C{fmt(end + 26)} {fmt(UNDER)} 546 396 546 352C546 300 526 {fmt(FLOOR)} 478 {fmt(FLOOR)}"
    bell = f"C408 {fmt(FLOOR)} 384 {fmt(PEAK)} 300 {fmt(PEAK)}S192 {fmt(FLOOR)} 122 {fmt(FLOOR)}"
    whole = thread_knot + under[under.index("H"):] + swoop[swoop.index("C"):] + bell

    over = ""
    for i in upper_strands(line):
        def strand(reach):
            """The stretch of thread within `reach` pixels of the crossing."""
            near = [q for q in line[max(i - 30, 0):i + 31] if math.dist(q, line[i]) <= reach]
            return f"M{fmt(near[0][0])} {fmt(near[0][1])}" + smooth(near)
        d, long = strand(13), strand(17)
        over += (f'<path d="{d}" stroke="{c["paper"]}" stroke-width="{fmt(WIDTH + 11)}" stroke-linecap="butt"/>'
                 f'<path d="{long}" stroke="url(#{p}thread)" stroke-linecap="butt"/>')

    def word(name, x, fill):
        letters = "".join(f'<path transform="translate({at} 0)" d="{d}"/>' for at, d in LETTERS["words"][name]["letters"])
        return f'<g transform="translate({fmt(x)} {fmt(BASE)}) scale({scale:.5f} {-scale:.5f})" fill="{fill}">{letters}</g>'

    # The dashes are as even as in the package, and end where the word ends
    length, n = end - split - 8, 11
    dash = length / (n + (n - 1) * 0.72)

    curve = (f'<g class="{p}up"><path d="M478 {fmt(FLOOR)}{bell}z" fill="{c["word"]}" opacity="{c["fill"]}"/>'
             f'<path d="M478 {fmt(FLOOR)}{bell}" fill="none" stroke="{c["word"]}" stroke-width="{fmt(WIDTH)}" '
             f'stroke-linecap="round"/></g>')
    arrow = "M0 -10L13 0L0 10z"
    handle = (f'<g class="{p}dot"><g transform="translate(300 {fmt(PEAK)})">'
              f'<circle r="31" fill="{c["knot"]}" opacity="0.22"/>'
              f'<circle r="16" fill="{c["knot"]}" stroke="{c["handle"]}" stroke-width="5"/>'
              f'<g class="{p}ar" fill="{c["knot"]}"><path transform="translate(42 0)" d="{arrow}"/>'
              f'<path transform="translate(-42 0) scale(-1 1)" d="{arrow}"/></g></g></g>')

    def drag(name, transform):
        """The handle goes right, then left, then home, and the curve leans with it."""
        ease = "animation-timing-function:ease-in-out"
        return (f"@keyframes {p}{name}{{0%,48%{{transform:{transform(0)};{ease}}}63%{{transform:{transform(56)};{ease}}}"
                f"80%{{transform:{transform(-40)};{ease}}}92%,100%{{transform:{transform(0)}}}}}")

    pulse = style = ""
    if animated:
        pulse = (f'<path class="{p}pulse" d="{whole}" pathLength="1000" fill="none" stroke="{c["pulse"]}" '
                 f'stroke-width="4.5" stroke-linecap="round" stroke-dasharray="40 1000" opacity="0"/>')
        style = (
            "<style>@media (prefers-reduced-motion:no-preference){"
            f".{p}up{{transform-origin:300px {fmt(FLOOR)}px;animation:{p}up {SECONDS}s infinite}}"
            f".{p}dot{{animation:{p}dot {SECONDS}s infinite}}.{p}ar{{animation:{p}ar {SECONDS}s infinite}}"
            f".{p}pulse{{animation:{p}pulse {SECONDS}s infinite}}}}"
            + drag("up", lambda x: f"skewX({fmt(-math.degrees(math.atan2(x, FLOOR - PEAK)))}deg)")
            + drag("dot", lambda x: f"translateX({fmt(x)}px)") +
            f"@keyframes {p}ar{{0%,44%,96%,100%{{opacity:1}}54%,88%{{opacity:.35}}}}"
            f"@keyframes {p}pulse{{0%{{stroke-dashoffset:40;opacity:.9;animation-timing-function:ease-in-out}}"
            "42%{stroke-dashoffset:-800;opacity:.9}48%,100%{stroke-dashoffset:-830;opacity:0}}</style>")

    label = ("The shinytangle logo. One thread starts as a loose knot, becomes the dashed underline of the word tangle, "
             "and rises into a curve with a handle to drag at its top.")
    return (
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 600 692" width="600" height="692" role="img" aria-label="{label}">'
        f'<defs><linearGradient id="{p}thread" gradientUnits="userSpaceOnUse" x1="0" y1="{fmt(UNDER + 8)}" x2="0" y2="498">'
        f'<stop offset="0" stop-color="{c["word"]}"/><stop offset="1" stop-color="{c["knot"]}"/></linearGradient></defs>'
        f'<path d="{HEX_OUTER}" fill="{c["rim"]}" stroke="{c["rim"]}" stroke-width="10" stroke-linejoin="round"/>'
        f'<path d="{HEX_INNER}" fill="{c["paper"]}"/>'
        f'<g fill="none" stroke-width="{fmt(WIDTH)}" stroke-linejoin="round" stroke-linecap="round">'
        f'<path d="{thread_knot}" stroke="url(#{p}thread)"/>{over}'
        f'<path d="{under}" stroke="{c["word"]}" stroke-width="7" stroke-linecap="butt" stroke-dasharray="{dash:.2f} {dash * .72:.2f}"/>'
        f'<path d="{swoop}" stroke="{c["word"]}"/></g>{curve}'
        f'{word("shiny", LEFT, c["ink"])}{word("tangle", split, c["word"])}{pulse}{handle}{style}</svg>\n')


def main() -> None:
    for mode in PALETTES:
        for animated in (True, False):
            f = HERE.parent / f"shinytangle-logo-{mode}-{'animated' if animated else 'static'}.svg"
            f.write_text(logo(mode, animated=animated), "utf-8")
            print("wrote", f.name)


if __name__ == "__main__":
    main()
