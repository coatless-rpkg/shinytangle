"""Turn the wordmark into outlines, so that no logo needs a font.

    python3 src/outline-letters.py fraunces-latin-700-normal.woff2

The face is Fraunces Bold (SIL Open Font License 1.1), from the @fontsource/fraunces
package. Needs fonttools and brotli. gen-logos.py reads the letters.json it writes.
"""

import json
import sys
from pathlib import Path

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.ttLib import TTFont

font = TTFont(sys.argv[1])
glyphs, names, widths = font.getGlyphSet(), font.getBestCmap(), font["hmtx"]
words = {}
for word in ("shiny", "tangle"):
    x, letters = 0, []
    for ch in word:
        pen = SVGPathPen(glyphs, ntos=lambda v: f"{v:g}")
        glyphs[names[ord(ch)]].draw(pen)
        letters.append([x, pen.getCommands()])
        x += widths[names[ord(ch)]][0]
    words[word] = {"width": x, "letters": letters}
out = Path(__file__).parent / "letters.json"
out.write_text(json.dumps({"unitsPerEm": font["head"].unitsPerEm, "words": words}, indent=1) + "\n", "utf-8")
print("wrote", out.name, {w: v["width"] for w, v in words.items()})
