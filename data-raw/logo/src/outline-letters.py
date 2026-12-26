"""Turn the wordmark into outlines, so that no logo needs a font.

    python3 src/outline-letters.py newsreader-latin-standard-normal.woff2 newsreader-latin-standard-italic.woff2

The face is Newsreader (SIL Open Font License 1.1) at weight 600 and its largest optical
size, from the @fontsource-variable/newsreader package. "tangle" is in italics, the way
mathematics sets what can vary. Needs fonttools, brotli and uharfbuzz. gen-logos.py reads
the letters.json it writes.
"""

import io
import json
import sys
from pathlib import Path

import uharfbuzz as hb
from fontTools.ttLib import TTFont

words = {}
for word, file in zip(("shiny", "tangle"), sys.argv[1:3]):
    font = TTFont(file)
    font.flavor = None
    plain = io.BytesIO()
    font.save(plain)
    face = hb.Face(plain.getvalue())
    shaper = hb.Font(face)
    shaper.set_variations({"wght": 600, "opsz": 72})
    text = hb.Buffer()
    text.add_str(word)
    text.guess_segment_properties()
    hb.shape(shaper, text)
    x, letters = 0, []
    for glyph, place in zip(text.glyph_infos, text.glyph_positions):
        d = []
        pen = hb.DrawFuncs()
        pen.set_move_to_func(lambda a, b, _: d.append(f"M{a:.0f} {b:.0f}"))
        pen.set_line_to_func(lambda a, b, _: d.append(f"L{a:.0f} {b:.0f}"))
        pen.set_quadratic_to_func(lambda a, b, x1, y1, _: d.append(f"Q{a:.0f} {b:.0f} {x1:.0f} {y1:.0f}"))
        pen.set_cubic_to_func(lambda a, b, c, e, x1, y1, _: d.append(f"C{a:.0f} {b:.0f} {c:.0f} {e:.0f} {x1:.0f} {y1:.0f}"))
        pen.set_close_path_func(lambda _: d.append("Z"))
        shaper.draw_glyph(glyph.codepoint, pen, None)
        letters.append([x + place.x_offset, "".join(d)])
        x += place.x_advance
    words[word] = {"width": x, "letters": letters}
out = Path(__file__).parent / "letters.json"
out.write_text(json.dumps({"unitsPerEm": face.upem, "words": words}, indent=1) + "\n", "utf-8")
print("wrote", out.name, {w: v["width"] for w, v in words.items()})
