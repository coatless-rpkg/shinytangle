"""Draw every figure in vignettes/figures, in light and dark.

    python3 data-raw/figures/build.py path/to/fonts
"""

import inspect
import sys
from pathlib import Path

import figures
from draw import HERE, PALETTES, Figure, Fonts

fonts = Fonts(Path(sys.argv[1]))
out = HERE.parents[1] / "vignettes" / "figures"
out.mkdir(parents=True, exist_ok=True)
for name, draw in inspect.getmembers(figures, inspect.isfunction):
    if draw.__module__ != "figures" or not hasattr(draw, "size"):
        continue
    for mode in PALETTES:
        fig = Figure(fonts, mode, *draw.size, " ".join(draw.__doc__.split()))
        draw(fig)
        file = out / f"{name.replace('_', '-')}{'-dark' if mode == 'dark' else ''}.svg"
        file.write_text(fig.svg(), "utf-8")
    print(f"{name.replace('_', '-')}: {file.stat().st_size // 1024} kB")
