# Figures of the vignettes

`figures.py` draws every figure in `vignettes/figures`, once in light and once in dark, with the
drawing kit in `draw.py`. The docstring of a figure is its description for screen readers. The
vignettes read it from the SVG file, so it is written only once.

Every letter is an outline, so the figures look the same everywhere and load nothing. The fonts are
Figtree and JetBrains Mono, both under the SIL Open Font License, and the KaTeX fonts of the package.

```sh
pip install fonttools brotli uharfbuzz
npm pack @fontsource/figtree @fontsource/jetbrains-mono
# unpack both, and put their *-latin-*-normal.woff2 files in one folder
python3 data-raw/figures/build.py path/to/that/folder
```
