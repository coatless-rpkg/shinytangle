# shinytangle logo notes

The hex logo for [`shinytangle`](https://github.com/coatless-rpkg/shinytangle), the R package that
puts inputs inside the text of a Shiny app, drawn on 2026-12-26.

## The idea

Seven strands come in tangled from the left and settle into a single curve with a handle on it. One of
them is coral, like the handle, so the eye can follow it through the tangle to the point that a reader
drags. The tangle is an idea before it is explained, and the curve is the same idea once a reader has
moved it around.

The strands are evenly spaced turns of one sine wave, and the curve is a normal density. The name is set
like a formula, with the part that can change in italics. Its dashed underline is the one that a number
has in the package.

## Motion

Every 6 seconds a bead runs along the coral strand to the handle. Then the handle is dragged. To the
right the tangle comes loose, to the left it tightens, and a dashed line stays where the curve was, as
`input$id_before` does in the package. The motion runs only where reduced motion is not asked for, and
the animated files rest on the still ones.

## Files

- `shinytangle-logo-{light,dark}-{animated,static}.svg`
- `shinytangle-logo-{light,dark}-static.png`, 1200 px wide.
- `shinytangle-icon.svg` and `shinytangle-icon-square.svg`: the mark without the name, for browser tabs
  and home screens.
- `src/letters.json`: the name as outlines, from Newsreader at weight 600 (SIL Open Font License 1.1).
  `src/outline-letters.py` writes it.

| | Light | Dark |
|---|---|---|
| Strands, curve and "tangle" | `#1D5FC4` | `#7DB0FF` |
| Coral strand and handle | `#E8503A` | `#FF7E67` |
| "shiny" | `#22304A` | `#F4EFE4` |
| Rim | `#22304A` | `#7DB0FF` |
| Paper | `#FFFDF8` | `#111A2E` |

## Regenerate

`bash src/build.sh` needs `python3` and `rsvg-convert`. In the hex-logos repository it ends with the
checks in `shinytauri/src/check.sh`.
