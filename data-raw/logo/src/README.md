# shinytangle logo notes

The hex logo for [`shinytangle`](https://github.com/coatless-rpkg/shinytangle), the R package that
puts inputs inside the text of a Shiny app, drawn on 2026-12-26.

## The idea

One thread runs through the whole mark. It starts as a loose knot, straightens into the dashed
underline that marks a number the reader can drag, and rises into a curve with a handle on it. The
knot is the thing to explain, the underlined word is the text, and the curve is the picture. The word
"tangle" and its underline look the way an input looks in the package.

The knot is an overhand knot, with strands that go over and under in turn.

## Motion

Every 6 seconds a light runs along the thread from the knot to the curve. Then the handle is dragged
sideways, as numbers are in the package, and the curve leans with it. The motion runs only where
reduced motion is not asked for, and the animated files rest on the still ones.

## Files

- `shinytangle-logo-{light,dark}-{animated,static}.svg`
- `shinytangle-logo-{light,dark}-static.png`, 1200 px wide.
- `src/letters.json`: the wordmark as outlines, from Fraunces Bold (SIL Open Font License 1.1).
  `src/outline-letters.py` writes it and needs fonttools and brotli.

| | Light | Dark |
|---|---|---|
| Rim, word and curve | `#1D5FC4` | `#7DB0FF` |
| Knot and handle | `#E8503A` | `#FF7E67` |
| "shiny" | `#22304A` | `#F4EFE4` |
| Paper | `#FFFDF8` | `#111A2E` |

## Regenerate

`bash src/build.sh` needs `python3` and `rsvg-convert`. In the hex-logos repository it ends with the
checks in `shinytauri/src/check.sh`.
