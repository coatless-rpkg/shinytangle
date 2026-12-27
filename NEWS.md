# shinytangle 0.0.0.9000

The package has been rewritten. Code written for the earlier experiments needs
changes.

## New

* `tangle()` writes interactive text as one string, with `{placeholders}` for
  inputs and results. Like glue, it finds variables that hold them. Any Shiny
  input or output can fill a placeholder.
* A number, a word, or a result can be in several places, also in different texts.
  All of them stay in step, and a reader can drag or click any of them.
* Inputs and results can go inside equations, typeset with the bundled KaTeX.
* `tanglePoint()` puts a point or a line on a `plotOutput()` that readers can
  drag. It changes inline numbers, and follows them.
* `tangleNumericInput()` and `renderTangle()` gain `format`, for percentages,
  thousands separators, symbols such as 1.2k, or any R function.
* Inputs, results, and points have a `color`, so that a number can match its line
  in a plot. In CSS, `--shinytangle-color` and `--shinytangle-output-color` set
  the colors of a whole page.
* Every inline input has a `_before` value, such as `input$n_before`, with what
  it was when the latest change began.
* `tangleChoiceInput()` and `tangleToggleInput()` add words that change when
  they are clicked.
* `updateTangleNumericInput()`, `updateTangleChoiceInput()`, and
  `updateTangleToggleInput()` change inputs from the server.
* `tangleNumericInput()` gains `digits`, `prefix`, `suffix`, `log`, and `label`.
  `renderTangle()` gains `digits`, `prefix`, and `suffix`. A pair of suffixes,
  such as `c(" cookie", " cookies")`, agrees with the number.
* With `devmode()`, a message on the page explains mistakes that only the browser
  can see, such as a name in a text that nothing fills. Without it, the message is
  in the browser's console.
* Four guides with annotated figures: `vignette("getting-started")`,
  `vignette("numbers-and-words")`, `vignette("equations-and-plots")`, and
  `vignette("teaching")`.

## Changed

* Functions start with `tangle`, so that typing it lists them all.
  `inlineNumericInput()` is now `tangleNumericInput()`, `inlineOutput()` is
  `tangleOutput()`, and `renderInline()` is `renderTangle()`.
* Numbers are dragged sideways, as their cursor always suggested, instead of up
  and down.
* `step` defaults to the precision of the starting value, so `5` moves by 1 and
  `0.5` moves by 0.1. It was always 0.1.
* `sensitivity` is now a multiplier on a drag speed that fits the range.
* The scroll wheel changes a number only while it is open for typing.
* `renderTangle()` shows decimals up to four significant digits by default,
  instead of one decimal place.

## Fixed

* The number shown is always the number sent. Steps smaller than 0.1 used to be
  hidden by rounding.
* Clicking a number lets you type, and typing is no longer rewritten at every
  key.
* A number no longer steps past its `max`.
* Two inputs with different sensitivities no longer react twice.
* Inputs work in `renderUI()` and `insertUI()`.
