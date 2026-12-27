
<!-- README.md is generated from README.Rmd. Please edit that file -->

# shinytangle <a href="https://github.com/coatless-rpkg/shinytangle"><picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/logo-dark.svg"><img src="man/figures/logo.svg" align="right" width="170" alt="The logo of shinytangle. Seven tangled strands, one of them coral, settle into a single curve with a handle to drag at its top."/></picture></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/coatless-rpkg/shinytangle/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/coatless-rpkg/shinytangle/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Write a sentence, and let your readers change it.

shinytangle puts inputs inside the text of a Shiny app. Readers drag a
number or click a word, and the rest of the explanation follows along.
It is made for teaching: instead of telling students what happens when
the sample gets larger, let them make it larger.

<img src="man/figures/coin-flips.gif" width="570" alt="A paragraph about tossing a coin. As the number of heads to look for is dragged from 14 to 17, the wording changes from 'nothing unusual' to 'a surprise' and fewer bars are highlighted.">

The idea comes from Bret Victor’s
[Tangle](https://worrydream.com/Tangle/) and his essay [Explorable
Explanations](https://worrydream.com/ExplorableExplanations/).

## Installation

``` r
# install.packages("pak")
pak::pak("coatless-rpkg/shinytangle")
```

## Put a number in a sentence

The inputs and outputs are ordinary Shiny ones that happen to fit inside
text, so they can go in `p()`, a list, or any other tag. Read them with
`input$`, and fill the results with `renderTangle()`.

``` r
library(shiny)
library(shinytangle)

ui <- fluidPage(
  p(
    "Eating", tangleNumericInput("cookies", 3, min = 0, max = 50),
    "cookies is", tangleOutput("calories"), "calories."
  )
)

server <- function(input, output, session) {
  output$calories <- renderTangle(input$cookies * 50)
}

shinyApp(ui, server)
```

## Write the text first

For more than one input, `tangle()` lets you write the text as it will
be read, with a name in braces wherever something should be interactive.
It works much like glue, for Shiny inputs and outputs. It is optional,
except for equations.

``` r
ui <- fluidPage(
  tangle(
    "Toss a {coin} coin {n} times. You should see about **{heads}** heads,
     give or take {spread}.",
    coin = c(fair = 0.5, biased = 0.7),
    n = tangleNumericInput("n", 20, min = 1, max = 500)
  )
)

server <- function(input, output, session) {
  output$heads <- renderTangle(input$n * input$coin, digits = 0)
  output$spread <- renderTangle(
    sqrt(input$n * input$coin * (1 - input$coin)),
    digits = 1
  )
}
```

- A name that you define becomes that input, and any other name becomes
  a result.
- An input or output kept in a variable is found by its name.
- A number, a word, or a result can come up again, in the same text or
  in another one. All of its places stay in step, and a reader can drag
  or click any of them.
- Any Shiny input or output can go in a placeholder: an `actionLink()`
  that draws a new random sample, or a `plotOutput()` between two
  paragraphs.
- The text is Markdown.

## Put numbers inside equations

Placeholders work in LaTeX too, inside fractions and under roots.

<img src="man/figures/fit-line.gif" width="570" alt="An equation for a line, above a plot of eight points. As the slope and then the intercept are dragged, the line moves onto the points, a dashed line shows where it was before, and the squared error falls to 2.0.">

``` r
x <- 1:8
y <- c(1.9, 2.1, 3.2, 3.1, 4.4, 4.3, 5.6, 5.7)

ui <- fluidPage(
  tangle(
    r"(Move the line onto the points: $$\hat{y} = {b} + {m} \, x$$)",
    b = tangleNumericInput("b", 3, min = 0, max = 6, step = 0.1),
    m = tangleNumericInput("m", 0.2, min = -0.5, max = 1.5, step = 0.05)
  ),
  plotOutput("plot")
)
```

## Put a point on a plot

`tanglePoint()` adds a handle to any `plotOutput()`. Dragging it changes
the numbers in the text, and changing the numbers moves it.

<img src="man/figures/parabola.gif" width="570" alt="An equation for a parabola, above its curve. As the lowest point of the curve is dragged, two numbers in the equation follow. As a number in the equation is dragged, the point and the curve follow.">

``` r
ui <- fluidPage(
  tangle(
    r"(Drag the lowest point: $$y = (x - {h})^2 + {k}$$)",
    h = tangleNumericInput("h", 3, min = 0, max = 6, step = 0.1),
    k = tangleNumericInput("k", 1, min = 0, max = 8, step = 0.1)
  ),
  plotOutput("plot") |> tanglePoint(x = "h", y = "k")
)

server <- function(input, output, session) {
  output$plot <- renderPlot({
    curve((x - input$h)^2 + input$k, 0, 6, ylim = c(0, 10), ylab = "y")
  })
}
```

With only `x` or only `y`, it is a line across the plot, for a cutoff or
an average. It finds the axes by itself, in base graphics and in
ggplot2.

## Show what changed

Each input also remembers its value from before the latest change. Add
`_before` to its name to draw the old picture next to the new one.

``` r
server <- function(input, output, session) {
  output$plot <- renderPlot({
    plot(x, y, pch = 19)
    abline(input$b_before, input$m_before, lty = 2)
    abline(input$b, input$m, lwd = 2)
  })
}
```

## Write numbers the way people do

`format` changes how a number looks, and never what your code receives.

``` r
tangleNumericInput("rate", 0.05, min = 0, max = 0.2, format = "percent")
tangleNumericInput("people", 2500, min = 0, max = 1e5, format = "comma")
tangleNumericInput("month", 3, min = 1, max = 12, format = \(x) month.name[x])
```

These show as 5%, 2,500, and March. Readers can type a number the same
way, and `renderTangle()` takes the same formats.

## What readers can change

| In the text | Written as | They |
|:---|:---|:---|
| A number | `n = 20`, or `tangleNumericInput()` for limits and units | drag it, click to type, or use the arrow keys |
| A word | `coin = c("fair", "biased")`, or `tangleChoiceInput()` | click for the next one |
| A phrase that is on or off | `tangleToggleInput("sides", "two-sided", "one-sided")` | click to switch |
| A point or a line on a plot | `tanglePoint(plotOutput("plot"), x = "h", y = "k")` | drag it, or use the arrow keys |

Some details that matter in a classroom:

- The number on the page is always the number your code receives.
- Dragging works with a finger as well as a mouse, and scrolling past a
  number never changes it.
- Everything works from the keyboard, and inputs are announced to screen
  readers.
- A slow plot skips to the latest value instead of falling behind.
- Colors follow a Bootstrap 5 theme, dark mode included. With `color`, a
  number can have the color of its line in the plot.
- Each input has an update function, and all of them work in modules, in
  `renderUI()`, and with bookmarking.

## Guides

- [Get
  started](https://r-pkg.thecoatlessprofessor.com/shinytangle/articles/getting-started.html)
  goes from one number in one sentence to an app with a plot.
- [Numbers, words, and
  results](https://r-pkg.thecoatlessprofessor.com/shinytangle/articles/numbers-and-words.html)
  covers limits, units, formats, and words to click.
- [Equations and
  plots](https://r-pkg.thecoatlessprofessor.com/shinytangle/articles/equations-and-plots.html)
  covers numbers inside equations, points to drag, and before-and-after
  pictures.
- [Teach with an
  explanation](https://r-pkg.thecoatlessprofessor.com/shinytangle/articles/teaching.html)
  has advice on what to make interactive, and something to try in each
  example.

## Examples

``` r
shiny::runExample("cookies", package = "shinytangle")
shiny::runExample("parabola", package = "shinytangle")
shiny::runExample("outlier", package = "shinytangle")
shiny::runExample("fit-line", package = "shinytangle")
shiny::runExample("coin-flips", package = "shinytangle")
shiny::runExample("sample-size", package = "shinytangle")
shiny::runExample("triangle", package = "shinytangle")
shiny::runExample("z-score", package = "shinytangle")
```
