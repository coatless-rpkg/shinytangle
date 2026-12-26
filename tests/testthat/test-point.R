plot <- shiny::plotOutput("plot")
n <- tangleNumericInput("n", 3, min = 0, max = 10)

test_that("a point goes on the plot and names its numbers", {
  x <- as.character(tanglePoint(plot, x = "h", y = "k", label = "Vertex"))
  expect_match(x, '^<div class="shinytangle-plot [^>]*>\\s*<div [^>]*id="plot"')
  expect_match(x, '<shinytangle-point data-x="h" data-y="k" data-label="Vertex"[^>]* hidden></shinytangle-point>')
  expect_no_match(as.character(tanglePoint(plot, x = "h")), "data-y")
})

test_that("a number that is not in the text comes along", {
  x <- as.character(tanglePoint(plot, x = n))
  expect_match(x, 'data-x="n"')
  expect_match(x, '<span hidden>\\s*<span id="n"')
})

test_that("a plot can have several points", {
  x <- as.character(plot |> tanglePoint(x = "a") |> tanglePoint(y = "b"))
  expect_equal(lengths(gregexpr("<shinytangle-point", x)), 2)
  expect_equal(lengths(gregexpr("shinytangle-plot ", x)), 1)
})

test_that("a plot keeps filling its card, and an inline plot stays in the sentence", {
  expect_match(as.character(tanglePoint(plot, x = "a")), "html-fill-item html-fill-container")
  expect_match(as.character(tanglePoint(shiny::plotOutput("p", inline = TRUE), x = "a")), "^<span")
})

test_that("it can be placed in tangle()", {
  x <- as.character(tangle("At {n}:\n\n{plot}", n, tanglePoint(plot, x = "n")))
  expect_match(x, "<shinytangle-point")
  names <- vapply(htmltools::findDependencies(tanglePoint(plot, x = "n")), `[[`, "", "name")
  expect_true("shinytangle" %in% names)
})

test_that("mistakes are explained", {
  expect_error(tanglePoint("plot", x = "n"), "must be a `plotOutput()`", fixed = TRUE)
  expect_error(tanglePoint(plot), "Give `x`, `y`, or both")
  expect_error(tanglePoint(plot, x = 3), "`x` must be the id of a")
  expect_error(tanglePoint(plot, y = tangleChoiceInput("w", c("a", "b"))), "`y` must be the id of a")
})

test_that("the frame takes the size of the plot", {
  frame <- shiny::plotOutput("p", width = "50%", height = "100%") |> tanglePoint(x = "a")
  expect_match(htmltools::tagGetAttribute(frame, "style"), "width:50%; *height:100%")
})

test_that("a line that moves up and down says so", {
  expect_match(as.character(shiny::plotOutput("p") |> tanglePoint(y = "a")), 'aria-orientation="vertical"')
  expect_no_match(as.character(shiny::plotOutput("p") |> tanglePoint(x = "a")), "aria-orientation")
})
