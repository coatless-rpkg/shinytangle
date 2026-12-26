style_of <- function(color) attr_of(tangleNumericInput("n", 5, color = color), "style")
expect_color <- function(color, css) expect_equal(style_of(color), paste("--shinytangle-color:", css))

test_that("a color from R is the same in the text as in a plot", {
  expect_color("#b74b21", "#B74B21")
  expect_color("steelblue", "#4682B4")
  expect_color("#0072B280", "#0072B280")
  expect_color(c(slope = "#0072B2"), "#0072B2")
  # CSS has another green, and no gray50
  expect_color("green", "#00FF00")
  expect_color("gray50", "#7F7F7F")
})

test_that("a color can come from CSS", {
  for (color in c("var(--bs-danger)", "light-dark(#0072B2, #6CB8EE)", "rgb(179 38 30)", "crimson", "currentColor")) {
    expect_color(color, color)
  }
})

test_that("every input and result can have a color, and none has one to begin with", {
  expect_colored <- function(make, property) {
    expect_equal(attr_of(make(color = "#0072B2"), "style"), paste0(property, ": #0072B2"))
    expect_null(attr_of(make(), "style"))
  }
  expect_colored(function(...) tangleNumericInput("a", 1, ...), "--shinytangle-color")
  expect_colored(function(...) tangleChoiceInput("a", c("x", "y"), ...), "--shinytangle-color")
  expect_colored(function(...) tangleToggleInput("a", ...), "--shinytangle-color")
  expect_colored(function(...) tangleOutput("a", ...), "--shinytangle-output-color")
})

test_that("a repeat has the color of the first", {
  x <- as.character(tangle(
    "{n} and {n}, {w} and {w}, {out} and {out}",
    n = tangleNumericInput("n", 2, color = "#B74B21"),
    w = tangleChoiceInput("w", c("a", "b"), color = "#5F055B"),
    out = tangleOutput("out", color = "#0072B2")
  ))
  colors <- regmatches(x, gregexpr("color: #[0-9A-F]+", x))[[1]]
  expect_equal(colors, paste("color:", rep(c("#B74B21", "#5F055B", "#0072B2"), each = 2)))
})

test_that("a point can have a color of its own", {
  plot <- shiny::plotOutput("p")
  colored <- as.character(tanglePoint(plot, x = "n", color = "green"))
  expect_match(colored, '<shinytangle-point[^>]* style="--shinytangle-color: #00FF00"')
  expect_no_match(as.character(tanglePoint(plot, x = "n")), "color")
})

test_that("mistakes in a color are explained", {
  expect_error(
    style_of("stealblue"),
    '`color` must be a color from R or CSS, such as "steelblue", "#4682B4", or "var(--bs-danger)", not "stealblue".',
    fixed = TRUE
  )
  expect_error(style_of("red; font-size: 40px"), "must be a color")
  expect_error(style_of("var(--a); font-size: 40px"), "must be a color")
  expect_error(style_of(""), "must be a color")
  expect_error(style_of(c("red", "blue")), "`color` must be a single string")
  expect_error(tangleOutput("x", color = 2), "`color` must be a single string")
})
