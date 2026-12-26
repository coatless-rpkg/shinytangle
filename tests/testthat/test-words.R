# One row per option: what is sent, what is read, and whether it shows
options_of <- function(tag) {
  children <- tag$children[[1]]
  data.frame(
    value = vapply(children, attr_of, "", "data-value"),
    text = vapply(children, text_of, ""),
    shown = vapply(children, function(x) is.null(attr_of(x, "hidden")), NA)
  )
}
shown <- function(tag) {
  options <- options_of(tag)
  options$text[options$shown]
}

test_that("a choice shows one option at a time", {
  x <- tangleChoiceInput("coin", c("fair", "biased"))
  expect_equal(attr_of(x, "id"), "coin")
  expect_equal(options_of(x)$text, c("fair", "biased"))
  expect_equal(shown(x), "fair")
  expect_equal(shown(tangleChoiceInput("coin", c("fair", "biased"), selected = "biased")), "biased")
})

test_that("names are what the reader sees, values are what the server gets", {
  x <- tangleChoiceInput("level", c("90%" = 0.9, "95%" = 0.95, 0.99), selected = 0.95)
  expect_equal(options_of(x)$text, c("90%", "95%", "0.99"))
  expect_equal(options_of(x)$value, c("0.9", "0.95", "0.99"))
  expect_equal(shown(x), "95%")
})

test_that("the type of the choices is passed on", {
  type <- function(x) attr_of(tangleChoiceInput("x", x), "data-type")
  expect_equal(type(c("a", "b")), "string")
  expect_equal(type(c(1, 2)), "number")
  expect_equal(type(1:2), "number")
  expect_equal(type(c(Yes = TRUE, No = FALSE)), "logical")
  expect_equal(type(list(a = "x", b = "y")), "string")
  expect_equal(type(factor(c("a", "b"))), "string")
})

test_that("numeric choices are sent without losing precision", {
  x <- tangleChoiceInput("x", c(third = 1 / 3, tenth = 0.1))
  expect_identical(as.numeric(options_of(x)$value), c(1 / 3, 0.1))
})

test_that("a choice is announced as a button that names its current word", {
  x <- tangleChoiceInput("coin", c("fair", "biased"), label = "Kind of coin")
  expect_equal(attr_of(x, "role"), "button")
  expect_equal(attr_of(x, "tabindex"), "0")
  expect_equal(attr_of(x, "aria-label"), "Kind of coin: fair")
  expect_null(attr_of(tangleChoiceInput("coin", c("fair", "biased")), "aria-label"))
})

test_that("a toggle switches between two phrases", {
  x <- tangleToggleInput("replace", "with", "without")
  expect_equal(shown(x), "without")
  expect_equal(attr_of(x, "data-type"), "logical")
  expect_equal(shown(tangleToggleInput("replace", "with", "without", value = TRUE)), "with")
})

test_that("mistakes are reported where they are made", {
  expect_error(tangleChoiceInput("x", character()), "`choices` must hold at least one value")
  expect_error(tangleChoiceInput("x", c("a", NA)), "`choices` cannot contain missing values")
  expect_error(tangleChoiceInput("df", c(5, Inf)), "`choices` cannot contain infinite numbers")
  expect_error(tangleChoiceInput("x", c("a", "a")), "`choices` cannot repeat a value")
  expect_error(tangleChoiceInput("x", list("a", 1:2)), "each hold a single value")
  expect_error(tangleChoiceInput("x", c("a", "b"), selected = "c"), "`selected` is not one of `choices`")
  expect_error(tangleChoiceInput("x", c("a", "b"), selected = c("a", "b")), "`selected` is not one of `choices`")
  expect_error(tangleToggleInput("x", "a", "b", value = "a"), "`value` must be TRUE or FALSE")
  expect_error(tangleToggleInput("x", "a", 2), "`off` must be a single string")
})

test_that("a bookmarked word is restored only if it is still on offer", {
  ui <- function() tangleChoiceInput("coin", c("fair", "biased"))
  expect_equal(shown(with_bookmark("?_inputs_&coin=%22biased%22", ui())), "biased")
  expect_equal(shown(with_bookmark("?_inputs_&coin=%22gone%22", ui())), "fair")
  level <- function() tangleChoiceInput("level", c("90%" = 0.9, "95%" = 0.95))
  expect_equal(shown(with_bookmark("?_inputs_&level=0.95", level())), "95%")
  toggle <- function() tangleToggleInput("replace", "with", "without")
  expect_equal(shown(with_bookmark("?_inputs_&replace=true", toggle())), "with")
})

test_that("updates send only what changed", {
  s <- recording_session()
  updateTangleChoiceInput(s$session, "coin", selected = "biased")
  expect_equal(s$sent$message, list(selected = "biased"))
  updateTangleChoiceInput(s$session, "coin", choices = c("90%" = 0.9, "95%" = 0.95), selected = 0.95)
  expect_equal(
    s$sent$message,
    list(
      type = "number",
      choices = list(list(value = "0.9", text = "90%"), list(value = "0.95", text = "95%")),
      selected = "0.95"
    )
  )
  expect_error(
    updateTangleChoiceInput(s$session, "coin", choices = c("a", "b"), selected = "c"),
    "`selected` is not one of `choices`"
  )
  updateTangleToggleInput(s$session, "replace", value = TRUE)
  expect_equal(s$sent$message, list(selected = "TRUE"))
  expect_error(updateTangleChoiceInput("coin", selected = "a"), "needs an active Shiny session")
  expect_error(updateTangleToggleInput("replace", value = TRUE), "needs an active Shiny session")
})

test_that("large and small numbers are written out", {
  expect_equal(options_of(tangleChoiceInput("n", c(100, 100000)))$text, c("100", "100000"))
  expect_equal(options_of(tangleChoiceInput("n", c(0.00001, 1)))$text, c("0.00001", "1"))
})
