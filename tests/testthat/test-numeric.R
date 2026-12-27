test_that("the reader sees the starting value with its prefix and suffix", {
  x <- tangleNumericInput("price", 9.5, digits = 2, prefix = "$", suffix = " each")
  expect_equal(attr_of(x, "id"), "price")
  expect_equal(text_of(x), "$9.50 each")
  expect_equal(attr_of(x, "data-value"), "9.5")
})

test_that("step follows the precision of the starting value", {
  expect_equal(attr_of(tangleNumericInput("x", 5), "data-step"), "1")
  expect_equal(attr_of(tangleNumericInput("x", 0.5), "data-step"), "0.1")
  expect_equal(attr_of(tangleNumericInput("x", 0.05), "data-step"), "0.01")
})

test_that("enough decimals are shown for every reachable value", {
  expect_equal(text_of(tangleNumericInput("x", 5, step = 0.25)), "5.00")
  expect_equal(text_of(tangleNumericInput("x", 5, min = 0.5, step = 1)), "5.0")
  expect_equal(text_of(tangleNumericInput("x", 3.1, step = 1)), "3.1")
  expect_equal(text_of(tangleNumericInput("x", 0.1 + 0.2)), "0.3")
})

test_that("rounding noise in a limit is ignored", {
  low <- seq(0, 1, length.out = 11)[4]
  expect_false(low == 0.3)
  x <- tangleNumericInput("x", low, min = low, max = 1, step = 0.1)
  expect_equal(text_of(x), "0.3")
  expect_equal(attr_of(x, "data-min"), "0.3")

  high <- 0.7 + 0.1
  expect_false(high == 0.8)
  x <- tangleNumericInput("x", high, max = high, step = 0.2 + 0.1)
  expect_equal(text_of(x), "0.8")
  expect_equal(attr_of(x, "data-max"), "0.8")
  expect_equal(attr_of(x, "data-step"), "0.3")
  expect_equal(text_of(tangleNumericInput("x", 100 * 0.57, max = 100 * 0.57)), "57")

  s <- recording_session()
  updateTangleNumericInput(s$session, "x", value = low, max = high)
  expect_identical(s$sent$message, list(value = 0.3, max = 0.8))

  # Many decimals are not noise
  x <- tangleNumericInput("x", 1, max = 1.23456789012)
  expect_equal(attr_of(x, "data-max"), "1.23456789012")
})

test_that("a long decimal is rounded, and the shown value is the value sent", {
  x <- tangleNumericInput("x", 1 / 3)
  expect_equal(text_of(x), "0.3333")
  expect_equal(attr_of(x, "data-value"), "0.3333")
})

test_that("it is announced as an adjustable number", {
  x <- tangleNumericInput("n", 10, min = 1, max = 500, suffix = "%", label = "Flips")
  expect_equal(attr_of(x, "role"), "spinbutton")
  expect_equal(attr_of(x, "tabindex"), "0")
  expect_equal(attr_of(x, "aria-label"), "Flips")
  expect_equal(attr_of(tangleNumericInput("sample_size", 10), "aria-label"), "sample size")
  expect_equal(attr_of(tangleNumericInput("mod-n", 10), "aria-label"), "n")
  expect_equal(attr_of(x, "aria-valuenow"), "10")
  expect_equal(attr_of(x, "aria-valuemin"), "1")
  expect_equal(attr_of(x, "aria-valuemax"), "500")
  expect_equal(attr_of(x, "aria-valuetext"), "10%")
})

test_that("missing limits leave no attributes behind", {
  x <- tangleNumericInput("n", 10)
  expect_null(attr_of(x, "data-min"))
  expect_null(attr_of(x, "aria-valuemax"))
  expect_null(attr_of(tangleNumericInput("n", 10, min = NULL), "data-min"))
})

test_that("small steps and other decimal marks survive the trip to the browser", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  x <- tangleNumericInput("x", 0.5, step = 0.00001)
  expect_equal(as.numeric(attr_of(x, "data-step")), 0.00001)
  expect_equal(attr_of(x, "data-value"), "0.5")
  expect_equal(text_of(x), "0.50000")
})

test_that("mistakes are reported where they are made", {
  expect_error(tangleNumericInput("x", "5"), "`value` must be a single number")
  expect_error(tangleNumericInput("x", NA), "`value` must be a single number")
  expect_error(tangleNumericInput("x", c(1, 2)), "`value` must be a single number")
  expect_error(tangleNumericInput("x", 5, min = 6), "`value` \\(5\\) is below `min` \\(6\\)")
  expect_error(tangleNumericInput("x", 5, max = 4), "`value` \\(5\\) is above `max` \\(4\\)")
  expect_error(tangleNumericInput("x", 5, min = 9, max = 1), "`min` \\(9\\) is above `max` \\(1\\)")
  expect_error(tangleNumericInput("x", 5, step = 0), "`step` must be greater than zero")
  expect_error(tangleNumericInput("x", 5, sensitivity = -1), "`sensitivity` must be greater than zero")
  expect_error(
    tangleNumericInput("x", 5, step = 0.01, digits = 1),
    "`digits = 1` cannot show a `step` of 0.01"
  )
})

test_that("a bookmarked value is restored, and kept within limits", {
  ui <- function() tangleNumericInput("n", 10, min = 1, max = 500)
  expect_equal(text_of(with_bookmark("?_inputs_&n=42", ui())), "42")
  expect_equal(text_of(with_bookmark("?_inputs_&n=9999", ui())), "500")
  expect_equal(text_of(with_bookmark("?_inputs_&n=%22oops%22", ui())), "10")
  expect_equal(text_of(with_bookmark("?_inputs_&n=null", ui())), "10")
})

test_that("updates send only what changed", {
  s <- recording_session()
  updateTangleNumericInput(s$session, "n", value = 3, max = NA)
  expect_equal(s$sent$id, "n")
  expect_equal(s$sent$message, list(value = 3, max = NA_real_))
  expect_error(updateTangleNumericInput(s$session, "n", step = -1), "`step` must be greater than zero")
  expect_error(updateTangleNumericInput("n", value = 3), "needs an active Shiny session")
})

test_that("a unit can agree with the number", {
  unit <- c(" cookie", " cookies")
  expect_equal(text_of(tangleNumericInput("x", 1, suffix = unit)), "1 cookie")
  expect_equal(text_of(tangleNumericInput("x", 2, suffix = unit)), "2 cookies")
  expect_equal(text_of(tangleNumericInput("x", 1, step = 0.5, suffix = unit)), "1.0 cookies")
  expect_error(tangleNumericInput("x", 1, suffix = c("a", "b", "c")), "`suffix` must be one string, or two")
})

test_that("a log scale needs a range it can cover", {
  x <- tangleNumericInput("n", 100, min = 10, max = 10000, log = TRUE)
  expect_equal(attr_of(x, "data-log"), "true")
  expect_null(attr_of(tangleNumericInput("n", 100), "data-log"))
  expect_error(tangleNumericInput("n", 100, min = 0, max = 1000, log = TRUE), "`log = TRUE` needs")
  expect_error(tangleNumericInput("n", 100, min = 1, log = TRUE), "`log = TRUE` needs")
})

test_that("small starting values are kept", {
  expect_equal(text_of(tangleNumericInput("x", 0.00001)), "0.00001")
  expect_equal(attr_of(tangleNumericInput("x", 0.000012345), "data-value"), "0.000012")
  expect_error(tangleNumericInput("x", 0.01, step = 1, digits = 0), "`value` \\(0.01\\) would be shown as 0")
})

test_that("the default step follows `digits`", {
  x <- tangleNumericInput("p", 1 / 3, digits = 2)
  expect_equal(text_of(x), "0.33")
  expect_equal(attr_of(x, "data-step"), "0.01")
})

test_that("rounding never leaves the limits", {
  ui <- function() tangleNumericInput("n", 5, max = 10.7)
  expect_equal(text_of(with_bookmark("?_inputs_&n=99", ui())), "10")
  expect_error(tangleNumericInput("x", 0.5, min = 0.5, step = 1, digits = 0), "`digits = 0` cannot show a `min` of 0.5")
  s <- recording_session()
  expect_error(updateTangleNumericInput(s$session, "n", min = 15, max = 5), "`min` \\(15\\) is above `max` \\(5\\)")
})

test_that("a log scale starts from the precision of its smallest value", {
  x <- tangleNumericInput("lambda", 1, min = 0.01, max = 100, log = TRUE)
  expect_equal(attr_of(x, "data-step"), "0.01")
  expect_equal(text_of(x), "1")
  expect_equal(text_of(tangleNumericInput("l", 1, min = 0.01, max = 100, log = TRUE, digits = 2)), "1.00")
})

test_that("a minus sign goes before a currency sign", {
  expect_equal(text_of(tangleNumericInput("x", -3, prefix = "$")), "-$3")
  expect_equal(text_of(tangleNumericInput("x", -3, prefix = "x = ")), "x = -3")
})
